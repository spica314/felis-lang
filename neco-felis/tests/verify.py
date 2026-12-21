"""Exercise the stage-1 CLI and compare shared source cases with stage 0."""

import argparse
import hashlib
import os
import random
import signal
from pathlib import Path
import struct
import subprocess
import tempfile
import unittest


WORKSPACE = Path(__file__).resolve().parents[1]
PUBLIC_ROOT = WORKSPACE.parent
FIXTURES = Path(__file__).resolve().parent / "fixtures"


class StageOneTests(unittest.TestCase):
    def invoke(self, *args, cwd=None, stdout=subprocess.PIPE, env=None, timeout=30):
        return subprocess.run(
            args, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
            stdout=stdout, stderr=subprocess.PIPE, timeout=timeout, check=False,
        )

    def setUp(self):
        work = tempfile.TemporaryDirectory(prefix="neco-felis-case-")
        self.addCleanup(work.cleanup)
        self.work = Path(work.name)
        self.source = self.work / "main.fe"
        # Deliberately omit a package manifest and every executable from PATH.
        # The CLI must operate on a single source file in this environment.
        self.environment = {**os.environ, "PATH": ""}

    def compile_felis(self, source, stdout=subprocess.PIPE):
        self.source.write_bytes(source)
        return self.invoke(
            self.felis, "build", self.source.name, cwd=self.work,
            stdout=stdout, env=self.environment,
        )

    def compile_rust(self, *, standard_library=False):
        package = self.work / "reference"
        package.mkdir(exist_ok=True)
        (package / "neco-package.json").write_text(
            '{"name":"reference","felis-bin-entrypoints":["main.fe"]}',
            encoding="utf-8",
        )
        (package / "main.fe").write_bytes(self.source.read_bytes())
        executable = self.work / "rust-program"
        # An isolated package has no std/ ancestor. Resolve the same
        # standard library as the workspace for generic Option definitions.
        env = os.environ.copy()
        if standard_library:
            env["FELIS_SYSROOT"] = str(PUBLIC_ROOT)
        return self.invoke(
            self.rust, "build", package, "-o", executable, cwd=PUBLIC_ROOT, env=env,
        ), executable

    def check_headers(self, image):
        # Check ELF metadata independently of the generator. Execute the
        # resulting bytes in the kernel as well.
        ident, kind, machine, version, entry, phoff, shoff, flags, ehsize, phentsize, phnum, shentsize, shnum, shstrndx = (
            struct.unpack_from("<16sHHIQQQIHHHHHH", image)
        )
        self.assertEqual(ident, b"\x7fELF\x02\x01\x01" + bytes(9))
        self.assertEqual((kind, machine, version, flags), (2, 62, 1, 0))
        self.assertEqual((shoff, shentsize, shnum, shstrndx), (0, 0, 0, 0))
        self.assertEqual((ehsize, phoff, phentsize, phnum), (64, 64, 56, 2))
        load, access, offset, address, _, file_size, mem_size, alignment = (
            struct.unpack_from("<IIQQQQQQ", image, phoff)
        )
        self.assertEqual((load, access, offset, alignment), (1, 5, 0, 4096))
        self.assertEqual(address % alignment, offset % alignment)
        self.assertEqual(file_size, len(image))
        self.assertEqual(mem_size, file_size)
        self.assertEqual(
            struct.unpack_from("<IIQQQQQQ", image, phoff + phentsize),
            (0x6474E551, 6, 0, 0, 0, 0, 0, 0),
        )
        self.assertGreaterEqual(entry - address, phoff + phnum * phentsize)
        return image[entry - address:]

    def check_image(self, image, status):
        self.assertEqual(
            self.check_headers(image),
            b"\xbf" + struct.pack("<i", status) + b"\xb8\x3c\0\0\0\x0f\x05",
        )

    def execute(self, path, *args):
        result = self.invoke(path, *args, cwd=self.work, env=self.environment)
        return result.returncode, result.stdout, result.stderr

    def assert_rejected(self, result, message):
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        self.assertEqual(result.stderr, b"neco-felis: " + message + b"\n")

    def test_shared_success(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        cases = [
            ("unit", (FIXTURES / "unit.fe").read_bytes(), 0),
            ("named-unit", (FIXTURES / "named-unit.fe").read_bytes(), 0),
            ("exit-37", template, 37),
            ("grouped-exit", template.replace(b"37i32", b"(37i32)"), 37),
            ("exit-trivia", template.replace(b"::", b" /* ; */ :: // path\r\n")
             .replace(b"#let _", "#let /* 猫 */ _".encode()), 37),
            ("named-exit", template.replace(b"main", b"start_here"), 37),
            ("exit-negative", (FIXTURES / "exit-negative.fe").read_bytes(), -2),
            ("zero", template.replace(b"37i32", b"0i32"), 0),
            ("signed-min", template.replace(b"37i32", b"-2147483648i32"), -2147483648),
            ("signed-max", template.replace(b"37i32", b"2147483647i32"), 2147483647),
        ]
        for name, source, status in cases:
            with self.subTest(name=name):
                result = self.compile_felis(source)
                self.assertEqual((result.returncode, result.stderr), (0, b""))
                self.check_image(result.stdout, status)
                repeated = self.compile_felis(source)
                self.assertEqual((repeated.returncode, repeated.stdout, repeated.stderr),
                                 (0, result.stdout, b""))
                binary = self.work / "felis-program"
                binary.write_bytes(result.stdout)
                binary.chmod(0o700)
                other, other_binary = self.compile_rust()
                self.assertEqual(other.returncode, 0, other.stderr)
                expected = (status & 255, b"", b"")
                self.assertEqual(self.execute(binary), expected)
                self.assertEqual(self.execute(other_binary), expected)

    def test_local_arithmetic(self):
        fixture = (FIXTURES / "locals-42.fe").read_bytes()
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(bindings, status):
            return template.replace(b"#let _", bindings + b" #let _").replace(b"37i32", status)

        cases = [
            ("locals", fixture, 42),
            ("shadow", program(b"#let x : i32 = 20i32; #let x = i32_add x 1i32;",
                               b"(i32_add x x)"), 42),
            ("nested", program(b"#let a = 7i32; #let b = 10i32;",
                               b"(i32_mul a (i32_sub b 4i32))"), 42),
            ("negative", program(b"#let n = -17i32;", b"(i32_div n 5i32)"), 253),
            ("remainder", program(b"", b"(i32_mod -17i32 5i32)"), 254),
            ("wrap", program(b"#let v = i32_add 2147483647i32 1i32;",
                             b"(i32_div v 1073741824i32)"), 254),
            ("large-offset", program(b"#let a = 41i32; " + b"#let b = 1i32; " * 32,
                                     b"(i32_add a b)"), 42),
            ("divide-zero", program(b"#let zero = 0i32;", b"(i32_div 42i32 zero)"), -signal.SIGFPE),
            ("divide-overflow", program(b"", b"(i32_div -2147483648i32 -1i32)"), -signal.SIGFPE),
            ("remainder-zero", program(b"", b"(i32_mod 7i32 0i32)"), -signal.SIGFPE),
        ]
        self.compare_programs(cases)

    def test_conditionals(self):
        fixture = (FIXTURES / "conditional.fe").read_bytes()
        cases = [("magnitude", fixture, 42)]
        template = (FIXTURES / "exit-37.fe").read_bytes()
        for op, predicate in [
            ("eq", int.__eq__), ("lt", int.__lt__), ("lte", int.__le__),
            ("gt", int.__gt__), ("gte", int.__ge__),
        ]:
            for x, y in [(-2147483648, 2147483647), (-1, -1), (1, -7)]:
                expr = f"(#if i32_{op} {x}i32 {y}i32 {{ 42i32 }} #else {{ 17i32 }})"
                cases.append((expr, template.replace(b"37i32", expr.encode()),
                              42 if predicate(x, y) else 17))
        for expr in [
            b"#if i32_eq x -7i32 { 7i32 } #else { i32_div x 0i32 }",
            b"#if i32_gt x 0i32 { i32_mod x 0i32 } #else #if (i32_eq x -7i32) { 7i32 } #else { x }",
            b"i32_add x (#if i32_gt (i32_add x 8i32) 0i32 { i32_mul x -2i32 } #else { x })",
            b"#if i32_lt x 0i32 { #if i32_eq x 0i32 { 0i32 } #else { i32_sub 0i32 x } } #else { x }",
        ]:
            source = fixture.replace(b"#if i32_lt x 0i32 { i32_sub 0i32 x } #else { x }", expr)
            self.assertIn(expr, source)
            cases.append((expr, source, 42))
        self.compare_programs(cases)

    def test_branch_scopes(self):
        template = (FIXTURES / "locals-42.fe").read_bytes()
        cases = []
        for expr in [
            b"#if i32_lt x y { #let x = i32_add x y; x } #else { y }",
            b"#if i32_gt x y { #let y = 9i32; y } #else { #let a = x; #let b : i32 = y; i32_add a b }",
            b"i32_add x (#if i32_eq x x { #let z = y; z } #else { x })",
            b"i32_add (#if i32_eq x x { #let y = x; y } #else { x }) y",
            b"#if i32_lt x y { #let a = x; #if i32_gt y a { #let b = y; i32_add a b } #else { a } } #else { y }",
            b"i32_add x (i32_add x (#if i32_gt x y { 0i32 } #else { #let n = i32_sub y x; n }))",
        ]:
            cases.append((expr, template.replace(b"i32_add x y", expr), 42))
        self.compare_programs(cases)
        for expr in [
            b"#if i32_eq x x { #let a = x; a } #else { a }",
            b"i32_add (#if i32_eq x x { #let a = x; a } #else { x }) a",
            b"#if i32_eq x x { #let _ <- IO::sys_exit x; x } #else { y }",
            b"#if i32_lt x y { #let a = a; a } #else { x }",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"i32_add x y", expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_boolean_values(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(bindings, expr):
            return template.replace(b"#let _", bindings + b" #let _").replace(b"37i32", expr)

        cases = []
        for bindings, status in [
            (b"#let flag = true;", 42),
            (b"#let flag : bool = false;", 7),
            (b"#let x = -3i32; #let flag = i32_gt x 0i32;", 7),
            (b"#let x = -3i32; #let flag : bool = i32_lt x 0i32;", 42),
            (b"#let flag = 1i32; #let flag = i32_eq flag 1i32;", 42),
            (b"#let flag = #if false { true } #else { #let b = false; b };", 7),
            (b"#let flag = #if true { i32_eq 2i32 2i32 } #else { false };", 42),
        ]:
            cases.append((bindings, program(bindings, b"(#if flag { 42i32 } #else { 7i32 })"), status))
        self.compare_programs(cases)
        for bindings, expr in [
            (b"#let x : i32 = true;", b"x"),
            (b"#let x : bool = 1i32;", b"0i32"),
            (b"#let x = i32_eq 1i32 2i32;", b"x"),
            (b"", b"true"),
            (b"", b"(i32_add true 2i32)"),
            (b"", b"(#if false { true } #else { 0i32 })"),
            (b"", b"(#if i32_eq 1i32 false { 1i32 } #else { 2i32 })"),
        ]:
            with self.subTest(bindings=bindings, expr=expr):
                result = self.compile_felis(program(bindings, expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
                self.assertIn(b"scalar type mismatch at byte ", result.stderr)

    def test_scalar_builtins(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(expr):
            return template.replace(b"37i32", b"(" + expr + b")")

        cases = []
        for expr, status in [
            (b"i32_xor 40i32 2i32", 42),
            (b"i32_shl 21i32 33i32", 42),
            (b"i32_shr -2147483648i32 31i32", 1),
            (b"i32_shr -1i32 -3i32", 7),
            (b"i32_shr (i32_shl 42i32 24i32) 24i32", 42),
        ]:
            cases.append((expr, program(expr), status))
        for expr, status in [
            (b"bool_not true", 7),
            (b"bool_and true (bool_not false)", 42),
            (b"bool_or false (bool_and true false)", 7),
            (b"bool_or (i32_eq 1i32 2i32) (i32_gt 1i32 0i32)", 42),
            (b"bool_and false (i32_eq (i32_div 1i32 0i32) 0i32)", 7),
            (b"bool_or true (i32_eq (i32_div 1i32 0i32) 0i32)", 42),
            (b"bool_and true (i32_eq (i32_div 1i32 0i32) 0i32)", -signal.SIGFPE),
            (b"bool_or false (i32_eq (i32_div 1i32 0i32) 0i32)", -signal.SIGFPE),
        ]:
            cases.append((expr, program(b"#if " + expr + b" { 42i32 } #else { 7i32 }"), status))
        self.compare_programs(cases)
        for expr in [
            b"bool_not 1i32", b"bool_not true false", b"bool_and false missing",
            b"bool_or true 3i32", b"i32_shr false 1i32", b"i32_xor 1i32 true",
        ]:
            with self.subTest(expr=expr):
                source = template.replace(b"#let _", b"#let x = " + expr + b"; #let _")
                result = self.compile_felis(source)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_function_calls(self):
        recursive = (FIXTURES / "recursive.fe").read_bytes()
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(expr, helpers):
            return template.replace(b"37i32", b"(" + expr + b")") + helpers

        inc = b"#fn inc : (x : i32) -> i32 { i32_add x 1i32 }"
        twice = b"#fn twice : (x : i32) -> i32 { #let a = inc x; inc a }"
        positive = b"#fn positive : (x : i32) -> bool { i32_gt x 0i32 }"
        choose = b"#fn choose : (b : bool) -> i32 { #if b { 42i32 } #else { 0i32 } }"
        even = b"#fn even : (x : i32) -> bool { #if i32_eq x 0i32 { true } #else { odd (i32_sub x 1i32) } }"
        odd = b"#fn odd : (x : i32) -> bool { #if i32_eq x 0i32 { false } #else { even (i32_sub x 1i32) } }"
        self.compare_programs([
            ("recursive", recursive, 42),
            ("backward", program(b"twice 40i32", inc + twice), 42),
            ("forward", program(b"twice 40i32", twice + inc), 42),
            ("nested", program(b"choose (positive (inc 1i32))", positive + choose + inc), 42),
            ("mutual", program(b"choose (even 100i32)", even + odd + choose), 42),
            ("live-left", program(b"i32_add (inc 19i32) (inc 21i32)", inc), 42),
        ])
        for expr, helpers in [
            (b"inc true", inc), (b"inc 1i32 2i32", inc), (b"inc 1i32", inc + inc),
            (b"inc 1i32", inc + b"#fn bad : (x : bool) -> i32 { x }"),
            (b"inc 1i32", b"#fn inc : (x : i32) -> i32 { missing }"),
            (b"inc 1i32", b"#fn inc : (x : i32) -> i32 #with IO { x }"),
            (b"inc 1i32", inc + b"#fn main : (x : i32) -> i32 { x }"),
        ]:
            with self.subTest(expr=expr, helpers=helpers):
                result = self.compile_felis(program(expr, helpers))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_multiple_parameters(self):
        template = (FIXTURES / "locals-42.fe").read_bytes()
        diff = b"#fn diff : (a : i32) -> (b : i32) -> i32 { i32_sub a b }"
        choose = b"#fn choose : (a : i32) -> (yes : bool) -> (b : i32) -> i32 { #if yes { a } #else { b } }"
        cases = [("gcd", (FIXTURES / "gcd.fe").read_bytes(), 42)]
        for expr in [
            b"diff 49i32 7i32",
            b"diff y -10i32",
            b"choose 42i32 true 0i32",
            b"choose x (i32_gt x y) (i32_add x y)",
            b"diff (choose y true x) (diff 0i32 x)",
            b"i32_add x (choose x false (#if true { #let a = y; a } #else { x }))",
            b"i32_add (diff y x) (diff y 12i32)",
        ]:
            cases.append((expr, template.replace(b"i32_add x y", expr) + diff + choose, 42))
        self.compare_programs(cases)
        for expr in [
            b"diff x", b"diff x y x", b"choose x true", b"choose x x y",
            b"choose true x y", b"choose x false true", b"diff[x] y",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"i32_add x y", expr) + diff + choose)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_early_return(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(body):
            return (template.replace(b"37i32", b"(i32_add 2i32 (f 10i32 30i32))")
                    + b"#fn f : (x : i32) -> (y : i32) -> i32 { " + body + b" }")

        cases = []
        for body in [
            b"#return (i32_add x y);",
            b"#let n = i32_add x y; #if i32_lt x y { #return n; }; i32_div 1i32 0i32",
            b"#if i32_gt x y { #return 0i32; }; #return (i32_add x y);",
            b"#if i32_gt y x { #let a = y; #let b = x; #return (i32_add a b); }; 0i32",
            b"i32_add 1i32 (#if i32_gt y x { #return (i32_add x y); } #else { 0i32 })",
            b"#let a = x; #if i32_lt x y { #let b = y; #if true { #return (i32_add a b); }; #return 0i32; }; 1i32",
        ]:
            cases.append((body, program(body), 42))
        self.compare_programs(cases)
        for body in [
            b"#return true;", b"#return x; y", b"#if true { #return true; }; x",
            b"#if x { #return y; }; 1i32", b"#if true { y }; x",
        ]:
            with self.subTest(body=body):
                result = self.compile_felis(program(body))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_scalar_loops(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        cases = [("loop", (FIXTURES / "loop.fe").read_bytes(), 42)]
        for expr in [
            b"#loop { #break 42i32; }",
            b"#loop (x : i32 = 42i32) { #break x; }",
            b"i32_add 2i32 (#loop (i : i32 = 40i32) { #break i; })",
            b"#loop (a : i32 = 7i32) (b : i32 = 42i32) (done : bool = false) { "
            b"#if done { #break a; }; #continue b a true; }",
            b"#loop (i : i32 = 0i32) { #let next = i32_add i 1i32; "
            b"#if i32_eq i 2000000i32 { #break 42i32; }; #continue next; }",
            b"#loop (i : i32 = 0i32) { #let v = #loop (j : i32 = 0i32) { "
            b"#if i32_eq j 2i32 { #break (i32_add i j); }; #continue (i32_add j 1i32); }; "
            b"#if i32_eq v 42i32 { #break v; }; #continue v; }",
            b"#if (#loop { #break true; }) { 42i32 } #else { 1i32 }",
            b"#loop (i : i32 = 0i32) { #if i32_lt i 42i32 { #continue (i32_add i 1i32); }; #break i; }",
        ]:
            cases.append((expr, template.replace(b"37i32", b"(" + expr + b")"), 42))
        self.compare_programs(cases)
        for expr in [
            b"#loop (x : bool = 0i32) { #break 1i32; }",
            b"#loop (x : i32 = 1i32) (y : i32 = x) { #break y; }",
            b"#loop (x : i32 = 0i32) { #if true { #break x; }; #continue false; }",
            b"#loop (x : i32 = 0i32) { #if true { #break x; }; #continue; }",
            b"#loop { #if false { #break true; }; #break 42i32; }",
            b"#loop { #continue; }",
            b"#loop { #break; }",
            b"#loop { #break 1i32; 2i32 }",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"37i32", b"(" + expr + b")"))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_terminating_branches(self):
        # A loop body may end with a match or conditional when every arm
        # transfers control. The prefix runs before the branch.
        def program(body):
            return (
                b"#use std_core::io::IO;\n"
                b"#use std_core::option::Option;\n"
                b"#entrypoint main;\n"
                b"#fn f : (x : i32) -> i32 {\n"
                b"    #loop (i : i32 = 0i32) {\n"
                + body
                + b"\n    }\n}\n"
                b"#fn main : () #with IO {\n"
                b"    #let _ <- IO::sys_exit (f 42i32);\n"
                b"    ()\n}\n"
            )

        cases = [
            ("match-break", program(b"""        #match Option::some i32 x {
            Option::some _ n => { #break n; },
            Option::none _ => { #break 7i32; },
        };"""), 42),
            ("match-continue", program(b"""        #let next = i32_add i 1i32;
        #match Option::some i32 x {
            Option::some _ n => {
                #if i32_eq next n { #break n; };
                #continue next;
            },
            Option::none _ => { #break 3i32; },
        };"""), 42),
            ("conditional", program(b"""        #if i32_lt i x {
            #let next = i32_add i 1i32;
            #continue next;
        } #else {
            #break i;
        };"""), 42),
            ("return-in-match", program(b"""        #if i32_eq i x {
            #match Option::some i32 x {
                Option::some _ n => { #return n; },
                Option::none _ => { #break 1i32; },
            };
        } #else {
            #continue (i32_add i 1i32);
        };"""), 42),
        ]
        self.compare_programs(cases, standard_library=True)
        # The same branch forms still require a transfer in every arm.
        for name, body in [
            ("match-value", b"""        #match Option::some i32 x {
            Option::some _ n => { #break n; },
            Option::none _ => 7i32,
        };"""),
            ("conditional-else-missing", b"""        #if i32_eq i x {
            #break i;
        };"""),
            ("match-arm-type", b"""        #match Option::some i32 x {
            Option::some _ _ => { #break true; },
            Option::none _ => { #break 7i32; },
        };"""),
        ]:
            with self.subTest(name=name):
                result = self.compile_felis(program(body))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_bytes(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        cases = []
        for expr, status in [
            (b"255u8", 255),
            (b"0X02Au8", 42),
            (b"0xffu8", 255),
            (b"(u8_div 10u8 0u8)", -signal.SIGFPE),
            (b"(u8_from_i32 -1i32)", 255),
            (b"(u8_add 255u8 2u8)", 1),
            (b"(u8_sub 1u8 2u8)", 255),
            (b"(u8_mul 91u8 3u8)", 17),
            (b"(u8_div 255u8 5u8)", 51),
            (b"(u8_mod 255u8 2u8)", 1),
            (b"(#if u8_gt 250u8 1u8 { 42u8 } #else { 0u8 })", 42),
            (b"(#loop (n : u8 = 253u8) { #if u8_lt n 1u8 { #break n; }; "
             b"#continue (u8_add n 1u8); })", 0),
        ]:
            source = template.replace(b"37i32", b"(i32_from_u8 " + expr + b")")
            cases.append((expr, source, status))
        self.compare_programs(cases)
        for expr in [
            b"256u8", b"-1u8", b"-0u8", b"0x100u8", b"42 u8", b"i32_from_u8 1i32", b"u8_from_i32 true",
            b"u8_add 1u8 1i32", b"i32_eq 1u8 1u8", b"u8_from_i32 1u8",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"#let _", b"#let x = " + expr + b"; #let _"))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_long_values(self):
        imports = b"""
#use std_core::io::IO;
#use std_core::primitive::u64::u64;
#use std_core::primitive::u64::u64_add;
#use std_core::primitive::u64::u64_sub;
#use std_core::primitive::u64::u64_mul;
#use std_core::primitive::u64::u64_div;
#use std_core::primitive::u64::u64_mod;
#use std_core::primitive::u64::u64_xor;
#use std_core::primitive::u64::u64_shl;
#use std_core::primitive::u64::u64_shr;
#use std_core::primitive::u64::u64_eq;
#use std_core::primitive::u64::u64_lt;
#use std_core::primitive::u64::u64_lte;
#use std_core::primitive::u64::u64_gt;
#use std_core::primitive::u64::u64_gte;
#use std_core::primitive::u64::u64_from_i32;
#use std_core::primitive::u64::u64_from_u8;
#use std_core::primitive::u8::u8_from_u64;
#use std_core::primitive::u8::u8_from_i32;
#use std_core::primitive::i32::i32_from_u64;
#use std_core::primitive::i32::i32_from_u8;
"""
        template = imports + b"""
#entrypoint main;
#fn main : () #with IO {
    #let _ <- IO::sys_exit (EXPR);
    ()
}
"""
        cases = []
        for expr, status in [
            (b"i32_from_u64 42u64", 42),
            (b"i32_from_u64 0x2au64", 42),
            (b"i32_from_u64 (u64_shr 0x2a0000000000u64 40u64)", 42),
            (b"i32_from_u64 18446744073709551615u64", 255),
            (b"i32_from_u64 (u64_add 40u64 2u64)", 42),
            (b"i32_from_u64 (u64_sub 44u64 2u64)", 42),
            (b"i32_from_u64 (u64_mul 21u64 2u64)", 42),
            (b"i32_from_u64 (u64_div 84u64 2u64)", 42),
            (b"i32_from_u64 (u64_mod 85u64 43u64)", 42),
            (b"i32_from_u64 (u64_xor 40u64 2u64)", 42),
            (b"i32_from_u64 (u64_shl 21u64 1u64)", 42),
            (b"i32_from_u64 (u64_shr 84u64 1u64)", 42),
            (b"i32_from_u64 (u64_add 0xffffffffffffffffu64 2u64)", 1),
            (b"i32_from_u64 (u64_shr 8u64 64u64)", 8),
            (b"i32_from_u64 (u64_shr (u64_from_i32 -1i32) 32u64)", 255),
            (b"i32_from_u8 (u8_from_u64 0x12au64)", 42),
            (b"i32_from_u64 (u64_from_u8 (u8_from_i32 42i32))", 42),
            (b"i32_from_u64 (u64_div 8u64 0u64)", 101),
            (b"i32_from_u64 (u64_mod 8u64 0u64)", 101),
        ]:
            cases.append((expr, template.replace(b"EXPR", expr), status))
        for expr in [
            b"#if u64_gt 0xffffffffffffffffu64 1u64 { 42i32 } #else { 7i32 }",
            b"#if u64_lt 1u64 0xffffffffffffffffu64 { 42i32 } #else { 7i32 }",
            b"#if u64_eq 0x8000000000000000u64 0x8000000000000000u64 { 42i32 } #else { 7i32 }",
            b"#if u64_gte 1u64 1u64 { #if u64_lte 1u64 1u64 { 42i32 } #else { 7i32 } } #else { 7i32 }",
        ]:
            cases.append((expr, template.replace(b"EXPR", expr), 42))
        cases.append(("helpers", imports + b"""
#entrypoint main;
#fn inc : (x : u64) -> u64 { u64_add x 1u64 }
#fn count : (limit : u64) -> u64 {
    #loop (n : u64 = 0u64) {
        #if u64_lt n limit { #continue (inc n); };
        #break n;
    }
}
#fn main : () #with IO {
    #let total : u64 = count 42u64;
    #let _ <- IO::sys_exit (i32_from_u64 (inc total));
    ()
}
""", 43))
        self.compare_programs(cases, standard_library=True)
        for expr in [
            b"i32_from_u64 -1u64",
            b"i32_from_u64 18446744073709551616u64",
            b"i32_from_u64 0x10000000000000000u64",
            b"i32_from_u64 12 u64",
            b"i32_from_u64 (u64_add 1u64 1i32)",
            b"i32_from_u64 (u64_add true 1u64)",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"EXPR", expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        annotated = template.replace(b"    #let _ <", b"    #let x : u64 = 1i32;\n    #let _ <")
        result = self.compile_felis(annotated)
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        self.assertIn(b"scalar type mismatch at byte ", result.stderr)

    def test_enum_matches(self):
        head = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#type Color : Type[0] {
    #pub red : Color,
    #pub green : Color,
    #pub blue : Color,
}
#type Shape : Type[0] {
    #pub circle : Shape,
    #pub square : Shape,
}
#entrypoint main;
"""
        code = b"""
#fn color_code : (c : Color) -> i32 {
    #match c {
        Color::red => 40i32,
        Color::green => 41i32,
        Color::blue => 42i32,
    }
}
"""
        main = b"""
#fn main : () #with IO {
    #let _ <- IO::sys_exit (EXPR);
    ()
}
"""

        def program(expr, setup=b"", extra=b""):
            return (head + code + extra
                    + main.replace(b"    #let _ <- IO::sys_exit",
                                   setup + b"    #let _ <- IO::sys_exit")
                    .replace(b"EXPR", expr))

        cases = [
            ("constant", program(b"color_code Color::blue"), 42),
            ("parameter", program(b"color_code Color::red"), 40),
            ("shadow", program(
                b"color_code c",
                b"    #let c = Color::blue;\n    #let c = Color::green;\n",
            ), 41),
            ("annotated", program(
                b"color_code c", b"    #let c : Color = Color::blue;\n"
            ), 42),
        ]
        cases.append(("wildcard", head + code + b"""
#fn is_red : (c : Color) -> bool {
    #match c {
        Color::red => true,
        _ => false,
    }
}
#fn main : () #with IO {
    #let _ <- IO::sys_exit (#if is_red Color::green { 7i32 } #else { 42i32 });
    ()
}
""", 42))
        cases.append(("order", program(
            b"#match Color::blue { Color::blue => 42i32, Color::red => 1i32, Color::green => 2i32, }"
        ), 42))
        cases.append(("block", program(
            b"#match c { Color::red => { #let y = 42i32; y }, _ => 7i32, }",
            b"    #let c = Color::red;\n",
        ), 42))
        cases.append(("helper", head + code + b"""
#fn pick : (c : Color) -> Color { c }
#fn main : () #with IO {
    #let _ <- IO::sys_exit (color_code (pick Color::green));
    ()
}
""", 41))
        cases.append(("loop", program(
            b"#loop (n : i32 = 0i32) (c : Color = Color::red) { "
            b"#if i32_gt n 40i32 { #break n; }; "
            b"#continue (i32_add n (color_code c)) Color::blue; }"
        ), 82))
        cases.append(("nested", program(
            b"#match Color::blue { Color::green => 1i32, Color::blue => "
            b"#match Color::red { Color::red => 42i32, _ => 0i32, }, _ => 2i32, }"
        ), 42))
        cases.append(("bytes", program(
            b"#match Color::blue { Color::red => static_bytes_len \"a\", _ => static_bytes_len \"xyz\", }"
        ), 3))
        cases.append(("option", program(
            b"#match o { Option::some _ x => x, Option::none _ => 7i32, }",
            b"    #let o = #match Color::blue { Color::red => Option::some i32 1i32, "
            b"_ => Option::some i32 42i32, };\n",
        ), 42))
        self.compare_programs(cases, standard_library=True)

        negative = [
            ("missing", b"#match Color::red { Color::red => 42i32, }"),
            ("duplicate", b"#match Color::red { Color::red => 42i32, Color::red => 7i32, _ => 1i32, }"),
            ("early-wildcard", b"#match Color::red { _ => 42i32, Color::green => 1i32, }"),
            ("wrong-enum", b"#match Color::red { Color::red => 42i32, Shape::square => 1i32, }"),
            ("unknown", b"#match Color::red { Color::red => 42i32, Color::purple => 1i32, _ => 0i32, }"),
            ("payload", b"#match Color::red { Color::red _ => 42i32, Color::green => 1i32, }"),
            ("integer", b"#match 1i32 { Color::red => 42i32, _ => 1i32, }"),
        ]
        for name, expr in negative:
            with self.subTest(name=name):
                source = program(b"x", b"    #let x = " + expr + b";\n")
                result = self.compile_felis(source)
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        declared = head + b"""
#fn color_code : (c : Color) -> i32 { #match c { Color::red => 42i32, Color::green => 7i32, Color::blue => 1i32, } }
#entrypoint main;
#fn main : () #with IO {
    #let _ <- IO::sys_exit (color_code Shape::square);
    ()
}
"""
        result = self.compile_felis(declared)
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        annotated = program(b"color_code (Color::red)").replace(
            b"    #let _ <- IO::sys_exit",
            b"    #let c : Shape = Color::red;\n    #let _ <- IO::sys_exit",
        )
        result = self.compile_felis(annotated)
        self.assertEqual((result.returncode, result.stdout), (1, b""))
        self.assertIn(b"scalar type mismatch at byte ", result.stderr)

    def test_compiler_enum_functions(self):
        # Compile the compiler's own TermKind match with the parser's real
        # declaration. Every member is nullary, so no payload is needed.
        parser = (PUBLIC_ROOT / "std/std_felis_parser/src/lib.fe").read_bytes()
        limits = (WORKSPACE / "compiler/src/limits.fe").read_bytes()
        start = parser.index(b"#pub #type TermKind")
        declaration = parser[start:parser.index(b"\n}\n", start) + 3]
        cost = limits[limits.index(b"#fn cost"):limits.index(b"#pub #fn excessive_depth")]
        driver = b"""
#use std_core::io::IO;
#entrypoint main;
#fn main : () #with IO {
    #let a = cost TermKind::application;
    #let b = cost TermKind::block;
    #let c = cost TermKind::loop_expression;
    #let d = cost TermKind::match_expression;
    #let e = cost TermKind::group;
    #let f = cost TermKind::conditional;
    #let g = cost TermKind::arrow;
    #let zero = i32_add (cost TermKind::name) (cost TermKind::unit);
    #let n = i32_add (i32_add a (i32_add b c))
        (i32_add (i32_add d (i32_add e f)) (i32_add g zero));
    #let _ <- IO::sys_exit n;
    ()
}
"""
        patterns = (WORKSPACE / "compiler/src/patterns.fe").read_bytes()
        wildcard = patterns[patterns.index(b"#fn wildcard "):patterns.index(b"// Constructor patterns")]
        span = parser[parser.index(b"#pub #struct Span "):parser.index(b"#pub #type TokenKind ")]
        node = parser[parser.index(b"#pub #struct TermNode "):parser.index(b"#pub #type TermErrorKind ")]
        through = parser[parser.index(b"#fn span_through "):parser.index(b"#fn declaration_fail ")]
        node_driver = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#entrypoint main;
#fn main : () #with IO {
    #let node = TermNode {
        kind = TermKind::wildcard,
        span = span_through (Span { source_id = 0i32, start = 20i32, end = 21i32 })
            (Span { source_id = 0i32, start = 39i32, end = 40i32 }),
        left = Option::some i32 2i32, right = Option::none i32,
    };
    #let ok = wildcard node;
    #let TermNode {
        left = left, right = _, kind = _,
        span = Span { start = _, source_id = _, end = offset },
    } = node;
    #let n = #match left { Option::some _ x => i32_add offset x, Option::none _ => 0i32, };
    #let _ <- IO::sys_exit (#if ok { n } #else { 1i32 });
    ()
}
"""
        self.compare_programs([
            ("term-node", declaration + span + node + through + wildcard + node_driver, 42),
        ], standard_library=True)
        state = (WORKSPACE / "compiler/src/state.fe").read_bytes()
        scalar = state[state.index(b"#pub #type Scalar"):state.index(b"#pub #fn scalar_id")]
        scalar_id = state[state.index(b"#pub #fn scalar_id"):state.index(b"#pub #fn scalar_at")]
        scalar_at = state[state.index(b"#pub #fn scalar_at"):state.index(b"#pub #fn optional")]
        optional = state[state.index(b"#pub #fn optional"):state.index(b"#pub #fn payload")]
        payload = state[state.index(b"#pub #fn payload"):state.index(b"#pub #type ErrorKind")]
        tags = b"""
#fn check : (s : Scalar) -> i32 {
    #match s {
        Scalar::signed => 0i32,
        Scalar::truth => 1i32,
        Scalar::byte => 2i32,
        Scalar::optional_signed => 3i32,
        Scalar::optional_truth => 4i32,
        Scalar::optional_byte => 5i32,
        Scalar::bytes => 6i32,
        Scalar::optional_bytes => 7i32,
        Scalar::descriptor => 8i32,
        Scalar::unit => 9i32,
        Scalar::long => 10i32,
        Scalar::enumeration id => i32_add 100i32 id,
        Scalar::optional_enumeration id => i32_add 200i32 id,
        Scalar::record id => i32_add 300i32 id,
        Scalar::optional_record id => i32_add 400i32 id,
        Scalar::pair layout => i32_add 500i32 layout,
        Scalar::optional_pair layout => i32_add 600i32 layout,
    }
}
"""
        scalar_driver = b"""
#use std_core::io::IO;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_div;
#use std_core::primitive::i32::i32_mod;
#use std_core::primitive::i32::i32_gte;
#use std_core::primitive::bool::bool_and;
#entrypoint main;
""" + tags + b"""
#fn main : () #with IO {
    #let a = i32_eq (check (scalar_at 2i32)) 2i32;
    #let b = i32_eq (scalar_id Scalar::long) 10i32;
    #let c = i32_eq (scalar_id (Scalar::enumeration 5i32)) 42i32;
    #let d = i32_eq (check (scalar_at 42i32)) 105i32;
    #let e = i32_eq (check (scalar_at 43i32)) 205i32;
    #let ok = bool_and a (bool_and b (bool_and c (bool_and d e)));
    #let _ <- IO::sys_exit (#if ok { 42i32 } #else { 7i32 });
    ()
}
"""
        option_driver = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::bool::bool_and;
#entrypoint main;
#fn first : (s : Scalar) -> i32 {
    #match s {
        Scalar::signed => 1i32,
        Scalar::optional_signed => 2i32,
        Scalar::enumeration id => i32_add 100i32 id,
        _ => 9i32,
    }
}
#fn read : (o : Option Scalar) -> i32 {
    #match o {
        Option::some _ s => first s,
        Option::none _ => 7i32,
    }
}
#fn main : () #with IO {
    #let a = i32_eq (read (optional Scalar::signed)) 2i32;
    #let b = i32_eq (read (optional (Scalar::enumeration 3i32))) 9i32;
    #let c = i32_eq (read (optional Scalar::descriptor)) 7i32;
    #let d = i32_eq (read (payload Scalar::optional_signed)) 1i32;
    #let e = i32_eq (read (payload (Scalar::optional_enumeration 4i32))) 104i32;
    #let f = i32_eq (read (payload Scalar::signed)) 7i32;
    #let ok = bool_and a (bool_and b (bool_and c (bool_and d (bool_and e f))));
    #let _ <- IO::sys_exit (#if ok { 42i32 } #else { 7i32 });
    ()
}
"""
        self.compare_programs([("cost", declaration + cost + driver, 7)])
        ir = (WORKSPACE / "compiler/src/ir.fe").read_bytes()
        start = ir.index(b"#pub #type Instruction")
        instructions = ir[start:ir.index(b"\n}\n", start) + 3]
        decode = ir[ir.index(b"#fn decode"):ir.index(
            b"#use std_core::primitive::u8::u8_from_i32;")]
        elf = (WORKSPACE / "compiler/src/elf.fe").read_bytes()
        widths = elf[elf.index(b"#fn binary "):elf.index(b"#fn emit_step ")]
        width_driver = b"""
#use std_core::io::IO;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::u64::u64_eq;
#entrypoint main;
#fn main : () #with IO {
    #let (size, bits) = binary Instruction::rem;
    #let a = width Instruction::add;
    #let b = width (Instruction::constant 77i32);
    #let c = width Instruction::long_rem;
    #let n = i32_add (i32_add a b) (i32_add size c);
    #let _ <- IO::sys_exit (#if u64_eq bits 0xd089f9f799u64 { n } #else { 0i32 });
    ()
}
"""
        self.compare_programs([("width", instructions + widths + width_driver, 43)],
                              standard_library=True)
        decode_driver = b"""
#use std_core::io::IO;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#entrypoint main;
#fn probe : (op : Instruction) -> i32 {
    #match op {
        Instruction::constant n => i32_add n 200i32,
        Instruction::load n => n,
        Instruction::compare cc => cc,
        Instruction::long_compare cc => cc,
        Instruction::ret n => n,
        _ => 7i32,
    }
}
#fn main : () #with IO {
    #let a = probe (decode 0i32 40i32);
    #let b = probe (decode 1i32 2i32);
    #let c = probe (decode 7i32 2i32);
    #let d = probe (decode 45i32 2i32);
    #let e = probe (decode 999i32 0i32);
    #let n = i32_add a (i32_add b (i32_add c (i32_add d e)));
    #let _ <- IO::sys_exit n;
    ()
}
"""
        self.compare_programs([("decode", instructions + decode + decode_driver, 253)])
        error_kind = state[state.index(b"#pub #type ErrorKind"):state.index(b"#pub #struct Diagnostic")]
        diagnostic = state[state.index(b"#pub #struct Diagnostic"):state.index(
            b"#pub #struct LoopInfo")]
        error_at = state[state.index(b"#pub #fn error_at"):state.index(b"#pub #fn bad")]
        error_driver = b"""
#use std_core::io::IO;
#use std_core::primitive::i32::i32_add;
#entrypoint main;
#fn kind_id : (k : ErrorKind) -> i32 {
    #match k {
        ErrorKind::syntax => 1i32,
        _ => 0i32,
    }
}
#fn main : () #with IO {
    #let d = error_at ErrorKind::syntax 41i32;
    #let n = i32_add (kind_id d.kind) d.byte_offset;
    #let _ <- IO::sys_exit n;
    ()
}
"""
        self.compare_programs([
            ("diagnostic", error_kind + diagnostic + error_at + error_driver, 42),
        ], standard_library=True)
        self.compare_programs([
            ("scalar", scalar + scalar_id + scalar_at + scalar_driver, 42),
            ("optional", scalar + optional + payload + option_driver, 42),
        ], standard_library=True)

    def test_payload_enums(self):
        base = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#type Box : Type[0] {
    #pub empty : Box,
    #pub wrap : i32 -> Box,
    #pub flag : bool -> Box,
    #pub byte : u8 -> Box,
}
#entrypoint main;
"""
        code = b"""
#fn code : (b : Box) -> i32 {
    #match b {
        Box::empty => 1i32,
        Box::wrap x => x,
        Box::flag f => #if f { 41i32 } #else { 2i32 },
        Box::byte v => i32_from_u8 v,
    }
}
"""
        head = base + code

        def program(expr, setup=b""):
            return head + b"""
#fn main : () #with IO {
""" + setup + b"""
    #let _ <- IO::sys_exit (""" + expr + b""");
    ()
}
"""

        cases = [
            ("wrap", program(b"code (Box::wrap 42i32)"), 42),
            ("negative", program(b"code (Box::wrap -1i32)", b"    #let b = Box::wrap -1i32;\n"), 255),
            ("zero-payload", program(b"code (Box::wrap 0i32)"), 0),
            ("bool-payload", program(b"code (Box::flag true)"), 41),
            ("byte-payload", program(b"code (Box::byte 42u8)"), 42),
            ("payload-wild", base + b"""
#fn code : (b : Box) -> i32 {
    #match b {
        Box::empty => 1i32,
        Box::wrap _ => 42i32,
        Box::flag _ => 2i32,
        Box::byte _ => 3i32,
    }
}
#fn main : () #with IO {
    #let _ <- IO::sys_exit (code (Box::wrap 7i32));
    ()
}
""", 42),
            ("option-payload", program(
                b"#match Option::some Box (Box::wrap 42i32) "
                b"{ Option::some _ b => code b, Option::none _ => 7i32, }"
            ), 42),
            ("option-none", program(
                b"#match Option::none Box { Option::some _ b => code b, Option::none _ => 42i32, }"
            ), 42),
        ]
        self.compare_programs(cases, standard_library=True)

        negatives = [
            ("nullary-arg", b"Box::empty 1i32"),
            ("bare-payload", b"Box::wrap"),
            ("payload-missing-arg", b"#match Box::empty { Box::wrap => 1i32, _ => 2i32, }"),
            ("nullary-pattern-arg", b"#match Box::empty { Box::empty x => x, _ => 2i32, }"),
            ("two-args", b"#match Box::empty { Box::wrap a b => a, _ => 2i32, }"),
            ("wrong-payload", b"code (Box::wrap true)"),
            ("missing-variant", b"#match Box::empty { Box::empty => 1i32, Box::wrap x => x, }"),
        ]
        for name, expr in negatives:
            with self.subTest(name=name):
                result = self.compile_felis(program(expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

        for ty, value in [(b"(i32, bool)", b"(42i32, true)"), (b"u64", b"42u64")]:
            with self.subTest(ty=ty):
                source = (b"#use std_core::io::IO; #type Large : Type[0] { #pub wrap : "
                          + ty + b" -> Large, } #entrypoint main; #fn main : () #with IO { "
                          b"#let v = Large::wrap " + value + b"; #let _ <- IO::sys_exit 0i32; () }")
                result = self.compile_felis(source)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_enum_differential(self):
        # Deterministic differential check over generated enum shapes.
        rng = random.Random(20261221)
        cases = []
        for case in range(40):
            count = rng.randint(1, 6)
            variants = []
            for index in range(count):
                kind = rng.choice(["empty", "i32", "bool", "u8"])
                variants.append((f"v{index}", kind))
            declaration = [b"#type Mix : Type[0] {\n"]
            for name, kind in variants:
                argument = {"empty": b"", "i32": b" i32 ->", "bool": b" bool ->",
                            "u8": b" u8 ->"}[kind]
                declaration.append(f"    #pub {name} :{argument.decode()} Mix,\n".encode())
            declaration.append(b"}\n")
            wildcard = rng.random() < 0.3
            order = list(range(len(variants)))
            rng.shuffle(order)
            arms = []
            for position, index in enumerate(order):
                name, kind = variants[index]
                if wildcard and position == len(order) - 1:
                    arms.append(b"        _ => 1i32,\n")
                    continue
                if kind == "empty":
                    body = f"{100 + index}i32"
                elif kind == "i32":
                    body = f"i32_add n {200 + index}i32"
                elif kind == "bool":
                    body = f"#if b {{ {300 + index}i32 }} #else {{ 0i32 }}"
                else:
                    body = f"i32_add (i32_from_u8 w) {400 + index}i32"
                pattern = {"empty": f"Mix::{name}", "i32": f"Mix::{name} n",
                           "bool": f"Mix::{name} b", "u8": f"Mix::{name} w"}[kind]
                arms.append(f"        {pattern} => {body},\n".encode())
            function = b"#fn probe : (m : Mix) -> i32 {\n    #match m {\n" + b"".join(arms) + b"    }\n}\n"
            statements = []
            for name, kind in variants:
                if kind == "empty":
                    statements.append(f"    #let s = i32_add s (probe (Mix::{name}));\n".encode())
                elif kind == "i32":
                    value = rng.choice([0, 1, 7, 42, -1, -13])
                    statements.append(f"    #let s = i32_add s (probe (Mix::{name} {value}i32));\n".encode())
                elif kind == "bool":
                    value = rng.choice(["true", "false"])
                    statements.append(f"    #let s = i32_add s (probe (Mix::{name} {value}));\n".encode())
                else:
                    value = rng.randint(0, 255)
                    statements.append(f"    #let s = i32_add s (probe (Mix::{name} {value}u8));\n".encode())
            option = b""
            nullary = [name for name, kind in variants if kind == "empty"]
            if nullary and rng.random() < 0.4:
                chosen = rng.choice(nullary)
                option = (f"    #let s = i32_add s (#match Option::some Mix (Mix::{chosen}) "
                          "{ Option::some _ m => probe m, Option::none _ => 0i32, });\n").encode()
            source = (b"#use std_core::io::IO;\n#use std_core::option::Option;\n"
                      + b"".join(declaration) + function
                      + b"#entrypoint main;\n#fn main : () #with IO {\n"
                      + b"    #let s = 0i32;\n" + b"".join(statements) + option
                      + b"    #let _ <- IO::sys_exit s;\n    ()\n}\n")
            cases.append((f"case-{case}", source, None))
        self.compare_programs(cases, standard_library=True)

    def test_nested_lowering(self):
        # Exercise recursive call paths that previously exhausted an 8 MiB stack.
        template = (FIXTURES / "exit-37.fe").read_bytes()
        cases = []
        for name, depth, wrapper, helper in [
            ("nested-pairs", 14, b"(first (@, 0i32))",
             b"#fn first : (p : (i32, i32)) -> i32 { #let (a, _) = p; a }"),
            ("nested-casts", 10, b"(i32_from_u8 (u8_from_i32 @))", b""),
            ("nested-loops", 5, b"#loop (i : i32 = 0i32) { #let n = @; #break n; }", b""),
        ]:
            expr = b"42i32"
            for _ in range(depth):
                expr = wrapper.replace(b"@", expr)
            cases.append((name, template.replace(b"37i32", b"(" + expr + b")") + helper, 42))
        self.compare_programs(cases)

    def test_pairs(self):
        base = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#use std_core::primitive::u64::u64_eq;
#struct Point : Type[0] { #pub x : i32, #pub y : i32, }
#entrypoint main;
"""

        def program(body, helpers=b""):
            return (base + helpers + b"#fn main : () #with IO { " + body
                    + b" #let _ <- IO::sys_exit n; () }")

        self.compare_programs([
            ("pair-argument", program(
                b"#let p : (i32, u64) = make 40i32; #let n = read p;",
                b"#fn make : (x : i32) -> (i32, u64) { (x, 0x100000002u64) } "
                b"#fn read : (p : (i32, u64)) -> i32 { #let (a, b) = p; "
                b"#if u64_eq b 0x100000002u64 { i32_add a 2i32 } #else { 0i32 } } ",
            ), 42),
            ("pair-loop", program(
                b"#let n = #loop (p : (i32, i32) = (0i32, 7i32)) { #let (x, y) = p; "
                b"#if i32_eq x 42i32 { #break x; }; #continue (i32_add x y, y); };",
            ), 42),
            ("pair-return", program(
                b"#let (n, _) = take 42i32;",
                b"#fn take : (x : i32) -> (i32, bool) { "
                b"#if i32_eq x 42i32 { #return (x, true); }; (0i32, false) } ",
            ), 42),
            ("pair-field", program(
                b"#let P { pair = (n, _) } = P { pair = (42i32, false) };",
                b"#struct P : Type[0] { #pub pair : (i32, bool), } ",
            ), 42),
            ("pair-match", program(
                b"#let (n, _) = #match Option::some i32 42i32 { "
                b"Option::some _ a => (a, true), _ => (0i32, false), };",
            ), 42),
            ("pair-branch", program(
                b"#let x = 40i32; #let (x, y) = #if true { (x, 2i32) } #else { (0i32, 0i32) }; "
                b"#let n = i32_add x y;",
            ), 42),
            ("pair-record", program(
                b"#let pair = (Point { x = 40i32, y = 1i32 }, Option::some i32 2i32); "
                b"#let (Point { x = a, y = _ }, opt) = pair; "
                b"#let n = #match opt { Option::some _ b => i32_add a b, Option::none _ => 0i32, };",
            ), 42),
            ("pair-annotation", program(
                b"#let (x, y) : (i32, bool) = (42i32, true); #let n = #if y { x } #else { 0i32 };",
            ), 42),
            ("pair-option", program(
                b"#let opt : Option (Point, i32) = make 40i32; "
                b"#let x = 3i32; "
                b"#let v = #match opt { Option::some _ (Point { x = x, y = _ }, y) => i32_sub x y, "
                b"Option::none _ => 0i32, }; #let n = i32_add v x;",
                b"#fn make : (v : i32) -> Option (Point, i32) { "
                b"Option::some (Point, i32) (Point { x = v, y = 0i32 }, 1i32) } ",
            ), 42),
            ("pair-none", program(
                b"#let n = #match Option::none (i32, bool) { Option::none _ => 42i32, "
                b"Option::some _ (x, _) => x, };",
            ), 42),
            ("pair-local", program(
                b"#let (x, y) = (#if true { #let a = 40i32; a } #else { 1i32 }, "
                b"#match Option::some i32 2i32 { Option::some _ b => b, Option::none _ => 0i32, }); "
                b"#let n = i32_add x y;",
            ), 42),
            ("pair-wildcard", program(
                b"#let (_, n) = (true, 42i32);",
            ), 42),
        ], standard_library=True)
        for body in [
            b"#let (a, b) = 1i32;",
            b"#let (a, b) : (i32, bool) = (1i32, 2i32);",
            b"#let x = #match Option::none i32 { Option::some _ (a, b) => a, _ => 0i32, };",
            b"#let x = #match Option::none (i32, i32) { Option::some _ (a, a) => a, _ => 0i32, };",
            b"#let (a, a) = (1i32, true);",
            b"#let (a, b, c) = (1i32, 2i32);",
            b"#let p = (1i32, 2i32, 3i32);",
            b"#let p = (1i32, (2i32, 3i32));",
            b"#let p : (i32, bool) = (true, 1i32);",
            b"#let p = #if true { (1i32, true) } #else { (1i32, 2i32) };",
            b"#let (a, b) = (1i32, true); #let c = i32_add a b;",
            b"#let (Point { x = a, y = _ }, a) = (Point { x = 0i32, y = 1i32 }, 2i32);",
        ]:
            with self.subTest(body=body):
                result = self.compile_felis(program(body + b" #let n = 0i32;"))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_structs(self):
        base = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#struct Point : Type[0] {
    #pub x : i32,
    #pub y : i32,
}
#struct Line : Type[0] {
    #pub a : Point,
    #pub b : Point,
}
#entrypoint main;
"""

        def program(expr, setup=b""):
            return base + b"""
#fn main : () #with IO {
""" + setup + b"""
    #let _ <- IO::sys_exit (""" + expr + b""");
    ()
}
"""

        cases = [
            ("literal", program(b"i32_add (Point { x = 40i32, y = 2i32 }).x "
                                b"(Point { x = 1i32, y = 1i32 }).y"), 41),
            ("parameter", base + b"""
#fn sum : (p : Point) -> i32 { i32_add p.x p.y }
#fn main : () #with IO {
    #let p = Point { y = 2i32, x = 40i32 };
    #let _ <- IO::sys_exit (sum p);
    ()
}
""", 42),
            ("return", base + b"""
#fn mk : (x : i32) -> Point { Point { x = x, y = 1i32 } }
#fn main : () #with IO {
    #let _ <- IO::sys_exit ((mk 41i32).x);
    ()
}
""", 41),
            ("nested", base + b"""
#fn width : (l : Line) -> i32 { i32_sub l.b.x l.a.x }
#fn main : () #with IO {
    #let l = Line { b = Point { x = 42i32, y = 0i32 }, a = Point { x = 0i32, y = 1i32 } };
    #let _ <- IO::sys_exit (width l);
    ()
}
""", 42),
            ("option", program(
                b"#match Option::some Point (Point { x = 42i32, y = 0i32 }) "
                b"{ Option::some _ p => p.x, Option::none _ => 7i32, }"
            ), 42),
            ("option-none", program(
                b"#match Option::none Point { Option::some _ p => p.x, Option::none _ => 42i32, }"
            ), 42),
            ("shadow", program(
                b"i32_add p.x p.y",
                b"    #let p = Point { x = 1i32, y = 1i32 };\n"
                b"    #let p = Point { y = 2i32, x = 40i32 };\n",
            ), 42),
            ("field-local", program(
                b"i32_add p.x p.y",
                b"#let p = Point { x = #if true { #let a = 40i32; a } #else { 0i32 }, "
                b"y = #match Option::some i32 2i32 { Option::some _ b => b, Option::none _ => 0i32, } };",
            ), 42),
            ("destructure-annotation", program(
                b"i32_add a b",
                b"#let Point { x = a, y = b } : Point = Point { x = 1i32, y = 41i32 };",
            ), 42),
            ("destructure-option", program(
                b"#match Option::some Point (Point { x = 42i32, y = 0i32 }) "
                b"{ Option::some _ Point { x = x, y = _ } => x, Option::none _ => 0i32, }",
            ), 42),
            ("destructure", program(
                b"i32_add a b",
                b"    #let a = 40i32;\n"
                b"    #let Point { y = b, x = a } = Point { x = a, y = 2i32 };\n",
            ), 42),
            ("destructure-nested", program(
                b"i32_sub end start",
                b"    #let Line { a = Point { y = _, x = start }, b = Point { x = end, y = _ } }"
                b" = Line { b = Point { x = 43i32, y = 7i32 }, a = Point { x = 1i32, y = 8i32 } };\n",
            ), 42),
            ("destructure-scope", program(
                b"i32_add x n",
                b"    #let x = 2i32;\n"
                b"    #let n = #if true { #let Point { x = x, y = _ } = "
                b"Point { x = 40i32, y = 0i32 }; x } #else { 0i32 };\n",
            ), 42),
            ("destructure-loop", program(
                b"#loop (i : i32 = 0i32) { "
                b"#let Point { x = n, y = step } = Point { x = i, y = 7i32 }; "
                b"#if i32_eq n 42i32 { #break n; }; #continue (i32_add n step); }",
            ), 42),
        ]
        self.compare_programs(cases, standard_library=True)

        negatives = [
            ("unknown-field", b"Point { x = 1i32, z = 2i32 }"),
            ("missing-field", b"Point { x = 1i32 }"),
            ("duplicate-field", b"Point { x = 1i32, x = 2i32, y = 3i32 }"),
            ("wrong-type", b"Point { x = true, y = 2i32 }"),
            ("field-on-int", b"(1i32).x"),
            ("field-on-enum", b"#match Point { x = 1i32, y = 2i32 }"),
        ]
        for name, expr in negatives:
            with self.subTest(name=name):
                result = self.compile_felis(program(expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        for pattern in [
            b"Point { x = a }",
            b"Point { x = a, x = b }",
            b"Point { x = a, z = b }",
            b"Point { x = a, y = a }",
            b"Point { x = Point { x = a, y = b }, y = _ }",
            b"Line { a = _, b = _ }",
            b"Missing { x = _, y = _ }",
        ]:
            with self.subTest(pattern=pattern):
                setup = b"#let " + pattern + b" = Point { x = 1i32, y = 2i32 };"
                result = self.compile_felis(program(b"0i32", setup))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        too_many = b"""
#use std_core::io::IO;
#struct Wide : Type[0] {
""" + b"".join(f"    #pub f{i} : i32,\n".encode() for i in range(17)) + b"""
}
#entrypoint main;
#fn main : () #with IO {
    #let w = Wide {
""" + b"".join(f"        f{i} = {i}i32,\n".encode() for i in range(17)) + b"""
    };
    #let _ <- IO::sys_exit w.f0;
    ()
}
"""
        result = self.compile_felis(too_many)
        self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_compiler_byte_decoders(self):
        # Feed every byte value through argc, including NUL and non-UTF-8
        # values, without adding a string parser to the test program.
        compiler = WORKSPACE / "compiler/src"
        builtins = (compiler / "builtins.fe").read_bytes()
        strings = (compiler / "strings.fe").read_bytes()
        digits = builtins[builtins.index(b"#fn digit_value "):builtins.index(b"#pub #fn byte_literal ")]
        escapes = strings[strings.index(b"#fn escape "):strings.index(b"#pub #fn literal ")]
        template = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #let n = i32_sub argc 1i32;
    #let _ <- IO::sys_exit (EXPR);
    ()
}
"""
        escape_values = {ord(k): v for k, v in zip("nrt0\\\"'", b"\n\r\t\0\\\"'", strict=True)}
        for label, definition, expr in [
            ("digit_value", digits, b"digit_value n"),
            ("escape", escapes, b"#match escape (u8_from_i32 n) { Option::some _ b => i32_from_u8 b, _ => -1i32, }"),
        ]:
            source = definition + template.replace(b"EXPR", expr)
            compiled = self.compile_felis(source)
            self.assertEqual((compiled.returncode, compiled.stderr), (0, b""))
            self.assertEqual(self.compile_felis(source).stdout, compiled.stdout)
            self.check_headers(compiled.stdout)
            binary = self.work / label
            binary.write_bytes(compiled.stdout)
            binary.chmod(0o700)
            rust, reference = self.compile_rust(standard_library=True)
            self.assertEqual(rust.returncode, 0, rust.stderr)
            for value in range(256):
                with self.subTest(decoder=label, value=value):
                    if label == "escape":
                        status = escape_values.get(value, 255)
                    else:
                        status = b"0123456789abcdef".find(bytes([value]).lower()) & 255
                    args = ["x"] * value
                    expected = (status, b"", b"")
                    self.assertEqual(self.execute(reference, *args), expected)
                    self.assertEqual(self.execute(binary, *args), expected)

    def test_library_predicates(self):
        # Compile the actual scalar definitions without translating them
        # or depending on the stage-0 package loader in stage 1.
        ascii_src = (PUBLIC_ROOT / "std/std_core/src/ascii.fe").read_bytes()
        lexer_src = (PUBLIC_ROOT / "std/std_felis_parser/src/lib.fe").read_bytes()
        imports = ascii_src[:ascii_src.index(b"#use std_core::option::Option;")]
        ascii_body = ascii_src[ascii_src.index(b"#fn ascii_is_digit "):ascii_src.index(b"#fn ascii_decimal_value ")]
        lexer_body = lexer_src[lexer_src.index(b"#fn between "):lexer_src.index(b"#fn matches ")]
        program = imports + ascii_body + lexer_body + b"""
#use std_core::io::IO;
#use std_core::primitive::u8::u8_from_i32;
#entrypoint main;
#fn main : () #with IO {
    #let status = #loop (i : i32 = 0i32) {
        #if i32_eq i 256i32 { #break 42i32; };
        #let b : u8 = u8_from_i32 i;
        #let a = ascii_is_alphanumeric b;
        #let w = word i;
        #let expected = bool_or a (bool_or (i32_eq i 45i32) (i32_eq i 95i32));
        #if w { #if bool_not expected { #break 1i32; }; #continue (i32_add i 1i32); };
        #if expected { #break 2i32; };
        #continue (i32_add i 1i32);
    };
    #let ok = bool_and (space 12288i32) (bool_and (hex 70i32) (bool_not (hex 71i32)));
    #let lower = ascii_to_lower 65u8;
    #let valid = bool_and (u8_eq (ascii_to_upper lower) 65u8) (ascii_is_whitespace 10u8);
    #let _ <- IO::sys_exit (#if bool_and ok valid { status } #else { 3i32 });
    ()
}
"""
        self.compare_programs([("ascii-and-lexer", program, 42)])

    def test_option_matches(self):
        ascii_src = (PUBLIC_ROOT / "std/std_core/src/ascii.fe").read_bytes()
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(expr):
            return b"#use std_core::option::Option;\n" + template.replace(b"37i32", b"(" + expr + b")")

        cases = []
        for expr, status in [
            (b"#match Option::some i32 0i32 { Option::some _ x => x, Option::none _ => 1i32, }", 0),
            (b"#match Option::some i32 -3i32 { Option::none _ => 7i32, Option::some _ n => n, }", 253),
            (b"#match Option::none i32 { Option::some _ x => i32_div x 0i32, _ => 42i32, }", 42),
            (b"#match Option::some u8 42u8 { Option::some _ x => i32_from_u8 x, _ => 0i32, }", 42),
            (b"#match Option::some bool true { Option::some _ b => #if b { 42i32 } #else { 1i32 }, _ => 0i32, }", 42),
            (b"#match Option::some i32 9i32 { Option::none _ => 0i32, _ => 42i32, }", 42),
        ]:
            cases.append((expr, program(expr), status))
        for byte, status in [(48, 0), (57, 9), (65, 255)]:
            expr = (b"(#match ascii_decimal_value " + str(byte).encode()
                    + b"u8 { Option::some _ n => n, Option::none _ => -1i32, })")
            cases.append((byte, ascii_src + template.replace(b"37i32", expr), status))
        self.compare_programs(cases, standard_library=True)
        for expr in [
            b"#match Option::none i32 { Option::some _ x => x, }",
            b"#match Option::none i32 { Option::none _ => 0i32, Option::none _ => 1i32, }",
            b"#match Option::none i32 { Option::some _ x => x, _ => x, }",
            b"#match Option::none i32 { Option::some _ x => x, _ => true, }",
            b"#match Option::some i32 true { Option::some _ x => x, _ => 1i32, }",
            b"#match Option::none i32 { _ => 0i32, Option::some _ x => x, }",
            b"#match 42i32 { Option::some _ x => x, _ => 1i32, }",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(program(expr))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_static_bytes(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        cases = []
        for expr, status in [
            (b'static_bytes_len ""', 0),
            (b'static_bytes_len "a\\0b"', 3),
            ('static_bytes_len "猫"'.encode(), 3),
            ('i32_from_u8 (static_bytes_get "猫" 2i32)'.encode(), 171),
            (b'i32_from_u8 (static_bytes_get "a\\0b" 2i32)', 98),
            (b'i32_from_u8 (static_bytes_get "a\\nb" 1i32)', 10),
            (b'i32_from_u8 (static_bytes_get "\\\\\\"" 1i32)', 34),
            (b'i32_from_u8 (static_bytes_get "" 0i32)', -signal.SIGILL),
            (b'i32_from_u8 (static_bytes_get "123" 3i32)', -signal.SIGILL),
            (b'i32_from_u8 (static_bytes_get "123" -1i32)', -signal.SIGILL),
        ]:
            cases.append((expr, template.replace(b"37i32", b"(" + expr + b")"), status))
        helper = b"""
#use std_core::primitive::static_bytes::StaticBytes;
#use std_core::primitive::static_bytes::static_bytes_get;
#use std_core::primitive::static_bytes::static_bytes_len;
#fn pick : (a : StaticBytes) -> (b : StaticBytes) -> StaticBytes {
    #if i32_gt (static_bytes_len a) (static_bytes_len b) { a } #else { b }
}
"""
        source = template.replace(b"#let _", b'#let s : StaticBytes = pick "a" "b*"; #let _')
        cases.append(("returned", source.replace(b"37i32", b"(i32_from_u8 (static_bytes_get s 1i32))") + helper, 42))
        self.compare_programs(cases)
        optional = b"#use std_core::option::Option;\n" + helper + template.replace(
            b"37i32", b'(#match Option::some StaticBytes "42" { Option::some _ s => static_bytes_len s, _ => 0i32, })'
        )
        self.compare_programs([("optional bytes", optional, 2)], standard_library=True)
        for expr in [b'static_bytes_len "a\\xb"', b'static_bytes_len 7i32',
                     b'static_bytes_get "abc" true', b'i32_add "abc" 1i32']:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"#let _", b"#let x = " + expr + b"; #let _"))
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_standard_output(self):
        hello = (FIXTURES / "hello.fe").read_bytes()
        self.compare_programs([("hello", hello, 0)], stdout=b"Hello, Felis!\n")
        template = (FIXTURES / "exit-37.fe").read_bytes()

        def program(body):
            return template.replace(b"#let _ <- IO::sys_exit 37i32;", body)

        writes = br"""
    #let out <- IO::stdout;
    #let err <- IO::stderr;
    #let n <- IO::sys_write out "a\0bc" 3i32;
    #let _ <- IO::sys_write err "warn" n;
    #let m <- IO::sys_write out "!" 1i32;
    #let _ <- IO::sys_exit (i32_add n m);
"""
        self.compare_programs([("writes", program(writes), 4)], stdout=b"a\0b!", stderr=b"war")
        body = b'#let out <- IO::stdout; #let _ <- IO::sys_write out "a" '
        self.compare_programs([
            ("zero", program(body + b"0i32;"), 0),
            ("negative", program(body + b"-1i32;"), -signal.SIGILL),
            ("overrun", program(body + b"2i32;"), -signal.SIGILL),
        ])
        for invalid in [
            b'#let _ <- IO::sys_write 1i32 "a" 1i32;',
            b'#let _ <- IO::sys_write out "a" 1u8;',
            b'#let _ <- IO::sys_write out 1i32 1i32;',
            b'#let _ <- IO::sys_write out "a";',
            b'#let _ <- IO::sys_write out "a" 1i32 2i32;',
            b'#let _ <- IO::sys_exit out;',
            b'#let _ <- Other::sys_write out "a" 1i32;',
        ]:
            with self.subTest(invalid=invalid):
                result = self.compile_felis(program(b"#let out <- IO::stdout; " + invalid))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        pure = b"#fn f : (x : i32) -> i32 { #let out <- IO::stdout; x }"
        result = self.compile_felis(template + pure)
        self.assertEqual((result.returncode, result.stdout), (1, b""))

    def cli_fragments(self):
        cli = (WORKSPACE / "cli/src/neco-felis.fe").read_bytes()
        helper = cli[cli.index(b"#fn print_error "):cli.index(b"#fn report ")]
        imports = b"""
#use std_core::io::IO;
#use std_core::primitive::static_bytes::StaticBytes;
#use std_core::primitive::static_bytes::static_bytes_len;
"""
        return cli, imports, helper

    def test_cli_output_helper(self):
        _, imports, helper = self.cli_fragments()
        main = b"#entrypoint main; #fn main : () #with IO { CALL () }"
        wrapper = b"""
#fn pair : (a : StaticBytes) -> (b : StaticBytes) -> () #with IO {
    print_error a;
    #let _ <- print_error b;
    ()
}
"""
        self.compare_programs([
            ("cli", imports + helper + main.replace(b"CALL", b'print_error "err";'), 0),
            ("nested", imports + main.replace(b"CALL", b'pair "e" "rr";') + wrapper + helper, 0),
            ("exit", imports + helper + main.replace(
                b"CALL", b'#let x = 42i32; print_error "err"; #let _ <- IO::sys_exit x;'
            ), 42),
        ], stderr=b"err")
        for invalid in [
            b'print_error 1i32;',
            b'print_error "one" "two";',
            b'#let x = print_error "err"; #let _ <- IO::sys_exit 0i32;',
            b'#let _ <- IO::sys_exit (print_error "err");',
            b'#let print_error = 1i32; print_error "err";',
        ]:
            with self.subTest(invalid=invalid):
                result = self.compile_felis(imports + helper + main.replace(b"CALL", invalid))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        for bad_helper in [
            b'#fn pure : (x : i32) -> i32 { print_error "err"; x }',
            b'#fn wrong : (x : i32) -> () #with IO { x }',
            b'#fn wrong : (x : i32) -> () #with Other { () }',
        ]:
            with self.subTest(bad_helper=bad_helper):
                result = self.compile_felis(imports + helper + main.replace(b"CALL", b'print_error "err";') + bad_helper)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_cli_argument_guard(self):
        cli, imports, helper = self.cli_fragments()
        guard = cli[cli.index(b"#fn main :"):cli.index(b"    #let command : String")]
        program = (imports + helper + b"#entrypoint main;\n" + guard
                   + b"    #let _ <- IO::sys_exit argc; () }")
        for args in [(), ("build",), ("build", "source.fe", "extra")]:
            self.compare_programs(
                [("usage", program, 2)], args=args,
                stderr=b"usage: neco-felis build SOURCE > PROGRAM\n",
            )
        self.compare_programs([("fallthrough", program, 3)], args=("build", "source.fe"))

        template = (FIXTURES / "exit-37.fe").read_bytes()
        scoped = template.replace(b"    #let _", b"""
    #let x = 42i32;
    #let n <- IO::argc ();
    #if i32_eq n 1i32 {
        #let x = 7i32;
        #let _ <- IO::sys_exit x;
    };
    #let _""").replace(b"37i32;", b"x;")
        self.compare_programs([("taken", scoped, 7)])
        self.compare_programs([("restored", scoped, 42)], args=("extra",))
        for invalid in [
            scoped.replace(b"argc ()", b"argc 1i32"),
            scoped.replace(b"i32_eq n 1i32", b"n"),
            scoped.replace(b"#let _ <- IO::sys_exit x;", b"#let out <- IO::stdout;", 1),
            template + b"#fn f : (x : i32) -> () #with IO { #let n <- IO::argc (); () }",
        ]:
            with self.subTest(invalid=invalid):
                result = self.compile_felis(invalid)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_invalid_conditionals(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        for expr in [
            b"i32_eq 1i32 2i32", b"#if 1i32 { 1i32 } #else { 2i32 }",
            b"#if i32_add 1i32 2i32 { 3i32 } #else { 4i32 }",
            b"#if i32_eq 0i32 0i32 { 1i32 } #else { missing }",
            b"#if i32_lt 1i32 2i32 { () } #else { 3i32 }",
            b"#if i32_gt 1i32 2i32 { 1i32 }",
        ]:
            with self.subTest(expr=expr):
                result = self.compile_felis(template.replace(b"37i32", b"(" + expr + b")"))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
                self.assertTrue(result.stderr)

    def compare_programs(self, cases, *, standard_library=False, stdout=b"", stderr=b"", args=()):
        for name, source, status in cases:
            with self.subTest(name=name):
                result = self.compile_felis(source)
                self.assertEqual((result.returncode, result.stderr), (0, b""))
                self.assertEqual(self.compile_felis(source).stdout, result.stdout)
                code = self.check_headers(result.stdout)
                if name == "locals":
                    self.assertIn(bytes.fromhex("59 58 01 c8 50"), code)
                    self.assertIn(bytes.fromhex("ff b4 24"), code)
                executable = self.work / "arithmetic"
                executable.write_bytes(result.stdout)
                executable.chmod(0o700)
                rust, other = self.compile_rust(standard_library=standard_library)
                self.assertEqual(rust.returncode, 0, rust.stderr)
                if status is None:
                    # Differential mode: the native run is the expectation.
                    self.assertEqual(self.execute(executable, *args), self.execute(other, *args))
                else:
                    expected = (status, stdout, stderr)
                    self.assertEqual(self.execute(other, *args), expected)
                    self.assertEqual(self.execute(executable, *args), expected)

    def test_reject_bad_locals(self):
        template = (FIXTURES / "locals-42.fe").read_bytes()
        for replacement in [
            b"i32_add x", b"i32_add x y x", b"i32_add missing y", b"i32_unknown x y",
            b"i32_add x 3u8", b"i32_add 4 y", b"i32_sub x 2 i32", b"i32_mul[x] y",
            b"i32_add x (i32_add x)", b"2147483648i32", b"()", b"z",
        ]:
            with self.subTest(replacement=replacement):
                result = self.compile_felis(template.replace(b"i32_add x y", replacement))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
                self.assertIn(b" at byte ", result.stderr)
        for binding in [b"x : u8", b"_", b"(x,y)"]:
            with self.subTest(binding=binding):
                result = self.compile_felis(template.replace(b"x =", binding + b" ="))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
        forward = template.replace(b"10i32", b"y")
        self.assert_rejected(self.compile_felis(forward),
                             f"unknown local at byte {forward.index(b'y;')}".encode())

    def test_shared_rejection(self):
        for name in ("missing-brace", "wrong-exit-type"):
            with self.subTest(name=name):
                source = (FIXTURES / f"{name}.fe").read_bytes()
                offset = len(source) if name == "missing-brace" else source.index(b"u8;")
                self.assert_rejected(
                    self.compile_felis(source),
                    f"unsupported entrypoint syntax at byte {offset}".encode(),
                )
                result, executable = self.compile_rust()
                self.assertGreater(result.returncode, 0)
                self.assertIn(b"error", result.stderr)
                self.assertFalse(executable.exists())

    def test_partial_support(self):
        unit = (FIXTURES / "unit.fe").read_bytes()
        cases = [
            ("extra-pure-function", unit + b"#fn extra : () { () }\n", b"#fn extra", 0),
            ("extra-explicit-function", (FIXTURES / "trailing-declaration.fe").read_bytes(), b"#fn extra", 37),
            ("pure-let", unit.replace(b"{", b"{ #let value = ();", 1), b"#let", 0),
        ]
        for name, source, marker, status in cases:
            with self.subTest(name=name):
                offset = source.index(marker)
                self.assert_rejected(
                    self.compile_felis(source),
                    f"unsupported entrypoint syntax at byte {offset}".encode(),
                )
                baseline, binary = self.compile_rust()
                self.assertEqual(baseline.returncode, 0, baseline.stderr)
                self.assertEqual(self.execute(binary), (status, b"", b""))
        # A loop tail needs a transfer in every arm. Rust also accepts a
        # value arm that no run reaches.
        mixed = b"""
#use std_core::io::IO;
#use std_core::option::Option;
#entrypoint main;
#fn f : (x : i32) -> i32 {
    #loop (i : i32 = 0i32) {
        #match Option::some i32 x {
            Option::some _ n => { #break n; },
            Option::none _ => 7i32,
        };
    }
}
#fn main : () #with IO {
    #let _ <- IO::sys_exit (f 42i32);
    ()
}
"""
        self.assert_rejected(
            self.compile_felis(mixed),
            f"unsupported entrypoint syntax at byte {mixed.index(b'#match')}".encode(),
        )
        baseline, binary = self.compile_rust(standard_library=True)
        self.assertEqual(baseline.returncode, 0, baseline.stderr)
        self.assertEqual(self.execute(binary), (42, b"", b""))

    def test_declaration_diagnostics(self):
        prefix = "/* ; π */\r\n#entrypoint start;\r\n".encode()
        explicit = (FIXTURES / "exit-37.fe").read_bytes().replace(b"#fn main", b"#fn other")
        syntax = "unsupported entrypoint syntax"
        name = "entrypoint name does not match function"
        missing_function = b"missing function body for entrypoint"
        result_type = b"must declare result type"
        unit_tail = b"entrypoint body must end with"
        rust_syntax = b"error[ESYNTAX001]"
        cases = [
            (prefix + b"#pub #fn other : () { () }", b"other", name, missing_function),
            (explicit, b"other", name, missing_function),
            (prefix + b"#fn start : (()) { () }", b"(())", syntax, result_type),
            (prefix + b"#fn start : i32 { () }", b"i32", syntax, result_type),
            (prefix + b"#fn start : () #with PTX { () }", b"PTX", syntax, b"effect must be `IO`"),
            (prefix + b"#fn start : () { }", b"}", syntax, unit_tail),
            (prefix + b"#fn start : () { ((27i32)) }", b"27i32", syntax, unit_tail),
            (prefix + b"#fn start : () { ()", None, syntax, rust_syntax),
            (prefix.removesuffix(b";\r\n") + b"\n#fn start : () { () }", b"#fn", syntax, rust_syntax),
            (prefix + b"#entrypoint other; #fn start : () { () }", b"#entrypoint other", syntax, b"multiple #entrypoint declarations"),
        ]
        for source, marker, message, rust_message in cases:
            with self.subTest(source=source):
                offset = len(source) if marker is None else source.index(marker)
                self.assert_rejected(
                    self.compile_felis(source), f"{message} at byte {offset}".encode(),
                )
                result, executable = self.compile_rust()
                self.assertGreater(result.returncode, 0)
                self.assertIn(rust_message, result.stderr)
                self.assertFalse(executable.exists())

    def test_lowering_depth_limit(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        chain = b"#if false { 1i32 } #else "
        arrow = b"(a : i32) -> "
        for source, at in [
            (template.replace(b"37i32", b"(" + chain * 512 + b"{ 42i32 })"),
             template.index(b"37i32") + 1 + len(chain) * (512 - 127)),
            (template + b"#fn f : " + arrow * 512 + b"i32 { a }",
             len(template) + len(b"#fn f : ") + len(arrow) * (512 - 129)),
        ]:
            with self.subTest(at=at):
                self.assert_rejected(self.compile_felis(source), f"lowering depth limit at byte {at}".encode())
        # Flat sequences of statements consume slots, not recursive calls.
        bindings = b"".join(f"#let x{i} = {i}i32; ".encode() for i in range(256))
        source = template.replace(b"37i32", b"x255").replace(b"#let _", bindings + b"#let _")
        result = self.compile_felis(source)
        self.assertEqual((result.returncode, result.stderr), (0, b""))
        binary = self.work / "flat-bindings"
        binary.write_bytes(result.stdout)
        binary.chmod(0o700)
        self.assertEqual(self.execute(binary), (255, b"", b""))

    def test_declaration_depth_limit(self):
        prefix = b"#entrypoint main; #fn main : () { "
        for groups in (63, 64):
            with self.subTest(groups=groups):
                source = prefix + b"(" * groups + b"()" + b")" * groups + b" }"
                result = self.compile_felis(source)
                if groups == 63:
                    self.assertEqual((result.returncode, result.stderr), (0, b""))
                    self.check_image(result.stdout, 0)
                    binary = self.work / "depth-limit-program"
                    binary.write_bytes(result.stdout)
                    binary.chmod(0o700)
                    self.assertEqual(self.execute(binary), (0, b"", b""))
                else:
                    offset = len(prefix) + groups
                    self.assert_rejected(
                        result, f"unsupported entrypoint syntax at byte {offset}".encode(),
                    )
                baseline, binary = self.compile_rust()
                self.assertEqual(baseline.returncode, 0, baseline.stderr)
                self.assertEqual(self.execute(binary), (0, b"", b""))

    def test_literal_diagnostics(self):
        template = (FIXTURES / "exit-negative.fe").read_bytes()
        offset = template.index(b"-2i32")
        for literal in (b"2147483648", b"-2147483649", b"0x2a", b"2.5", b"true"):
            with self.subTest(literal=literal):
                self.assert_rejected(
                    self.compile_felis(template.replace(b"-2i32", literal + b"i32")),
                    f"expected a signed decimal i32 exit status at byte {offset}".encode(),
                )
        self.assert_rejected(
            self.compile_felis(template.replace(b"-2i32", b"-2 i32")),
            f"unsupported entrypoint syntax at byte {offset + 2}".encode(),
        )

    def test_declaration_order(self):
        io = b"#use std_core::io::IO;"
        directive = b"#entrypoint main;"
        main = b"#fn main : () #with IO { #let _ <- IO::sys_exit (twice 40i32); () }"
        inc = b"#pub #fn inc : (x : i32) -> i32 { i32_add x 1i32 }"
        twice = b"#fn twice : (x : i32) -> i32 { inc (inc x) }"
        add = b"#use std_core::primitive /* trivia */ ::i32::i32_add;"
        both = b"#use std_core::primitive::bool::bool_and;"
        self.compare_programs([
            ("unused-io", io + (FIXTURES / "unit.fe").read_bytes(), 0),
            ("before", add + io + inc + twice + directive + main, 42),
            ("after", main + inc + directive + twice + io, 42),
            ("mixed", twice + io + directive + both + main + add + inc, 42),
            ("public", b"#pub " + io + directive + b"#pub " + main + inc + twice, 42),
            ("repeated", io + io + add + add + inc + directive + main + twice, 42),
        ])
        for extra in [
            b"#use std_core::primitive::bool::i32_add;",
            b"#use std_core::primitive::i32::missing;",
            b"#use other::primitive::i32::i32_add;",
            b"#use std_core::primitive::i32::i32_add #as plus;",
            b"#fn i32_add : (a : i32) -> i32 { a }",
            b"#fn bool_and : (a : bool) -> bool { a }",
            inc,
        ]:
            with self.subTest(extra=extra):
                result = self.compile_felis(extra + io + inc + directive + main + twice)
                self.assertEqual((result.returncode, result.stdout), (1, b""))

    def test_file_ast_subset(self):
        template = (FIXTURES / "exit-37.fe").read_bytes()
        for before, after in [
            (b"std_core", b"other"),
            (b"::io::", b"::file::"),
            (b"::IO;", b"::Other;"),
            (b"::IO;", b"::IO #as IO;"),
            (b"#with IO", b"#with Other"),
            (b"#with IO", b""),
            (b"#let _", b"#let status"),
            (b"#let _", b"#let _ : ()"),
            (b"<-", b"="),
            (b"IO::sys_exit", b"Other::sys_exit"),
            (b"IO::sys_exit", b"IO::other"),
            (b"37i32", b"37"),
            (b"37i32", b"37 /* gap */ i32"),
            (b"37i32", b"[37]i32"),
            (b"37i32;", b"37i32; ();"),
            (b"37i32;", b"37i32; #let _ <- IO::sys_exit 0i32;"),
            (b"    ()", b"    (())"),
        ]:
            with self.subTest(before=before, after=after):
                self.assertIn(before, template)
                result = self.compile_felis(template.replace(before, after, 1))
                self.assertEqual((result.returncode, result.stdout), (1, b""))
                self.assertIn(b" at byte ", result.stderr)

        for spelling, marker in [(b"37[i32]", b"["), (b"37i32 1", b"1;")]:
            with self.subTest(spelling=spelling):
                source = template.replace(b"37i32", spelling)
                self.assert_rejected(
                    self.compile_felis(source),
                    f"unsupported entrypoint syntax at byte {source.index(marker)}".encode(),
                )

        for source in (b"", b"// empty", b"#entrypoint main;\n", b"#use std_core::io::IO;"):
            with self.subTest(source=source):
                self.assert_rejected(
                    self.compile_felis(source),
                    f"unsupported entrypoint syntax at byte {len(source)}".encode(),
                )
        for valid in [template, (FIXTURES / "unit.fe").read_bytes()]:
            with self.subTest(valid=valid):
                self.assert_rejected(
                    self.compile_felis(valid + b"#fn extra : () {}\n" * 20),
                    f"unsupported entrypoint syntax at byte {len(valid)}".encode(),
                )

    def test_lexical_diagnostics(self):
        template = (FIXTURES / "exit-negative.fe").read_bytes()
        for fragment in (b"\xff", b"/*unterminated", b"#unknown"):
            with self.subTest(fragment=fragment):
                self.assert_rejected(
                    self.compile_felis(template + fragment),
                    f"lexical error at byte {len(template)}".encode(),
                )

    def test_cli_and_io_errors(self):
        for args in ([], ["build"], ["run", "main.fe"], ["build", "a", "b"]):
            with self.subTest(args=args):
                result = self.invoke(self.felis, *args, cwd=self.work, env=self.environment)
                self.assertEqual((result.returncode, result.stdout), (2, b""))
                self.assertEqual(result.stderr, b"usage: neco-felis build SOURCE > PROGRAM\n")
        self.assert_rejected(
            self.invoke(self.felis, "build", "missing.fe", cwd=self.work, env=self.environment),
            b"could not read source",
        )
        self.assert_rejected(
            self.compile_felis(b" " * (1048576 + 1)),
            b"source exceeds 1048576 bytes",
        )
        with open("/dev/full", "wb") as full:
            source = (FIXTURES / "exit-37.fe").read_bytes()
            result = self.compile_felis(source, stdout=full)
        self.assertEqual(result.returncode, 1)
        self.assertEqual(result.stderr, b"neco-felis: could not write ELF\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stage0", type=Path, help="fixed neco-rs executable")
    parser.add_argument(
        "--repeat-bootstrap", action="store_true",
        help="build stage 1 twice in separate directories and require identical executable bytes",
    )
    args = parser.parse_args()
    StageOneTests.rust = args.stage0.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="neco-felis-bootstrap-") as work:
        def bootstrap(name):
            directory = Path(work) / name
            directory.mkdir()
            executable = directory / "neco-felis"
            subprocess.run(
                [StageOneTests.rust, "build", WORKSPACE, "-o", executable],
                cwd=PUBLIC_ROOT, check=True, timeout=600,
            )
            return executable

        StageOneTests.felis = bootstrap("first")
        if args.repeat_bootstrap:
            second = bootstrap("second")
            first_bytes = StageOneTests.felis.read_bytes()
            second_bytes = second.read_bytes()
            first_hash = hashlib.sha256(first_bytes).hexdigest()
            second_hash = hashlib.sha256(second_bytes).hexdigest()
            if first_bytes != second_bytes:
                raise SystemExit(f"stage 1 bootstrap differs (SHA-256 {first_hash} vs {second_hash})")
            print(f"Both stage 1 builds match (SHA-256 {first_hash})", flush=True)
        suite = unittest.defaultTestLoader.loadTestsFromTestCase(StageOneTests)
        result = unittest.TextTestRunner(verbosity=2).run(suite)
    return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    raise SystemExit(main())
