"""Exercise the stage-1 CLI and compare shared source cases with stage 0."""

import argparse
import hashlib
import os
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
