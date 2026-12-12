"""Exercise the stage-1 CLI and compare shared source cases with stage 0."""

import argparse
import os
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

    def compile_rust(self):
        package = self.work / "reference"
        package.mkdir(exist_ok=True)
        (package / "neco-package.json").write_text(
            '{"name":"reference","felis-bin-entrypoints":["main.fe"]}',
            encoding="utf-8",
        )
        (package / "main.fe").write_bytes(self.source.read_bytes())
        executable = self.work / "rust-program"
        return self.invoke(
            self.rust, "build", package, "-o", executable, cwd=PUBLIC_ROOT,
        ), executable

    def check_image(self, image, status):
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
        self.assertEqual(
            image[entry - address:],
            b"\xbf" + struct.pack("<i", status) + b"\xb8\x3c\0\0\0\x0f\x05",
        )

    def execute(self, path):
        result = self.invoke(path, cwd=self.work, env=self.environment)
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
            (prefix + b"#entrypoint other; #fn start : () { () }", b"#fn", syntax, b"multiple #entrypoint declarations"),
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
    args = parser.parse_args()
    StageOneTests.rust = args.stage0.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="neco-felis-bootstrap-") as work:
        StageOneTests.felis = Path(work) / "neco-felis"
        subprocess.run(
            [StageOneTests.rust, "build", WORKSPACE, "-o", StageOneTests.felis],
            cwd=PUBLIC_ROOT, check=True, timeout=600,
        )
        suite = unittest.defaultTestLoader.loadTestsFromTestCase(StageOneTests)
        result = unittest.TextTestRunner(verbosity=2).run(suite)
    return 0 if result.wasSuccessful() else 1


if __name__ == "__main__":
    raise SystemExit(main())
