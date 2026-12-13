"""Compare the local Felis compiler with the Python reference on pinned data."""
from pathlib import Path
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
from prepare_tokenizer import prepare


def verify(directory):
    binary = ROOT / ".local/plamo-prepare-tokenizer"
    source = ROOT / ".local/tokenizer.jsonl"
    expected = directory / "reference.plt2"
    output = directory / "native.plt2"
    prepare(expected)

    def run(*args, success=False):
        result = subprocess.run([binary, *args], env={"PATH": "/nonexistent"},
                                capture_output=True, timeout=30)
        if result.returncode < 0 or (result.returncode == 0) != success:
            raise RuntimeError((args, result.returncode, result.stderr))

    run()
    invalid = directory / "invalid.jsonl"
    data = source.read_bytes()
    for content in (data[:-1], b"!" + data[1:]):
        invalid.write_bytes(content)
        run(invalid, output)
        if output.exists():
            raise AssertionError("created output for invalid input")
    run(source, output, success=True)
    if output.read_bytes() != expected.read_bytes():
        raise AssertionError("PLT2 mismatch")
    output.write_bytes(b"existing")
    run(source, output)
    if output.read_bytes() != b"existing":
        raise AssertionError("overwrote existing output")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(dir=ROOT / ".local") as temp:
        verify(Path(temp))
