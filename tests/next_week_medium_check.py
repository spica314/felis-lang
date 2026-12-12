"""Compare fixed-seed medium free paths with analytic sphere and box bounds."""

import math
import struct
import subprocess
import sys
import tempfile
from pathlib import Path


BASE = 110592
LENGTH = BASE + 16


def run(ptx, tag, density):
    values = [0.0] * LENGTH
    row = [0.0] * 16
    if tag == 2:
        row[6] = 1.0
    else:
        row[:6] = [-1.0, -1.0, -1.0, 1.0, 1.0, 1.0]
    row[8:11] = [0.2, 0.3, 0.4]
    row[11] = density
    row[15] = float(tag)
    values[BASE:BASE + 16] = row
    with tempfile.NamedTemporaryFile() as data:
        data.write(struct.pack(f"<{LENGTH}f", *values))
        data.flush()
        result = subprocess.run(
            [sys.executable, str(Path(__file__).with_name("ptx_driver_check.py")),
             str(ptx), "@" + data.name, "-", "1", "medium_probe_kernel"],
            capture_output=True, text=True, check=True,
        )
    return struct.unpack_from("<6f", bytes.fromhex(result.stdout.strip()))


def main():
    ptx = Path(sys.argv[1])
    state = 12345
    state ^= (state << 13) & 0xffffffff
    state ^= state >> 17
    state ^= (state << 5) & 0xffffffff
    unit = ((state >> 9) + 1) / 8388608
    distance = -math.log(unit) / 10
    for tag in (2, 3):
        actual = run(ptx, tag, 10)
        assert math.isclose(actual[0], 2 + distance, abs_tol=1e-5), actual
        assert math.isclose(actual[1], 0.001 + distance, abs_tol=1e-5), actual
        assert actual[2] == 0 and actual[3] == 4 and actual[4] == 0.75, actual
        assert math.isclose(actual[5], 0.2, abs_tol=1e-6), actual
        near_zero = run(ptx, tag, 1e-8)
        assert near_zero[0] == 1000000 and near_zero[1] == 1000000, near_zero
    print("sphere/box entry, inside, miss, time, and near-zero density agree")


if __name__ == "__main__":
    main()
