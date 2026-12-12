"""Check generated PTX instance hits against analytic quad intersections on CUDA."""

import math
import struct
import subprocess
import sys
import tempfile
from pathlib import Path

BASE = 110592
TABLE = 128506
LENGTH = TABLE + 10


def check(ptx, cosine, sine, tx, ty, tz):
    values = [0.0] * LENGTH
    values[BASE:BASE + 16] = [-1.0, -1.0, -2.0, 2.0, 0.0, 0.0,
                              0.0, 2.0, 0.0, 0.0, 0.7, 0.7, 0.7,
                              0.0, 1.0, 1.0]
    values[TABLE] = 1.0
    values[TABLE + 5:TABLE + 10] = [cosine, sine, tx, ty, tz]
    point = (tx - 2.0 * sine, ty, tz - 2.0 * cosine)
    normal = (sine, 0.0, cosine)
    values[32:38] = [*point, *normal]
    with tempfile.NamedTemporaryFile() as data:
        data.write(struct.pack(f"<{LENGTH}f", *values))
        data.flush()
        script = Path(__file__).with_name("ptx_driver_check.py")
        result = subprocess.run([sys.executable, str(script), str(ptx),
                                 "@" + data.name, "-", "1",
                                 "instance_probe_kernel"],
                                capture_output=True, text=True, check=True)
    output = bytes.fromhex(result.stdout.strip())
    actual = struct.unpack_from("<12f", output)
    expected = (2.0, 0.5, 0.5, 1.0, 0.0, 0.0,
                *point, *normal)
    for index, (got, want) in enumerate(zip(actual, expected)):
        assert math.isclose(got, want, rel_tol=0, abs_tol=0.0002), (
            index, got, want, actual)


def main():
    ptx = Path(sys.argv[1])
    check(ptx, 1.0, 0.0, 2.0, 3.0, -1.0)
    check(ptx, math.cos(math.pi / 6), math.sin(math.pi / 6), 1.0, 0.0, 0.0)
    check(ptx, math.cos(math.pi / 6), -math.sin(math.pi / 6), 1.0, 0.0, 0.0)
    check(ptx, math.cos(math.pi / 12), -math.sin(math.pi / 12),
          130.0, 0.0, 65.0)
    print("translated, positive/negative rotated, nested-composition hits agree")


if __name__ == "__main__":
    main()
