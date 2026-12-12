"""Explicit runtime negative controls and observer deadline/reaping check."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile
from observer import run


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('binary', type=Path)
    args = p.parse_args()
    with tempfile.TemporaryDirectory(prefix='felis-allocation-controls-') as temp:
        marker = Path(temp)/'marker'
        marker.touch()
        argv = [str(args.binary.resolve()), '9', '0', '0', '16', '0', str(marker)]
        for index, value, expected in ((4, '17', 1), (1, '-1', 2), (1, 'bad', 2),
                                       (3, '2', 2), (5, '2', 2), (6, str(marker/'absent'), 3)):
            changed = argv.copy()
            changed[index] = value
            r = subprocess.run(changed, capture_output=True, timeout=5)
            assert r.returncode == expected, (changed, r)
        # A real deadline interrupts waitpid; run() must kill and reap its child.
        try:
            run(argv, timeout=0.000001)
        except TimeoutError:
            pass
        else:
            raise AssertionError('deadline control unexpectedly completed')
        try:
            os.waitpid(-1, os.WNOHANG)
        except ChildProcessError:
            pass
        else:
            raise AssertionError('deadline left an unreaped child')
        print('6 fixture rejection controls and actual timeout/reaping passed')


if __name__ == '__main__':
    main()
