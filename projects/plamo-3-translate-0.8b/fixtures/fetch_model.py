"""Explicit acquisition into private staging, never the shared cache or .local."""
import argparse
from pathlib import Path
from source_files import fetch

if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--directory', required=True, type=Path)
    a = p.parse_args()
    fetch(a.directory)
    print('all fixed upstream bytes verified; no upstream code executed')
