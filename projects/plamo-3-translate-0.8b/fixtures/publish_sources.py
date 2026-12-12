"""Explicit no-replace publication of verified upstream sources."""
import argparse
from pathlib import Path
from source_files import default_cache, publish

if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--staging', required=True, type=Path)
    a = p.parse_args()
    publish(a.staging, default_cache())
    print(f'verified source cache: {default_cache()}')
