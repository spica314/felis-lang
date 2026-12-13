"""Offline verified restore; no network, repair, replacement, or upstream execution."""
import argparse
from contract_tools import ROOT
from source_files import default_cache, restore

if __name__ == '__main__':
    argparse.ArgumentParser(description=__doc__).parse_args()
    restore(default_cache(), ROOT / '.local')
    print('verified and connected fixed upstream files, including both license texts')
