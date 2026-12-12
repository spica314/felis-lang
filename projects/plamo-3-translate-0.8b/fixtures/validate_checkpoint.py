"""Offline validation only; does not import or execute upstream Python."""
import argparse
from pathlib import Path
from contract_tools import ROOT, check_header, inspect_tokenizer, load, read_header, verify_sources, check_tracked_contracts, check_source_settings


def validate(directory):
    expected = check_tracked_contracts()
    verify_sources(directory)
    check_source_settings(directory, expected)
    path = directory / 'model.safetensors'
    length, header = read_header(path)
    tensors = check_header(header, length, path.stat().st_size)
    schema = load(ROOT / 'weight-schema.json')
    if tensors != schema['tensors'] or length != schema['header_bytes']:
        raise ValueError('fixed tensor schema mismatch')
    tokenizer = inspect_tokenizer(directory)
    if tokenizer != expected['vocabulary']:
        raise ValueError('fixed tokenizer inventory mismatch')
    return len(tensors)


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--directory', type=Path, default=ROOT / '.local')
    a = p.parse_args()
    print(f'verified {validate(a.directory)} tensors and complete tokenizer/source inventory')
