"""Fail closed on the measured reference package set before upstream execution."""
import hashlib
import importlib.metadata
import importlib.util
from pathlib import Path
import platform
from contract_tools import ROOT, load


def verify_environment():
    expected = load(ROOT / 'reference-environment.json')
    actual = {}
    for dist in importlib.metadata.distributions():
        name = dist.metadata['Name'].lower().replace('_', '-')
        if name in actual:
            raise ValueError('duplicate installed distribution')
        actual[name] = dist.version
    if (platform.python_version() != expected['python'] or actual != expected['packages'] or
            platform.system() != 'Linux' or platform.machine() != 'x86_64'):
        raise ValueError('reference platform/Python/package inventory mismatch')
    spec = importlib.util.find_spec('tokenizers')
    root = Path(importlib.metadata.distribution('tokenizers').locate_file('tokenizers'))
    if not spec or spec.origin != str(root / '__init__.py') or root.is_symlink():
        raise ValueError('unexpected tokenizers import location')
    verify_tokenizers_files(root, expected['tokenizers_files'])
    return actual


def verify_tokenizers_files(root, expected):
    files = {}
    for path in root.rglob('*'):
        if path.is_symlink():
            raise ValueError('unexpected tokenizers symlink')
        if path.is_file():
            files[str(path.relative_to(root))] = hashlib.sha256(path.read_bytes()).hexdigest()
    if files != expected:
        raise ValueError('tokenizers package fingerprint mismatch')
