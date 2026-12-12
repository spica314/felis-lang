"""Explicit source preparation; all paths are exclusive and all sources are pinned."""
import os
from pathlib import Path
import shutil
import tempfile
import urllib.request
from contract_tools import ROOT, REVISION, pins, real_directory, regular, verify_file


def fetch(directory):
    directory = real_directory(directory)
    entries = pins()['files']
    # Reject all occupied conflicts before downloading any bytes.
    for name, entry in entries.items():
        dest = directory / name
        real_directory(dest.parent)
        if os.path.lexists(dest):
            regular(dest)
            verify_file(dest, entry)
    real_directory(directory, create=True)
    for name, entry in entries.items():
        dest = directory / name
        real_directory(dest.parent, create=True)
        if os.path.lexists(dest):
            continue
        fd, temporary = tempfile.mkstemp(prefix='.fetch-', dir=dest.parent)
        temporary = Path(temporary)
        try:
            with os.fdopen(fd, 'wb') as out, urllib.request.urlopen(entry['url'], timeout=120) as source:
                while block := source.read(1024 * 1024):
                    out.write(block)
            verify_file(temporary, entry)
            os.link(temporary, dest)
        finally:
            temporary.unlink()


def publish(staging, cache):
    staging, cache = real_directory(staging), real_directory(cache)
    entries = pins()['files']
    for name, entry in entries.items():
        regular(staging / name)
        verify_file(staging / name, entry)
        dest = cache / name
        real_directory(dest.parent)
        if os.path.lexists(dest):
            regular(dest)
            verify_file(dest, entry)
    for name, entry in entries.items():
        dest = cache / name
        real_directory(dest.parent, create=True)
        if os.path.lexists(dest):
            continue
        fd, temporary = tempfile.mkstemp(prefix='.prepare-', dir=dest.parent)
        temporary = Path(temporary)
        try:
            with os.fdopen(fd, 'wb') as out, (staging / name).open('rb') as source:
                shutil.copyfileobj(source, out)
            verify_file(temporary, entry)
            os.link(temporary, dest)
        finally:
            temporary.unlink()


def restore(cache, local):
    cache, local = real_directory(cache), real_directory(local)
    entries = pins()['files']
    # Complete source/destination preflight before creating any local path.
    for name, entry in entries.items():
        source = cache / name
        regular(source)
        verify_file(source, entry)
        target = local / name
        real_directory(target.parent)
        if os.path.lexists(target):
            if not target.is_symlink() or os.readlink(target) != str(source) or not target.exists():
                raise ValueError(f'local destination occupied; inspect/migrate individually: {target}')
    for name in entries:
        target = local / name
        real_directory(target.parent, create=True)
        if not os.path.lexists(target):
            target.symlink_to(cache / name)


def default_cache():
    return Path.home().absolute() / '.cache/felis-lang-dev/models/plamo-3-translate-0.8b' / REVISION
