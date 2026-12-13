"""Exercise the built Felis validator against local inputs without modifying them."""
from pathlib import Path
import subprocess
import tempfile
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / 'tools'))
from contract_tools import pins
from validate_checkpoint import validate


def run(*args, failure=None):
    result = subprocess.run([ROOT / '.local/plamo-validate-checkpoint', *args],
                            capture_output=True, env={'PATH': '/nonexistent'}, timeout=600)
    if failure is None:
        result.check_returncode()
    elif result.returncode <= 0 or failure.encode() not in result.stdout + result.stderr:
        raise AssertionError(result)


def verify(directory):
    source = ROOT / '.local'
    run(failure='usage')
    run(directory, source, failure='model-files.json')
    run(ROOT, directory, failure='generation_config.json')
    name = 'generation_config.json'
    data = (source / name).read_bytes()
    for invalid in (data[:-1], data + b' ', b'!' + data[1:]):
        (directory / name).write_bytes(invalid)
        run(ROOT, directory, failure=name)
    (directory / name).write_bytes(data)
    (directory / 'LICENSE').mkdir()
    for other in pins()['files']:
        if other not in (name, 'model.safetensors'):
            (directory / other).symlink_to((source / other).resolve(strict=True))
    (directory / 'model.safetensors').write_bytes(bytes(65537))
    run(ROOT, directory, failure='model.safetensors')
    validate(source)
    run(ROOT, source)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(dir=ROOT / '.local') as temp:
        verify(Path(temp))
