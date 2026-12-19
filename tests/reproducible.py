"""Rebuild container targets and compare their installed executables."""

import argparse
import hashlib
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import uuid


ROOT = Path(__file__).resolve().parents[1]
# Make target -> local image name and installed executable.
TARGETS = {
    "neco-rs": ("neco-rs", "neco-rs"),
    "finite-model-checking": ("finite-model-checking", "main"),
    "neco-sat": ("neco-sat", "main"),
    "plamo-3-translate-0.8b": ("plamo-openai", "plamo-openai"),
    "ray-tracing-in-one-weekend-using-ptx": ("ray-tracing-in-one-weekend-using-ptx", "main"),
    "ray-tracing-the-next-week-using-ptx": ("ray-tracing-the-next-week-using-ptx", "main"),
}


def digest(engine, image, binary):
    container = subprocess.check_output([engine, "create", image], text=True).strip()
    try:
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / binary
            subprocess.run([engine, "cp", f"{container}:/usr/local/bin/{binary}", path], check=True)
            if not path.stat().st_size:
                raise ValueError(f"empty executable in {image}")
            return hashlib.sha256(path.read_bytes()).hexdigest()
    finally:
        subprocess.run([engine, "rm", container], check=True, stdout=subprocess.DEVNULL)


def build(engine, targets):
    tag = f"repro-{uuid.uuid4().hex}"
    images = {name: f"localhost/{TARGETS[name][0]}:{tag}" for name in targets}
    try:
        subprocess.run(
            ["make", f"ENGINE={engine}", f"TAG={tag}", f"NECO_RS_IMAGE={images['neco-rs']}",
             "BUILD_FLAGS=--no-cache", *targets],
            cwd=ROOT, check=True,
        )
        return {name: digest(engine, image, TARGETS[name][1]) for name, image in images.items()}
    finally:
        # A failed Make invocation may have produced only some of the images.
        subprocess.run([engine, "rmi", *reversed(list(images.values()))], stdout=subprocess.DEVNULL)


def main():
    parser = argparse.ArgumentParser(prog="./x test reproducible --", description=__doc__)
    parser.add_argument("--engine", choices=("docker", "podman"), default=os.getenv("ENGINE", "podman"))
    parser.add_argument("--runs", type=int, default=2)
    parser.add_argument("targets", nargs="*", help="default: all targets; always rebuild neco-rs")
    args = parser.parse_args()
    if args.runs < 2:
        parser.error("--runs must be at least 2")
    if args.engine not in ("docker", "podman"):
        parser.error("ENGINE must be docker or podman")
    for target in args.targets:
        if target not in TARGETS:
            parser.error(f"unknown target {target!r}; choose from {', '.join(TARGETS)}")
    targets = list(dict.fromkeys(["neco-rs", *(args.targets or TARGETS)]))
    failed = False
    for run in range(1, args.runs + 1):
        print(f"Build {run}/{args.runs}", flush=True)
        hashes = build(args.engine, targets)
        if run == 1:
            baseline = hashes
        for name, value in hashes.items():
            print(f"Build {run}  {name}  sha256:{value}", flush=True)
            if value != baseline[name]:
                print(f"{name}: build {run} differs from build 1 ({baseline[name]})", file=sys.stderr)
                failed = True
    return int(failed)


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        sys.exit(f"reproducible: {error}")
