#!/usr/bin/env python3
"""Run common Felis repository development commands."""

import argparse
import os
from pathlib import Path
import sys


ROOT = Path(__file__).resolve().parent
TEST_TARGETS = {
    "workspace": ["--workspace"],
    "frontend": ["-p", "neco-rs-frontend"],
    "diagnostics": ["-p", "neco-rs", "--test", "diagnostics"],
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("build", help="build the Rust workspace")
    commands.add_parser("check", help="check all Rust workspace targets")
    commands.add_parser("lint", help="run Clippy on all Rust workspace targets")
    test = commands.add_parser("test", help="test the workspace or a named suite")
    test.add_argument("target", nargs="?", choices=(*TEST_TARGETS, "reproducible"), default="workspace")
    test.epilog = "Pass test-harness arguments after --."
    fmt = commands.add_parser("fmt", help="format Rust or a Felis package")
    fmt.add_argument("language", nargs="?", choices=("rust", "felis"), default="rust")
    fmt.add_argument("path", nargs="?", help="Felis package or workspace relative to the repository")
    fmt.add_argument("--check", action="store_true", help="check formatting without writing")

    arguments = sys.argv[1:]
    harness = []
    if arguments[:1] == ["test"] and "--" in arguments:
        separator = arguments.index("--")
        arguments, harness = arguments[:separator], arguments[separator + 1 :]
    args = parser.parse_args(arguments)

    if args.command == "build":
        command = ["cargo", "build", "--offline", "--workspace"]
    elif args.command == "check":
        command = ["cargo", "check", "--offline", "--workspace", "--all-targets"]
    elif args.command == "lint":
        command = ["cargo", "clippy", "--offline", "--workspace", "--all-targets"]
    elif args.command == "test" and args.target == "reproducible":
        command = [sys.executable, "tests/reproducible.py", *harness]
    elif args.command == "test":
        command = ["cargo", "test", "--offline", *TEST_TARGETS[args.target]]
        if harness:
            command.extend(["--", *harness])
    else:
        if args.language == "felis":
            if args.path is None:
                fmt.error("a Felis package or workspace path is required")
            command = ["cargo", "run", "--offline", "-p", "neco-rs", "--", "fmt", args.path]
        else:
            if args.path is not None:
                fmt.error("a path is only accepted for Felis formatting")
            command = ["cargo", "fmt", "--all"]
        if args.check:
            command.append("--check")

    os.chdir(ROOT)
    try:
        os.execvp(command[0], command)
    except FileNotFoundError:
        print(f"x: {command[0]} not found on PATH", file=sys.stderr)
        return 127
    except OSError as error:
        print(f"x: {error}", file=sys.stderr)
        return 126


if __name__ == "__main__":
    sys.exit(main())
