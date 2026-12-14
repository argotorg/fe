#!/usr/bin/env python3
"""Check one library property using the prepared tool bundle."""
import argparse
import os
from pathlib import Path
import sys

from lean.check import HERE, ROOT, load_tools


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("check", "export", "prove"))
    parser.add_argument("ingot", choices=("core", "std"))
    parser.add_argument("test", help="Fe test name; use its qualified name to disambiguate")
    parser.add_argument("--tools", type=Path, default=os.getenv("FE_SYMBOLIC_TOOLS"))
    args = parser.parse_args()
    if not args.tools:
        parser.error("set FE_SYMBOLIC_TOOLS to the prepared tool directory")
    tools = args.tools.resolve()
    load_tools(tools)
    suite = ROOT / "ingots" / args.ingot
    env = dict(os.environ, PATH=str(tools / "bin") + os.pathsep + os.environ["PATH"])
    if args.action == "check":
        command = [str(tools / "bin/fe"), "test", "--engine", "symbolic",
                   "--exact", "--filter", args.test, "--ingot", args.ingot, str(ROOT)]
    else:
        command = [sys.executable, "-B", str(HERE / "check.py"), "--tools", str(tools),
                   "--suite", str(suite), "--test", args.test, "--library-proofs"]
        if args.action == "export":
            command.append("--export-only")
    os.execve(command[0], command, env)


if __name__ == "__main__":
    main()
