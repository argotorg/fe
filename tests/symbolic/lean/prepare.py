#!/usr/bin/env python3
"""Prepare a shared, build-free tool directory on a worker host."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import tempfile

from check import (HERE, TARGET, EXPORTER, SEMANTICS, adapter_digest, build_exporter,
                   output, prepare_lean, run)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--fe", required=True, type=Path, help="already built Fe binary for this checkout")
    parser.add_argument("--exporter", type=Path, default=os.getenv("FE_LEAN_EXPORTER"))
    parser.add_argument("--semantics", type=Path, default=os.getenv("FE_EQUIVM_PROOFS"))
    parser.add_argument("--lake-target", action="append", default=[])
    args = parser.parse_args()
    if not args.exporter or not args.semantics:
        parser.error("set FE_LEAN_EXPORTER and FE_EQUIVM_PROOFS or pass their paths")
    target = args.directory.resolve()
    if target.exists():
        parser.error(f"choose a new directory: {target} exists")
    target.parent.mkdir(parents=True, exist_ok=True)
    TARGET.mkdir(parents=True, exist_ok=True)
    help_text = output(args.fe.resolve(), "test", "--help")
    if "--exact" not in help_text or "--replay" not in help_text:
        parser.error("--fe must support symbolic witness replay")
    exporter = build_exporter(args.exporter.resolve(), optimized=True)
    lean_bin, deps = prepare_lean(args.semantics.resolve(), args.lake_target)
    z3 = shutil.which("z3")
    if not z3:
        parser.error("z3 must be installed on the preparation host")
    with tempfile.TemporaryDirectory(dir=target.parent) as tmp:
        stage = Path(tmp) / "tools"
        bin_dir = stage / "bin"
        bin_dir.mkdir(parents=True)
        hashes = {}
        for name, path in [("fe", args.fe), ("export-fe-test", exporter), ("z3", z3)]:
            dest = bin_dir / name
            shutil.copy2(path, dest)
            dest.chmod(0o555)
            with dest.open("rb") as handle:
                hashes[name] = hashlib.file_digest(handle, "sha256").hexdigest()
        # Lean locates its standard library relative to its executable. Keep that
        # layout, and merge the additional namespaces in Lake search order.
        run("cp", "-aL", "--reflink=auto", lean_bin.parent, stage / "lean")
        libraries = stage / "libraries"
        libraries.mkdir()
        for dep in reversed(deps):
            if dep == lean_bin.parent / "lib/lean" or not dep.is_dir():
                continue
            run("cp", "-aL", "--reflink=auto", str(dep) + "/.", libraries)
        runner = stage / "runner"
        (runner / "lean").mkdir(parents=True)
        shutil.copy(HERE.parent / "worker.py", runner)
        for file in ("check.py", "TestSupport.lean", "export_suite.rs", "export_tests.rs",
                     "exporter.patch", "layout-2080.patch"):
            shutil.copy(HERE / file, runner / "lean")
        launcher = bin_dir / "fe-property"
        launcher.write_text("""#!/usr/bin/env python3
import os
from pathlib import Path
import sys

bundle = Path(__file__).resolve().parents[1]
cwd = Path.cwd()
root = next((p for p in (cwd, *cwd.parents) if (p / "fe.toml").is_file()
             and (p / "ingots/core/src").is_dir() and (p / "ingots/std/src").is_dir()), None)
if root is None:
    sys.exit("Run fe-property inside the Fe library workspace")
env = dict(os.environ, FE_SYMBOLIC_TOOLS=str(bundle), FE_SYMBOLIC_WORKSPACE=str(root))
os.execve(sys.executable, [sys.executable, "-B", str(bundle / "runner/worker.py"), *sys.argv[1:]], env)
""")
        launcher.chmod(0o555)
        manifest = dict(adapter=adapter_digest(), semantics=SEMANTICS, exporter=EXPORTER,
                        support=hashlib.sha256((HERE / "TestSupport.lean").read_bytes()).hexdigest(),
                        lean_bin="lean/bin", lean_path=["libraries"], sha256=hashes,
                        lean=output(lean_bin / "lean", "--version"), fe=output(bin_dir / "fe", "--version"),
                        z3=output(bin_dir / "z3", "--version"))
        (stage / "tools.json").write_text(json.dumps(manifest, indent=2) + "\n")
        stage.rename(target)
        run("chmod", "-R", "a+rX,a-w", target)
    print(f"Prepared {target}", flush=True)


if __name__ == "__main__":
    main()
