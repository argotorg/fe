#!/usr/bin/env python3
"""Export a Fe test ingot, then replay a Lean proof for every discovered test."""
import argparse
import errno
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
TARGET = ROOT / "target" / "symbolic-lean"
EXPORTER = "fae8daa033ad8be4e40bf8d913af477908869b23"
SEMANTICS = "ed94c8c4402f00968a3f98b2110411dd2d1ffd0f"


def run(*args, **kwargs):
    try:
        return subprocess.run(args, check=True, **kwargs)
    except subprocess.CalledProcessError as error:
        if error.stdout:
            print(error.stdout, file=sys.stderr, end="")
        raise SystemExit(error.returncode) from None


def output(*args, **kwargs):
    return run(*args, text=True, stdout=subprocess.PIPE, **kwargs).stdout.strip()


def exporter_source(repo):
    files = ["exporter.patch", "layout-2080.patch", "export_tests.rs", "export_suite.rs"]
    digest = hashlib.sha256(EXPORTER.encode())
    for name in files:
        digest.update((HERE / name).read_bytes())
    stage = TARGET / ("exporter-" + digest.hexdigest())
    if stage.exists():
        return stage
    with tempfile.TemporaryDirectory(dir=TARGET) as scratch:
        scratch = Path(scratch)
        archive = scratch / "exporter.tar"
        run("git", "-C", repo, "archive", "-o", archive, EXPORTER)
        src = scratch / "src"
        src.mkdir()
        run("tar", "-xf", archive, "-C", src)
        for name in ("exporter.patch", "layout-2080.patch"):
            with (HERE / name).open("rb") as patch:
                run("patch", "--batch", "-p1", cwd=src, stdin=patch)
        crate = src / "crates/lean-export"
        shutil.copy(HERE / "export_tests.rs", crate / "src/symbolic_tests.rs")
        shutil.copy(HERE / "export_suite.rs", crate / "tests/symbolic_suite.rs")
        try:
            src.rename(stage)
        except OSError as error:
            # A concurrent run may already have installed the same adapter.
            if error.errno not in (errno.EEXIST, errno.ENOTEMPTY) or not stage.is_dir():
                raise
    return stage


def export(repo, suite, out, fresh_memory):
    stage = exporter_source(repo)
    env = dict(os.environ, FE_LEAN_INGOTS=str(ROOT / "ingots"), FE_LEAN_SUITE=str(suite),
               FE_LEAN_OUT=str(out), FE_LEAN_INITIAL_MEMORY="empty" if fresh_memory else "any",
               CARGO_PROFILE_DEV_DEBUG="0", CARGO_INCREMENTAL="0")
    env.setdefault("CARGO_TARGET_DIR", str(TARGET / "cargo"))
    run("cargo", "test", "--locked", "-p", "fe-lean-export", "--test", "symbolic_suite",
        "export_lean_tests", "--", "--exact", "--nocapture", cwd=stage, env=env)
    return json.loads((out / "tests.json").read_text())


def lean_environment(repo, out, extra_targets):
    if output("git", "rev-parse", "HEAD", cwd=repo) != SEMANTICS:
        raise SystemExit(f"Check out {SEMANTICS} in {repo}")
    run("git", "diff", "--quiet", "HEAD", "--", cwd=repo)
    run("lake", "build", "Fe.EVM.Storage", "Fe.EVM.Calls", "Reasoning.EVMWord",
        *extra_targets, cwd=repo)
    binary = Path(output("lake", "env", "lean", "--print-prefix", cwd=repo)) / "bin"
    deps = [(repo / p).resolve() for p in output(
        "lake", "env", "printenv", "LEAN_PATH", cwd=repo).split(os.pathsep) if p]
    # fe-spec and fe-equivm-proofs both contribute modules to namespace Fe.
    # leanchecker requires these to be visible under a single directory.
    merged = out / "dependencies"
    (merged / "Fe").mkdir(parents=True)
    for dep in deps:
        if (dep / "Fe").is_dir():
            run("cp", "-rs", str(dep / "Fe") + "/.", merged / "Fe")
    return dict(os.environ, LEAN_PATH=os.pathsep.join(map(str, [out, merged, *deps])),
                PATH=str(binary) + os.pathsep + os.environ["PATH"])


def verify(out, env, proofs, tests):
    names = [p.stem for p in proofs]
    modules = ["TestSupport", "TestModel", *names, "Verified"]
    if len(set(modules)) != len(modules) or names[-1] != "Proofs":
        raise SystemExit("Pass distinct proof modules in import order ending in Proofs.lean")
    if any(not re.fullmatch(r"[A-Za-z][A-Za-z0-9_]*", n) for n in names):
        raise SystemExit("Use simple Lean module filenames in the proof list")
    for p in proofs:
        shutil.copy(p, out / p.name)
    checks = ["import Lean.Util.CollectAxioms", "import Proofs", "namespace Verified"]
    for name in tests:
        checks.append(f"theorem «{name}» : FeTests.Goal_{name} := Proofs.«{name}»")
    declarations = ", ".join(f"``«{name}»" for name in tests)
    checks += [
        "run_cmd do",
        "  let allowed := #[``propext, ``Classical.choice, ``Quot.sound]",
        f"  for name in #[{declarations}] do",
        "    let axioms ← Lean.collectAxioms name",
        "    for ax in axioms do",
        "      unless allowed.contains ax do",
        '        throwError "{name} depends on unverified axiom {ax}"',
        '    Lean.logInfo m!"{name}: {axioms}"',
        "end Verified",
    ]
    (out / "Verified.lean").write_text("\n".join(checks) + "\n")
    for module in modules[:-1]:
        run("lean", "-DwarningAsError=true", "-o", module + ".olean", module + ".lean",
            cwd=out, env=env)
    report = output("lean", "-DwarningAsError=true", "-o", "Verified.olean", "Verified.lean",
                    cwd=out, env=env)
    (out / "axioms.log").write_text(report + "\n")
    run("leanchecker", "-v", *modules, cwd=out, env=env)
    for name in tests:
        print(f"proved {name}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--exporter", type=Path, default=os.getenv("FE_LEAN_EXPORTER"))
    parser.add_argument("--semantics", type=Path, default=os.getenv("FE_EQUIVM_PROOFS"))
    sources = parser.add_mutually_exclusive_group()
    sources.add_argument("--suite", type=Path, help="test ingot (default: the core/std library suite)")
    sources.add_argument("--from-model", type=Path, help="replay a previously exported model directory")
    parser.add_argument("--proofs", type=Path, nargs="+", default=[
        HERE / "proofs/Packing.lean", HERE / "proofs/FullProduct.lean",
        HERE / "proofs/LibraryChecks.lean", HERE / "proofs/Proofs.lean"])
    parser.add_argument("--lake-target", action="append", default=[], help="additional upstream module to build")
    parser.add_argument("--fresh-memory", action="store_true",
                        help="export test goals for a fresh EVM call memory")
    parser.add_argument("--export-only", action="store_true", help="generate obligations for proof authoring")
    args = parser.parse_args()
    if args.from_model and (args.export_only or args.fresh_memory):
        parser.error("--from-model replays the obligations and memory scope already in the export")
    if not args.from_model and not args.exporter:
        parser.error("set FE_LEAN_EXPORTER or pass --exporter")
    if not args.export_only and not args.semantics:
        parser.error("set FE_EQUIVM_PROOFS or pass --semantics")
    TARGET.mkdir(parents=True, exist_ok=True)
    out = Path(tempfile.mkdtemp(prefix="run-", dir=TARGET))
    print(f"Generated model and proof artifacts: {out}", flush=True)
    if args.from_model:
        for name in ["TestModel.lean", "tests.json"]:
            shutil.copy(args.from_model / name, out / name)
        tests = json.loads((out / "tests.json").read_text())
        declarations = re.findall(r"^def Goal_([A-Za-z0-9_]+) : Prop := FeTest\.Valid(?:FreshMemory)? ",
                                  (out / "TestModel.lean").read_text(), re.M)
        if not declarations or declarations != tests:
            raise SystemExit("Test list does not match the goals in the generated model")
    else:
        tests = export(args.exporter.resolve(), (args.suite or HERE / "suite").resolve(), out, args.fresh_memory)
    shutil.copy(HERE / "TestSupport.lean", out)
    if args.export_only:
        stubs = ["import TestModel", "", "namespace Proofs", ""]
        for name in tests:
            stubs += [f"theorem «{name}» : FeTests.Goal_{name} := by", "  sorry", ""]
        (out / "Proofs.template.lean").write_text("\n".join([*stubs, "end Proofs", ""]))
        print("Generated goals: " + ", ".join(f"FeTests.Goal_{name}" for name in tests))
        return
    env = lean_environment(args.semantics.resolve(), out, args.lake_target)
    verify(out, env, args.proofs, tests)


if __name__ == "__main__":
    main()
