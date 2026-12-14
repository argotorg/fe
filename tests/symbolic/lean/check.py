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
ROOT = Path(os.environ.get("FE_SYMBOLIC_WORKSPACE", HERE.parents[2])).resolve()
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


def adapter_digest():
    files = ["exporter.patch", "layout-2080.patch", "export_tests.rs", "export_suite.rs"]
    digest = hashlib.sha256(EXPORTER.encode())
    for name in files:
        digest.update((HERE / name).read_bytes())
    return digest.hexdigest()


def exporter_source(repo):
    stage = TARGET / ("exporter-" + adapter_digest())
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
        (crate / "examples").mkdir(exist_ok=True)
        shutil.copy(HERE / "export_suite.rs", crate / "examples/symbolic_suite.rs")
        try:
            src.rename(stage)
        except OSError as error:
            # A concurrent run may already have installed the same adapter.
            if error.errno not in (errno.EEXIST, errno.ENOTEMPTY) or not stage.is_dir():
                raise
    return stage


def build_exporter(repo, *, optimized=False):
    stage = exporter_source(repo)
    env = dict(os.environ, CARGO_PROFILE_DEV_DEBUG="0", CARGO_INCREMENTAL="0")
    env.setdefault("CARGO_TARGET_DIR", str(TARGET / "cargo"))
    command = ["cargo", "build", "--locked", "-p", "fe-lean-export", "--example", "symbolic_suite",
               "--message-format=json-render-diagnostics"]
    if optimized:
        command.append("--release")
    result = subprocess.run(command, cwd=stage, env=env, text=True, stdout=subprocess.PIPE)
    if result.returncode:
        raise SystemExit(result.returncode)
    for line in result.stdout.splitlines():
        artifact = json.loads(line)
        if artifact.get("executable") and artifact["target"]["name"] == "symbolic_suite":
            return Path(artifact["executable"])
    raise SystemExit("Cargo did not produce the symbolic exporter")


def export(binary, suite, out, fresh_memory, test, discover=False):
    env = dict(os.environ, FE_LEAN_INGOTS=str((ROOT / "ingots").resolve()), FE_LEAN_SUITE=str(suite),
               FE_LEAN_OUT=str(out), FE_LEAN_INITIAL_MEMORY="empty" if fresh_memory else "any")
    env.pop("FE_LEAN_TEST", None)
    env.pop("FE_LEAN_LIST", None)
    if discover:
        env["FE_LEAN_LIST"] = "1"
    if test:
        env["FE_LEAN_TEST"] = test
    run(binary, env=env)
    return json.loads((out / ("properties.json" if discover else "tests.json")).read_text())


def prepare_lean(repo, extra_targets):
    if output("git", "rev-parse", "HEAD", cwd=repo) != SEMANTICS:
        raise SystemExit(f"Check out {SEMANTICS} in {repo}")
    run("git", "diff", "--quiet", "HEAD", "--", cwd=repo)
    run("lake", "build", "Fe.EVM.Storage", "Fe.EVM.Calls", "Reasoning.EVMWord",
        *extra_targets, cwd=repo)
    binary = Path(output("lake", "env", "lean", "--print-prefix", cwd=repo)) / "bin"
    deps = [(repo / p).resolve() for p in output(
        "lake", "env", "printenv", "LEAN_PATH", cwd=repo).split(os.pathsep) if p]
    return binary, deps


def lean_environment(binary, deps, out):
    # fe-spec and fe-equivm-proofs both contribute modules to namespace Fe.
    # leanchecker requires these to be visible under a single directory.
    merged = out / "dependencies"
    (merged / "Fe").mkdir(parents=True)
    for dep in deps:
        if (dep / "Fe").is_dir():
            run("cp", "-rs", str(dep / "Fe") + "/.", merged / "Fe")
    return dict(os.environ, LEAN_PATH=os.pathsep.join(map(str, [out, merged, *deps])),
                PATH=str(binary) + os.pathsep + os.environ["PATH"])


def load_tools(directory):
    try:
        tools = json.loads((directory / "tools.json").read_text())
        fingerprint = adapter_digest()
        if (tools["adapter"] != fingerprint or tools["semantics"] != SEMANTICS
                or tools["support"] != hashlib.sha256((HERE / "TestSupport.lean").read_bytes()).hexdigest()):
            raise ValueError("tool bundle and checkout use different symbolic adapters or semantics")
        for program in (directory / "bin/fe", directory / "bin/z3", directory / "bin/export-fe-test",
                        directory / tools["lean_bin"] / "lean", directory / tools["lean_bin"] / "leanchecker"):
            if not program.is_file() or not os.access(program, os.X_OK):
                raise ValueError(f"missing executable {program}")
        for lib in tools["lean_path"]:
            if not (directory / lib).is_dir():
                raise ValueError(f"missing compiled Lean library directory {lib}")
        return tools
    except (OSError, ValueError, KeyError) as err:
        raise SystemExit(f"Invalid prepared symbolic tools in {directory}: {err}") from None


def verification_environment(tools_dir, out, semantics=None, lake_targets=()):
    if tools_dir:
        base = tools_dir.resolve()
        tools = load_tools(base)
        return dict(os.environ, LEAN_PATH=os.pathsep.join(map(str, [out, *(base / d for d in tools["lean_path"])])),
                    PATH=str(base / tools["lean_bin"]) + os.pathsep + os.environ["PATH"])
    binary, deps = prepare_lean(semantics.resolve(), lake_targets)
    return lean_environment(binary, deps, out)


def verify(out, env, proofs, tests):
    names = [p.stem for p in proofs]
    modules = ["TestSupport", "TestModel", *names, "Verified"]
    if len(set(modules)) != len(modules) or names[-1] != "Proofs":
        raise SystemExit("Pass distinct proof modules in import order ending in Proofs.lean")
    if any(not re.fullmatch(r"[A-Za-z][A-Za-z0-9_]*", n) for n in names):
        raise SystemExit("Use simple Lean module filenames in the proof list")
    for p in proofs:
        if not p.is_file():
            raise SystemExit(f"UNPROVEN {', '.join(tests)}: missing proof module {p}")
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
        result = subprocess.run(["lean", "-DwarningAsError=true", "-o", module + ".olean", module + ".lean"],
                                cwd=out, env=env)
        if result.returncode:
            source = next((p for p in proofs if p.stem == module), out / (module + ".lean"))
            raise SystemExit(f"UNPROVEN {', '.join(tests)}: Lean failed checking {source}. See diagnostic above.")
    try:
        report = output("lean", "-DwarningAsError=true", "-o", "Verified.olean", "Verified.lean",
                        cwd=out, env=env)
        run("leanchecker", "-v", *modules, cwd=out, env=env)
    except SystemExit:
        raise SystemExit(f"UNPROVEN {', '.join(tests)}: theorem validation or kernel replay failed in {out}") from None
    (out / "axioms.log").write_text(report + "\n")
    for name in tests:
        print(f"proved {name}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tools", type=Path, default=os.getenv("FE_SYMBOLIC_TOOLS"),
                        help="use a prepared tool directory for build-free export and proof replay")
    parser.add_argument("--library-proofs", action="store_true", help="discover #[test(lean)] properties and their proofs in the selected ingot")
    parser.add_argument("--test", help="exact Fe function name to export from the suite")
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
    if args.tools and args.lake_target:
        parser.error("request extra Lake targets when preparing the environment")
    if args.test and args.from_model:
        parser.error("--test selects a goal during export")
    if args.tools:
        load_tools(args.tools)
    if not args.tools and not args.from_model and not args.exporter:
        parser.error("set FE_LEAN_EXPORTER or pass --exporter")
    if not args.tools and not args.export_only and not args.semantics:
        parser.error("set FE_EQUIVM_PROOFS or pass --semantics")
    TARGET.mkdir(parents=True, exist_ok=True)
    suite = (args.suite or HERE / "suite").resolve()
    binary = None
    if not args.from_model:
        binary = (args.tools.resolve() / "bin/export-fe-test" if args.tools
                  else build_exporter(args.exporter.resolve()))
    if not args.from_model and suite in ((ROOT / "ingots/core").resolve(), (ROOT / "ingots/std").resolve()):
        fe = args.tools.resolve() / "bin/fe" if args.tools else os.getenv("FE") or shutil.which("fe")
        if not fe:
            parser.error("set FE to a prebuilt branch compiler or pass --tools for library checks")
        run(fe, "check", "--ingot", suite.name, ROOT)
    if args.library_proofs:
        if args.from_model or not args.suite:
            parser.error("--library-proofs requires --suite")
        with tempfile.TemporaryDirectory(dir=TARGET) as tmp:
            properties = export(binary, suite, Path(tmp), False, args.test, discover=True)
        if args.test and len(properties) != 1:
            raise SystemExit(f"Expected one Lean property matching {args.test}, found {len(properties)}")
        for prop in properties:
            module = Path(prop["file"]).relative_to("src").with_suffix("")
            directory = suite / "proofs" / module / prop["name"]
            proof = directory / "Proofs.lean"
            if not args.export_only and not proof.is_file():
                raise SystemExit(f"UNPROVEN {prop['qualified']}: expected proof {proof}")
            print(f"{prop['qualified']} ({suite / prop['file']})", flush=True)
            check_suite(args, binary, suite, prop["qualified"], [proof])
    else:
        check_suite(args, binary, suite, args.test, args.proofs)


def check_suite(args, binary, suite, test, proofs):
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
        tests = export(binary, suite, out, args.fresh_memory, test)
    shutil.copy(HERE / "TestSupport.lean", out)
    if args.export_only:
        stubs = ["import TestModel", "", "namespace Proofs", ""]
        for name in tests:
            stubs += [f"theorem «{name}» : FeTests.Goal_{name} := by", "  sorry", ""]
        (out / "Proofs.template.lean").write_text("\n".join([*stubs, "end Proofs", ""]))
        print("Generated goals: " + ", ".join(f"FeTests.Goal_{name}" for name in tests))
        return
    env = verification_environment(args.tools, out, args.semantics, args.lake_target)
    verify(out, env, proofs, tests)


if __name__ == "__main__":
    main()
