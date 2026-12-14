#!/usr/bin/env python3
"""Check a prepared bundle from two isolated, source-only workspaces."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[2]


def run(command, cwd, env, status):
    result = subprocess.run(command, cwd=cwd, env=env, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, text=True)
    print(result.stdout, end="", flush=True)
    if result.returncode != status:
        raise RuntimeError(f"{command} exited {result.returncode}, expected {status}")
    return result.stdout


def check_witness(tools, workspace, env):
    with (workspace / "ingots/core/src/ops.fe").open("a") as core:
        core.write("\npub fn worker_limit() -> u8 { 255 }\n")
    with (workspace / "ingots/std/src/evm/units.fe").open("a") as module:
        module.write("""
#[test(sym)]
fn worker_byte_boundary() {
    let byte = core::spec::any<u8>()
    core::spec::assert(byte < core::ops::worker_limit())
}
""")
    output = run([tools / "bin/fe-property", "check", "std", "worker_byte_boundary"], workspace, env, 1)
    if "byte: u8 = 255" not in output or "assert(byte < core::ops::worker_limit())" not in output:
        raise RuntimeError("missing Fe source or the worker's typed witness")
    command = next(line.strip().removeprefix("replay: ") for line in output.splitlines()
                   if line.strip().startswith("replay: "))
    replay = run(shlex.split(command), workspace, env, 1)
    if "byte: u8 = 255" not in replay:
        raise RuntimeError("the printed command did not reproduce the witness")


def check_proof(tools, workspace, env):
    name = "concat_keeps_prefix"
    fresh = "worker_proves_prefix"
    source = workspace / "ingots/core/src/string.fe"
    source.write_text(source.read_text().replace(f"fn {name}(", f"fn {fresh}("))
    proofs = workspace / "ingots/core/proofs/string"
    (proofs / fresh).mkdir()
    (proofs / fresh / "Proofs.lean").write_text((proofs / name / "Proofs.lean").read_text().replace(name, fresh))
    output = run([tools / "bin/fe-property", "prove", "core", fresh], workspace, env, 0)
    if f"proved {fresh}" not in output:
        raise RuntimeError("the kernel did not verify the worker's new Fe goal")

    (proofs / fresh / "Proofs.lean").write_text(f"""import TestModel
namespace Proofs
axiom unchecked : FeTests.Goal_{fresh}
theorem {fresh} : FeTests.Goal_{fresh} := unchecked
end Proofs
""")
    rejected = run([tools / "bin/fe-property", "prove", "core", fresh], workspace, env, 1)
    if "depends on unverified axiom" not in rejected or "UNPROVEN" not in rejected:
        raise RuntimeError("expected a diagnostic for the unchecked axiom")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("tools", type=Path)
    args = parser.parse_args()
    tools = args.tools.resolve()
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        commands = tmp / "commands"
        commands.mkdir()
        (commands / "python3").symlink_to(sys.executable)
        with ThreadPoolExecutor(max_workers=2) as workers:
            results = []
            for task in (check_witness, check_proof):
                workspace = tmp / task.__name__
                workspace.mkdir()
                shutil.copy2(ROOT / "fe.toml", workspace)
                shutil.copytree(ROOT / "ingots", workspace / "ingots")
                env = dict(PATH=os.pathsep.join(map(str, [tools / "bin", commands])), HOME=str(workspace))
                results.append(workers.submit(task, tools, workspace, env))
            for result in results:
                result.result()


if __name__ == "__main__":
    main()
