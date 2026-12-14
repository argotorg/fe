#!/usr/bin/env python3
"""Re-export the split test and check its symbolic final-step theorem."""
import os
from pathlib import Path
import shutil
import sys
import tempfile

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
import check as lean_tests


def main():
    exporter = os.environ.get("FE_LEAN_EXPORTER")
    semantics = os.environ.get("FE_EQUIVM_PROOFS")
    tools = Path(os.environ["FE_SYMBOLIC_TOOLS"]).resolve() if "FE_SYMBOLIC_TOOLS" in os.environ else None
    if not tools and (not exporter or not semantics):
        raise SystemExit("Set FE_LEAN_EXPORTER and FE_EQUIVM_PROOFS")

    lean_tests.TARGET.mkdir(parents=True, exist_ok=True)
    out = Path(tempfile.mkdtemp(prefix="split-", dir=lean_tests.TARGET))
    print(f"Generated model and proof artifacts: {out}", flush=True)
    if tools:
        lean_tests.load_tools(tools)
    binary = tools / "bin/export-fe-test" if tools else lean_tests.build_exporter(Path(exporter).resolve())
    tests = lean_tests.export(binary, HERE, out, fresh_memory=True, test=None)
    if tests != ["split_never_matching_pattern_yields_one_part"]:
        raise SystemExit(f"Unexpected exported tests: {tests}")
    shutil.copy(HERE.parent / "TestSupport.lean", out)
    shutil.copy(HERE / "StepProof.lean", out)
    env = lean_tests.verification_environment(tools, out, Path(semantics) if semantics else None)
    (out / "Verified.lean").write_text("""import Lean.Util.CollectAxioms
import StepProof

run_cmd do
  let allowed := #[``propext, ``Classical.choice, ``Quot.sound]
  for name in #[``StepProof.first_part, ``StepProof.has_first, ``StepProof.at_first,
                ``StepProof.final_step_all_widths, ``StepProof.has_finished,
                ``StepProof.one_iteration] do
    let axioms ← Lean.collectAxioms name
    for ax in axioms do
      unless allowed.contains ax do
        throwError \"{name} depends on unverified axiom {ax}\"
    Lean.logInfo m!\"{name}: {axioms}\"
""")
    modules = ["TestSupport", "TestModel", "StepProof", "Verified"]
    for module in modules:
        report = lean_tests.output("lean", "-DwarningAsError=true", "-o", module + ".olean",
                                   module + ".lean", cwd=out, env=env)
        if report:
            print(report)
    lean_tests.run("leanchecker", "-v", *modules, cwd=out, env=env)
    print("proved one exported split-loop iteration for every symbolic pattern width")


if __name__ == "__main__":
    main()
