"""Compile the test ingots and check their entry points on symbolic EVM calldata."""

import json
import os
import re
from pathlib import Path
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
SUITES = {
    "core": ["checkLowerBound", "checkRescale"],
    "layout": ["checkFrame", "checkStride"],
    "std": ["checkSsz", "checkSolWord"],
}


def expected_failure(command):
    result = subprocess.run(command, cwd=ROOT, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    print(result.stdout, end="", flush=True)
    if result.returncode != 1:
        raise SystemExit(f"Expected exit status 1 for {command}")
    return result.stdout


def check_spec(fe, tmp):
    subprocess.run([*fe, "test", "--engine", "symbolic", HERE / "spec"], cwd=ROOT, check=True)
    source = (HERE / "spec/src/lib.fe").read_text()
    control = tmp / "control.fe"
    control.write_text(source.replace("shift <= 248", "shift <= 249"))
    output = expected_failure([*fe, "test", "--engine", "symbolic", "--filter", "shift_round_trip", control])
    witness = re.search(r"counterexample.*input0 = (0x[0-9a-f]+), input1 = (0x[0-9a-f]+)", output)
    if witness is None:
        raise SystemExit("Expected a counterexample for bound 249")
    byte, shift = (int(value, 16) for value in witness.groups())
    if not (0 <= byte <= 255 and shift <= 249 and ((byte << shift) % (1 << 256)) >> shift != byte):
        raise SystemExit("Reported inputs do not falsify the property")

    for name in ("independent_draws", "fresh_inputs_in_a_loop", "contradictory_assumptions"):
        output = expected_failure([*fe, "test", "--engine", "symbolic", "--filter", name, HERE / "controls.fe"])
        if name == "contradictory_assumptions":
            if "inconclusive: assumptions excluded every execution" not in output:
                raise SystemExit("Expected a diagnostic for contradictory assumptions")
        else:
            witness = re.search(r"counterexample.*input0 = (0x[01]), input1 = (0x[01])", output)
            if not witness or witness[1] == witness[2] or (name == "independent_draws" and witness[1] != "0x1"):
                raise SystemExit(f"Expected distinct, feasible input values for {name}")
    output = expected_failure([*fe, "test", HERE / "spec", "--filter", "shift_round_trip"])
    if "require `fe test --engine symbolic`" not in output:
        raise SystemExit("Concrete execution must identify symbolic host calls")


def check_suite(fe, ingot, checks, out):
    subprocess.run([*fe, "build", HERE / ingot, "--out-dir", out], cwd=ROOT, check=True)
    contract = f"{ingot.capitalize()}Properties"
    expected = f"{ingot.capitalize()}Expected"
    abi = json.loads((out / f"{contract}.abi.json").read_text())
    if abi != json.loads((out / f"{expected}.abi.json").read_text()):
        raise SystemExit(f"Reference ABI differs for {contract}")
    functions = [f for f in abi if f["type"] == "function"]
    if sorted(f["name"] for f in functions) != sorted(checks):
        raise SystemExit(f"Unexpected set of property functions in {contract}")
    for function in functions:
        inputs = ",".join(arg["type"] for arg in function["inputs"])
        signature = f"{function['name']}({inputs})"
        print(f"Checking {signature}", flush=True)
        command = [
            "hevm", "equivalence",
            "--code-a-file", out / f"{contract}.runtime.bin",
            "--code-b-file", out / f"{expected}.runtime.bin",
            "--sig", signature, "--num-solvers", "1", "--smttimeout", "30",
        ]
        result = subprocess.run(command, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        print(result.stdout, end="", flush=True)
        if result.returncode or "No discrepancies found" not in result.stdout:
            raise SystemExit(f"Incomplete or failed symbolic check for {signature}")


if __name__ == "__main__":
    fe = [os.environ["FE"]] if "FE" in os.environ else ["cargo", "run", "--locked", "--release", "-p", "fe", "--"]
    with tempfile.TemporaryDirectory() as tmp:
        check_spec(fe, Path(tmp))
        for ingot, checks in SUITES.items():
            check_suite(fe, ingot, checks, Path(tmp) / ingot)
