"""Compile the test ingots and check their entry points on symbolic EVM calldata."""

import argparse
import json
import os
import re
from pathlib import Path
import shlex
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
SUITES = {
    "core": ["checkLowerBound", "checkRescale"],
    "layout": ["checkFrame", "checkStride"],
    "library": [
        "checkReplaceThenTake", "checkTupleCoordinates", "checkPackedWordBoundary",
        "checkUnalignedEndianWrite", "checkPartialAbiPrefix",
        "checkThreeByteAbiWord", "checkAddUint24", "checkElapsedHours", "checkPanicPayload",
    ],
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
            if "UNPROVEN" not in output or "assumptions excluded every execution" not in output:
                raise SystemExit("Expected a diagnostic for contradictory assumptions")
        else:
            witness = re.search(r"counterexample.*input0 = (0x[01]), input1 = (0x[01])", output)
            if not witness or witness[1] == witness[2] or (name == "independent_draws" and witness[1] != "0x1"):
                raise SystemExit(f"Expected distinct, feasible input values for {name}")
    output = expected_failure([*fe, "test", HERE / "spec", "--filter", "shift_round_trip"])
    if "require `fe test --engine symbolic`" not in output:
        raise SystemExit("Concrete execution must identify symbolic host calls")


def check_diagnostics(fe):
    path = HERE / "diagnostics.fe"
    base = [*fe, "test", "--engine", "symbolic"]
    concrete = subprocess.check_output([*fe, "test", path], cwd=ROOT, text=True)
    if "1 passed; 0 failed" not in concrete or "concrete_smoke" not in concrete:
        raise SystemExit(f"Unexpected concrete selection: {concrete}")
    output = expected_failure([*base, path])
    for message in ["1 passed; 1 failed; 1 unsupported; 1 unproven",
                    "negative: i8 = -1", "assert(negative >= 0)", "unsupported mstore"]:
        if message not in output:
            raise SystemExit(f"Missing diagnostic: {message}")
    command = shlex.split(re.search(r"^ +replay: (.*)$", output, re.M).group(1))
    replayed = expected_failure([*fe, *command[1:]])
    if "negative: i8 = -1" not in replayed:
        raise SystemExit("Replaying the witness did not reproduce the failure")

    args = [*base, path, "--filter", "symbolic_smoke", "--replay"]
    replayed = subprocess.check_output([*args, "0xab"], cwd=ROOT, text=True)
    if "REPLAY PASS" not in replayed or "1 replayed successfully" not in replayed:
        raise SystemExit(f"Expected a single-input replay: {replayed}")
    for words, message in [("", "missing replay word"), ("0xff,0x1", "consumed 1"),
                           ("0x100", "violate a draw mask"), ("invalid", "hexadecimal word")]:
        if message not in expected_failure([*args, words]):
            raise SystemExit(f"Missing replay diagnostic: {message}")
    if "no symbolic test matches" not in expected_failure([*base, path, "--exact", "--filter", "smoke"]):
        raise SystemExit("Exact selection accepted a partial name")

    report = subprocess.check_output([*base, ROOT],
                                     cwd=ROOT, text=True)
    print(report, end="", flush=True)
    for name in ("tuple_equality_checks_each_coordinate", "timestamp_advances_by_elapsed_hours",
                 "bytes3_abi_word_is_left_aligned"):
        if not re.search(r"^PASS .*::" + name + r"$", report, re.M):
            raise SystemExit(f"Missing in-module property: {name}")


def check_storage_alias_replay(fe):
    source = HERE / "storage_controls.fe"
    output = expected_failure([*fe, "test", "--engine", "symbolic", source])
    witness = re.search(
        r"counterexample.*input0 = (0x[0-9a-f]+), input1 = (0x[0-9a-f]+), "
        r"input2 = (0x[0-9a-f]+), input3 = (0x[0-9a-f]+)", output,
    )
    if witness is None:
        raise SystemExit("Expected a storage alias counterexample")
    first_slot, second_slot, first_value, second_value = (
        int(word, 16) for word in witness.groups()
    )
    if first_slot != second_slot or first_value == second_value:
        raise SystemExit("Storage witness does not falsify the property")
    command = shlex.split(re.search(r"^ +replay: (.*)$", output, re.M).group(1))
    replayed = expected_failure([*fe, *command[1:]])
    if "counterexample" not in replayed:
        raise SystemExit("Replaying the storage witness did not reproduce the failure")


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
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ir-only", action="store_true", help="run the Fe/Z3 tests and diagnostic controls")
    args = parser.parse_args()
    fe = [os.environ["FE"]] if "FE" in os.environ else ["cargo", "run", "--locked", "--release", "-p", "fe", "--"]
    with tempfile.TemporaryDirectory() as tmp:
        check_spec(fe, Path(tmp))
        check_diagnostics(fe)
        check_storage_alias_replay(fe)
        for ingot, checks in (() if args.ir_only else SUITES.items()):
            check_suite(fe, ingot, checks, Path(tmp) / ingot)
