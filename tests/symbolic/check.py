"""Compile the test ingots and check their entry points on symbolic EVM calldata."""

import json
import os
from pathlib import Path
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
SUITES = {"core": ["checkLowerBound", "checkRescale"], "std": ["checkSsz", "checkSolWord"]}


def check_suite(ingot, checks, out):
    fe = ["cargo", "run", "--locked", "--release", "-p", "fe", "--"]
    if "FE" in os.environ:
        fe = [os.environ["FE"]]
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
    with tempfile.TemporaryDirectory() as tmp:
        for ingot, checks in SUITES.items():
            check_suite(ingot, checks, Path(tmp) / ingot)
