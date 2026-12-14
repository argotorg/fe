"""Replay both compiler bugs fixed by Fe #2080 against two local Fe binaries."""
import argparse
from pathlib import Path
import re
import subprocess
import tempfile


def run(*args):
    return subprocess.run(args, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)


def verify(fe, fixed, out):
    built = run(fe, "build", Path(__file__).resolve().parent, "-O1", "--out-dir", out)
    if built.returncode:
        raise SystemExit(built.stdout)
    actual = out / "LayoutProperties.runtime.bin"
    reference = out / "LayoutExpected.runtime.bin"
    for name in ("checkFrame", "checkStride"):
        signature = f"{name}(uint256)"
        eq = run("hevm", "equivalence", "--code-a-file", actual, "--code-b-file", reference,
                 "--sig", signature, "--num-solvers", "1", "--smttimeout", "30")
        expected_status, marker = (0, "No discrepancies found") if fixed else (1, "Not equivalent.")
        if eq.returncode != expected_status or marker not in eq.stdout:
            raise SystemExit(f"{signature}: unexpected symbolic result\n{eq.stdout}")
        # Input 0 exercises the common passing path. Input 1 exposes both old faults.
        for value in (0, 1, 64, 65, 2**256 - 1):
            data = subprocess.check_output(["cast", "calldata", signature, str(value)], text=True).strip()
            evm = run("hevm", "exec", "--code-file", actual, "--calldata", data)
            word = re.search(r"Return: 0x([0-9a-fA-F]{64})\b", evm.stdout)
            expected = fixed or value == 0 or (name == "checkFrame" and value > 64)
            if evm.returncode or not word or int(word[1], 16) != int(expected):
                raise SystemExit(f"{name}({value}): unexpected result\n{evm.stdout}")
            print(f"{fe.name}: {name}({value}) returned {int(expected)}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("before", type=Path, help="Fe built at fb0c6748a")
    parser.add_argument("after", type=Path, help="Fe built at 25afa1cd1")
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as temp:
        verify(args.before.resolve(), False, Path(temp) / "before")
        verify(args.after.resolve(), True, Path(temp) / "after")
