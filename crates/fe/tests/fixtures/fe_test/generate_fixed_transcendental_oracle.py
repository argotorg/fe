"""Generate Decimal-reference cases for the 18-decimal exp, ln, and powf APIs.

Run from the directory holding fixed_transcendental_oracle.fe. Values are
deterministic. The checked-in Fe source is formatted with `fe fmt` afterward.
"""

from decimal import Decimal, localcontext
from pathlib import Path
from random import Random
import subprocess


S = 10**18
SIGNED_MAX = (1 << 255) - 1
EXP_MIN = -41446531673892822312
EXP_MAX = 135305999368893231588
RNG = Random(20261213)


def unique(values):
    return list(dict.fromkeys(values))


def output_array(lines, name, values, tuple_type):
    lines.append(f"const {name}: [{tuple_type}; {len(values)}] = [")
    for row in values:
        lines.append("    (" + ", ".join(str(value) for value in row) + "),")
    lines += ["]", ""]


with localcontext() as ctx:
    ctx.prec = 140
    ln2 = Decimal(2).ln()
    exp_inputs = [EXP_MIN, EXP_MIN + 1, EXP_MAX - 1, EXP_MAX, 0, -S, S]
    for k in [-59, -40, -10, -1, 0, 1, 2, 10, 40, 100, 150, 194]:
        pivot = int(ln2 * k * S)
        exp_inputs += [pivot - 1, pivot, pivot + 1]
    exp_inputs += [RNG.randrange(-40 * S, 135 * S) for _ in range(60)]
    exp_inputs = unique(x for x in exp_inputs if EXP_MIN <= x <= EXP_MAX)
    exp_cases = []
    for x in exp_inputs:
        expected = int((Decimal(x) / S).exp() * S)
        tolerance = max(5, expected // 10**17)
        exp_cases.append((x, max(0, expected - tolerance), expected + tolerance))

    ln_inputs = [1, 2, S - 1, S, S + 1, SIGNED_MAX]
    for k in [1, 2, 8, 16, 32, 64, 96, 128, 160, 192, 224, 254]:
        ln_inputs += [(1 << k) - 1, 1 << k, (1 << k) + 1]
    ln_inputs += [RNG.getrandbits(RNG.randrange(1, 255)) or 1 for _ in range(60)]
    ln_inputs = unique(x for x in ln_inputs if 0 < x <= SIGNED_MAX)
    ln_cases = []
    for raw in ln_inputs:
        expected = int((Decimal(raw) / S).ln() * S)
        ln_cases.append((raw, expected - 20, expected + 20))

    bases = [
        1, 2, 10**6, 10**12, 10**15, 5 * 10**17,
        S - 1, S, S + 1, 15 * 10**17, 2 * S,
        10 * S, 10**24, 10**36, SIGNED_MAX,
    ]
    exponents = [
        -3 * S, -25 * 10**17, -S, -5 * 10**17,
        0, 5 * 10**17, S, 15 * 10**17, 2 * S, 3 * S,
    ]
    pow_cases = []
    for raw in bases:
        for exponent in exponents:
            if raw == SIGNED_MAX and exponent == S:
                # Solady compatibility: ln(max) hits exp's conservative cutoff.
                continue
            expected = int(((Decimal(raw) / S).ln() * (Decimal(exponent) / S)).exp() * S)
            if expected > SIGNED_MAX:
                continue
            tolerance = max(5, expected // 10**17)
            pow_cases.append((raw, exponent, max(0, expected - tolerance), expected + tolerance))

    lines = [
        "// Independent high-precision Python Decimal expectations; see generator.",
        "use core::fixed::{SWad, Wad}",
        "use core::hint::black_box",
        "",
    ]
    output_array(lines, "EXP_CASES", exp_cases, "(i256, u256, u256)")
    output_array(lines, "LN_CASES", ln_cases, "(u256, i256, i256)")
    output_array(lines, "POW_CASES", pow_cases, "(u256, i256, u256, u256)")
    lines += [
        "#[test]",
        "fn exponential_matches_decimal_reference() {",
        "    for (raw, low, high) in EXP_CASES {",
        "        let result = SWad::from_raw(black_box(raw)).exp().raw()",
        "        assert!(result >= low && result <= high)",
        "    }",
        "}",
        "",
        "#[test]",
        "fn logarithm_matches_decimal_reference() {",
        "    for (raw, low, high) in LN_CASES {",
        "        let result = Wad::from_raw(black_box(raw)).ln().raw()",
        "        assert!(result >= low && result <= high)",
        "    }",
        "}",
        "",
        "#[test]",
        "fn fractional_power_matches_decimal_reference() {",
        "    for (base, exponent, low, high) in POW_CASES {",
        "        let result = Wad::from_raw(black_box(base))",
        "            .powf(SWad::from_raw(black_box(exponent))).raw()",
        "        assert!(result >= low && result <= high)",
        "    }",
        "}",
        "",
    ]
    out = Path("fixed_transcendental_oracle.fe")
    out.write_text("\n".join(lines))
    subprocess.run(["fe", "fmt", str(out)], check=True)
    print(f"exp={len(exp_cases)} ln={len(ln_cases)} pow={len(pow_cases)} bytes={out.stat().st_size}")
