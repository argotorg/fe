"""Generate an independent Python integer oracle for chained modular arithmetic."""

from pathlib import Path
import random

MAX = 2**256 - 1
rng = random.Random(0xFE20261211)
coefficients = [MAX, 0, 1, MAX - 1] + [rng.getrandbits(256) for _ in range(20)]
cases = [
    (MAX, MAX - 188),
    (MAX - 1, 2**128 + 51),
    (rng.getrandbits(256), 2**64 - 59),
    (rng.getrandbits(256), 0),
    (rng.getrandbits(256), 1),
]

path = Path(__file__).with_name("modular_horner_reference.fe")
with path.open("w") as out:
    out.write("""// Python arbitrary-precision oracle from generate_modular_horner.py.
// Horner chains exercise the 257-bit add and 512-bit multiply intermediates
// repeatedly, with moduli that differ radically in width.
use core::hint::black_box
use core::num::{addmod, mulmod}

const COEFFICIENTS: [u256; 24] = [
""")
    for coefficient in coefficients:
        out.write(f"    0x{coefficient:064x},\n")
    out.write("]\n\nconst CASES: [(u256, u256, [u256; 24]); 5] = [\n")
    for x, modulus in cases:
        intermediate = []
        state = 0
        for coefficient in coefficients:
            state = (state * x + coefficient) % modulus if modulus else 0
            intermediate.append(state)
        out.write(f"    (0x{x:064x}, 0x{modulus:064x}, [\n")
        for value in intermediate:
            out.write(f"        0x{value:064x},\n")
        out.write("    ]),\n")
    out.write("""
]

#[test]
fn modular_horner_matches_python_at_every_step() {
    for (x, modulus, expected) in CASES {
        let runtime_x = black_box(x)
        let runtime_modulus = black_box(modulus)
        var state: u256 = 0
        for i in 0..24 {
            state = addmod(mulmod(state, runtime_x, runtime_modulus), COEFFICIENTS[i], runtime_modulus)
            assert!(state == expected[i])
        }
    }
}
""")
