"""Independent Python model of signed aggregate updates through enum joins."""

from pathlib import Path

COUNT = 96
MUL128 = 0x123456789ABCDEF


def candidate(step):
    a = step * 37 % 199 - 99
    b = (-(1 << 63) + step * 1_000_003) if step % 2 == 0 else ((1 << 63) - 1 - step * 999_983)
    c = (-(1 << 127) + step * MUL128) if step % 2 == 0 else ((1 << 127) - 1 - step * MUL128)
    return a, b, c, step % 3 == 0


state = (0, -1, 1, False)
expected = []
for step in range(COUNT):
    fresh = candidate(step)
    kind = step % 4
    if kind == 0:
        state = fresh
    elif kind == 1:
        state = state[0], fresh[1], state[2], fresh[3]
    elif kind == 2:
        state = fresh[0], state[1], fresh[2], state[3]
    if step % 7 == 0:
        state = state[0], state[1], state[2], not state[3]
    expected.append(state)

path = Path(__file__).with_name("branch_aggregate_signed_oracle.fe")
with path.open("w") as out:
    out.write("""// Python model: generate_branch_aggregate.py. Signed extremes live in
// copied enum payloads, joined with an existing aggregate inside a loop.
use core::hint::black_box
use core::num::IntDowncast

struct Packet { a: i8, b: i64, c: i128, flag: bool }
impl Copy for Packet {}

enum Choice { New(Packet), MergeB(Packet), MergeAC(Packet), Keep }
impl Copy for Choice {}

fn candidate(_ step: usize) -> Packet {
    let small: i16 = (step * 37 % 199).downcast_unchecked()
    let narrow: i64 = step.downcast_unchecked()
    let wide: i128 = step.downcast_unchecked()
    let a: i8 = (small - 99).downcast_unchecked()
    let b = if step % 2 == 0 {
        i64::min() + narrow * 1000003
    } else {
        i64::max() - narrow * 999983
    }
    let c = if step % 2 == 0 {
        i128::min() + wide * 0x123456789abcdef
    } else {
        i128::max() - wide * 0x123456789abcdef
    }
    Packet { a, b, c, flag: step % 3 == 0 }
}

fn advance(_ old: Packet, _ step: usize) -> Packet {
    let fresh = candidate(step)
    let decision = if step % 4 == 0 {
        Choice::New(fresh)
    } else if step % 4 == 1 {
        Choice::MergeB(fresh)
    } else if step % 4 == 2 {
        Choice::MergeAC(fresh)
    } else {
        Choice::Keep
    }
    let var next = match decision {
        Choice::New(value) => value,
        Choice::MergeB(value) => Packet { a: old.a, b: value.b, c: old.c, flag: value.flag },
        Choice::MergeAC(value) => Packet { a: value.a, b: old.b, c: value.c, flag: old.flag },
        Choice::Keep => old,
    }
    if step % 7 == 0 { next.flag = !next.flag }
    next
}

const EXPECTED: [(i8, i64, i128, bool); 96] = [
""")
    for a, b, c, flag in expected:
        out.write(f"    ({a}, {b}, {c}, {'true' if flag else 'false'}),\n")
    out.write("""
]

#[test]
fn branch_joined_signed_aggregates_match_python_model() {
    var state = Packet { a: 0, b: -1, c: 1, flag: false }
    for i in 0..96 {
        state = advance(state, black_box(i))
        let want = EXPECTED[i]
        assert!(state.a == want.0)
        assert!(state.b == want.1)
        assert!(state.c == want.2)
        assert!(state.flag == want.3)
    }
}
""")
print(path)
