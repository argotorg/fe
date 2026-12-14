# Symbolic range adapters

The two Fe tests draw an arbitrary `usize` and traverse the real `core::iter`
`Skip` or `Take` driver over the two values in `4 .. 6`. They assert the count
and sum against the range values for offsets or limits 0, 1, and every larger
word. `Proofs.lean` proves both complete exported Fe test goals. In particular,
the proofs include the generated driver transitions, loop, assertions, and
symbolic input draw; there are no unproved cases or assumptions on the input.

From the repository root, with the exporter and EquiVM environment described
in the [Lean guide](../README.md), run:

```sh
python3 tests/symbolic/lean/check.py \
  --suite tests/symbolic/lean/skip_range \
  --proofs tests/symbolic/lean/skip_range/Proofs.lean
```

The checker regenerates the model, audits transitive axioms, and replays the
proofs with leanchecker. The separate
`crates/fe/tests/fixtures/fe_test/range_skip_take_boundaries.fe` fixture checks
offsets and limits 0, 1, 2, 3, and `usize::max()` in compiled EVM and native
code at O0 and O2. The Lean result concerns the exported Fe model; no bytecode
refinement proof is claimed.
