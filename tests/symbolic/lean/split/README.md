# Symbolic split traversal

The Fe test draws a symbolic separator length and traverses a one-byte span
with a `Pattern` that never matches. The expected result is one part and normal
completion. The original `Split::next` added the separator length after that
last part and panicked when the length was `usize::max()`.

With the pinned exporter and EquiVM environment configured as in the parent
[authoring guide](../README.md), run:

```sh
python3 tests/symbolic/lean/split/check.py
```

The script regenerates the model from Fe, compiles the theorems in
`StepProof.lean`, audits their transitive axioms, and replays the modules with
`leanchecker`. The theorems cover the driver's initial state, first `has`
check, yielded part, final `Split::next` transition, and stopping `has` check for every
symbolic pattern length on a one-byte span. `one_iteration` also proves that the
exported Fe loop runs once and returns for those inputs. It does **not** prove
the entire Fe test goal, including its input draw, assumption, and allocation. The ordinary Fe fixture
`text_split_large_pattern.fe` checks that complete execution on the EVM.
