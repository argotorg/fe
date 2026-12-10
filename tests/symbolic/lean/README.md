# Writing a Lean-backed Fe test

Write the property once as a Fe `#[test]`. The exporter follows the test and
the core and std functions it calls, then generates a Lean proposition named
`FeTests.Goal_<test_name>`. Review and share the Fe test, the proof of that
proposition, and any reusable lemmas together.

## Set up the tools

Use the Rust tools for this checkout, Python 3, Git, tar, patch, GNU cp, and
Lean 4.35.0 with Lake. Point these variables at local Git checkouts.

```sh
export FE_LEAN_EXPORTER=/path/to/sbillig-fe
export FE_EQUIVM_PROOFS=/path/to/fe-equivm-proofs
```

The [Fe exporter](https://github.com/sbillig/fe) checkout must contain
`fae8daa033ad8be4e40bf8d913af477908869b23`. The runner stages that revision
under `target/symbolic-lean` with the [generic layout fix](layout-2080.patch)
backported from upstream Fe commit `25afa1cd1` (#2080). Without the backport
the exporter prematurely folds both layouts exercised by the layout suite.
The runner supplies this checkout's `ingots/core` and
`ingots/std` at export time. Use a clean checkout of
[fe-equivm-proofs](https://github.com/fe-lang/fe-equivm-proofs) at
`ed94c8c4402f00968a3f98b2110411dd2d1ffd0f`. On a fresh checkout, running
`lake exe cache get` there first can save rebuilding Mathlib.

## Add a property

1. Add a parameterless, unit-returning test with a unique ASCII identifier to
   [the Fe suite](suite/src/lib.fe). Draw inputs with `any<T>()`, state genuine
   preconditions with `assume`, and call the actual implementation in the assertion.

   ```fe
   #[test]
   fn signed_byte_fits() {
       let value = any<i8>()
       assert(value.to_packed() <= 255)
   }
   ```

2. Generate the obligations from the repo root.

   ```sh
   python3 tests/symbolic/lean/check.py --export-only
   ```

   In the printed directory, `TestModel.lean` contains the translated definitions
   and goals. `Proofs.template.lean` contains one theorem stub per test. Copy the
   **new declaration** into [Proofs.lean](proofs/Proofs.lean) and replace its
   `sorry` with a proof. Edit the Fe source whenever the assertion needs to change.

3. Reuse existing lemmas. For the example, Lean checks by definitional equality
   that the Fe body is one signed byte draw followed by a width check. The same
   theorem handles the other four signed widths.

   ```lean
   theorem signed_byte_fits : Goal_signed_byte_fits := by
     change FeTest.Valid (any_i8 >>= checkWidth 8 (UInt256.ofNat 255))
     exact width_test _ _ _ (by decide) (fun _ => rfl)
   ```

   For a new family of properties, put facts about words or library operations in
   a separate module. [Packing.lean](proofs/Packing.lean) shows how to import
   EquiVM's word lemmas independently of any test ingot. For tests that use
   `assume`, prove every input finishes or discards, then give one input that
   actually finishes. The sign-bit test uses the byte `0xff` as its witness.

4. Run the complete check before sharing the change.

   ```sh
   make test-lean
   ```

   This regenerates the model from Fe, type-checks a named proof against **every**
   discovered goal, checks the proofs' transitive axioms, and runs `leanchecker`.
   A missing proof, `sorry`, an extra axiom, or an unsupported export fails the run.
   A successful run prints each proved test name. This target is opt-in.

The [arithmetic and aggregate tests](suite/src/abstractions.fe) cover 512-bit
product carries, wide quotient overflow, word counts, 24-bit storage lanes, decimal ceilings at scale
10⁷⁷, and moving an option payload. [FullProduct.exact_limbs](proofs/FullProduct.lean)
proves both limbs against natural-number multiplication for **any two words**.
[LibraryChecks.lean](proofs/LibraryChecks.lean) reuses it in the Fe test with
one operand fixed to the largest word.

The [text-search tests](search/src/lib.fe) exercise the default `Text` search
and the optimized string-literal search. Both construct an empty span through
the public allocator and use `--fresh-memory` to start with empty EVM memory.
The [search proofs](search/Proofs.lean) cover every starting offset. The
library lemmas also cover any span when the starting offset is at or beyond its
end and the pattern is nonempty. Both searches previously panicked at
`usize::max()` before reading a byte.

The separate [split traversal suite](split/README.md) exports a Fe loop with a
symbolic separator length. Its Lean theorems prove the driver's start, yield,
advance and stop transitions and unfold the loop to prove one complete iteration.
The enclosing Fe test goal remains open;
the EVM fixture exercises the full execution with the largest separator length.

The [range adapter suite](skip_range/README.md) proves both complete Fe test
goals for `skip` and `take` over `4 .. 6` for every `usize` offset or limit.
It checks loop counts and value sums for the empty, single-item, and two-item
cases. A separate EVM and native fixture checks the corresponding compiled
paths at O0 and O2.

The [binary search tests](binary_search/src/lib.fe) use a sorted virtual sequence
of zeros followed by twos. Its length and the position where the twos begin are
independent symbolic words. Every index access asserts its bounds. The
[loop proof](binary_search/Proofs.lean) shows that the interval contains the
insertion position and shrinks on each iteration. This covers empty sequences,
duplicates, missing keys and maximum-length sequences in the exported model.
Both complete goals run under `make test-lean`.

The signed-byte set property checks that packed storage returns eight bits while
the set's value and mapping key retain the original sign-extended word. The Lean
kernel checks all 256 signed byte patterns. A separate language property checks
that a negative constant in a match arm agrees with ordinary equality. On
`3b9c0ee10`, a pattern for `-3` matched `3`. Commit `aa2085d7b` fixed it.

## Iterate or share

While changing only Lean, reuse the exported directory from step 2.

```sh
python3 tests/symbolic/lean/check.py --from-model /path/to/exported-directory
```

For a separate test ingot, pass `--suite path/to/ingot --proofs Helpers.lean Proofs.lean`.
List local proof modules in import order and end with `Proofs.lean`. Additional
upstream Lake modules can be built with repeated `--lake-target Module.Name`.
To share a model for independent replay, include `TestModel.lean`, `tests.json`,
and the proof sources. A recipient with this runner and the pinned semantics can
pass `--from-model` and `--proofs` to check them without Fe, Z3, or an LLM.
Rerun from the Fe ingot to verify which sources produced the model.

## What a passing proof establishes

By default, for every environment, initial EVM world and stream of input words, the
translated test must return normally or discard through a failed assumption.
Each draw consumes the next word, including draws inside helpers. At least one
stream must return normally for each environment and world. An assertion panic,
unexpected revert or divergence on any stream fails the property. These rules are
defined in [TestSupport.lean](TestSupport.lean). The optional `--fresh-memory`
export instead generates `ValidFreshMemory` goals. Only the initial memory field
is set to empty. Model-only replay preserves the scope written in each goal.

This is a theorem about the **compiler-exported Fe model** using
`fe-equivm-proofs` and EquiVM's word semantics. Connecting a particular bytecode
artifact to this theorem requires a separate refinement proof. For a quick
independent check of supported operations in Sonatina IR, use the symbolic CLI.

```sh
fe test --engine symbolic --filter signed_byte_fits tests/symbolic/lean/suite
```

For example, tightening the bound from 255 to 254 yields the counterexample
`0xff`. The `SolWord.set` neighbor test exercises an aggregate that this IR
runner currently reports as inconclusive. The Lean suite covers it.
