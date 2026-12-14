# Writing a Lean-backed Fe test

Write a library property in its Fe module with `#[test(lean)]`. Standalone suites can also use plain `#[test]`. The exporter follows the test and
the core and std functions it calls, then generates a Lean proposition named
`FeTests.Goal_<test_name>`. Review and share the Fe test, the proof of that
proposition, and any reusable lemmas together.

## Prepare a worker environment

On the Linux preparation host, build Fe once and supply the exporter and semantics checkouts described below.
Use Python 3.11 or newer, the pinned Lean toolchain and GNU cp.

```sh
cargo build --locked --release -p fe
python3 -B tests/symbolic/lean/prepare.py /path/to/fe-property-tools --fe target/release/fe
```

The resulting relocatable directory contains the Fe binary, Z3, the Fe-to-Lean exporter, Lean, leanchecker,
the compiled EquiVM libraries, and the authoring command. `tools.json` records versions, upstream revisions
and binary digests. Mount the directory read-only in each compatible Linux environment and prepend its
`bin` directory to `PATH`. Each worker needs Python 3, the system libraries for those binaries, and a
writable Fe library workspace. The worker commands use the binaries directly.
To validate a bundle before handing it to writers, run
`python3 tests/symbolic/worker_smoke.py /path/to/fe-property-tools` on the preparation host.
It creates two source-only workspaces. One checks a new std property against an edited core dependency and replays its typed counterexample. The other verifies a new proof and checks that an unverified axiom is rejected. Only Python and the bundle are on the workers’ search path.

From a worker checkout, `fe-property export core concat_keeps_prefix` generates the model and stub.
The proof belongs in `ingots/core/proofs/string/concat_keeps_prefix/Proofs.lean`.
`fe-property prove core concat_keeps_prefix` re-exports the current Fe source before checking the theorem.
Use the qualified name printed by discovery when two modules have properties with the same name.
The current Fe compiler checks the source ingot before export. The pinned exporter also checks the modules of the functions it translates. The coordinator can replay every marked Lean property with the following command for each ingot.

```sh
python3 tests/symbolic/lean/check.py --tools /path/to/fe-property-tools --library-proofs --suite ingots/core
```

## Preparation host dependencies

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

1. Put a parameterless, unit-returning Fe function beside its implementation. Draw inputs with
   `any<T>()`, state preconditions with `assume`, and assert an independent expectation. This
   property in `ingots/std/src/abi/sol/types.fe` runs under both Z3 and Lean.

   ```fe
   #[test(sym, lean)]
   fn bytes3_abi_word_is_left_aligned() {
       let value = (core::spec::any<u32>() & 0xffffff) as u256
       let word = FixedBytes<3> { val: value }.word()
       core::spec::assert(word >> 232 == value)
       core::spec::assert((word << 24) == 0)
   }
   ```

2. Run `fe-property export std bytes3_abi_word_is_left_aligned` inside the workspace.
   The printed directory contains the generated definitions in `TestModel.lean` and a theorem
   stub in `Proofs.template.lean`. It also contains `tests.json` with the selected goal.
3. Write the proof in `ingots/std/proofs/abi/sol/types/bytes3_abi_word_is_left_aligned/Proofs.lean`.
   Keep its theorem in namespace `Proofs` with the exact Fe function name and exported goal type.
   This [proof](../../../ingots/std/proofs/abi/sol/types/bytes3_abi_word_is_left_aligned/Proofs.lean)
   uses EquiVM word lemmas to show that shifting a bounded payload left and back preserves every bit.
   For properties with assumptions, `FeTest.Valid` requires that every input finishes or discards
   and that at least one input finishes.
4. Run `fe-property prove std bytes3_abi_word_is_left_aligned`. This regenerates the model
   from the Fe source, checks the theorem and its transitive axioms, and runs `leanchecker`.
   A missing proof, `sorry`, an extra axiom, or an unsupported export exits unsuccessfully.
   Run `fe-property check std bytes3_abi_word_is_left_aligned` to check the same Fe test with Z3.

The opt-in coordinator target `make test-lean` checks the existing standalone suites and discovers
the marked properties in both library ingots. With `FE_SYMBOLIC_TOOLS` set to a prepared bundle,
it uses those tools throughout.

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

Two [module-local iterator tests](../../../ingots/core/src/iter.fe) call the
real `Skip::start` and `StepBy::next` adapters over `0 .. limit`. Their
[Skip proof](../../../ingots/core/proofs/iter/skip_arbitrary_range_cursor/Proofs.lean)
and [StepBy proof](../../../ingots/core/proofs/iter/step_by_arbitrary_range_cursor/Proofs.lean)
show that the resulting cursor is the smaller of the requested step count and
the range end for arbitrary `usize` words. The StepBy property applies to
positive strides and nonempty ranges. These proofs cover billion-step inputs
without running the iterations, but such EVM execution would still consume gas.

The [binary search tests](binary_search/src/lib.fe) use a sorted virtual sequence
of zeros followed by twos. Its length and the position where the twos begin are
independent symbolic words. Every index access asserts its bounds. The
[loop proof](binary_search/Proofs.lean) shows that the interval contains the
insertion position and shrinks on each iteration. This covers empty sequences,
duplicates, missing keys and maximum-length sequences in the exported model.
Both complete goals run under `make test-lean`.

The [large loop test](large_loop/src/lib.fe) has no symbolic input. It increments
a counter one billion times and checks the result. Its [Lean proof](large_loop/Proofs.lean)
uses induction on the distance to the limit, so checking the exported model does
not execute each iteration. This demonstrates proof of a long-running test; it
does not establish that a billion-step EVM transaction fits within gas limits.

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
