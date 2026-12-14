# Symbolic library tests

Run `make test-symbolic` from the repository root with Python 3, HEVM 0.57.0,
Z3 and solc on `PATH`. The target runs the Fe properties and builds the HEVM test ingots with the Fe
compiler and libraries from the checkout. Set `FE` to the absolute path of
a prebuilt compiler to test its embedded libraries. This target runs separately
from `make test`.

## Library test writers

A worker gets its own checkout with `fe.toml` and `ingots/`, plus a shared prepared tool directory on its `PATH`.
Put the property in the same `.fe` module as the implementation. In core use `ingot::spec`; in std use `core::spec`.
Use `#[test(sym)]` for the Sonatina/Z3 runner and `#[test(lean)]` for an exported Lean obligation.
A property marked `#[test(sym, lean)]` can use both. Ordinary concrete runs skip those properties.

```sh
fe-property check std timestamp_advances_by_elapsed_hours
fe-property export core concat_keeps_prefix
fe-property prove core concat_keeps_prefix
```

`export` prints the path to the generated `TestModel.lean` and proof template.
Keep the finished theorem in `ingots/<ingot>/proofs/<source module>/<test>/Proofs.lean`.
For example, the proof for a test in `src/string.fe` lives under `proofs/string/`.
`prove` regenerates the goal from this worker's current Fe files, checks the proof and its axioms,
and runs `leanchecker`. A successful replay prints `proved <test>`. Changes to the library and its tests
take effect on the next run with the same binaries. Generated artifacts go to each checkout's own `target/symbolic-lean/`.
Assign a different source module to each concurrent writer. Return its source and proof changes, the command and result,
and any witness or unresolved goal. [Tool preparation and proof authoring](lean/README.md)

## Fe specification library

Run `fe test --engine symbolic tests/symbolic/spec` with Z3 on `PATH`.
An ordinary test can draw fresh values, restrict them and assert a property.

```fe
use core::spec::{any, assume, assert}

#[test]
fn shift_round_trip() {
    let byte = any<u8>()
    let shift = any<u256>()
    assume(shift <= 248)
    let word = byte as u256
    assert(((word << shift) >> shift) == word)
}
```

Each call to `any` draws a fresh input, including calls in a helper or a loop.
Implement `Sym` to build a domain type from other symbolic values.
`std::spec` re-exports the same API. The runner checks the selected functions
in unoptimized Sonatina IR. A counterexample shows the failing Fe expression when available, its source location and input bit patterns in draw order. Direct scalar draws also show their Fe type and local binding when available. The printed `--replay` command reruns that exact input sequence. An unsupported instruction reports `UNSUPPORTED`. An exploration limit or assumptions that exclude every execution report `UNPROVEN`. Both exit unsuccessfully. One test can explore up to 256 paths, 32 visits per block
per call, 32 call frames and 10,000 instructions per path. Z3 gets 30 seconds
per query.

Raw EVM `sload`/`sstore` operate on a fresh zeroed storage state in symbolic
tests. The runner tracks writes separately on each execution path and accounts
for symbolic slot aliases. This models word storage in a single test execution;
symbolic Keccak-derived keys, external calls, gas and contract deployment remain outside
the supported effects. A property that needs an arbitrary prior value should
write a value drawn with `any` before exercising the behavior.
The negative storage control in `storage_controls.fe` checks that aliased slots
yield a concrete counterexample and that its input words replay.

The suite also runs the shift property with its bound widened to 249 and
checks the reported inputs against 256-bit shift arithmetic.

## Lean-backed Fe tests

Run `make test-lean` to export ordinary `#[test]` functions and replay the
corresponding Lean proofs. The [authoring procedure](lean/README.md) covers
creating a test, generating its obligation, reusing a lemma, and sharing a proof.

The [fixed-bytes ABI test](../../ingots/std/src/abi/sol/types.fe) runs with both engines.
Its [Lean proof](../../ingots/std/proofs/abi/sol/types/bytes3_abi_word_is_left_aligned/Proofs.lean)
shows that every 24-bit payload survives left alignment and that the remaining 232 bits are zero.

The [one-byte string test](../../ingots/core/src/string.fe) checks which byte
survives concatenation when the output has room for one. Its
[Lean proof](../../ingots/core/proofs/string/concat_keeps_prefix/Proofs.lean) covers all 65,536 input pairs,
including either byte being zero. This test uses Lean because HEVM 0.57.0
cannot execute the Osaka `CLZ` instruction used by string length.

## EVM library properties

Each entry point checks a property. HEVM compares its
compiled runtime with a second contract that has the same ABI and returns
true. An assertion panic, an unexpected revert on valid input, or an
inconclusive comparison fails the check.

The [library boundary properties](library/src/properties.fe) cover replacement
and take, tuple equality, packing across two words, unaligned endian writes,
partial ABI words, Solidity `bytes3` and `uint24`, elapsed hours, and panic
payload decoding. `make test-symbolic` checks all nine on compiled bytecode.

| Property | Symbolic inputs and expected result |
| --- | --- |
| `lower_bound` | All sorted four-element `u8` arrays and every `u8` needle. Return the first qualifying index, or four. |
| `rescale` and `rescale_up` | Every raw `u256`. Converting from 18 decimals to 6 gives the floor and ceiling of division by 10¹². |
| `size_of<Self>()` | For a two-word implementor, a buffer of its size plus one accepts exactly offsets 0 through 64. |
| `storage_slots<T>()` | For every word-sized index, the offset of a two-slot element equals the index doubled modulo 2²⁵⁶. |
| `u64_chunk` | Every `u64`. Its eight little-endian bytes are followed by 24 zero bytes. |
| `SolWord.set` and `get` | Every initial word, every `u16` and byte offsets 0 through 30. The field round-trips, occupies the intended two bytes, and leaves all other bits intact. |

The layout tests also reproduce the two compiler bugs fixed in Fe #2080. With
Fe binaries built at `fb0c6748a` and `25afa1cd1`, run the same Fe source
through each compiler. The replay requires HEVM, Z3 and Foundry's `cast`.

```sh
python3 tests/symbolic/layout/backtest.py /path/to/fe-before /path/to/fe-after
```

The script requires symbolic discrepancies on the older bytecode and equivalence
on the fixed bytecode. It also checks five concrete inputs for each entry point
on each revision, including the shared failing input of one.

## Replaying the SSZ proof

The [consumer ingot](proofs/ssz/consumer/src/lib.fe) returns a deposit amount's
SSZ chunk. Its [Lean proof](proofs/ssz/ConsumerProof.lean) checks that the
exported std function is definitionally equal to the one covered by
`FeProofs.Lib.u64Chunk_exec`, then applies that theorem to the receive arm.
The conclusion covers all `u64` inputs and says the operation preserves the world.
It concerns the compiler-exported function model. The HEVM test above
checks the library's emitted bytecode independently.

Use Lean 4.35.0 and two local Git repositories. The first must contain exporter
commit `fae8daa033ad8be4e40bf8d913af477908869b23` from
[sbillig/fe](https://github.com/sbillig/fe). Check out
`ed94c8c4402f00968a3f98b2110411dd2d1ffd0f` in the second repository,
[fe-equivm-proofs](https://github.com/fe-lang/fe-equivm-proofs).

```sh
bash tests/symbolic/proofs/ssz/replay.sh /path/to/exporter /path/to/fe-equivm-proofs
```

The script builds the pinned exporter with this checkout's complete
`ingots` directory, exports the consumer, builds the upstream Lean theorem
and replays the SSZ library module and both local modules with `leanchecker`.
It prints the path to `ssz-consumer-proof.tar.gz`. The archive includes the
consumer's Fe source, every library input's hash, the exported Lean model,
the theorem and a verifier.

A recipient can extract the archive and run `bash verify.sh /path/to/fe-equivm-proofs`
with Lean 4.35.0. This checks the theorem against the supplied model without
Fe, HEVM or an LLM. Running the full exporter command above also checks how
that model was derived from a particular Fe checkout.
