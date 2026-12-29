# Scan the state of a JSON string across workers

A worker can start in the middle of a quoted string. A backslash in the
previous block can change the meaning of its very first byte. This example
uses a transition on three states to summarize a block. The states are
outside a string, inside a string and immediately after an escape.

`ScanActor` computes the state transitions before each byte in a block of
up to four bytes. A worker keeps its local results and sends only block
totals. The caller scans those totals in order, then sends each worker the
transition up to its first byte. Reversing two parts can change the answer.

## Run from the repository root

Use a Fe CLI built with the WebAssembly backend, and Node.js 20 or later.

```sh
base=ingots/actor/tests
out=$(mktemp -d)
fe test --backend wasm --jobs 1 "$base/ntt_planner"
fe test --backend wasm --jobs 1 "$base/json_scan"
fe build --backend wasm --emit wasm --out-dir "$out" "$base/json_scan"
node "$base/json_scan/host.mjs" "$out/json_scan.wasm"
```

The host compares every position in a 1,019-byte input with a serial reader.
One worker uses a serial scan. With three and five workers, the host computes
successive passes over the block totals using the same Fe operation. Every
pass reads a complete result from the preceding pass. This mode needs no GPU.
It also checks identity, closure and associativity for the 27 transitions.

The [transform planner](../ntt_planner/src/lib.fe) and the parser example use
[the same choice function](../plan_choice/src/lib.fe). A layer needed by a
reader must stay visible or be copied. The parser can require separate scans
or allow a paired scan. Both examples remove unavailable choices before
comparing costs. The prices in the examples are fixed inputs. They do not
measure the machine running the commands.

## Optional external execution

To compare a shader implementation, append three arguments to the Node.js
command. These are the path to an emitter, the path to a runner and an
existing scratch directory. The tools are external to the Fe build.
The host invokes the emitter with a per-run directory, lane count, table
order and input length. It expects numbered LLVM IR files starting at
`0.ll` with a `scan_step` kernel. It invokes `llvm-as` and `llc` with NVPTX
support to check the kernels. The runner receives the directory and reads
`input.bin` and the table for each pass in `N.params`. It must write one
little-endian 32-bit result per input to `actual.bin`. The host checks that
file against the serial scan before distributing offsets to the workers.
