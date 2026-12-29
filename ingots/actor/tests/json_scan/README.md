# Scan the state of a JSON string across workers

A worker can start in the middle of a quoted string. A backslash in the
previous block can change the meaning of its very first byte. This example
uses a transition on three states to summarize a block. The states are
outside a string, inside a string and immediately after an escape.

A worker can send a `ScanBlock` to `ScanActor` or call `scan_word` directly.
Both compute the state transitions before each byte in a block of up to
four bytes. The worker keeps the local prefixes and sends only block totals.
The caller scans those totals in order, then sends each worker the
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

The host tries all 121 blocks of zero to four bytes drawn from the three
byte classes. It checks each function and actor reply against a serial reader.
It also checks identity, closure and associativity for all 27 transitions.

Fe chooses a block implementation and a scan of the block totals together
at compile time. For example, four-byte blocks need 256 slots including
the leading identity. With 64 lanes per group that takes four workgroups.
The cheaper two-byte blocks need eight groups at that width. They are
ineligible if the caller allows only four.

The host checks all 1,019 positions under five plans. One uses a single
worker. Two use three workers with either a function or an actor. The final
two use five workers with a parallel or a sequential scan of the totals.
If no available pair fits, the host starts no workers. The default replay
runs parallel passes locally, each reading only the preceding pass.

The [transform planner](../ntt_planner/src/lib.fe) and the parser example use
[the same choice function](../plan_choice/src/lib.fe). A layer needed by a
reader must stay visible or be copied. The parser can require separate scans
or allow a paired scan. Both examples remove unavailable choices before
comparing costs. The prices in the examples are fixed inputs. They do not
measure the machine running the commands.

## Optional external execution

To run the parallel passes as shaders, append three arguments to the Node.js
command. Supply a shader emitter, a runner and an existing scratch directory.
For example, the [Sonatina shader backend](https://github.com/fe-lang/sonatina/pull/700)
provides `scan_probe` and separate Vulkan, WebGPU and CUDA runners.

The host invokes the emitter with a per-run directory, lane count, table
order and input length. It expects numbered LLVM IR files starting at
`0.ll` with a `scan_step` kernel. It invokes `llvm-as` and `llc` with NVPTX
support to check the kernels. The runner receives the directory and reads
`input.bin`, `expected.bin` and the table for each pass in `N.params`.
It must write one little-endian 32-bit result per input to `actual.bin`.
The host checks that file against the serial scan before distributing
offsets to the workers.
