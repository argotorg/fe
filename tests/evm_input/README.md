# EVM input comparisons

These examples compare array ownership, direct calldata decoding and generated and handwritten counters. The callers require Node.js 20 or later and a local `anvil` executable. They start and stop a fresh Cancun chain on the loopback interface. They do not use a public endpoint.

Run the commands from the Fe repository root. Build the CLI with `cargo build --release -p fe --features wasm,cranelift` and set `FE` to the absolute path of `target/release/fe`. The examples use the matching Fe core library. The EVM comparisons were checked with Anvil 1.5.1. The following optional wrapper limits resources on Linux with a systemd user session. On other systems, run the same commands without the `run_bounded` prefix.

```sh
run_bounded() {
    systemd-run --user --scope -p MemoryMax=16G -p MemorySwapMax=0 -p RuntimeMaxSec=900 -- "$@"
}
out=$(mktemp -d)
examples=tests/evm_input
```

## A single word in an owned record

```sh
run_bounded "$FE" build --backend sonatina -O 1 --emit bytecode,runtime-bytecode,sizes \
    --out-dir "$out/owned" "$examples/owned"
run_bounded node "$examples/read.mjs" word "$out/owned"
```

The program accepts at most 32 input bytes and returns zero for short input. The array has room for 1,536 bytes. Compare a second build after removing only `own` from the parameter of `take_word`. For code above the Cancun runtime size limit, the caller checks the reason for failed creation. For deployable code it checks 37 inputs.

## A twenty-field tuple in calldata

```sh
run_bounded "$FE" build --backend sonatina -O 1 --emit bytecode,runtime-bytecode,sizes \
    --out-dir "$out/wide" "$examples/wide"
run_bounded node "$examples/read.mjs" wide "$out/wide"
```

Each contract receives the tuple directly, without a selector. The caller constructs a 768-byte payload independently and checks 56 cases for each decoder. These include the unsigned maximum and both signed limits at each width, plus values just outside the range when they fit in a word. A decoder rejection gives an empty revert. A successful decode with a changed field fails the contract's equality assertion. Missing final padding and nonzero padding distinguish the two modes. The gas figure includes transaction overhead for the original payload.

## Counter dispatch

```sh
run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,abi \
    --out-dir "$out/counters" ingots/actor/tests/dispatch_counter
run_bounded node "$examples/counters.mjs" "$out/counters"
```

The two deployments start with the same value. First, 57 independent calls compare exact results, including revert bytes. A series of transactions then reads the value, applies two additions, attempts an unknown selector, a truncated call and two calls with value and reads the value again. Each transaction also checks the stored value and balance. The table reports transaction gas including overhead. The final column contains runtime bytes for deployment and the expected result for each other row.

### Named methods

The second example uses a Fe provider to generate a contract with named receiver arms. Each arm sends the message to an actor. The request derives its reply type from the original message definition. The compiler still dispatches the external calls. This keeps both methods visible to clients that use the contract ABI.

```sh
run_bounded "$FE" test --backend sonatina --jobs 1 --filter compare_counters "$examples/named"
run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,abi \
    --out-dir "$out/named" "$examples/named"
run_bounded node "$examples/counters.mjs" "$out/named" NamedCounter
```

The caller also compares the two ABI files and checks the argument and return types. Only `get()` is read-only. The Fe test uses distinct deployment salts so identical creation bytecode can deploy twice.

### Generate both sides from requests

The provider in `protocol` builds two contracts from one request enum. Its named receiver has a compiler-generated dispatcher and per-method ABI entries. Its fallback receiver uses `SolEntryItems` for dispatch, Fe codecs for the payload and a sink for one-word replies. Both send requests to the same actor implementations. The request selectors come from the generated message variants, so a change to the protocol's Solidity signature reaches both paths.

The provider supplies a signature and state access for each request. The counter has requests with zero, one and three fields. The generated receiver binds each field by name and constructs the request in declaration order. The independent handwritten counter has its own message declaration.

```sh
run_bounded "$FE" test --backend sonatina --jobs 1 --filter compare_counters "$examples/protocol"
run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,abi \
    --out-dir "$out/protocol" "$examples/protocol"
run_bounded node "$examples/counters.mjs" "$out/protocol" NamedCounter GeneratedCounter --mix
```

The caller checks the exported methods on the named receiver and the constructor and fallback on the Fe-dispatched receiver. Only the named receiver publishes methods in its own ABI. Matching outputs on these inputs do not make the interfaces interchangeable for client tools.

The `mix` method adds `100 * a + 10 * b + c` to the current state. From 22, the arguments 2, 7 and 1 give 293. The caller tests all six orders independently, every shorter payload, integers outside the argument range and trailing bytes. It checks state and balance after all twelve transactions, including the rejected calls.

### Check an expansion against the public interface

The handwritten counter takes its messages from `public`. A separate ingot, `agreement`, reads that declaration and the completed output of `protocol`. This keeps the check independent of the producer and lets it inspect types that would still be pending during generation.

```sh
run_bounded "$FE" test --backend sonatina --jobs 1 --filter test_coverage "$examples/agreement"
run_bounded env FE="$FE" node "$examples/agreement.mjs"
```

For each declared correspondence, the checker compares the public message, actor request and generated client message. It checks the selector, reply type, fixed head size, and the name and type at each input position. Names stand for argument identity in this example. They do not contribute to a Solidity selector. Every declared selector must map to a distinct request and the mapping must cover the flat protocol.

The script builds private variants. It accepts reordered methods and rejects reordered fields, wider arguments and changed selectors. Two other edits preserve every declaration. One reverses constructor arguments on the named route. The other reverses input word offsets in a private copy of the actor decoder generator. The second check rejects each broken program before deployment. The script then runs both variants on a local EVM. Starting at 10, `mix(2, 7, 1)` returns 182 on the changed route and 281 on the two controls.

### Follow the arguments through the compiled receiver

The script checks the unoptimized Sonatina text from the same build as the EVM images. It runs the same Fe comparisons at compile time and in a standalone WebAssembly module. The expected selectors and input counts are declared in `flow/src/methods.fe`. The script `sites.mjs` proposes byte offsets for the objects, functions and calls. Every link is checked in the original text.

1. The checker follows the named and handwritten objects to their runtime entries. It checks the payment guard, default rejection and selector map. This dispatcher shape reads a zero-padded selector without checking the input length. Every accepted selector must therefore end in a nonzero byte.
2. For each method it compares the two decoder bodies, following differences in the names of called functions to the actual definitions. It traces the decoded fields through record construction, send and handler. It checks the storage argument and return value separately. Both paths must reach helpers with identical signatures and bodies.
3. The actor route has a separate decoder. The checker follows the fallback to the selector table, checks that the cursor advances past the selector, and matches each case to its decoder and handler. The decoder must read words at offsets `0, 32, ...` from that cursor, construct a record in the same order and pass it to a handler that reaches the same helper as the reference. A shared check follows each offset through slicing to the integer reader.
4. Each check uses the same program and index. The final check requires every row. A missing row, a false function hint and swaps in the receiver, actor decoder or handler must fail. The verifier accepts reordered methods.

The named receiver can put `(b, c, a)` in the request and a private handler can read `(c, a, b)` from it. From 10, the pair returns 281 for `mix(2, 7, 1)`. Reusing the ordinary handler with that receiver gives 722. Both versions have the expected types and selectors. The checker rejects both. Verdict 16 distinguishes the first case, where the handler restores the original order but the request breaks the protocol.

For each output field, the Fe checker records its input position. When the request uses positions `p` and the handler uses `q`, argument `i` reaches the helper from `p[q[i]]`. The request must preserve every position and the composition must do so too. This calculation applies only to pure field selection. The script checks all 729 pairs of three-field selections, including repeated fields, in WebAssembly. It separately compiles the rotated receiver with and without the inverse handler and exercises all six input orders on the EVM.

This experiment assumes well-formed compiler output with unique definitions in the `-O 0` format. It recognizes the current specialization names, block shapes and some exact local variable numbers. A different valid lowering can be refused. The comparison covers argument flow and routing. It assumes the semantics of shared operations, including selector and integer reads, cursor primitives and return encoding. Initialization, optimization and bytecode emission are outside the comparison. The EVM checks exercise concrete examples at those boundaries.

### Replay the argument check without the compiler

The full regression builds a WebAssembly checker from the same Fe sources and requires both modes to give the expected verdict on each program. It also tries every replacement of one index entry by another. To keep the module and check another compiler output, build it once from the repository root.

```sh
src="$out/checker-source"
mkdir -p "$src/src/flow"
printf '%s\n' '[ingot]' 'name = "check_entries"' 'version = "0.1.0"' > "$src/fe.toml"
cp "$examples/flow/src/flow.fe" "$examples/flow/src/methods.fe" "$src/src/"
cp "$examples/flow/src/flow/raw.fe" "$src/src/flow/"
cp "$examples/flow/wasm.fe" "$src/src/lib.fe"
run_bounded "$FE" build --backend wasm --emit wasm --out-dir "$out/checker" "$src"
run_bounded "$FE" build --backend sonatina -O 0 --emit ir --out-dir "$out/program" "$examples/protocol"
program="$out/program/both_counters.sona"
run_bounded node "$examples/sites.mjs" "$program" "$out/sites.bin" 3420692594 3747580168 1833756220
run_bounded node "$examples/flow/host.mjs" "$out/checker" "$program" "$out/sites.bin"
```

Only the last command is needed to replay saved inputs. It uses Node.js and the repository's WebAssembly host. Keep the generated manifest beside the module. The original program prints `accepted`. A failed check prints a numeric verdict from `flow/wasm.fe` and exits with status 1. A build error, missing input, unsupported shape or host failure yields no evidence of agreement.

The host limits each input buffer to 65,536 bytes. This adapter takes two buffers for the program and one for the index. The checker accepts no host import except the Fe failure hook. The host supplies bytes and manages memory. The verdict comes from the Fe code in the module. This separates replay from the compiler's evaluator and asset reader. The compiler still produces the module, and shared primitive semantics remain assumptions.

## Explicit deployment and runtime functions

Three independent builds expose the same four calls. The ordinary contract uses named receivers. The second example writes the deployment and runtime functions by hand. The third generates both functions and derives the dispatcher from actor requests. It has no `contract` or `recv` declaration.

```sh
for kind in planned manual generated
do
    run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,ir \
        --out-dir "$out/roots/$kind" "$examples/roots/$kind"
done
run_bounded node "$examples/roots.mjs" "$out/roots"
```

The caller supplies selectors independently of the builds. It checks that creation returns the emitted runtime exactly and that paid creation and paid calls revert with empty data. `answer()` returns 42. The full selector `0x12345600` returns 9, while the three bytes `0x123456` must fail. `forget(bool)` returns 17 but still requires a valid boolean. `flip(bool)` negates its input. Trailing bytes are allowed.

The test checks return and revert data, transaction status, logs and balances for the listed inputs. It makes no assumption that a generated ABI file describes an explicit runtime.

## Payable bytes and a read-only query

```sh
run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,abi,sizes \
    --out-dir "$out/payments" "$examples/payments"
run_bounded node "$examples/payments.mjs" "$out/payments"
```

`put(bytes)` adds the payment and the sum of the bytes to a stored total. `get()` reads the total and rejects payments. The built-in receiver borrows its argument. The generated decoder reads a cursor over the data and passes the sum to its handler. The data stays in the source. This works for a consumer that needs only an aggregate. The handler never receives a borrowed byte slice.

Both receivers use the same sum for each full word. Each pair of bytes is added in a 16-bit field. Taking the remainder modulo 65,535 adds the fields because 65,536 leaves a remainder of one. The largest possible sum is 8,160, so the result fits. The remaining bytes are read individually. The caller checks the result against a separate byte loop, including unaligned offsets, nonzero or missing padding, truncated inputs and lengths through 1,536 bytes.

The first table reports deployment gas and runtime bytes. The second includes transaction overhead. Each size row sends one wei and the stated number of bytes, each with value one. A call checks the exact return or revert data before each transaction. Status, stored total and contract balance are checked afterwards.

The sum can also run independently of the contracts. This test varies each byte in a word of zeros and a word of ones.

```sh
for backend in native wasm sonatina
do
    run_bounded "$FE" test --backend "$backend" --filter test_byte_sums --jobs 1 \
        "$examples/payments/src/reduction.fe"
done
```
