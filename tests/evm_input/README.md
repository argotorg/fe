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

### Check the stored value and reply in optimized bytecode

From state 10, `mix(2, 7, 1)` must return 281 and store 281. One test contract returns 281 but stores 2. A second stores 281 but returns 7. The example in `observations` checks both requirements on the emitted bytes. It also checks that an addition past the maximum `u32` reverts with the arithmetic panic and preserves the old state.

```sh
run_bounded env FE="$FE" node "$examples/observations.mjs"
```

Two further programs test the difference between premature failure and rollback. Doubling an input of 2,147,483,648 overflows before an otherwise valid addition. The checker refuses this program. A second writes 99 before attempting the addition. On overflow, the EVM undoes that write. A valid addition overwrites it with the correct sum. The checker accepts this behavior.

The script checks each distinct pair of creation and runtime images in compile-time Fe and WebAssembly. It deliberately deploys the altered contracts on a local EVM. It compares exact replies and revert data, transaction status, storage slot zero, `get()` and balance. A separate test tries to combine the passing cases of two faulty constructors. The checker compares the exact bytes at each join and at the final result. The script also changes each of the two multipliers to every other one-byte value in both generated programs and checks those edits in WebAssembly.

An overflow must return the exact 36-byte panic. A write at offset four replaces the last 28 bytes of the first word. Changing a bit in that overwritten region leaves the result unchanged. Changing a visible selector byte or the panic code fails the overflow check. Moving the write to offset five is outside the supported memory operations and yields no approval.

The independent specification in `observations/src/spec.fe` covers installation, payments, short and unknown selectors, truncated arguments, invalid words and valid calls with arbitrary trailing data. The state starts at 10. For a valid call the checker follows the coefficients of the old state and the three arguments. For example, the required coefficients for `mix` are `(1, 100, 10, 1)`. Each intermediate overflow check must be justified by the specified total, and the whole total must be checked. Each failure path must produce the expected panic. Both the reply and the resulting slot must equal the total on success.

For standalone replay, use the images built under “Generate both sides from requests”. Keep the manifest beside the module.

```sh
src="$out/observations-source"
mkdir -p "$src/src"
printf '%s\n' '[ingot]' 'name = "check_counter"' 'version = "0.1.0"' > "$src/fe.toml"
for file in check code frame word
do
    cp "$examples/image/src/$file.fe" "$src/src/"
done
cp "$examples/image/guest.fe" "$examples"/observations/src/*.fe "$src/src/"
cp "$examples/observations/wasm.fe" "$src/src/lib.fe"
run_bounded "$FE" build --backend wasm --emit wasm --out-dir "$out/observations" "$src"
pair="$out/protocol/GeneratedCounter"
run_bounded node "$examples/observations/host.mjs" "$out/observations" "$pair.bin" "$pair.runtime.bin"
```

Only `accepted` with exit status zero approves a pair. An unverified obligation can indicate an unsupported program. The checker assumes a Cancun EVM, sufficient gas, fresh deployment of the supplied code without constructor arguments and a single `u32` slot. It handles a restricted instruction set, 1,024 executable bytes per section, 16 stack slots, five aligned memory words, one terminal unaligned panic write and at most 512 steps per case including the overflow paths. It depends on the checker's own compilation. A private field rotation reversed by a handler can produce exactly the same public bytecode. The earlier argument check remains necessary to check the private request itself.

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

### Check the emitted entry images in Fe

One extra method can pass every sampled input. The example in `image` builds a provider that returns 9 for the additional selector `0x600df00d` and another that rejects it early. Both match the same 76 sample observations, including deployment. Their behavior differs at the extra selector.

```sh
run_bounded env FE="$FE" node "$examples/image.mjs"
```

The script builds the three original implementations and eleven variations at optimization level 2. It checks the actual creation and runtime bytes in compile-time Fe and in WebAssembly. Eight further builds move the extra method through all five gaps between and outside the public selectors, including zero and the maximum selector. The WebAssembly checker locates each disagreement. One more program needs five splits to isolate an extra method. The script exercises all 23 examples on a local EVM to confirm their behavior.

The specification in `image/src/spec.fe` divides calls by payment, input length, selector and boolean value. It includes the intervals between all four selectors, short inputs, arbitrary trailing data and all invalid boolean words. The checker executes each class with a range of possible values in each stack and memory slot. It follows a conditional jump only when every value agrees on the branch. It checks that creation copies and returns the entire runtime suffix.

At compile time four constants check adjacent ranges of cases using the same three assets. A result of type `Piece<15, 27>` covers cases 15 through 26. Only a piece starting at 27 can follow it. The final comparison requires `Piece<0, 76>`. Each piece preserves the complete creation bytes and the length of the verified runtime suffix. Combining pieces and applying the final result both require the same two images. This lets each constant use the default evaluation allowance. WebAssembly checks the full range in one pass.

When a branch is undecided, Fe tries up to four splits per original case. A comparison can suggest a four-byte selector. Fe checks the suggested selector and every nonempty range below and above it, each with the original required outcome. The early rejection passes and the extra method fails without any caller input beyond the two images. If any branch remains undecided, the check cannot approve the image. A fifth split in the same case exceeds the limit. Supplying that selector directly can still demonstrate an incorrect return.

To keep a checker for standalone use, build it from the repository root. The following commands use the original images from the preceding example. An optional final argument of eight hexadecimal digits overrides the suggested split. For example, forcing `00000000` leaves the branch at `600df00d` undecided. A suggestion cannot remove an input.

```sh
src="$out/image-source"
mkdir -p "$src/src"
printf '%s\n' '[ingot]' 'name = "check_image"' 'version = "0.1.0"' > "$src/fe.toml"
cp "$examples"/image/src/*.fe "$src/src/"
cp "$examples/image/guest.fe" "$src/src/"
cp "$examples/image/wasm.fe" "$src/src/lib.fe"
run_bounded "$FE" build --backend wasm --emit wasm --out-dir "$out/image-checker" "$src"
pair="$out/roots/generated/GeneratedAnswer"
run_bounded node "$examples/image/host.mjs" "$out/image-checker" "$pair.bin" "$pair.runtime.bin"
```

The last command reads the compiler's hexadecimal files and prints `accepted` only on success. A different outcome, incomplete analysis, malformed input or host error gives no approval. Keep the WebAssembly manifest beside its module.

The scope is a stateless, four-method contract on a Cancun EVM with sufficient gas. The checker supports a small set of instructions, 1,024 executable bytes per section, 16 stack slots, five aligned runtime memory words and 256 steps per path. It refuses unsupported operations and unresolved branches. It does not check arbitrary contracts, exact gas, compiler origins or that a deployment service installed the checked bytes. The Fe interval and instruction rules and their compilation remain assumptions.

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
