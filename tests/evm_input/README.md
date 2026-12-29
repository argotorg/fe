# EVM input comparisons

These examples compare array ownership, direct calldata decoding and counter dispatch. The callers require Node.js 20 or later and a local `anvil` executable. They start and stop a fresh Cancun chain on the loopback interface. They do not use a public endpoint.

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

The two deployments start with the same value. First, 57 independent calls compare exact results, including revert bytes. A series of transactions then reads the value, applies two additions, attempts two invalid calls and reads the value again. The table reports transaction gas including overhead. The final column contains runtime bytes for deployment and the expected result for each other row.

### Named methods

The second example uses a Fe provider to generate a contract with named receiver arms. Each arm sends the message to an actor. The request derives its reply type from the original message definition. The compiler still dispatches the external calls. This keeps both methods visible to clients that use the contract ABI.

```sh
run_bounded "$FE" test --backend sonatina --jobs 1 --filter compare_counters "$examples/named"
run_bounded "$FE" build --backend sonatina -O 2 --emit bytecode,runtime-bytecode,abi \
    --out-dir "$out/named" "$examples/named"
run_bounded node "$examples/counters.mjs" "$out/named" NamedCounter
```

The caller also compares the two ABI files and checks the argument and return types. Only `get()` is read-only. The Fe test uses distinct deployment salts so identical creation bytecode can deploy twice.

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
