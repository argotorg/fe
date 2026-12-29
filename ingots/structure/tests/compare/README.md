# Two ways to generate operations on a pair

Both examples export the same three functions. The first derives Functor,
Zip and LScan separately for Duo. The second generates two owned conversions
between Duo and Pair and implements the operations with ordinary Fe helpers.
The map and zip inputs are non-copyable. The scan uses a copyable affine
transformation and checks the order of composition.

From the repository root, count the frozen code trees returned by each hook.

```sh
base=ingots/structure/tests/compare
cargo run --locked -p fe-driver --example structure_nodes -- "$base/expanded" "$base/converted"
```

The request index follows declaration order. Each frozen code variant counts
once, including nested code in template holes. The counts exclude ordinary
helper code, work done during evaluation, and the syntax inside each template.
The Zip implementation also generates unzip. The conversion example exercises
only the operations called by the three exports.

For an Fe compiler built with the cranelift and wasm features, run both
implementations on Linux x86-64 and WebAssembly with a C compiler and Node.

```sh
base=ingots/structure/tests/compare
for variant in expanded converted; do
    out=target/compare/"$variant"
    mkdir -p "$out"
    fe build --backend native --emit object,ir -O 2 --out-dir "$out" "$base/$variant"
    cc -no-pie "$base/three.c" "$out/duo_compare.o" -o "$out/check"
    "$out/check"
    fe build --backend wasm --emit wasm,ir -O 2 --out-dir "$out" "$base/$variant"
    node "$base/three.mjs" "$out/duo_compare.wasm"
done
```

Each caller checks all 65,536 ordered pairs of byte-sized inputs against
independent arithmetic expressions. Native objects include source positions
in panic messages. Different line numbers can affect the object bytes.
