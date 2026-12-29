# Two documents behind one generated protocol

Closing the left document leaves the right one open.

```fe
var docs = Both { left: new_doc(), right: new_doc() }
let _ = docs.handle(Left { message: Close {} })
assert!(!docs.left.open && docs.right.open)
```

To pass both destinations through one interface, the application declares
`Commands` and generates the conversions.

```fe
pub mod membership with (ProtocolItems<Commands>)
```

For a request `msg` of type `Left<Close>`, the generated route builds
`Commands::First(First::Close(msg))`. The generated `Serve` implementation
then calls the left handler and forwards its reply to the caller.

The [tests](src/tests.fe) compare the generated routes with direct calls.
Two inserts on the left and one on the right produce `AB` and `X`. A closed
document can still be read. It refuses edits and saves.

The full protocol needs a mutable `Store` because it includes `Save`.
A separate `Reads` protocol serves the same two read requests without
storage. All calls are synchronous.

From the repository root, each command runs the three tests on one backend.

```sh
fe test --backend native --jobs 1 ingots/actor/tests/document
fe test --backend wasm --jobs 1 ingots/actor/tests/document
fe test --backend sonatina --jobs 1 ingots/actor/tests/document
```
