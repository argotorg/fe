# Two documents behind one generated protocol

The test opens two documents, inserts `B` and then `A` at position zero on the left, and inserts `X` on the right. The resulting texts must be `AB` and `X`. It compares generated dispatch with two separate direct callers, checks which continuation receives the reply, and counts saves. Closing one document prevents further edits and saves on that document. Reading its final text is still allowed.

`Both<Document, Document>` keeps both states. The request types `Left<M>` and `Right<M>` distinguish the destinations, even when both handlers and both reply types are identical. `ProtocolItems` generates each injection on a marker in the consumer ingot. Existing callers can still use `<M as Member<P>>::inject`.

`ServeDerive` combines the effects of every possible command. Serving `Commands` needs a mutable `Store` even when the request happens to be a read. The second test generates `Reads` from the same two read requests and serves them without storage. Both tests use synchronous continuations. They make no claim about queued delivery or outstanding requests at shutdown.

From the repository root, use an Fe build that supports the chosen backend.

```sh
fe test --backend native --jobs 1 ingots/actor/tests/document
fe test --backend wasm --jobs 1 ingots/actor/tests/document
fe test --backend sonatina --jobs 1 ingots/actor/tests/document
```

Each command runs both tests. The four-byte buffer keeps the insertion and refusal cases small.
