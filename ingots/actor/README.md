# A reader needs one operation

```fe
pub fn get_text<C: Send<Doc::GetText>>(_ client: mut C) -> Text
uses <C as Send<Doc::GetText>>::E
{
    client.send(Doc::GetText {})
}
```

The [document example](tests/document/src/lib.fe) has two readers. A snapshot
can answer `GetText`. An editor can also insert, save and close. Saving uses
a mutable store. Reading either document needs no store.

- The actor library re-exports `Request` and `Handles` from `core::message`.
  A request fixes the reply type. `Handles<M>` supplies the behavior and
  effects for one receiver and one request.
- A client uses `Send<M>`. `Direct<A>` calls the handler on the same actor
  and returns its reply. The client sees the handler's effects.
- `Doc::Family` lists the operations in declaration order. A reader has no
  bound on the rest of the family.

The declaration `pub mod service with (Family<Doc::Family>)` generates
one function. `service::connect(editor)` wraps the editor in `Direct` after
checking one handler bound per listed request. Adding a fifth request
requires its handler at this call. The snapshot reader still needs only
`GetText`. A repeated request type, even through an alias, is an error.

From the repository root, run `fe test ingots/actor/tests/document`.
The [tests](tests/document/src/tests.fe) use an editor through both entry
points. Closing it rejects edits and prevents writes. Its text remains
readable, and the other editor can still save.

## Borrow data when the request runs

The [word readers](tests/words/src/lib.fe) share a slice. The request owns
an index. The handler borrows the words through its effect row, so the
slice need only live for the call.

```fe
with (data.as_slice()) {
    assert!(direct(mut first, pending).unwrap() == 11)
    assert!(direct(mut second, At { index: 0 }).unwrap() == 7)
}
```

Each call borrows its own reader mutably. Neither reader can write to
the shared slice. When the calls finish, the caller can update the vector.
A scheduler can keep the index while it waits, then lend the data when
it calls the handler.

## When the caller returns before the reply

The [mailbox](tests/mailbox/README.md) uses the same editor. Acceptance
pairs a request with its own reply port. Serving it produces a carried
answer. The queue still owes placement in the caller's slot until that
step is complete. Moving the delivery or the answer transfers the obligation.
