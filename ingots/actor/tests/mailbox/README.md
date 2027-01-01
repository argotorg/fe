# How do two saves get different answers?

The [document](../document/src/lib.fe) can be saved only while open.
The [test](src/tests.fe) posts a save, a close and another save before
the looper does any work. Both saves have the same type. Only the first
one writes. Reading the second answer first checks that replies follow
the caller.

```fe
let a = admitted(queue.post(Doc::Save {}))
let close = admitted(queue.post(Doc::Close {}))
let b = admitted(queue.post(Doc::Save {}))
var replies = with (store) { queue.drain(mut editor) }
assert(!replies.take(b).written)
let Closed {} = replies.take(close)
assert(replies.take(a).written)
```

The [looper](src/mail.fe) batches commands for the editor chosen at
drain time. It accepts three posts and returns a fourth message unconsumed.
Every accepted request travels with its own reply
port. Draining serves each delivery once in posting order. The handler
is the same one used for a direct call.

This is a command batch. The caller of `drain` chooses the editor for
every command in it. A post reserves a slot without addressing an editor.
Only saves and closes go into this batch. Their replies can be discarded.
The one-slot deposit example below keeps the account with the queue and
requires a decision about the answer.

A batch supplies an abstract type `B` to `run`. A `Ticket<B, M>` can
retrieve only the reply to `M` in that batch. The compiler rejects
[crossed tickets](reject/src/lib.fe) even if both saves use slot zero.
The runtime still chooses the slot within a batch. Reversing the save destinations inside
`accept` must fail the test even though each port is consumed once.

The looper can also hand a delivery to a closure. In the [one-shot
example](src/mail.fe), a generic function calls it with a mutable editor.

```fe
let close = |target: mut Editor| delivery.serve(mut target)
let answer = apply(mut editor, close)
replies.put(answer)
```

Skipping the call loses the delivery. Calling twice reuses a moved
closure. Even after the call, discarding the answer loses the pending
reply. The compiler rejects all three edits.

## What happens on a miss or shutdown?

The [account example](src/mail.fe#L155-L311) accepts a payment together
with a permit. The permit travels back in the receipt. A missed route
returns the entire delivery to the caller of `select`, including the
pending reply. A second route can serve it. The completed answer can
also pass through a missed route.

An open account holds one waiting payment. On a turn it serves that
payment and takes responsibility for the next. Closing the account
consumes the endpoint and returns the unprocessed request with its
permit. A previously computed receipt still has to be delivered.

The test advances one account twice and the other once. It closes both,
checks both unused permits, then collects the three completed answers
out of order. Reusing a closed account is a type error. The example
assumes orderly local shutdown. It makes no guarantee about crashes
or whether an executor ever runs a job.

## Who owns a receipt until it is claimed?

The [external client](../claim/src/lib.fe) posts a deposit to a one-slot
inbox. A second post returns the second deposit intact. Draining the
inbox moves the first permit into a stored receipt. The claim itself
owns that receipt, so taking it consumes the claim.

Closing before service returns the deposit. Closing after service
returns the receipt for settlement. The [rejected client](../claim/reject/src/lib.fe)
drops a claim, forgets a receipt or tries to settle it twice.

Run `fe test ingots/actor/tests/mailbox ingots/actor/tests/claim` from
the repository root.
