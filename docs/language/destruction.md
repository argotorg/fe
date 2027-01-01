# Destruction and memory owners

An owned value can move to another owner, be consumed explicitly or be
destroyed when its lifetime ends. Fe checks whether it may be left for
automatic destruction. A type can also supply a cleanup function to run
at that point.

## When an operation needs an answer

A carried value must be accounted for on every normally returning path.
Write `carry` on the same line as `struct` or `enum`.
For example, an accepted call may leave the service responsible for a reply
even after it has computed the result.

```fe
pub carry struct Pending { slot: usize }

impl Pending {
    pub fn finish(own self, _ answer: u32) -> (usize, u32) {
        let Pending { slot } = self
        (slot, answer)
    }
}

fn relay<T>(_ value: own T) -> T { value }
```

With the [current prelude](../../ingots/core/src/prelude.fe), `relay` can
transfer a `Pending`. Its new owner still owes the reply. Calling `finish`
twice would reuse a moved value. Returning early without passing it on,
overwriting it or discarding it with `_` would lose the obligation.

Only the defining module can construct a `Pending` or open one with an
owned pattern. Opening consumes the enclosing obligation. Each carried
field must still be accounted for. An ordinary struct or enum containing
a carried value inherits the obligation through that field.

A carried enum follows the same rule. An owning pattern opens the selected
variant and transfers responsibility for its payload.

```fe
carry enum Reply { Waiting, Ready(Pending) }

fn settle(_ reply: own Reply) {
    match reply {
        Reply::Ready(pending) => { let Pending { slot: _ } = pending }
        Reply::Waiting => ()
    }
}
```

Replacing the last pattern with `_` selects the same arm but leaves
the enum itself unconsumed. Writing `Reply::Ready(_)` would lose the pending
reply inside it.

Fe checks how the value is used. The service must still put the answer in
the right slot. The check promises neither eventual service nor cleanup
after a panic.

## Which generic functions can discard a value?

`Droppable` grants permission to leave a value behind. Fe derives this
permission from the owned parts of an ordinary value. A `carry struct`
does not have it, even when all of its fields do. Both `Copy` and `Drop`
require `Droppable`.

```fe
fn discard<T: Droppable>(_ unused: own T) {}
fn transfer<T: ?Droppable>(_ value: own T) -> T { value }
```

A handwritten header at the root of an ingot sets the bounds for new
type parameters throughout that ingot. The header replaces the core
prelude's choice. Both the shipped core and its prelude use
`#![default_bounds()]`, which adds no requirements. A nested module
cannot replace the header.

```fe
#![default_bounds(core::marker::Droppable, core::marker::Clearable)]
use core::marker::Clearable

fn relay<T: ?Droppable + ?Clearable>(_ value: own T) -> T { value }
fn keep_clear<T: ?Droppable>(_ value: own T) -> T { value }
```

Here an unqualified type parameter requires both permissions. The first
function can transfer a carried value. The second still requires a type
that can be cleared by zeroing. Each `?Trait` removes only that implicit
bound on the declared parameter. It is harmless if the default is absent.
It gives no permission to discard, copy or clear a value. An explicit
`Copy` bound still implies `Droppable`. Writing a bound and its relaxation
together on one parameter is an error.

Defaults also apply to a trait's `Self` and associated type outputs of
ordinary type kind. They skip constants, shapes, type constructors and
the defining `Self` of eligible markers. Only public, safe, empty traits
declared directly in the selected core marker module qualify. Use their
full paths in the header and name each once. Core itself uses
`ingot::marker` paths. A local namesake cannot supply a default.

A caller or re-export uses the bounds of the original declaration.
Generator helpers keep their own bounds. Emitted declarations follow
the receiving ingot's choices, just like handwritten ones. Generated
code cannot set the header. A replacement core library must be both
an authorized workspace builtin and trusted by the consuming build root.
A dependency's `allow_unsafe` grant alone cannot designate it as core or
change another ingot's policy.

## When values are destroyed

These rules apply to values that may be left for automatic destruction.

- A binding is destroyed at the end of the block that binds it, after the
  bindings declared after it. A `var` declared without a value belongs to
  the block declaring it, wherever an assignment gives it one, and is
  destroyed there if it has one.
- A parameter taken `own` is destroyed when the function returns, after the
  function's bindings. So is an owned part of a parameter's pattern or
  product (`_ (a, _): (own T, own T)`) that the pattern leaves unbound.
- A temporary is destroyed at the end of its statement. A `let` that binds
  an access (`let s = ref make().span()`) keeps the statement's temporaries
  until the end of its block, as long as the binding that may borrow them.
- A block whose value is an access keeps its bindings until the end of the
  enclosing block, for the same reason. Here `b` lives as long as `s` may
  view it:

  ```fe
  let s = {
      let b = MemBuffer::new(4)
      b.span()
  }
  ```
- The temporaries of a `with` block's providers, and the bindings of a
  block among them whose value is an access, are destroyed when the `with`
  block is left, each provider's after the providers that follow it end
  (see [effects](effects.md#providers)).
- A loop body's bindings are destroyed at the end of each iteration.
- `return`, `break`, `continue`, a failing `?` and a `let .. else` that
  leaves destroy what the scopes they leave hold.
- An assignment to an owned place evaluates the new value, destroys the old
  one, then stores the new one. An assignment through a `mut` access or an
  indexed element (`v[i] = x`) does the same.
- A projection's own locals are destroyed when the access it grants ends,
  where its session resumes. A `yield` statement's operand ends there, not
  with the enclosing block: its temporaries, and what the scopes the
  granted access comes out of bind, are destroyed innermost first before
  the slide runs. The access comes out of blocks, `with` blocks, the
  branches of an `if` or `match`, and the elements of a tuple or variant
  whose shape holds an access, as in
  `Option::Some(if c { .. } else { .. })`. Any other scope ends where it
  ends: one inside an argument, or an element whose shape is owned, such
  as the `u256` of `(u256, mut T)`, which is evaluated as a value before
  the next element, its `with` providers ending with it. After a `return`
  or a tail yield, every scope ends there.

A value that moved is not destroyed where it moved from, and a partial move
destroys only the fields left behind. Where a value moved on some paths
only, a flag decides at run time.

Both `core::mem::drop(x)` and `core::mem::forget(x)` require `Droppable`.
The first ends a value's lifetime early. The second skips destruction
and can leak resources.

Destroying a value runs its type's `drop`, if the type implements `Drop`,
then destroys its fields in declaration order: an enum's are those of the
variant it holds, and an array's its elements in order.

```fe
struct Guarded { buffer: MemBuffer, log: Log }

impl Drop for Guarded {
    fn drop(own self) {
        // runs first; then `buffer` and `log` are destroyed
    }
}
```

## `Drop`

- `drop` declares no effects: it runs where no call is written. It may call
  `unsafe` code, such as a host's `free`.
- An implementation covers the whole type (`impl<T> Drop for Buf<T>`), and a
  type with one is never `Copy`.
- Nothing calls `drop` directly; use `core::mem::drop`.
- Nothing moves out of a field of a type that implements `Drop`, except that
  type's own `drop`. A conversion that hands its allocation to another owner
  reads the fields it needs, then `forget`s `self`.
- Compile-time code cannot destroy a value whose destruction might run a
  `drop`: a `const fn` may move such a value, but not let it go out of scope.

A panic runs no destructors: it reverts on EVM, and natively it reports the
panic on stderr and aborts.

## Raw places

Writing or moving through a raw pointer dereference destroys nothing:
`*p = v` initializes `*p` whatever it held, as does a write to a field
through the pointer (`p.field = v` with `p: *S`), and `let v = *p` moves
out without leaving a record. Raw memory is outside ownership, so unsafe code
that fills uninitialized slots writes them through raw places
(`*array.ptr_at(i) = v`), not through `array[i] = v`, which would destroy
the slot's previous, uninitialized contents. `core::ptr::drop_in_place(p)`
destroys the value at `p`. Both `drop_in_place` and `drop_in_place_n`
require `T: Droppable`. A raw pointer grants no permission to discard a
carried value.

## Memory owners

`core::ptr` has one family of owners of linear memory. Each frees its
allocation when destroyed:

| Owner | Holds |
| --- | --- |
| `MemBuffer` | a growable byte buffer |
| `FixedMemBuffer<N>` | `N` bytes |
| `MemArray<T>` | a fixed number of elements |
| `MemVec<T>` | a growable array of elements |
| `Box<T>` | one value in its own allocation |

`MemArray`, `MemVec` and `Box` destroy the elements they hold and require
`T: Droppable`. A `HashMap` requires both its keys and its values to be
`Droppable`. For example, a `Box<Pending>` would let automatic cleanup lose
the reply, so Fe rejects it. A struct can hold `Pending` directly and pass
the obligation to its next owner.

`MemSlice<T>` and `MemSpan` are views of an owner's memory and own nothing.

A request above `2**64 - 1` bytes reverts with `Panic(0x41)`, as
Solidity's does, and a native host out of memory traps. The operations
that make or grow an owner have fallible forms that report failure
instead, leaving the owner as it was: `try_with_capacity`, `try_reserve`,
`try_resize`, `try_push` (which hands the value back), `try_from_fn`,
`try_from_span` and `Box::try_new`. On EVM these fail only for requests
above `2**64 - 1` bytes. Others, such as `extend_from_slice`, allocate
only when their owner lacks the room, so code that must not revert
reserves the room first.

A `Box` lets a type hold itself: a generic type that keeps its argument
behind a pointer, as `Box<T>` and `MemVec<T>` do, does not hold that
argument in place. Destroying such a value recurses once per level, so a
very deep one, such as a long list of boxed nodes, can exhaust the stack.

```fe
struct Node { value: u256, next: Option<Box<Node>> }
struct Tree { value: u256, children: MemVec<Tree> }
```

Bulk work goes through slices: `copy_from` copies a slice of the same
length, `copy_within` moves a range within one, and `fill` and `zero` set
every element.

```fe
dest.slice(offset: 32, len: n).copy_from(source.slice(offset: 0, len: n))
buffer.span().copy_within(source: 0, dest: 5, len: 33)
```

## Targets

Native targets free memory with the host's `free`. An empty owner, such as
`MemVec::new()` or `MemBuffer::empty()`, takes no memory from the host until
it grows. EVM memory is never reclaimed, so there freeing does nothing, and a
destruction that does nothing is not emitted: values of types whose `drop`
has no effect on EVM, such as the memory owners of plain values, compile to
the same code as if they had none. `core::mem::needs_drop<T>()` tells code
that destroys values in bulk whether destroying a `T` does anything on the
target being compiled.
