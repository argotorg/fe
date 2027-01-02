# Closures architecture

A closure is sugar for a struct of captures and a function of the callable
traits `Fn`, `FnMut` and `FnOnce` ([language](../language/closures.md)). The compiler
keeps that structure without generating items: a closure's type, its
implementations of the callable traits, and its body's instances are all
derived from the closure expression.

## Types

`ClosureTy` (`ty_def`) is interned from the closure's definition (body and
expression), the parent's generic arguments, the capture types (the
environment's fields), the call mode, the parameters' shapes (a mode and type, or a
product's parts), the result, and the row's components. Closure types unify
structurally. A closure environment is a product like a tuple
(`TyId::is_product`): its fields are its captures. A product parameter's
inputs are its parts, as a function's are (`TypedBody::for_closure`).

## Callable trait implementations

`ty::closure` is the single home for the relationship between a callable
value and the callable traits. A callable value (`CallableValue`) is a
closure or a function item, other than an `unsafe fn`, a projection, a
function with a spread, or a variant constructor.
The core callable traits share a parameter shape and a result `Out`.
`CallableTrait::of` recognizes `Fn`, `FnMut` and `FnOnce`.
`callable_params` reads the shape. Every callable value implements
`FnOnce` at the shape of its own parameters. Reusable values also
implement `Fn` and `FnMut`. The trait
solver adds a `Callable` clause when a goal's self type is a callable value,
building an `ImplementorOrigin::Callable` implementor whose shape it unifies
with the goal's; the normalizer resolves `Out` to the value's result; the row
`E` expands to a closure's components or a function's own effects
(`effects::rows`). Method selection considers the methods supported by that
receiver. A goal whose self type is a function
item with inference variables still solves: the function is known, and the
shape determines its generic arguments. The methods' `..A` spread is
expanded from the instance's shape like any other (`Callable::params`).

A call `f(x)` whose callee is not a function item is a value call
(`check_value_call`): method selection restricted to the callable traits
(`select_callable_value_method`) tries `call`, `call_mut` and then
`call_once`. The call is checked as that method's call with the callee as the receiver. The typed
body records value calls (`TypedBody::call_receiver`), so lowering and the
later checks treat the callee as the receiver.

## Checking

A closure body is checked inline in its parent's body, so it sees the
enclosing bindings and its types are inferred together with the parent's.
Uses of a binding registered outside the closure are its captures. The
parent's effect environment is swapped out for the body: an effect the body
needs and its `with` blocks do not provide becomes a component of the row,
seeded as the body's own effect on first use, and the body is generic over
the component's provider through a closure-owned provider parameter, assumed
to implement a trait key's trait for the rest of the body
(`TyParam::row_effect_provider`). A function body names its rows' components
the same way where its view expands every row, so a `Bidirectional` method can
use the components of `Collection`'s row `E`.

A closure needs an owned call if its environment might carry an
obligation or its body moves a value out of the environment.
`ClosureCallKind::classify` uses the resolved parameter modes and
the types of the components taken by value. A wrapper cast reads the
projected leaf, while an identity cast takes the entire operand. A named
effect provider and the base of a traversal are borrowed. Constructing a
temporary evaluates its operands as usual. Pattern bindings contribute
only the components taken. A nested closure takes whole bindings when
building its environment. Unresolved copy requirements follow inference
and substitution. A move known at the definition stays a move. Disposal
of an uncalled closure depends on its captured fields.

An operator uses the same parameter modes as its selected method. When
selection is pending, a captured operand keeps a shape variable until the
call supplies its parameter mode. A direct closure call can constrain the
parameters and result before choosing a receiver. For example, the result
can fix a captured string literal to either an inline string or an owning
`DynString`. Only the inline value can be copied on each call.

Before a closure closes, the checker resolves local calls and their
effect requirements together until no more progress is possible.
Defaulting literals waits for the enclosing body. An unrelated call
cannot determine whether an effect is visible to the closure.

A call waiting on closure ownership keeps the enclosing environments
open until its arguments and effects are checked. A resumed check uses
the original bindings, imports and effect providers. The enclosing closure
supplies its own return type. Loop targets are lexical, so an argument
that contains a loop's only `break` still determines whether that loop
can finish. A `?` can expose its success value while the enclosing result
is still unknown. Its failure must fit that result once inferred. An
admitted `?` records whether to read the sum as a value or to preserve
a projected payload. A failure can return only into an actual sum.
The error type must match, except when the source error is impossible.

A projected result grants access to a place. When lookup first identifies
a projection after its consumers were checked, the checker repeats the
body with that declaration available at the call. Each pass learns at
least one new projection. Only declaration identities cross passes. The
checker instantiates each signature afresh. The provisional signature
supplies the result shape, including the mode requested by its consumer.
Only ordinary lookup can confirm the same method and trait instance,
authorize its effects at the original site and publish a lowering plan. This lets a binding write
through a mutable result even when its receiver was inferred. Whole-body
access and binding checks follow completion of the deferred arguments.

Ordinary overload resolution can outlive a finished closure. It can wait
for a callee's effect row, but it can only reuse the caller's existing
components with their recorded access modes. Waiting on a callee does
not reopen the caller.

An argument's closure expectation comes from the callee's callable
bound on the parameter (`Callable::closure_arg_expectation`), whose shape
lists the parameters' modes and types.

## Lowering

The closure expression lowers to the aggregate of its captures. Its body is
the owner `BodyOwner::Closure`, one per receiver mode (`self` for `Fn`,
`mut self` for `FnMut`, `own self` for `FnOnce`), whose typed body is the parent's viewed as the
closure's (`TypedBody::for_closure`: the environment and the closure's
parameters are its parameters). `closure_regions` tells which expressions
belong to which closure body, so each instance resolves only its own call
sites. Captures are read from the environment's fields.

A callable trait's `call` on a closure resolves to the closure body's instance
(`semantic_callee_key_with_assumptions`): its generic substitution is the
parent's arguments the closure type carries, and its effects are the
components of `call`'s row in order, with the providers the call binds;
`RowProviderSubst` replaces the body's provider parameters with them.

On a function item, `call` resolves as a call of the function itself, with
`call`'s row components mapped to the function's effects in order. The item
holds nothing, so the call site drops its receiver (`drops_receiver`): an
instance's semantic body passes the function the operands after it.
