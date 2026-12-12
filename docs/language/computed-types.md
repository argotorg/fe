# Computed types

A `recursive type fn` computes a type from type parameters and constants.
Its last parameter is a `usize` subject; its body is one `match` on the
subject whose arms are types.

```fe
struct Leaf { v: u256 }
struct Node<A> { l: A, r: A }

// VTree<0> is Leaf, VTree<1> is Node<Leaf>, VTree<2> is Node<Node<Leaf>>, ...
recursive type fn VTree<const N: usize>() -> * {
    match N {
        0 => Leaf
        _ => Node<VTree<{N - 1}>>
    }
}

fn same(t: own VTree<2>) -> Node<Node<Leaf>> { t }
```

An application with a known subject, such as `VTree<3>`, is the type its
arm gives: `VTree<3>` and `Node<Node<Node<Leaf>>>` are the same type, in a
signature, a field, a `let`, a trait bound or a call. An application whose
subject is a parameter, such as `VTree<N>`, is a type of its own that is
equal only to itself. A generic function states what it needs of it:

```fe
fn total<const N: usize>(_ x: own VTree<N>) -> u256 where VTree<N>: Sum {
    x.sum()
}
```

A caller at a concrete size, `total<2>(tree)`, meets `VTree<2>: Sum`
through the implementations for `Node` and `Leaf`.

An application whose conditions read a parameter is a type of its own in the
same way, until the parameter is known. The conditions of `S` below read
`M`, so inside `same`, `S<M, 1>` is not unfolded and is not equal to
`Node<S<M, 0>>`. A caller at a concrete `M` gets the unfolded type: the
result of `same<3>(x: s)` is `Node<Leaf>`.

```fe
recursive type fn S<const M: usize, const N: usize>() -> * where M > 0 {
    match N {
        0 => Leaf
        _ => Node<S<M, {N - 1}>>
    }
}

fn same<const M: usize>(x: own S<M, 1>) -> S<M, 1> where M > 0 { x }
```

## Declaring one

```fe
recursive type fn Tree<T, const O: usize, const N: usize>() -> (*) where T: Marker {
    match N {
        0 => T
        _ => Pair<Term<{label(N - 1, O)}>, Tree<T, O, {N - 1}>>
    }
}
```

- The parameters are type parameters, `const` parameters, and a final
  `const` subject of type `usize`. The empty `()` and the return kind after
  `->` (`*`, `* -> *`, ...) are required.
- The `match` inspects the subject. Arms are integer literals and a final
  `_`, which is required.
- At least one arm applies the function itself. A recursive call passes
  every other parameter unchanged and in order, and a subject smaller than
  the one its arm can see: `{N - k}` with a literal `k` no larger than the
  smallest value the arm matches, `{N / k}` with a literal `k` of at least
  2 in an arm that cannot see 0, or a smaller literal. So the calls written
  in the arms unfold in finitely many steps.
- A body applies no other `recursive type fn`, directly or through a type
  alias, and an alias in an arm may not hide a recursive call.
- A const argument in an arm is a literal, a `const` parameter, a step of
  the subject as above, or a call of a `const fn`, named without generic
  arguments, whose arguments are of those forms. It is evaluated at compile
  time when the arm is used.
- A `where` clause can bound type parameters and state conditions, as a
  generic struct can (see
  [Const requirements](../architecture/const-requirements.md)). A written
  application must meet both, even when its result does not mention the
  parameter. Unfolding checks the conditions again at every step, so `T<2>`
  is refused when its unfolding reaches an application that does not meet
  them, such as `T<0>` for `where N > 0` with arms `0 => ...` and
  `_ => T<{N - 1}>`. The error is reported at `T<2>` and names `T<0>`.
- A condition `N > k`, `N >= k`, `k < N` or `k <= N` on the subject, with a
  literal `k`, raises the smallest subject the wildcard arm can see. With
  `where N > 0` and arms `1 => ...` and `_ => T<{N - 1}>`, the step `N - 1`
  cannot underflow. Other conditions do not change what the declaration
  check assumes.

A mistake in a declaration is reported at the declaration; uses of it report
nothing further. One mistake can cause several errors there: a subject that
is not `usize` also leaves the arm's `N - 1` ill-typed.

The rules above check what the declaration writes, aliases included. An
associated type in an arm is resolved only where the application is used, so
the declaration checks do not see through it. An implementation can make an
arm call the function again, or call another `recursive type fn`:

```fe
trait Out { type O }
struct W<const K: usize> {}
impl<const K: usize> Out for W<K> { type O = Back<K> }

recursive type fn Back<const N: usize>() -> (*) {
    match N {
        0 => bool
        _ => Pair<Back<{N - 1}>, <W<N> as Out>::O>
    }
}
```

This declaration is accepted, and `Back<2>` is reported where it is written
as "computed type depends on itself", because unfolding it needs `Back<2>`
again. Mutual recursion between two type functions through an associated type
is accepted in the same way. Unfolding stops at an application that is already
being unfolded, and otherwise at the limits below.

The rules that other parameters are forwarded unchanged, that a body has a
self-call, and that a body applies no other `recursive type fn` are
restrictions of the current implementation.

## Where they can appear

Computed types can be used wherever a type is written, including struct
and enum fields, `size_of`, aliases, associated types and explicit call
arguments. They cannot appear in an implementation header, whether trait
or inherent and whether written directly, through an alias or as a trait
argument: an application is the type it computes, so implement the trait
for that type (or for its constructors, as `Node` and `Leaf` above).
A computed type is only a type when fully applied: `VTree` alone, or
`Tree<bool>` with missing arguments, is an error.

A record that holds itself through a computed type is refused as a recursive
type, as `struct S { f: S }` is: in `struct S { f: Loop<1> }`, where `Loop<1>`
is `S`, the field is `S`. The check unfolds applications with a known subject;
an application over a parameter is not unfolded.

## Limits and errors

Unfolding shares the normalization limits of associated types: at most 64
unfoldings and projections nested inside one another, and at most 65,536
type nodes written out per use. A linear chain such as `VTree<N>` therefore
unfolds up to `N = 63`, and one that halves its subject takes about
`log2(N)` steps. An arm that applies the function twice doubles the type at
each step: `Pair<Bush<{N - 1}>, Bush<{N - 1}>>` is accepted at `N = 13` and
reaches the work limit at `N = 14`. A limit is reported where the type is
written as "type normalization limit exceeded".

A const payload that faults, such as a division by zero for one subject, is
reported where the application is written, with the faulting operation as
a secondary label. A payload that needs the size or layout of the type
being computed, directly or through another computed type or const fn,
depends on itself; every application on that cycle is reported as
"computed type depends on itself", whichever is used first.

A condition is not checked for the applications that a generic function's
body or a generic record's field unfolds only after its arguments are
known. As for a const payload fault there, the failure is reported where a
concrete value of the type is needed, not while type checking.

Not provided: proofs that a bound holds for every subject (state the bound
on the generic function instead), computed types in implementation headers,
and partial application.
