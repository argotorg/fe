# Trait families

A trait family is a trait with its subject left open, passed as a type
argument. It is written `trait Name` or `trait Name<Args>`, where `Args` are the
arguments of the trait after its subject. Applying a family to a type gives a
type that stands for the goal that the type implements the trait.

```fe
trait Hash<Rhs = Self> {}

struct Requirement<G: (Constraint)> {}
type ForField<P: * -> Constraint, T> = Requirement<P<T>>

type HashByte = ForField<trait Hash, u8>
type HashWord = ForField<trait Hash<u256>, u8>
```

`ForField` accepts either family. `HashByte` is `Requirement` of the goal
`u8: Hash<u8>`, with the default right-hand type `Self`, and `HashWord` is
`Requirement` of `u8: Hash<u256>`.

A family can also be an argument of a trait or a function:

```fe
trait Derive<P: * -> Constraint> {}
trait Decode<Format> {}

struct Json {}
struct Provider {}

impl Derive<trait Decode<Json>> for Provider {}

fn accept<P: * -> Constraint>() {}

fn main() {
    accept<trait Decode<Json>>()
}
```

## Kinds

A trait family has kind `S -> Constraint`, where `S` is the kind of the trait's
subject. For an ordinary trait this is `* -> Constraint`. A trait declared with
`where Self: * -> *` gives `(* -> *) -> Constraint`.

Applying a family to a type of kind `S`, as `P<T>` for a parameter `P`, gives a
type of kind `Constraint`. The compiler refuses an application to a type of
another kind. A parameter that takes such a type is declared `G: (Constraint)`.
In a longer kind the parentheses can be left out, as in `F: Constraint -> *`.

Kinds are checked where a family is used:

- A trait written in a type position, as in `Key<Hash>`, is an error. A family
  is written with the keyword `trait`.
- A type of another kind, as in `accept<Option>()`, is refused where a
  `* -> Constraint` argument is expected.

## What a family is, and when two types are the same

A family is an ordinary type application. Its head names the trait, how many
arguments were written after the subject and the names of the associated
bindings written. The head is applied to the written arguments, then to the
values of the bindings in the order of their names, then to the subject. So
`trait Shift<4>` applied to `u8` is the head of `Shift` applied to `4` and `u8`,
and `trait HasParts<Right = u16, Left = u8>` applied to `bool` is the head of
`HasParts` applied to `u8`, `u16` and `bool`. Because it is a type application,
a family is lowered, compared, unified and walked as the arguments of any other
type are. Two types are the same when their heads and their arguments are the
same.

- The order of associated bindings does not matter. `trait HasParts<Left = u8,
  Right = u16>` and `trait HasParts<Right = u16, Left = u8>` are one family. A
  binding written twice is an error, and so is a binding the trait does not
  declare.
- A written constant is evaluated first, so `trait Fixed<{ 2 + 2 }>` is `trait
  Fixed<4>`. For a trait whose constant parameters have plain types (such as
  `const N: usize`, `bool`, a non-generic unit enum or a non-generic alias to
  one), the declaration determines the constant's type, just as for a bound.
- Nothing is filled in from the defaults of the trait where a family is
  written. With `trait Fixed<const N: usize = 4>`, `trait Fixed` and `trait
  Fixed<4>` are two families, though they give the same goal for every subject.
  This is a type error:

  ```fe
  trait Fixed<const N: usize = 4> {}
  struct Family<P: * -> Constraint> {}

  fn f(_ x: own Family<trait Fixed>) -> Family<trait Fixed<4>> {
      x
  }
  ```

  It is refused with 8-0000, a type mismatch. Ordinary types differ: with
  `struct Fixed<const N: usize = 4> {}`, `fn f(_ x: own Fixed) -> Fixed<4> { x }`
  is accepted, because `Fixed` is completed to `Fixed<4>` where it is written.

  A family is therefore written the same way where it is implemented and where
  it is used. An implementation for one spelling is not found through the
  other:

  ```fe
  trait Shift<const N: usize, const M: usize = { N + 1 }> {}
  struct Fam<P: * -> Constraint> {}
  trait Tag {
      const fn v() -> u256
  }
  impl Tag for Fam<trait Shift<4, 5>> {
      const fn v() -> u256 {
          1
      }
  }
  const X: u256 = Fam<trait Shift<4>>::v()
  ```

  The last line is refused with "no method named `v` found for struct
  `Fam<trait Shift<4>>`" (2-0010). `trait Shift<4>` and `trait Shift<4, 5>` give
  the same goal when applied, but they are different families. Writing
  `Fam<trait Shift<4, 5>>` in the use fixes it. The same holds for an
  associated type or constant looked up through a family. Implementations over
  `Fam<trait Shift<K>>` and over `Fam<trait Shift<4, 5>>` are implementations for
  two types, which do not overlap, and a type has the one implementation
  written for it.
- A trait that needs an argument cannot be applied to any subject, so a family
  that leaves it out is refused where it is written. `Fam<trait NoDef>` with
  `trait NoDef<T> {}` is refused with 2-0011, "incorrect number of generic
  arguments", at the trait path, as the bound `X: NoDef` is.
- When a family is applied to a subject, the omitted arguments are filled in
  from the defaults of the trait with that subject, exactly as for the bound
  `subject: Trait`. A default that names the subject, such as `Rhs = Self` in
  `Hash`, takes the subject. A default that fails for a concrete subject, as
  `{ 1 / Self::V }` with `V = 0`, is reported where the applied family is
  checked, as the failure of the bound `Z: T` is.
- A family parameter is matched and inferred like any type constructor
  parameter. `P<T>` unifies with `trait Hash<u8>` applied to `u8` by `P =
  trait Hash<u8>` and `T = u8`, so a generic implementation over `Requirement<P<T>>`
  overlaps one over `Requirement` of a concrete family, and `P` and `T` are
  inferred from an argument of such a type.
- The slots of a family are its written arguments, then its bindings by name,
  then the subject. A parameter of a longer kind can therefore be inferred as a
  family with a slot open, as `P` of kind `* -> * -> Constraint` is for `trait
  Rel<u8, Item = u16>` applied to `bool` below; `P` is `Rel<u8, _>`, `T` is the
  value of the binding `Item` and `U` is the subject. A family with a slot open
  cannot be written, and a parameter of this kind is rare.

  ```fe
  trait Rel<A> {
      type Item
  }
  struct Requirement<G: (Constraint)> {}
  type Applied<P: * -> Constraint, S> = Requirement<P<S>>

  fn take<P: * -> * -> Constraint, T, U>(_ r: Requirement<P<T, U>>) {}

  fn call(r: Applied<trait Rel<u8, Item = u16>, bool>) {
      take(r)
  }
  ```

  Ordinary types do the same: `Triple<u8, u16, bool>` is `Triple` applied to
  `u8`, then `u16`, then `bool`, and `F<A, B>` matches it with `F = Triple<u8,
  _>`, `A = u16` and `B = bool`.
- The traits `Fn` and `FnMut` take the call syntax of a bound: `trait Fn(u8) ->
  u16` is the family `trait core::functional::Fn<(u8,), Out = u16>`, and
  `trait Fn(u8) -> _` leaves the result open.
- The arguments of a family are compared like the arguments of any other type.
  In particular the never type `!` is compatible with every type there, so
  `trait Rel<!>` and `trait Rel<u8>` are compatible, as `Box<!>` and `Box<u8>`
  are.

## Checks

A family's trait is checked where an ordinary path is checked, and an applied
family is checked where a type is. Naming an applied family mentions its goal
without asserting or requiring it, so a goal that has no implementation, such as
`ForField<trait Eq, NoEq>`, can be named.

- What is wrong with a family itself is found where the family is formed, so it
  is reported wherever it is written: in a signature, a field, a bound, an alias
  body, a `let` annotation or a closure parameter. Each is reported at the part
  that is wrong, with the code that the same trait reference written as a bound
  gets:
  - a trait path that names no trait, `Self`, or generic arguments on a segment
    before the last, as `trait m<u8>::Tr` writes (2-0007, 2-0011);
  - arguments that the trait requires and the path leaves out, or that it does
    not take (2-0011 at the trait path), where `_` (3-0094) and a mode (3-0083)
    count as written arguments and are reported for what they are;
  - a binding the trait does not declare (3-0097), a binding written twice
    (3-0086), an associated shape bound without a mode (3-0084) and an item
    that is no shape bound at a mode (3-0083);
  - a `mut?` part of a shape (3-0085), and a shape bound at `ref` that grants
    `mut` (6-0039).

  The types that the arguments write are checked where they are written, as
  those of a trait reference are. On master the shape rules are checked in a
  bound and not in an alias body, so a family is held to more there.

  A path segment reports an error it introduces, such as applying a type
  constructor to an argument of the wrong kind. If the receiver's resolution
  is blocked by an earlier error, a dependent member lookup does not add a
  missing-member error. The written arguments are still checked at their own
  sites.

  Types written as effect keys receive the ordinary written-type checks.
  This includes keyed `with` bindings and `uses` declarations, including
  contract and function signatures, bodyless functions, and implementation
  rows. A contract `init` parameter is reported at its written type. A
  desugared field of a `msg` can be reported at its variant name.
- The visibility of the trait of a family is checked wherever the ordinary
  written-type check runs. For example, `Fam<trait hidden::Secret>` has the
  same visibility rule as a private type named in the corresponding position.
  A bare family in a `where` subject is also reported as a concrete type,
  with 6-0005.
- An applied family is checked like the bound `subject: Trait<..>` written
  there, wherever a written type is checked: expressions, signatures, fields,
  type aliases, `let` annotations, closure parameters and returns, constants,
  explicit generic arguments of calls (`accept<App<trait DivZ, Z>>()`),
  generic parameter defaults (`struct AppliedDefault<T = App<trait DivZ, Z>> {}`),
  and effect keys. The omitted arguments are filled in from the defaults of the
  trait with the subject, the completed trait reference must be well formed,
  and the requirements the trait declares on its parameters must hold under the
  bounds in scope. The requirements are those that the same trait reference
  written as a bound would be held to. A default that fails for the subject, as
  `{ 1 / Self::V }` with `V = 0`, is reported with 3-0073, as it is for the
  bound; one that needs more than the generic subject has is reported with
  6-0003, as `type AliasNoBound<A> = DivS<A>` is for `struct DivS<T: K, const
  N: usize = { 1 / T::V }>`. `ForField<trait Foo, NoBar>` is refused when
  `trait Foo<T: Bar = Self>` requires `T: Bar` and `NoBar` does not implement
  `Bar`. Supertraits are not among the requirements, and neither is a
  requirement that the trait writes as `where Self: Bar`.
- A trait reference is checked where it is formed, written or completed by an
  implementation, a bound or a projection: the goal of an applied family is
  formed and its requirements are checked once, where the family is written, and
  the families in its completed arguments, such as the one in `trait
  GrowDef<A = App<trait GrowDef, Box<Self>>>`, are checked where they are formed
  in turn, so a default that names its own family neither grows without end nor
  forms a cycle. A default that fails only at that second level is reported
  wherever something uses it (an impl, a call through a bound, a projection) and
  not where the family is only named, as on master for `trait Outer2<A =
  Inner2<Self>>: K` with `struct Inner2<T: K, const N: usize = { 1 / T::V }>`:
  the bound `fn f<T: Outer2>()` reports nothing, and an impl for a `Z` with `V =
  0` reports 3-0073.
- Each form that completes a trait reference checks the families in the
  arguments it completes, and the families that the defaults of those arguments
  write are checked where something forms them in turn. So with `trait Mid<A =
  App<trait Inner, Self>>` and a default of `Inner` that fails for `Z`, `impl
  Mid for Z {}` reports it, `type NamedMid = App<trait Mid, Z>` only names a
  goal and does not, and `impl Outer for Z {}`, where `Outer`'s default writes
  `Mid`, reports what `Outer`'s own default completes to and not what `Mid`'s
  does. A requirement of a trait that no subject changes is checked for a
  family wherever the family is applied, in a default as anywhere else.
- A family is not completed where it is written, because it has no subject. A
  default that fails for the written arguments (`trait Tr<const A: usize, const
  B: usize = { 1 / (A - 1) }>` written `trait Tr<1>`) is accepted in
  `Fam<trait Tr<1>>`, and reported where the family is applied to a subject.
- An application formed in generic code, `Requirement<P<T>>`, is checked where
  it is written and not again after `P` and `T` are replaced in a field of a
  struct or an enum, as for other type constructor parameters. `struct Hold<P:
  * -> Constraint> { x: Req<P<N>> }` accepts `Hold<trait F>` for `trait F<R: B
  = Self>` although `N` does not implement `B`, as `Hold3<Need>` is accepted
  for `struct Hold3<Q: * -> *> { x: Q<N> }` and `struct Need<X: B>`. An
  application whose head normalizes through an associated type, such as
  `App<<S as P>::Fam, N>`, is checked after normalization, matching ordinary
  `App<<S as P>::F, N>`. The body of an alias is checked again where the alias
  is used. The defaults of a substituted field application are not filled in or
  evaluated until something checks it, as a failing constant inside the field
  of `Req<F<Z>>` is not evaluated until a layout needs it; the type stays
  valid, and a bound over it is decided by the implementations.
- The bounds on associated types of the trait are not checked for the bindings
  of a family (`trait HasBarAssoc<Item = NoBar>`), as they are not for a bound
  `T: HasBarAssoc<Item = NoBar>`.
- A private constant written between braces in a family
  (`trait PubFixed<{ inner::PRIV_N }>`) is not checked for visibility, as it is
  not in an argument of any other type.
- A family as the key of an effect (`uses (x: trait Eq)`) is reported as an
  unresolved effect, 8-0051. Master does the same for `uses (x: Opt)` when
  `Opt` has another kind. A trait key with an argument that fails is reported
  through the written argument checker when that argument owns the failure.
  For example, `Derive<trait Rel<NoSuch>>` reports the unresolved name at
  `NoSuch`. A family used as a trait argument can also report its own missing
  required argument or invalid binding.

Implementations whose headers contain families are checked for overlap as any
other implementations are. Two implementations that apply to the same projection
through an associated type are not found to overlap before the projection is
normalized, as for any other type.

Constant arguments that are written as expressions over generic parameters are
compared by form, as for any const-generic type. With `trait X<const N: usize,
const M: usize>`, the families `trait X<K, { K + 0 }>` and `trait X<K, K>` are
two types, and `impl<const K: usize> Tag for Fam<trait X<K, { K + 0 }>>` and `impl<const K:
usize> Tag for Fam<trait X<K, K>>` are both accepted. Master does the same for
ordinary types: `struct S<const A: usize, const B: usize>` with implementations
for `S<K, { K + 0 }>` and `S<K, K>` compiles. A value of an associated type
looked up through one of these types and used as the other is not found to be a
different type before layout, and ends in an internal error, 16-0004, as for the
struct. Both implementations are accepted and each runs for its own spelling, so
`Fam<trait X<K, { K + 0 }>>::v()` and `Fam<trait X<K, K>>::v()` return the
values of two different bodies for the same `K`, as `S<K, { K + 0 }>` and
`S<K, K>` do on master. Defaults take no part, because a family does not fill
them in.

A `where` predicate can be a family bound, `trait Name: Bound`, and a trait item
starts with the same words, so the parser decides at a `trait` after a predicate.
After a predicate without a comma, a `trait` on a new line begins a trait item.
For an item with a block of its own, a struct with braces, an enum, a trait, an
impl or a function, a `trait` that follows a comma is a predicate when a `:`
follows its name and any generic arguments (`trait Rel<T>: Meta`), and begins a
trait item otherwise. For an item with no block, such as a tuple struct or an
`extern` function, a `trait` after a comma is a predicate only when the bounds
after its `:` are not followed by `{` or `where`:

```text
struct W<T>(T) where T: Copy,
trait Next: Parent {}
```

## Limits

- A goal describes a requirement and has no values. No function parameter,
  constant, field or associated constant can have a type of kind `Constraint`
  or a family as its type.
- A goal is not proved or used by the compiler, and it is not a bound. Generic
  code cannot require a goal it was handed: `where P<T>` is read as a constant
  condition and refused with "missing type bound for `where` predicate", and
  `where T: P` is refused as well. `where P<T>: Trait` is refused for a trait
  whose subject has kind `*`, such as `Hash`; a trait declared `where Self:
  (Constraint)` accepts `P<T>` as its subject.
- An implementation generic over a family parameter, `impl<P: * -> Constraint>
  Derive<P> for Provider`, does not normalize the associated types of
  `<Provider as Derive<trait Eq>>`; an implementation for a concrete family does.
  The same holds for `impl<F: * -> *> Hkt<F> for Provider` on master.
- Families nest about 1,500 levels deep (`Fam<trait Rel<Fam<trait Rel<..>>>>`,
  two constructors a level) in the compiler's default stack; a type nested deeper
  stops the compiler with a stack overflow. The same shape written with structs
  (`Fam<Rel<..>>`) reaches about 1,000 levels on master. The time is master's
  for the same shape: 1,000 levels take about 7 s of CPU time for a family and
  about 8 s for the structs, and the time grows faster than the depth for both.
  A diamond of nested aliases, in which each level names the one below twice,
  takes the time of the same diamond written with an ordinary higher-kinded
  parameter (`type App<P: * -> *, A> = Req<P<A>>`).
- An associated constant of a type that contains an unnormalized projection, such
  as `Wrap<<S as P>::Out>::VAL`, is looked up before the projection is
  normalized. It is found through an implementation that covers any argument
  (`impl<T> HasVal for Wrap<T>`) and reported as not found, 2-0002, when only an
  implementation for one argument exists (`impl HasVal for Wrap<u8>`). The same
  holds for a family reached through a projection, `App<<S as P>::Fam, Z>::VAL`,
  and for an ordinary type on master.
- An inherent `impl` block cannot be written for a family or for an applied
  family, also through a type alias or an associated type: a type whose kind ends
  in `Constraint` takes none. A struct that takes a family as an argument is an
  ordinary type and can have inherent implementations.
- A method is looked up on a family `trait Eq`, of kind `* -> Constraint`, and on
  an applied family `Goal<trait Eq, u8>`, of kind `Constraint`, among the
  implementations of either: `Goal<trait Eq, u8>::tag()` finds `impl Meta for
  trait Eq`, and is ambiguous, 2-0016, with an implementation for `Goal<trait Eq,
  u8>` itself. Master selects a method the same way across kinds for
  `impl Meta for Opt` and `Opt<u8>::tag()`.
- The application of a higher-kinded parameter formed in a field is not checked
  for the bounds of its constructor, for a family as for any constructor.
  `Hold3<Need>` for `struct Hold3<Q: * -> *> { x: Q<N> }` and `struct Need<X:
  B>` is accepted without an implementation of `B`, and a family `Hold<trait
  F>` is accepted in the same way.
- A family can only be formed from a trait whose constant parameters all have
  plain declared types: a path with no generic arguments on any segment that
  resolves in the type namespace to a primitive type, a non-generic struct or
  enum, or a non-generic type alias whose right-hand side is itself plain. Any
  other declared constant-parameter type (such as a projection `T::Ty` or
  `<S as HasTy>::Ty`, a generic enum, struct or alias even with defaults, an alias
  to a projection, or a non-path type) is refused with 3-0098 at the place the
  family is written, whether the family is applied or unapplied and whatever
  arguments it writes. The checker uses the type declared for each const slot
  when it can derive that type from the declaration and the available written
  arguments. A slot that needs an unavailable argument or the open subject
  still has its nested written types checked.
  Ordinary bounds and implementations can still use these traits.
  Plain declared types (primitives, non-generic
  unit enums, module-qualified or `use`-imported paths, non-generic plain
  aliases, and plain types with parameter-dependent defaults) remain accepted,
  even when shadowed in the value namespace by an associated constant; an
  invalid plain constant-parameter type (such as a struct or `String`) reports
  its ordinary declaration diagnostic (3-0009) and forms no family. This limit
  is tracked in argotorg/fe#2126 and stays until the compiler computes
  non-plain constant-parameter types reliably regardless of query order.
