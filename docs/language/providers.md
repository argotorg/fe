# Providers

Providers generate Fe declarations at compile time. A derive request names a
provider with `impl Trait for Type with (Provider)`. The provider implements
`Derive<trait Trait>`. For `mod name with (Provider)`, the provider implements
`Generate` and returns the items in the module.

Each example below is a complete file. Save one as `example.fe` and run
`fe check --standalone example.fe` to check its generated declarations and
evaluate its assertions.

## Derive hooks

`requires` returns additional predicates for the derived implementation
header. `interface` returns associated declarations and method signatures
visible during interface closure. `derive` returns member implementations.
Each hook returns a typed `Code` fragment. The default implementation of each
hook returns an empty fragment.

Here `Tagged` gives a value a tag of an associated type. The request on
`Point` uses all three hooks. It requires a copyable subject, publishes the tag
type so other declarations can refer to it, and supplies the method body.

```fe
use core::derive::Derive
use core::marker::Copy
use core::meta::{Code, Item, Where}
use core::reflect::Reflect

trait Tagged {
    type Tag
    fn tag(self) -> Self::Tag
}

struct TagDerive {}

impl Derive<trait Tagged> for TagDerive {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        quote { where ${subject}: Copy }
    }

    fn interface(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            type Tag = u64
        }
    }

    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        quote {
            fn tag(self) -> Self::Tag {
                99
            }
        }
    }
}

struct Point {
    pub x: u256,
    pub y: u256,
}

impl Copy for Point {}
impl Tagged for Point with (TagDerive)

const TAG: u64 = Point { x: 1, y: 2 }.tag()
static_assert(TAG == 99)
```

Keep each hook deterministic from its inputs. Do not rely on one hook running
before another or on a later expansion pass replacing its declarations. If a
generated method refers to a member of a particular trait, qualify the member
so lookup names that trait explicitly. For instance, two formats can define
`HEAD_SIZE` on the same record. Writing `<Self as Layout>::HEAD_SIZE` names
the intended format even when both traits are in scope. A newly declared
constant can change the meaning of an unqualified call even if it happens to
return the same value.

## Generate a module

Use `Generate` when the output belongs in a new module. Its `generate` method
returns `Code<Item>`. The module request chooses the module name and visibility.
Each quotation has its own scope, even when the generator joins the results
into one module.

```fe
use core::meta::{Code, Generate, Item, append}
use core::reflect::Reflect

const LIMIT: u256 = 99

struct Limits {}

impl Generate for Limits {
    fn generate() -> Code<Item> uses (Reflect) {
        let local: Code<Item> = quote {
            pub const LIMIT: u256 = 10
            pub fn local_limit() -> u256 { LIMIT }
        }
        let inherited: Code<Item> = quote {
            pub fn provider_limit() -> u256 { LIMIT }
        }
        append<Item>(local, inherited)
    }
}

pub mod limits with (Limits)

static_assert(limits::local_limit() == 10)
static_assert(limits::provider_limit() == 99)
```

`local_limit` sees the declaration of `LIMIT` in its own quotation.
`provider_limit` sees the constant in the provider's source. Moving that
function into the first quotation would change its result to 10. Check the
values observed by a caller when extracting a helper or splitting a quotation.

## Visibility and completeness

Reflection only reports fields visible at the current request. For a struct or
tuple, `field_count(subject)` is the number of visible fields. If a hash,
encoding, or predicate promises to include every field, check
`all_fields_visible(subject)` before traversing or emitting code. Put that
check in every hook that independently makes the whole-record promise.
Decide separately whether the format accepts an empty record.

Two helpers in [`core::derive`](../../ingots/core/src/derive.fe) perform that
check. `field_requirements` emits a predicate for each field type in declaration
order. `complete_field_count` returns the count for hooks that need to do
their own traversal. Both reject a partial view before processing any field.

Here a row has one column per field, and each field must implement `Cell`.
An empty row needs no predicates and has zero columns.

```fe
use core::derive::{Derive, complete_field_count, field_requirements}
use core::meta::{Code, Item, Where}
use core::reflect::Reflect

trait Cell {}
impl Cell for u32 {}

trait Row {
    const COLUMNS: usize
}

struct RowDerive {}
impl Derive<trait Row> for RowDerive {
    fn requires(_ subject: Type) -> Code<Where> uses (Reflect) {
        field_requirements(subject, |ty: Type| quote { where ${ty}: Cell })
    }

    fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
        let n = complete_field_count(subject)
        quote { const COLUMNS: usize = ${n} }
    }
}

struct Point { pub x: u32, pub y: u32 }
struct Empty {}
impl Row for Point with (RowDerive)
impl Row for Empty with (RowDerive)
static_assert(<Point as Row>::COLUMNS == 2)
static_assert(<Empty as Row>::COLUMNS == 0)
```

`all_fields_visible` accepts structs, tuples, and unary constructors. It
returns false for enums. Enum payload queries report visible fields only, so a
loop over `variant_field_count(v)` alone does not prove that every record
payload field was visited. `with_variant_pat` and `construct_variant` require
access to every field of the variant. Keep enum handling within the shapes
those operations can check.

The exact derive subject can use the visibility of the request. A neighboring
type or a separately applied constructor has its own visibility rules. Moving
an inspection into a helper can therefore change what it can see. The compact
`describe` result is bounded to 16 field slots, 16 variant
slots, and 31 bytes per name. Use the field and variant accessors for general
traversal.

## Keep owners and generic slots

`field(subject, position)` returns a `Field` handle belonging to that type.
`position` counts visible fields, while `field_index(field)` returns the
field's declaration ordinal. They can differ when earlier fields are hidden.
Use a field handle with the pattern scope opened for its owner.

For generic types, distinguish constructor slots from their values. A formal
parameter and an explicitly supplied argument can compare equal even when they
occupy different slots. Track the constructor with `app_head`,
`app_arg_count`, `app_arg`, and `arity` when a decision depends on which slots
were supplied. `parameter` takes a bare nominal declaration. If the available
reflection cannot identify the required slot, reject that shape rather than
guessing from type equality.

For a complete `Box<u8>`, call `construct` or `with_type_pat`. For a unary
constructor `Box` and a quoted destination argument `U`, call
`construct_applied` or `with_applied_type_pat` with the `Code<Ty>` for `U`.
This retains the intended owner `Box<U>` even if no field mentions `U`.

## Preserve quotation scope

Use `ident_of` when the spelling itself is part of the generated API. Use `bind_param`,
`bind_local`, or `bind_locals` for generated bindings. Use `with_type_pat` or
`with_variant_pat` and `PatScope.field` for destructuring. Keep the field
handle tied to the owner used to open that pattern, and keep scope references
inside the callback that created them. Declare each local exactly once. Pass
an existing `Code<Ty>` fragment through helpers when it names a destination type
or parameter. Rebuilding a familiar spelling can lose the original reference.

## Select a grounded provider

At a derive request, use a provider type whose `Derive<trait Trait>`
implementation can be selected from the declarations available there. A type
parameter constrained only by `Derive` may leave the implementation choice
open at the request site. Generic provider implementations are useful when
their arguments are determined by the named provider type.

## Report failures at their source

Reject unsupported shapes before emitting a partial implementation. Use
`fail(DiagSite::Type(subject), message)` for a type-wide restriction and the
corresponding field, variant, or attribute site when one item is responsible.
For example, point at the field that introduces an unsupported recursion.

Reflection retains ordinary source attributes on types, visible fields, and
variants. Documentation comments and attributes consumed during lowering are
not included. Scan the retained attributes and check duplicates before
returning success. `attr_name` gives the final path segment. `attr_arg_count`
returns zero both for a bare marker and for empty parentheses.
`attr_value_kind` describes the kind of a top-level assignment. These queries
provide neither the assigned value nor the contents of individual arguments.
For example, `#[compose]`, `#[compose()]` and `#[other::compose]` give the
same answers to all three queries. A provider cannot enforce a rule that
requires exactly the first spelling with this interface.

Open a declared asset at the caller with the `Assets` capability and pass
the handle to the parser. Compare keys and check duplicates after decoding
escapes. For example, `"type"` and `"t\u0079pe"` denote the same JSON key.
Keep the original byte range alongside the decoded value. Include the asset
path and byte range in the diagnostic when the source label can only point at
the request. If the generated API has one declaration per name,
reject unsupported overloads before emitting either declaration.

## Keep wire identity stable

Distinguish a record's internal layout from the space it occupies in its
parent. For example, a dynamic SSZ record with an 18-byte head and five bytes
of data occupies one four-byte offset in its parent's head. A parent containing
only that record encodes to 27 bytes. Check the offset, the total size and the
decoded value independently. A decoder should reject an offset of 18 here.

Declaration position is not a stable wire identifier when declarations can be
reordered. For generated encodings, decoders, or message dispatch, define
variant identifiers and field order in the wire schema. Keep golden byte
examples for supported versions and check that old encoded inputs retain their
meaning after a source declaration changes. A round trip through only the new
encoder and decoder does not check compatibility with older bytes.

For example, suppose `01 01 00 02` means a square with side 1 and color 2. A
circle may use an identical payload. If the selector comes from declaration
order, swapping the variants silently changes the shape. Assign a stable
selector to each variant and test those four bytes against both versions.

## Check the expansion

When an encoder threads an owned sink through many fields, a list of
`append<Stmts>` steps can express the same left-to-right work as a series of
nested expressions. Keep separate bindings when the state changes type
between the head and the tail. Each step must consume the previous state once.
If the next field crosses a compiler limit, keep the smallest passing and
failing examples together with the diagnostic. The limit can depend on
quotation nesting, including scopes introduced by generated bindings.

Exercise both a small input and a larger one. Include a private field from a
different module, a duplicate marker, and a colliding name. Check that moving
a helper or reversing imports preserves the intended result. For an asset or
permission change, compare an incremental build with a clean one and restore
the original input. Identical generated text can still depend on different
permissions or refer to different declarations.
