//! Compile-time reflection handles, quotation syntax classification, and
//! hygienic code-fragment values (`core::meta::*` and `core::reflect::*`).

use std::hash::{Hash, Hasher};
use std::sync::Arc;

use common::ingot::IngotKind;
use parser::{
    SyntaxKind,
    ast::{self, prelude::AstNode},
};

use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::{SemConstId, SemConstValue},
        ty::{
            corelib::resolve_lib_type_path,
            ty_def::{TyBase, TyData, TyId},
        },
    },
    hir_def::{Body, ExprId, scope_graph::ScopeId},
};

/// Maximum logical node budget for a single `Code<K>` fragment tree.
pub use crate::analysis::semantic::ctfe::DEFAULT_MAX_CODE_NODES as MAX_CODE_NODES;

/// Syntactic category `K` of a `core::meta::Code<K>` fragment.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum CodeKind {
    Item,
    Expr,
    Pat,
    Arm,
    Where,
    Init,
    Ty,
    TyList,
    Params,
    Fields,
    PatFields,
    Variants,
    MsgVariants,
    RecvArms,
    Uses,
    Stmts,
}

impl CodeKind {
    pub const fn core_marker_name(self) -> &'static str {
        match self {
            Self::Item => "Item",
            Self::Expr => "Expr",
            Self::Pat => "Pat",
            Self::Arm => "Arm",
            Self::Where => "Where",
            Self::Init => "Init",
            Self::Ty => "Ty",
            Self::TyList => "TyList",
            Self::Params => "Params",
            Self::Fields => "Fields",
            Self::PatFields => "PatFields",
            Self::Variants => "Variants",
            Self::MsgVariants => "MsgVariants",
            Self::RecvArms => "RecvArms",
            Self::Uses => "Uses",
            Self::Stmts => "Stmts",
        }
    }

    pub const fn to_frozen(self) -> common::generation::FrozenCodeKind {
        use common::generation::FrozenCodeKind;
        match self {
            Self::Item => FrozenCodeKind::Item,
            Self::Expr => FrozenCodeKind::Expr,
            Self::Pat => FrozenCodeKind::Pat,
            Self::Arm => FrozenCodeKind::Arm,
            Self::Where => FrozenCodeKind::Where,
            Self::Init => FrozenCodeKind::Init,
            Self::Ty => FrozenCodeKind::Ty,
            Self::TyList => FrozenCodeKind::TyList,
            Self::Params => FrozenCodeKind::Params,
            Self::Fields => FrozenCodeKind::Fields,
            Self::PatFields => FrozenCodeKind::PatFields,
            Self::Variants => FrozenCodeKind::Variants,
            Self::MsgVariants => FrozenCodeKind::MsgVariants,
            Self::RecvArms => FrozenCodeKind::RecvArms,
            Self::Uses => FrozenCodeKind::Uses,
            Self::Stmts => FrozenCodeKind::Stmts,
        }
    }

    pub const fn is_seed(self) -> bool {
        matches!(
            self,
            Self::Item
                | Self::Arm
                | Self::Where
                | Self::Init
                | Self::TyList
                | Self::Params
                | Self::Fields
                | Self::PatFields
                | Self::Variants
                | Self::MsgVariants
                | Self::RecvArms
                | Self::Uses
                | Self::Stmts
        )
    }
}

/// Resolves `core::meta::Code<K>` to its [`CodeKind`].
pub fn code_kind_from_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<CodeKind> {
    let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    let (base, args) = ty.decompose_ty_app(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return None;
    };
    if !base
        .ingot(db)
        .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
    {
        return None;
    }
    let adt_ref = adt.adt_ref(db);
    if adt_ref.scope().top_mod(db).name(db).data(db) != "meta"
        || adt_ref.name(db).is_none_or(|n| n.data(db) != "Code")
    {
        return None;
    }
    let &marker = args.first()?;
    code_kind_from_marker_ty(db, marker)
}

/// Resolves a `core::meta::<Category>` marker type to its [`CodeKind`].
pub fn code_kind_from_marker_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    marker: TyId<'db>,
) -> Option<CodeKind> {
    let base = marker.base_ty(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return None;
    };
    if !base
        .ingot(db)
        .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
    {
        return None;
    }
    let adt_ref = adt.adt_ref(db);
    if adt_ref.scope().top_mod(db).name(db).data(db) != "meta" {
        return None;
    }
    let name = adt_ref.name(db)?;
    match name.data(db).as_str() {
        "Item" => Some(CodeKind::Item),
        "Expr" => Some(CodeKind::Expr),
        "Pat" => Some(CodeKind::Pat),
        "Arm" => Some(CodeKind::Arm),
        "Where" => Some(CodeKind::Where),
        "Init" => Some(CodeKind::Init),
        "Ty" => Some(CodeKind::Ty),
        "TyList" => Some(CodeKind::TyList),
        "Params" => Some(CodeKind::Params),
        "Fields" => Some(CodeKind::Fields),
        "PatFields" => Some(CodeKind::PatFields),
        "Variants" => Some(CodeKind::Variants),
        "MsgVariants" => Some(CodeKind::MsgVariants),
        "RecvArms" => Some(CodeKind::RecvArms),
        "Uses" => Some(CodeKind::Uses),
        "Stmts" => Some(CodeKind::Stmts),
        _ => None,
    }
}

/// Constructs `core::meta::Code<K>` for `kind` from `scope`.
pub fn code_ty_for_kind<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    kind: CodeKind,
) -> Option<TyId<'db>> {
    let code_base = resolve_lib_type_path(db, scope, "core::meta::Code")?;
    let marker_path = format!("core::meta::{}", kind.core_marker_name());
    let marker_ty = resolve_lib_type_path(db, scope, &marker_path)?;
    Some(TyId::app(db, code_base, marker_ty))
}

/// Returns `true` if `ty` is `core::meta::Ident`.
pub fn is_core_ident_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    let base = ty.base_ty(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return false;
    };
    base.ingot(db)
        .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
        && adt.adt_ref(db).scope().top_mod(db).name(db).data(db) == "meta"
        && adt
            .adt_ref(db)
            .name(db)
            .is_some_and(|name| name.data(db) == "Ident")
}

/// Returns `true` if `ty` is `core::reflect::Field`.
pub fn is_core_field_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
    let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    let base = ty.base_ty(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return false;
    };
    base.ingot(db)
        .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
        && adt.adt_ref(db).scope().top_mod(db).name(db).data(db) == "reflect"
        && adt
            .adt_ref(db)
            .name(db)
            .is_some_and(|name| name.data(db) == "Field")
}

pub use common::generation::ScopedBindingKind;

/// Binding mode for pattern-scope field destructuring (`with_type_pat` / `with_variant_pat`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum PatBindMode {
    /// Borrow fields by `ref`.
    Ref,
    /// Move fields by value (owning destructuring).
    Own,
}

impl PatBindMode {
    pub const fn to_frozen(self) -> common::generation::FrozenPatBindMode {
        match self {
            Self::Ref => common::generation::FrozenPatBindMode::Ref,
            Self::Own => common::generation::FrozenPatBindMode::Own,
        }
    }
}

/// Owning type or variant of a reflected [`FieldHandle`].
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum FieldOwner<'db> {
    Struct(TyId<'db>),
    Tuple(TyId<'db>),
    Variant(VariantHandle<'db>),
}

/// Compile-time handle for a reflected enum variant (`core::reflect::Variant`).
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct VariantHandle<'db> {
    pub enum_ty: TyId<'db>,
    pub index: usize,
}

/// Compile-time handle for a reflected struct, tuple, or variant field (`core::reflect::Field`).
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct FieldHandle<'db> {
    pub owner: FieldOwner<'db>,
    pub index: usize,
}

/// Declaration owning a reflected normal attribute.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum AttrOwner<'db> {
    Type(TyId<'db>),
    Field(FieldHandle<'db>),
    Variant(VariantHandle<'db>),
}

/// A declaration selected by reflection. Handles keep the instantiated type
/// for equality. Attribute queries and diagnostic labels use the declaration.
#[derive(Clone, Copy)]
pub(crate) enum ReflectedDeclaration<'db> {
    Struct(crate::hir_def::Struct<'db>),
    Enum(crate::hir_def::Enum<'db>),
    Contract(crate::hir_def::Contract<'db>),
    Field(crate::core::semantic::FieldView<'db>),
    Variant(crate::core::semantic::VariantView<'db>),
}

impl<'db> ReflectedDeclaration<'db> {
    pub(crate) fn for_type(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<Self> {
        use crate::analysis::ty::adt_def::AdtRef;
        let ty = ty.as_view(db).unwrap_or(ty);
        match ty.adt_ref(db) {
            Some(AdtRef::Struct(s)) => Some(Self::Struct(s)),
            Some(AdtRef::Enum(e)) => Some(Self::Enum(e)),
            None => match ty.base_ty(db).data(db) {
                TyData::TyBase(TyBase::Contract(c)) => Some(Self::Contract(*c)),
                _ => None,
            },
        }
    }

    pub(crate) fn attrs(self, db: &'db dyn crate::HirDb) -> crate::hir_def::AttrListId<'db> {
        match self {
            Self::Struct(s) => s.attributes(db),
            Self::Enum(e) => e.attributes(db),
            Self::Contract(c) => c.attributes(db),
            Self::Field(f) => f.attrs(db),
            Self::Variant(v) => v.attrs(db),
        }
    }

    pub(crate) fn span(self) -> crate::span::DynLazySpan<'db> {
        match self {
            Self::Struct(s) => s.span().source().name().into(),
            Self::Enum(e) => e.span().name().into(),
            Self::Contract(c) => c.span().name().into(),
            Self::Field(f) => f.source_span().into(),
            Self::Variant(v) => v.span().name().into(),
        }
    }

    pub(crate) fn attr_span(self, source_idx: usize) -> crate::span::DynLazySpan<'db> {
        let list = match self {
            Self::Struct(s) => s.span().source_attributes(),
            Self::Enum(e) => e.span().attributes(),
            Self::Contract(c) => c.span().attributes(),
            Self::Field(f) => f.source_span().attributes(),
            Self::Variant(v) => v.span().attributes(),
        };
        list.attr(source_idx).into()
    }
}

/// Compile-time handle for a reflected normal attribute.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AttrHandle<'db> {
    pub owner: AttrOwner<'db>,
    /// 0-based index among normal attributes on `owner`.
    pub index: usize,
}

/// Checked Fe identifier spelling (`core::meta::Ident`).
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct IdentHandle {
    pub text: String,
}

/// Payload of a compile-time `Code<K>` fragment.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum CodeData<'db> {
    Empty,
    Append(ItemCode<'db>, ItemCode<'db>),
    InitElem(ItemCode<'db>),
    Quote {
        body: Body<'db>,
        expr: ExprId,
        holes: Box<[SemConstId<'db>]>,
        captures: Box<[(crate::hir_def::IdentId<'db>, TyId<'db>)]>,
    },
    StringLiteral(String),
    Construct {
        arg: Option<SemConstId<'db>>,
        ty: TyId<'db>,
        inits: Box<[ItemCode<'db>]>,
    },
    ConstructVariant {
        variant: VariantHandle<'db>,
        inits: Box<[ItemCode<'db>]>,
    },
    ScopedBinding {
        id: u64,
        kind: ScopedBindingKind,
        label: String,
        is_expr: bool,
    },
    PatScope {
        id: u64,
        kind: ScopedBindingKind,
        bind_mode: PatBindMode,
        target_ty: TyId<'db>,
        arg: Option<SemConstId<'db>>,
        variant_index: Option<usize>,
    },
    PatScopeField {
        scope_id: u64,
        field: FieldHandle<'db>,
    },
    ClosedScope {
        id: u64,
        kind: ScopedBindingKind,
        inner: ItemCode<'db>,
    },
}

#[derive(Clone, Debug, salsa::SalsaValue)]
struct ItemCodeNode<'db> {
    kind: CodeKind,
    data: CodeData<'db>,
    node_count: usize,
    /// Sorted, deduplicated scope IDs that remain open inside this fragment.
    open_scopes: Box<[u64]>,
}

/// Reference-counted compile-time syntax fragment (`core::meta::Code<K>`).
///
/// Cloning is O(1). `Drop`, `PartialEq`, `Hash`, and `Debug` are iterative or
/// O(1) to prevent stack overflow on deeply nested `Append` chains.
#[derive(Clone, salsa::SalsaValue)]
pub struct ItemCode<'db> {
    node: Option<Arc<ItemCodeNode<'db>>>,
}

impl<'db> std::fmt::Debug for ItemCode<'db> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ItemCode")
            .field("kind", &self.kind())
            .field("node_count", &self.node_count())
            .field("open_scopes", &self.open_scopes())
            .finish()
    }
}

impl<'db> Drop for ItemCode<'db> {
    fn drop(&mut self) {
        let Some(root) = self.node.take() else {
            return;
        };
        let mut stack = vec![root];
        while let Some(arc) = stack.pop() {
            if let Ok(mut node) = Arc::try_unwrap(arc) {
                match &mut node.data {
                    CodeData::Append(a, b) => {
                        if let Some(a_arc) = a.node.take() {
                            stack.push(a_arc);
                        }
                        if let Some(b_arc) = b.node.take() {
                            stack.push(b_arc);
                        }
                    }
                    CodeData::InitElem(inner) | CodeData::ClosedScope { inner, .. } => {
                        if let Some(inner_arc) = inner.node.take() {
                            stack.push(inner_arc);
                        }
                    }
                    CodeData::Construct { inits, .. }
                    | CodeData::ConstructVariant { inits, .. } => {
                        for init in inits.iter_mut() {
                            if let Some(init_arc) = init.node.take() {
                                stack.push(init_arc);
                            }
                        }
                    }
                    CodeData::Empty
                    | CodeData::Quote { .. }
                    | CodeData::StringLiteral(_)
                    | CodeData::ScopedBinding { .. }
                    | CodeData::PatScope { .. }
                    | CodeData::PatScopeField { .. } => {}
                }
            }
        }
    }
}

impl<'db> PartialEq for ItemCode<'db> {
    fn eq(&self, other: &Self) -> bool {
        let mut stack = vec![(self, other)];
        while let Some((lhs, rhs)) = stack.pop() {
            let (Some(a), Some(b)) = (&lhs.node, &rhs.node) else {
                if lhs.node.is_some() != rhs.node.is_some() {
                    return false;
                }
                continue;
            };
            if Arc::ptr_eq(a, b) {
                continue;
            }
            if a.kind != b.kind || a.node_count != b.node_count || a.open_scopes != b.open_scopes {
                return false;
            }
            match (&a.data, &b.data) {
                (CodeData::Empty, CodeData::Empty) => {}
                (CodeData::Append(a1, a2), CodeData::Append(b1, b2)) => {
                    stack.push((a2, b2));
                    stack.push((a1, b1));
                }
                (CodeData::InitElem(a1), CodeData::InitElem(b1)) => {
                    stack.push((a1, b1));
                }
                (
                    CodeData::ClosedScope {
                        id: id1,
                        kind: k1,
                        inner: i1,
                    },
                    CodeData::ClosedScope {
                        id: id2,
                        kind: k2,
                        inner: i2,
                    },
                ) => {
                    if id1 != id2 || k1 != k2 {
                        return false;
                    }
                    stack.push((i1, i2));
                }
                (
                    CodeData::Construct {
                        arg: a1,
                        ty: t1,
                        inits: in1,
                    },
                    CodeData::Construct {
                        arg: a2,
                        ty: t2,
                        inits: in2,
                    },
                ) => {
                    if a1 != a2 || t1 != t2 || in1.len() != in2.len() {
                        return false;
                    }
                    for (x, y) in in1.iter().zip(in2.iter()).rev() {
                        stack.push((x, y));
                    }
                }
                (
                    CodeData::ConstructVariant {
                        variant: v1,
                        inits: in1,
                    },
                    CodeData::ConstructVariant {
                        variant: v2,
                        inits: in2,
                    },
                ) => {
                    if v1 != v2 || in1.len() != in2.len() {
                        return false;
                    }
                    for (x, y) in in1.iter().zip(in2.iter()).rev() {
                        stack.push((x, y));
                    }
                }
                (
                    CodeData::Quote {
                        body: b1,
                        expr: e1,
                        holes: h1,
                        captures: c1,
                    },
                    CodeData::Quote {
                        body: b2,
                        expr: e2,
                        holes: h2,
                        captures: c2,
                    },
                ) => {
                    if b1 != b2 || e1 != e2 || h1 != h2 || c1 != c2 {
                        return false;
                    }
                }
                (CodeData::StringLiteral(s1), CodeData::StringLiteral(s2)) => {
                    if s1 != s2 {
                        return false;
                    }
                }
                (
                    CodeData::ScopedBinding {
                        id: i1,
                        kind: k1,
                        label: l1,
                        is_expr: x1,
                    },
                    CodeData::ScopedBinding {
                        id: i2,
                        kind: k2,
                        label: l2,
                        is_expr: x2,
                    },
                ) => {
                    if i1 != i2 || k1 != k2 || l1 != l2 || x1 != x2 {
                        return false;
                    }
                }
                (
                    CodeData::PatScope {
                        id: i1,
                        kind: k1,
                        bind_mode: m1,
                        target_ty: t1,
                        arg: a1,
                        variant_index: v1,
                    },
                    CodeData::PatScope {
                        id: i2,
                        kind: k2,
                        bind_mode: m2,
                        target_ty: t2,
                        arg: a2,
                        variant_index: v2,
                    },
                ) => {
                    if i1 != i2 || k1 != k2 || m1 != m2 || a1 != a2 || t1 != t2 || v1 != v2 {
                        return false;
                    }
                }
                (
                    CodeData::PatScopeField {
                        scope_id: s1,
                        field: f1,
                    },
                    CodeData::PatScopeField {
                        scope_id: s2,
                        field: f2,
                    },
                ) => {
                    if s1 != s2 || f1 != f2 {
                        return false;
                    }
                }
                _ => return false,
            }
        }
        true
    }
}

impl<'db> Eq for ItemCode<'db> {}

impl<'db> Hash for ItemCode<'db> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        let mut stack = vec![self];
        while let Some(item) = stack.pop() {
            let Some(node) = &item.node else {
                0u8.hash(state);
                continue;
            };
            node.kind.hash(state);
            node.node_count.hash(state);
            node.open_scopes.hash(state);
            std::mem::discriminant(&node.data).hash(state);
            match &node.data {
                CodeData::Empty => {}
                CodeData::Append(a, b) => {
                    stack.push(b);
                    stack.push(a);
                }
                CodeData::InitElem(inner) => {
                    stack.push(inner);
                }
                CodeData::ClosedScope { id, kind, inner } => {
                    id.hash(state);
                    kind.hash(state);
                    stack.push(inner);
                }
                CodeData::Construct { ty, arg, inits } => {
                    ty.hash(state);
                    arg.hash(state);
                    inits.len().hash(state);
                    for init in inits.iter().rev() {
                        stack.push(init);
                    }
                }
                CodeData::ConstructVariant { variant, inits } => {
                    variant.hash(state);
                    inits.len().hash(state);
                    for init in inits.iter().rev() {
                        stack.push(init);
                    }
                }
                CodeData::Quote {
                    body,
                    expr,
                    holes,
                    captures,
                } => {
                    body.hash(state);
                    expr.hash(state);
                    holes.hash(state);
                    captures.hash(state);
                }
                CodeData::StringLiteral(s) => s.hash(state),
                CodeData::ScopedBinding {
                    id,
                    kind,
                    label,
                    is_expr,
                } => {
                    id.hash(state);
                    kind.hash(state);
                    label.hash(state);
                    is_expr.hash(state);
                }
                CodeData::PatScope {
                    id,
                    kind,
                    bind_mode,
                    target_ty,
                    arg,
                    variant_index,
                } => {
                    id.hash(state);
                    kind.hash(state);
                    bind_mode.hash(state);
                    target_ty.hash(state);
                    arg.hash(state);
                    variant_index.hash(state);
                }
                CodeData::PatScopeField { scope_id, field } => {
                    scope_id.hash(state);
                    field.hash(state);
                }
            }
        }
    }
}

impl<'db> ItemCode<'db> {
    fn from_node(node: ItemCodeNode<'db>) -> Self {
        Self {
            node: Some(Arc::new(node)),
        }
    }

    pub fn kind(&self) -> CodeKind {
        self.node.as_ref().expect("ItemCode live").kind
    }

    pub fn data(&self) -> &CodeData<'db> {
        &self.node.as_ref().expect("ItemCode live").data
    }

    pub fn node_count(&self) -> usize {
        self.node.as_ref().expect("ItemCode live").node_count
    }

    pub fn open_scopes(&self) -> &[u64] {
        &self.node.as_ref().expect("ItemCode live").open_scopes
    }

    pub fn empty(kind: CodeKind) -> Self {
        Self::from_node(ItemCodeNode {
            kind,
            data: CodeData::Empty,
            node_count: 1,
            open_scopes: Box::new([]),
        })
    }

    pub fn leaf(kind: CodeKind, data: CodeData<'db>) -> Self {
        let open_scopes = match &data {
            CodeData::ScopedBinding { id, .. } | CodeData::PatScope { id, .. } => Box::new([*id]),
            CodeData::PatScopeField { scope_id, .. } => Box::new([*scope_id]),
            _ => Box::new([]) as Box<[u64]>,
        };
        Self::from_node(ItemCodeNode {
            kind,
            data,
            node_count: 1,
            open_scopes,
        })
    }

    pub fn with_metadata(
        kind: CodeKind,
        data: CodeData<'db>,
        node_count: usize,
        open_scopes: Box<[u64]>,
    ) -> Self {
        Self::from_node(ItemCodeNode {
            kind,
            data,
            node_count,
            open_scopes,
        })
    }

    /// Returns `true` if any scoped binding or pattern-scope reference inside
    /// `self` is not enclosed by a matching [`CodeData::ClosedScope`]. O(1).
    pub fn has_unclosed_scopes(&self) -> bool {
        !self.open_scopes().is_empty()
    }

    /// Returns `true` if scope `id` is open inside `self`. O(log K).
    pub fn contains_open_scope(&self, id: u64) -> bool {
        self.open_scopes().binary_search(&id).is_ok()
    }

    /// Flattens a `Code<Init>` fragment (built from `empty`, `init`, and
    /// `append<Init>`) into its ordered expression elements iteratively.
    pub fn collect_init_elems(&self) -> Option<Vec<ItemCode<'db>>> {
        if self.kind() != CodeKind::Init {
            return None;
        }
        let mut out = Vec::new();
        let mut stack = vec![self];
        while let Some(cur) = stack.pop() {
            match cur.data() {
                CodeData::Empty => {}
                CodeData::InitElem(expr) => out.push(expr.clone()),
                CodeData::Append(a, b) => {
                    stack.push(b);
                    stack.push(a);
                }
                _ => return None,
            }
        }
        Some(out)
    }
}

/// Merges sorted scope ID slices into a sorted, deduplicated boxed slice.
pub fn merge_open_scopes(slices: &[&[u64]]) -> Box<[u64]> {
    let total: usize = slices.iter().map(|s| s.len()).sum();
    if total == 0 {
        return Box::new([]);
    }
    let mut merged = Vec::with_capacity(total);
    for slice in slices {
        merged.extend_from_slice(slice);
    }
    merged.sort_unstable();
    merged.dedup();
    merged.into_boxed_slice()
}

/// Returns `scopes` with `id` removed (preserving sorted order).
pub fn remove_open_scope(scopes: &[u64], id: u64) -> Box<[u64]> {
    scopes
        .iter()
        .copied()
        .filter(|&scope_id| scope_id != id)
        .collect::<Vec<_>>()
        .into_boxed_slice()
}

/// Computes the logical `Code<K>` node count contributed by a `SemConstId`,
/// stopping early once `total > max_nodes`.
pub fn sem_const_code_node_count<'db>(
    db: &'db dyn HirAnalysisDb,
    val: SemConstId<'db>,
    max_nodes: usize,
) -> usize {
    let mut total = 0usize;
    let mut stack = vec![val];
    while let Some(cur) = stack.pop() {
        total += 1;
        if total > max_nodes {
            return total;
        }
        match cur.value(db) {
            SemConstValue::Meta {
                value: MetaValue::Code(code),
                ..
            } => {
                total = total.saturating_add(code.node_count());
                if total > max_nodes {
                    return total;
                }
            }
            SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => {
                stack.extend(elems.iter().copied());
            }
            SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => {
                stack.extend(fields.iter().copied());
            }
            _ => {}
        }
    }
    total
}

/// Collects all open scope IDs inside a `SemConstId` iteratively with DAG memoization.
pub fn sem_const_open_scopes<'db>(db: &'db dyn HirAnalysisDb, val: SemConstId<'db>) -> Vec<u64> {
    let mut out = Vec::new();
    let mut visited = rustc_hash::FxHashSet::default();
    let mut stack = vec![val];
    while let Some(cur) = stack.pop() {
        if !visited.insert(cur) {
            continue;
        }
        match cur.value(db) {
            SemConstValue::Meta {
                value: MetaValue::Code(code),
                ..
            } => {
                out.extend_from_slice(code.open_scopes());
            }
            SemConstValue::Tuple { elems, .. } | SemConstValue::Array { elems, .. } => {
                stack.extend(elems.iter().copied());
            }
            SemConstValue::Struct { fields, .. } | SemConstValue::Enum { fields, .. } => {
                stack.extend(fields.iter().copied());
            }
            _ => {}
        }
    }
    out.sort_unstable();
    out.dedup();
    out
}

/// Compile-time metadata value carried inside `SemConstValue::Meta`.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MetaValue<'db> {
    Field(FieldHandle<'db>),
    Variant(VariantHandle<'db>),
    Attr(AttrHandle<'db>),
    Ident(IdentHandle),
    Code(ItemCode<'db>),
}

impl<'db> MetaValue<'db> {
    pub fn has_unclosed_scopes(&self) -> bool {
        match self {
            Self::Code(code) => code.has_unclosed_scopes(),
            Self::Field(_) | Self::Variant(_) | Self::Attr(_) | Self::Ident(_) => false,
        }
    }

    pub fn semantic_eq(&self, db: &'db dyn HirAnalysisDb, other: &Self) -> bool {
        use crate::analysis::semantic::consts::const_identity_ty;

        fn variant_eq<'db>(
            db: &'db dyn HirAnalysisDb,
            a: &VariantHandle<'db>,
            b: &VariantHandle<'db>,
        ) -> bool {
            a.index == b.index
                && const_identity_ty(db, a.enum_ty) == const_identity_ty(db, b.enum_ty)
        }

        fn field_eq<'db>(
            db: &'db dyn HirAnalysisDb,
            a: &FieldHandle<'db>,
            b: &FieldHandle<'db>,
        ) -> bool {
            a.index == b.index
                && match (&a.owner, &b.owner) {
                    (FieldOwner::Struct(ta), FieldOwner::Struct(tb))
                    | (FieldOwner::Tuple(ta), FieldOwner::Tuple(tb)) => {
                        const_identity_ty(db, *ta) == const_identity_ty(db, *tb)
                    }
                    (FieldOwner::Variant(va), FieldOwner::Variant(vb)) => variant_eq(db, va, vb),
                    _ => false,
                }
        }

        match (self, other) {
            (Self::Ident(a), Self::Ident(b)) => a.text == b.text,
            (Self::Variant(a), Self::Variant(b)) => variant_eq(db, a, b),
            (Self::Attr(a), Self::Attr(b)) => {
                a.index == b.index
                    && match (&a.owner, &b.owner) {
                        (AttrOwner::Type(ta), AttrOwner::Type(tb)) => {
                            const_identity_ty(db, *ta) == const_identity_ty(db, *tb)
                        }
                        (AttrOwner::Field(fa), AttrOwner::Field(fb)) => field_eq(db, fa, fb),
                        (AttrOwner::Variant(va), AttrOwner::Variant(vb)) => variant_eq(db, va, vb),
                        _ => false,
                    }
            }
            (Self::Field(a), Self::Field(b)) => field_eq(db, a, b),
            (Self::Code(a), Self::Code(b)) => a == b,
            _ => false,
        }
    }
}

/// Expected list category for a `${..xs}` spread splice based on its enclosing syntax node.
pub fn spread_expected_code_kind(node: &parser::SyntaxNode) -> CodeKind {
    let Some(parent) = node.parent() else {
        return CodeKind::Item;
    };
    match parent.kind() {
        SyntaxKind::FuncParamList => CodeKind::Params,
        SyntaxKind::RecordFieldDefList
        | SyntaxKind::MsgVariantParams
        | SyntaxKind::ContractFields => CodeKind::Fields,
        SyntaxKind::RecordPatFieldList => CodeKind::PatFields,
        SyntaxKind::VariantDefList => CodeKind::Variants,
        SyntaxKind::MsgVariantList => CodeKind::MsgVariants,
        SyntaxKind::RecvArmList => CodeKind::RecvArms,
        SyntaxKind::UsesParamList => CodeKind::Uses,
        SyntaxKind::BlockExpr | SyntaxKind::QuoteStmtList => CodeKind::Stmts,
        SyntaxKind::MatchArmList => CodeKind::Arm,
        SyntaxKind::WhereClause => CodeKind::Where,
        SyntaxKind::QuoteTypeList
        | SyntaxKind::TupleType
        | SyntaxKind::GenericArgList
        | SyntaxKind::TypeGenericArg => CodeKind::TyList,
        SyntaxKind::CallArgList
        | SyntaxKind::CallArg
        | SyntaxKind::TupleExpr
        | SyntaxKind::ArrayExpr => CodeKind::Init,
        SyntaxKind::QuoteItemList
        | SyntaxKind::ItemList
        | SyntaxKind::ImplItemList
        | SyntaxKind::TraitItemList => CodeKind::Item,
        _ => CodeKind::Item,
    }
}

/// Expected splice sort for a hole inside `quote { .. }`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum QuoteHoleExpect {
    /// A `${..xs}` spread hole expecting `Code<kind>`.
    Spread(CodeKind),
    /// Non-spread expression hole (`QuoteHoleExpr`): expects `Code<Expr>`,
    /// `Ident`, `Type`, or primitive literal (`bool`, integer, string).
    Expr,
    /// Non-spread expression hole in statement position (`ExprStmt`, `BlockExpr`,
    /// `QuoteStmtList`): expects `Code<Stmts>` or any `Expr` splice.
    StmtOrExpr,
    /// Non-spread hole directly inside an unmarked `quote { ... }` block:
    /// expects `Code<Item>` when the quote is typed as `Code<Item>`,
    /// `Code<Pat>`/`Ident` when typed as `Code<Pat>`, or `StmtOrExpr` otherwise.
    BlockTopLevel,
    /// Non-spread hole in an item list (`QuoteItemList`, `ItemList`,
    /// `ImplItemList`, `TraitItemList`, `ExternBlock`): expects `Code<Item>`.
    Item,
    /// Non-spread type hole (`QuoteHoleType`): expects `Code<Ty>`, `Type`, or `Ident`.
    Type,
    /// First segment of a type application, accepting a constructor or name.
    TypeHead,
    /// Non-spread pattern hole (`QuoteHolePat`): expects `Code<Pat>` or `Ident`.
    Pat,
    /// Non-spread match-arm hole (`QuoteHoleArm`): expects `Code<Arm>`.
    Arm,
    /// Field-access hole (`x.${field}`): expects `core::reflect::Field` or `Ident`.
    FieldAccess,
    /// Identifier hole (declaration name, method name, path segment, etc.):
    /// expects `Ident`.
    Ident,
}

fn is_top_level_quote_block_hole(node: &parser::SyntaxNode) -> bool {
    let Some(parent) = node.parent() else {
        return false;
    };
    let block = match parent.kind() {
        SyntaxKind::BlockExpr => parent,
        SyntaxKind::ExprStmt => {
            let Some(grandparent) = parent.parent() else {
                return false;
            };
            if grandparent.kind() != SyntaxKind::BlockExpr {
                return false;
            }
            grandparent
        }
        _ => return false,
    };
    block
        .parent()
        .is_some_and(|p| p.kind() == SyntaxKind::QuoteExpr)
}

fn single_hole_expect(node: &parser::SyntaxNode) -> QuoteHoleExpect {
    let parent_kind = node.parent().map(|p| p.kind());
    match node.kind() {
        SyntaxKind::QuoteHoleExpr => {
            if is_top_level_quote_block_hole(node) {
                return QuoteHoleExpect::BlockTopLevel;
            }
            match parent_kind {
                Some(
                    SyntaxKind::QuoteItemList
                    | SyntaxKind::ItemList
                    | SyntaxKind::ImplItemList
                    | SyntaxKind::TraitItemList
                    | SyntaxKind::Extern
                    | SyntaxKind::ExternItemList,
                ) => QuoteHoleExpect::Item,
                Some(SyntaxKind::ExprStmt | SyntaxKind::BlockExpr | SyntaxKind::QuoteStmtList) => {
                    QuoteHoleExpect::StmtOrExpr
                }
                _ => QuoteHoleExpect::Expr,
            }
        }
        SyntaxKind::QuoteHoleType => QuoteHoleExpect::Type,
        SyntaxKind::QuoteHolePat => QuoteHoleExpect::Pat,
        SyntaxKind::QuoteHoleArm => QuoteHoleExpect::Arm,
        SyntaxKind::QuoteHole => {
            if is_top_level_quote_block_hole(node) {
                return QuoteHoleExpect::BlockTopLevel;
            }
            // The parser uses a name hole for `${head}<...>`. Only the
            // leading segment of a type path can supply a semantic head.
            use parser::ast::GenericArgsOwner;
            if let Some(segment) = node.parent().and_then(ast::PathSegment::cast)
                && segment.generic_args().is_some()
                && let Some(path) = segment.syntax().parent().and_then(ast::Path::cast)
                && path.segments().next().as_ref() == Some(&segment)
                && path
                    .syntax()
                    .parent()
                    .is_some_and(|p| p.kind() == SyntaxKind::PathType)
            {
                return QuoteHoleExpect::TypeHead;
            }
            match parent_kind {
                Some(SyntaxKind::WhereClause) => QuoteHoleExpect::Spread(CodeKind::Where),
                Some(SyntaxKind::FieldExpr) => QuoteHoleExpect::FieldAccess,
                Some(
                    SyntaxKind::QuoteItemList
                    | SyntaxKind::ItemList
                    | SyntaxKind::ImplItemList
                    | SyntaxKind::TraitItemList
                    | SyntaxKind::Extern
                    | SyntaxKind::ExternItemList,
                ) => QuoteHoleExpect::Item,
                Some(SyntaxKind::BlockExpr | SyntaxKind::QuoteStmtList) => {
                    QuoteHoleExpect::StmtOrExpr
                }
                _ => QuoteHoleExpect::Ident,
            }
        }
        _ => QuoteHoleExpect::Expr,
    }
}

/// A single splice hole discovered inside an `ast::QuoteExpr`.
#[derive(Clone, Debug)]
pub struct QuoteHoleNode {
    pub expr: ast::Expr,
    pub hole_range: parser::TextRange,
    pub is_spread: bool,
    pub expected: QuoteHoleExpect,
    pub syntax_kind: SyntaxKind,
}

/// Collects all splice holes in `quote` in source order without descending into
/// nested quotations.
pub fn quote_holes(quote: &ast::QuoteExpr) -> Vec<QuoteHoleNode> {
    let mut holes = Vec::new();
    let root = quote.syntax();
    let mut stack: Vec<parser::SyntaxNode> = root.children().collect();
    stack.reverse();
    while let Some(node) = stack.pop() {
        match node.kind() {
            SyntaxKind::QuoteExpr => continue,
            SyntaxKind::QuoteHoleExpr => {
                let hole_range = node.text_range();
                let spread_kind = spread_expected_code_kind(&node);
                let single_expect = single_hole_expect(&node);
                if let Some(hole) = ast::QuoteHoleExpr::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        hole_range,
                        is_spread,
                        expected: if is_spread {
                            QuoteHoleExpect::Spread(spread_kind)
                        } else {
                            single_expect
                        },
                        syntax_kind: SyntaxKind::QuoteHoleExpr,
                    });
                }
            }
            SyntaxKind::QuoteHoleType => {
                let hole_range = node.text_range();
                let spread_kind = spread_expected_code_kind(&node);
                let single_expect = single_hole_expect(&node);
                if let Some(hole) = ast::QuoteHoleType::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        hole_range,
                        is_spread,
                        expected: if is_spread {
                            QuoteHoleExpect::Spread(spread_kind)
                        } else {
                            single_expect
                        },
                        syntax_kind: SyntaxKind::QuoteHoleType,
                    });
                }
            }
            SyntaxKind::QuoteHoleArm => {
                let hole_range = node.text_range();
                if let Some(hole) = ast::QuoteHoleArm::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        hole_range,
                        is_spread,
                        expected: if is_spread {
                            QuoteHoleExpect::Spread(CodeKind::Arm)
                        } else {
                            QuoteHoleExpect::Arm
                        },
                        syntax_kind: SyntaxKind::QuoteHoleArm,
                    });
                }
            }
            SyntaxKind::QuoteHolePat => {
                let hole_range = node.text_range();
                if let Some(hole) = ast::QuoteHolePat::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    holes.push(QuoteHoleNode {
                        expr,
                        hole_range,
                        is_spread: false,
                        expected: QuoteHoleExpect::Pat,
                        syntax_kind: SyntaxKind::QuoteHolePat,
                    });
                }
            }
            SyntaxKind::QuoteHole => {
                let hole_range = node.text_range();
                let spread_kind = spread_expected_code_kind(&node);
                let single_expect = single_hole_expect(&node);
                if let Some(hole) = ast::QuoteHole::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        hole_range,
                        is_spread,
                        expected: if is_spread {
                            QuoteHoleExpect::Spread(spread_kind)
                        } else {
                            single_expect
                        },
                        syntax_kind: SyntaxKind::QuoteHole,
                    });
                }
            }
            _ => {
                let mut children: Vec<_> = node.children().collect();
                children.reverse();
                stack.extend(children);
            }
        }
    }
    holes
}

/// Collects all identifier token texts appearing inside `quote` outside splice
/// hole expressions and nested quotations.
fn collect_quote_ident_tokens(quote: &ast::QuoteExpr) -> rustc_hash::FxHashSet<String> {
    let mut idents = rustc_hash::FxHashSet::default();
    let mut stack: Vec<_> = quote.syntax().children_with_tokens().collect();
    while let Some(elem) = stack.pop() {
        match elem {
            parser::NodeOrToken::Node(node) => match node.kind() {
                SyntaxKind::QuoteExpr
                | SyntaxKind::QuoteHoleExpr
                | SyntaxKind::QuoteHoleType
                | SyntaxKind::QuoteHoleArm
                | SyntaxKind::QuoteHolePat
                | SyntaxKind::QuoteHole => continue,
                _ => stack.extend(node.children_with_tokens()),
            },
            parser::NodeOrToken::Token(tok) if tok.kind() == SyntaxKind::Ident => {
                idents.insert(tok.text().to_string());
            }
            parser::NodeOrToken::Token(_) => {}
        }
    }
    idents
}

pub(crate) fn scalar_quote_type(quote: &ast::QuoteExpr) -> Option<ast::Type> {
    let mut types = quote.type_list()?.into_iter();
    let ty = types.next()?;
    if types.next().is_some() || matches!(ty.kind(), ast::TypeKind::QuoteHole(h) if h.is_spread()) {
        return None;
    }
    Some(ty)
}

/// A splice-only quotation is parsed as a block. Only offer the item
/// interpretation when visiting the whole list consumes every statement.
pub(crate) fn item_splice_list(quote: &ast::QuoteExpr) -> Option<parser::SyntaxNode> {
    let block = quote.block()?;
    let mut children = block.syntax().children();
    let only = children.next()?;
    if children.next().is_some() {
        return None;
    }
    let list = if only.kind() == SyntaxKind::ExprStmt {
        only
    } else {
        block.syntax().clone()
    };
    list.children()
        .all(|n| matches!(n.kind(), SyntaxKind::QuoteHole | SyntaxKind::QuoteHoleExpr))
        .then_some(list)
}

/// Returns the candidate [`CodeKind`]s allowed for `quote` based on its parsed
/// body syntax. The first entry is the default when no expected type guides it.
pub fn quote_syntax_kinds(quote: &ast::QuoteExpr) -> &'static [CodeKind] {
    if quote.is_type_quote() || quote.type_list().is_some() {
        if scalar_quote_type(quote).is_none() {
            return &[CodeKind::TyList];
        }
        return &[CodeKind::Ty, CodeKind::TyList];
    }
    if quote.param_list().is_some() {
        return &[CodeKind::Params];
    }
    if quote.field_list().is_some() {
        return &[CodeKind::Fields];
    }
    if quote.variant_list().is_some() {
        return &[CodeKind::Variants];
    }
    if quote.arm_list().is_some() {
        return &[CodeKind::Arm];
    }
    if quote.where_clause().is_some() {
        return &[CodeKind::Where];
    }
    if quote.pattern().is_some() {
        return &[CodeKind::Pat];
    }
    if quote.item_list().is_some() {
        return &[CodeKind::Item];
    }
    for child in quote.syntax().children() {
        match child.kind() {
            SyntaxKind::MsgVariantList => return &[CodeKind::MsgVariants],
            SyntaxKind::RecvArmList => return &[CodeKind::RecvArms],
            SyntaxKind::UsesParamList => return &[CodeKind::Uses],
            SyntaxKind::RecordPatFieldList => return &[CodeKind::PatFields],
            SyntaxKind::QuoteStmtList => return &[CodeKind::Stmts],
            _ => {}
        }
    }
    if item_splice_list(quote).is_some() {
        return &[CodeKind::Expr, CodeKind::Item];
    }
    &[CodeKind::Expr]
}

pub(crate) fn quote_site_for_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
) -> Option<(url::Url, parser::TextRange)> {
    let origin = body.source_map(db).expr_map.node_to_source.get(expr)?;
    let crate::span::HirOrigin::Raw(ptr) = origin else {
        return None;
    };
    let file = body.top_mod(db).file(db).url(db)?;
    Some((file, ptr.syntax_node_ptr().text_range()))
}

pub(crate) enum CodeTreeError<'db> {
    Limit(Box<crate::analysis::semantic::ctfe::ExhaustionCause<'db>>),
    Message(String),
}

pub(crate) fn code_quote_site<'db>(
    db: &'db dyn HirAnalysisDb,
    root: &ItemCode<'db>,
) -> Option<(url::Url, parser::TextRange)> {
    let mut stack = vec![root];
    while let Some(node) = stack.pop() {
        match node.data() {
            CodeData::Quote { body, expr, .. } => {
                if let Some(site) = quote_site_for_expr(db, *body, *expr) {
                    return Some(site);
                }
            }
            CodeData::Append(left, right) => {
                stack.push(right);
                stack.push(left);
            }
            CodeData::ClosedScope { inner, .. } | CodeData::InitElem(inner) => {
                stack.push(inner);
            }
            CodeData::Construct { inits, .. } | CodeData::ConstructVariant { inits, .. } => {
                stack.extend(inits.iter().rev());
            }
            CodeData::Empty
            | CodeData::StringLiteral(_)
            | CodeData::ScopedBinding { .. }
            | CodeData::PatScope { .. }
            | CodeData::PatScopeField { .. } => {}
        }
    }
    None
}

pub(crate) fn check_code_tree<'db>(
    db: &'db dyn HirAnalysisDb,
    root: &ItemCode<'db>,
    closing_local: Option<u64>,
    origin: crate::analysis::semantic::SemOrigin<'db>,
    phase: crate::analysis::semantic::ctfe::ExhaustionPhase,
) -> Result<(), CodeTreeError<'db>> {
    use crate::analysis::semantic::ctfe::{
        ExhaustionCause, ExhaustionMetric, current_generation_budgets, record_code_check,
    };

    type QuoteOrigin<'db> = (Body<'db>, ExprId);
    type CodeCheckFrame<'a, 'db> = (&'a ItemCode<'db>, usize, Option<QuoteOrigin<'db>>);

    let budgets = current_generation_budgets();
    let mut declarations = 0usize;
    let mut visited = 0usize;
    let mut max_depth_seen = 0usize;
    let mut stack: Vec<CodeCheckFrame<'_, 'db>> = vec![(root, 0usize, None)];
    let mut remaining = budgets.max_code_nodes;
    while let Some((node, depth, inherited_quote)) = stack.pop() {
        max_depth_seen = max_depth_seen.max(depth);
        let current_quote = match node.data() {
            CodeData::Quote { body, expr, .. } => Some((*body, *expr)),
            _ => inherited_quote,
        };
        let resolve_quote_site = || {
            current_quote
                .and_then(|(body, expr)| quote_site_for_expr(db, body, expr))
                .or_else(|| {
                    inherited_quote.and_then(|(body, expr)| quote_site_for_expr(db, body, expr))
                })
        };
        if node.node_count() > budgets.max_code_nodes {
            record_code_check(visited, max_depth_seen);
            return Err(CodeTreeError::Limit(Box::new(
                ExhaustionCause::new(
                    phase,
                    ExhaustionMetric::CodeNodes,
                    node.node_count(),
                    budgets.max_code_nodes,
                    origin,
                )
                .with_quote_site(resolve_quote_site()),
            )));
        }
        if depth > budgets.max_code_depth {
            record_code_check(visited, max_depth_seen);
            return Err(CodeTreeError::Limit(Box::new(
                ExhaustionCause::new(
                    phase,
                    ExhaustionMetric::CodeDepth,
                    depth,
                    budgets.max_code_depth,
                    origin,
                )
                .with_quote_site(resolve_quote_site()),
            )));
        }
        if remaining == 0 {
            record_code_check(visited, max_depth_seen);
            return Err(CodeTreeError::Limit(Box::new(
                ExhaustionCause::new(
                    phase,
                    ExhaustionMetric::ExpandedNodes,
                    visited.saturating_add(1),
                    budgets.max_code_nodes,
                    origin,
                )
                .with_quote_site(resolve_quote_site()),
            )));
        }
        remaining -= 1;
        visited += 1;
        if let CodeData::Construct { arg: Some(arg), .. }
        | CodeData::PatScope { arg: Some(arg), .. } = node.data()
        {
            stack.push((
                owner_arg_code(db, *arg).map_err(CodeTreeError::Message)?,
                depth + 1,
                current_quote,
            ));
        }
        match node.data() {
            CodeData::Append(left, right) => {
                stack.push((right, depth, current_quote));
                stack.push((left, depth, current_quote));
            }
            CodeData::ClosedScope { inner, .. } | CodeData::InitElem(inner) => {
                stack.push((inner, depth + 1, current_quote))
            }
            CodeData::Construct { inits, .. } | CodeData::ConstructVariant { inits, .. } => {
                stack.extend(inits.iter().map(|child| (child, depth + 1, current_quote)));
            }
            CodeData::Quote { holes, .. } => {
                for hole in holes {
                    if let SemConstValue::Meta {
                        value: MetaValue::Code(child),
                        ..
                    } = hole.value(db)
                    {
                        stack.push((child, depth + 1, current_quote));
                    }
                }
            }
            CodeData::ScopedBinding {
                id, is_expr: false, ..
            } if Some(*id) == closing_local => {
                declarations += 1;
            }
            CodeData::Empty
            | CodeData::StringLiteral(_)
            | CodeData::ScopedBinding { .. }
            | CodeData::PatScope { .. }
            | CodeData::PatScopeField { .. } => {}
        }
    }
    record_code_check(visited, max_depth_seen);
    if closing_local.is_some() && declarations != 1 {
        return Err(CodeTreeError::Message(
            "a scoped local pattern must be declared exactly once".into(),
        ));
    }
    Ok(())
}

pub(crate) fn quote_syntax_cost<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
    max_nodes: usize,
) -> Option<usize> {
    let (_, quote, _, _) = find_quote_ast_node(db, body, expr)?;
    Some(
        quote
            .syntax()
            .descendants_with_tokens()
            .take(max_nodes.saturating_add(1))
            .count(),
    )
}

pub(crate) enum FreezeError<'db> {
    Limit(Box<crate::analysis::semantic::ctfe::ExhaustionCause<'db>>),
    Message(String),
}

impl From<String> for FreezeError<'_> {
    fn from(message: String) -> Self {
        Self::Message(message)
    }
}

impl From<&str> for FreezeError<'_> {
    fn from(message: &str) -> Self {
        Self::Message(message.to_string())
    }
}

impl<'db> From<CodeTreeError<'db>> for FreezeError<'db> {
    fn from(err: CodeTreeError<'db>) -> Self {
        match err {
            CodeTreeError::Limit(cause) => Self::Limit(cause),
            CodeTreeError::Message(message) => Self::Message(message),
        }
    }
}

impl FreezeError<'_> {
    fn into_message(self) -> String {
        match self {
            Self::Limit(cause) => cause.format_message(),
            Self::Message(message) => message,
        }
    }
}

/// Freezes a closed compile-time [`ItemCode`] tree into a stage-independent
/// [`common::generation::FrozenCode`] tree that HIR lowering lowers directly
/// from the original checked AST (never re-parsing emitted source strings).
///
/// Enforces `ScopedBindingKind` nesting (rejecting `Receiver` bindings nested
/// inside `bind_local`) and rejects any remaining unclosed scopes.
pub fn freeze_item_code<'db>(
    db: &'db dyn HirAnalysisDb,
    code: &ItemCode<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenCode, String> {
    freeze_item_code_with_cause(
        db,
        code,
        header_params,
        crate::analysis::semantic::SemOrigin::Synthetic,
    )
    .map_err(FreezeError::into_message)
}

pub(crate) fn freeze_item_code_with_cause<'db>(
    db: &'db dyn HirAnalysisDb,
    code: &ItemCode<'db>,
    header_params: &[TyId<'db>],
    origin: crate::analysis::semantic::SemOrigin<'db>,
) -> Result<common::generation::FrozenCode, FreezeError<'db>> {
    use crate::analysis::semantic::ctfe::{ExhaustionPhase, current_generation_budgets};
    check_code_tree(db, code, None, origin, ExhaustionPhase::CodeCheck)?;
    if code.has_unclosed_scopes() {
        return Err(FreezeError::Message(
            "cannot freeze `Code<K>` containing unclosed scoped bindings".into(),
        ));
    }
    let budgets = current_generation_budgets();
    let mut state = FreezeState {
        active_scopes: Vec::new(),
        remaining_types: budgets.max_code_nodes,
        max_types: budgets.max_code_nodes,
        origin,
        quote_site: None,
    };
    freeze_item_code_inner(db, code, header_params, &mut state)
}

struct FreezeState<'db> {
    active_scopes: Vec<(u64, ScopedBindingKind)>,
    // All templates and append leaves materialize into one frozen fragment.
    remaining_types: usize,
    max_types: usize,
    origin: crate::analysis::semantic::SemOrigin<'db>,
    quote_site: Option<(url::Url, parser::TextRange)>,
}

impl<'db> FreezeState<'db> {
    fn charge_field(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        field: &FieldHandle<'db>,
    ) -> Result<(), FreezeError<'db>> {
        let ty = match &field.owner {
            FieldOwner::Struct(ty) | FieldOwner::Tuple(ty) => *ty,
            FieldOwner::Variant(variant) => variant.enum_ty,
        };
        charge_type_tree(
            db,
            ty,
            &mut self.remaining_types,
            self.max_types,
            crate::analysis::semantic::ctfe::ExhaustionPhase::CodeFreeze,
            self.origin,
            self.quote_site.clone(),
        )
        .map_err(FreezeError::Limit)
    }
}

pub(crate) fn owner_arg_code<'db>(
    db: &'db dyn HirAnalysisDb,
    arg: SemConstId<'db>,
) -> Result<&'db ItemCode<'db>, String> {
    match arg.value(db) {
        SemConstValue::Meta {
            value: MetaValue::Code(code),
            ..
        } if code.kind() == CodeKind::Ty => Ok(code),
        _ => Err("expected a quoted type argument".into()),
    }
}

fn freeze_owner<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    arg: Option<SemConstId<'db>>,
    header_params: &[TyId<'db>],
    state: &mut FreezeState<'db>,
) -> Result<common::generation::FrozenTy, FreezeError<'db>> {
    use common::generation::{FrozenConstructor, FrozenDeclKind, FrozenGenericArg, FrozenTy};
    let head = build_frozen_ty(db, ty, header_params)?;
    let Some(arg) = arg else { return Ok(head) };
    let FrozenTy::Constructor {
        head: FrozenConstructor::Declared(decl),
        mut args,
    } = head
    else {
        return Err("expected a unary struct constructor".to_string().into());
    };
    let code = freeze_item_code_inner(db, owner_arg_code(db, arg)?, header_params, state)?;
    args.push(FrozenGenericArg::QuotedType(Box::new(code)));
    Ok(FrozenTy::Declared {
        kind: FrozenDeclKind::Struct,
        decl,
        args: Some(args),
    })
}

fn freeze_item_code_inner<'db>(
    db: &'db dyn HirAnalysisDb,
    code: &ItemCode<'db>,
    header_params: &[TyId<'db>],
    state: &mut FreezeState<'db>,
) -> Result<common::generation::FrozenCode, FreezeError<'db>> {
    use common::generation::{FrozenCode, FrozenIdent, FrozenPatSubject};

    let kind = code.kind().to_frozen();
    match code.data() {
        CodeData::Empty => Ok(FrozenCode::Empty { kind }),
        CodeData::Append(_, _) => {
            let mut leaves: Vec<&ItemCode<'db>> = Vec::new();
            let mut stack: Vec<&ItemCode<'db>> = vec![code];
            while let Some(cur) = stack.pop() {
                match cur.data() {
                    CodeData::Append(lhs, rhs) => {
                        stack.push(rhs);
                        stack.push(lhs);
                    }
                    CodeData::Empty => {}
                    _ => leaves.push(cur),
                }
            }
            if code.kind() == CodeKind::Init {
                let mut inits = Vec::with_capacity(leaves.len());
                for leaf in leaves {
                    match leaf.data() {
                        CodeData::InitElem(expr) => {
                            inits.push(freeze_item_code_inner(db, expr, header_params, state)?);
                        }
                        _ => {
                            let frozen = freeze_item_code_inner(db, leaf, header_params, state)?;
                            match frozen {
                                FrozenCode::InitList(items) => inits.extend(items),
                                other if !other.is_empty() => inits.push(other),
                                _ => {}
                            }
                        }
                    }
                }
                return Ok(FrozenCode::InitList(inits));
            }
            let mut parts = Vec::with_capacity(leaves.len());
            for leaf in leaves {
                let frozen = freeze_item_code_inner(db, leaf, header_params, state)?;
                match frozen {
                    FrozenCode::Concat { parts: inner, .. } => parts.extend(inner),
                    other if !other.is_empty() => parts.push(other),
                    _ => {}
                }
            }
            if parts.is_empty() {
                Ok(FrozenCode::Empty { kind })
            } else if parts.len() == 1 {
                Ok(parts.pop().unwrap())
            } else {
                Ok(FrozenCode::Concat { kind, parts })
            }
        }
        CodeData::InitElem(expr) => {
            let frozen_expr = freeze_item_code_inner(db, expr, header_params, state)?;
            Ok(FrozenCode::InitList(vec![frozen_expr]))
        }
        CodeData::StringLiteral(text) => Ok(FrozenCode::StringLiteral(text.clone())),
        CodeData::Quote {
            body,
            expr,
            holes,
            captures,
        } => {
            let Some((quote_range, quote_node, producer_module, producer_block)) =
                find_quote_ast_node(db, *body, *expr)
            else {
                return Err("could not locate source AST for `quote` expression".into());
            };
            let Some(quote_file) = body.top_mod(db).file(db).url(db) else {
                return Err("`quote` expression file has no URL".into());
            };
            let hole_nodes = quote_holes(&quote_node);
            if hole_nodes.len() != holes.len() {
                return Err(format!(
                    "quote template hole count mismatch: template has {} holes, evaluated {}",
                    hole_nodes.len(),
                    holes.len()
                )
                .into());
            }
            let prev_quote_site = state.quote_site.clone();
            state.quote_site = Some((quote_file.clone(), quote_range));
            let mut frozen_holes = Vec::with_capacity(holes.len());
            for &hole_const in holes.iter() {
                let hole = match freeze_hole_value(db, hole_const, header_params, state) {
                    Ok(hole) => hole,
                    Err(err) => {
                        state.quote_site = prev_quote_site;
                        return Err(err);
                    }
                };
                frozen_holes.push(hole);
            }
            let mentioned_idents = collect_quote_ident_tokens(&quote_node);
            let mut frozen_captures = Vec::with_capacity(captures.len());
            for &(ident, ty) in captures.iter() {
                let name = ident.data(db);
                if !mentioned_idents.contains(name.as_str()) {
                    continue;
                }
                if let Err(cause) = charge_type_tree(
                    db,
                    ty,
                    &mut state.remaining_types,
                    state.max_types,
                    crate::analysis::semantic::ctfe::ExhaustionPhase::TypeFreeze,
                    state.origin,
                    state.quote_site.clone(),
                ) {
                    state.quote_site = prev_quote_site;
                    return Err(FreezeError::Limit(cause));
                }
                let frozen = match ty.data(db) {
                    TyData::ConstTy(ct) => freeze_const_ty(db, *ct, header_params)
                        .map(common::generation::FrozenTy::Const),
                    _ => build_frozen_ty(db, ty, header_params),
                };
                match frozen {
                    Ok(frozen_ty) => frozen_captures.push((name.to_string(), frozen_ty)),
                    Err(err) => {
                        state.quote_site = prev_quote_site;
                        return Err(format!(
                            "cannot freeze captured generic parameter `{name}` in `quote`: {err}"
                        )
                        .into());
                    }
                }
            }
            state.quote_site = prev_quote_site;
            Ok(FrozenCode::Template {
                kind,
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes: frozen_holes,
                captures: frozen_captures,
            })
        }
        CodeData::Construct { ty, arg, inits } => {
            charge_type_tree(
                db,
                *ty,
                &mut state.remaining_types,
                state.max_types,
                crate::analysis::semantic::ctfe::ExhaustionPhase::CodeFreeze,
                state.origin,
                state.quote_site.clone(),
            )
            .map_err(FreezeError::Limit)?;
            let frozen_ty = freeze_owner(db, *ty, *arg, header_params, state)?;
            let mut frozen_inits = Vec::with_capacity(inits.len());
            for init in inits.iter() {
                frozen_inits.push(freeze_item_code_inner(db, init, header_params, state)?);
            }
            Ok(FrozenCode::ConstructType {
                ty: frozen_ty,
                inits: frozen_inits,
            })
        }
        CodeData::ConstructVariant { variant, inits } => {
            charge_type_tree(
                db,
                variant.enum_ty,
                &mut state.remaining_types,
                state.max_types,
                crate::analysis::semantic::ctfe::ExhaustionPhase::CodeFreeze,
                state.origin,
                state.quote_site.clone(),
            )
            .map_err(FreezeError::Limit)?;
            let frozen_variant = freeze_variant_ref(db, variant, header_params)?;
            let mut frozen_inits = Vec::with_capacity(inits.len());
            for init in inits.iter() {
                frozen_inits.push(freeze_item_code_inner(db, init, header_params, state)?);
            }
            Ok(FrozenCode::ConstructVariant {
                variant: frozen_variant,
                inits: frozen_inits,
            })
        }
        CodeData::ScopedBinding {
            id,
            kind: scope_kind,
            label,
            is_expr,
        } => {
            let depth = state
                .active_scopes
                .iter()
                .rev()
                .position(|(active_id, active_kind)| active_id == id && active_kind == scope_kind)
                .ok_or_else(|| {
                    "scoped binding referenced outside its closing callback".to_string()
                })?;
            Ok(FrozenCode::ScopedBinding {
                binder: *scope_kind,
                depth,
                label: FrozenIdent {
                    spelling: label.clone(),
                },
                declaration: !*is_expr,
            })
        }
        CodeData::PatScope {
            id,
            kind: scope_kind,
            bind_mode,
            target_ty,
            arg,
            variant_index,
        } => {
            let depth = state
                .active_scopes
                .iter()
                .rev()
                .position(|(active_id, active_kind)| active_id == id && active_kind == scope_kind)
                .ok_or_else(|| {
                    "pattern scope referenced outside its closing callback".to_string()
                })?;
            charge_type_tree(
                db,
                *target_ty,
                &mut state.remaining_types,
                state.max_types,
                crate::analysis::semantic::ctfe::ExhaustionPhase::CodeFreeze,
                state.origin,
                state.quote_site.clone(),
            )
            .map_err(FreezeError::Limit)?;
            let subject = if let Some(variant_idx) = *variant_index {
                let variant = VariantHandle {
                    enum_ty: *target_ty,
                    index: variant_idx,
                };
                FrozenPatSubject::Variant(freeze_variant_ref(db, &variant, header_params)?)
            } else {
                FrozenPatSubject::Type(freeze_owner(db, *target_ty, *arg, header_params, state)?)
            };
            Ok(FrozenCode::PatScopePat {
                depth,
                subject,
                mode: bind_mode.to_frozen(),
            })
        }
        CodeData::PatScopeField { scope_id, field } => {
            let depth = state
                .active_scopes
                .iter()
                .rev()
                .position(|(active_id, active_kind)| {
                    active_id == scope_id
                        && matches!(
                            active_kind,
                            ScopedBindingKind::TypePat | ScopedBindingKind::VariantPat
                        )
                })
                .ok_or_else(|| {
                    "pattern scope field referenced outside its closing callback".to_string()
                })?;
            state.charge_field(db, field)?;
            // The pattern carries its owner. CTFE checked the field belongs to it.
            Ok(FrozenCode::PatScopeField {
                depth,
                index: field.index,
            })
        }
        CodeData::ClosedScope {
            id,
            kind: scope_kind,
            inner,
        } => {
            if *scope_kind == ScopedBindingKind::Receiver
                && state
                    .active_scopes
                    .iter()
                    .any(|(_, k)| *k == ScopedBindingKind::Local)
            {
                return Err("receiver scoped binding cannot be nested inside `bind_local`".into());
            }
            state.active_scopes.push((*id, *scope_kind));
            let body = freeze_item_code_inner(db, inner, header_params, state);
            state.active_scopes.pop();
            Ok(FrozenCode::BindScoped {
                binder: *scope_kind,
                body: Box::new(body?),
            })
        }
    }
}

fn find_quote_ast_node<'db>(
    db: &'db dyn HirAnalysisDb,
    body: Body<'db>,
    expr: ExprId,
) -> Option<(
    parser::TextRange,
    ast::QuoteExpr,
    Option<parser::TextRange>,
    Option<parser::TextRange>,
)> {
    let top_mod = body.top_mod(db);
    let origin = body.source_map(db).expr_map.node_to_source.get(expr)?;
    let crate::span::HirOrigin::Raw(ptr) = origin else {
        return None;
    };
    let quote_range = ptr.syntax_node_ptr().text_range();
    let info =
        crate::core::lower::quote_template_info(db, top_mod.file(db), quote_range).as_ref()?;
    let quote_expr = ast::QuoteExpr::cast(parser::SyntaxNode::new_root(info.green.clone()))?;
    let mut producer_module = info.producer_module;
    if producer_module.is_none() {
        let mut cur = body.scope().parent(db);
        while let Some(scope) = cur {
            if let ScopeId::Item(crate::hir_def::ItemKind::Mod(m)) = scope {
                if let crate::span::HirOrigin::Raw(ptr) = m.origin(db) {
                    producer_module = Some(ptr.syntax_node_ptr().text_range());
                }
                break;
            }
            cur = scope.parent(db);
        }
    }
    Some((
        quote_range,
        quote_expr,
        producer_module,
        info.producer_block,
    ))
}

fn freeze_hole_value<'db>(
    db: &'db dyn HirAnalysisDb,
    val: SemConstId<'db>,
    header_params: &[TyId<'db>],
    state: &mut FreezeState<'db>,
) -> Result<common::generation::FrozenHoleValue, FreezeError<'db>> {
    use common::generation::{FrozenHoleValue, FrozenIdent};
    match val.value(db) {
        SemConstValue::Meta { value, .. } => match value {
            MetaValue::Code(code) => Ok(FrozenHoleValue::Code(freeze_item_code_inner(
                db,
                code,
                header_params,
                state,
            )?)),
            MetaValue::Ident(ident) => Ok(FrozenHoleValue::Ident(FrozenIdent {
                spelling: ident.text.clone(),
            })),
            MetaValue::Field(field) => {
                state.charge_field(db, field)?;
                Ok(FrozenHoleValue::Field(freeze_field_ref(
                    db,
                    field,
                    header_params,
                )?))
            }
            MetaValue::Variant(_) => Err("cannot splice `Variant` handle directly into `quote`"
                .to_string()
                .into()),
            MetaValue::Attr(_) => Err("cannot splice `Attr` handle directly into `quote`"
                .to_string()
                .into()),
        },
        SemConstValue::Type(crate::analysis::semantic::SemTypeValue {
            represented: ty, ..
        }) => {
            charge_type_tree(
                db,
                *ty,
                &mut state.remaining_types,
                state.max_types,
                crate::analysis::semantic::ctfe::ExhaustionPhase::TypeFreeze,
                state.origin,
                state.quote_site.clone(),
            )
            .map_err(FreezeError::Limit)?;
            Ok(FrozenHoleValue::Type(build_frozen_ty(
                db,
                *ty,
                header_params,
            )?))
        }
        SemConstValue::Scalar { ty, value } => {
            Ok(FrozenHoleValue::Scalar(freeze_scalar(db, *ty, value)?))
        }
        other => {
            Err(format!("unsupported compile-time value spliced into `quote`: `{other:?}`").into())
        }
    }
}

fn freeze_primitive<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Result<common::generation::FrozenPrimitive, String> {
    use crate::hir_def::prim_ty::PrimTy;
    use common::generation::FrozenPrimitive;
    let base = ty.base_ty(db);
    use crate::analysis::ty::{AddressSpace, ty_def::PrimTy as SemanticPrim};
    match base.as_prim(db) {
        Some(SemanticPrim::Tuple(n)) => return Ok(FrozenPrimitive::Tuple(n)),
        Some(SemanticPrim::Array) => return Ok(FrozenPrimitive::Array),
        Some(SemanticPrim::Ptr(AddressSpace::Memory)) => return Ok(FrozenPrimitive::Ptr),
        _ => {}
    }
    let primitive = PrimTy::all_types()
        .iter()
        .copied()
        .find(|&prim| TyId::from_hir_prim_ty(db, prim) == base);
    match primitive {
        Some(PrimTy::Bool) => Ok(FrozenPrimitive::Bool),
        Some(PrimTy::Int(i)) => Ok(FrozenPrimitive::Int(i)),
        Some(PrimTy::Uint(u)) => Ok(FrozenPrimitive::Uint(u)),
        Some(PrimTy::String) => Ok(FrozenPrimitive::String),
        _ => Err("unsupported primitive in generated code".into()),
    }
}

fn freeze_scalar<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scalar: &crate::analysis::semantic::SemConstScalar,
) -> Result<common::generation::FrozenScalar, String> {
    use crate::analysis::semantic::SemConstScalar;
    use common::generation::FrozenScalar;
    match scalar {
        SemConstScalar::Bool(b) => Ok(FrozenScalar::Bool(*b)),
        SemConstScalar::Int { value } => {
            let (sign, bytes) = value.to_bytes_be();
            Ok(FrozenScalar::Int {
                negative: sign == num_bigint::Sign::Minus,
                bytes,
                primitive: freeze_primitive(db, ty)?,
            })
        }
        SemConstScalar::Bytes(bytes) if ty.is_string(db) || ty.is_core_dyn_string(db) => {
            String::from_utf8(bytes.clone())
                .map(FrozenScalar::Text)
                .map_err(|_| "cannot splice non-UTF-8 string bytes".into())
        }
        SemConstScalar::Bytes(_) => Err("byte-slice scalar cannot be spliced into `quote`".into()),
    }
}

fn freeze_decl_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
) -> Result<common::generation::FrozenDeclRef, String> {
    use crate::span::HirOrigin;
    use common::generation::{FrozenDeclPathSegment, FrozenDeclRef};
    let item = scope.item();
    let top_mod = item.top_mod(db);

    // Check whether this declaration (or an ancestor module) was generated by a
    // completed `mod name with (Provider)` request. If so, record its canonical
    // `(request_file, request_site, path)` so two requests of the same provider
    // template never collide.
    {
        let mut chain: Vec<crate::hir_def::ItemKind<'db>> = Vec::new();
        let mut cur = Some(scope);
        let mut found_key = None;
        while let Some(s) = cur {
            if let ScopeId::Item(cur_item) = s {
                if let crate::hir_def::ItemKind::Mod(m) = cur_item
                    && let Some(key) = m.generate_request_key(db).clone()
                {
                    found_key = Some((key, s));
                    break;
                }
                chain.push(cur_item);
            }
            cur = s.parent(db);
        }
        if let Some((key, mut parent_scope)) = found_key {
            let s_graph = top_mod.scope_graph(db);
            let mut path = Vec::with_capacity(chain.len());
            for child_item in chain.into_iter().rev() {
                let Some(name_ident) = child_item.name(db) else {
                    return Err("cannot freeze unnamed generated declaration".into());
                };
                let name = name_ident.data(db).clone();
                let mut ordinal = 0u32;
                let mut matched = false;
                for sibling in s_graph.child_items(parent_scope) {
                    if sibling == child_item {
                        matched = true;
                        break;
                    }
                    if sibling.name(db).is_some_and(|n| n.data(db) == &name) {
                        ordinal += 1;
                    }
                }
                if !matched {
                    return Err("cannot locate generated declaration in parent module".into());
                }
                path.push(FrozenDeclPathSegment {
                    name: name.into(),
                    ordinal,
                });
                parent_scope = ScopeId::from_item(child_item);
            }
            if !path.is_empty() {
                let request_site = key.site();
                return Ok(FrozenDeclRef::Completed {
                    request_file: key.file,
                    request_site,
                    path,
                });
            }
        }
    }

    let Some(file) = top_mod.file(db).url(db) else {
        return Err("declaration file has no URL".into());
    };
    let range = match item {
        crate::hir_def::ItemKind::Struct(s) => match s.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return Err("cannot freeze synthetic struct without syntax origin".into()),
        },
        crate::hir_def::ItemKind::Enum(e) => match e.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return Err("cannot freeze synthetic enum without syntax origin".into()),
        },
        crate::hir_def::ItemKind::Trait(t) => match t.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return Err("cannot freeze synthetic trait without syntax origin".into()),
        },
        crate::hir_def::ItemKind::Mod(m) => match m.origin(db) {
            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range(),
            HirOrigin::Expanded(ptr) => ptr.text_range(),
            _ => return Err("cannot freeze synthetic module without syntax origin".into()),
        },
        _ => return Err("cannot freeze non-type declaration reference".into()),
    };
    Ok(FrozenDeclRef::Authored { file, range })
}

fn freeze_const_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    const_ty: crate::analysis::ty::const_ty::ConstTyId<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenConst, String> {
    use crate::analysis::ty::const_ty::ConstTyData;
    use common::generation::FrozenConst;

    match const_ty.data(db) {
        ConstTyData::Value(verified) => match verified.value().value(db) {
            SemConstValue::Scalar { ty, value } => {
                Ok(FrozenConst::Value(freeze_scalar(db, *ty, value)?))
            }
            _ => Err("unsupported evaluated const generic argument in frozen type".into()),
        },
        ConstTyData::Description(sem_const) => match sem_const.value(db) {
            SemConstValue::Scalar { ty, value } => {
                Ok(FrozenConst::Value(freeze_scalar(db, *ty, value)?))
            }
            _ => Err("unsupported const description argument in frozen type".into()),
        },
        ConstTyData::TyParam(param, _) => {
            if let Some(idx) = header_params.iter().position(|p| match p.data(db) {
                TyData::ConstTy(ct) => {
                    matches!(ct.data(db), ConstTyData::TyParam(hp, _) if hp == param)
                }
                _ => false,
            }) {
                return Ok(FrozenConst::HeaderParam(idx));
            }
            Err("const generic parameter is not in the requesting impl header".into())
        }
        _ => Err("unevaluated const generic argument cannot be frozen".into()),
    }
}

fn freeze_generic_arg<'db>(
    db: &'db dyn HirAnalysisDb,
    arg: TyId<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenGenericArg, String> {
    use common::generation::FrozenGenericArg;
    if let TyData::ConstTy(ct) = arg.data(db) {
        Ok(FrozenGenericArg::Const(freeze_const_ty(
            db,
            *ct,
            header_params,
        )?))
    } else {
        Ok(FrozenGenericArg::Type(build_frozen_ty(
            db,
            arg,
            header_params,
        )?))
    }
}

/// Freezes a semantic `TyId` into a stage-independent [`common::generation::FrozenTy`].
pub fn freeze_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenTy, String> {
    let budgets = crate::analysis::semantic::ctfe::current_generation_budgets();
    let mut remaining = budgets.max_code_nodes;
    charge_type_tree(
        db,
        ty,
        &mut remaining,
        budgets.max_code_nodes,
        crate::analysis::semantic::ctfe::ExhaustionPhase::TypeFreeze,
        crate::analysis::semantic::SemOrigin::Synthetic,
        None,
    )
    .map_err(|cause| cause.format_message())?;
    build_frozen_ty(db, ty, header_params)
}

fn charge_type_tree<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    remaining: &mut usize,
    max_nodes: usize,
    phase: crate::analysis::semantic::ctfe::ExhaustionPhase,
    origin: crate::analysis::semantic::SemOrigin<'db>,
    quote_site: Option<(url::Url, parser::TextRange)>,
) -> Result<(), Box<crate::analysis::semantic::ctfe::ExhaustionCause<'db>>> {
    use crate::analysis::semantic::ctfe::{
        ExhaustionCause, ExhaustionMetric, current_generation_budgets, record_type_visit,
    };

    let budgets = current_generation_budgets();
    // Count each occurrence since sharing is lost when building FrozenTy.
    let mut stack = vec![(ty, 0usize)];
    while let Some((node, depth)) = stack.pop() {
        record_type_visit(depth);
        if depth > budgets.max_type_depth {
            return Err(Box::new(
                ExhaustionCause::new(
                    phase,
                    ExhaustionMetric::TypeDepth,
                    depth,
                    budgets.max_type_depth,
                    origin,
                )
                .with_quote_site(quote_site),
            ));
        }
        if *remaining == 0 {
            return Err(Box::new(
                ExhaustionCause::new(
                    phase,
                    ExhaustionMetric::ExpandedNodes,
                    max_nodes.saturating_add(1),
                    max_nodes,
                    origin,
                )
                .with_quote_site(quote_site),
            ));
        }
        *remaining -= 1;
        // A projection retains both the trait inputs (including Self) and
        // any arguments applied to the associated type itself.
        let trait_args = match node.base_ty(db).data(db) {
            TyData::AssocTy(assoc) => assoc.trait_.args(db).as_slice(),
            _ => &[],
        };
        for args in [node.generic_args(db), trait_args] {
            if args.len() > remaining.saturating_sub(stack.len()) {
                let used = max_nodes
                    .saturating_sub(*remaining)
                    .saturating_add(stack.len())
                    .saturating_add(args.len());
                return Err(Box::new(
                    ExhaustionCause::new(
                        phase,
                        ExhaustionMetric::ExpandedNodes,
                        used,
                        max_nodes,
                        origin,
                    )
                    .with_quote_site(quote_site),
                ));
            }
            stack.extend(args.iter().map(|&arg| (arg, depth + 1)));
        }
    }
    Ok(())
}

// The complete tree was charged before beginning recursive materialization.
fn build_frozen_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenTy, String> {
    use common::generation::{FrozenConstructor, FrozenDeclKind, FrozenTy};
    if ty.as_view(db).is_some() {
        return Err("cannot freeze a view as an owned type in generated code".into());
    }
    let base = ty.base_ty(db);
    let freeze_args = || {
        ty.generic_args(db)
            .iter()
            .map(|&arg| freeze_generic_arg(db, arg, header_params))
            .collect::<Result<Vec<_>, _>>()
    };
    if let Some(index) = header_params.iter().position(|&hp| hp == base) {
        return Ok(FrozenTy::HeaderParam {
            index,
            args: freeze_args()?,
        });
    }
    if ty.is_never(db) {
        return Ok(FrozenTy::Never);
    }
    if let Some(crate::analysis::ty::ty_def::PrimTy::Ptr(crate::analysis::ty::AddressSpace::Memory)) =
        ty.as_prim(db)
        && let [inner] = ty.generic_args(db)
    {
        return Ok(FrozenTy::Ptr(Box::new(build_frozen_ty(
            db,
            *inner,
            header_params,
        )?)));
    }
    if ty.is_tuple(db) && ty.is_star_kind(db) {
        let mut elems = Vec::new();
        for elem in ty.field_types(db) {
            elems.push(build_frozen_ty(db, elem, header_params)?);
        }
        return Ok(FrozenTy::Tuple(elems));
    }
    if ty.is_array(db) {
        let args = ty.generic_args(db);
        if let [elem, len] = args {
            let frozen_elem = build_frozen_ty(db, *elem, header_params)?;
            let frozen_len = match len.data(db) {
                TyData::ConstTy(ct) => freeze_const_ty(db, *ct, header_params)?,
                _ => return Err("array length is not a const generic argument".into()),
            };
            return Ok(FrozenTy::Array {
                elem: Box::new(frozen_elem),
                len: frozen_len,
            });
        }
    }
    if let Some(adt_ref) = ty.adt_ref(db) {
        let kind = match adt_ref {
            crate::analysis::ty::adt_def::AdtRef::Struct(_) => FrozenDeclKind::Struct,
            crate::analysis::ty::adt_def::AdtRef::Enum(_) => FrozenDeclKind::Enum,
        };
        let decl = freeze_decl_ref(db, adt_ref.scope())?;
        let args = freeze_args()?;
        if !ty.is_star_kind(db) {
            return Ok(FrozenTy::Constructor {
                head: FrozenConstructor::Declared(decl),
                args,
            });
        }
        return Ok(FrozenTy::Declared {
            kind,
            decl,
            args: (!args.is_empty()).then_some(args),
        });
    }
    match base.data(db) {
        TyData::AssocTy(assoc) => {
            let self_ty = build_frozen_ty(db, assoc.trait_.self_ty(db), header_params)?;
            let trait_decl = freeze_decl_ref(db, assoc.trait_.def(db).scope())?;
            let mut trait_args = Vec::new();
            for &a in &assoc.trait_.args(db)[1..] {
                trait_args.push(freeze_generic_arg(db, a, header_params)?);
            }
            Ok(FrozenTy::AssocTy {
                self_ty: Box::new(self_ty),
                trait_decl,
                trait_args,
                name: assoc.name.data(db).to_string(),
                args: freeze_args()?,
            })
        }
        _ => {
            if !matches!(base.data(db), TyData::TyBase(TyBase::Prim(_))) {
                return Err(format!(
                    "cannot freeze type `{}` in generated code",
                    ty.pretty_print(db)
                ));
            }
            let args = freeze_args()?;
            let primitive = freeze_primitive(db, base)?;
            if ty.is_star_kind(db) {
                Ok(FrozenTy::Primitive { primitive, args })
            } else {
                Ok(FrozenTy::Constructor {
                    head: FrozenConstructor::Primitive(primitive),
                    args,
                })
            }
        }
    }
}

/// Generated code needs a fully applied owner. An empty argument list on a
/// constructor would otherwise be interpreted as a request for defaults.
pub(crate) fn applied_owner<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Result<TyId<'db>, String> {
    let ty = ty.as_view(db).unwrap_or(ty);
    if ty.is_star_kind(db) {
        Ok(ty)
    } else {
        Err("construction, patterns and field splices require a fully applied type".into())
    }
}

fn freeze_variant_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    variant: &VariantHandle<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenVariantRef, String> {
    use common::generation::FrozenVariantRef;
    let enum_ty = applied_owner(db, variant.enum_ty)?;
    let Some(adt_ref) = enum_ty.adt_ref(db) else {
        return Err("variant owner is not an enum type".into());
    };
    let decl = freeze_decl_ref(db, adt_ref.scope())?;
    let raw_args = enum_ty.generic_args(db);
    let args = if raw_args.is_empty() {
        None
    } else {
        let mut frozen_args = Vec::with_capacity(raw_args.len());
        for &a in raw_args {
            frozen_args.push(freeze_generic_arg(db, a, header_params)?);
        }
        Some(frozen_args)
    };
    Ok(FrozenVariantRef {
        decl,
        args,
        variant_index: variant.index,
    })
}

fn freeze_field_ref<'db>(
    db: &'db dyn HirAnalysisDb,
    field: &FieldHandle<'db>,
    header_params: &[TyId<'db>],
) -> Result<common::generation::FrozenFieldRef, String> {
    use common::generation::{FrozenFieldOwner, FrozenFieldRef};
    let owner = match &field.owner {
        FieldOwner::Struct(ty) => {
            let ty = applied_owner(db, *ty)?;
            let Some(adt_ref) = ty.adt_ref(db) else {
                return Err("struct field owner is not an ADT".into());
            };
            let decl = freeze_decl_ref(db, adt_ref.scope())?;
            let raw_args = ty.generic_args(db);
            let args = if raw_args.is_empty() {
                None
            } else {
                let mut frozen_args = Vec::with_capacity(raw_args.len());
                for &a in raw_args {
                    frozen_args.push(freeze_generic_arg(db, a, header_params)?);
                }
                Some(frozen_args)
            };
            FrozenFieldOwner::Struct { decl, args }
        }
        FieldOwner::Variant(variant) => {
            FrozenFieldOwner::Variant(freeze_variant_ref(db, variant, header_params)?)
        }
        FieldOwner::Tuple(ty) => {
            let ty = applied_owner(db, *ty)?;
            let mut elems = Vec::new();
            for elem in ty.field_types(db) {
                elems.push(build_frozen_ty(db, elem, header_params)?);
            }
            FrozenFieldOwner::Tuple(elems)
        }
    };
    Ok(FrozenFieldRef {
        owner,
        index: field.index,
    })
}

/// Resolved `core::derive::Derive<trait Tr>` provider for an authored
/// `impl ... with (Provider)` request.
pub struct ResolvedDeriveProvider<'db> {
    pub derive_trait: crate::hir_def::Trait<'db>,
    pub provider_impl: crate::hir_def::ImplTrait<'db>,
    pub provider_instance: crate::analysis::ty::trait_def::ResolvedImplInstance<'db>,
    pub trait_args: Vec<TyId<'db>>,
    pub header_params: Vec<TyId<'db>>,
    pub subject_ty: TyId<'db>,
    pub request_scope: crate::hir_def::scope_graph::ScopeId<'db>,
    pub target_ingot: common::ingot::Ingot<'db>,
}

/// Result of evaluating a `Derive` or `Generate` hook, pairing the frozen
/// `Code<K>` output with the deduplicated ingot URLs reflected during evaluation.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct EvaluatedHook {
    pub code: common::generation::FrozenCode,
    pub reflected_ingots: Vec<url::Url>,
}

/// Failure from provider evaluation, preserving explicit `core::meta::fail` reports.
#[derive(Clone, Debug, derive_more::From)]
pub enum HookEvalError<'db> {
    /// A normal resolution, evaluation, or lowering message.
    #[from(String, &str)]
    Message(String),
    /// A generation diagnostic anchored at a specific clause and optional bound labels.
    Located {
        message: String,
        primary_range: Option<parser::TextRange>,
        secondary_labels: Vec<common::generation::FrozenDiagLabel>,
    },
    /// A typed resource-exhaustion cause carrying phase, metric, usage, limit, and quote span.
    Exhaustion(Box<crate::analysis::semantic::ctfe::ExhaustionCause<'db>>),
    /// Evaluation stopped because a dependency is still being generated.
    PendingDependency(String),
    /// A provider-authored report with lazy source locations.
    #[from]
    Reported(Arc<crate::analysis::diagnostics::UserReport<'db>>),
}

impl HookEvalError<'_> {
    fn pending_dependency() -> Self {
        Self::PendingDependency(
            "generation request depends on an unsettled derive interface or pending module".into(),
        )
    }
}

/// Hook protocols guarantee reflection. Every additional grant must come
/// from a resolved, expanded effect bound to the compile-time provider.
pub(crate) struct HookEffects<'db> {
    pub(crate) root: Option<TyId<'db>>,
    pub(crate) caps: crate::analysis::ty::const_check::EvalCaps,
}

fn collect_hook_generic_args<'db>(
    db: &'db dyn HirAnalysisDb,
    hook_fn: crate::hir_def::Func<'db>,
    provider_args: &[TyId<'db>],
    protocol_label: &str,
) -> Result<(Vec<TyId<'db>>, HookEffects<'db>), String> {
    use crate::analysis::ty::{
        const_check::{EvalCaps, root_effect_caps},
        trait_resolution::PredicateListId,
        ty_check::EffectParamSite,
    };
    use crate::semantic::EffectEnvView;
    let mut grants = HookEffects {
        root: None,
        caps: EvalCaps::REFLECT,
    };
    let effects = hook_fn.effects(db).data(db);
    if !effects.is_empty() {
        let root = crate::analysis::ty::resolve_const_root_effect_ty(
            db,
            hook_fn.scope(),
            PredicateListId::empty_list(db),
        )
        .ok_or_else(|| format!("`{protocol_label}` cannot resolve the compile-time root"))?;
        grants.root = Some(root);
        let requirements =
            EffectEnvView::new(EffectParamSite::Func(hook_fn, None)).requirements(db);
        let mut requirements = requirements.into_iter();
        for (idx, effect) in effects.iter().enumerate() {
            let rejected = || {
                format!(
                    "`{protocol_label}` may only use compile-time root effects (`Reflect`, `Assets`, or `CompileTime`), invalid uses entry {}",
                    hook_fn.effect_origin(db, idx) + 1
                )
            };
            if effect.mode != crate::hir_def::ModeMarker::None {
                return Err(rejected());
            }
            let req = requirements
                .next()
                .filter(|req| req.binding_idx as usize == idx)
                .ok_or_else(rejected)?;
            let grant =
                root_effect_caps(db, hook_fn.scope(), root, req.key).ok_or_else(rejected)?;
            grants.caps = grants.caps.merge(grant);
        }
    }
    let mut args = provider_args.to_vec();
    let param_owner = crate::hir_def::GenericParamOwner::Func(hook_fn);
    let full_params =
        crate::analysis::ty::ty_lower::collect_generic_params(db, param_owner).params(db);
    for &param in full_params.iter().skip(args.len()) {
        if !matches!(param.data(db), TyData::TyParam(p) if p.is_effect_provider()) {
            return Err(format!(
                "`{protocol_label}` cannot declare extra generic parameters"
            ));
        }
        args.push(
            grants
                .root
                .ok_or_else(|| format!("`{protocol_label}` is missing a root provider"))?,
        );
    }
    Ok((args, grants))
}

fn finish_evaluated_hook<'db>(
    db: &'db dyn HirAnalysisDb,
    report: crate::analysis::semantic::ctfe::EvalReport<
        'db,
        crate::analysis::semantic::SemConstId<'db>,
    >,
    expected_kind: CodeKind,
    header_params: &[TyId<'db>],
    protocol_label: &str,
) -> (
    Result<EvaluatedHook, HookEvalError<'db>>,
    crate::core::generation::MethodFallbackEvidence<'db>,
) {
    let fallbacks = report.evidence.observations.method_fallbacks;
    let mut reflected_ingots: Vec<url::Url> = report
        .evidence
        .reflected_ingots
        .into_iter()
        .map(|ingot| ingot.base(db).clone())
        .collect();
    reflected_ingots.sort_by(|a, b| a.as_str().cmp(b.as_str()));
    reflected_ingots.dedup();
    let result = match report.outcome {
        crate::analysis::semantic::ctfe::EvalOutcome::Ready(val) => match val.value(db) {
            SemConstValue::Meta {
                value: MetaValue::Code(code),
                ..
            } => {
                if code.kind() != expected_kind {
                    Err(format!(
                        "`{protocol_label}` returned `Code<{:?}>`, expected `Code<{expected_kind:?}>`",
                        code.kind()
                    )
                    .into())
                } else {
                    match freeze_item_code_with_cause(
                        db,
                        code,
                        header_params,
                        crate::analysis::semantic::SemOrigin::Synthetic,
                    ) {
                        Ok(code) => Ok(EvaluatedHook {
                            code,
                            reflected_ingots,
                        }),
                        Err(err) => Err(match err {
                            FreezeError::Limit(cause) => HookEvalError::Exhaustion(cause),
                            FreezeError::Message(message) => HookEvalError::Message(message),
                        }),
                    }
                }
            }
            _ => Err(
                format!("`{protocol_label}` did not evaluate to a `core::meta::Code` value").into(),
            ),
        },
        crate::analysis::semantic::ctfe::EvalOutcome::Blocked(_) => {
            Err(format!("`{protocol_label}` evaluation is blocked").into())
        }
        crate::analysis::semantic::ctfe::EvalOutcome::Failed(failure) => {
            Err(hook_failure(failure, protocol_label))
        }
    };
    (result, fallbacks)
}

impl<'db> ResolvedDeriveProvider<'db> {
    /// Evaluates a derive hook (`"requires"`, `"interface"`, or `"derive"`) under
    /// `EvalProfile::Reflect` with cross-package subject visibility delegation,
    /// returning the frozen [`common::generation::FrozenCode`] and reflected ingots.
    pub fn eval_hook(
        &self,
        db: &'db dyn HirAnalysisDb,
        hook_name: &str,
        expected_kind: CodeKind,
    ) -> Result<EvaluatedHook, HookEvalError<'db>> {
        self.eval_hook_with_observations(db, hook_name, expected_kind)
            .0
    }

    pub(crate) fn eval_hook_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
        hook_name: &str,
        expected_kind: CodeKind,
    ) -> (
        Result<EvaluatedHook, HookEvalError<'db>>,
        crate::core::generation::MethodFallbackEvidence<'db>,
    ) {
        let empty = crate::core::generation::MethodFallbackEvidence::EMPTY;
        // Only evaluate hooks overridden by the provider impl; the default
        // methods on `core::derive::Derive` all return `empty<K>()`.
        let Some(hook_fn) = self
            .provider_impl
            .methods(db)
            .find(|f| f.name(db).to_opt().is_some_and(|n| n.data(db) == hook_name))
        else {
            return (
                Ok(EvaluatedHook {
                    code: common::generation::FrozenCode::Empty {
                        kind: expected_kind.to_frozen(),
                    },
                    reflected_ingots: Vec::new(),
                }),
                empty,
            );
        };
        let owner = crate::analysis::ty::ty_check::BodyOwner::Func(hook_fn, None);
        if let Err(err) = crate::analysis::semantic::access::trust::check_ctfe_owner_trust(
            db,
            self.target_ingot,
            owner,
        ) {
            return (Err(err.into()), empty);
        }
        let label = format!("Derive::{hook_name}");
        let (args, grants) = match collect_hook_generic_args(
            db,
            hook_fn,
            self.provider_instance.impl_args(db),
            &label,
        ) {
            Ok(pair) => pair,
            Err(err) => return (Err(err.into()), empty),
        };
        let subst = crate::analysis::semantic::GenericSubst::for_body_owner(db, owner, args);
        let report = crate::analysis::semantic::ctfe::eval_derive_hook(
            db,
            owner,
            subst,
            grants,
            self.subject_ty,
            self.request_scope,
        );
        finish_evaluated_hook(db, report, expected_kind, &self.header_params, &label)
    }
}

/// Resolved `core::meta::Generate` provider for an authored
/// `[pub] mod name with (Provider)` request.
pub struct ResolvedModuleProvider<'db> {
    pub generate_trait: crate::hir_def::Trait<'db>,
    pub provider_impl: crate::hir_def::ImplTrait<'db>,
    pub provider_instance: crate::analysis::ty::trait_def::ResolvedImplInstance<'db>,
    pub request_scope: crate::hir_def::scope_graph::ScopeId<'db>,
    pub target_ingot: common::ingot::Ingot<'db>,
}

impl<'db> ResolvedModuleProvider<'db> {
    /// Evaluates `Generate::generate()` under `EvalProfile::Reflect` and
    /// freezes the resulting `Code<Item>` alongside its reflection evidence.
    pub fn eval_generate(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> Result<EvaluatedHook, HookEvalError<'db>> {
        self.eval_generate_with_observations(db).0
    }

    pub(crate) fn eval_generate_with_observations(
        &self,
        db: &'db dyn HirAnalysisDb,
    ) -> (
        Result<EvaluatedHook, HookEvalError<'db>>,
        crate::core::generation::MethodFallbackEvidence<'db>,
    ) {
        let empty = crate::core::generation::MethodFallbackEvidence::EMPTY;
        let Some(hook_fn) = self.provider_impl.methods(db).find(|f| {
            f.name(db)
                .to_opt()
                .is_some_and(|n| n.data(db) == "generate")
        }) else {
            return (
                Err(HookEvalError::Message(
                    "`Generate` provider is missing `fn generate()`".into(),
                )),
                empty,
            );
        };
        let owner = crate::analysis::ty::ty_check::BodyOwner::Func(hook_fn, None);
        if let Err(err) = crate::analysis::semantic::access::trust::check_ctfe_owner_trust(
            db,
            self.target_ingot,
            owner,
        ) {
            return (Err(err.into()), empty);
        }
        let (args, grants) = match collect_hook_generic_args(
            db,
            hook_fn,
            self.provider_instance.impl_args(db),
            "Generate::generate",
        ) {
            Ok(pair) => pair,
            Err(err) => return (Err(err.into()), empty),
        };
        let subst = crate::analysis::semantic::GenericSubst::for_body_owner(db, owner, args);
        let report = crate::analysis::semantic::ctfe::eval_generate_hook(
            db,
            owner,
            subst,
            grants,
            self.target_ingot,
        );
        finish_evaluated_hook(db, report, CodeKind::Item, &[], "Generate::generate")
    }
}

fn hook_failure<'db>(
    failure: crate::analysis::semantic::ctfe::EvalFailure<'db>,
    protocol_label: &str,
) -> HookEvalError<'db> {
    use crate::analysis::semantic::ctfe::{CtfeError, EvalFailure};
    let ordinary = |message: String| {
        HookEvalError::Message(format!("`{protocol_label}` evaluation failed: {message}"))
    };
    let mut err = match failure {
        EvalFailure::Invariant { message, .. } => return ordinary(message),
        EvalFailure::Ctfe(err) => err,
    };
    let message = loop {
        break match err {
            CtfeError::CalleeError { source, .. } => {
                err = *source;
                continue;
            }
            CtfeError::UserFail { report, .. } => return HookEvalError::Reported(report),
            CtfeError::PendingDependency { message, .. } => {
                return HookEvalError::PendingDependency(message);
            }
            CtfeError::NotConstEvaluable { .. } => "expression is not const-evaluable".to_string(),
            CtfeError::AssertionFailed {
                message: Some(msg), ..
            } => {
                format!("assertion failed: {msg}")
            }
            CtfeError::AssertionFailed { message: None, .. } => "assertion failed".to_string(),
            CtfeError::Aborted { .. } => "evaluation aborted".to_string(),
            CtfeError::InvalidOperation { message, .. } => message,
            CtfeError::InvalidBorrow { .. } => "invalid borrow during const evaluation".to_string(),
            CtfeError::InvalidProviderUse { .. } => {
                "invalid effect provider use during const evaluation".to_string()
            }
            CtfeError::NonConstCall { .. } => "cannot call non-const function".to_string(),
            CtfeError::CapabilityDenied { required, .. } => {
                format!("capability denied (requires `{required:?}`)")
            }
            CtfeError::InvalidBody { .. } => "invalid body for const evaluation".to_string(),
            CtfeError::BodyCheckFailed { .. } => {
                "body failed semantic checks before const evaluation".to_string()
            }
            CtfeError::DivisionByZero { .. } => "division by zero".to_string(),
            CtfeError::ArithmeticOverflow { .. } => "arithmetic overflow".to_string(),
            CtfeError::NegativeExponent { .. } => "negative exponent".to_string(),
            CtfeError::OutOfBounds { .. } => "index out of bounds".to_string(),
            CtfeError::VariantMismatch { .. } => "enum variant mismatch".to_string(),
            CtfeError::UninitializedLocal { .. } => "read of uninitialized local".to_string(),
            CtfeError::StepLimitExceeded { .. } => {
                "const evaluation step limit exceeded".to_string()
            }
            CtfeError::RecursionLimitExceeded { .. } => {
                "const evaluation recursion limit exceeded".to_string()
            }
            CtfeError::LimitExceeded(cause) => return HookEvalError::Exhaustion(cause),
            CtfeError::RecursiveConst { .. } => "cyclic const evaluation".to_string(),
        };
    };
    ordinary(message)
}

fn find_core_trait_in_ingot<'db>(
    db: &'db dyn HirAnalysisDb,
    core_ingot: common::ingot::Ingot<'db>,
    module_name: &str,
    trait_name: &str,
) -> Option<crate::hir_def::Trait<'db>> {
    use crate::hir_def::{IngotView, ItemKind};
    let tree = IngotView::prepared(db, core_ingot).module_tree_at(db);
    let root = tree.root_data()?;
    for top_mod in tree.children(root.top_mod) {
        if top_mod.name(db).data(db) != module_name {
            continue;
        }
        for item in top_mod.scope_graph(db).items_dfs() {
            if let ItemKind::Trait(t) = item
                && t.scope().parent(db) == Some(top_mod.scope())
                && t.name(db)
                    .to_opt()
                    .is_some_and(|n| n.data(db) == trait_name)
            {
                return Some(t);
            }
        }
    }
    None
}

/// Resolves the authorized `core` ingot visible in `scope`, falling back to
/// the embedded `builtin-core:/` package when `scope` has no authorized `core`
/// binding (including when an unauthorized explicit `core` override is
/// declared). This preserves embedded protocol lookup, intentionally differing
/// from `Ingot::dependencies` (which injects implicit `core` only when the
/// `"core"` alias is absent) and from `provider.rs` registered-item lookup
/// (which has no fallback).
fn core_ingot_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: crate::hir_def::scope_graph::ScopeId<'db>,
) -> Option<common::ingot::Ingot<'db>> {
    use crate::analysis::ty::provider::authorized_builtin_ingot_in_scope;
    use common::stdlib::{BUILTIN_CORE_BASE_URL, BuiltinLibrary};

    if let Some(core_ingot) = authorized_builtin_ingot_in_scope(db, scope, BuiltinLibrary::Core) {
        return Some(core_ingot);
    }
    let core_url = url::Url::parse(BUILTIN_CORE_BASE_URL).ok()?;
    db.workspace().containing_ingot(db, core_url)
}

fn find_core_trait_in_scope<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: crate::hir_def::scope_graph::ScopeId<'db>,
    module_name: &str,
    trait_name: &str,
) -> Option<crate::hir_def::Trait<'db>> {
    let core_ingot = core_ingot_in_scope(db, scope)?;
    find_core_trait_in_ingot(db, core_ingot, module_name, trait_name)
}

/// Resolves `core::derive::Derive` from the authorized `core` ingot bound in
/// `scope` (matching the workspace's authorized source `core` or embedded `core`).
pub fn find_core_derive_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: crate::hir_def::scope_graph::ScopeId<'db>,
) -> Option<crate::hir_def::Trait<'db>> {
    find_core_trait_in_scope(db, scope, "derive", "Derive")
}

fn impl_trait_ast_node<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> Option<ast::ImplTrait> {
    let crate::span::HirOrigin::Raw(ptr) = impl_trait.origin(db) else {
        return None;
    };
    let root = parser::SyntaxNode::new_root(
        crate::lower::parse_file_impl(db, impl_trait.top_mod(db).file(db))
            .root
            .clone(),
    );
    ast::ImplTrait::cast(ptr.syntax_node_ptr().to_node(&root))
}

fn mod_ast_node<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: crate::hir_def::Mod<'db>,
) -> Option<ast::Mod> {
    let crate::span::HirOrigin::Raw(ptr) = mod_.origin(db) else {
        return None;
    };
    let root = parser::SyntaxNode::new_root(
        crate::lower::parse_file_impl(db, mod_.top_mod(db).file(db))
            .root
            .clone(),
    );
    ast::Mod::cast(ptr.syntax_node_ptr().to_node(&root))
}

fn derive_provider_clause_range<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> Option<parser::TextRange> {
    impl_trait_ast_node(db, impl_trait)?
        .derive_provider()
        .map(|wp| wp.syntax().text_range())
}

fn module_provider_clause_range<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: crate::hir_def::Mod<'db>,
) -> Option<parser::TextRange> {
    mod_ast_node(db, mod_)?
        .generate_provider()
        .map(|wp| wp.syntax().text_range())
}

fn assumption_bound_labels<'db>(
    db: &'db dyn HirAnalysisDb,
    bound_owner: Option<crate::hir_def::GenericParamOwner<'db>>,
    goal: crate::analysis::ty::trait_def::TraitInstId<'db>,
    assumptions: crate::analysis::ty::trait_resolution::PredicateListId<'db>,
) -> Vec<common::generation::FrozenDiagLabel> {
    use crate::analysis::ty::trait_resolution::constraint::{
        PredicateSource, decl_constraint_pairs,
    };
    use crate::hir_def::{GenericParamOwner, WhereClauseOwner};
    use parser::ast::{GenericParamsOwner as _, WhereClauseOwner as _};

    let Some(owner) = bound_owner else {
        return Vec::new();
    };
    let GenericParamOwner::ImplTrait(impl_trait) = owner else {
        return Vec::new();
    };
    let pairs = decl_constraint_pairs(db, owner);
    let source = pairs
        .iter()
        .find(|(inst, _)| *inst == goal)
        .or_else(|| {
            let scope = impl_trait.scope();
            let norm_goal = goal.normalize(db, scope, assumptions);
            pairs
                .iter()
                .find(|(inst, _)| inst.normalize(db, scope, assumptions) == norm_goal)
        })
        .map(|(_, source)| *source);
    let Some(source) = source else {
        return Vec::new();
    };
    let Some(file) = impl_trait.top_mod(db).file(db).url(db) else {
        return Vec::new();
    };
    let Some(node) = impl_trait_ast_node(db, impl_trait) else {
        return Vec::new();
    };
    let range = match source {
        PredicateSource::GenericParamBound {
            ast_idx, bound_idx, ..
        } => node
            .generic_params()
            .and_then(|params| params.into_iter().nth(ast_idx))
            .and_then(|param| match param.kind() {
                ast::GenericParamKind::Type(ty_param) => ty_param
                    .bounds()
                    .and_then(|bounds| bounds.into_iter().nth(bound_idx))
                    .and_then(|bound| bound.trait_bound())
                    .map(|tr| tr.syntax().text_range()),
                _ => None,
            }),
        PredicateSource::WherePredicateBound {
            owner: WhereClauseOwner::ImplTrait(_),
            pred_idx,
            bound_idx,
        } => node
            .where_clause()
            .and_then(|wc| wc.into_iter().nth(pred_idx))
            .and_then(|pred| match pred.kind() {
                ast::WherePredicateKind::Type(ty_pred) => ty_pred
                    .bounds()
                    .and_then(|bounds| bounds.into_iter().nth(bound_idx))
                    .and_then(|bound| bound.trait_bound())
                    .map(|tr| tr.syntax().text_range()),
                _ => None,
            }),
        _ => None,
    };
    range
        .into_iter()
        .map(|range| common::generation::FrozenDiagLabel {
            message: "this bound leaves the provider choice to the caller".into(),
            file: file.clone(),
            range,
        })
        .collect()
}

type ExecutableProvider<'db> = (
    crate::hir_def::ImplTrait<'db>,
    crate::analysis::ty::trait_def::ResolvedImplInstance<'db>,
);

type ProviderResolution<'db> = (
    Result<ExecutableProvider<'db>, HookEvalError<'db>>,
    crate::core::generation::MethodFallbackEvidence<'db>,
);

fn resolve_executable_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    solve_cx: crate::analysis::ty::trait_resolution::TraitSolveCx<'db>,
    goal: crate::analysis::ty::trait_def::TraitInstId<'db>,
    provider_ty: TyId<'db>,
    protocol_desc: &str,
    primary_range: impl FnOnce() -> Option<parser::TextRange>,
    bound_owner: Option<crate::hir_def::GenericParamOwner<'db>>,
) -> ProviderResolution<'db> {
    use crate::analysis::ty::trait_def::{
        DetailedImplSelection, ImplementorOrigin,
        resolve_trait_impl_instance_detailed_with_observations,
    };

    let (selection, obs) =
        resolve_trait_impl_instance_detailed_with_observations(db, solve_cx, goal);
    let fallbacks = obs.method_fallbacks;
    let res = match selection {
        DetailedImplSelection::Unique(instance) => match instance.selected().origin(db) {
            ImplementorOrigin::Hir(provider_impl) => Ok((provider_impl, instance)),
            ImplementorOrigin::Assumption => Err(HookEvalError::Located {
                message: format!(
                    "generation needs an implementation of `{protocol_desc}` it can run here; the bound on `{}` leaves that choice to the caller",
                    provider_ty.pretty_print(db)
                ),
                primary_range: primary_range(),
                secondary_labels: assumption_bound_labels(
                    db,
                    bound_owner,
                    goal,
                    solve_cx.assumptions(),
                ),
            }),
            ImplementorOrigin::VirtualContract(_)
            | ImplementorOrigin::Callable
            | ImplementorOrigin::Structural => Err(HookEvalError::Located {
                message: format!(
                    "generation needs a concrete `{protocol_desc}` implementation it can run here, but `{}` resolved to a non-executable provider origin",
                    provider_ty.pretty_print(db)
                ),
                primary_range: primary_range(),
                secondary_labels: Vec::new(),
            }),
        },
        DetailedImplSelection::PendingDependency(reason) => {
            Err(HookEvalError::PendingDependency(reason.message().into()))
        }
        DetailedImplSelection::Ambiguous => Err(HookEvalError::Located {
            message: format!(
                "ambiguous `{protocol_desc}` provider `{}`",
                provider_ty.pretty_print(db)
            ),
            primary_range: primary_range(),
            secondary_labels: Vec::new(),
        }),
        DetailedImplSelection::Incomplete(completion) => Err(HookEvalError::Located {
            message: format!(
                "could not finish resolving `{protocol_desc}` provider `{}` (solver stopped: {completion:?})",
                provider_ty.pretty_print(db)
            ),
            primary_range: primary_range(),
            secondary_labels: Vec::new(),
        }),
        DetailedImplSelection::MappingFailed(_) => Err(HookEvalError::Located {
            message: format!(
                "could not map generic arguments for `{protocol_desc}` provider `{}`",
                provider_ty.pretty_print(db)
            ),
            primary_range: primary_range(),
            secondary_labels: Vec::new(),
        }),
        DetailedImplSelection::NotFound => Err(HookEvalError::Located {
            message: format!(
                "`{}` does not implement `{protocol_desc}`",
                provider_ty.pretty_print(db)
            ),
            primary_range: primary_range(),
            secondary_labels: Vec::new(),
        }),
    };
    (res, fallbacks)
}

fn checked_provider_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: crate::hir_def::TypeId<'db>,
    scope: ScopeId<'db>,
    span: crate::span::types::LazyTySpan<'db>,
    assumptions: crate::analysis::ty::trait_resolution::PredicateListId<'db>,
) -> (
    Result<TyId<'db>, HookEvalError<'db>>,
    crate::core::generation::MethodFallbackEvidence<'db>,
) {
    use crate::analysis::ty::{
        const_ty::ConstBodyLowering, ty_error, ty_lower::lower_hir_ty_with_evidence,
    };
    let (lowered, obs) = lower_hir_ty_with_evidence(db, ty, scope, assumptions);
    let fallbacks = obs.method_fallbacks;
    if lowered.has_pending(db) {
        if let Some(crate::analysis::ty::ty_def::InvalidCause::PendingDependency(_, Some(m))) =
            lowered.invalid_cause(db)
            && let Some(name) = m.name(db).to_opt()
        {
            return (
                Err(HookEvalError::PendingDependency(format!(
                    "provider depends on pending generated module `{}`",
                    name.data(db)
                ))),
                fallbacks,
            );
        }
        return (Err(HookEvalError::pending_dependency()), fallbacks);
    }
    let errors =
        ty_error::check_written_ty(db, scope, ty, span, assumptions, ConstBodyLowering::Eager);
    if ty_error::has_non_visibility_written_ty_error(&errors) {
        return (Err("invalid generation provider type".into()), fallbacks);
    }
    if !errors.is_empty() {
        return (
            Err("generation provider type is not visible from this scope".into()),
            fallbacks,
        );
    }
    (Ok(lowered), fallbacks)
}

/// Resolves the `core::derive::Derive<trait Tr>` provider for an authored
/// `impl ... with (Provider)` request.
pub fn resolve_derive_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> Result<ResolvedDeriveProvider<'db>, HookEvalError<'db>> {
    resolve_derive_provider_with_observations(db, impl_trait).0
}

pub(crate) fn resolve_derive_provider_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    impl_trait: crate::hir_def::ImplTrait<'db>,
) -> (
    Result<ResolvedDeriveProvider<'db>, HookEvalError<'db>>,
    crate::core::generation::MethodFallbackEvidence<'db>,
) {
    use crate::analysis::ty::{
        trait_def::TraitInstId,
        trait_lower::lower_trait_ref_with_observations,
        trait_resolution::TraitSolveCx,
        ty_def::{FamilyCon, TyBase, TyData, TyId},
    };

    let mut fallbacks = crate::core::generation::MethodFallbackEvidence::EMPTY;
    let Some(provider_hir_ty) = impl_trait.derive_provider(db) else {
        return (
            Err("`impl` does not have a `with (Provider)` derive clause".into()),
            fallbacks,
        );
    };
    let scope = impl_trait.scope();
    let param_owner = crate::hir_def::GenericParamOwner::ImplTrait(impl_trait);
    fallbacks = fallbacks.union(
        db,
        crate::analysis::ty::trait_resolution::constraint::decl_bounds_observations(
            db,
            param_owner,
        )
        .method_fallbacks,
    );
    let header_params = crate::analysis::ty::ty_lower::collect_generic_params(db, param_owner)
        .params(db)
        .to_vec();
    let assumptions =
        *crate::analysis::ty::trait_resolution::constraint::collect_constraints(db, param_owner)
            .skip_binder();

    if crate::analysis::ty::trait_resolution::constraint::decl_bounds_pending(db, param_owner)
        .is_some()
    {
        return (Err(HookEvalError::pending_dependency()), fallbacks);
    }
    let (provider_ty_res, ty_fallbacks) = checked_provider_ty(
        db,
        provider_hir_ty,
        scope,
        impl_trait.span().derive_provider().provider(),
        assumptions,
    );
    fallbacks = fallbacks.union(db, ty_fallbacks);
    let provider_ty = match provider_ty_res {
        Ok(ty) => ty,
        Err(err) => return (Err(err), fallbacks),
    };
    if provider_ty.has_invalid(db) {
        return (
            Err("could not resolve derive provider type".into()),
            fallbacks,
        );
    }
    let subject_ty = impl_trait.ty(db);
    if subject_ty.has_pending(db) {
        return (Err(HookEvalError::pending_dependency()), fallbacks);
    }
    if subject_ty.has_invalid(db) {
        return (
            Err("could not resolve derived `impl` target type".into()),
            fallbacks,
        );
    }
    let Some(hir_trait_ref) = impl_trait.hir_trait_ref(db).to_opt() else {
        return (
            Err("derived `impl` is missing a trait reference".into()),
            fallbacks,
        );
    };
    let (trait_res, tr_obs) =
        lower_trait_ref_with_observations(db, subject_ty, hir_trait_ref, scope, assumptions, None);
    fallbacks = fallbacks.union(db, tr_obs.method_fallbacks);
    let trait_inst = match trait_res {
        Ok(inst) => inst,
        Err(err) => {
            return (
                Err(if err.is_pending() {
                    HookEvalError::pending_dependency()
                } else {
                    "could not resolve derived `impl` trait reference".into()
                }),
                fallbacks,
            );
        }
    };
    if crate::analysis::ty::visitor::collect_flags(db, trait_inst)
        .contains(crate::analysis::ty::ty_def::TyFlags::HAS_PENDING)
    {
        return (Err(HookEvalError::pending_dependency()), fallbacks);
    }
    let target_trait = trait_inst.def(db);
    let extra_args = &trait_inst.args(db)[1..];
    let family_head = TyId::new(
        db,
        TyData::TyBase(TyBase::TraitFamily(FamilyCon::form(
            db,
            target_trait,
            extra_args.len(),
            Vec::new(),
        ))),
    );
    let family_ty = TyId::foldl(db, family_head, extra_args);

    let Some(derive_trait) = find_core_derive_trait(db, scope) else {
        return (
            Err("`core::derive::Derive` trait not found".into()),
            fallbacks,
        );
    };

    let goal = TraitInstId::new(
        db,
        derive_trait,
        vec![provider_ty, family_ty],
        common::indexmap::IndexMap::new(),
        crate::hir_def::ModeMarker::None,
    );
    let solve_cx = TraitSolveCx::new(db, scope).with_assumptions(assumptions);
    let protocol_desc = format!(
        "Derive<trait {}>",
        target_trait
            .name(db)
            .to_opt()
            .map(|n| n.data(db).as_str())
            .unwrap_or("<trait>")
    );
    let (provider_res, resolve_fallbacks) = resolve_executable_provider(
        db,
        solve_cx,
        goal,
        provider_ty,
        &protocol_desc,
        || derive_provider_clause_range(db, impl_trait),
        Some(param_owner),
    );
    fallbacks = fallbacks.union(db, resolve_fallbacks);
    let (provider_impl, provider_instance) = match provider_res {
        Ok(tuple) => tuple,
        Err(err) => return (Err(err), fallbacks),
    };
    let trait_args = vec![provider_ty, family_ty];
    (
        Ok(ResolvedDeriveProvider {
            derive_trait,
            provider_impl,
            provider_instance,
            trait_args,
            header_params,
            subject_ty,
            request_scope: scope,
            target_ingot: impl_trait.top_mod(db).ingot(db),
        }),
        fallbacks,
    )
}

/// Resolves `core::meta::Generate` directly from the builtin `core` ingot.
pub fn find_core_generate_trait<'db>(
    db: &'db dyn HirAnalysisDb,
) -> Option<crate::hir_def::Trait<'db>> {
    let core_url = url::Url::parse(common::stdlib::BUILTIN_CORE_BASE_URL).ok()?;
    let core_ingot = db.workspace().containing_ingot(db, core_url)?;
    find_core_trait_in_ingot(db, core_ingot, "meta", "Generate")
}

/// Resolves the `core::meta::Generate` provider for an authored
/// `[pub] mod name with (Provider)` request.
pub fn resolve_module_provider<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: crate::hir_def::Mod<'db>,
) -> Result<ResolvedModuleProvider<'db>, HookEvalError<'db>> {
    resolve_module_provider_with_observations(db, mod_).0
}

pub(crate) fn resolve_module_provider_with_observations<'db>(
    db: &'db dyn HirAnalysisDb,
    mod_: crate::hir_def::Mod<'db>,
) -> (
    Result<ResolvedModuleProvider<'db>, HookEvalError<'db>>,
    crate::core::generation::MethodFallbackEvidence<'db>,
) {
    use crate::analysis::ty::{
        trait_def::TraitInstId,
        trait_resolution::{PredicateListId, TraitSolveCx},
    };

    let mut fallbacks = crate::core::generation::MethodFallbackEvidence::EMPTY;
    let Some(provider_hir_ty) = mod_.generate_provider_ty(db) else {
        return (
            Err("`mod` does not have a `with (Provider)` generation clause".into()),
            fallbacks,
        );
    };
    let parent_scope = mod_.scope().parent(db).unwrap_or_else(|| mod_.scope());
    let assumptions = PredicateListId::empty_list(db);
    let (provider_ty_res, ty_fallbacks) = checked_provider_ty(
        db,
        provider_hir_ty,
        parent_scope,
        mod_.span().generate_provider().provider(),
        assumptions,
    );
    fallbacks = fallbacks.union(db, ty_fallbacks);
    let provider_ty = match provider_ty_res {
        Ok(ty) => ty,
        Err(err) => return (Err(err), fallbacks),
    };
    if provider_ty.has_invalid(db) {
        return (
            Err("could not resolve module generator provider type".into()),
            fallbacks,
        );
    }
    let Some(generate_trait) = find_core_trait_in_scope(db, parent_scope, "meta", "Generate")
    else {
        return (
            Err("`core::meta::Generate` trait not found".into()),
            fallbacks,
        );
    };
    let goal = TraitInstId::new(
        db,
        generate_trait,
        vec![provider_ty],
        common::indexmap::IndexMap::new(),
        crate::hir_def::ModeMarker::None,
    );
    let solve_cx = TraitSolveCx::new(db, parent_scope).with_assumptions(assumptions);
    let (provider_res, resolve_fallbacks) = resolve_executable_provider(
        db,
        solve_cx,
        goal,
        provider_ty,
        "Generate",
        || module_provider_clause_range(db, mod_),
        None,
    );
    fallbacks = fallbacks.union(db, resolve_fallbacks);
    let (provider_impl, provider_instance) = match provider_res {
        Ok(tuple) => tuple,
        Err(err) => return (Err(err), fallbacks),
    };
    (
        Ok(ResolvedModuleProvider {
            generate_trait,
            provider_impl,
            provider_instance,
            request_scope: parent_scope,
            target_ingot: mod_.top_mod(db).ingot(db),
        }),
        fallbacks,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::hash_map::DefaultHasher;
    use std::hash::{Hash, Hasher};

    #[test]
    fn freeze_rejects_implicit_view_erasure() {
        let db = crate::test_db::HirAnalysisTestDb::default();
        let view = TyId::view_of(&db, TyId::u8(&db));
        assert!(freeze_ty(&db, view, &[]).is_err());
    }

    #[test]
    fn freeze_limits_repeated_type_expansion_across_fragments() {
        let db = crate::test_db::HirAnalysisTestDb::default();
        let mut ty = TyId::u8(&db);
        for _ in 0..11 {
            ty = TyId::tuple_with_elems(&db, &[ty, ty]);
        }
        let expr = ItemCode::leaf(
            CodeKind::Expr,
            CodeData::Construct {
                arg: None,
                ty,
                inits: Box::new([]),
            },
        );
        assert!(freeze_item_code(&db, &expr, &[]).is_ok());
        let mut list = ItemCode::leaf(CodeKind::Init, CodeData::InitElem(expr));
        for _ in 0..5 {
            let cost = list.node_count() * 2 + 1;
            list = ItemCode::with_metadata(
                CodeKind::Init,
                CodeData::Append(list.clone(), list),
                cost,
                Box::new([]),
            );
        }
        assert!(
            matches!(freeze_item_code(&db, &list, &[]), Err(msg) if msg.contains("limit exceeded"))
        );
    }

    #[test]
    fn freeze_limits_nested_fragments_before_recursing() {
        let db = crate::test_db::HirAnalysisTestDb::default();
        let mut code = ItemCode::empty(CodeKind::Expr);
        for i in 0..96 {
            code = ItemCode::with_metadata(
                CodeKind::Expr,
                CodeData::ClosedScope {
                    id: i,
                    kind: ScopedBindingKind::Local,
                    inner: code,
                },
                i as usize + 2,
                Box::new([]),
            );
        }
        assert!(freeze_item_code(&db, &code, &[]).is_err());
    }

    #[test]
    fn deep_append_chain_drop_eq_hash_and_collect_init_elems_are_iterative() {
        // 10_000-deep left-skewed Append chain would overflow the default stack if recursive.
        let mut chain = ItemCode::empty(CodeKind::Init);
        for i in 0..10_000usize {
            let expr = ItemCode::leaf(CodeKind::Expr, CodeData::StringLiteral(i.to_string()));
            let elem =
                ItemCode::with_metadata(CodeKind::Init, CodeData::InitElem(expr), 2, Box::new([]));
            chain = if matches!(chain.data(), CodeData::Empty) {
                elem
            } else {
                let count = chain.node_count() + elem.node_count() + 1;
                ItemCode::with_metadata(
                    CodeKind::Init,
                    CodeData::Append(chain, elem),
                    count,
                    Box::new([]),
                )
            };
        }

        let clone = chain.clone();
        assert_eq!(chain, clone);

        let mut h1 = DefaultHasher::new();
        let mut h2 = DefaultHasher::new();
        chain.hash(&mut h1);
        clone.hash(&mut h2);
        assert_eq!(h1.finish(), h2.finish());

        let dbg = format!("{chain:?}");
        assert!(dbg.contains("ItemCode"));

        let elems = chain.collect_init_elems().expect("valid init chain");
        assert_eq!(elems.len(), 10_000);
        drop(clone);
        drop(chain);
    }

    #[test]
    fn open_scope_metadata_merges_and_removes_cleanly() {
        let merged = merge_open_scopes(&[&[3, 1], &[2, 3, 5]]);
        assert_eq!(&*merged, &[1, 2, 3, 5]);
        let after = remove_open_scope(&merged, 3);
        assert_eq!(&*after, &[1, 2, 5]);
        let unchanged = remove_open_scope(&after, 99);
        assert_eq!(&*unchanged, &[1, 2, 5]);
    }

    #[test]
    fn typed_exhaustion_causes_distinguish_metrics_under_injected_budgets() {
        use crate::analysis::semantic::SemOrigin;
        use crate::analysis::semantic::ctfe::{
            ExhaustionMetric, ExhaustionPhase, GenerationBudgets, with_generation_budgets,
            with_generation_metrics,
        };

        let db = crate::test_db::HirAnalysisTestDb::default();
        // CodeDepth
        let mut deep = ItemCode::empty(CodeKind::Expr);
        for i in 0..5 {
            deep = ItemCode::with_metadata(
                CodeKind::Expr,
                CodeData::ClosedScope {
                    id: i,
                    kind: ScopedBindingKind::Local,
                    inner: deep,
                },
                i as usize + 2,
                Box::new([]),
            );
        }
        let (depth_res, depth_metrics) = with_generation_metrics(|| {
            with_generation_budgets(
                GenerationBudgets {
                    max_code_depth: 3,
                    ..GenerationBudgets::default()
                },
                || {
                    check_code_tree(
                        &db,
                        &deep,
                        None,
                        SemOrigin::Synthetic,
                        ExhaustionPhase::CodeCheck,
                    )
                },
            )
        });
        assert!(depth_metrics.code_checks >= 1 && depth_metrics.max_code_depth_seen == 4);
        match depth_res {
            Err(CodeTreeError::Limit(cause)) => {
                assert_eq!(cause.phase, ExhaustionPhase::CodeCheck);
                assert_eq!(cause.metric, ExhaustionMetric::CodeDepth);
                assert_eq!((cause.used, cause.allowed), (4, 3));
                let msg = cause.format_message();
                assert!(msg.contains("quotation expansion limit exceeded"), "{msg}");
                assert!(!msg.contains("step limit"), "{msg}");
            }
            _ => panic!("expected CodeDepth exhaustion"),
        }

        // CodeNodes
        let node_res = with_generation_budgets(
            GenerationBudgets {
                max_code_nodes: 2,
                ..GenerationBudgets::default()
            },
            || {
                check_code_tree(
                    &db,
                    &deep,
                    None,
                    SemOrigin::Synthetic,
                    ExhaustionPhase::ScopeClosure,
                )
            },
        );
        match node_res {
            Err(CodeTreeError::Limit(cause)) => {
                assert_eq!(cause.phase, ExhaustionPhase::ScopeClosure);
                assert_eq!(cause.metric, ExhaustionMetric::CodeNodes);
                assert_eq!(cause.allowed, 2);
                assert!(cause.used > 2);
            }
            _ => panic!("expected CodeNodes exhaustion"),
        }

        // ExpandedNodes (small reported node_count, larger expanded walk)
        let leaf = ItemCode::leaf(CodeKind::Expr, CodeData::StringLiteral("x".into()));
        let pair = ItemCode::with_metadata(
            CodeKind::Expr,
            CodeData::Append(leaf.clone(), leaf),
            1,
            Box::new([]),
        );
        let expanded_res = with_generation_budgets(
            GenerationBudgets {
                max_code_nodes: 2,
                ..GenerationBudgets::default()
            },
            || {
                check_code_tree(
                    &db,
                    &pair,
                    None,
                    SemOrigin::Synthetic,
                    ExhaustionPhase::CodeCheck,
                )
            },
        );
        match expanded_res {
            Err(CodeTreeError::Limit(cause)) => {
                assert_eq!(cause.metric, ExhaustionMetric::ExpandedNodes);
                assert_eq!((cause.used, cause.allowed), (3, 2));
            }
            _ => panic!("expected ExpandedNodes exhaustion"),
        }

        // TypeDepth
        let mut ty = TyId::u8(&db);
        for _ in 0..4 {
            ty = TyId::tuple_with_elems(&db, &[ty, ty]);
        }
        let (ty_res, ty_metrics) = with_generation_metrics(|| {
            with_generation_budgets(
                GenerationBudgets {
                    max_type_depth: 2,
                    ..GenerationBudgets::default()
                },
                || freeze_ty(&db, ty, &[]),
            )
        });
        assert!(ty_metrics.type_nodes_visited > 0 && ty_metrics.max_type_depth_seen == 3);
        let ty_msg = ty_res.expect_err("expected TypeDepth exhaustion");
        assert!(
            ty_msg.contains("frozen type expansion limit exceeded"),
            "{ty_msg}"
        );
        assert!(
            ty_msg.contains("metric: type depth, used 3, allowed 2"),
            "{ty_msg}"
        );
        assert!(!ty_msg.contains("step limit"), "{ty_msg}");

        // Metrics do not perturb FrozenCode equality or hashing.
        let simple = ItemCode::leaf(CodeKind::Expr, CodeData::StringLiteral("ok".into()));
        let f1 = freeze_item_code(&db, &simple, &[]).expect("freeze without metrics");
        let (f2, metrics) = with_generation_metrics(|| freeze_item_code(&db, &simple, &[]));
        let f2 = f2.expect("freeze with metrics");
        assert!(metrics.code_checks >= 1);
        assert_eq!(f1, f2);
        let mut h1 = DefaultHasher::new();
        let mut h2 = DefaultHasher::new();
        f1.hash(&mut h1);
        f2.hash(&mut h2);
        assert_eq!(h1.finish(), h2.finish());
    }
}
