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
pub const MAX_CODE_NODES: usize = 65_536;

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

/// Kind of lexically closed compile-time binding scope.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ScopedBindingKind {
    Receiver,
    Local,
    TypePat,
    VariantPat,
}

/// Binding mode for pattern-scope field destructuring (`with_type_pat` / `with_variant_pat`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum PatBindMode {
    /// Borrow fields by `ref`.
    Ref,
    /// Move fields by value (owning destructuring).
    Own,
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
    pub name: Option<String>,
    pub ty: TyId<'db>,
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
    },
    StringLiteral(String),
    Construct {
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
                    CodeData::Construct { ty: t1, inits: in1 },
                    CodeData::Construct { ty: t2, inits: in2 },
                ) => {
                    if t1 != t2 || in1.len() != in2.len() {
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
                    },
                    CodeData::Quote {
                        body: b2,
                        expr: e2,
                        holes: h2,
                    },
                ) => {
                    if b1 != b2 || e1 != e2 || h1 != h2 {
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
                        variant_index: v1,
                    },
                    CodeData::PatScope {
                        id: i2,
                        kind: k2,
                        bind_mode: m2,
                        target_ty: t2,
                        variant_index: v2,
                    },
                ) => {
                    if i1 != i2 || k1 != k2 || m1 != m2 || t1 != t2 || v1 != v2 {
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
                CodeData::Construct { ty, inits } => {
                    ty.hash(state);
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
                CodeData::Quote { body, expr, holes } => {
                    body.hash(state);
                    expr.hash(state);
                    holes.hash(state);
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
                    variant_index,
                } => {
                    id.hash(state);
                    kind.hash(state);
                    bind_mode.hash(state);
                    target_ty.hash(state);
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

    /// Flattens a `Code<Init>` fragment (built from `empty`, `push_init`, and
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
/// stopping early once `total > MAX_CODE_NODES`.
pub fn sem_const_code_node_count<'db>(db: &'db dyn HirAnalysisDb, val: SemConstId<'db>) -> usize {
    let mut total = 0usize;
    let mut stack = vec![val];
    while let Some(cur) = stack.pop() {
        match cur.value(db) {
            SemConstValue::Meta {
                value: MetaValue::Code(code),
                ..
            } => {
                total = total.saturating_add(code.node_count());
                if total > MAX_CODE_NODES {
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
    Ident(IdentHandle),
    Code(ItemCode<'db>),
}

impl<'db> MetaValue<'db> {
    pub fn has_unclosed_scopes(&self) -> bool {
        match self {
            Self::Code(code) => code.has_unclosed_scopes(),
            Self::Field(_) | Self::Variant(_) | Self::Ident(_) => false,
        }
    }

    pub fn semantic_eq(&self, db: &'db dyn HirAnalysisDb, other: &Self) -> bool {
        use crate::analysis::semantic::consts::const_identity_ty;
        match (self, other) {
            (Self::Ident(a), Self::Ident(b)) => a.text == b.text,
            (Self::Variant(a), Self::Variant(b)) => {
                a.index == b.index
                    && const_identity_ty(db, a.enum_ty) == const_identity_ty(db, b.enum_ty)
            }
            (Self::Field(a), Self::Field(b)) => {
                a.index == b.index
                    && a.name == b.name
                    && const_identity_ty(db, a.ty) == const_identity_ty(db, b.ty)
                    && match (&a.owner, &b.owner) {
                        (FieldOwner::Struct(ta), FieldOwner::Struct(tb))
                        | (FieldOwner::Tuple(ta), FieldOwner::Tuple(tb)) => {
                            const_identity_ty(db, *ta) == const_identity_ty(db, *tb)
                        }
                        (FieldOwner::Variant(va), FieldOwner::Variant(vb)) => {
                            va.index == vb.index
                                && const_identity_ty(db, va.enum_ty)
                                    == const_identity_ty(db, vb.enum_ty)
                        }
                        _ => false,
                    }
            }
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

/// A single splice hole discovered inside an `ast::QuoteExpr`.
#[derive(Clone, Debug)]
pub struct QuoteHoleNode {
    pub expr: ast::Expr,
    pub is_spread: bool,
    pub expected_spread_kind: Option<CodeKind>,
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
                let expected = spread_expected_code_kind(&node);
                if let Some(hole) = ast::QuoteHoleExpr::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        is_spread,
                        expected_spread_kind: is_spread.then_some(expected),
                        syntax_kind: SyntaxKind::QuoteHoleExpr,
                    });
                }
            }
            SyntaxKind::QuoteHoleType => {
                let expected = spread_expected_code_kind(&node);
                if let Some(hole) = ast::QuoteHoleType::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        is_spread,
                        expected_spread_kind: is_spread.then_some(expected),
                        syntax_kind: SyntaxKind::QuoteHoleType,
                    });
                }
            }
            SyntaxKind::QuoteHoleArm => {
                if let Some(hole) = ast::QuoteHoleArm::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        is_spread,
                        expected_spread_kind: is_spread.then_some(CodeKind::Arm),
                        syntax_kind: SyntaxKind::QuoteHoleArm,
                    });
                }
            }
            SyntaxKind::QuoteHolePat => {
                if let Some(hole) = ast::QuoteHolePat::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    holes.push(QuoteHoleNode {
                        expr,
                        is_spread: false,
                        expected_spread_kind: None,
                        syntax_kind: SyntaxKind::QuoteHolePat,
                    });
                }
            }
            SyntaxKind::QuoteHole => {
                let expected = spread_expected_code_kind(&node);
                if let Some(hole) = ast::QuoteHole::cast(node)
                    && let Some(expr) = hole.expr()
                {
                    let is_spread = hole.is_spread();
                    holes.push(QuoteHoleNode {
                        expr,
                        is_spread,
                        expected_spread_kind: is_spread.then_some(expected),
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

/// Returns the candidate [`CodeKind`]s allowed for `quote` based on its parsed
/// body syntax. The first entry is the default when no expected type guides it.
pub fn quote_syntax_kinds(quote: &ast::QuoteExpr) -> &'static [CodeKind] {
    if quote.is_type_quote() || quote.type_list().is_some() {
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
    // Unmarked `{ ... }` block: expression by default, or pattern/item if guided
    // by expected type.
    &[CodeKind::Expr, CodeKind::Pat, CodeKind::Item]
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::hash_map::DefaultHasher;
    use std::hash::{Hash, Hasher};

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
}
