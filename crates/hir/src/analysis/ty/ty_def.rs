//! This module contains the type definitions for the Fe type system.

use crate::{
    hir_def::{
        Body, Enum, ExprId, GenericParamOwner, IdentId, ItemKind, ModeMarker, PathId, Struct,
        Trait, TypeAlias as HirTypeAlias, VariantKind,
        prim_ty::{IntTy as HirIntTy, PrimTy as HirPrimTy, UintTy as HirUintTy},
        scope_graph::ScopeId,
    },
    span::DynLazySpan,
};
use bitflags::bitflags;
use common::{
    compilation::Target,
    indexmap::{IndexMap, IndexSet},
    ingot::{Ingot, IngotKind},
};
use num_bigint::{BigInt, BigUint};
use num_traits::ToPrimitive;
use ruint::aliases::U256;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;
use smallvec::SmallVec;
use std::sync::Arc;

use super::{
    adt_def::{AdtDef, Pin, instantiate_adt_field_shape},
    binder::Binder,
    const_ty::{
        ConstCaptureEnv, ConstTyData, ConstTyId, LoweringContext, TypePrintMode,
        UnevaluatedConstPolicy, const_ty_from_sem_const, demand_concrete_array_length,
    },
    diagnostics::TyDiagCollection,
    effects::{place_effect_provider_param_index_map, rows::RowComponent},
    fold::{TyFoldable, TyFolder},
    normalize::normalize_ty,
    shape::Shape,
    trait_def::{AssocBinding, TraitInstId, TraitRefId},
    trait_lower::{TraitArgError, complete_trait_args},
    trait_resolution::PredicateListId,
    ty_lower::{CompleteSubst, collect_generic_params},
    unify::{InferenceKey, UnificationTable},
    visitor::{TyVisitable, TyVisitor, walk_const_ty, walk_ty},
};
use crate::analysis::{
    HirAnalysisDb,
    name_resolution::PathRes,
    semantic::{SemanticDiagnosticId, int_const},
    ty::{adt_def::AdtRef, provider::AddressSpace, ty_error::emit_invalid_ty_error},
};
use crate::hir_def::CallableDef;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub(crate) struct TyPrintOptions<'db> {
    pub qualify_assoc_tys: bool,
    pub scope: Option<ScopeId<'db>>,
}

pub(crate) fn item_display_name<'db>(
    db: &'db dyn HirAnalysisDb,
    item_scope: ScopeId<'db>,
    short_name: IdentId<'db>,
    opts: TyPrintOptions<'db>,
) -> String {
    use crate::analysis::name_resolution::{
        EarlyNameQueryId, NameDomain, NameResKind, QueryDirective, resolve_query,
    };
    let Some(caller_scope) = opts.scope else {
        return short_name.data(db).to_string();
    };
    let query = EarlyNameQueryId::new(db, short_name, caller_scope, QueryDirective::new());
    if let Ok(res) = resolve_query(db, query).pick(NameDomain::from_scope(db, item_scope))
        && res.kind == NameResKind::Scope(item_scope)
        && res.is_visible(db, caller_scope)
    {
        return short_name.data(db).to_string();
    }
    if matches!(
        item_scope.parent(db),
        Some(ScopeId::Item(ItemKind::Impl(_) | ItemKind::ImplTrait(_)))
    ) {
        return callable_display_name(db, item_scope, short_name, &[], opts).0;
    }
    let Some(full) = item_scope.pretty_path(db) else {
        return short_name.data(db).to_string();
    };
    let item_ingot = item_scope.ingot(db);
    let caller_ingot = caller_scope.ingot(db);
    if item_ingot != caller_ingot {
        if let Some(ingot_name) = foreign_ingot_name(db, item_ingot, caller_scope) {
            return qualify_foreign_path(&full, &ingot_name);
        }
        return full;
    }
    if item_scope.top_mod(db) == caller_scope.top_mod(db) {
        let top_mod = caller_scope.top_mod(db);
        let prefix = format!("{}::", top_mod.name(db).data(db));
        if let Some(rel) = full.strip_prefix(&prefix)
            && rel.contains("::")
            && let Some(top_child) = direct_child_under(db, item_scope, top_mod.scope())
            && let Some(child_name) = top_child.name(db)
        {
            let child_query =
                EarlyNameQueryId::new(db, child_name, caller_scope, QueryDirective::new());
            if let Ok(res) =
                resolve_query(db, child_query).pick(NameDomain::from_scope(db, top_child))
                && res.kind == NameResKind::Scope(top_child)
                && res.is_visible(db, caller_scope)
            {
                return rel.to_string();
            }
        }
    }
    if let Some(rest) = full.strip_prefix("lib::") {
        format!("ingot::{rest}")
    } else {
        full
    }
}

pub(crate) fn callable_display_name<'db>(
    db: &'db dyn HirAnalysisDb,
    item_scope: ScopeId<'db>,
    short_name: IdentId<'db>,
    generic_args: &[TyId<'db>],
    opts: TyPrintOptions<'db>,
) -> (String, usize) {
    if opts.scope.is_none() {
        return (short_name.data(db).to_string(), 0);
    }
    let Some(parent) = item_scope.parent(db) else {
        return (item_display_name(db, item_scope, short_name, opts), 0);
    };
    let (owner, impl_ty, trait_inst): (
        GenericParamOwner<'db>,
        TyId<'db>,
        Option<TraitInstId<'db>>,
    ) = match parent {
        ScopeId::Item(ItemKind::Impl(impl_)) => (impl_.into(), impl_.ty(db), None),
        ScopeId::Item(ItemKind::ImplTrait(impl_trait)) => (
            impl_trait.into(),
            impl_trait.ty(db),
            impl_trait.trait_inst(db),
        ),
        _ => return (item_display_name(db, item_scope, short_name, opts), 0),
    };
    let owner_len = collect_generic_params(db, owner).params(db).len();
    let (self_ty, trait_inst, consumed) = if generic_args.len() >= owner_len
        && let Ok(subst) = CompleteSubst::for_owner(db, owner, generic_args[..owner_len].to_vec())
    {
        let inst_ty = Binder::bind(owner, impl_ty)
            .instantiate_subst(db, &subst)
            .unwrap_or(impl_ty);
        let inst_trait = trait_inst.map(|ti| {
            Binder::bind(owner, ti)
                .instantiate_subst(db, &subst)
                .unwrap_or(ti)
        });
        (inst_ty, inst_trait, owner_len)
    } else {
        (impl_ty, trait_inst, 0)
    };
    let self_str = self_ty.pretty_print_with_opts(db, opts);
    let short = short_name.data(db);
    let qualified = match trait_inst {
        Some(ti) => format!(
            "<{self_str} as {}>::{short}",
            ti.pretty_print_with_opts(db, false, opts)
        ),
        None => format!("{self_str}::{short}"),
    };
    (qualified, consumed)
}

fn direct_child_under<'db>(
    db: &'db dyn HirAnalysisDb,
    mut scope: ScopeId<'db>,
    ancestor: ScopeId<'db>,
) -> Option<ScopeId<'db>> {
    while let Some(parent) = scope.parent(db) {
        if parent == ancestor {
            return Some(scope);
        }
        scope = parent;
    }
    None
}

fn foreign_ingot_name<'db>(
    db: &'db dyn HirAnalysisDb,
    item_ingot: Ingot<'db>,
    caller_scope: ScopeId<'db>,
) -> Option<String> {
    let mut direct: Vec<(String, Ingot<'db>)> = caller_scope
        .top_mod(db)
        .ingot_view(db)
        .resolved_external_ingots_at(db)
        .iter()
        .map(|(alias, dep)| (alias.data(db).to_string(), dep.ingot(db)))
        .collect();
    direct.sort_by(|(a_alias, a_ingot), (b_alias, b_ingot)| {
        a_alias
            .cmp(b_alias)
            .then_with(|| a_ingot.base(db).as_str().cmp(b_ingot.base(db).as_str()))
    });
    if let Some((alias, _)) = direct.iter().find(|(_, dep)| *dep == item_ingot) {
        let count = direct.iter().filter(|(a, _)| a == alias).count();
        return Some(if count == 1 {
            alias.clone()
        } else {
            disambiguated_ingot_label(db, Some(alias), item_ingot)
        });
    }
    if common::stdlib::is_embedded_builtin(item_ingot.base(db)) {
        match item_ingot.kind(db) {
            IngotKind::Core => return Some("core".to_string()),
            IngotKind::Std => return Some("std".to_string()),
            _ => {}
        }
    }
    let mut visited = FxHashSet::default();
    visited.insert(caller_scope.ingot(db));
    let mut queue = std::collections::VecDeque::new();
    for (alias, dep) in &direct {
        if visited.insert(*dep) {
            let count = direct.iter().filter(|(a, _)| a == alias).count();
            let edge = if count == 1 {
                alias.clone()
            } else {
                disambiguated_ingot_label(db, Some(alias), *dep)
            };
            queue.push_back((*dep, vec![edge]));
        }
    }
    while let Some((cur, chain)) = queue.pop_front() {
        let mut deps: Vec<(String, Ingot<'db>)> = cur
            .dependencies(db)
            .iter()
            .filter_map(|(alias, url)| {
                db.workspace()
                    .containing_ingot(db, url.clone())
                    .map(|dep| (alias.to_string(), dep))
            })
            .collect();
        deps.sort_by(|(a_alias, a_ingot), (b_alias, b_ingot)| {
            a_alias
                .cmp(b_alias)
                .then_with(|| a_ingot.base(db).as_str().cmp(b_ingot.base(db).as_str()))
        });
        for (alias, dep) in &deps {
            let count = deps.iter().filter(|(a, _)| a == alias).count();
            let edge = if count == 1 {
                alias.clone()
            } else {
                disambiguated_ingot_label(db, Some(alias), *dep)
            };
            if *dep == item_ingot {
                let mut full_chain = chain.clone();
                full_chain.push(edge);
                return Some(full_chain.join("->"));
            }
            if visited.insert(*dep) {
                let mut next_chain = chain.clone();
                next_chain.push(edge);
                queue.push_back((*dep, next_chain));
            }
        }
    }
    let meta_name = item_ingot
        .config(db)
        .as_ref()
        .and_then(|c| c.metadata.name.as_ref())
        .map(ToString::to_string);
    Some(disambiguated_ingot_label(
        db,
        meta_name.as_deref(),
        item_ingot,
    ))
}

fn disambiguated_ingot_label<'db>(
    db: &'db dyn HirAnalysisDb,
    name: Option<&str>,
    ingot: Ingot<'db>,
) -> String {
    let base = ingot.base(db).as_str().trim_end_matches('/');
    let version = ingot
        .config(db)
        .as_ref()
        .and_then(|c| c.metadata.version.as_ref())
        .map(ToString::to_string);
    match (name, version) {
        (Some(n), Some(v)) => format!("{n}@{v} ({base})"),
        (Some(n), None) => format!("{n} ({base})"),
        (None, Some(v)) => format!("{base}@{v}"),
        (None, None) => base.to_string(),
    }
}

fn qualify_foreign_path(full: &str, ingot_name: &str) -> String {
    if full == "lib" {
        ingot_name.to_string()
    } else if let Some(rest) = full.strip_prefix("lib::") {
        format!("{ingot_name}::{rest}")
    } else if full == ingot_name || full.starts_with(&format!("{ingot_name}::")) {
        full.to_string()
    } else {
        format!("{ingot_name}::{full}")
    }
}

/// Status of a generic argument check before it is embedded in a type.
pub(crate) enum ArgumentFailure<'db> {
    Local(InvalidCause<'db>),
    Forwarded(InvalidCause<'db>),
    Unavailable(InvalidCause<'db>),
}

impl<'db> ArgumentFailure<'db> {
    fn invalid_expectation(db: &'db dyn HirAnalysisDb, expected: TyId<'db>) -> Self {
        match super::visitor::pending_reason(db, expected) {
            Some(reason) => Self::Forwarded(InvalidCause::PendingDependency(reason, None)),
            None => Self::Unavailable(InvalidCause::Other),
        }
    }

    pub(crate) fn origin(&self) -> ArgumentFailureOrigin {
        match self {
            Self::Local(_) => ArgumentFailureOrigin::Application,
            Self::Forwarded(_) => ArgumentFailureOrigin::Input,
            Self::Unavailable(_) => ArgumentFailureOrigin::Unavailable,
        }
    }

    pub(crate) fn into_cause(self) -> InvalidCause<'db> {
        match self {
            Self::Local(cause) | Self::Forwarded(cause) | Self::Unavailable(cause) => cause,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, SalsaValue)]
pub(crate) enum ArgumentFailureOrigin {
    Application,
    Input,
    Unavailable,
}

impl ArgumentFailureOrigin {
    pub(crate) fn failure(self, cause: InvalidCause<'_>) -> ArgumentFailure<'_> {
        match self {
            Self::Application => ArgumentFailure::Local(cause),
            Self::Input => ArgumentFailure::Forwarded(cause),
            Self::Unavailable => ArgumentFailure::Unavailable(cause),
        }
    }
}

pub const MAX_INLINE_STRING_BYTES: usize = 31;

#[salsa::interned]
#[derive(Debug)]
pub struct TyId<'db> {
    pub data: TyData<'db>,
}

#[salsa::tracked]
impl<'db> TyId<'db> {
    /// Returns the kind of the type.
    #[salsa::tracked]
    pub fn kind(self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        self.data(db).kind(db)
    }

    /// Returns the current arguments of the type.
    /// ## Example
    /// Calling this method for `TyApp<TyApp<Adt, T>, U>` returns `[T, U]`.
    pub fn generic_args(self, db: &'db dyn HirAnalysisDb) -> &'db [Self] {
        let (_, args) = self.decompose_ty_app(db);
        args
    }

    /// Whether this is a `#[view]` type, which exists only behind accesses.
    pub fn is_view(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.base_ty(db)
            .adt_ref(db)
            .is_some_and(|adt| adt.is_view(db))
    }

    /// Whether this type has values apart from the places holding them. A
    /// `#[view]` type and a state-only one have none, so a plain binding of
    /// one is its access.
    pub fn has_value_reading(self, db: &'db dyn HirAnalysisDb) -> bool {
        !self.is_view(db) && self.pinned_part(db).is_none()
    }

    /// A `#[view]` type this type holds as a part, at any depth: in a field,
    /// a tuple or array element, or as a pointer's target. A type argument no
    /// field holds is not a part: `Identity<MemSlice<T>>` names a view's type
    /// without holding one.
    pub fn view_part(self, db: &'db dyn HirAnalysisDb) -> Option<Self> {
        match self.as_capability(db) {
            Some((_, target)) => target.view_part(db),
            None => super::adt_def::ty_view_part(db, self),
        }
    }

    /// The pinned type this type is or holds in a field, in a tuple or
    /// array element, or as a memory pointer's target. Such a type is
    /// state-only: it exists only at places in storage or transient storage,
    /// never as a value in memory. A state pointer or handle does not hold
    /// its target.
    pub fn pinned_part(self, db: &'db dyn HirAnalysisDb) -> Option<Self> {
        super::adt_def::ty_pinned_part(db, self)
    }

    /// The state space this type is pinned to, when its `Pinned`
    /// implementation decides one; see `adt_def::Pin`.
    pub fn pin(self, db: &'db dyn HirAnalysisDb) -> Option<AddressSpace> {
        match super::adt_def::ty_pin(db, self) {
            Pin::Pinned(space) => Some(space),
            Pin::Unpinned | Pin::Undecided => None,
        }
    }

    /// The space a place of this type lies in when no caller decides it: its
    /// pin, storage for another state-only type, which never lives in
    /// memory, and memory otherwise.
    pub fn default_space(self, db: &'db dyn HirAnalysisDb) -> AddressSpace {
        self.pin(db).unwrap_or(if self.pinned_part(db).is_some() {
            AddressSpace::Storage
        } else {
            AddressSpace::Memory
        })
    }

    /// Whether this type, or some instance of it, is pinned.
    pub fn may_be_pinned(self, db: &'db dyn HirAnalysisDb) -> bool {
        super::adt_def::ty_pin(db, self) != Pin::Unpinned
    }

    /// Returns teh base type of this type.
    /// ## Example
    /// `TyApp<Adt, i32>` returns `Adt`.
    /// `TyApp<TyParam<T>, i32>` returns `TyParam<T>`.
    pub fn base_ty(self, db: &'db dyn HirAnalysisDb) -> Self {
        self.decompose_ty_app(db).0
    }

    /// Returns the type of const type if the type is a const type.
    pub fn const_ty_ty(self, db: &'db dyn HirAnalysisDb) -> Option<Self> {
        match self.data(db) {
            TyData::ConstTy(const_ty) => Some(const_ty.ty(db)),
            _ => None,
        }
    }

    /// Returns `true` is the type has `*` kind.
    pub fn is_star_kind(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.kind(db), Kind::Star | Kind::Any)
    }

    /// Returns `true` if the type is an integral type(like `u32`, `i32` etc.)
    pub fn is_integral(self, db: &dyn HirAnalysisDb) -> bool {
        match self.data(db) {
            TyData::TyBase(ty_base) => ty_base.is_integral(),
            TyData::TyVar(var) => {
                matches!(var.sort, TyVarSort::Integral)
            }
            _ => false,
        }
    }

    pub fn is_integral_var(self, db: &dyn HirAnalysisDb) -> bool {
        match self.data(db) {
            TyData::TyVar(var) => {
                matches!(var.sort, TyVarSort::Integral)
            }
            _ => false,
        }
    }

    /// Returns `true` if the type is a bool type.
    pub fn is_bool(self, db: &dyn HirAnalysisDb) -> bool {
        match self.data(db) {
            TyData::TyBase(ty_base) => ty_base.is_bool(),
            _ => false,
        }
    }

    /// Returns the built-in compile-time `Type` type (representing types of kind `*`).
    pub fn type_ty(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(
            db,
            TyData::TyBase(TyBase::TypeVal(TypeValKindId::new(db, Kind::Star))),
        )
    }

    /// Returns the compile-time `Type<K>` type carrying types of kind `kind`.
    /// Invalid (`Kind::Any`) kinds canonicalize to `Kind::Star`.
    pub fn type_of_kind(db: &'db dyn HirAnalysisDb, kind: Kind<'db>) -> Self {
        let kind = if kind == Kind::Any { Kind::Star } else { kind };
        Self::new(
            db,
            TyData::TyBase(TyBase::TypeVal(TypeValKindId::new(db, kind))),
        )
    }

    pub fn type_eval(db: &'db dyn HirAnalysisDb, data: TypeEvalData<'db>, kind: Kind<'db>) -> Self {
        Self::type_eval_with_profile(db, data, kind, super::const_check::EvalProfile::PureType)
    }

    pub fn type_eval_with_profile(
        db: &'db dyn HirAnalysisDb,
        data: TypeEvalData<'db>,
        kind: Kind<'db>,
        profile: super::const_check::EvalProfile,
    ) -> Self {
        Self::new(
            db,
            TyData::TypeEval(TypeEvalId::new(db, data, kind, profile)),
        )
    }

    /// Returns `true` if `self` structurally contains any neutral `TyData::TypeEval` node.
    pub fn contains_type_eval(self, db: &'db dyn HirAnalysisDb) -> bool {
        if !self.has_projection(db) {
            return false;
        }
        struct Finder<'db> {
            db: &'db dyn HirAnalysisDb,
            seen: FxHashSet<TyId<'db>>,
            found: bool,
        }
        impl<'db> super::visitor::TyVisitor<'db> for Finder<'db> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }
            fn visit_ty(&mut self, ty: TyId<'db>) {
                if self.found || !ty.has_projection(self.db) || !self.seen.insert(ty) {
                    return;
                }
                if matches!(ty.data(self.db), TyData::TypeEval(_)) {
                    self.found = true;
                    return;
                }
                #[cfg(test)]
                tests::TYPE_EVAL_VISITS.set(tests::TYPE_EVAL_VISITS.get() + 1);
                super::visitor::walk_ty(self, ty);
            }
        }
        let mut finder = Finder {
            db,
            seen: FxHashSet::default(),
            found: false,
        };
        super::visitor::TyVisitable::visit_with(&self, &mut finder);
        finder.found
    }

    /// If `self` is a compile-time `Type` value type (e.g., `Type` for `*` or
    /// `Type<* -> *>` for higher-kinded constructors), returns the kind of the
    /// types it carries.
    pub fn is_type_val(self, db: &'db dyn HirAnalysisDb) -> Option<Kind<'db>> {
        match self.data(db) {
            TyData::TyBase(TyBase::TypeVal(kind_id)) => Some(kind_id.kind(db).clone()),
            _ => None,
        }
    }

    /// Reject uncertain shapes at runtime boundaries too.
    pub fn contains_compile_time_only(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.runtime_shape(db, PredicateListId::empty_list(db))
            != super::adt_def::RuntimeShape::Representable
    }

    pub fn runtime_shape(
        self,
        db: &'db dyn HirAnalysisDb,
        assumptions: PredicateListId<'db>,
    ) -> super::adt_def::RuntimeShape {
        super::adt_def::runtime_shape(db, self, assumptions)
    }

    pub fn contains_root_only_provider(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.root_provider_search(db) != super::adt_def::Search::Absent
    }

    pub(crate) fn root_provider_search(self, db: &'db dyn HirAnalysisDb) -> super::adt_def::Search {
        super::adt_def::structural_search(
            db,
            self,
            PredicateListId::empty_list(db),
            super::adt_def::Leaf::Root,
        )
    }

    pub(crate) fn contains_denied_primitive(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: Option<ScopeId<'db>>,
    ) -> bool {
        super::provider::denied_primitives(db, scope).any(|prim| {
            super::adt_def::structural_search(
                db,
                self,
                PredicateListId::empty_list(db),
                super::adt_def::Leaf::Primitive(prim),
            ) != super::adt_def::Search::Absent
        })
    }

    /// Returns `true` if the type is a never type.
    pub fn is_never(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.data(db), TyData::Never)
    }

    /// Returns an ingot associated with this type.
    pub fn ingot(self, db: &'db dyn HirAnalysisDb) -> Option<Ingot<'db>> {
        self.ingot_view(db).map(|view| view.ingot(db))
    }

    /// Returns a stage-indexed ingot view associated with this type.
    pub fn ingot_view(self, db: &'db dyn HirAnalysisDb) -> Option<crate::hir_def::IngotView<'db>> {
        fn ingot_view_from_non_projection<'db>(
            db: &'db dyn HirAnalysisDb,
            mut ty: TyId<'db>,
        ) -> Option<crate::hir_def::IngotView<'db>> {
            loop {
                match ty.data(db) {
                    TyData::TyBase(TyBase::Adt(adt)) => return adt.ingot_view(db).into(),
                    TyData::TyBase(TyBase::Contract(contract)) => {
                        return contract.top_mod(db).ingot_view(db).into();
                    }
                    TyData::TyBase(TyBase::Func(def)) => return def.ingot_view(db).into(),
                    TyData::TyBase(TyBase::Closure(_)) => return None,
                    TyData::TyBase(TyBase::TraitFamily(family)) => {
                        return Some(family.trait_(db).ingot_view(db));
                    }
                    TyData::TyApp(lhs, _) => {
                        ty = *lhs;
                    }
                    _ => return None,
                }
            }
        }

        match self.data(db) {
            TyData::TyBase(TyBase::Adt(adt)) => adt.ingot_view(db).into(),
            TyData::TyBase(TyBase::Contract(contract)) => {
                contract.top_mod(db).ingot_view(db).into()
            }
            TyData::TyBase(TyBase::Func(def)) => def.ingot_view(db).into(),
            TyData::TyBase(TyBase::Closure(_)) => None,
            TyData::TyApp(lhs, _) => lhs.ingot_view(db),
            // Projection types don't have a single defining ingot, but we still want an ingot
            // that can be used to search for relevant trait impls. Using an ingot that is
            // referenced by the underlying trait arguments generally yields the best results.
            TyData::AssocTy(assoc_ty) => assoc_ty
                .trait_
                .args(db)
                .iter()
                .copied()
                .find_map(|arg| ingot_view_from_non_projection(db, arg)),
            TyData::QualifiedTy(trait_inst) => trait_inst
                .args(db)
                .iter()
                .copied()
                .find_map(|arg| ingot_view_from_non_projection(db, arg)),
            TyData::TyBase(TyBase::TraitFamily(family)) => Some(family.trait_(db).ingot_view(db)),
            _ => None,
        }
    }

    pub fn invalid_cause(self, db: &'db dyn HirAnalysisDb) -> Option<InvalidCause<'db>> {
        match self.data(db) {
            TyData::Invalid(cause) => Some(cause.clone()),
            _ => None,
        }
    }

    pub fn flags(self, db: &dyn HirAnalysisDb) -> TyFlags {
        // An ADT head can depend on the domain of a const parameter.
        match self.data(db) {
            TyData::TyBase(TyBase::Closure(_) | TyBase::Adt(_)) => ty_flags(db, self),
            TyData::TyBase(TyBase::TraitFamily(_)) => TyFlags::HAS_FAMILY,
            TyData::TyBase(_) => TyFlags::empty(),
            TyData::Never => TyFlags::HAS_NEVER,
            TyData::TyVar(_) => TyFlags::HAS_VAR,
            TyData::TyParam(_) => TyFlags::HAS_PARAM,
            TyData::Invalid(InvalidCause::PendingDependency(..)) => {
                TyFlags::HAS_INVALID | TyFlags::HAS_PENDING
            }
            TyData::Invalid(_) => TyFlags::HAS_INVALID,
            TyData::TyApp(..)
            | TyData::AssocTy(_)
            | TyData::QualifiedTy(_)
            | TyData::ConstTy(_)
            | TyData::TypeEval(_) => ty_flags(db, self),
        }
    }

    pub fn has_pending(self, db: &dyn HirAnalysisDb) -> bool {
        self.flags(db).contains(TyFlags::HAS_PENDING)
    }

    pub fn has_invalid(self, db: &dyn HirAnalysisDb) -> bool {
        self.flags(db).contains(TyFlags::HAS_INVALID)
    }

    pub fn has_param(self, db: &dyn HirAnalysisDb) -> bool {
        self.flags(db).contains(TyFlags::HAS_PARAM)
    }

    pub fn has_var(self, db: &dyn HirAnalysisDb) -> bool {
        self.flags(db).contains(TyFlags::HAS_VAR)
    }

    /// Returns whether this type contains an unresolved trait projection.
    pub fn has_projection(self, db: &dyn HirAnalysisDb) -> bool {
        self.flags(db).contains(TyFlags::HAS_PROJECTION)
    }

    #[salsa::tracked]
    pub fn pretty_print(self, db: &'db dyn HirAnalysisDb) -> String {
        self.pretty_print_inner(db, TypePrintMode::Concrete, TyPrintOptions::default())
    }

    pub(crate) fn pretty_print_with_opts(
        self,
        db: &'db dyn HirAnalysisDb,
        opts: TyPrintOptions<'db>,
    ) -> String {
        self.pretty_print_inner(db, TypePrintMode::Concrete, opts)
    }

    pub fn pretty_print_with_mode(self, db: &'db dyn HirAnalysisDb, mode: TypePrintMode) -> String {
        self.pretty_print_inner(db, mode, TyPrintOptions::default())
    }

    fn pretty_print_inner(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: TypePrintMode,
        opts: TyPrintOptions<'db>,
    ) -> String {
        match self.data(db) {
            TyData::TyVar(var) => var.pretty_print(),
            TyData::TyParam(param) => param.pretty_print(db),
            TyData::AssocTy(assoc_ty) => {
                let self_ty = assoc_ty
                    .trait_
                    .self_ty(db)
                    .pretty_print_inner(db, mode, opts);
                let shape_mode = match assoc_ty.mode {
                    Some(ShapeMode::Ref) => "<ref>",
                    Some(ShapeMode::Mut) => "<mut>",
                    Some(ShapeMode::Inherit) | None => "",
                };
                if opts.qualify_assoc_tys {
                    format!(
                        "<{self_ty} as {}>::{}{shape_mode}",
                        assoc_ty.trait_.as_predicate(db).pretty_print_with_opts(
                            db,
                            false,
                            TyPrintOptions {
                                qualify_assoc_tys: true,
                                scope: opts.scope,
                            },
                        ),
                        assoc_ty.name.data(db)
                    )
                } else {
                    format!("{self_ty}::{}{shape_mode}", assoc_ty.name.data(db))
                }
            }
            TyData::QualifiedTy(trait_inst) => {
                format!(
                    "<{} as {}>",
                    trait_inst.self_ty(db).pretty_print_inner(db, mode, opts),
                    trait_inst.pretty_print_with_opts(db, false, opts)
                )
            }
            TyData::TyApp(_, _) => pretty_print_ty_app(db, self, mode, opts),
            TyData::TyBase(base) => base.pretty_print_with_opts(db, opts),
            TyData::ConstTy(const_ty) => const_ty.pretty_print_with_mode_and_opts(db, mode, opts),
            TyData::TypeEval(eval) => eval.pretty_print_inner(db, mode, opts),
            TyData::Never => "!".to_string(),
            TyData::Invalid(cause) => format!("invalid({})", cause.pretty_print(db)),
        }
    }

    pub fn is_inherent_impl_allowed(self, db: &dyn HirAnalysisDb, ingot: Ingot) -> bool {
        if self.is_param(db) {
            return false;
        };
        // A type whose kind ends in `Constraint` names a goal, however it is
        // named, and no inherent implementation extends it.
        if self.kind(db).yields_constraint() {
            return false;
        }

        let ty_ingot = self.ingot(db);
        match ingot.kind(db) {
            IngotKind::Core | IngotKind::Std => ty_ingot.is_none() || ty_ingot == Some(ingot),
            _ => ty_ingot == Some(ingot),
        }
    }

    /// Decompose type application into the base type and type arguments, this
    /// doesn't perform deconstruction recursively. e.g.,
    /// `App(App(T, U), App(V, W))` -> `(T, [U, App(V, W)])`
    pub fn decompose_ty_app(self, db: &'db dyn HirAnalysisDb) -> (TyId<'db>, &'db [TyId<'db>]) {
        // Most types are not applications; they decompose to themselves without
        // the cost of a query.
        if !matches!(self.data(db), TyData::TyApp(..)) {
            return (self, &[]);
        }
        let (base, args) = decompose_ty_app(db, self);
        (*base, args)
    }

    pub(super) fn ptr(db: &'db dyn HirAnalysisDb, space: AddressSpace) -> TyId<'db> {
        Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::Ptr(space))))
    }

    /// A memory pointer, `*inner`.
    pub fn ptr_to(db: &'db dyn HirAnalysisDb, inner: TyId<'db>) -> TyId<'db> {
        Self::ptr_in(db, AddressSpace::Memory, inner)
    }

    /// A pointer to `inner` in `space`.
    pub fn ptr_in(db: &'db dyn HirAnalysisDb, space: AddressSpace, inner: TyId<'db>) -> TyId<'db> {
        Self::app(db, Self::ptr(db, space), inner)
    }

    /// A pointer's target and the space it points into.
    pub fn as_ptr(self, db: &'db dyn HirAnalysisDb) -> Option<(TyId<'db>, AddressSpace)> {
        let (base, args) = self.decompose_ty_app(db);
        let inner = args.first().copied()?;
        match base.data(db) {
            TyData::TyBase(TyBase::Prim(PrimTy::Ptr(space))) => Some((inner, *space)),
            _ => None,
        }
    }

    pub fn borrow_mut_of(db: &'db dyn HirAnalysisDb, inner: TyId<'db>) -> TyId<'db> {
        let ctor = Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::BorrowMut)));
        Self::app(db, ctor, inner)
    }

    pub fn borrow_ref_of(db: &'db dyn HirAnalysisDb, inner: TyId<'db>) -> TyId<'db> {
        let ctor = Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::BorrowRef)));
        Self::app(db, ctor, inner)
    }

    pub fn borrow_of(db: &'db dyn HirAnalysisDb, kind: BorrowKind, inner: TyId<'db>) -> TyId<'db> {
        match kind {
            BorrowKind::Mut => Self::borrow_mut_of(db, inner),
            BorrowKind::Ref => Self::borrow_ref_of(db, inner),
        }
    }

    /// The shape term of the parameter list `params`.
    pub fn params_shape(db: &'db dyn HirAnalysisDb, params: &[Shape<'db>]) -> TyId<'db> {
        let params: Vec<_> = params
            .iter()
            .map(|param| Self::shape_term(db, param))
            .collect();
        Self::params_term(db, &params)
    }

    /// The shape term of a list of parameters' shape terms.
    pub(crate) fn params_term(db: &'db dyn HirAnalysisDb, params: &[TyId<'db>]) -> TyId<'db> {
        let con = ShapeCon::Params(u16::try_from(params.len()).expect("a parameter list fits"));
        params.iter().fold(
            Self::new(db, TyData::TyBase(TyBase::Shape(con))),
            |acc, &param| Self::app(db, acc, param),
        )
    }

    /// The shape term `con` of `ty`: `own T`, `ref T`, `mut T` or `mut? T`.
    pub(crate) fn shape_part(
        db: &'db dyn HirAnalysisDb,
        con: ShapeCon,
        ty: TyId<'db>,
    ) -> TyId<'db> {
        Self::app(db, Self::new(db, TyData::TyBase(TyBase::Shape(con))), ty)
    }

    /// The parameter list the shape term `self` is, one shape per parameter:
    /// a product parameter is a `Shape::Tuple` of its parts.
    pub fn as_params_shape(self, db: &'db dyn HirAnalysisDb) -> Option<Vec<Shape<'db>>> {
        let (base, args) = self.decompose_ty_app(db);
        let TyData::TyBase(TyBase::Shape(ShapeCon::Params(_))) = base.data(db) else {
            return None;
        };
        Some(args.iter().map(|param| param.as_shape_part(db)).collect())
    }

    /// The shape of one parameter the shape term `self` is: owned, an
    /// access, a product of parts, or, for a term whose structure is not
    /// known here (`D::Step<ref>`), opaque.
    pub fn as_shape_part(self, db: &'db dyn HirAnalysisDb) -> Shape<'db> {
        let (base, args) = self.decompose_ty_app(db);
        match (base.data(db), args) {
            (TyData::TyBase(TyBase::Shape(ShapeCon::Owned)), [ty]) => Shape::Owned(*ty),
            (TyData::TyBase(TyBase::Shape(ShapeCon::Access(kind))), [ty]) => {
                Shape::Access(*kind, *ty)
            }
            _ => self
                .as_params_shape(db)
                .map_or(Shape::Opaque(self), Shape::Tuple),
        }
    }

    /// The shape whose value type `self` is, if it is one: an opaque shape's
    /// value, before the shape is known.
    pub fn as_shape_value(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        match self.decompose_ty_app(db) {
            (base, &[shape])
                if matches!(
                    base.data(db),
                    TyData::TyBase(TyBase::Shape(ShapeCon::Value))
                ) =>
            {
                Some(shape)
            }
            _ => None,
        }
    }

    /// The shape term of one parameter's shape.
    pub fn shape_term(db: &'db dyn HirAnalysisDb, shape: &Shape<'db>) -> TyId<'db> {
        match shape {
            Shape::Owned(ty) => Self::shape_part(db, ShapeCon::Owned, *ty),
            Shape::Access(kind, ty) => Self::shape_part(db, ShapeCon::Access(*kind), *ty),
            Shape::Tuple(parts) => Self::params_shape(db, parts),
            Shape::Opaque(term) => *term,
            Shape::Sum { .. } => unreachable!("a parameter is no sum"),
        }
    }

    pub fn view_of(db: &'db dyn HirAnalysisDb, inner: TyId<'db>) -> TyId<'db> {
        let ctor = Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::View)));
        Self::app(db, ctor, inner)
    }

    pub fn as_view(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let (base, args) = self.decompose_ty_app(db);
        let inner = args.first().copied()?;
        matches!(base.data(db), TyData::TyBase(TyBase::Prim(PrimTy::View))).then_some(inner)
    }

    pub fn as_capability(self, db: &'db dyn HirAnalysisDb) -> Option<(CapabilityKind, TyId<'db>)> {
        let (base, args) = self.decompose_ty_app(db);
        let inner = args.first().copied()?;
        match base.data(db) {
            TyData::TyBase(TyBase::Prim(PrimTy::BorrowMut)) => Some((CapabilityKind::Mut, inner)),
            TyData::TyBase(TyBase::Prim(PrimTy::BorrowRef)) => Some((CapabilityKind::Ref, inner)),
            TyData::TyBase(TyBase::Prim(PrimTy::View)) => Some((CapabilityKind::View, inner)),
            _ => None,
        }
    }

    pub fn as_borrow(self, db: &'db dyn HirAnalysisDb) -> Option<(BorrowKind, TyId<'db>)> {
        let (base, args) = self.decompose_ty_app(db);
        let inner = args.first().copied()?;
        match base.data(db) {
            TyData::TyBase(TyBase::Prim(PrimTy::BorrowMut)) => Some((BorrowKind::Mut, inner)),
            TyData::TyBase(TyBase::Prim(PrimTy::BorrowRef)) => Some((BorrowKind::Ref, inner)),
            _ => None,
        }
    }

    pub(super) fn tuple(db: &'db dyn HirAnalysisDb, n: usize) -> Self {
        Self::new(db, TyData::TyBase(TyBase::tuple(n)))
    }

    pub(crate) fn tuple_with_elems(db: &'db dyn HirAnalysisDb, elems: &[TyId<'db>]) -> Self {
        let base = TyBase::tuple(elems.len());
        let mut ty = Self::new(db, TyData::TyBase(base));
        for &elem in elems {
            ty = Self::app(db, ty, elem);
        }
        ty
    }

    pub fn bool(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::Bool)))
    }

    pub fn u8(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::U8)))
    }

    pub fn u256(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::U256)))
    }

    pub fn usize(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)))
    }

    pub(super) fn array(db: &'db dyn HirAnalysisDb, elem: TyId<'db>) -> Self {
        let base = TyBase::Prim(PrimTy::Array);
        let array = Self::new(db, TyData::TyBase(base));
        Self::app(db, array, elem)
    }

    pub(crate) fn array_with_len(db: &'db dyn HirAnalysisDb, elem: TyId<'db>, len: usize) -> Self {
        let array = Self::array(db, elem);

        let len_ty = array.applicable_ty(db).unwrap().const_ty.unwrap();
        let len = const_ty_from_sem_const(db, int_const(db, len_ty, BigInt::from(len)));
        let len = TyId::const_ty(db, len);

        TyId::app(db, array, len)
    }

    pub fn string_with_len(db: &'db dyn HirAnalysisDb, len: usize) -> Self {
        let string = Self::new(db, TyData::TyBase(TyBase::Prim(PrimTy::String)));
        let len_ty = string.applicable_ty(db).unwrap().const_ty.unwrap();
        let len = const_ty_from_sem_const(db, int_const(db, len_ty, BigInt::from(len)));
        let len = TyId::const_ty(db, len);
        TyId::app(db, string, len)
    }

    pub fn unit(db: &'db dyn HirAnalysisDb) -> Self {
        Self::tuple(db, 0)
    }

    pub fn never(db: &'db dyn HirAnalysisDb) -> Self {
        Self::new(db, TyData::Never)
    }

    pub(crate) fn const_ty(db: &'db dyn HirAnalysisDb, const_ty: ConstTyId<'db>) -> Self {
        Self::new(db, TyData::ConstTy(const_ty))
    }

    pub fn assoc_ty(
        db: &'db dyn HirAnalysisDb,
        trait_: TraitRefId<'db>,
        name: IdentId<'db>,
    ) -> Self {
        assert!(
            trait_.def(db).assoc_ty(db, name).is_some(),
            "associated member must belong to its projection trait"
        );
        let assoc_ty = AssocTy {
            trait_,
            name,
            mode: None,
        };
        Self::new(db, TyData::AssocTy(assoc_ty))
    }

    /// `self`, an associated shape, named at `mode`; any other type as it
    /// is.
    pub fn with_shape_mode(self, db: &'db dyn HirAnalysisDb, mode: ShapeMode) -> Self {
        match self.data(db) {
            TyData::AssocTy(assoc) if assoc.is_shape(db) => Self::new(
                db,
                TyData::AssocTy(AssocTy {
                    mode: Some(mode),
                    ..*assoc
                }),
            ),
            _ => self,
        }
    }

    /// `self`, an impl's shape value or another projection an associated
    /// shape resolves to, named at `mode`: its `mut?` accesses and the shapes
    /// it names without a mode, or inheriting one, take it.
    pub fn at_shape_mode(self, db: &'db dyn HirAnalysisDb, mode: ShapeMode) -> Self {
        struct ShapeModeFolder(ShapeMode);
        impl<'db> TyFolder<'db> for ShapeModeFolder {
            fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
                match ty.data(db) {
                    TyData::TyBase(TyBase::Shape(ShapeCon::MaybeMut)) => match self.0.kind() {
                        Some(kind) => {
                            TyId::new(db, TyData::TyBase(TyBase::Shape(ShapeCon::Access(kind))))
                        }
                        None => ty,
                    },
                    TyData::AssocTy(assoc)
                        if matches!(assoc.mode, None | Some(ShapeMode::Inherit)) =>
                    {
                        ty.with_shape_mode(db, self.0)
                    }
                    _ => ty.super_fold_with(db, self),
                }
            }
        }
        if mode == ShapeMode::Inherit {
            return self;
        }
        self.fold_with(db, &mut ShapeModeFolder(mode))
    }

    pub(crate) fn qualified_ty(db: &'db dyn HirAnalysisDb, trait_: TraitInstId<'db>) -> Self {
        Self::new(db, TyData::QualifiedTy(trait_))
    }

    pub(crate) fn adt(db: &'db dyn HirAnalysisDb, adt: AdtDef<'db>) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Adt(adt)))
    }

    pub(crate) fn contract(
        db: &'db dyn HirAnalysisDb,
        contract: crate::hir_def::Contract<'db>,
    ) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Contract(contract)))
    }

    // TODO: Add semantic view and restrict visibility
    pub fn func(db: &'db dyn HirAnalysisDb, func: CallableDef<'db>) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Func(func)))
    }

    pub fn is_func(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.base_ty(db).data(db), TyData::TyBase(TyBase::Func(_)))
    }

    /// Whether this type or any type nested inside it is a function item type.
    pub fn contains_func(self, db: &'db dyn HirAnalysisDb) -> bool {
        struct Finder<'db> {
            db: &'db dyn HirAnalysisDb,
            found: bool,
        }
        impl<'db> TyVisitor<'db> for Finder<'db> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }

            fn visit_ty(&mut self, ty: TyId<'db>) {
                if ty.is_func(self.db) {
                    self.found = true;
                } else if !self.found {
                    walk_ty(self, ty);
                }
            }
        }
        let mut finder = Finder { db, found: false };
        self.visit_with(&mut finder);
        finder.found
    }

    pub fn closure(db: &'db dyn HirAnalysisDb, closure: ClosureTy<'db>) -> Self {
        Self::new(db, TyData::TyBase(TyBase::Closure(closure)))
    }

    pub fn as_closure(self, db: &'db dyn HirAnalysisDb) -> Option<ClosureTy<'db>> {
        match self.base_ty(db).data(db) {
            TyData::TyBase(TyBase::Closure(closure)) => Some(*closure),
            _ => None,
        }
    }

    pub(crate) fn is_trait_self(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.base_ty(db).data(db), TyData::TyParam(ty_param) if ty_param.is_trait_self())
    }

    pub(crate) fn is_ty_var(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.base_ty(db).data(db), TyData::TyVar(_))
    }

    pub fn is_const_ty(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.base_ty(db).data(db), TyData::ConstTy(_))
    }

    /// Returns the contract if this type is a contract type.
    pub fn as_contract(self, db: &'db dyn HirAnalysisDb) -> Option<crate::hir_def::Contract<'db>> {
        match self.base_ty(db).data(db) {
            TyData::TyBase(base) => base.contract(),
            _ => None,
        }
    }

    pub fn is_tuple(self, db: &dyn HirAnalysisDb) -> bool {
        // Check if this is directly a tuple type
        if matches!(
            self.data(db),
            TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_)))
        ) {
            return true;
        }

        // Check if the base type is a tuple (for TyApp cases)
        matches!(
            self.base_ty(db).data(db),
            TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_)))
        )
    }

    pub fn is_array(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(
            self.base_ty(db).data(db),
            TyData::TyBase(TyBase::Prim(PrimTy::Array))
        )
    }

    pub fn array_len(self, db: &'db dyn HirAnalysisDb) -> Option<usize> {
        if !self.is_array(db) {
            return None;
        }
        let (_, args) = self.decompose_ty_app(db);
        let len_ty = *args.get(1)?;
        let TyData::ConstTy(const_ty) = len_ty.data(db) else {
            return None;
        };
        const_ty.integer_value(db)?.to_usize()
    }

    /// Returns `true` if this type is known to have no runtime representation.
    ///
    /// This is a structural check (not based on byte-size calculation):
    /// - `()` and empty structs are zero-sized
    /// - tuples/structs/arrays are zero-sized iff all elements/fields are zero-sized
    /// - a pinned type never is: its root number identifies its region
    // Borrow checking asks about the same types repeatedly.
    #[salsa::tracked(returns(copy))]
    pub fn is_zero_sized(self, db: &'db dyn HirAnalysisDb) -> bool {
        fn inner<'db>(
            db: &'db dyn HirAnalysisDb,
            ty: TyId<'db>,
            visiting: &mut FxHashSet<TyId<'db>>,
        ) -> bool {
            if !visiting.insert(ty) {
                return false;
            }

            let result = if ty.is_never(db)
                || matches!(ty.base_ty(db).data(db), TyData::TyBase(TyBase::Func(_)))
            {
                true
            } else if ty.is_tuple(db) || ty.as_closure(db).is_some() {
                ty.field_types(db)
                    .into_iter()
                    .all(|field_ty| inner(db, field_ty, visiting))
            } else if ty.is_array(db) {
                let (_, args) = ty.decompose_ty_app(db);
                match args.first().copied() {
                    Some(elem_ty) => inner(db, elem_ty, visiting),
                    None => false,
                }
            } else if let Some(adt_def) = ty.adt_def(db)
                && matches!(adt_def.adt_ref(db), AdtRef::Struct(_))
            {
                !ty.may_be_pinned(db)
                    && ty
                        .field_types(db)
                        .into_iter()
                        .all(|field_ty| inner(db, field_ty, visiting))
            } else {
                false
            };

            visiting.remove(&ty);
            result
        }

        inner(db, self, &mut FxHashSet::default())
    }

    /// Returns `true` if no runtime value of this type can exist.
    ///
    /// This uses literal/evaluated array lengths only, never triggering CTFE.
    /// It normalizes associated field types in the ADT's own scope, which runs
    /// the trait solver, and the solver asks it of a `Clearable` goal's type;
    /// a query that reaches itself that way starts from "inhabited", the
    /// answer a recursive type gets. Post-typecheck queries with concrete
    /// layouts and scope assumptions should use [`Self::is_uninhabited_in`].
    #[salsa::tracked(returns(copy), cycle_initial = is_uninhabited_cycle_initial)]
    pub fn is_uninhabited(self, db: &'db dyn HirAnalysisDb) -> bool {
        ty_is_uninhabited_impl(db, self, None, PredicateListId::empty_list(db), false)
    }

    /// Returns `true` if `variant_idx` of this enum type has at least one
    /// uninhabited field (symbolic array lengths only).
    pub fn is_enum_variant_uninhabited(
        self,
        db: &'db dyn HirAnalysisDb,
        variant_idx: usize,
    ) -> bool {
        ty_is_enum_variant_uninhabited_impl(
            db,
            self,
            variant_idx,
            None,
            PredicateListId::empty_list(db),
            false,
        )
    }

    /// Returns `true` if no runtime value of this type can exist in `(scope, assumptions)`,
    /// normalizing associated types and reducing concrete array lengths. Like
    /// [`Self::is_uninhabited`], a query that reaches itself starts from
    /// "inhabited".
    #[salsa::tracked(returns(copy), cycle_initial = is_uninhabited_in_cycle_initial)]
    pub fn is_uninhabited_in(
        self,
        db: &'db dyn HirAnalysisDb,
        scope: Option<ScopeId<'db>>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        ty_is_uninhabited_impl(db, self, scope, assumptions, true)
    }

    /// Returns `true` if `variant_idx` of this enum type has at least one
    /// uninhabited field in `(scope, assumptions)`.
    pub fn is_enum_variant_uninhabited_in(
        self,
        db: &'db dyn HirAnalysisDb,
        variant_idx: usize,
        scope: Option<ScopeId<'db>>,
        assumptions: PredicateListId<'db>,
    ) -> bool {
        ty_is_enum_variant_uninhabited_impl(db, self, variant_idx, scope, assumptions, true)
    }

    pub fn is_string(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(
            self.base_ty(db).data(db),
            TyData::TyBase(TyBase::Prim(PrimTy::String))
        )
    }

    pub fn is_core_dyn_string(self, db: &'db dyn HirAnalysisDb) -> bool {
        let ty = self.as_capability(db).map_or(self, |(_, inner)| inner);
        let base = ty.base_ty(db);
        let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
            return false;
        };
        let adt_ref = adt.adt_ref(db);
        let Some(name) = adt_ref.name(db) else {
            return false;
        };
        if name.data(db) != "DynString" {
            return false;
        }

        base.ingot(db)
            .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
    }

    /// Returns `true` if this type is the sealed compile-time root capability
    /// type `core::reflect::CompileTime`.
    pub fn is_core_compile_time_root(self, db: &'db dyn HirAnalysisDb) -> bool {
        super::is_compile_time_root_provider_ty(db, self)
    }

    /// Returns `true` if this type is a canonical compile-time-only reflection
    /// or code-generation carrier (`core::reflect::{Field, Variant, Attr}`,
    /// `core::meta::{Ident, Code, ParamBinding, PatScope, DiagSite}`).
    pub fn is_core_meta_carrier(self, db: &'db dyn HirAnalysisDb) -> bool {
        let ty = self.as_capability(db).map_or(self, |(_, inner)| inner);
        let base = ty.base_ty(db);
        let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
            return false;
        };
        if !base
            .ingot(db)
            .is_some_and(|ingot| ingot.kind(db) == IngotKind::Core)
        {
            return false;
        }
        let adt_ref = adt.adt_ref(db);
        let Some(name) = adt_ref.name(db) else {
            return false;
        };
        let top_mod = adt_ref.scope().top_mod(db).name(db).data(db).as_str();
        matches!(
            (top_mod, name.data(db).as_str()),
            ("reflect", "Field" | "Variant" | "Attr")
                | ("asset", "Asset")
                | (
                    "meta",
                    "Ident" | "Code" | "ParamBinding" | "PatScope" | "DiagSite"
                )
        )
    }

    pub(crate) fn is_param(self, db: &dyn HirAnalysisDb) -> bool {
        matches!(self.base_ty(db).data(db), TyData::TyParam(_))
    }

    /// The declared parameter this type or const parameter occurrence names.
    pub(crate) fn as_generic_param(self, db: &'db dyn HirAnalysisDb) -> Option<&'db TyParam<'db>> {
        match self.data(db) {
            TyData::TyParam(param) => Some(param),
            TyData::ConstTy(const_ty) => match const_ty.data(db) {
                ConstTyData::TyParam(param, _) => Some(param),
                _ => None,
            },
            _ => None,
        }
    }

    /// Returns `true` if the base type is a user defined `struct` type.
    pub fn is_struct(self, db: &dyn HirAnalysisDb) -> bool {
        let base_ty = self.base_ty(db);
        match base_ty.data(db) {
            TyData::TyBase(TyBase::Adt(adt)) => adt.is_struct(db),
            _ => false,
        }
    }

    /// Whether this is a product whose positional fields are its
    /// `field_types`: a tuple, a struct, or a closure environment.
    pub fn is_product(self, db: &dyn HirAnalysisDb) -> bool {
        self.is_tuple(db) || self.is_struct(db) || self.as_closure(db).is_some()
    }

    pub fn is_prim(self, db: &dyn HirAnalysisDb) -> bool {
        self.as_prim(db).is_some()
    }

    pub fn as_prim(self, db: &dyn HirAnalysisDb) -> Option<PrimTy> {
        match self.base_ty(db).data(db) {
            TyData::TyBase(TyBase::Prim(prim)) => Some(*prim),
            _ => None,
        }
    }

    pub fn is_unit_variant_only_enum(self, db: &'db dyn HirAnalysisDb) -> bool {
        if let Some(enum_) = self.as_enum(db) {
            enum_.len_variants(db) > 0
                && enum_
                    .variants(db)
                    .all(|v| matches!(v.kind(db), VariantKind::Unit))
        } else {
            false
        }
    }

    pub fn as_enum(self, db: &'db dyn HirAnalysisDb) -> Option<Enum<'db>> {
        let base_ty = self.base_ty(db);
        if let Some(adt_ref) = base_ty.adt_ref(db)
            && let AdtRef::Enum(enum_) = adt_ref
        {
            Some(enum_)
        } else {
            None
        }
    }

    /// Returns the tuple struct (`struct Month(pub u8)`) this type refers to.
    pub fn as_tuple_struct(self, db: &'db dyn HirAnalysisDb) -> Option<Struct<'db>> {
        match self.base_ty(db).adt_ref(db)? {
            AdtRef::Struct(struct_) if struct_.is_tuple(db) => Some(struct_),
            _ => None,
        }
    }

    /// Returns the constructor function type of a tuple struct type, applied
    /// to the type's generic arguments, e.g. `fn(u8) -> Month` for `Month`.
    pub fn tuple_struct_ctor_ty(self, db: &'db dyn HirAnalysisDb) -> Option<TyId<'db>> {
        let struct_ = self.as_tuple_struct(db)?;
        let mut ty = TyId::func(db, CallableDef::StructCtor(struct_));
        for &arg in self.generic_args(db) {
            if ty.applicable_ty(db).is_some() {
                ty = TyId::app(db, ty, arg);
            }
        }
        Some(ty)
    }

    pub fn as_scope(self, db: &'db dyn HirAnalysisDb) -> Option<ScopeId<'db>> {
        match self.base_ty(db).data(db) {
            TyData::TyParam(param) => Some(param.scope(db)),
            TyData::AssocTy(assoc_ty) => assoc_ty.scope(db),
            TyData::QualifiedTy(trait_inst) => Some(trait_inst.def(db).scope()),
            TyData::TyBase(TyBase::TraitFamily(family)) => Some(family.trait_(db).scope()),
            TyData::TyBase(TyBase::Adt(adt)) => Some(adt.scope(db)),
            TyData::TyBase(TyBase::Contract(c)) => Some(c.scope()),
            TyData::TyBase(TyBase::Func(func)) => Some(func.scope()),
            TyData::TyBase(
                TyBase::Closure(_) | TyBase::Prim(..) | TyBase::Shape(_) | TyBase::TypeVal(_),
            ) => None,
            TyData::ConstTy(const_ty) => match const_ty.data(db) {
                ConstTyData::TyVar(..) => None,
                ConstTyData::TyParam(ty_param, _) => Some(ty_param.scope(db)),
                ConstTyData::Value(..)
                | ConstTyData::Description(..)
                | ConstTyData::Invalid(..) => None,
                ConstTyData::Abstract(..) | ConstTyData::Computation { .. } => None,
                ConstTyData::UnEvaluated { body, .. } => Some(body.scope()),
            },

            TyData::Never | TyData::Invalid(_) | TyData::TyVar(_) | TyData::TypeEval(_) => None,
            TyData::TyApp(..) => unreachable!(),
        }
    }

    /// Returns the span of the name of the type, at its definition site
    pub fn name_span(self, db: &'db dyn HirAnalysisDb) -> Option<DynLazySpan<'db>> {
        match self.base_ty(db).data(db) {
            TyData::TyVar(_) | TyData::TypeEval(_) => None,
            TyData::TyParam(param) => param.scope(db).name_span(db),
            TyData::AssocTy(assoc_ty) => assoc_ty.scope(db)?.name_span(db),
            TyData::QualifiedTy(trait_inst) => trait_inst.def(db).scope().name_span(db),
            TyData::TyBase(TyBase::TraitFamily(family)) => family.trait_(db).scope().name_span(db),

            TyData::TyBase(TyBase::Adt(adt)) => Some(adt.name_span(db)),
            TyData::TyBase(TyBase::Contract(c)) => c.scope().name_span(db),
            TyData::TyBase(TyBase::Func(func)) => Some(func.name_span()),
            TyData::TyBase(
                TyBase::Closure(_) | TyBase::Prim(_) | TyBase::Shape(_) | TyBase::TypeVal(_),
            ) => None,

            TyData::ConstTy(ty) => match ty.data(db) {
                ConstTyData::TyParam(param, _) => param.scope(db).name_span(db),
                _ => None,
            },

            TyData::Never | TyData::Invalid(_) => None,
            TyData::TyApp(..) => unreachable!(),
        }
    }

    /// Emit diagnostics for the type if the type contains invalid types.
    pub(crate) fn emit_diag(
        self,
        db: &'db dyn HirAnalysisDb,
        span: DynLazySpan<'db>,
    ) -> Option<TyDiagCollection<'db>> {
        emit_invalid_ty_error(db, self, span)
    }

    pub(super) fn ty_var(
        db: &'db dyn HirAnalysisDb,
        sort: TyVarSort,
        kind: Kind<'db>,
        key: InferenceKey<'db>,
    ) -> Self {
        Self::new(db, TyData::TyVar(TyVar { sort, kind, key }))
    }

    pub(super) fn const_ty_var(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        sort: TyVarSort,
        key: InferenceKey<'db>,
    ) -> Self {
        let ty_var = TyVar {
            sort,
            kind: Kind::Const,
            key,
        };

        let data = ConstTyData::TyVar(ty_var, ty);
        Self::new(db, TyData::ConstTy(ConstTyId::new(db, data)))
    }

    /// The head of a trait family, if this type is one or an application
    /// of one: the family named by `trait Name<..>`, whatever slots are
    /// filled.
    pub fn family_head(self, db: &'db dyn HirAnalysisDb) -> Option<FamilyCon<'db>> {
        match self.base_ty(db).data(db) {
            TyData::TyBase(TyBase::TraitFamily(family)) => Some(*family),
            _ => None,
        }
    }

    /// Perform type level application.
    pub(crate) fn app_structural(db: &'db dyn HirAnalysisDb, lhs: Self, rhs: Self) -> TyId<'db> {
        Self::new(db, TyData::TyApp(lhs, rhs))
    }

    pub(crate) fn check_const_arg(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_const_ty: Option<TyId<'db>>,
    ) -> Result<Self, InvalidCause<'db>> {
        if self.preserves_const_arg_metadata(db) {
            self.check_const_ty_without_eval(db, expected_const_ty)
        } else {
            self.evaluate_const_ty(db, expected_const_ty)
        }
    }

    pub fn app(db: &'db dyn HirAnalysisDb, lhs: Self, rhs: Self) -> TyId<'db> {
        Self::app_reporting(db, lhs, rhs, |_| {}, |_, _| {})
    }

    fn app_reporting(
        db: &'db dyn HirAnalysisDb,
        lhs: Self,
        rhs: Self,
        mut report: impl FnMut(&InvalidCause<'db>),
        mut observe: impl FnMut(TyId<'db>, Option<TyId<'db>>),
    ) -> TyId<'db> {
        let mut invalid = |cause| {
            report(&cause);
            Self::invalid(db, cause)
        };
        let Some(applicable_ty) = lhs.applicable_ty(db) else {
            return invalid(InvalidCause::KindMismatch {
                expected: None,
                given: rhs,
            });
        };
        observe(rhs, applicable_ty.const_ty);
        if rhs.has_pending(db) {
            return Self::new(db, TyData::TyApp(lhs, rhs));
        }

        let rhs = rhs
            .check_argument_const(
                db,
                applicable_ty.const_ty,
                !rhs.preserves_const_arg_metadata(db),
            )
            .unwrap_or_else(|failure| match failure {
                ArgumentFailure::Local(cause) => invalid(cause),
                _ => Self::invalid(db, failure.into_cause()),
            });

        let applicable_kind = applicable_ty.kind;
        if let Some(cause) = applicable_kind
            .domain_error()
            .or_else(|| rhs.kind(db).domain_error())
            .and_then(|err| err.domain_cause(db))
        {
            return Self::invalid(db, cause);
        }
        let kind_matches = if applicable_kind.has_kind_param() {
            applied_kind(db, lhs, rhs.kind(db)).is_ok()
        } else {
            applicable_kind.does_match(rhs.kind(db))
        };
        if !kind_matches {
            return invalid(InvalidCause::KindMismatch {
                expected: Some(applicable_kind),
                given: rhs,
            });
        };

        if lhs.base_ty(db).is_string(db)
            && let Some(given) = string_capacity_from_const_ty(db, rhs)
            && given > MAX_INLINE_STRING_BYTES
        {
            return invalid(InvalidCause::StringTooLarge {
                max: MAX_INLINE_STRING_BYTES,
                given,
            });
        }

        Self::new(db, TyData::TyApp(lhs, rhs))
    }

    pub(crate) fn check_argument_const(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_ty: Option<TyId<'db>>,
        evaluate: bool,
    ) -> Result<Self, ArgumentFailure<'db>> {
        if evaluate {
            self.evaluate_const_arg(db, expected_ty)
        } else {
            self.check_const_metadata(db, expected_ty)
        }
    }

    /// Whether application must retain this const argument as deferred metadata.
    pub(crate) fn preserves_const_arg_metadata(self, db: &'db dyn HirAnalysisDb) -> bool {
        matches!(self.data(db), TyData::ConstTy(ct)
        if matches!(ct.data(db), ConstTyData::UnEvaluated { policy, .. } if policy.preserves_metadata()))
    }

    pub(crate) fn check_const_ty_without_eval(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_ty: Option<TyId<'db>>,
    ) -> Result<TyId<'db>, InvalidCause<'db>> {
        self.check_const_metadata(db, expected_ty)
            .map_err(ArgumentFailure::into_cause)
    }

    fn check_const_metadata(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_ty: Option<TyId<'db>>,
    ) -> Result<TyId<'db>, ArgumentFailure<'db>> {
        match (expected_ty, self.data(db)) {
            (Some(expected_const_ty), TyData::ConstTy(const_ty)) => {
                if expected_const_ty.has_invalid(db) {
                    return Err(ArgumentFailure::invalid_expectation(db, expected_const_ty));
                }
                if matches!(
                    const_ty.data(db),
                    ConstTyData::UnEvaluated {
                        policy: UnevaluatedConstPolicy::DeferValidation,
                        ..
                    }
                ) {
                    return Ok(TyId::const_ty(db, const_ty.with_ty(db, expected_const_ty)));
                }
                if matches!(const_ty.data(db), ConstTyData::UnEvaluated { .. }) {
                    return super::const_ty::validate_unevaluated_const_arg(
                        db,
                        *const_ty,
                        Some(expected_const_ty),
                    )
                    .map(|validated| TyId::const_ty(db, validated.const_ty));
                }
                let ty = super::const_ty::check_const_argument_type(
                    db,
                    const_ty.ty(db),
                    Some(expected_const_ty),
                    &mut UnificationTable::new(db),
                )?;
                Ok(TyId::const_ty(db, const_ty.with_ty(db, ty)))
            }
            // An argument that is already invalid keeps its own cause.
            (Some(_), TyData::Invalid(cause)) => Err(ArgumentFailure::Forwarded(cause.clone())),
            (Some(expected_const_ty), _) => {
                if expected_const_ty.has_invalid(db) {
                    Err(ArgumentFailure::invalid_expectation(db, expected_const_ty))
                } else {
                    Err(ArgumentFailure::Local(InvalidCause::ConstTyExpected {
                        expected: expected_const_ty,
                    }))
                }
            }
            (None, TyData::ConstTy(const_ty)) => {
                if let ConstTyData::UnEvaluated { body, capture, .. } = const_ty.data(db) {
                    let evaluated = super::ty_lower::lower_type_expr_body_with_capture(
                        db,
                        crate::hir_def::Partial::Present(*body),
                        capture.clone(),
                        super::const_ty::ConstBodyLowering::Eager,
                    );
                    if !evaluated.has_invalid(db) {
                        return Ok(evaluated);
                    }
                    if let Some(cause) = evaluated.invalid_cause(db)
                        && !matches!(cause, InvalidCause::ConstTyMismatch { .. })
                    {
                        return Err(ArgumentFailure::Local(cause));
                    }
                }
                Err(ArgumentFailure::Local(InvalidCause::NormalTypeExpected {
                    given: TyId::const_ty(db, *const_ty),
                }))
            }
            (None, _) => Ok(self),
        }
    }

    /// Check if this type contains an associated type of a type parameter
    pub fn contains_assoc_ty_of_param(self, db: &'db dyn HirAnalysisDb) -> bool {
        use crate::analysis::ty::visitor::{TyVisitable, TyVisitor, walk_ty};

        struct AssocTyOfParamChecker<'db> {
            db: &'db dyn HirAnalysisDb,
            found: bool,
        }

        impl<'db> TyVisitor<'db> for AssocTyOfParamChecker<'db> {
            fn db(&self) -> &'db dyn HirAnalysisDb {
                self.db
            }

            fn visit_ty(&mut self, ty: TyId<'db>) {
                if self.found {
                    return;
                }
                if let TyData::AssocTy(assoc_ty) = ty.data(self.db) {
                    // Check if the trait instance's self type is a type parameter
                    if matches!(
                        assoc_ty.trait_.self_ty(self.db).data(self.db),
                        TyData::TyParam(_)
                    ) {
                        self.found = true;
                        return;
                    }
                }

                walk_ty(self, ty);
            }
        }

        let mut checker = AssocTyOfParamChecker { db, found: false };
        self.visit_with(&mut checker);
        checker.found
    }

    /// Folds over a series of type applications from left to right.
    ///
    /// For example, given base type B and arg types [A1, A2, A3],
    /// foldl would produce ((B A1) A2) A3).
    pub fn foldl(db: &'db dyn HirAnalysisDb, base: Self, args: &[Self]) -> Self {
        Self::foldl_reporting(db, base, args, |_, _| {})
    }

    pub(crate) fn foldl_reporting(
        db: &'db dyn HirAnalysisDb,
        base: Self,
        args: &[Self],
        report: impl FnMut(usize, &InvalidCause<'db>),
    ) -> Self {
        Self::foldl_reporting_operands(db, base, args, report, |_, _| {})
    }

    pub(crate) fn foldl_reporting_operands(
        db: &'db dyn HirAnalysisDb,
        mut base: Self,
        args: &[Self],
        mut report: impl FnMut(usize, &InvalidCause<'db>),
        mut observe: impl FnMut(TyId<'db>, Option<TyId<'db>>),
    ) -> Self {
        for (i, arg) in args.iter().enumerate() {
            if base.applicable_ty(db).is_some() {
                base = Self::app_reporting(db, base, *arg, |cause| report(i, cause), &mut observe);
            } else {
                let cause = InvalidCause::TooManyGenericArgs {
                    expected: i,
                    given: args.len(),
                };
                report(i, &cause);
                return Self::invalid(db, cause);
            }
        }
        base
    }

    pub fn invalid(db: &'db dyn HirAnalysisDb, cause: InvalidCause<'db>) -> Self {
        Self::new(db, TyData::Invalid(cause))
    }

    pub(crate) fn from_hir_prim_ty(db: &'db dyn HirAnalysisDb, hir_prim: HirPrimTy) -> Self {
        if hir_prim == HirPrimTy::Type {
            return Self::type_ty(db);
        }
        Self::new(db, TyData::TyBase(TyBase::from_hir_prim_ty(db, hir_prim)))
    }

    pub(crate) fn evaluate_const_ty(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_ty: Option<TyId<'db>>,
    ) -> Result<TyId<'db>, InvalidCause<'db>> {
        self.evaluate_const_arg(db, expected_ty)
            .map_err(ArgumentFailure::into_cause)
    }

    fn evaluate_const_arg(
        self,
        db: &'db dyn HirAnalysisDb,
        expected_ty: Option<TyId<'db>>,
    ) -> Result<TyId<'db>, ArgumentFailure<'db>> {
        match (expected_ty, self.data(db)) {
            (Some(expected_const_ty), TyData::ConstTy(const_ty)) => {
                if expected_const_ty.has_invalid(db) {
                    Err(ArgumentFailure::invalid_expectation(db, expected_const_ty))
                } else {
                    let (evaluated_const_ty, origin) =
                        super::const_ty::evaluate_const_ty(db, *const_ty, Some(expected_const_ty));
                    let evaluated_const_ty_ty = evaluated_const_ty.ty(db);
                    if let Some(cause) = evaluated_const_ty_ty.invalid_cause(db) {
                        Err(origin.failure(cause))
                    } else {
                        Ok(TyId::const_ty(db, evaluated_const_ty))
                    }
                }
            }

            // An argument that is already invalid keeps its own cause.
            (Some(_), TyData::Invalid(cause)) => Err(ArgumentFailure::Forwarded(cause.clone())),

            (Some(expected_const_ty), _) => {
                if expected_const_ty.has_invalid(db) {
                    Err(ArgumentFailure::invalid_expectation(db, expected_const_ty))
                } else {
                    Err(ArgumentFailure::Local(InvalidCause::ConstTyExpected {
                        expected: expected_const_ty,
                    }))
                }
            }

            (None, TyData::ConstTy(const_ty)) => {
                if let ConstTyData::UnEvaluated { body, capture, .. } = const_ty.data(db) {
                    let evaluated = super::ty_lower::lower_type_expr_body_with_capture(
                        db,
                        crate::hir_def::Partial::Present(*body),
                        capture.clone(),
                        super::const_ty::ConstBodyLowering::Eager,
                    );
                    if !evaluated.has_invalid(db) {
                        return Ok(evaluated);
                    }
                    if let Some(cause) = evaluated.invalid_cause(db)
                        && !matches!(cause, InvalidCause::ConstTyMismatch { .. })
                    {
                        return Err(ArgumentFailure::Local(cause));
                    }
                }
                Err(ArgumentFailure::Local(InvalidCause::NormalTypeExpected {
                    given: TyId::const_ty(db, *const_ty),
                }))
            }

            (None, _) => Ok(self),
        }
    }

    /// Returns the property of the type that can be applied to the `self`.
    pub fn applicable_ty(self, db: &'db dyn HirAnalysisDb) -> Option<ApplicableTyProp<'db>> {
        match self.kind(db) {
            Kind::Star
            | Kind::Shape
            | Kind::Const
            | Kind::Constraint
            | Kind::Param(_)
            | Kind::Var(_) => None,
            Kind::Abs(inner) => Some(ApplicableTyProp {
                kind: inner.0.clone(),
                const_ty: None,
            }),
            Kind::ConstAbs(inner) => Some(ApplicableTyProp {
                kind: Kind::Const,
                const_ty: Some(inner.0.ty()),
            }),
            Kind::Any => Some(ApplicableTyProp {
                kind: Kind::Any,
                const_ty: None,
            }),
        }
    }

    /// Returns the number of fields for tuple types and structs
    pub fn field_count(self, db: &'db dyn HirAnalysisDb) -> usize {
        if self.is_tuple(db) {
            let (_, elems) = self.decompose_ty_app(db);
            elems.len()
        } else if let Some(closure) = self.as_closure(db) {
            closure.captures(db).len()
        } else if let Some(adt_def) = self.adt_def(db) {
            match adt_def.adt_ref(db) {
                AdtRef::Struct(_) => adt_def.fields(db)[0].num_types(),
                _ => 0,
            }
        } else {
            0
        }
    }

    /// Returns the field types for tuple types and structs
    pub fn field_types(self, db: &'db dyn HirAnalysisDb) -> Vec<TyId<'db>> {
        ty_field_types(db, self).clone()
    }
}

// Borrow checking and layout code ask for the same aggregates' field types
// repeatedly; instantiating ADT field shapes is not free.
#[salsa::tracked]
fn ty_field_types<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Vec<TyId<'db>> {
    if ty.is_tuple(db) {
        let (_, elems) = ty.decompose_ty_app(db);
        elems.to_vec()
    } else if let Some(closure) = ty.as_closure(db) {
        closure.captures(db).to_vec()
    } else if let Some(adt_def) = ty.adt_def(db) {
        match adt_def.adt_ref(db) {
            // A field's type normalized, as layouts see an associated type's
            // field, `<K as Tr>::Out`, as the type it names.
            AdtRef::Struct(_) => {
                let args = ty.generic_args(db);
                (0..adt_def.fields(db)[0].num_types())
                    .map(|idx| {
                        normalize_ty(
                            db,
                            instantiate_adt_field_shape(db, adt_def, 0, idx, args),
                            adt_def.scope(db),
                            PredicateListId::empty_list(db),
                        )
                    })
                    .collect()
            }
            _ => vec![],
        }
    } else {
        vec![]
    }
}

fn is_uninhabited_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
) -> bool {
    false
}

fn is_uninhabited_in_cycle_initial<'db>(
    _: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _: TyId<'db>,
    _: Option<ScopeId<'db>>,
    _: PredicateListId<'db>,
) -> bool {
    false
}

fn ty_is_uninhabited_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: Option<ScopeId<'db>>,
    assumptions: PredicateListId<'db>,
    eval_const_len: bool,
) -> bool {
    UninhabitedCx::new(db, scope, assumptions, eval_const_len)
        .ty(ty, 0)
        .0
}

fn ty_is_enum_variant_uninhabited_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    variant_idx: usize,
    scope: Option<ScopeId<'db>>,
    assumptions: PredicateListId<'db>,
    eval_const_len: bool,
) -> bool {
    let mut cx = UninhabitedCx::new(db, scope, assumptions, eval_const_len);
    let ty = cx.normalize(ty, scope);
    if let Some(adt_def) = ty.adt_def(db)
        && matches!(adt_def.adt_ref(db), AdtRef::Enum(_))
        && ty.generic_args(db).len() == adt_def.params(db).len()
        && variant_idx < adt_def.fields(db).len()
    {
        cx.variant(adt_def, ty.generic_args(db), variant_idx, 0).0
    } else {
        false
    }
}

/// The search behind [`TyId::is_uninhabited_in`]. A type reached again
/// while it is being searched, or below the depth cap, counts as inhabited,
/// so a recursive type is inhabited and an uninhabited answer never depends
/// on a cut-off; an inhabited answer that does is not memoized.
struct UninhabitedCx<'db> {
    db: &'db dyn HirAnalysisDb,
    scope: Option<ScopeId<'db>>,
    assumptions: PredicateListId<'db>,
    eval_const_len: bool,
    memo: FxHashMap<TyId<'db>, bool>,
    visiting: FxHashSet<TyId<'db>>,
}

impl<'db> UninhabitedCx<'db> {
    const MAX_DEPTH: usize = 128;

    fn new(
        db: &'db dyn HirAnalysisDb,
        scope: Option<ScopeId<'db>>,
        assumptions: PredicateListId<'db>,
        eval_const_len: bool,
    ) -> Self {
        Self {
            db,
            scope,
            assumptions,
            eval_const_len,
            memo: FxHashMap::default(),
            visiting: FxHashSet::default(),
        }
    }

    fn normalize(&self, ty: TyId<'db>, scope: Option<ScopeId<'db>>) -> TyId<'db> {
        match scope {
            Some(scope) if ty.has_projection(self.db) => {
                normalize_ty(self.db, ty, scope, self.assumptions)
            }
            _ => ty,
        }
    }

    /// Whether `ty` is uninhabited, and whether an inhabited answer depends
    /// on a cycle or the depth cap.
    fn ty(&mut self, ty: TyId<'db>, depth: usize) -> (bool, bool) {
        let ty = self.normalize(ty, self.scope);
        if let Some(&cached) = self.memo.get(&ty) {
            return (cached, false);
        }
        if depth > Self::MAX_DEPTH || !self.visiting.insert(ty) {
            return (false, true);
        }
        let db = self.db;
        let depth = depth + 1;
        let (uninhabited, cut) = 'parts: {
            if ty.is_never(db) {
                break 'parts (true, false);
            }
            if let Some((_, target)) = ty.as_capability(db) {
                break 'parts self.ty(target, depth);
            }
            if ty.is_tuple(db) || ty.as_closure(db).is_some() {
                break 'parts self.any(ty.field_types(db), depth);
            }
            if ty.is_array(db) {
                let (_, args) = ty.decompose_ty_app(db);
                let len = if self.eval_const_len {
                    args.get(1).and_then(|&len_ty| {
                        demand_concrete_array_length(db, len_ty, len_ty)
                            .ok()
                            .flatten()
                            .and_then(|len| len.to_usize())
                    })
                } else {
                    ty.array_len(db)
                };
                break 'parts match args.first() {
                    Some(&elem) if len.is_some_and(|len| len > 0) => self.ty(elem, depth),
                    _ => (false, false),
                };
            }
            let Some(adt_def) = ty.adt_def(db) else {
                break 'parts (false, false);
            };
            let args = ty.generic_args(db);
            if args.len() != adt_def.params(db).len() {
                break 'parts (false, false);
            }
            if matches!(adt_def.adt_ref(db), AdtRef::Struct(_)) {
                break 'parts self.variant(adt_def, args, 0, depth);
            }
            let variants = adt_def.fields(db);
            if variants.iter().any(|fields| fields.num_types() == 0) {
                break 'parts (false, false);
            }
            let mut cut = false;
            for (variant_idx, _) in variants.iter().enumerate() {
                let (uninhabited, variant_cut) = self.variant(adt_def, args, variant_idx, depth);
                cut |= variant_cut;
                if !uninhabited {
                    break 'parts (false, cut);
                }
            }
            (true, false)
        };
        self.visiting.remove(&ty);
        if uninhabited || !cut {
            self.memo.insert(ty, uninhabited);
        }
        (uninhabited, cut)
    }

    /// Whether some field of `variant_idx` (the fields of a struct) is
    /// uninhabited.
    fn variant(
        &mut self,
        adt_def: AdtDef<'db>,
        args: &[TyId<'db>],
        variant_idx: usize,
        depth: usize,
    ) -> (bool, bool) {
        let field_scope = Some(self.scope.unwrap_or_else(|| adt_def.scope(self.db)));
        let fields: Vec<_> = (0..adt_def.fields(self.db)[variant_idx].num_types())
            .map(|field_idx| {
                self.normalize(
                    instantiate_adt_field_shape(self.db, adt_def, variant_idx, field_idx, args),
                    field_scope,
                )
            })
            .collect();
        self.any(fields, depth)
    }

    fn any(&mut self, tys: Vec<TyId<'db>>, depth: usize) -> (bool, bool) {
        let mut cut = false;
        for ty in tys {
            let (uninhabited, ty_cut) = self.ty(ty, depth);
            if uninhabited {
                return (true, false);
            }
            cut |= ty_cut;
        }
        (false, cut)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ApplicableTyProp<'db> {
    /// A kind of the applicable type.
    pub kind: Kind<'db>,
    /// An expected type of const type if the applicable type is a const type.
    pub const_ty: Option<TyId<'db>>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TyData<'db> {
    /// Type variable.
    TyVar(TyVar<'db>),

    /// Type Parameter.
    TyParam(TyParam<'db>),

    AssocTy(AssocTy<'db>),

    /// Qualified type, e.g., `<T as Iterator>`.
    QualifiedTy(TraitInstId<'db>),

    // Type application,
    // e.g., `Option<i32>` is represented as `TApp(TyConst(Option), TyConst(i32))`.
    TyApp(TyId<'db>, TyId<'db>),

    /// A concrete type, e.g., `i32`, `u32`, `bool`, `String`, `Result` etc.
    TyBase(TyBase<'db>),

    ConstTy(ConstTyId<'db>),

    /// A stuck (neutral) compile-time type evaluation, e.g., `tree(T, N)` when
    /// `N` is an abstract generic parameter or inference variable.
    TypeEval(TypeEvalId<'db>),

    /// A never(bottom) type.
    Never,

    // Invalid type which means the type is ill-formed.
    // This type can be unified with any other types.
    // NOTE: For type soundness check in this level, we don't consider trait satisfiability.
    Invalid(InvalidCause<'db>),
}

/// A stuck compile-time `Type -> Type` evaluation paired with its static kind
/// and the capability profile requested by the enclosing item.
#[salsa::interned]
#[derive(Debug)]
pub struct TypeEvalId<'db> {
    pub data: TypeEvalData<'db>,
    pub kind: Kind<'db>,
    #[returns(copy)]
    pub profile: super::const_check::EvalProfile,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TypeEvalData<'db> {
    /// Canonical neutral call: `tree(T, N)` or `rpow<H>(N)`.
    Call {
        callee: CallableDef<'db>,
        generic_args: Vec<TyId<'db>>,
        args: Vec<TypeEvalArg<'db>>,
    },
    /// General neutral type expression: `if BIG { u256 } else { u64 }`.
    Expr {
        body: Body<'db>,
        capture: ConstCaptureEnv<'db>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TypeEvalArg<'db> {
    Type(TyId<'db>),
    Const(ConstTyId<'db>),
}

impl<'db> TypeEvalId<'db> {
    pub fn pretty_print_with_mode(self, db: &'db dyn HirAnalysisDb, mode: TypePrintMode) -> String {
        self.pretty_print_inner(db, mode, TyPrintOptions::default())
    }

    fn pretty_print_inner(
        self,
        db: &'db dyn HirAnalysisDb,
        mode: TypePrintMode,
        opts: TyPrintOptions<'db>,
    ) -> String {
        match self.data(db) {
            TypeEvalData::Call {
                callee,
                generic_args,
                args,
            } => {
                let (name, consumed) = callee.name(db).map_or_else(
                    || ("<fn>".to_string(), 0),
                    |n| callable_display_name(db, callee.scope(), n, generic_args, opts),
                );
                let visible_generics = &generic_args[consumed..];
                let generics = if visible_generics.is_empty() {
                    String::new()
                } else {
                    let g = visible_generics
                        .iter()
                        .map(|ty| ty.pretty_print_inner(db, mode, opts))
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!("<{g}>")
                };
                let arg_str = args
                    .iter()
                    .map(|arg| match arg {
                        TypeEvalArg::Type(ty) => ty.pretty_print_inner(db, mode, opts),
                        TypeEvalArg::Const(c) => c.pretty_print_with_mode_and_opts(db, mode, opts),
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{name}{generics}({arg_str})")
            }
            TypeEvalData::Expr { .. } => "<type expr>".to_string(),
        }
    }
}

/// A closure expression within the body that contains it, at the mode that
/// body is checked at: each body of a `mut?` function defines its own
/// closure.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ClosureDef<'db> {
    pub body: Body<'db>,
    pub expr: ExprId,
    pub mode: Option<BorrowKind>,
}

/// The type of a closure expression: an environment of captured values and a
/// function of the closure's parameters. Closures are values of this type
/// and implement the core callable traits at the shape of their parameters
/// (see `ty::closure`).
#[salsa::interned]
#[derive(Debug)]
pub struct ClosureTy<'db> {
    #[returns(copy)]
    pub def: ClosureDef<'db>,
    /// Generic arguments of the item whose body defines the closure. The
    /// closure's semantic instances substitute the parent's typed-body
    /// template with these.
    pub parent_args: Vec<TyId<'db>>,
    /// Environment field types, one per captured binding, in capture order.
    pub captures: Vec<TyId<'db>>,
    /// The parameters' shapes: each an owned value, a view or `mut`
    /// access, or a product of parts.
    pub params: Vec<Shape<'db>>,
    #[returns(copy)]
    pub ret_ty: TyId<'db>,
    /// The effects the body uses that its own `with` blocks do not provide:
    /// its row `E`, which the caller of each call provides.
    pub effects: Vec<RowComponent<'db>>,
}

impl<'db> ClosureTy<'db> {
    pub fn pretty_print(self, db: &'db dyn HirAnalysisDb) -> String {
        self.pretty_print_with_opts(db, TyPrintOptions::default())
    }

    pub(crate) fn pretty_print_with_opts(
        self,
        db: &'db dyn HirAnalysisDb,
        opts: TyPrintOptions<'db>,
    ) -> String {
        let params = self
            .params(db)
            .iter()
            .map(|param| match param {
                Shape::Access(BorrowKind::Ref, ty) => ty.pretty_print_with_opts(db, opts),
                _ => param.pretty_print_product_with_opts(db, opts),
            })
            .collect::<Vec<_>>()
            .join(", ");
        format!(
            "|{params}| -> {}",
            self.ret_ty(db).pretty_print_with_opts(db, opts)
        )
    }
}

/// The aborting call that stopped a constant evaluation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ConstAbort<'db> {
    /// `core::panic()`.
    Panic,
    /// `core::panic_code(code)`.
    PanicCode(U256),
    /// `core::panic_with_value(value)`, by the value's type.
    PanicWithValue(TyId<'db>),
    /// `core::todo()`.
    Todo,
    /// `std::evm::revert_empty()`.
    RevertEmpty,
}

impl<'db> ConstAbort<'db> {
    pub(crate) fn headline(self) -> &'static str {
        match self {
            Self::RevertEmpty => "revert in const context",
            Self::Panic | Self::PanicCode(_) | Self::PanicWithValue(_) | Self::Todo => {
                "panic in const context"
            }
        }
    }

    /// What the aborting call does, as a diagnostic label.
    pub(crate) fn label(self, db: &'db dyn HirAnalysisDb) -> String {
        match self {
            Self::Panic => "panics here".into(),
            Self::PanicCode(code) => format!("panics with code {code:#x}"),
            Self::PanicWithValue(ty) => {
                format!("panics with a value of type `{}`", ty.pretty_print(db))
            }
            Self::Todo => "reaches `todo()`".into(),
            Self::RevertEmpty => "reverts here".into(),
        }
    }

    /// What a constant evaluation that stopped here did.
    pub(crate) fn reason(self, db: &'db dyn HirAnalysisDb) -> String {
        match self {
            Self::Panic => "panicked".into(),
            Self::PanicCode(code) => format!("panicked with code {code:#x}"),
            Self::PanicWithValue(ty) => {
                format!("panicked with a value of type `{}`", ty.pretty_print(db))
            }
            Self::Todo => "reached `todo()`".into(),
            Self::RevertEmpty => "reverted".into(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum InvalidCause<'db> {
    PendingDependency(
        super::trait_resolution::PendingReason,
        Option<crate::hir_def::Mod<'db>>,
    ),
    /// Type is not fully applied where it is required.
    NotFullyApplied,

    /// `ref T` or `mut T` written where a type is required. Modes appear only
    /// on parameters and in projection return shapes.
    ModeNotType,

    /// `ref` or `mut` as a generic argument of anything but an associated
    /// shape.
    ModeArgNotShape,

    /// `_` as a generic argument of anything but a call.
    InferArgOutsideCall,
    KindArgOutsideType,
    NamedKindInType,

    /// An associated type binding as a generic argument of anything but a
    /// trait.
    AssocBindingNotOnTrait,

    /// A `#[view]` type held as part of another type.
    ViewPart {
        view: TyId<'db>,
    },

    /// Kind mismatch between two types.
    KindMismatch {
        expected: Option<Kind<'db>>,
        given: TyId<'db>,
    },

    TooManyGenericArgs {
        expected: usize,
        given: usize,
    },

    StringTooLarge {
        max: usize,
        given: usize,
    },

    InvalidConstParamTy,

    RecursiveConstParamTy,

    /// Marks a const parameter type that is still unknown during cycle recovery.
    /// Lowered types can carry this marker in their assumptions. The marker
    /// itself emits no diagnostic.
    CycleRecovery,

    /// The given type doesn't match the expected const type.
    ConstTyMismatch {
        expected: TyId<'db>,
        given: TyId<'db>,
    },

    /// The given type is not a const type where it is required.
    ConstTyExpected {
        expected: TyId<'db>,
    },

    /// The given type is const type where it is *NOT* required.
    NormalTypeExpected {
        given: TyId<'db>,
    },

    /// Type alias parameter is not bound.
    /// NOTE: In our type system, type alias is a macro, so we can't perform
    /// partial application to type alias.
    UnboundTypeAliasParam {
        alias: HirTypeAlias<'db>,
        n_given_args: usize,
    },

    AliasCycle(
        // SAFETY: A `SmallVec` owns its elements.
        #[salsa_value(unsafe(prove(HirTypeAlias<'db>: salsa::SalsaValue)))]
        SmallVec<HirTypeAlias<'db>, 4>,
    ),

    // The given expression is not supported yet in the const type context.
    // TODO: Remove this error kind and introduce a new error kind for more specific cause when
    // type inference is implemented.
    InvalidConstTyExpr {
        body: Body<'db>,
    },

    ConstEvalUnsupported {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalAssertionFailed {
        body: Body<'db>,
        expr: ExprId,
        message: Option<String>,
    },

    /// An aborting call was reached in const evaluation.
    ConstEvalAborted {
        body: Body<'db>,
        expr: ExprId,
        abort: ConstAbort<'db>,
    },

    ConstEvalNonConstCall {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalCapabilityDenied {
        body: Body<'db>,
        expr: ExprId,
        required: super::const_check::EvalProfile,
    },

    ConstEvalDivisionByZero {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalOutOfBounds {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalInvalidOperation {
        body: Body<'db>,
        expr: ExprId,
        message: String,
    },

    ConstEvalUserFail {
        body: Body<'db>,
        expr: ExprId,
        report: std::sync::Arc<crate::analysis::diagnostics::UserReport<'db>>,
    },

    ConstEvalInvalidBorrow {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalInvalidProviderUse {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalVariantMismatch {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalUninitializedLocal {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalInvariant {
        body: Body<'db>,
        expr: ExprId,
        message: String,
    },

    ConstEvalArithmeticOverflow {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalNegativeExponent {
        body: Body<'db>,
        expr: ExprId,
    },

    /// An integer literal a const body evaluates does not fit its type.
    IntLiteralOutOfRange {
        body: Body<'db>,
        expr: ExprId,
        literal: String,
        ty: TyId<'db>,
    },

    ConstEvalStepLimitExceeded {
        body: Body<'db>,
        expr: ExprId,
    },

    ConstEvalRecursionLimitExceeded {
        body: Body<'db>,
        expr: ExprId,
    },

    /// The const's definition requires its own value (directly or through a
    /// cycle of const items).
    ConstEvalRecursiveConst {
        body: Body<'db>,
        expr: ExprId,
    },

    /// Evaluation reached a body that fails its semantic analysis, which
    /// `diagnostic` reports.
    ConstEvalBodyCheck {
        body: Body<'db>,
        expr: ExprId,
        diagnostic: SemanticDiagnosticId<'db>,
    },

    /// Lowering this type re-entered itself (a `lower_hir_ty` salsa cycle
    /// that converged without resolving). Most cyclic shapes are caught by
    /// dedicated checks (alias cycles, recursive types, cyclic trait
    /// bounds); this cause keeps any uncovered shape loud instead of
    /// silently invalid.
    TypeLoweringCycle,

    /// Normalizing this type needed more nested projections, or larger ones,
    /// than the normalizer allows.
    TypeNormalizationLimit,

    /// A projection resolved through an impl whose definition of it can't be
    /// normalized within the limits; reported at the impl.
    DivergentAssocTy,

    // TraitConstraintNotSat(PredicateId),
    ParseError,

    /// Path resolution failed during type lowering
    PathResolutionFailed {
        path: PathId<'db>,
    },

    NotAType(PathRes<'db>),

    /// A fault of a written trait family (`trait Name<..>`).
    Family(Box<super::family_fault::FamilyFault<'db>>),

    /// `Other` indicates the cause is already reported in other analysis
    /// passes, e.g., parser or name resolution.
    Other,
}

impl<'db> InvalidCause<'db> {
    /// An evaluation fault with the expression it occurred at and its label.
    /// Type checking reports faults in instantiated call return types and
    /// leaves other specialized layouts to concrete demand; any other invalid
    /// type has an upstream report.
    pub(crate) fn const_eval_fault(&self) -> Option<(Body<'db>, ExprId, String)> {
        match self {
            InvalidCause::ConstEvalUnsupported { body, expr } => Some((
                *body,
                *expr,
                "the expression cannot be evaluated at compile time".to_string(),
            )),
            InvalidCause::ConstEvalAssertionFailed { body, expr, .. } => Some((
                *body,
                *expr,
                "assertion failed in const context".to_string(),
            )),
            InvalidCause::ConstEvalAborted { body, expr, abort } => {
                Some((*body, *expr, abort.headline().to_string()))
            }
            InvalidCause::ConstEvalNonConstCall { body, expr } => Some((
                *body,
                *expr,
                "unsupported call in const context".to_string(),
            )),
            InvalidCause::ConstEvalCapabilityDenied {
                body,
                expr,
                required,
            } => Some((
                *body,
                *expr,
                format!(
                    "reflection query requires `{}` capability profile",
                    required.name()
                ),
            )),
            InvalidCause::ConstEvalDivisionByZero { body, expr } => Some((
                *body,
                *expr,
                "division by zero in const context".to_string(),
            )),
            InvalidCause::ConstEvalOutOfBounds { body, expr } => Some((
                *body,
                *expr,
                "index out of bounds in const context".to_string(),
            )),
            InvalidCause::ConstEvalInvalidOperation {
                body,
                expr,
                message,
            } => Some((
                *body,
                *expr,
                format!("invalid operation in const context: {message}"),
            )),
            InvalidCause::ConstEvalUserFail { body, expr, report } => {
                Some((*body, *expr, report.message.clone()))
            }
            InvalidCause::ConstEvalInvalidBorrow { body, expr } => {
                Some((*body, *expr, "invalid borrow in const context".to_string()))
            }
            InvalidCause::ConstEvalInvalidProviderUse { body, expr } => Some((
                *body,
                *expr,
                "invalid effect provider in const context".to_string(),
            )),
            InvalidCause::ConstEvalVariantMismatch { body, expr } => Some((
                *body,
                *expr,
                "variant mismatch in const context".to_string(),
            )),
            InvalidCause::ConstEvalUninitializedLocal { body, expr } => Some((
                *body,
                *expr,
                "uninitialized value in const context".to_string(),
            )),
            InvalidCause::ConstEvalInvariant {
                body,
                expr,
                message,
            } => Some((
                *body,
                *expr,
                format!("compiler invariant failed during const evaluation: {message}"),
            )),
            InvalidCause::ConstEvalArithmeticOverflow { body, expr } => Some((
                *body,
                *expr,
                "arithmetic overflow in const context".to_string(),
            )),
            InvalidCause::ConstEvalNegativeExponent { body, expr } => Some((
                *body,
                *expr,
                "negative exponent in const context".to_string(),
            )),
            InvalidCause::IntLiteralOutOfRange { body, expr, .. } => {
                Some((*body, *expr, "integer literal out of range".to_string()))
            }
            InvalidCause::ConstEvalStepLimitExceeded { body, expr } => Some((
                *body,
                *expr,
                "const evaluation exceeded the step limit".to_string(),
            )),
            InvalidCause::ConstEvalRecursionLimitExceeded { body, expr } => Some((
                *body,
                *expr,
                "const evaluation exceeded the recursion limit".to_string(),
            )),
            InvalidCause::ConstEvalRecursiveConst { body, expr } => {
                Some((*body, *expr, "recursive constant definition".to_string()))
            }
            InvalidCause::ConstEvalBodyCheck { body, expr, .. } => Some((
                *body,
                *expr,
                "evaluated body fails its analysis".to_string(),
            )),
            _ => None,
        }
    }
}

impl InvalidCause<'_> {
    pub fn pretty_print(&self, db: &dyn HirAnalysisDb) -> String {
        match self {
            InvalidCause::PendingDependency(reason, _) => reason.message().into(),
            InvalidCause::KindMismatch { expected, given } => format!(
                "KindMismatch {{ expected: {:?}, given: {} }}",
                expected.as_ref().map(|k| k.pretty_print(db)),
                given.pretty_print(db)
            ),
            InvalidCause::ConstTyMismatch { expected, given } => format!(
                "ConstTyMismatch {{ expected: {}, given: {} }}",
                expected.pretty_print(db),
                given.pretty_print(db)
            ),
            InvalidCause::StringTooLarge { max, given } => {
                format!("StringTooLarge {{ max: {max}, given: {given} }}")
            }
            InvalidCause::ConstTyExpected { expected } => {
                format!("ConstTyExpected({})", expected.pretty_print(db))
            }
            InvalidCause::NormalTypeExpected { given } => {
                format!("NormallTyExpected({})", given.pretty_print(db))
            }
            InvalidCause::UnboundTypeAliasParam {
                alias,
                n_given_args,
            } => {
                format!(
                    "UnboundTypeAliasParam {{ alias: {:?},  given: {n_given_args} }}",
                    alias.name(db).to_opt().map(|i| i.data(db)),
                )
            }
            InvalidCause::AliasCycle(v) => format!("AliasCycle(len={})", v.len()),
            InvalidCause::PathResolutionFailed { path } => {
                format!("PathResolutionFailed({})", path.pretty_print(db))
            }
            InvalidCause::NotAType(res) => format!(
                "NotAType({})",
                res.pretty_path(db)
                    .unwrap_or_else(|| res.kind_name().into())
            ),
            InvalidCause::ViewPart { view } => format!("ViewPart({})", view.pretty_print(db)),
            InvalidCause::NotFullyApplied
            | InvalidCause::ModeNotType
            | InvalidCause::ModeArgNotShape
            | InvalidCause::InferArgOutsideCall
            | InvalidCause::NamedKindInType
            | InvalidCause::KindArgOutsideType
            | InvalidCause::AssocBindingNotOnTrait
            | InvalidCause::TooManyGenericArgs { .. }
            | InvalidCause::InvalidConstParamTy
            | InvalidCause::RecursiveConstParamTy
            | InvalidCause::CycleRecovery
            | InvalidCause::ParseError
            | InvalidCause::Other => format!("{self:?}"),

            InvalidCause::InvalidConstTyExpr { body: _ } => "InvalidConstTyExpr".into(),
            InvalidCause::ConstEvalUnsupported { .. } => "ConstEvalUnsupported".into(),
            InvalidCause::ConstEvalAssertionFailed { .. } => "ConstEvalAssertionFailed".into(),
            InvalidCause::ConstEvalNonConstCall { .. } => "ConstEvalNonConstCall".into(),
            InvalidCause::ConstEvalCapabilityDenied { .. } => "ConstEvalCapabilityDenied".into(),
            InvalidCause::ConstEvalDivisionByZero { .. } => "ConstEvalDivisionByZero".into(),
            InvalidCause::ConstEvalOutOfBounds { .. } => "ConstEvalOutOfBounds".into(),
            InvalidCause::ConstEvalInvalidOperation { .. } => "ConstEvalInvalidOperation".into(),
            InvalidCause::ConstEvalUserFail { .. } => "ConstEvalUserFail".into(),
            InvalidCause::ConstEvalInvalidBorrow { .. } => "ConstEvalInvalidBorrow".into(),
            InvalidCause::ConstEvalInvalidProviderUse { .. } => {
                "ConstEvalInvalidProviderUse".into()
            }
            InvalidCause::ConstEvalVariantMismatch { .. } => "ConstEvalVariantMismatch".into(),
            InvalidCause::ConstEvalUninitializedLocal { .. } => {
                "ConstEvalUninitializedLocal".into()
            }
            InvalidCause::ConstEvalInvariant { .. } => "ConstEvalInvariant".into(),
            InvalidCause::ConstEvalArithmeticOverflow { .. } => {
                "ConstEvalArithmeticOverflow".into()
            }
            InvalidCause::ConstEvalNegativeExponent { .. } => "ConstEvalNegativeExponent".into(),
            InvalidCause::IntLiteralOutOfRange { ty, .. } => {
                format!("IntLiteralOutOfRange({})", ty.pretty_print(db))
            }
            InvalidCause::ConstEvalAborted { abort, .. } => {
                format!("ConstEvalAborted({})", abort.reason(db))
            }
            InvalidCause::ConstEvalStepLimitExceeded { .. } => "ConstEvalStepLimitExceeded".into(),
            InvalidCause::ConstEvalRecursionLimitExceeded { .. } => {
                "ConstEvalRecursionLimitExceeded".into()
            }
            InvalidCause::ConstEvalRecursiveConst { .. } => "ConstEvalRecursiveConst".into(),
            InvalidCause::ConstEvalBodyCheck { .. } => "ConstEvalBodyCheck".into(),
            InvalidCause::TypeLoweringCycle => "TypeLoweringCycle".into(),
            InvalidCause::TypeNormalizationLimit => "TypeNormalizationLimit".into(),
            InvalidCause::Family(fault) => fault.describe(db),
            InvalidCause::DivergentAssocTy => "DivergentAssocTy".into(),
        }
    }
}

fn string_capacity_from_const_ty(db: &dyn HirAnalysisDb, ty: TyId<'_>) -> Option<usize> {
    let TyData::ConstTy(const_ty) = ty.data(db) else {
        return None;
    };
    const_ty.integer_value(db)?.to_usize()
}

/// A rigid universal kind binder (`kind K`) identified by its declaring scope
/// and ordinal within that scope's kind-parameter list.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, salsa::SalsaValue)]
pub struct KindParam<'db> {
    pub scope: ScopeId<'db>,
    pub idx: usize,
    pub name: IdentId<'db>,
}

pub(crate) type KindSubst<'db> = IndexMap<KindParam<'db>, Kind<'db>>;

/// An inference kind variable created when instantiating a kind-polymorphic
/// declaration (`kind K`) at a use site or during overlap/impl matching.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, salsa::SalsaValue)]
pub struct KindVar(pub u32);

/// Keep the lowered type even on failure so the original cause can be forwarded.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ConstDomain<'db> {
    Known(TyId<'db>),
    Pending(TyId<'db>, super::trait_resolution::PendingReason),
    Invalid(TyId<'db>),
}

impl<'db> ConstDomain<'db> {
    pub(crate) fn ty(self) -> TyId<'db> {
        match self {
            Self::Known(ty) | Self::Pending(ty, _) | Self::Invalid(ty) => ty,
        }
    }

    fn known(self) -> Option<TyId<'db>> {
        if let Self::Known(ty) = self {
            Some(ty)
        } else {
            None
        }
    }
}

#[derive(Debug, Clone, Eq, salsa::SalsaValue)]
pub enum Kind<'db> {
    /// Represents star kind, i.e., `*` kind.
    Star,

    /// Represents a fully applied trait obligation.
    Constraint,

    /// Represents higher kinded types taking a type argument.
    /// e.g.,
    /// `* -> *`, `(* -> *) -> *` or `* -> (* -> *) -> *`
    Abs(Arc<(Kind<'db>, Kind<'db>)>),

    /// Represents a constructor taking a compile-time constant argument of the
    /// given normalized type, retaining pending and invalid domains.
    /// e.g., `const usize -> *` or `* -> const usize -> *`.
    ConstAbs(Arc<(ConstDomain<'db>, Kind<'db>)>),

    /// `Any` kind is set to the type iff the type is `Invalid`.
    Any,

    /// The kind of a callable's parameter list, `Fn<shape A>`'s argument:
    /// a list of parameter shapes, each `own T`, `ref T`, `mut T` or a
    /// product of them. Never the kind of a value.
    Shape,

    /// Internal kind of a compile-time constant value or const parameter
    /// (e.g. `4` or `const N: usize`). Never matches `*`, `shape`, or any
    /// arrow kind, so type-only positions reject const values automatically.
    Const,

    /// A rigid universal kind binder (`kind K`) in scope.
    Param(Box<KindParam<'db>>),

    /// An inference kind variable during application or unification.
    Var(KindVar),
}

// Detach children before releasing the last owner of a deep arrow.
impl Drop for Kind<'_> {
    fn drop(&mut self) {
        fn detach<'db>(node: &mut Kind<'db>, stack: &mut Vec<Kind<'db>>) {
            let mut take_arrow = |child: &mut Kind<'db>| {
                if child.arrow_id().is_some() {
                    stack.push(std::mem::replace(child, Kind::Star));
                }
            };
            match node {
                Kind::Abs(p) => {
                    if let Some((a, b)) = Arc::get_mut(p) {
                        take_arrow(a);
                        take_arrow(b);
                    }
                }
                Kind::ConstAbs(p) => {
                    if let Some((_, b)) = Arc::get_mut(p) {
                        take_arrow(b);
                    }
                }
                _ => {}
            }
        }
        let mut stack = Vec::new();
        detach(self, &mut stack);
        while let Some(mut node) = stack.pop() {
            detach(&mut node, &mut stack);
        }
    }
}

fn find_const_where_type_expected<'db>(
    expected: &Kind<'db>,
    actual: &Kind<'db>,
) -> Option<Option<TyId<'db>>> {
    let (mut expected, mut actual) = (expected, actual);
    while let Kind::Abs(exp) = expected {
        match actual {
            Kind::ConstAbs(act) => return Some(act.0.known()),
            Kind::Abs(act) if exp.0.does_match(&act.0) => {
                expected = &exp.1;
                actual = &act.1;
            }
            _ => return None,
        }
    }
    None
}

impl PartialEq for Kind<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.compare(other, false)
    }
}

impl std::hash::Hash for Kind<'_> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        // Interning must hash equal kinds alike regardless of how they share arrows.
        use std::hash::Hasher;
        let digest = self.fold_nodes(
            &mut FxHashMap::default(),
            |k| k,
            |node, children: &[u64]| {
                let mut h = rustc_hash::FxHasher::default();
                std::mem::discriminant(node).hash(&mut h);
                match node {
                    Kind::ConstAbs(p) => p.0.hash(&mut h),
                    Kind::Param(p) => p.hash(&mut h),
                    Kind::Var(v) => v.hash(&mut h),
                    _ => {}
                }
                children.hash(&mut h);
                h.finish()
            },
        );
        state.write_u64(digest);
    }
}

// Keys live only for one traversal. The inputs and bindings keep all arrows alive.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum KindNode {
    Arrow(*const ()),
    Var(KindVar),
}

impl<'db> Kind<'db> {
    pub(super) fn arrow_id(&self) -> Option<KindNode> {
        match self {
            Self::Abs(p) => Some(KindNode::Arrow(Arc::as_ptr(p).cast())),
            Self::ConstAbs(p) => Some(KindNode::Arrow(Arc::as_ptr(p).cast())),
            _ => None,
        }
    }

    fn any_node<'a>(
        &'a self,
        head: impl Fn(&'a Self) -> &'a Self,
        mut test: impl FnMut(&Self) -> bool,
    ) -> bool {
        let mut seen = FxHashSet::default();
        let mut stack = SmallVec::<_, 2>::from_buf([self]);
        while let Some(k) = stack.pop() {
            let k = head(k);
            if let Some(id) = k.arrow_id()
                && !seen.insert(id)
            {
                continue;
            }
            if test(k) {
                return true;
            }
            match k {
                Self::Abs(p) => stack.extend([&p.0, &p.1]),
                Self::ConstAbs(p) => stack.push(&p.1),
                _ => {}
            }
        }
        false
    }

    pub(super) fn map_nodes<'a>(
        &'a self,
        head: impl Fn(&'a Self) -> &'a Self + Copy,
        leaf: &mut impl FnMut(&Self) -> Self,
    ) -> Self {
        self.map_nodes_memo(&mut FxHashMap::default(), head, leaf)
    }

    pub(super) fn map_nodes_memo<'a>(
        &'a self,
        memo: &mut FxHashMap<KindNode, Self>,
        head: impl Fn(&'a Self) -> &'a Self,
        leaf: &mut impl FnMut(&Self) -> Self,
    ) -> Self {
        self.fold_nodes(memo, head, |node, children: &[Self]| match node {
            Self::Abs(_) => Self::abs(children[0].clone(), children[1].clone()),
            Self::ConstAbs(p) => Self::const_abs(p.0, children[0].clone()),
            _ => leaf(node),
        })
    }

    // Postorder evaluation with one result per shared node. The value stack
    // holds completed children in source order until their parent is ready.
    fn fold_nodes<'a, T: Clone>(
        &'a self,
        memo: &mut FxHashMap<KindNode, T>,
        head: impl Fn(&'a Self) -> &'a Self,
        mut reduce: impl FnMut(&Self, &[T]) -> T,
    ) -> T {
        let root = head(self);
        if root.arrow_id().is_none() {
            return reduce(root, &[]);
        }
        let mut stack = vec![(root, 0)];
        let mut values = Vec::new();
        while let Some((node, arity)) = stack.pop() {
            let id = match node {
                Self::Var(v) => Some(KindNode::Var(*v)),
                _ => node.arrow_id(),
            };
            if arity == 0 {
                if let Some(value) = id.and_then(|id| memo.get(&id)) {
                    values.push(value.clone());
                    continue;
                }
                match node {
                    Self::Abs(p) => {
                        stack.extend([(node, 2), (head(&p.1), 0), (head(&p.0), 0)]);
                        continue;
                    }
                    Self::ConstAbs(p) => {
                        stack.extend([(node, 1), (head(&p.1), 0)]);
                        continue;
                    }
                    _ => {}
                }
            }
            let start = values.len() - arity;
            let result = reduce(node, &values[start..]);
            values.truncate(start);
            if let Some(id) = id {
                memo.insert(id, result.clone());
            }
            values.push(result);
        }
        values.pop().expect("root result")
    }

    pub(crate) fn abs(lhs: Kind<'db>, rhs: Kind<'db>) -> Self {
        Kind::Abs(Arc::new((lhs, rhs)))
    }

    pub(crate) fn const_arrow(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, rhs: Self) -> Self {
        let domain = if let Some(reason) = super::visitor::pending_reason(db, ty) {
            ConstDomain::Pending(ty, reason)
        } else if ty.has_invalid(db) {
            ConstDomain::Invalid(ty)
        } else {
            ConstDomain::Known(ty)
        };
        Self::const_abs(domain, rhs)
    }

    pub(crate) fn domain_error(&self) -> Option<KindUnifyError<'db>> {
        let mut error = None;
        self.any_node(
            |k| k,
            |k| {
                if let Kind::ConstAbs(p) = k {
                    match p.0 {
                        ConstDomain::Pending(_, reason) => {
                            error = Some(KindUnifyError::Pending(reason))
                        }
                        ConstDomain::Invalid(ty) => error = Some(KindUnifyError::Invalid(ty)),
                        ConstDomain::Known(_) => {}
                    }
                }
                error.is_some()
            },
        );
        error
    }

    fn const_abs(const_ty: ConstDomain<'db>, rhs: Kind<'db>) -> Self {
        Kind::ConstAbs(Arc::new((const_ty, rhs)))
    }

    pub fn does_match(&self, other: &Self) -> bool {
        self.domain_error().is_none() && other.domain_error().is_none() && self.compare(other, true)
    }

    fn compare(&self, other: &Self, wildcards: bool) -> bool {
        self.match_structure(other, |a, b| match (a, b) {
            (Self::Var(x), Self::Var(y)) => x == y,
            (Self::Any, _) | (_, Self::Any) => {
                wildcards || matches!((a, b), (Self::Any, Self::Any))
            }
            _ => false,
        })
    }

    fn match_structure(&self, other: &Self, mut special: impl FnMut(&Self, &Self) -> bool) -> bool {
        let mut seen = FxHashSet::default();
        let mut stack = SmallVec::<_, 2>::from_buf([(self, other)]);
        while let Some((a, b)) = stack.pop() {
            if let (Some(x), Some(y)) = (a.arrow_id(), b.arrow_id())
                && !seen.insert((x, y))
            {
                continue;
            }
            match (a, b) {
                (Self::Star, Self::Star)
                | (Self::Shape, Self::Shape)
                | (Self::Const, Self::Const)
                | (Self::Constraint, Self::Constraint) => {}
                (Self::Param(x), Self::Param(y)) if x == y => {}
                (Self::Abs(x), Self::Abs(y)) => stack.extend([(&x.1, &y.1), (&x.0, &y.0)]),
                (Self::ConstAbs(x), Self::ConstAbs(y)) if x.0 == y.0 => stack.push((&x.1, &y.1)),
                _ if special(a, b) => {}
                _ => return false,
            }
        }
        true
    }

    /// Whether a type of this kind is a goal or a function to one.
    pub(crate) fn yields_constraint(&self) -> bool {
        let mut node = self;
        loop {
            node = match node {
                Self::Abs(p) => &p.1,
                Self::ConstAbs(p) => &p.1,
                _ => return matches!(node, Self::Constraint),
            };
        }
    }

    pub(crate) fn has_kind_param(&self) -> bool {
        self.any_node(|k| k, |k| matches!(k, Self::Param(_)))
    }

    pub(crate) fn collect_kind_params(&self, used: &mut FxHashSet<KindParam<'db>>) {
        self.any_node(
            |k| k,
            |k| {
                if let Self::Param(p) = k {
                    used.insert(**p);
                }
                false
            },
        );
    }

    pub(crate) fn contains_kind_var(&self) -> bool {
        self.any_node(|k| k, |k| matches!(k, Self::Var(_)))
    }

    pub(crate) fn subst_kind_params(&self, map: &KindSubst<'db>) -> Kind<'db> {
        if map.is_empty() {
            return self.clone();
        }
        self.map_nodes(|k| k, &mut |k| match k {
            Self::Param(p) => map.get(p.as_ref()).cloned().unwrap_or_else(|| k.clone()),
            _ => k.clone(),
        })
    }

    pub fn pretty_print(&self, db: &dyn HirAnalysisDb) -> String {
        // Diagnostics print a tree even when inference built a compact DAG.
        // Preserve the fully parenthesized notation for type-only arrows.
        enum Part<'a, 'db> {
            Node(&'a Kind<'db>, bool),
            Text(&'static str),
        }
        use Part::{Node, Text};
        let has_const = self.any_node(|k| k, |k| matches!(k, Self::ConstAbs(_)));
        let mut stack = vec![Node(self, false)];
        let mut output = String::new();
        let mut nodes = 0;
        while let Some(part) = stack.pop() {
            let (node, domain) = match part {
                Text(text) => {
                    output.push_str(text);
                    continue;
                }
                Node(node, domain) => (node, domain),
            };
            nodes += 1;
            if nodes >= 4096 {
                return "...".into();
            }
            if (!has_const || domain) && node.arrow_id().is_some() {
                output.push('(');
                stack.push(Text(")"));
            }
            match node {
                Self::Abs(p) => stack.extend([Node(&p.1, false), Text(" -> "), Node(&p.0, true)]),
                Self::ConstAbs(p) => {
                    output.push_str("const ");
                    if let Some(ty) = p.0.known() {
                        output.push_str(ty.pretty_print(db).as_str());
                    } else {
                        output.push('_');
                    }
                    stack.extend([Node(&p.1, false), Text(" -> ")]);
                }
                Self::Star => output.push('*'),
                Self::Constraint => output.push_str("Constraint"),
                Self::Shape => output.push_str("shape"),
                Self::Const => output.push_str("const"),
                Self::Any => output.push_str(if has_const { "_" } else { "Any" }),
                Self::Param(p) => output.push_str(p.name.data(db)),
                Self::Var(v) => output.push_str(&format!("?K{}", v.0)),
            }
        }
        output
    }

    /// Plain-language explanation when `actual` takes a const argument where
    /// `self` expects a type.
    pub fn const_slot_mismatch_detail(
        &self,
        db: &dyn HirAnalysisDb,
        actual: &Kind<'db>,
        subject: Option<&str>,
    ) -> Option<String> {
        let const_ty = find_const_where_type_expected(self, actual)?;
        let prefix = match subject {
            Some(name) => format!("`{name}` "),
            None => String::new(),
        };
        let detail = match const_ty {
            Some(ty) => format!(
                "{prefix}takes a const of type `{}` where a type is expected",
                ty.pretty_print(db)
            ),
            None => format!("{prefix}takes a const where a type is expected"),
        };
        Some(detail)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum KindUnifyError<'db> {
    Pending(super::trait_resolution::PendingReason),
    Invalid(TyId<'db>),
    Mismatch,
    Cycle,
}

impl<'db> KindUnifyError<'db> {
    pub(crate) fn domain_cause(self, db: &'db dyn HirAnalysisDb) -> Option<InvalidCause<'db>> {
        match self {
            Self::Pending(reason) => Some(InvalidCause::PendingDependency(reason, None)),
            Self::Invalid(ty) => Some(
                super::ty_error::first_invalid_ty_cause(db, ty)
                    .unwrap_or(InvalidCause::InvalidConstParamTy),
            ),
            _ => None,
        }
    }
}

/// Only the declaration being instantiated binds fresh kind variables.
/// Parameters on a higher-kinded local such as F: K -> * remain rigid.
fn applied_kind<'db>(
    db: &'db dyn HirAnalysisDb,
    head: TyId<'db>,
    actual: &Kind<'db>,
) -> Result<Kind<'db>, KindUnifyError<'db>> {
    let owner = match head.base_ty(db).data(db) {
        TyData::TyBase(TyBase::TraitFamily(family)) => {
            Some(GenericParamOwner::Trait(family.trait_(db)))
        }
        TyData::TyBase(TyBase::Func(func)) => func.generic_owner().parent(db),
        _ => None,
    };
    let mut unifier = KindMatcher::default();
    let vars: KindSubst<'db> = owner
        .into_iter()
        .flat_map(|owner| super::ty_lower::owner_kind_params(db, owner))
        .map(|kp| (kp, unifier.fresh_var()))
        .collect();
    // Reconstruct one substitution for the whole spine. A previous slot
    // may have fixed K to the same declaration's rigid K.
    let (base, args) = head.decompose_ty_app(db);
    let mut arrow = base.kind(db);
    for given in args.iter().map(|arg| arg.kind(db)).chain([actual]) {
        match arrow {
            Kind::Abs(pair) => {
                unifier.unify(&pair.0.subst_kind_params(&vars), given)?;
                arrow = &pair.1;
            }
            Kind::ConstAbs(pair) => arrow = &pair.1,
            _ => return Err(KindUnifyError::Mismatch),
        }
    }
    let solved: KindSubst<'db> = vars
        .into_iter()
        .filter_map(|(kp, var)| unifier.solution(&var).map(|kind| (kp, kind)))
        .collect();
    Ok(arrow.subst_kind_params(&solved))
}

/// One-way kind unification for declaration instantiation. Only the formal
/// side contains local slots. A solution is an opaque caller kind, even if
/// it contains inference variables with the same numeric indices.
#[derive(Default)]
pub(crate) struct KindMatcher<'db> {
    slots: Vec<Option<Kind<'db>>>,
}

impl<'db> KindMatcher<'db> {
    pub(crate) fn fresh_var(&mut self) -> Kind<'db> {
        let id = self.slots.len() as u32;
        self.slots.push(None);
        Kind::Var(KindVar(id))
    }

    pub(crate) fn solution(&self, var: &Kind<'db>) -> Option<Kind<'db>> {
        let Kind::Var(v) = var else { return None };
        self.slots.get(v.0 as usize)?.clone()
    }

    pub(crate) fn resolve(&self, formal: &Kind<'db>) -> Kind<'db> {
        formal.map_nodes(|k| k, &mut |k| {
            self.solution(k).unwrap_or_else(|| k.clone())
        })
    }

    pub(crate) fn unify(
        &mut self,
        formal: &Kind<'db>,
        actual: &Kind<'db>,
    ) -> Result<(), KindUnifyError<'db>> {
        if let Some(error) = formal.domain_error().or_else(|| actual.domain_error()) {
            return Err(error);
        }
        let mut assigned = Vec::new();
        let matched = formal.match_structure(actual, |formal, actual| match (formal, actual) {
            (_, Kind::Any) | (Kind::Any, _) => true,
            (Kind::Var(_), Kind::Const) => false,
            (Kind::Var(v), _) => {
                let index = v.0 as usize;
                let Some(slot) = self.slots.get_mut(index) else {
                    return false;
                };
                if let Some(previous) = slot {
                    previous.does_match(actual)
                } else {
                    *slot = Some(actual.clone());
                    assigned.push(index);
                    true
                }
            }
            _ => false,
        });
        if matched {
            return Ok(());
        }
        for index in assigned {
            self.slots[index] = None;
        }
        Err(KindUnifyError::Mismatch)
    }
}

/// Structural kind unifier with occurs check and snapshot/rollback support.
#[derive(Debug, Clone, Default)]
pub(crate) struct KindUnifier<'db> {
    bindings: Vec<Option<Kind<'db>>>,
    trail: Vec<u32>,
}

impl<'db> KindUnifier<'db> {
    pub(crate) fn snapshot(&self) -> (usize, usize) {
        (self.bindings.len(), self.trail.len())
    }

    pub(crate) fn rollback_to(&mut self, (bindings_len, trail_len): (usize, usize)) {
        while self.trail.len() > trail_len {
            let idx = self.trail.pop().expect("trail pop") as usize;
            if idx < self.bindings.len() {
                self.bindings[idx] = None;
            }
        }
        self.bindings.truncate(bindings_len);
    }

    pub(crate) fn fresh_var(&mut self) -> Kind<'db> {
        let idx = self.bindings.len() as u32;
        self.bindings.push(None);
        Kind::Var(KindVar(idx))
    }

    pub(super) fn resolve_head<'a>(&'a self, mut kind: &'a Kind<'db>) -> &'a Kind<'db> {
        while let Kind::Var(v) = kind
            && let Some(Some(bound)) = self.bindings.get(v.0 as usize)
        {
            kind = bound;
        }
        kind
    }

    pub(crate) fn resolve(&self, kind: &Kind<'db>) -> Kind<'db> {
        kind.map_nodes(|k| self.resolve_head(k), &mut Kind::clone)
    }

    // All roots and bindings stay alive for the lifetime of the pointer keys.
    // Resolve and rename together so shared suffixes are built only once.
    pub(super) fn map_resolved_roots(
        &self,
        roots: &[Kind<'db>],
        mut leaf: impl FnMut(&Kind<'db>) -> Kind<'db>,
    ) -> Vec<Kind<'db>> {
        let mut memo = FxHashMap::default();
        roots
            .iter()
            .map(|root| root.map_nodes_memo(&mut memo, |k| self.resolve_head(k), &mut leaf))
            .collect()
    }

    fn occurs(&self, var: KindVar, kind: &Kind<'db>) -> bool {
        kind.any_node(
            |k| self.resolve_head(k),
            |k| matches!(k, Kind::Var(v) if *v == var),
        )
    }

    fn bind(&mut self, var: KindVar, value: Kind<'db>) -> Result<(), KindUnifyError<'db>> {
        let value = self.resolve_head(&value).clone();
        if value == Kind::Var(var) {
            return Ok(());
        }
        // Recovery markers (`Any`) and internal `Const` values are never solutions.
        if matches!(value, Kind::Any) {
            return Ok(());
        }
        if matches!(value, Kind::Const) {
            return Err(KindUnifyError::Mismatch);
        }
        if self.occurs(var, &value) {
            return Err(KindUnifyError::Cycle);
        }
        let slot = self
            .bindings
            .get_mut(var.0 as usize)
            .ok_or(KindUnifyError::Mismatch)?;
        *slot = Some(value);
        self.trail.push(var.0);
        Ok(())
    }

    fn owns(&self, kind: &Kind<'db>) -> bool {
        !kind.any_node(
            |k| k,
            |k| matches!(k, Kind::Var(v) if v.0 as usize >= self.bindings.len()),
        )
    }

    pub(crate) fn unify(
        &mut self,
        lhs: &Kind<'db>,
        rhs: &Kind<'db>,
    ) -> Result<(), KindUnifyError<'db>> {
        if let Some(error) = lhs.domain_error().or_else(|| rhs.domain_error()) {
            return Err(error);
        }
        if !self.owns(lhs) || !self.owns(rhs) {
            return Err(KindUnifyError::Mismatch);
        }
        let snapshot = self.snapshot();
        let mut stack = SmallVec::<_, 1>::from_buf([(lhs.clone(), rhs.clone())]);
        let mut seen = FxHashSet::default();
        while let Some((lhs, rhs)) = stack.pop() {
            let lhs = self.resolve_head(&lhs).clone();
            let rhs = self.resolve_head(&rhs).clone();
            if let (Some(a), Some(b)) = (lhs.arrow_id(), rhs.arrow_id())
                && !seen.insert((a, b))
            {
                continue;
            }
            let result = match (&lhs, &rhs) {
                (Kind::Any, _) | (_, Kind::Any) => continue,
                (Kind::Var(v), other) | (other, Kind::Var(v)) => self.bind(*v, other.clone()),
                (Kind::Abs(a), Kind::Abs(b)) => {
                    stack.extend([(a.1.clone(), b.1.clone()), (a.0.clone(), b.0.clone())]);
                    continue;
                }
                (Kind::ConstAbs(a), Kind::ConstAbs(b)) if a.0 == b.0 => {
                    stack.push((a.1.clone(), b.1.clone()));
                    continue;
                }
                (a, b) if a == b => continue,
                _ => Err(KindUnifyError::Mismatch),
            };
            if let Err(error) = result {
                self.rollback_to(snapshot);
                return Err(error);
            }
        }
        Ok(())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct TyVar<'db> {
    pub sort: TyVarSort,
    pub kind: Kind<'db>,
    pub(super) key: InferenceKey<'db>,
}

impl std::cmp::PartialOrd for TyVar<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl std::cmp::Ord for TyVar<'_> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        if self == other {
            return std::cmp::Ordering::Equal;
        }
        self.key.cmp(&other.key)
    }
}

/// Represents the sort of a type variable that indicates what type domain
/// can be unified with the type variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TyVarSort {
    /// Type variable that can be unified with any other types.
    General,

    /// A general type variable that a value of type `!` has coerced to, as
    /// the type of a conditional with a diverging branch. That does not fix
    /// the variable; if nothing else does, it becomes `!`.
    Diverging,

    /// Type variable that can be unified with only string types that has at
    /// least the given length.
    String {
        min_len: usize,
        fallback: StringFallback,
    },

    /// Type variable that can be unified with only integral types.
    Integral,

    /// Const variable for the length of a string literal's `String<N>` type.
    /// It can be unified with integer constants of at least `min_len`, and
    /// defaults to `min_len` like the literal's own type would.
    StringLen { min_len: usize },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum StringFallback {
    Dynamic,
    Fixed,
}

impl PartialOrd for TyVarSort {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        match (self, other) {
            (Self::General, Self::General) => Some(std::cmp::Ordering::Equal),
            (Self::General, _) => Some(std::cmp::Ordering::Less),
            (_, Self::General) => Some(std::cmp::Ordering::Greater),
            (Self::Diverging, Self::Diverging) => Some(std::cmp::Ordering::Equal),
            (Self::Diverging, _) => Some(std::cmp::Ordering::Less),
            (_, Self::Diverging) => Some(std::cmp::Ordering::Greater),
            (
                Self::String {
                    min_len: min_len1,
                    fallback: fallback1,
                },
                Self::String {
                    min_len: min_len2,
                    fallback: fallback2,
                },
            ) => match min_len1.partial_cmp(min_len2) {
                Some(std::cmp::Ordering::Equal) => fallback1.partial_cmp(fallback2),
                other => other,
            },
            (Self::String { .. }, _) | (_, Self::String { .. }) => None,
            (Self::StringLen { min_len: min_len1 }, Self::StringLen { min_len: min_len2 }) => {
                min_len1.partial_cmp(min_len2)
            }
            (Self::StringLen { .. }, _) | (_, Self::StringLen { .. }) => None,
            (Self::Integral, Self::Integral) => Some(std::cmp::Ordering::Equal),
        }
    }
}

impl<'db> TyId<'db> {
    /// Whether this is `!`, or a variable only `!` has coerced to, which nothing
    /// has fixed as another type.
    pub(super) fn is_diverging(self, db: &'db dyn HirAnalysisDb) -> bool {
        self.is_never(db)
            || matches!(self.data(db), TyData::TyVar(var) if var.sort == TyVarSort::Diverging)
    }
}

impl TyVar<'_> {
    pub(super) fn pretty_print(&self) -> String {
        match self.sort {
            TyVarSort::General | TyVarSort::Diverging | TyVarSort::StringLen { .. } => {
                ("_").to_string()
            }
            TyVarSort::Integral => "{integer}".to_string(),
            TyVarSort::String { min_len, fallback } => match fallback {
                StringFallback::Dynamic => format!("DynString({min_len})"),
                StringFallback::Fixed => format!("String<{min_len}>"),
            },
        }
    }
}

#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AssocTy<'db> {
    pub trait_: TraitRefId<'db>,
    pub name: IdentId<'db>,
    /// The mode an associated shape is named at; `None` for an associated
    /// type, and for a shape named without one, which takes the mode of its
    /// context.
    pub mode: Option<ShapeMode>,
}

/// The mode an associated shape is named at: its `mut?` parts and the shapes
/// it names without a mode are at it.
#[derive(Debug, Copy, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum ShapeMode {
    /// `D::Step<ref>`, or `D::Step` in an item used at `ref`.
    Ref,
    /// `D::Step<mut>`, or `D::Step` in an item used at `mut`.
    Mut,
    /// `D::Step` in an impl's shape value: the mode the value is named at.
    Inherit,
}

impl ShapeMode {
    /// The access kind of a known mode.
    pub fn kind(self) -> Option<BorrowKind> {
        match self {
            Self::Ref => Some(BorrowKind::Ref),
            Self::Mut => Some(BorrowKind::Mut),
            Self::Inherit => None,
        }
    }
}

impl From<BorrowKind> for ShapeMode {
    fn from(kind: BorrowKind) -> Self {
        match kind {
            BorrowKind::Ref => Self::Ref,
            BorrowKind::Mut => Self::Mut,
        }
    }
}

impl<'db> AssocTy<'db> {
    /// Whether this names an associated shape, `shape Step`.
    pub fn is_shape(&self, db: &'db dyn HirAnalysisDb) -> bool {
        self.trait_
            .def(db)
            .assoc_ty(db, self.name)
            .is_some_and(|decl| decl.is_shape())
    }

    pub fn scope(&self, db: &'db dyn HirAnalysisDb) -> Option<ScopeId<'db>> {
        // Find the index of this associated type in the trait's type list
        let trait_def = self.trait_.def(db);
        let idx = trait_def
            .assoc_types(db)
            .enumerate()
            .find(|(_, t)| t.name(db) == Some(self.name))
            .map(|(i, _)| i)?;
        Some(ScopeId::TraitType(trait_def, idx as u16))
    }
}

/// Type generics parameter. We also treat `Self` type in a trait definition as
/// a special type parameter.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct TyParam<'db> {
    pub name: IdentId<'db>,
    // The index points to the lowered type parameter list, which means that the idx doesn't
    // correspond to the index of the type parameter in the original source code.
    // E.g.,
    // ```fe
    // impl Foo<T, U> {
    //     fn foo<V>(v: V) {}
    // ```
    // The `foo`'s type parameter list is lowered to [`T`, `U`, `V`], so the index of `V` is 2.
    pub idx: usize,
    /// Source declaration index, independent of the source/full lowering basis.
    pub(super) declared_index: Option<usize>,
    pub kind: Kind<'db>,
    variant: Variant,
    pub owner: ScopeId<'db>,
}

impl<'db> TyParam<'db> {
    pub fn ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        TyId::new(db, TyData::TyParam(self))
    }

    pub(super) fn pretty_print(&self, db: &dyn HirAnalysisDb) -> String {
        if self.is_implicit() {
            return "_".to_string();
        }

        if self.is_effect_provider() {
            if let ItemKind::Func(func) = self.owner.item() {
                let provider_map = place_effect_provider_param_index_map(db, func);
                for effect in func.effect_params(db) {
                    let Some(provider_idx) = provider_map.get(effect.index()).copied().flatten()
                    else {
                        continue;
                    };
                    if provider_idx != self.idx {
                        continue;
                    }

                    let effect_name = effect
                        .name(db)
                        .or_else(|| effect.key_path(db).and_then(|path| path.ident(db).to_opt()))
                        .map_or_else(|| "_effect".to_string(), |ident| ident.data(db).to_string());
                    return effect_name;
                }
            }
            return "_effect".to_string();
        }

        self.name.data(db).to_string()
    }

    pub fn is_trait_self(&self) -> bool {
        matches!(self.variant, Variant::TraitSelf)
    }

    pub fn is_normal(&self) -> bool {
        matches!(self.variant, Variant::Normal)
    }

    pub fn is_effect_provider(&self) -> bool {
        matches!(
            self.variant,
            Variant::EffectProvider | Variant::RowEffectProvider(_)
        )
    }

    pub fn is_implicit(&self) -> bool {
        matches!(self.variant, Variant::Implicit)
    }

    pub(super) fn normal_param(
        name: IdentId<'db>,
        idx: usize,
        kind: Kind<'db>,
        scope: ScopeId<'db>,
        declared_index: Option<usize>,
    ) -> Self {
        Self {
            name,
            idx,
            declared_index,
            kind,
            variant: Variant::Normal,
            owner: scope,
        }
    }

    pub fn trait_self(db: &'db dyn HirAnalysisDb, kind: Kind<'db>, scope: ScopeId<'db>) -> Self {
        Self {
            name: IdentId::make_self_ty(db),
            idx: 0,
            declared_index: None,
            kind,
            variant: Variant::TraitSelf,
            owner: scope,
        }
    }

    /// Create a synthetic generic parameter that carries the "provider type" for a type effect.
    pub fn effect_provider_param(name: IdentId<'db>, idx: usize, scope: ScopeId<'db>) -> Self {
        Self {
            name,
            idx,
            declared_index: None,
            kind: Kind::Star,
            variant: Variant::EffectProvider,
            owner: scope,
        }
    }

    /// The provider type of component `idx` of a row the body whose scope is
    /// `owner` is generic over: the row of the closure at `closure`, or with
    /// `None` a row the body's function's effects name. Each instance of the body takes it
    /// from the provider its caller binds.
    pub fn row_effect_provider(
        name: IdentId<'db>,
        idx: usize,
        owner: ScopeId<'db>,
        closure: Option<ExprId>,
    ) -> Self {
        Self {
            name,
            idx,
            declared_index: None,
            kind: Kind::Star,
            variant: Variant::RowEffectProvider(closure),
            owner,
        }
    }

    /// The body whose row provider this is: its scope, and its closure if it
    /// is a closure's.
    pub fn row_effect_provider_of(&self) -> Option<(ScopeId<'db>, Option<ExprId>)> {
        match self.variant {
            Variant::RowEffectProvider(closure) => Some((self.owner, closure)),
            _ => None,
        }
    }

    pub fn implicit_param(
        name: IdentId<'db>,
        idx: usize,
        kind: Kind<'db>,
        scope: ScopeId<'db>,
    ) -> Self {
        Self {
            name,
            idx,
            declared_index: None,
            kind,
            variant: Variant::Implicit,
            owner: scope,
        }
    }

    pub fn original_idx(&self, db: &'db dyn HirAnalysisDb) -> usize {
        if let Some(index) = self.declared_index {
            return index;
        }
        match self.variant {
            Variant::Normal | Variant::TraitSelf => {
                let owner = GenericParamOwner::from_item_opt(self.owner.item()).unwrap();
                let param_set = collect_generic_params(db, owner);
                let offset = param_set.offset_to_explicit_params_position(db);

                // TyParam.idx includes implicit params, subtract offset to get original idx
                self.idx - offset
            }
            Variant::EffectProvider | Variant::RowEffectProvider(_) | Variant::Implicit => self.idx,
        }
    }

    pub fn scope(&self, db: &'db dyn HirAnalysisDb) -> ScopeId<'db> {
        match self.variant {
            Variant::TraitSelf => self.owner,
            Variant::Normal => {
                ScopeId::GenericParam(self.owner.item(), self.original_idx(db) as u16)
            }
            Variant::EffectProvider | Variant::RowEffectProvider(_) | Variant::Implicit => {
                self.owner
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
enum Variant {
    Normal,
    TraitSelf,
    /// Synthetic generic parameter used to encode type-effect provider domains.
    ///
    /// These are inserted by type lowering for functions that have type effects so that
    /// monomorphization can treat effect domains as ordinary generic arguments.
    EffectProvider,
    /// The provider type of a row component a body is generic over, of a
    /// closure's row if it names the closure (`TyParam::row_effect_provider`).
    RowEffectProvider(Option<ExprId>),
    /// Synthetic generic parameter that does not map to a source-level generic parameter.
    Implicit,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::From, SalsaValue)]
pub enum TyBase<'db> {
    Prim(PrimTy),
    Adt(AdtDef<'db>),
    Contract(crate::hir_def::Contract<'db>),
    Func(CallableDef<'db>),
    Closure(ClosureTy<'db>),
    Shape(ShapeCon),
    /// The head of a trait family, `trait Name<..>`. It is applied by
    /// `TyApp` to the arguments written after the subject, to the values of
    /// the written associated bindings and then to the subject.
    TraitFamily(FamilyCon<'db>),
    /// Compile-time `Type<K>` value type (bare `Type` is `Type<*>`).
    TypeVal(TypeValKindId<'db>),
}

#[salsa::interned]
#[derive(Debug, PartialOrd, Ord)]
pub struct TypeValKindId<'db> {
    #[returns(ref)]
    pub kind: Kind<'db>,
}

/// The head of a trait family: the trait, how many arguments were written
/// after the subject, and the names of the associated bindings written, in
/// canonical order. It holds no types: the arguments, the binding values and
/// the subject are the children of the application that follows it, so each
/// is lowered, folded, normalized, unified and walked as any argument is.
///
/// Two families are the same type when their spines are equal.
#[salsa::interned]
#[derive(Debug)]
pub struct FamilyCon<'db> {
    #[returns(copy)]
    pub trait_: Trait<'db>,
    /// How many arguments after the subject were written.
    #[returns(copy)]
    pub written: u16,
    /// The associated bindings written, in `AssocBinding::canonical_cmp` order.
    #[returns(ref)]
    pub bindings: Vec<AssocBinding<'db>>,
}

/// The kind of the associated item `name` that `trait_` declares.
fn assoc_item_kind<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    name: IdentId<'db>,
) -> Option<Kind<'db>> {
    let decl = trait_.assoc_ty(db, name)?;
    Some(super::ty_lower::lower_kind_in_bounds(&decl.bounds).unwrap_or(Kind::Star))
}

impl<'db> FamilyCon<'db> {
    /// The head of the family of `trait_` with `written` arguments after the
    /// subject and the bindings `bindings` already in `AssocBinding::canonical_cmp`
    /// order.
    pub fn form(
        db: &'db dyn HirAnalysisDb,
        trait_: Trait<'db>,
        written: usize,
        bindings: Vec<AssocBinding<'db>>,
    ) -> Self {
        debug_assert!(
            bindings
                .windows(2)
                .all(|pair| pair[0].canonical_cmp(db, &pair[1]).is_le())
        );
        let written = u16::try_from(written).expect("a trait takes fewer than 65536 arguments");
        Self::new(db, trait_, written, bindings)
    }

    /// The slot after the last one that is not the subject.
    pub fn subject_slot(self, db: &'db dyn HirAnalysisDb) -> usize {
        usize::from(self.written(db)) + self.bindings(db).len()
    }

    /// Not inlined: `<TyBase as HasKind>::kind` runs on every application, and
    /// the loops here would otherwise enlarge its stack frame.
    #[inline(never)]
    fn kind(self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        let trait_ = self.trait_(db);
        let mut kind = Kind::abs(trait_.self_param(db).kind(db).clone(), Kind::Constraint);
        for binding in self.bindings(db).iter().rev() {
            let slot = assoc_item_kind(db, trait_, binding.name).unwrap_or(Kind::Any);
            kind = Kind::abs(slot, kind);
        }
        let params = trait_.original_params(db);
        for idx in (0..usize::from(self.written(db))).rev() {
            kind = match params.get(idx) {
                Some(param) => {
                    if let Some(const_ty) = param.const_ty_ty(db) {
                        Kind::const_arrow(db, const_ty, kind)
                    } else {
                        Kind::abs(param.kind(db).clone(), kind)
                    }
                }
                None => Kind::abs(Kind::Any, kind),
            };
        }
        kind
    }

    /// The trait's name, or its path where `path` is set.
    fn display_name(self, db: &'db dyn HirAnalysisDb) -> String {
        self.trait_(db)
            .name(db)
            .to_opt()
            .map_or_else(|| "<missing>".to_string(), |name| name.data(db).to_string())
    }

    /// The family written out: `trait name<arguments, bindings>`, or, with
    /// the subject filled, the goal `subject: name<arguments, bindings>`.
    /// `filled` holds the printed slots that are filled, in order; an open
    /// slot before the last filled one prints as `_`.
    pub(crate) fn render(
        self,
        db: &'db dyn HirAnalysisDb,
        name: &str,
        filled: &[String],
    ) -> String {
        let written = usize::from(self.written(db));
        let bindings = self.bindings(db);
        let slot = |idx: usize| filled.get(idx).map_or("_", String::as_str);
        let mut items: Vec<String> = (0..written).map(|idx| slot(idx).to_string()).collect();
        items.extend(bindings.iter().enumerate().map(|(idx, binding)| {
            format!("{} = {}", binding.pretty_print(db), slot(written + idx))
        }));
        let head = if items.is_empty() {
            name.to_string()
        } else {
            format!("{name}<{}>", items.join(", "))
        };
        match filled.get(written + bindings.len()) {
            Some(subject) => format!("{subject}: {head}"),
            None => format!("trait {head}"),
        }
    }
}

/// The goal an applied family stands for: `subject: Trait<written.., defaults..>`
/// with the bindings, the arguments omitted after the written ones filled in
/// from the defaults of the trait as for any trait reference. `None` unless
/// `ty` is a family head applied to every slot.
///
/// This is the one place the goal is formed. It is never formed while a family
/// is lowered, applied or folded: the default of a trait may write its own
/// family at a larger subject, and forming the goal there would not end.
#[salsa::tracked(
    returns(ref),
    cycle_initial = family_goal_cycle_initial,
    cycle_fn = family_goal_cycle_fn
)]
pub(crate) fn family_goal<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<Result<TraitInstId<'db>, TraitArgError<'db>>> {
    let (head, args) = ty.decompose_ty_app(db);
    let TyData::TyBase(TyBase::TraitFamily(family)) = head.data(db) else {
        return None;
    };
    let written = usize::from(family.written(db));
    let bindings = family.bindings(db);
    if args.len() != written + bindings.len() + 1 {
        return None;
    }
    let trait_ = family.trait_(db);
    let subject = args[args.len() - 1];
    let assoc: common::indexmap::IndexMap<_, _> = bindings
        .iter()
        .copied()
        .zip(args[written..written + bindings.len()].iter().copied())
        .collect();
    Some(
        complete_trait_args(
            db,
            trait_,
            subject,
            &args[..written],
            &LoweringContext::new(),
        )
        .map(|completed| TraitInstId::new(db, trait_, completed, assoc, ModeMarker::None)),
    )
}

/// The goal of a family that is being formed is taken to be an error reported
/// elsewhere until it is known: the default that forms it may be written with
/// the same family in a type of its body, whose check asks for the goal. The
/// goal is then formed again from the value the default has, and the question
/// is settled when two rounds agree.
fn family_goal_cycle_initial<'db>(
    _db: &'db dyn HirAnalysisDb,
    _: salsa::Id,
    _ty: TyId<'db>,
) -> Option<Result<TraitInstId<'db>, TraitArgError<'db>>> {
    Some(Err(TraitArgError::Ignored))
}

/// If a family-goal cycle oscillates instead of converging (for instance when
/// an ill-formed bound or default toggles between failing and being skipped
/// across rounds), lock in a real error once seen so fixpoint iteration settles
/// on the failure rather than hitting Salsa's iteration limit.
fn family_goal_cycle_fn<'db>(
    _db: &'db dyn HirAnalysisDb,
    cycle: &salsa::Cycle,
    last: &Option<Result<TraitInstId<'db>, TraitArgError<'db>>>,
    value: Option<Result<TraitInstId<'db>, TraitArgError<'db>>>,
    _ty: TyId<'db>,
) -> Option<Result<TraitInstId<'db>, TraitArgError<'db>>> {
    if cycle.iteration() >= 8 {
        let last_err = matches!(last, Some(Err(err)) if !matches!(err, TraitArgError::Ignored));
        let value_err = matches!(&value, Some(Err(err)) if !matches!(err, TraitArgError::Ignored));
        if last_err || (matches!(last, Some(Ok(_))) && !value_err) {
            return last.clone();
        }
    }
    value
}

/// A constructor of shape terms, the types of `shape` kind a callable's
/// parameter list is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, SalsaValue)]
pub enum ShapeCon {
    /// `own T`, of kind `* -> shape`.
    Owned,
    /// `ref T` or `mut T`, of kind `* -> shape`.
    Access(BorrowKind),
    /// `mut? T` in an impl's shape value: an access at the mode the value
    /// is named at, of kind `* -> shape`.
    MaybeMut,
    /// The type a value of a shape whose structure is not known has, of
    /// kind `shape -> *`; it reduces once the shape is known.
    Value,
    /// The semantic-IR carrier type of such a value, of kind `shape -> *`.
    Carrier,
    /// A list of this many parameter shapes, of kind
    /// `shape -> .. -> shape`; nested in a list, a product parameter.
    Params(u16),
}

impl ShapeCon {
    fn kind<'db>(self) -> Kind<'db> {
        match self {
            Self::Owned | Self::Access(_) | Self::MaybeMut => Kind::abs(Kind::Star, Kind::Shape),
            Self::Value | Self::Carrier => Kind::abs(Kind::Shape, Kind::Star),
            Self::Params(n) => (0..n).fold(Kind::Shape, |acc, _| Kind::abs(Kind::Shape, acc)),
        }
    }
}

impl<'db> TyBase<'db> {
    pub fn is_integral(self) -> bool {
        match self {
            Self::Prim(prim) => prim.is_integral(),
            _ => false,
        }
    }

    pub fn is_bool(self) -> bool {
        match self {
            Self::Prim(prim) => prim.is_bool(),
            _ => false,
        }
    }

    pub(super) fn tuple(n: usize) -> Self {
        Self::Prim(PrimTy::Tuple(n))
    }

    fn pretty_print_with_opts(
        &self,
        db: &'db dyn HirAnalysisDb,
        opts: TyPrintOptions<'db>,
    ) -> String {
        match self {
            Self::Prim(prim) => match prim {
                PrimTy::Bool => "bool",
                PrimTy::U8 => "u8",
                PrimTy::U16 => "u16",
                PrimTy::U32 => "u32",
                PrimTy::U64 => "u64",
                PrimTy::U128 => "u128",
                PrimTy::U256 => "u256",
                PrimTy::Usize => "usize",
                PrimTy::I8 => "i8",
                PrimTy::I16 => "i16",
                PrimTy::I32 => "i32",
                PrimTy::I64 => "i64",
                PrimTy::I128 => "i128",
                PrimTy::I256 => "i256",
                PrimTy::Isize => "isize",
                PrimTy::String => "String",
                PrimTy::Array => "[]",
                PrimTy::Tuple(_) => "()",
                PrimTy::Ptr(AddressSpace::Memory) => "*",
                PrimTy::Ptr(AddressSpace::Storage) => "StorPtr",
                PrimTy::Ptr(AddressSpace::Transient) => "TStorPtr",
                PrimTy::Ptr(AddressSpace::Calldata) => "CalldataPtr",
                PrimTy::Ptr(AddressSpace::Code) => "CodePtr",
                PrimTy::View => "View",
                PrimTy::BorrowMut => "BorrowMut",
                PrimTy::BorrowRef => "BorrowRef",
            }
            .to_string(),

            Self::Adt(adt) => adt.name(db).map_or_else(
                || "<unknown>".to_string(),
                |name| item_display_name(db, adt.scope(db), name, opts),
            ),

            Self::Contract(contract) => contract.name(db).to_opt().map_or_else(
                || "<unknown>".to_string(),
                |name| item_display_name(db, contract.scope(), name, opts),
            ),

            Self::Func(func) => format!(
                "fn {}",
                func.name(db).map_or_else(
                    || "<unknown>".to_string(),
                    |name| callable_display_name(db, func.scope(), name, &[], opts).0,
                )
            ),

            Self::Closure(closure) => closure.pretty_print_with_opts(db, opts),

            Self::Shape(ShapeCon::Owned) => "own".to_string(),
            Self::Shape(ShapeCon::Access(BorrowKind::Ref)) => "ref".to_string(),
            Self::Shape(ShapeCon::Access(BorrowKind::Mut)) => "mut".to_string(),
            Self::Shape(ShapeCon::MaybeMut) => "mut?".to_string(),
            Self::Shape(ShapeCon::Value) => "value".to_string(),
            Self::Shape(ShapeCon::Carrier) => "carrier".to_string(),
            Self::Shape(ShapeCon::Params(_)) => "()".to_string(),

            Self::TraitFamily(family) => {
                let trait_ = family.trait_(db);
                let name = trait_.name(db).to_opt().map_or_else(
                    || family.display_name(db),
                    |ident| item_display_name(db, trait_.scope(), ident, opts),
                );
                family.render(db, &name, &[])
            }
            Self::TypeVal(kind_id) => {
                let kind = kind_id.kind(db);
                if *kind == Kind::Star {
                    "Type".to_string()
                } else {
                    format!("Type<{}>", kind.pretty_print(db))
                }
            }
        }
    }

    pub(super) fn adt(self) -> Option<AdtDef<'db>> {
        match self {
            Self::Adt(adt) => Some(adt),
            _ => None,
        }
    }

    pub fn contract(self) -> Option<crate::hir_def::Contract<'db>> {
        match self {
            Self::Contract(c) => Some(c),
            _ => None,
        }
    }
}

impl<'db> TyBase<'db> {
    pub(crate) fn from_hir_prim_ty(db: &'db dyn HirAnalysisDb, hir_prim: HirPrimTy) -> Self {
        match hir_prim {
            HirPrimTy::Tuple(n) => Self::Prim(PrimTy::Tuple(n)),
            HirPrimTy::Array => Self::Prim(PrimTy::Array),
            HirPrimTy::Ptr => Self::Prim(PrimTy::Ptr(AddressSpace::Memory)),
            HirPrimTy::Bool => Self::Prim(PrimTy::Bool),

            HirPrimTy::Int(int_ty) => match int_ty {
                HirIntTy::I8 => Self::Prim(PrimTy::I8),
                HirIntTy::I16 => Self::Prim(PrimTy::I16),
                HirIntTy::I32 => Self::Prim(PrimTy::I32),
                HirIntTy::I64 => Self::Prim(PrimTy::I64),
                HirIntTy::I128 => Self::Prim(PrimTy::I128),
                HirIntTy::I256 => Self::Prim(PrimTy::I256),
                HirIntTy::Isize => Self::Prim(PrimTy::Isize),
            },

            HirPrimTy::Uint(uint_ty) => match uint_ty {
                HirUintTy::U8 => Self::Prim(PrimTy::U8),
                HirUintTy::U16 => Self::Prim(PrimTy::U16),
                HirUintTy::U32 => Self::Prim(PrimTy::U32),
                HirUintTy::U64 => Self::Prim(PrimTy::U64),
                HirUintTy::U128 => Self::Prim(PrimTy::U128),
                HirUintTy::U256 => Self::Prim(PrimTy::U256),
                HirUintTy::Usize => Self::Prim(PrimTy::Usize),
            },

            HirPrimTy::String => Self::Prim(PrimTy::String),
            HirPrimTy::Type => Self::TypeVal(TypeValKindId::new(db, Kind::Star)),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Copy, Eq, Hash, SalsaValue)]
pub enum PrimTy {
    Bool,
    U8,
    U16,
    U32,
    U64,
    U128,
    U256,
    Usize,
    I8,
    I16,
    I32,
    I64,
    I128,
    I256,
    Isize,
    String,
    Array,
    Tuple(usize),
    /// A raw pointer into an address space: `*T` in memory, or `StorPtr<T>`,
    /// `TStorPtr<T>` and `CalldataPtr<T>`.
    Ptr(AddressSpace),
    View,
    BorrowMut,
    BorrowRef,
}

/// Access kinds, ordered by strength: a `mut` access can stand in for a
/// `ref` one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, salsa::SalsaValue)]
pub enum BorrowKind {
    Ref,
    Mut,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CapabilityKind {
    Mut,
    Ref,
    View,
}

impl CapabilityKind {
    pub fn rank(self) -> u8 {
        match self {
            Self::Mut => 3,
            Self::Ref => 2,
            Self::View => 1,
        }
    }
}

impl PrimTy {
    pub fn is_integral(self) -> bool {
        matches!(
            self,
            Self::U8
                | Self::U16
                | Self::U32
                | Self::U64
                | Self::U128
                | Self::U256
                | Self::Usize
                | Self::I8
                | Self::I16
                | Self::I32
                | Self::I64
                | Self::I128
                | Self::I256
                | Self::Isize
        )
    }

    pub fn is_signed_int(self) -> bool {
        matches!(
            self,
            Self::I8 | Self::I16 | Self::I32 | Self::I64 | Self::I128 | Self::I256 | Self::Isize
        )
    }

    pub fn is_bool(self) -> bool {
        matches!(self, Self::Bool)
    }
}

/// The width in bits of a primitive integer type on `target`, or `None` for
/// any other type.
pub fn prim_int_bits(prim: PrimTy, target: Target) -> Option<usize> {
    use PrimTy::*;
    match prim {
        U8 | I8 => Some(8),
        U16 | I16 => Some(16),
        U32 | I32 => Some(32),
        U64 | I64 => Some(64),
        U128 | I128 => Some(128),
        U256 | I256 => Some(256),
        Usize | Isize => Some(target.usize_bits()),
        _ => None,
    }
}

/// Whether the primitive integer type `prim` holds the literal `value`, or
/// `-value` if `negated`, on `target`. As in Rust, a literal is checked
/// against the width `usize` has on the target being compiled for, while a
/// lossless cast must be lossless on every target.
pub fn int_literal_fits_prim(target: Target, prim: PrimTy, value: &BigUint, negated: bool) -> bool {
    prim_int_bits(prim, target).is_some_and(|bits| {
        if prim.is_signed_int() {
            let min_magnitude = BigUint::from(1u8) << (bits - 1);
            if negated {
                value <= &min_magnitude
            } else {
                value < &min_magnitude
            }
        } else {
            !negated && value.bits() <= bits as u64
        }
    })
}

pub(super) trait HasKind<'db> {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db>;
}

impl<'db> HasKind<'db> for TyData<'db> {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        match self {
            TyData::TyVar(ty_var) => ty_var.kind(db),
            TyData::TyParam(ty_param) => ty_param.kind.clone(),
            TyData::AssocTy(assoc) => assoc
                .trait_
                .def(db)
                .assoc_ty(db, assoc.name)
                .and_then(|decl| super::ty_lower::lower_kind_in_bounds(&decl.bounds))
                .unwrap_or(Kind::Star),
            TyData::QualifiedTy(_) => Kind::Star,
            TyData::TyBase(base) => base.kind(db),
            TyData::TyApp(abs, arg) => match abs.kind(db) {
                // `TyId::app` method handles the kind mismatch, so we don't need to verify it again
                // here.
                Kind::Abs(inner) => {
                    if inner.0.has_kind_param() && inner.1.has_kind_param() {
                        return match applied_kind(db, *abs, arg.kind(db)) {
                            Ok(kind) => kind,
                            Err(_) => Kind::Any, // Invalid structural application during recovery.
                        };
                    }
                    inner.1.clone()
                }
                Kind::ConstAbs(inner) => inner.1.clone(),
                _ => Kind::Any,
            },

            TyData::ConstTy(const_ty) => match const_ty.data(db) {
                ConstTyData::Invalid(_) => Kind::Any,
                _ => Kind::Const,
            },

            TyData::TypeEval(eval) => eval.kind(db).clone(),

            TyData::Never => Kind::Star,

            TyData::Invalid(_) => Kind::Any,
        }
    }
}

impl<'db> HasKind<'db> for TyVar<'db> {
    fn kind(&self, _db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        self.kind.clone()
    }
}

impl<'db> HasKind<'db> for TyBase<'db> {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        match self {
            TyBase::Prim(prim) => prim.kind(db),
            TyBase::Adt(adt) => adt.kind(db),
            TyBase::Contract(_) => Kind::Star, // Contracts have no generic params
            TyBase::Func(func) => func.kind(db),
            TyBase::Closure(_) => Kind::Star,
            TyBase::Shape(con) => con.kind(),
            TyBase::TraitFamily(family) => family.kind(db),
            TyBase::TypeVal(_) => Kind::Star,
        }
    }
}

impl<'db> HasKind<'db> for PrimTy {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        match self {
            Self::Array => {
                let usize_ty = TyId::new(db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
                Kind::abs(
                    Kind::Star,
                    Kind::const_abs(ConstDomain::Known(usize_ty), Kind::Star),
                )
            }
            Self::Tuple(n) => (0..*n).fold(Kind::Star, |acc, _| Kind::abs(Kind::Star, acc)),
            Self::Ptr(_) => Kind::abs(Kind::Star, Kind::Star),
            Self::String => {
                let usize_ty = TyId::new(db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
                Kind::const_abs(ConstDomain::Known(usize_ty), Kind::Star)
            }
            Self::View | Self::BorrowMut | Self::BorrowRef => Kind::abs(Kind::Star, Kind::Star),
            _ => Kind::Star,
        }
    }
}

pub(crate) fn kind_from_params<'db>(db: &'db dyn HirAnalysisDb, params: &[TyId<'db>]) -> Kind<'db> {
    let mut kind = Kind::Star;
    for param in params.iter().rev() {
        kind = if let Some(const_ty) = param.const_ty_ty(db) {
            Kind::const_arrow(db, const_ty, kind)
        } else {
            Kind::abs(param.kind(db).clone(), kind)
        };
    }

    kind
}

impl<'db> HasKind<'db> for AdtDef<'db> {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        kind_from_params(db, self.params(db))
    }
}

impl<'db> HasKind<'db> for CallableDef<'db> {
    fn kind(&self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        kind_from_params(db, self.params(db))
    }
}

pub(crate) fn collect_variables<'db, V>(
    db: &'db dyn HirAnalysisDb,
    visitable: &V,
) -> IndexSet<TyVar<'db>>
where
    V: TyVisitable<'db>,
{
    struct TyVarCollector<'db> {
        db: &'db dyn HirAnalysisDb,
        vars: IndexSet<TyVar<'db>>,
    }

    impl<'db> TyVisitor<'db> for TyVarCollector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !ty.has_var(self.db) {
                return;
            }
            walk_ty(self, ty);
        }

        fn visit_var(&mut self, var: &TyVar<'db>) {
            self.vars.insert(var.clone());
        }
    }
    let mut collector = TyVarCollector {
        db,
        vars: IndexSet::default(),
    };

    visitable.visit_with(&mut collector);

    collector.vars
}

pub(crate) fn inference_keys<'db, V>(
    db: &'db dyn HirAnalysisDb,
    visitable: &V,
) -> FxHashSet<InferenceKey<'db>>
where
    V: TyVisitable<'db>,
{
    struct FreeInferenceKeyCollector<'db> {
        db: &'db dyn HirAnalysisDb,
        keys: FxHashSet<InferenceKey<'db>>,
    }

    impl<'db> TyVisitor<'db> for FreeInferenceKeyCollector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !ty.has_var(self.db) {
                return;
            }
            walk_ty(self, ty);
        }

        fn visit_var(&mut self, var: &TyVar<'db>) {
            self.keys.insert(var.key);
        }
    }

    let mut collector = FreeInferenceKeyCollector {
        db,
        keys: FxHashSet::default(),
    };

    visitable.visit_with(&mut collector);
    collector.keys
}

fn pretty_print_ty_app<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    mode: TypePrintMode,
    opts: TyPrintOptions<'db>,
) -> String {
    use PrimTy::*;
    use TyBase::*;

    let (base, args) = decompose_ty_app(db, ty);
    match base.data(db) {
        // A trait family prints as the goal it stands for once its subject is
        // filled, and with `_` for each slot left open before the last one
        // filled.
        TyData::TyBase(TraitFamily(family)) => {
            let filled: Vec<_> = args
                .iter()
                .map(|arg| arg.pretty_print_inner(db, mode, opts))
                .collect();
            let trait_ = family.trait_(db);
            let name = trait_.name(db).to_opt().map_or_else(
                || family.display_name(db),
                |ident| item_display_name(db, trait_.scope(), ident, opts),
            );
            family.render(db, &name, &filled)
        }

        TyData::TyBase(Prim(BorrowMut)) => {
            let Some(inner) = args.first() else {
                return "mut <missing>".to_string();
            };
            format!("mut {}", inner.pretty_print_inner(db, mode, opts))
        }

        TyData::TyBase(Prim(BorrowRef)) => {
            let Some(inner) = args.first() else {
                return "ref <missing>".to_string();
            };
            format!("ref {}", inner.pretty_print_inner(db, mode, opts))
        }

        TyData::TyBase(Prim(View)) => {
            let Some(inner) = args.first() else {
                return "<missing>".to_string();
            };
            inner.pretty_print_inner(db, mode, opts)
        }

        TyData::TyBase(Prim(Ptr(AddressSpace::Memory))) => {
            let Some(inner) = args.first() else {
                return "*<missing>".to_string();
            };
            format!("*{}", inner.pretty_print_inner(db, mode, opts))
        }

        TyData::TyBase(Prim(Array)) => {
            let elem_ty = args[0].pretty_print_inner(db, mode, opts);
            let len = args[1].pretty_print_inner(db, mode, opts);
            format!("[{elem_ty}; {len}]")
        }

        TyData::TyBase(TyBase::Shape(
            ShapeCon::Owned | ShapeCon::Access(_) | ShapeCon::MaybeMut,
        )) => {
            let Some(inner) = args.first() else {
                return base.pretty_print(db).clone();
            };
            format!(
                "{} {}",
                base.pretty_print(db),
                inner.pretty_print_inner(db, mode, opts)
            )
        }

        // A value of an opaque shape prints as the shape.
        TyData::TyBase(TyBase::Shape(ShapeCon::Value | ShapeCon::Carrier)) => {
            args.first().map_or_else(
                || base.pretty_print(db).clone(),
                |shape| shape.pretty_print_inner(db, mode, opts),
            )
        }

        TyData::TyBase(TyBase::Shape(ShapeCon::Params(_))) => format!(
            "({})",
            args.iter()
                .map(|arg| arg.pretty_print_inner(db, mode, opts))
                .collect::<Vec<_>>()
                .join(", ")
        ),

        TyData::TyBase(Prim(Tuple(_))) => {
            let mut args = args.iter();
            let mut s = ("(").to_string();
            if let Some(first) = args.next() {
                s.push_str(&first.pretty_print_inner(db, mode, opts));
                for arg in args {
                    s.push_str(", ");
                    s.push_str(&arg.pretty_print_inner(db, mode, opts));
                }
            }
            s.push(')');
            s
        }

        _ => {
            let (mut s, args_to_print) = match base.data(db) {
                TyData::TyBase(Func(func_def)) => {
                    let params = func_def.params(db);
                    let visible: Vec<TyId<'db>> = args
                        .iter()
                        .copied()
                        .enumerate()
                        .filter_map(|(idx, arg)| {
                            let is_hidden = params.get(idx).is_some_and(|param_ty| {
                                matches!(
                                    param_ty.data(db),
                                    TyData::TyParam(param) if param.is_effect_provider()
                                )
                            });
                            (!is_hidden).then_some(arg)
                        })
                        .collect();
                    let (name, consumed) = func_def.name(db).map_or_else(
                        || ("<unknown>".to_string(), 0),
                        |n| callable_display_name(db, func_def.scope(), n, &visible, opts),
                    );
                    (format!("fn {name}"), visible[consumed..].to_vec())
                }
                _ => (base.pretty_print_inner(db, mode, opts), args.clone()),
            };

            let mut args_iter = args_to_print.iter();
            if let Some(first) = args_iter.next() {
                s.push('<');
                s.push_str(&first.pretty_print_inner(db, mode, opts));
                for arg in args_iter {
                    s.push_str(", ");
                    s.push_str(&arg.pretty_print_inner(db, mode, opts));
                }
                s.push('>');
            }
            s
        }
    }
}

/// Decompose type application into the base type and type arguments.
/// e.g., `App(App(T, U), App(V, W))` -> `(T, [U, App(V, W)])`
#[salsa::tracked]
pub(crate) fn decompose_ty_app<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> (TyId<'db>, Vec<TyId<'db>>) {
    let mut base = ty;
    let mut args = Vec::new();
    while let TyData::TyApp(lhs, rhs) = base.data(db) {
        args.push(*rhs);
        base = *lhs;
    }
    args.reverse();
    (base, args)
}

bitflags! {
    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    pub struct TyFlags: u8 {
        const HAS_INVALID = 0b0000_0001;
        const HAS_VAR = 0b0000_0010;
        const HAS_PARAM = 0b0000_0100;
        const HAS_PROJECTION = 0b0000_1000;
        const HAS_FAMILY = 0b0001_0000;
        const HAS_PENDING = 0b0010_0000;
        const HAS_NEVER = 0b0100_0000;
    }
}

#[salsa::tracked(returns(copy))]
pub(crate) fn ty_flags<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyFlags {
    struct Collector<'db> {
        db: &'db dyn HirAnalysisDb,
        flags: TyFlags,
    }

    impl<'db> TyVisitor<'db> for Collector<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }

        fn visit_ty(&mut self, ty: TyId<'db>) {
            // Types form an interned DAG. Reuse each child's cached flags so
            // repeated subtrees are not walked once for every occurrence.
            self.flags |= ty.flags(self.db);
        }

        fn visit_var(&mut self, _: &TyVar) {
            self.flags.insert(TyFlags::HAS_VAR);
        }

        fn visit_param(&mut self, _: &TyParam) {
            self.flags.insert(TyFlags::HAS_PARAM)
        }

        fn visit_const_param(&mut self, _: &TyParam<'db>, _: TyId<'db>) {
            self.flags.insert(TyFlags::HAS_PARAM)
        }

        fn visit_invalid(&mut self, _: &InvalidCause) {
            self.flags.insert(TyFlags::HAS_INVALID);
        }

        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            // An identity capture reads its owner's formals without
            // spelling them, so the body still depends on parameters. A
            // capture with no formals, such as the `4` in
            // `type Bytes4 = FixedBytes<4>`, depends on none.
            if let ConstTyData::UnEvaluated {
                capture: ConstCaptureEnv::Identity(domain),
                ..
            } = const_ty.data(self.db)
                && domain.has_formals(self.db)
            {
                self.flags.insert(TyFlags::HAS_PARAM);
            }
            walk_const_ty(self, const_ty);
        }
    }

    let mut collector = Collector {
        db,
        flags: match ty.data(db) {
            TyData::AssocTy(_) | TyData::QualifiedTy(_) | TyData::TypeEval(_) => {
                TyFlags::HAS_PROJECTION
            }
            TyData::TyBase(TyBase::Adt(_))
                if matches!(ty.kind(db).domain_error(), Some(KindUnifyError::Pending(_))) =>
            {
                TyFlags::HAS_PENDING
            }
            _ => TyFlags::empty(),
        },
    };

    walk_ty(&mut collector, ty);
    collector.flags
}

#[cfg(test)]
mod tests {
    #[test]
    fn shared_kind_impl_overlap() {
        use crate::analysis::ty::{
            trait_def::does_impl_trait_conflict, trait_lower::lower_impl_trait_header,
        };

        // Alternate which impl supplies the arrow. The last slot revisits K0
        // after the preceding slots have made its expanded size exponential.
        let slots = 0..=32;
        let args = slots
            .clone()
            .map(|i| format!("A{i}"))
            .collect::<Vec<_>>()
            .join(", ");
        let header = |kinds: Vec<String>, types: Vec<String>| {
            kinds
                .into_iter()
                .chain(types)
                .collect::<Vec<_>>()
                .join(", ")
        };
        let params = header(
            slots.clone().map(|i| format!("kind K{i}")).collect(),
            slots.clone().map(|i| format!("A{i}: (K{i})")).collect(),
        );
        let mut source = format!("struct S {{}}\ntrait T<{params}> {{}}\n");
        for side in 0..2 {
            let kinds = (side..=33)
                .step_by(2)
                .map(|i| format!("kind K{i}"))
                .collect();
            let types = slots
                .clone()
                .map(|i| {
                    if i == 32 {
                        let k = if side == 0 { 0 } else { 33 };
                        format!("A{i}: (K{k})")
                    } else if i % 2 == side {
                        format!("A{i}: (K{i})")
                    } else {
                        let k = i + 1;
                        format!("A{i}: K{k} -> K{k}")
                    }
                })
                .collect();
            let params = header(kinds, types);
            source.push_str(&format!("impl<{params}> T<{args}> for S {{}}\n"));
        }
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("overlap.fe".into(), &source);
        let (module, _) = db.top_mod(file);
        let impls = module.all_impl_traits(&db);
        assert_eq!(impls.len(), 2);
        let lower = |i: usize| lower_impl_trait_header(&db, impls[i]).unwrap();
        assert!(does_impl_trait_conflict(&db, lower(0), lower(1)));
    }

    #[test]
    fn alternating_overlap_kind_pairs() {
        let db = HirAnalysisTestDb::default();
        let mut table = UnificationTable::new(&db);
        let mut a = table.fresh_kind_var();
        let mut b = table.fresh_kind_var();
        for i in 0..32 {
            let next = [table.fresh_kind_var(), table.fresh_kind_var()];
            for k in &next {
                let x = table.new_var(TyVarSort::General, k);
                let y = table.new_var(TyVarSort::General, &Kind::abs(a.clone(), b.clone()));
                if i % 2 == 0 {
                    table.unify(x, y).unwrap();
                } else {
                    table.unify(y, x).unwrap();
                }
            }
            [a, b] = next;
            let mut arrows = 0;
            table.resolved_kind(&a).any_node(
                |k| k,
                |k| {
                    arrows += usize::from(k.arrow_id().is_some());
                    false
                },
            );
            assert!(arrows <= 2 * (i + 1), "{arrows} arrows at level {i}");
        }
    }

    #[test]
    fn rejected_kind_match_rolls_back() {
        let mut matcher = KindMatcher::default();
        let k = matcher.fresh_var();
        let arrow = Kind::abs(Kind::Star, Kind::Star);
        assert!(
            matcher
                .unify(&Kind::abs(k.clone(), Kind::Constraint), &arrow)
                .is_err()
        );
        matcher.unify(&k, &arrow).unwrap();
    }

    #[test]
    fn deep_structural_kind_chain() {
        let mut u = KindUnifier::default();
        let vars: Vec<_> = (0..16384).map(|_| u.fresh_var()).collect();
        for pair in vars.windows(2) {
            u.unify(&pair[0], &Kind::abs(pair[1].clone(), Kind::Star))
                .unwrap();
        }
        u.unify(vars.last().unwrap(), &Kind::Star).unwrap();
        let roots = u.map_resolved_roots(&vars, Kind::clone);
        // Each child must be the next root, so the entire chain retains
        // exactly one arrow per equation regardless of the number of roots.
        for pair in roots.windows(2) {
            let Kind::Abs(p) = &pair[0] else { panic!() };
            assert!(p.0.arrow_id() == pair[1].arrow_id());
        }
        let root = u.resolve(&vars[0]);
        let copy = u.resolve(&vars[0]);
        assert!(root == copy);
        assert_eq!(root.pretty_print(&HirAnalysisTestDb::default()), "...");
        u.unify(&root, &copy).unwrap();
        KindMatcher::default().unify(&root, &copy).unwrap();
        use std::hash::BuildHasher;
        let hasher = std::collections::hash_map::RandomState::new();
        assert_eq!(hasher.hash_one(&root), hasher.hash_one(&copy));
    }

    #[test]
    fn long_kind_chain_rolls_back() {
        let mut u = KindUnifier::default();
        let vars: Vec<_> = (0..4096).map(|_| u.fresh_var()).collect();
        let snapshot = u.snapshot();
        for pair in vars.windows(2) {
            u.unify(&pair[0], &pair[1]).unwrap();
        }
        u.unify(vars.last().unwrap(), &Kind::Star).unwrap();
        assert_eq!(u.resolve(&vars[0]), Kind::Star);
        u.rollback_to(snapshot);
        assert_eq!(u.resolve(&vars[0]), vars[0]);
    }

    #[test]
    fn shared_kind_equations() {
        let mut u = KindUnifier::default();
        let vars: Vec<_> = (0..=48).map(|_| u.fresh_var()).collect();
        for (i, pair) in vars.windows(2).enumerate() {
            u.unify(&pair[0], &Kind::abs(pair[1].clone(), pair[1].clone()))
                .unwrap();
            if i == 1 {
                let Kind::Abs(ref p) = u.resolve(&vars[0]) else {
                    panic!()
                };
                assert!(p.0.arrow_id().unwrap() == p.1.arrow_id().unwrap());
            }
        }
        let mut matcher = KindMatcher::default();
        let mut formal = matcher.fresh_var();
        for _ in 0..32 {
            formal = Kind::abs(formal.clone(), formal);
        }
        let actual = u.resolve(&vars[16]);
        matcher.unify(&formal, &actual).unwrap();
        let resolved = matcher.resolve(&formal);
        assert_eq!(resolved, actual);
        let Kind::Abs(ref p) = resolved else { panic!() };
        assert!(p.0.arrow_id().unwrap() == p.1.arrow_id().unwrap());
        let root = u.resolve(&vars[0]);
        let copy = u.resolve(&root);
        u.unify(&root, &copy).unwrap();
        assert!(root == copy);
        assert_eq!(root.pretty_print(&HirAnalysisTestDb::default()), "...");
        use std::hash::BuildHasher;
        let hasher = std::collections::hash_map::RandomState::new();
        assert_eq!(hasher.hash_one(&root), hasher.hash_one(&copy));
        assert_eq!(u.unify(&vars[48], &vars[0]), Err(KindUnifyError::Cycle));
    }

    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    thread_local! {
        pub(super) static TYPE_EVAL_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    #[test]
    fn contains_type_eval_visits_shared_projections_once() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("shared.fe".into(), "trait Marker {}");
        let (module, _) = db.top_mod(file);
        let inst = TraitInstId::new(
            &db,
            module.all_traits(&db)[0],
            vec![TyId::u8(&db)],
            common::indexmap::IndexMap::new(),
            ModeMarker::None,
        );
        let mut ty = TyId::qualified_ty(&db, inst);
        for depth in 1..=32 {
            ty = TyId::tuple_with_elems(&db, &[ty, ty]);
            TYPE_EVAL_VISITS.set(0);
            assert!(!ty.contains_type_eval(&db));
            // Each pair adds two applications above the shared projection.
            assert_eq!(TYPE_EVAL_VISITS.get(), 2 * depth + 1);
        }
    }

    #[test]
    fn params_shape_terms() {
        let db = HirAnalysisTestDb::default();
        let (u256, bool) = (TyId::u256(&db), TyId::bool(&db));
        let params = vec![
            Shape::Owned(u256),
            Shape::Access(BorrowKind::Ref, bool),
            Shape::Tuple(vec![
                Shape::Owned(u256),
                Shape::Access(BorrowKind::Mut, u256),
            ]),
        ];
        let term = TyId::params_shape(&db, &params);
        assert_eq!(term.kind(&db), &Kind::Shape);
        assert!(!term.is_star_kind(&db));
        assert_eq!(term.as_params_shape(&db), Some(params));
        assert_eq!(
            term.pretty_print(&db),
            "(own u256, ref bool, (own u256, mut u256))"
        );
        assert_eq!(
            TyId::params_shape(&db, &[]).as_params_shape(&db),
            Some(Vec::new())
        );
        assert_eq!(u256.as_params_shape(&db), None);
    }

    #[test]
    fn pending_const_domains_defer_in_both_unifiers() {
        use crate::analysis::ty::{
            trait_resolution::PendingReason,
            unify::{UnificationError, UnificationTable},
        };
        let db = HirAnalysisTestDb::default();
        let reason = PendingReason::GeneratedModule;
        let pending = TyId::invalid(&db, InvalidCause::PendingDependency(reason, None));
        let known = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
        let invalid = TyId::invalid(&db, InvalidCause::InvalidConstParamTy);
        for result in [Kind::Star, Kind::abs(Kind::Star, Kind::Constraint)] {
            let expected = Kind::const_arrow(&db, known, result.clone());
            let waiting = Kind::const_arrow(&db, pending, result.clone());
            let bad = Kind::const_arrow(&db, invalid, result);
            let mut table = UnificationTable::new(&db);
            for (lhs, rhs) in [(&waiting, &expected), (&expected, &waiting)] {
                assert_eq!(
                    KindMatcher::default().unify(lhs, rhs),
                    Err(KindUnifyError::Pending(reason))
                );
                let x = table.new_var(TyVarSort::General, lhs);
                let y = table.new_var(TyVarSort::General, rhs);
                assert_eq!(table.unify(x, y), Err(UnificationError::PendingDependency));
            }
            assert_eq!(
                table.unify_kind(&bad, &expected),
                Err(UnificationError::TypeMismatch)
            );
            assert_eq!(
                KindMatcher::default().unify(&bad, &expected),
                Err(KindUnifyError::Invalid(invalid))
            );
        }
    }

    #[test]
    fn const_abs_matching_and_printing() {
        let db = HirAnalysisTestDb::default();
        let usize_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
        let bool_ty = TyId::bool(&db);

        let ty_arrow = Kind::abs(Kind::Star, Kind::Star);
        let const_usize = Kind::const_abs(ConstDomain::Known(usize_ty), Kind::Star);
        let const_bool = Kind::const_abs(ConstDomain::Known(bool_ty), Kind::Star);
        let const_unknown =
            Kind::const_arrow(&db, TyId::invalid(&db, InvalidCause::Other), Kind::Star);
        let fixed_kind = Kind::const_abs(
            ConstDomain::Known(usize_ty),
            Kind::abs(Kind::Star, Kind::Star),
        );
        let array_kind = Kind::abs(
            Kind::Star,
            Kind::const_abs(ConstDomain::Known(usize_ty), Kind::Star),
        );
        let higher_const = Kind::abs(const_usize.clone(), Kind::Star);

        assert!(!ty_arrow.does_match(&const_usize));
        assert!(!const_usize.does_match(&ty_arrow));
        assert!(!ty_arrow.does_match(&const_unknown));
        assert!(const_usize.does_match(&const_usize));
        assert!(!const_usize.does_match(&const_bool));
        assert!(!const_usize.does_match(&const_unknown));
        assert!(!const_unknown.does_match(&const_bool));
        assert!(Kind::Any.does_match(&const_usize));
        assert!(const_usize.does_match(&Kind::Any));

        assert_eq!(ty_arrow.pretty_print(&db), "(* -> *)");
        assert_eq!(const_usize.pretty_print(&db), "const usize -> *");
        assert_eq!(const_bool.pretty_print(&db), "const bool -> *");
        assert_eq!(const_unknown.pretty_print(&db), "const _ -> *");
        assert_eq!(fixed_kind.pretty_print(&db), "const usize -> * -> *");
        assert_eq!(array_kind.pretty_print(&db), "* -> const usize -> *");
        assert_eq!(higher_const.pretty_print(&db), "(const usize -> *) -> *");

        assert!(!Kind::Star.does_match(&Kind::Const));
        assert!(!Kind::Const.does_match(&Kind::Star));
        assert!(Kind::Const.does_match(&Kind::Const));
        assert!(Kind::Any.does_match(&Kind::Const));
        assert!(Kind::Const.does_match(&Kind::Any));

        assert_eq!(
            ty_arrow.const_slot_mismatch_detail(&db, &const_usize, Some("String")),
            Some("`String` takes a const of type `usize` where a type is expected".to_string())
        );
        assert_eq!(
            Kind::abs(Kind::Star, Kind::abs(Kind::Star, Kind::Star)).const_slot_mismatch_detail(
                &db,
                &array_kind,
                Some("Buf")
            ),
            Some("`Buf` takes a const of type `usize` where a type is expected".to_string())
        );
        // Contravariant higher-order mismatches do not misstate the polarity.
        assert_eq!(
            Kind::abs(ty_arrow.clone(), Kind::Star).const_slot_mismatch_detail(
                &db,
                &higher_const,
                Some("Higher")
            ),
            None
        );
    }

    #[test]
    fn builtin_constructor_kinds_and_applicable_ty() {
        let db = HirAnalysisTestDb::default();
        let usize_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));
        let u8_ty = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::U8)));

        let string = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::String)));
        assert_eq!(string.kind(&db).pretty_print(&db), "const usize -> *");
        assert_eq!(
            string.applicable_ty(&db),
            Some(ApplicableTyProp {
                kind: Kind::Const,
                const_ty: Some(usize_ty),
            })
        );

        let array_ctor = TyId::new(&db, TyData::TyBase(TyBase::Prim(PrimTy::Array)));
        assert_eq!(
            array_ctor.kind(&db).pretty_print(&db),
            "* -> const usize -> *"
        );
        assert_eq!(
            array_ctor.applicable_ty(&db),
            Some(ApplicableTyProp {
                kind: Kind::Star,
                const_ty: None,
            })
        );

        let array_u8 = TyId::array(&db, u8_ty);
        assert_eq!(array_u8.kind(&db).pretty_print(&db), "const usize -> *");
        assert_eq!(
            array_u8.applicable_ty(&db),
            Some(ApplicableTyProp {
                kind: Kind::Const,
                const_ty: Some(usize_ty),
            })
        );

        let four = TyId::const_ty(&db, ConstTyId::integer(&db, usize_ty, 4usize.into()));
        assert_eq!(four.kind(&db), &Kind::Const);
        assert!(!four.is_star_kind(&db));
        assert_eq!(four.applicable_ty(&db), None);
    }
}
