use crate::hir_def::ModeMarker;
use common::indexmap::IndexMap;

use crate::analysis::HirAnalysisDb;
use crate::analysis::name_resolution::{PathRes, PathResError, resolve_path_with_minter};
use crate::analysis::ty::const_ty::{
    ConstCanonEnv, ConstCanonMode, LoweringContext, canonicalize_trait_inst_for_mode,
    canonicalize_ty_for_mode,
};
use crate::analysis::ty::fold::TyFoldable;
use crate::analysis::ty::normalize::normalize_from_assumptions;
use crate::analysis::ty::subst::substitute_complete;
use crate::analysis::ty::trait_def::TraitInstId;
use crate::analysis::ty::trait_resolution::{
    PredicateListId,
    constraint::{AssocItemPathRes, resolve_assoc_item_path},
};
use crate::analysis::ty::ty_check::Callable;
use crate::analysis::ty::ty_def::TyId;
use crate::analysis::ty::ty_lower::{
    CompleteSubst, LoweredSlot, ParamDomainId, ParamSchemaId, func_implicit_param_plan,
    lower_hir_ty_with_minter,
};
use crate::hir_def::scope_graph::ScopeId;
use crate::hir_def::{Func, Partial, PathId, TypeId as HirTypeId, TypeKind};

pub mod elaborate;
pub mod match_;
pub mod model;
pub mod rows;

pub use model::{
    EffectFamily, EffectForwarder, EffectPatternKey, EffectQuery, EffectQueryMode,
    EffectRequirementDecl, EffectRequirementKey, EffectWitness, ForwardedEffectKey,
    ForwardedTraitKey, ForwardedTypeKey, KeyedEffectEntry, PatternSlot, PatternSlotId,
    PatternSlotKind, PatternSlots, StoredEffectKey, StoredTraitKey, StoredTypeKey, TraitKeySchema,
    TraitPatternKey, TypeKeySchema, TypePatternKey, effect_family_for_trait,
    effect_family_for_type, forwarded_trait_key_is_well_formed, forwarded_type_key_is_well_formed,
    stored_trait_key_is_rigid, stored_type_key_is_rigid,
    stored_value_contains_implicit_layout_params, stored_value_contains_out_of_scope_params,
    stored_value_is_storage_rigid, trait_key_schema_is_well_formed, type_key_schema_is_well_formed,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum EffectKeyKind {
    Type,
    Trait,
    Row,
    Other,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) enum ResolvedEffectKey<'db> {
    Type(TypeKeySchema<'db>),
    Trait(TraitKeySchema<'db>),
    Row(rows::RowKey<'db>),
    AmbiguousRow(Vec<TraitInstId<'db>>),
    Invalid,
    Other,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CanonicalEffectIdentity<'db> {
    pub key_kind: EffectKeyKind,
    pub key_ty: Option<TyId<'db>>,
    pub key_trait: Option<TraitInstId<'db>>,
    pub key_row: Option<rows::RowKey<'db>>,
    pub key_syntax: HirTypeId<'db>,
    pub is_mut: bool,
}

impl<'db> ResolvedEffectKey<'db> {
    /// The key's kind and type or trait; a row has neither.
    pub(crate) fn into_parts(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> (EffectKeyKind, Option<TyId<'db>>, Option<TraitInstId<'db>>) {
        match self {
            Self::Type(schema) => (EffectKeyKind::Type, Some(schema.carrier), None),
            Self::Trait(schema) => (EffectKeyKind::Trait, None, Some(schema.into_trait_inst(db))),
            Self::Row(_) | Self::AmbiguousRow(_) | Self::Invalid | Self::Other => {
                (EffectKeyKind::Other, None, None)
            }
        }
    }

    pub(crate) fn into_requirement_key(
        self,
        db: &'db dyn HirAnalysisDb,
    ) -> crate::core::semantic::EffectRequirementKey<'db> {
        use crate::core::semantic::EffectRequirementKey;
        match self {
            Self::Type(schema) => EffectRequirementKey::Type(schema.carrier),
            Self::Trait(schema) => EffectRequirementKey::Trait(schema.into_trait_inst(db)),
            Self::Row(row) => EffectRequirementKey::Row(row),
            Self::AmbiguousRow(_) | Self::Invalid | Self::Other => EffectRequirementKey::Other,
        }
    }
}

pub(crate) fn canonical_effect_identity_for_binding<'db>(
    db: &'db dyn HirAnalysisDb,
    binding: &crate::core::semantic::EffectRequirement<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    assoc_evidence: Option<TraitInstId<'db>>,
) -> CanonicalEffectIdentity<'db> {
    let normalize_trait =
        |inst| normalize_effect_identity_trait(db, inst, scope, assumptions, assoc_evidence);
    CanonicalEffectIdentity {
        key_kind: binding.key.kind(),
        key_ty: binding
            .key
            .key_ty()
            .map(|ty| normalize_effect_identity_ty(db, ty, scope, assumptions, assoc_evidence)),
        key_trait: binding.key.key_trait().map(normalize_trait),
        key_row: binding.key.key_row().map(|row| rows::RowKey {
            inst: normalize_trait(row.inst),
            row: row.row,
        }),
        key_syntax: binding.binding_ty,
        is_mut: binding.is_mut,
    }
}

/// The index of each effect's provider parameter among the function's
/// generic arguments: one for each effect whose key is a trait.
#[salsa::tracked]
pub fn place_effect_provider_param_index_map<'db>(
    db: &'db dyn HirAnalysisDb,
    func: Func<'db>,
) -> Vec<Option<usize>> {
    func_implicit_param_plan(db, func).provider_param_index_by_effect
}

pub(crate) fn resolve_effect_key<'db>(
    db: &'db dyn HirAnalysisDb,
    key_ty: HirTypeId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> ResolvedEffectKey<'db> {
    let lowering_cx = LoweringContext::new();
    match lower_effect_key_schema(db, key_ty, scope, assumptions, &lowering_cx) {
        ResolvedEffectKey::Type(schema) if !type_key_schema_is_well_formed(db, schema) => {
            ResolvedEffectKey::Invalid
        }
        ResolvedEffectKey::Trait(schema) if !trait_key_schema_is_well_formed(db, &schema) => {
            ResolvedEffectKey::Invalid
        }
        key => key,
    }
}

/// Capture obligations from the written key before normalization erases aliases.
pub(crate) fn resolve_effect_path_with_support<'db>(
    db: &'db dyn HirAnalysisDb,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    cx: LoweringContext<'db>,
) -> (
    Result<PathRes<'db>, PathResError<'db>>,
    crate::analysis::probe::Support<'db>,
) {
    super::ty_lower::with_lowering_support(db, scope, assumptions, cx, |cx| {
        resolve_path_with_minter(db, path, scope, assumptions, false, cx)
    })
}

pub(crate) fn resolve_effect_path<'db>(
    db: &'db dyn HirAnalysisDb,
    key_path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
) -> ResolvedEffectKey<'db> {
    let key_ty = HirTypeId::new(db, TypeKind::Path(Partial::Present(key_path)));
    resolve_effect_key(db, key_ty, scope, assumptions)
}

/// Lower a key's declaration shape without requiring it to be a valid effect.
/// A deferred lowering context keeps const bodies unevaluated until bounds
/// are checked against the completed callable parameter list.
pub(crate) fn lower_effect_key_schema<'db>(
    db: &'db dyn HirAnalysisDb,
    key_ty: HirTypeId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> ResolvedEffectKey<'db> {
    let TypeKind::Path(path) = key_ty.data(db) else {
        let carrier = normalize_from_assumptions(
            db,
            lower_hir_ty_with_minter(db, key_ty, scope, assumptions, lowering_cx),
            scope,
            assumptions,
        );
        return if carrier.is_star_kind(db) {
            ResolvedEffectKey::Type(TypeKeySchema { carrier })
        } else {
            ResolvedEffectKey::Invalid
        };
    };
    let Some(key_path) = path.to_opt() else {
        return ResolvedEffectKey::Other;
    };
    match resolve_path_with_minter(db, key_path, scope, assumptions, false, lowering_cx) {
        Ok(PathRes::Ty(ty)) if ty.is_star_kind(db) => {
            let ty = normalize_from_assumptions(db, ty, scope, assumptions);
            ResolvedEffectKey::Type(TypeKeySchema { carrier: ty })
        }
        Ok(PathRes::TyAlias(_, ty, _)) if ty.is_star_kind(db) => {
            let schema = TypeKeySchema {
                carrier: normalize_from_assumptions(db, ty, scope, assumptions),
            };
            ResolvedEffectKey::Type(schema)
        }
        Ok(PathRes::Trait(trait_inst)) => {
            // Normalize associated equalities so the key names its arguments.
            let trait_inst = normalize_from_assumptions(db, trait_inst, scope, assumptions);
            let schema = TraitKeySchema::from_canonical_trait_binding(db, trait_inst);
            ResolvedEffectKey::Trait(schema)
        }
        _ => match resolve_assoc_item_path(
            db,
            key_path,
            scope,
            assumptions,
            lowering_cx,
            |trait_def, name| {
                trait_def
                    .rows(db)
                    .iter()
                    .position(|row| row.name.to_opt() == Some(name))
            },
        ) {
            // A row is its trait instance's, whatever the bound says of the
            // instance's associated types.
            AssocItemPathRes::Found(inst, row) => ResolvedEffectKey::Row(rows::RowKey {
                inst: TraitInstId::new(
                    db,
                    inst.def(db),
                    inst.args(db).to_vec(),
                    IndexMap::new(),
                    ModeMarker::None,
                ),
                row: row as u16,
            }),
            AssocItemPathRes::Ambiguous(candidates) => ResolvedEffectKey::AmbiguousRow(candidates),
            AssocItemPathRes::NotFound => ResolvedEffectKey::Other,
        },
    }
}

pub(crate) fn instantiate_trait_effect_key<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_key: TraitInstId<'db>,
    callable: &Callable<'db>,
) -> TraitInstId<'db> {
    instantiate_effect_key_value(db, trait_key, callable)
}

pub(crate) fn instantiate_type_effect_key<'db>(
    db: &'db dyn HirAnalysisDb,
    key_ty: TyId<'db>,
    callable: &Callable<'db>,
) -> TyId<'db> {
    instantiate_effect_key_value(db, key_ty, callable)
}

fn instantiate_effect_key_value<'db, T>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    callable: &Callable<'db>,
) -> T
where
    T: TyFoldable<'db>,
{
    let schema = ParamSchemaId::callable(db, callable.callable_def());
    let mut args = callable.generic_args().to_vec();
    for (index, arg) in args.iter_mut().enumerate() {
        let formal = schema
            .declared_formal_at(db, LoweredSlot(index))
            .expect("effect key slot has a formal");
        if formal
            .as_generic_param(db)
            .is_some_and(|param| param.is_implicit())
        {
            *arg = formal;
        }
    }
    let domain = ParamDomainId::full(db, schema);
    let subst = CompleteSubst::new(domain, db, args)
        .expect("effect key callable arguments must cover their schema");
    substitute_complete(db, value, &subst)
        .expect("effect key must use its callable declaration schema")
}

pub(crate) fn normalize_effect_identity_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    assoc_evidence: Option<TraitInstId<'db>>,
) -> TyId<'db> {
    canonicalize_ty_for_mode(
        db,
        ty,
        ConstCanonEnv::new(scope, assumptions, assoc_evidence),
        ConstCanonMode::Identity,
    )
}

pub(crate) fn normalize_effect_identity_trait<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_key: TraitInstId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    assoc_evidence: Option<TraitInstId<'db>>,
) -> TraitInstId<'db> {
    canonicalize_trait_inst_for_mode(
        db,
        trait_key,
        ConstCanonEnv::new(scope, assumptions, assoc_evidence),
        ConstCanonMode::Identity,
    )
}
