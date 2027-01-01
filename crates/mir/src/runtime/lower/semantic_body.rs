use cranelift_entity::EntityRef;
use hir::analysis::{
    diagnostics::DiagnosticVoucher,
    semantic::{
        PlaceProvenance, SLocal, SLocalId, SemanticBody, SemanticInstance, SemanticLocalRole,
        SemanticNormalizationFailure,
        normalized::{
            NDataProjection, NExpr, NIndex, NLayoutBackingSource, NLayoutPlan, NOperand, NPlace,
            NPlaceBase, NRootId, NRootKind, NStatementKind, NValueId, NormalizedBody,
            normalize_runtime_semantic_body,
        },
    },
    ty::ty_check::LocalBinding,
};
use hir::hir_def::{ExprId, FuncParamMode};

use crate::{db::MirDb, runtime::package::LowerError};

use super::{
    classify::runtime_effect_binding_plan_for_binding_idx,
    source::local_read_places_extractable_from_value,
    type_info::{RuntimeTypeEnv, stored_class_for_ty_in_env},
};

/// The admitted semantic and representation artifacts consumed by runtime lowering.
///
/// `NormalizedBody` is the semantic authority: the runtime body, folded and
/// cut to the control flow the borrow check proved executable by
/// [`normalize_runtime_semantic_body`]. `NLayoutPlan` records source and
/// backing metadata; `value_locals` assigns runtime storage independently of that
/// source identity. Synthetic values never overwrite their containing source local.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct RuntimeSemanticBody<'db> {
    pub(crate) normalized: NormalizedBody<'db>,
    pub(crate) layout_plan: NLayoutPlan<'db>,
    pub(crate) source: SemanticBody<'db>,
    /// Source locals retain their indices for bindings and root metadata. Fresh
    /// direct locals follow them for values introduced by normalization.
    pub(crate) locals: Vec<SLocal<'db>>,
    value_locals: Vec<SLocalId>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct RuntimeOperand {
    pub(crate) local: SLocalId,
    pub(crate) value: Option<NValueId>,
    pub(crate) origin: Option<ExprId>,
    pub(crate) mode: hir::analysis::semantic::normalized::ReadMode,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct RuntimeRootDemand {
    read_by_place: bool,
    written_by_place: bool,
    borrowed_or_addr_taken: bool,
    mut_borrowed_or_addr_taken: bool,
    passed_by_place: bool,
    nonself_backing_place: bool,
    always_rooted: bool,
}

impl RuntimeRootDemand {
    pub(crate) fn needs_runtime_root(self) -> bool {
        self.read_by_place
            || self.written_by_place
            || self.borrowed_or_addr_taken
            || self.mut_borrowed_or_addr_taken
            || self.passed_by_place
            || self.nonself_backing_place
            || self.always_rooted
    }

    pub(crate) fn needs_projectable_owned_storage(self) -> bool {
        self.read_by_place
            || self.written_by_place
            || self.borrowed_or_addr_taken
            || self.mut_borrowed_or_addr_taken
            || self.passed_by_place
    }

    pub(crate) fn permits_unrooted_value_projection_reads(self) -> bool {
        !self.written_by_place
            && !self.borrowed_or_addr_taken
            && !self.mut_borrowed_or_addr_taken
            && !self.passed_by_place
    }
}

impl<'db> RuntimeSemanticBody<'db> {
    pub(crate) fn admitted(
        db: &'db dyn MirDb,
        instance: SemanticInstance<'db>,
    ) -> Result<Self, LowerError> {
        let artifacts =
            normalize_runtime_semantic_body(db, instance).map_err(|error| match error {
                SemanticNormalizationFailure::Rejected(diag)
                | SemanticNormalizationFailure::InternalFailure(diag) => {
                    LowerError::Analysis(diag.to_complete(db))
                }
                SemanticNormalizationFailure::Blocked(_) => LowerError::Unsupported(format!(
                    "semantic normalization failed for {:?}: {error:?}",
                    instance.key(db)
                )),
            })?;
        Ok(Self {
            normalized: artifacts.body,
            layout_plan: artifacts.layout_plan,
            source: instance.body(db).clone(),
            locals: artifacts.layout_locals.locals,
            value_locals: artifacts.layout_locals.value_locals,
        })
    }

    pub(crate) fn owner(&self) -> SemanticInstance<'db> {
        self.normalized.owner
    }

    pub(crate) fn local(&self, local: SLocalId) -> Option<&SLocal<'db>> {
        self.locals.get(local.index())
    }

    pub(crate) fn value_local(&self, value: NValueId) -> Option<SLocalId> {
        self.value_locals.get(value.index()).copied()
    }

    pub(crate) fn operand_local(&self, operand: NOperand) -> Option<SLocalId> {
        self.value_local(operand.value)
    }

    pub(crate) fn runtime_operand(&self, operand: NOperand) -> Option<RuntimeOperand> {
        Some(RuntimeOperand {
            local: self.operand_local(operand)?,
            value: Some(operand.value),
            origin: operand.origin,
            mode: operand.mode,
        })
    }

    pub(crate) fn root_local(&self, root: NRootId) -> Option<SLocalId> {
        match self.normalized.root(root)?.kind {
            NRootKind::Temporary { value } => self.value_local(value),
            _ => self.layout_plan.root_source(root),
        }
    }

    pub(crate) fn root_demand(&self, db: &'db dyn MirDb, local: SLocalId) -> RuntimeRootDemand {
        let mut demand = RuntimeRootDemand {
            always_rooted: self.local(local).is_some_and(|local| {
                matches!(
                    local.role,
                    SemanticLocalRole::PlaceCarrier { .. }
                        | SemanticLocalRole::PlaceBoundValue {
                            provenance: PlaceProvenance::RootProvider(_),
                            ..
                        }
                )
            }),
            ..RuntimeRootDemand::default()
        };
        for block in &self.normalized.blocks {
            for statement in &block.statements {
                match &statement.kind {
                    NStatementKind::Define { expr, .. } => {
                        self.mark_expr_root_demand(db, local, expr, &mut demand)
                    }
                    NStatementKind::End { .. }
                    | NStatementKind::Drop { .. }
                    | NStatementKind::OpenCarry { .. }
                    | NStatementKind::CheckIndex { .. } => {}
                    NStatementKind::Store { destination, .. } => {
                        if self.place_source(destination) == Some(local) {
                            // Whole-local assignments update its value binding.
                            // They need physical storage only when another use
                            // requires an address, including across loop iterations.
                            let assigns_local = statement.source.is_none()
                                && destination.path.is_empty()
                                && matches!(destination.base, NPlaceBase::Root(root)
                                    if matches!(self.normalized.roots[root.index()].kind,
                                        NRootKind::LocalSlot { .. }));
                            demand.written_by_place |= !assigns_local;
                        }
                    }
                }
            }
        }
        for backing in &self.layout_plan.use_backings {
            let source = match backing.source {
                NLayoutBackingSource::Value { value, .. } => self.value_local(value),
                NLayoutBackingSource::Root { root, .. } => self.root_local(root),
            };
            if source == Some(local) && self.value_local(backing.value) != Some(local) {
                demand.nonself_backing_place = true;
            }
        }
        demand
    }

    fn mark_expr_root_demand(
        &self,
        db: &'db dyn MirDb,
        local: SLocalId,
        expr: &NExpr<'db>,
        demand: &mut RuntimeRootDemand,
    ) {
        match expr {
            NExpr::Load { place, .. } => {
                if self.place_source(place) == Some(local) {
                    demand.read_by_place = true;
                }
            }
            NExpr::Borrow { place, kind, .. } => {
                if self.place_source(place) == Some(local) {
                    demand.borrowed_or_addr_taken = true;
                    demand.mut_borrowed_or_addr_taken =
                        matches!(kind, hir::analysis::ty::ty_def::BorrowKind::Mut);
                }
            }
            NExpr::MakeView { place, .. } => {
                if self.place_source(place) == Some(local) {
                    // Read-only views may carry an immutable value directly.
                    // Other writes, borrows, or address consumers still demand storage.
                    demand.read_by_place = true;
                }
            }
            NExpr::Call {
                callee,
                args,
                effect_args,
                ..
            } => {
                let callee = SemanticInstance::new(db, callee.key);
                // A view of the local, or the local itself when it is a view,
                // for a parameter that needs its address passes the local's
                // own storage, so the callee does not copy it on every call.
                demand.passed_by_place |= args.iter().enumerate().any(|(index, arg)| {
                    (self.operand_local(*arg) == Some(local)
                        || matches!(
                            self.normalized.defining_expr(arg.value),
                            Some((_, NExpr::MakeView { place, .. }))
                                if self.place_source(place) == Some(local)
                        ))
                        && params_needing_place(db, callee)
                            .get(index)
                            .copied()
                            .unwrap_or(false)
                });
                for arg in effect_args {
                    // A provider the callee takes by value is only read.
                    if self.place_source(&arg.place) == Some(local)
                        && runtime_effect_binding_plan_for_binding_idx(db, callee, arg.binding_idx)
                            .is_none_or(|plan| plan.class.is_transport())
                    {
                        demand.passed_by_place = true;
                        demand.mut_borrowed_or_addr_taken |= arg.required_mut;
                    }
                }
            }
            NExpr::ProjectValue { value, path } => {
                // An element at a dynamic index is read from storage. The
                // local's own storage serves every such read, where each would
                // otherwise copy the whole value into an object of its own.
                if self.operand_local(*value) == Some(local)
                    && path.0.iter().any(|projection| {
                        matches!(projection, NDataProjection::Index(NIndex::Value(_)))
                    })
                {
                    demand.read_by_place = true;
                }
            }
            NExpr::Forward { .. }
            | NExpr::StructuralRepack { .. }
            | NExpr::CodeRegionRef { .. }
            | NExpr::Const(_)
            | NExpr::Unary { .. }
            | NExpr::Binary { .. }
            | NExpr::PointerCast { .. }
            | NExpr::ScalarCast { .. }
            | NExpr::ArrayRepeat { .. }
            | NExpr::AggregateMake { .. }
            | NExpr::EnumMake { .. }
            | NExpr::GetEnumTag { .. }
            | NExpr::IsEnumVariant { .. }
            | NExpr::CodeRegionOffset { .. }
            | NExpr::CodeRegionLen { .. }
            | NExpr::ConstructType { .. }
            | NExpr::ItemQuote { .. } => {}
        }
    }

    fn place_source(&self, place: &NPlace<'db>) -> Option<SLocalId> {
        match place.base {
            NPlaceBase::Root(root) => self.root_local(root),
            NPlaceBase::CapabilityTarget { carrier } => self.value_local(carrier),
            // Accessing a pointee does not take the address of the pointer
            // value. Its own binding needs storage only for uses of a Root
            // place, such as borrowing or replacing that binding.
            NPlaceBase::Deref { .. } => None,
        }
    }
}

/// Which aggregate view parameters of `instance` need their argument's
/// address: the body borrows the parameter, reads it at a dynamic index, or
/// passes it by place, including to a view parameter that needs one. A caller
/// roots a value it views for such a parameter, so its calls share one copy
/// instead of each copying the argument into the callee's own storage. A
/// scalar view is always passed by value, so rooting its argument saves
/// nothing.
#[salsa::tracked(cycle_initial = params_needing_place_cycle_initial)]
pub(crate) fn params_needing_place<'db>(
    db: &'db dyn MirDb,
    instance: SemanticInstance<'db>,
) -> Vec<bool> {
    let Ok(body) = RuntimeSemanticBody::admitted(db, instance) else {
        return Vec::new();
    };
    let typed_body = instance.key(db).typed_body(db);
    let env = RuntimeTypeEnv::for_semantic(db, instance);
    typed_body
        .input_bindings()
        .iter()
        .map(|&binding| {
            matches!(
                binding,
                LocalBinding::Param {
                    mode: FuncParamMode::View,
                    ..
                }
            ) && stored_class_for_ty_in_env(db, env, instance.binding_ty(db, binding))
                .aggregate_layout()
                .is_some()
                && body
                    .source
                    .entry_locals
                    .iter()
                    .copied()
                    .find(|local| {
                        body.source.local(*local).and_then(|local| local.source) == Some(binding)
                    })
                    .is_some_and(|local| {
                        let demand = body.root_demand(db, local);
                        demand.needs_runtime_root()
                            && !(demand.permits_unrooted_value_projection_reads()
                                && local_read_places_extractable_from_value(&body, local))
                    })
        })
        .collect()
}

fn params_needing_place_cycle_initial<'db>(
    _: &'db dyn MirDb,
    _: salsa::Id,
    _: SemanticInstance<'db>,
) -> Vec<bool> {
    Vec::new()
}
