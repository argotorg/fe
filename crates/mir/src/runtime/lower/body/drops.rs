//! Runtime destruction. Each `Drop` of a semantic body destroys the parts
//! drop elaboration found initialized there, each guarded by the flags of
//! the paths only some executions move. A part whose type implements `Drop`
//! is passed to its `drop`; any other part destroys its components: an
//! enum's are those of the variant it holds. EVM memory is never reclaimed,
//! so there a part whose destruction has no effect is skipped, with the flags
//! only it consults.
use std::mem;

use common::compilation::Target;
use cranelift_entity::EntityRef;
use hir::{
    analysis::{
        semantic::{
            DropFlagPoint, DropPart, DropStep, FieldIndex, SemanticInstance, VariantIndex,
            core_method_callee_key,
            normalized::{
                NDataProjection, NDropTarget, NIndex, NPlace, NPlaceBase, NRootKind, NStatementId,
                NStatementKind, NValueDefinition,
            },
            runtime_drop_elaboration,
        },
        ty::{
            adt_def::AdtRef,
            drop_glue::{adt_drop_impl, implements_drop, ty_has_drop_glue},
            normalize::normalize_ty,
            trait_resolution::PredicateListId,
            ty_check::BodyOwner,
            ty_def::TyId,
        },
    },
    hir_def::{BinOp, CompBinOp},
    projection::IndexSource,
};
use rustc_hash::FxHashMap;

use super::RmirEmitter;
use crate::{
    db::MirDb,
    instance::{RuntimeInstance, runtime::runtime_body_with_lane_holds},
    runtime::{
        ConstScalar, IntrinsicArithBinOp, PlaceElem, PlaceRoot, RBlock, RBlockId, RExpr, RLocalId,
        RStmt, RTerminator, RefKind, RuntimeBody, RuntimeBuiltin, RuntimeCarrier, RuntimeClass,
        RuntimeLocalRoot, RuntimePlace, ScalarClass, ScalarRepr, ScalarRole, VariantId,
        lower::type_info::runtime_zero_sized_ty,
        package::runtime_instance_for_semantic,
        place::{project_field_class, project_index_class, project_variant_field_class},
    },
};

/// What a drop reads its parts from.
#[derive(Clone)]
pub(super) enum DropSource<'db> {
    /// An owned value no place holds (or an erased zero-sized value).
    Value(RLocalId),
    Place(NPlace<'db>),
    RuntimePlace {
        place: RuntimePlace<'db>,
        ty: TyId<'db>,
    },
}

#[derive(Clone, Copy)]
enum DropPathStep {
    Field(FieldIndex),
    VariantField {
        variant: VariantIndex,
        field: FieldIndex,
    },
    ConstIndex(usize),
    DynamicIndex(RLocalId),
}

impl<'db> RmirEmitter<'db> {
    fn semantic_instance(&self) -> SemanticInstance<'db> {
        self.semantic_body.owner()
    }

    /// Allocates the flags this body's drops consult on its target, set to
    /// their entry values, and indexes where each changes.
    pub(super) fn prepare_drop_flags(&mut self) {
        let semantic = self.semantic_instance();
        let Some(elaboration) = runtime_drop_elaboration(self.db, semantic) else {
            return;
        };
        let mut used = vec![false; elaboration.flags.len()];
        let mut placeholders = Vec::new();
        let drops: Vec<_> = self
            .semantic_body
            .normalized
            .blocks
            .iter()
            .flat_map(|block| &block.statements)
            .filter_map(|statement| match &statement.kind {
                NStatementKind::Drop { target } => Some((statement.id, target.clone())),
                _ => None,
            })
            .collect();
        for (statement, target) in &drops {
            let ty = self.drop_target_ty(target);
            for part in elaboration.parts(*statement) {
                if self.needs_drop(self.part_ty(ty, &part.path)) {
                    for &flag in &part.flags {
                        used[flag as usize] = true;
                    }
                    if !part.flags.is_empty()
                        && let NDropTarget::Place(place) = target
                        && let NPlaceBase::Root(root) = place.base
                        && let Some(local) = self.semantic_body.root_local(root)
                        && !self.semantic_body.source.entry_locals.contains(&local)
                    {
                        placeholders.push(self.runtime_value(local));
                    }
                }
            }
        }
        let entry = RBlockId::from_u32(self.semantic_body.normalized.entry.as_u32());
        // A part only some executions initialize is read under its flags,
        // perhaps on a path that never assigned its root. A root kept as a
        // value needs a definition on every path: this one, never read. A
        // parameter's argument already is one.
        placeholders.sort_unstable();
        placeholders.dedup();
        for local in placeholders {
            if matches!(self.locals[local.index()].root, RuntimeLocalRoot::None)
                && let Some(class) = self.value_class(local).cloned()
            {
                self.push_stmt(
                    entry,
                    RStmt::Assign {
                        dst: local,
                        expr: RExpr::Placeholder { class },
                    },
                );
            }
        }
        self.drop_flags = elaboration
            .flags
            .iter()
            .zip(&used)
            .map(|(&initialized, &used)| {
                used.then(|| {
                    let flag = self.alloc_bool_temp();
                    self.assign_bool(entry, flag, initialized);
                    flag
                })
            })
            .collect();
        let mut updates: FxHashMap<DropFlagPoint, Vec<(u32, bool)>> = FxHashMap::default();
        for update in &elaboration.flag_updates {
            if used[update.flag as usize] {
                updates
                    .entry(update.at)
                    .or_default()
                    .push((update.flag, update.initialized));
            }
        }
        self.drop_flag_updates = updates;
    }

    /// Sets the flags whose paths are moved or initialized at `at`.
    pub(super) fn update_drop_flags(&mut self, bb: RBlockId, at: DropFlagPoint) {
        for (flag, initialized) in self.drop_flag_updates.get(&at).cloned().unwrap_or_default() {
            let flag = self.drop_flags[flag as usize].expect("an updated flag is allocated");
            self.assign_bool(bb, flag, initialized);
        }
    }

    /// Destroys what the drop `statement` finds initialized; lowering goes
    /// on in the block it returns.
    pub(super) fn lower_drop(
        &mut self,
        bb: RBlockId,
        statement: NStatementId,
        target: &NDropTarget<'db>,
    ) -> RBlockId {
        let Some(elaboration) = runtime_drop_elaboration(self.db, self.semantic_instance()) else {
            return bb;
        };
        let ty = self.drop_target_ty(target);
        // A drop's own `self` is destroyed field by field, never passed back
        // to the `drop` running. Whether its fields need destroying decides,
        // not whether its type does, which is what this `drop` is lowered to
        // find out on EVM.
        let field_wise = self.drops_own_self(target);
        let parts: Vec<_> = elaboration
            .parts(statement)
            .iter()
            .filter_map(|part| {
                let part_ty = self.part_ty(ty, &part.path);
                ((field_wise && part.path.is_empty()) || self.needs_drop(part_ty))
                    .then(|| (part.clone(), part_ty))
            })
            .collect();
        if parts.is_empty() {
            return bb;
        }
        let source = match target {
            NDropTarget::Value(value) => DropSource::Value(self.read_normalized_value(bb, *value)),
            NDropTarget::Place(place) => DropSource::Place(place.clone()),
        };
        let mut bb = bb;
        for (part, part_ty) in parts {
            bb = self.lower_drop_part(bb, &source, &part, part_ty, field_wise);
        }
        bb
    }

    fn lower_drop_part(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        part: &DropPart,
        ty: TyId<'db>,
        field_wise: bool,
    ) -> RBlockId {
        let path: Vec<_> = part
            .path
            .iter()
            .copied()
            .map(DropPathStep::from_step)
            .collect();
        let guarded = !part.flags.is_empty()
            || path
                .iter()
                .any(|step| matches!(step, DropPathStep::VariantField { .. }));
        if !guarded {
            return self.destroy(bb, source, path, ty, field_wise && part.path.is_empty());
        }
        let join = self.new_block();
        let mut current = bb;
        for &flag in &part.flags {
            let flag = self.drop_flags[flag as usize].expect("a consulted flag is allocated");
            current = self.branch_into(current, flag, join);
        }
        for (index, step) in path.iter().enumerate() {
            if let DropPathStep::VariantField { variant, .. } = step {
                let is_variant = self.is_variant(current, source, &path[..index], *variant);
                current = self.branch_into(current, is_variant, join);
            }
        }
        let current = self.destroy(current, source, path, ty, false);
        self.terminate(current, RTerminator::Goto(join));
        join
    }

    /// Destroys the value of type `ty` at `path` of `source`.
    fn destroy(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        mut path: Vec<DropPathStep>,
        ty: TyId<'db>,
        field_wise: bool,
    ) -> RBlockId {
        if ty.is_uninhabited_in(self.db, self.env.scope, self.env.assumptions) {
            return bb;
        }
        if !field_wise && !self.needs_drop(ty) {
            return bb;
        }
        if !field_wise && has_drop_impl(self.db, ty) {
            let value = self.read_part(bb, source, &path, ty);
            let drop = self.resolve_core_method(&["ops", "Drop"], "drop", vec![ty], ty);
            self.call_generated(bb, drop, &[value]);
            return bb;
        }
        let mut bb = bb;
        if let Some(adt) = ty.adt_def(self.db)
            && matches!(adt.adt_ref(self.db), AdtRef::Enum(_))
        {
            // Destroy the fields of the variant the value holds.
            let join = self.new_block();
            for variant in 0..adt.fields(self.db).len() as u16 {
                if ty.is_enum_variant_uninhabited_in(
                    self.db,
                    usize::from(variant),
                    self.env.scope,
                    self.env.assumptions,
                ) {
                    continue;
                }
                let variant = VariantIndex(variant);
                let fields = self
                    .semantic_instance()
                    .normalized_enum_variant_field_tys(self.db, ty, variant);
                if !fields.iter().any(|&field| self.needs_drop(field)) {
                    continue;
                }
                let is_variant = self.is_variant(bb, source, &path, variant);
                let case = self.new_block();
                let next = self.new_block();
                self.terminate(
                    bb,
                    RTerminator::Branch {
                        cond: is_variant,
                        then_bb: case,
                        else_bb: next,
                    },
                );
                let mut case_bb = case;
                for (field, &field_ty) in fields.iter().enumerate() {
                    path.push(DropPathStep::VariantField {
                        variant,
                        field: FieldIndex(field as u16),
                    });
                    case_bb = self.destroy(case_bb, source, path.clone(), field_ty, false);
                    path.pop();
                }
                self.terminate(case_bb, RTerminator::Goto(join));
                bb = next;
            }
            self.terminate(bb, RTerminator::Goto(join));
            return join;
        }
        if ty.is_array(self.db)
            && let Some(len) = ty.array_len(self.db)
        {
            if len == 0 {
                return bb;
            }
            let elem_ty = self
                .semantic_instance()
                .normalized_ty(self.db, ty.generic_args(self.db)[0]);
            if !self.needs_drop(elem_ty) {
                return bb;
            }
            if len == 1 {
                path.push(DropPathStep::ConstIndex(0));
                return self.destroy(bb, source, path, elem_ty, false);
            }
            return self.destroy_array_loop(bb, source, &path, ty, elem_ty, len);
        }
        for (projection, component_ty) in self.drop_components(ty) {
            path.push(projection);
            bb = self.destroy(bb, source, path.clone(), component_ty, false);
            path.pop();
        }
        bb
    }

    /// Destroys `[elem_ty; len]` (`len >= 2`) via a runtime loop (`while idx < len`),
    /// hoisting any non-memory `AggregateValue` array materialization out of the loop.
    fn destroy_array_loop(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        path: &[DropPathStep],
        array_ty: TyId<'db>,
        elem_ty: TyId<'db>,
        len: usize,
    ) -> RBlockId {
        let loop_source = self.hoist_array_source(bb, source, path, array_ty);
        let usize_ty = TyId::usize(self.db);
        let usize_class = RuntimeClass::Scalar(self.memory_int_class());
        let idx = self.alloc_runtime_temp(usize_ty, RuntimeCarrier::Value(usize_class.clone()));
        let zero = self.alloc_memory_int_const(bb, 0);
        self.push_stmt(
            bb,
            RStmt::Assign {
                dst: idx,
                expr: RExpr::Use(zero),
            },
        );
        let len_val = self.alloc_memory_int_const(bb, len);
        let one = self.alloc_memory_int_const(bb, 1);

        let header = self.new_block();
        let body = self.new_block();
        let exit = self.new_block();
        self.terminate(bb, RTerminator::Goto(header));

        let cond = self.alloc_bool_temp();
        self.push_stmt(
            header,
            RStmt::Assign {
                dst: cond,
                expr: RExpr::Binary {
                    op: BinOp::Comp(CompBinOp::Lt),
                    lhs: idx,
                    rhs: len_val,
                },
            },
        );
        self.terminate(
            header,
            RTerminator::Branch {
                cond,
                then_bb: body,
                else_bb: exit,
            },
        );

        let loop_path = vec![DropPathStep::DynamicIndex(idx)];
        let after_elem = self.destroy(body, &loop_source, loop_path, elem_ty, false);
        let next_idx = self.alloc_runtime_temp(usize_ty, RuntimeCarrier::Value(usize_class));
        self.push_stmt(
            after_elem,
            RStmt::Assign {
                dst: next_idx,
                expr: RExpr::Builtin(RuntimeBuiltin::IntrinsicArith {
                    op: IntrinsicArithBinOp::Add,
                    checked: false,
                    lhs: idx,
                    rhs: one,
                    class: self.memory_int_class(),
                }),
            },
        );
        self.push_stmt(
            after_elem,
            RStmt::Assign {
                dst: idx,
                expr: RExpr::Use(next_idx),
            },
        );
        self.terminate(after_elem, RTerminator::Goto(header));
        exit
    }

    fn hoist_array_source(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        path: &[DropPathStep],
        array_ty: TyId<'db>,
    ) -> DropSource<'db> {
        if self.is_zero_sized(array_ty) {
            return DropSource::Value(self.erased_part(array_ty));
        }
        match source {
            DropSource::RuntimePlace { place, .. } => DropSource::RuntimePlace {
                place: self.extend_runtime_place(place.clone(), path),
                ty: array_ty,
            },
            DropSource::Place(place) => {
                let npath: Vec<_> = path
                    .iter()
                    .map(|step| {
                        step.as_data_projection()
                            .expect("DropSource::Place never has a dynamic index")
                    })
                    .collect();
                let part = place_part(place, &npath, array_ty);
                let class = self
                    .with_current_body_cx(|cx| cx.env.normalized_place_class(cx.carriers, &part))
                    .expect("non-zero-sized array place must have a runtime class");
                match self.resolve_place_or_read_outside_memory(bb, &part, array_ty, &class) {
                    Ok(place) => DropSource::RuntimePlace {
                        place,
                        ty: array_ty,
                    },
                    Err(tmp) => self.hoist_array_value(bb, tmp, array_ty),
                }
            }
            DropSource::Value(value) => {
                if path.is_empty() {
                    return self.hoist_array_value(bb, *value, array_ty);
                }
                if !matches!(
                    self.value_class(*value),
                    Some(RuntimeClass::Ref {
                        kind: RefKind::Const,
                        ..
                    })
                ) && let Some(place) = self.runtime_place_from_addr_value(*value)
                {
                    return DropSource::RuntimePlace {
                        place: self.extend_runtime_place(place, path),
                        ty: array_ty,
                    };
                }
                let arr_val = self.read_part(bb, source, path, array_ty);
                self.hoist_array_value(bb, arr_val, array_ty)
            }
        }
    }

    fn hoist_array_value(
        &mut self,
        bb: RBlockId,
        value: RLocalId,
        array_ty: TyId<'db>,
    ) -> DropSource<'db> {
        match self.value_class(value).cloned() {
            None => DropSource::Value(value),
            Some(RuntimeClass::AggregateValue { layout }) => {
                let obj = self.alloc_runtime_temp(
                    array_ty,
                    RuntimeCarrier::Value(RuntimeClass::object_ref(layout)),
                );
                self.push_stmt(
                    bb,
                    RStmt::Assign {
                        dst: obj,
                        expr: RExpr::MaterializeToObject { src: value },
                    },
                );
                DropSource::RuntimePlace {
                    place: RuntimePlace {
                        root: PlaceRoot::Ref(obj),
                        path: Box::default(),
                    },
                    ty: array_ty,
                }
            }
            Some(RuntimeClass::Ref {
                kind: RefKind::Const,
                pointee,
                ..
            }) => {
                let layout = pointee
                    .aggregate_layout()
                    .expect("const array reference must have an aggregate layout");
                let obj = self.alloc_runtime_temp(
                    array_ty,
                    RuntimeCarrier::Value(RuntimeClass::object_ref(layout)),
                );
                self.push_stmt(
                    bb,
                    RStmt::Assign {
                        dst: obj,
                        expr: RExpr::MaterializeToObject { src: value },
                    },
                );
                DropSource::RuntimePlace {
                    place: RuntimePlace {
                        root: PlaceRoot::Ref(obj),
                        path: Box::default(),
                    },
                    ty: array_ty,
                }
            }
            Some(_) => {
                let place = self
                    .runtime_place_from_addr_value(value)
                    .expect("addressable array value must yield a runtime place");
                DropSource::RuntimePlace {
                    place,
                    ty: array_ty,
                }
            }
        }
    }

    fn extend_runtime_place(
        &self,
        mut place: RuntimePlace<'db>,
        path: &[DropPathStep],
    ) -> RuntimePlace<'db> {
        let mut current = self.project_place_class(&place);
        let mut projected = place.path.into_vec();
        for step in path {
            match *step {
                DropPathStep::Field(field) => {
                    projected.push(PlaceElem::Field(field));
                    current = project_field_class(self.db, current, field);
                }
                DropPathStep::VariantField { variant, field } => {
                    let variant = VariantId {
                        enum_layout: current
                            .aggregate_layout()
                            .expect("variant-field drop projection must use an enum layout"),
                        index: variant.0,
                    };
                    projected.push(PlaceElem::VariantField { variant, field });
                    current = project_variant_field_class(self.db, current, variant, field);
                }
                DropPathStep::ConstIndex(index) => {
                    projected.push(PlaceElem::Index(IndexSource::Constant(index)));
                    current = project_index_class(self.db, current);
                }
                DropPathStep::DynamicIndex(index) => {
                    projected.push(PlaceElem::Index(IndexSource::Dynamic(index)));
                    current = project_index_class(self.db, current);
                }
            }
        }
        place.path = projected.into_boxed_slice();
        place
    }

    fn is_zero_sized(&self, ty: TyId<'db>) -> bool {
        self.with_current_body_cx(|cx| {
            runtime_zero_sized_ty(self.db, ty, cx.env.scope(), cx.env.assumptions())
        })
    }

    /// The fields of a struct, tuple or closure.
    fn drop_components(&self, ty: TyId<'db>) -> Vec<(DropPathStep, TyId<'db>)> {
        self.semantic_instance()
            .normalized_field_types(self.db, ty)
            .iter()
            .enumerate()
            .map(|(field, &ty)| (DropPathStep::Field(FieldIndex(field as u16)), ty))
            .collect()
    }

    /// Reads, by value, the part at `path` of `source`. A zero-sized part has
    /// no runtime class and is read as an erased value, as a call passes one.
    fn read_part(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        path: &[DropPathStep],
        ty: TyId<'db>,
    ) -> RLocalId {
        if self.is_zero_sized(ty) {
            return self.erased_part(ty);
        }
        match source {
            DropSource::Value(value) => {
                if path.is_empty() {
                    return *value;
                }
                let Some(class) = self.value_class(*value).cloned() else {
                    return self.erased_part(ty);
                };
                let npath: Vec<_> = path
                    .iter()
                    .map(|step| {
                        step.as_data_projection()
                            .expect("DropSource::Value never has a dynamic index")
                    })
                    .collect();
                let projected = project_class(self.db, class.clone(), &npath);
                let dst = self.alloc_runtime_temp(ty, RuntimeCarrier::Value(projected));
                assert!(
                    self.lower_value_extract_from_value(bb, dst, *value, class, &npath),
                    "a dropped value's parts can be extracted"
                );
                dst
            }
            DropSource::Place(place) => {
                let npath: Vec<_> = path
                    .iter()
                    .map(|step| {
                        step.as_data_projection()
                            .expect("DropSource::Place never has a dynamic index")
                    })
                    .collect();
                let part = place_part(place, &npath, ty);
                let Some(class) = self
                    .with_current_body_cx(|cx| cx.env.normalized_place_class(cx.carriers, &part))
                else {
                    return self.erased_part(ty);
                };
                let dst = self.alloc_runtime_temp(ty, RuntimeCarrier::Value(class.clone()));
                self.lower_semantic_place_read_into(bb, dst, &part, &class);
                dst
            }
            DropSource::RuntimePlace { place, .. } => {
                let extended = self.extend_runtime_place(place.clone(), path);
                let class = self.project_place_class(&extended);
                let dst = self.alloc_runtime_temp(ty, RuntimeCarrier::Value(class.clone()));
                self.lower_runtime_place_read_into(bb, dst, extended, &class);
                dst
            }
        }
    }

    /// A part with no runtime class, which only a zero-sized part lacks.
    fn erased_part(&mut self, ty: TyId<'db>) -> RLocalId {
        debug_assert!(
            self.with_current_body_cx(|cx| runtime_zero_sized_ty(
                self.db,
                ty,
                cx.env.scope(),
                cx.env.assumptions()
            )),
            "a part without a runtime class is zero-sized"
        );
        self.alloc_runtime_temp(ty, RuntimeCarrier::Erased)
    }

    /// Whether the enum at `path` of `source` holds `variant`. An enum in
    /// memory answers from its tag: reading the value would copy its payload.
    fn is_variant(
        &mut self,
        bb: RBlockId,
        source: &DropSource<'db>,
        path: &[DropPathStep],
        variant: VariantIndex,
    ) -> RLocalId {
        let ty = self.prefix_ty(source, path);
        let dst = self.alloc_bool_temp();
        let value = match source {
            DropSource::Value(_) => self.read_part(bb, source, path, ty),
            DropSource::Place(place) => {
                let npath: Vec<_> = path
                    .iter()
                    .map(|step| {
                        step.as_data_projection()
                            .expect("DropSource::Place never has a dynamic index")
                    })
                    .collect();
                let part = place_part(place, &npath, ty);
                let class = self
                    .with_current_body_cx(|cx| cx.env.normalized_place_class(cx.carriers, &part))
                    .expect("an enum has a runtime class");
                match self.resolve_place_or_read_outside_memory(bb, &part, ty, &class) {
                    Ok(place) => {
                        let enum_layout = class
                            .aggregate_layout()
                            .expect("an enum value has an aggregate layout");
                        self.lower_place_is_enum_variant(bb, dst, place, ty, enum_layout, variant);
                        return dst;
                    }
                    Err(value) => value,
                }
            }
            DropSource::RuntimePlace { place, .. } => {
                let extended = self.extend_runtime_place(place.clone(), path);
                let class = self.project_place_class(&extended);
                let enum_layout = class
                    .aggregate_layout()
                    .expect("an enum value has an aggregate layout");
                self.lower_place_is_enum_variant(bb, dst, extended, ty, enum_layout, variant);
                return dst;
            }
        };
        let enum_layout = self
            .value_class(value)
            .and_then(RuntimeClass::aggregate_layout)
            .expect("an enum value has an aggregate layout");
        self.push_stmt(
            bb,
            RStmt::Assign {
                dst,
                expr: RExpr::EnumIsVariant {
                    value,
                    variant: VariantId {
                        enum_layout,
                        index: variant.0,
                    },
                },
            },
        );
        dst
    }

    /// Continues in a new block where `cond` holds, else at `otherwise`.
    fn branch_into(&mut self, bb: RBlockId, cond: RLocalId, otherwise: RBlockId) -> RBlockId {
        let then_bb = self.new_block();
        self.terminate(
            bb,
            RTerminator::Branch {
                cond,
                then_bb,
                else_bb: otherwise,
            },
        );
        then_bb
    }

    fn terminate(&mut self, bb: RBlockId, terminator: RTerminator<'db>) {
        if !self.terminated_blocks[bb.index()] {
            self.blocks[bb.index()].terminator = terminator;
            self.terminator_origins[bb.index()] = self.current_origin;
            self.terminated_blocks[bb.index()] = true;
        }
    }

    pub(super) fn new_block(&mut self) -> RBlockId {
        let block = RBlockId::from_u32(self.blocks.len() as u32);
        self.blocks.push(RBlock {
            stmts: Vec::new(),
            terminator: RTerminator::Return(None),
            unroll_hint: None,
        });
        self.stmt_origins.push(Vec::new());
        self.terminator_origins.push(self.current_origin);
        self.terminated_blocks.push(false);
        block
    }

    pub(super) fn alloc_bool_temp(&mut self) -> RLocalId {
        self.alloc_runtime_temp(
            TyId::bool(self.db),
            RuntimeCarrier::Value(RuntimeClass::Scalar(ScalarClass {
                repr: ScalarRepr::Bool,
                role: ScalarRole::Plain,
            })),
        )
    }

    pub(super) fn assign_bool(&mut self, bb: RBlockId, dst: RLocalId, value: bool) {
        self.push_stmt(
            bb,
            RStmt::Assign {
                dst,
                expr: RExpr::ConstScalar(ConstScalar::Bool(value)),
            },
        );
    }

    fn drop_target_ty(&self, target: &NDropTarget<'db>) -> TyId<'db> {
        match target {
            NDropTarget::Value(value) => self.semantic_body.normalized.values[value.index()].ty,
            NDropTarget::Place(place) => place.ty,
        }
    }

    /// The type at `path` from a value of `ty`.
    fn part_ty(&self, ty: TyId<'db>, path: &[DropStep]) -> TyId<'db> {
        let semantic = self.semantic_instance();
        path.iter().fold(ty, |ty, step| match *step {
            DropStep::Field(field) => semantic.normalized_field_types(self.db, ty)[field as usize],
            DropStep::Variant { variant, field } => {
                semantic.normalized_enum_variant_field_tys(self.db, ty, VariantIndex(variant))
                    [field as usize]
            }
            DropStep::Index(_) => semantic.normalized_ty(self.db, ty.generic_args(self.db)[0]),
        })
    }

    fn prefix_ty(&self, source: &DropSource<'db>, path: &[DropPathStep]) -> TyId<'db> {
        let ty = match source {
            DropSource::Value(value) => self.locals[value.index()].semantic_ty,
            DropSource::Place(place) => place.ty,
            DropSource::RuntimePlace { ty, .. } => *ty,
        };
        let steps: Vec<_> = path.iter().map(|step| step.as_drop_step()).collect();
        self.part_ty(ty, &steps)
    }

    /// Whether `target` is the `self` of the `Drop::drop` being lowered.
    fn drops_own_self(&self, target: &NDropTarget<'db>) -> bool {
        let normalized = &self.semantic_body.normalized;
        let self_param = match target {
            NDropTarget::Value(value) => matches!(
                normalized.values[value.index()].definition,
                NValueDefinition::EntryParam { param: 0 }
            ),
            NDropTarget::Place(place) => {
                place.path.is_empty()
                    && matches!(
                        place.base,
                        NPlaceBase::Root(root)
                            if matches!(
                                normalized.roots[root.index()].kind,
                                NRootKind::ParamPlace {
                                    param: 0
                                }
                            )
                    )
            }
        };
        let BodyOwner::Func(func, _) = self.current_semantic_key().owner(self.db) else {
            return false;
        };
        self_param && implements_drop(self.db, func)
    }

    pub(super) fn needs_drop(&self, ty: TyId<'db>) -> bool {
        runtime_needs_drop(self.db, ty)
    }
}

/// The part of type `ty` at `path` of `place`.
fn place_part<'db>(place: &NPlace<'db>, path: &[NDataProjection], ty: TyId<'db>) -> NPlace<'db> {
    let mut part = place.clone();
    for projection in path {
        part.path.push(*projection);
    }
    part.ty = ty;
    part
}

fn has_drop_impl<'db>(db: &'db dyn MirDb, ty: TyId<'db>) -> bool {
    ty.adt_def(db)
        .is_some_and(|adt| adt_drop_impl(db, adt.adt_ref(db)).is_some())
}

impl DropPathStep {
    fn from_step(step: DropStep) -> Self {
        match step {
            DropStep::Field(field) => Self::Field(FieldIndex(field)),
            DropStep::Variant { variant, field } => Self::VariantField {
                variant: VariantIndex(variant),
                field: FieldIndex(field),
            },
            DropStep::Index(index) => Self::ConstIndex(index),
        }
    }

    fn as_data_projection(self) -> Option<NDataProjection> {
        match self {
            Self::Field(field) => Some(NDataProjection::Field(field)),
            Self::VariantField { variant, field } => {
                Some(NDataProjection::VariantField { variant, field })
            }
            Self::ConstIndex(index) => Some(NDataProjection::Index(NIndex::Const(index))),
            Self::DynamicIndex(_) => None,
        }
    }

    fn as_drop_step(self) -> DropStep {
        match self {
            Self::Field(FieldIndex(field)) => DropStep::Field(field),
            Self::VariantField {
                variant: VariantIndex(variant),
                field: FieldIndex(field),
            } => DropStep::Variant { variant, field },
            Self::ConstIndex(index) => DropStep::Index(index),
            Self::DynamicIndex(_) => DropStep::Index(0),
        }
    }
}

fn project_class<'db>(
    db: &'db dyn MirDb,
    class: RuntimeClass<'db>,
    path: &[NDataProjection],
) -> RuntimeClass<'db> {
    path.iter()
        .fold(class, |class, projection| match *projection {
            NDataProjection::Field(field) => project_field_class(db, class, field),
            NDataProjection::VariantField { variant, field } => {
                let enum_layout = class
                    .aggregate_layout()
                    .expect("a variant field lies in an enum's layout");
                project_variant_field_class(
                    db,
                    class,
                    VariantId {
                        enum_layout,
                        index: variant.0,
                    },
                    field,
                )
            }
            NDataProjection::Index(_) | NDataProjection::Entry(_) => project_index_class(db, class),
        })
}

fn runtime_needs_drop_cycle_initial<'db>(_: &'db dyn MirDb, _: salsa::Id, _: TyId<'db>) -> bool {
    false
}

/// Whether destroying a value of `ty` does anything on the compilation
/// target. On the native and WebAssembly targets,
/// every value with drop glue is destroyed. On EVM, a part is destroyed when
/// its `drop` has an effect there. As for effects, recursion adds nothing: a
/// type that holds itself, such as a list of boxed nodes, needs destroying
/// only if something it holds does.
#[salsa::tracked(returns(copy), cycle_initial = runtime_needs_drop_cycle_initial)]
pub(crate) fn runtime_needs_drop<'db>(db: &'db dyn MirDb, ty: TyId<'db>) -> bool {
    if !ty_has_drop_glue(db, ty) {
        return false;
    }
    if db.compilation_settings().target(db) != Target::Evm {
        return true;
    }
    if let Some(adt) = ty.adt_def(db)
        && adt_drop_impl(db, adt.adt_ref(db)).is_some()
    {
        let Some(scope) = ty.as_scope(db) else {
            return true;
        };
        let Ok(key) = core_method_callee_key(
            db,
            scope,
            PredicateListId::empty_list(db),
            &["ops", "Drop"],
            "drop",
            vec![ty],
        ) else {
            return true;
        };
        let semantic = SemanticInstance::new(db, key);
        return runtime_instance_has_effect(db, runtime_instance_for_semantic(db, semantic));
    }
    drop_glue_components(db, ty)
        .into_iter()
        .any(|component| runtime_needs_drop(db, component))
}

/// The components a value of a type without a `Drop` implementation
/// destroys: its fields, every variant's fields, or its elements. A field
/// typed by an associated type, such as `T::Out`, is the type it names.
fn drop_glue_components<'db>(db: &'db dyn MirDb, ty: TyId<'db>) -> Vec<TyId<'db>> {
    if let Some(adt) = ty.adt_def(db) {
        let args = ty.generic_args(db);
        return adt
            .fields(db)
            .iter()
            .flat_map(|variant| variant.iter_types(db))
            .map(|field| {
                normalize_ty(
                    db,
                    field.instantiate(db, args),
                    adt.scope(db),
                    PredicateListId::empty_list(db),
                )
            })
            .collect();
    }
    if ty.is_array(db) {
        return ty.generic_args(db)[..1].to_vec();
    }
    if let Some(closure) = ty.as_closure(db) {
        return closure.captures(db).clone();
    }
    ty.field_types(db)
}

fn runtime_instance_has_effect_cycle_initial<'db>(
    _: &'db dyn MirDb,
    _: salsa::Id,
    _: RuntimeInstance<'db>,
) -> bool {
    false
}

/// Whether running `instance` can be observed: it writes memory, calls
/// something observable or outside the program, checks something that can
/// revert, or ends other than by returning. Recursion adds no effect.
#[salsa::tracked(returns(copy), cycle_initial = runtime_instance_has_effect_cycle_initial)]
fn runtime_instance_has_effect<'db>(db: &'db dyn MirDb, instance: RuntimeInstance<'db>) -> bool {
    if instance.is_external_declaration(db) {
        return true;
    }
    let Ok(body) = runtime_body_with_lane_holds(db, instance) else {
        return true;
    };
    has_effect(db, body)
}

fn has_effect<'db>(db: &'db dyn MirDb, body: &RuntimeBody<'db>) -> bool {
    // A branch on a constant false, such as a `needs_drop` that is false,
    // takes its `else` side only; a true one takes both. A `needs_drop` that a
    // cycle decides starts false, and effects then only grow as answers turn
    // true, so the cycle settles even when a `drop`'s effect depends on
    // `needs_drop` of its own type.
    // A local assigned once holds a constant it is assigned or copies.
    let mut definitions: FxHashMap<RLocalId, Option<&RExpr<'db>>> = FxHashMap::default();
    for statement in body.blocks.iter().flat_map(|block| &block.stmts) {
        if let RStmt::Assign { dst, expr } = statement {
            definitions
                .entry(*dst)
                .and_modify(|definition| *definition = None)
                .or_insert(Some(expr));
        }
    }
    let constant = |mut local: RLocalId| {
        for _ in 0..definitions.len() {
            match definitions.get(&local).copied().flatten()? {
                RExpr::ConstScalar(ConstScalar::Bool(value)) => return Some(*value),
                RExpr::Use(source) => local = *source,
                _ => return None,
            }
        }
        None
    };
    let mut reached = vec![false; body.blocks.len()];
    let mut pending = vec![RBlockId::from_u32(0)];
    while let Some(block) = pending.pop() {
        if mem::replace(&mut reached[block.index()], true) {
            continue;
        }
        let block = &body.blocks[block.index()];
        if block_has_effect(db, block) {
            return true;
        }
        match block.terminator {
            RTerminator::Branch { cond, else_bb, .. } if constant(cond) == Some(false) => {
                pending.push(else_bb)
            }
            ref terminator => pending.extend(terminator.successors()),
        }
    }
    false
}

fn block_has_effect<'db>(db: &'db dyn MirDb, block: &RBlock<'db>) -> bool {
    !matches!(
        block.terminator,
        RTerminator::Return(_)
            | RTerminator::Goto(_)
            | RTerminator::Branch { .. }
            | RTerminator::SwitchScalar { .. }
            | RTerminator::MatchEnumTag { .. }
    ) || block.stmts.iter().any(|statement| match statement {
        RStmt::Assign { expr, .. } => match expr {
            RExpr::Call { callee, .. } => runtime_instance_has_effect(db, *callee),
            RExpr::Builtin(builtin) => builtin.has_effect(),
            RExpr::EnumAssertVariantRef { .. } => true,
            _ => false,
        },
        RStmt::End { .. } | RStmt::HoldLane { .. } | RStmt::ReleaseLane { .. } => false,
        RStmt::AssertIndexInBounds { .. }
        | RStmt::EnumAssertVariant { .. }
        | RStmt::Store { .. }
        | RStmt::CopyInto { .. }
        | RStmt::EnumSetTag { .. }
        | RStmt::EnumWriteVariant { .. } => true,
    })
}
