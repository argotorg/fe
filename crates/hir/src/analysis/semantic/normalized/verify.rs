use cranelift_entity::EntityRef;
use rustc_hash::FxHashSet;

use crate::analysis::{
    HirAnalysisDb,
    semantic::{
        BinaryOp, FieldIndex, Mutability, SConst, SemanticInstance, UnaryOp, VariantIndex,
        capability::semantics::contains_capability, int_ty_shape, lower::enum_tag_ty,
        normalized::*, sem_const_ty,
    },
    ty::{
        adt_def::AdtRef,
        provider::provider_semantics,
        ty_def::{BorrowKind, CapabilityKind, PrimTy, TyBase, TyData, TyId},
        ty_is_copy,
    },
};

use super::normalize::{structural_repack_mapping, structural_types_are_boundary_compatible};
use crate::diagnosable::is_c_scalar;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NormalizedBodyVerifyError {
    MissingEntry,
    InvalidStatementId(NStatementId),
    DuplicateStatementId(NStatementId),
    MissingValue(NValueId),
    MissingRoot(NRootId),
    InvalidRoot(NRootId),
    MissingBlock(NBlockId),
    DefinitionMismatch(NValueId),
    DefinitionCount {
        value: NValueId,
        count: usize,
    },
    DuplicateEntryParam(u32),
    UseBeforeDefinition {
        value: NValueId,
        block: NBlockId,
    },
    SuccessorArity {
        block: NBlockId,
        expected: usize,
        actual: usize,
    },
    SuccessorType {
        block: NBlockId,
        index: usize,
    },
    InvalidPlaceBase,
    InvalidProjection,
    PlaceType,
    InvalidIndexType(NValueId),
    OperandType,
    ForwardType {
        result: NValueId,
        source: NValueId,
    },
    LoadType,
    StoreType {
        value: NValueId,
        destination: NPlaceBase,
    },
    ImmutableMutation {
        place: NPlaceBase,
        capability: Option<CapabilityKind>,
    },
    BorrowType {
        result: NValueId,
        expected: BorrowKind,
        actual: Option<BorrowKind>,
        target_matches: bool,
    },
    ExpressionType,
    ArrayRepeatRequiresCopy,
    ScalarCapability,
    ScalarOperandCapability(NValueId),
    InvalidRepack,
}

pub fn verify_normalized_body<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
) -> Result<(), NormalizedBodyVerifyError> {
    if body.block(body.entry).is_none() {
        return Err(NormalizedBodyVerifyError::MissingEntry);
    }

    let count: usize = body.blocks.iter().map(|block| block.statements.len()).sum();
    let mut statements = FxHashSet::default();
    for statement in body.blocks.iter().flat_map(|block| &block.statements) {
        if statement.id.index() >= count {
            return Err(NormalizedBodyVerifyError::InvalidStatementId(statement.id));
        }
        if !statements.insert(statement.id) {
            return Err(NormalizedBodyVerifyError::DuplicateStatementId(
                statement.id,
            ));
        }
    }
    let mut definitions = vec![0usize; body.values.len()];
    let mut entry_params = FxHashSet::default();
    for (index, value) in body.values.iter().enumerate() {
        let id = NValueId::new(index);
        match value.definition {
            NValueDefinition::EntryParam { param } => {
                if !entry_params.insert(param) {
                    return Err(NormalizedBodyVerifyError::DuplicateEntryParam(param));
                }
                definitions[index] += 1;
            }
            NValueDefinition::BlockParam { block, index } => {
                let block = body
                    .block(block)
                    .ok_or(NormalizedBodyVerifyError::MissingBlock(block))?;
                if block.params.get(index as usize) != Some(&id) {
                    return Err(NormalizedBodyVerifyError::DefinitionMismatch(id));
                }
            }
            NValueDefinition::Statement { block, statement } => {
                let block = body
                    .block(block)
                    .ok_or(NormalizedBodyVerifyError::MissingBlock(block))?;
                if !matches!(
                    block.statements.get(statement as usize),
                    Some(NStatement { kind: NStatementKind::Define { result, .. }, .. }) if *result == id
                ) {
                    return Err(NormalizedBodyVerifyError::DefinitionMismatch(id));
                }
            }
        }
    }

    for (index, root) in body.roots.iter().enumerate() {
        let root_id = NRootId::new(index);
        if root.ty.has_invalid(db) {
            return Err(NormalizedBodyVerifyError::InvalidPlaceBase);
        }
        if let NRootKind::Temporary { value } = root.kind
            && body.value(value).is_none_or(|value| value.ty != root.ty)
        {
            return Err(NormalizedBodyVerifyError::InvalidRoot(root_id));
        }
        if let NRootKind::CapabilityRepresentation { carrier } = root.kind {
            let carrier_ty = body
                .value(carrier)
                .ok_or(NormalizedBodyVerifyError::MissingValue(carrier))?
                .ty;
            if carrier_ty != root.ty || carrier_ty.as_capability(db).is_none() {
                return Err(NormalizedBodyVerifyError::InvalidRoot(root_id));
            }
        }
    }

    for block in &body.blocks {
        for param in &block.params {
            *definitions
                .get_mut(param.index())
                .ok_or(NormalizedBodyVerifyError::MissingValue(*param))? += 1;
        }
        for statement in &block.statements {
            match &statement.kind {
                NStatementKind::Define { result, expr } => {
                    *definitions
                        .get_mut(result.index())
                        .ok_or(NormalizedBodyVerifyError::MissingValue(*result))? += 1;
                    verify_expr(db, body, *result, expr)?;
                }
                NStatementKind::Store { destination, value } => {
                    verify_place(db, body, destination)?;
                    let source_ty = operand_ty(body, *value)?;
                    if source_ty != destination.ty {
                        return Err(NormalizedBodyVerifyError::StoreType {
                            value: value.value,
                            destination: destination.base,
                        });
                    }
                    verify_mutation(db, body, destination, true)?;
                }
                NStatementKind::End { access }
                | NStatementKind::Drop {
                    target: NDropTarget::Value(access),
                } => {
                    if body.value(*access).is_none() {
                        return Err(NormalizedBodyVerifyError::MissingValue(*access));
                    }
                }
                // Destroying an immutable binding's value is no mutation.
                NStatementKind::Drop {
                    target: NDropTarget::Place(place),
                } => verify_place(db, body, place)?,
                NStatementKind::CheckIndex { index, array } => {
                    let indexed = NDataPath::new([NDataProjection::Index(*index)]);
                    project_path_ty(db, body.owner, &body.values, *array, &indexed)?;
                }
            }
        }
        verify_terminator(db, body, &block.terminator.kind)?;
    }

    for (index, count) in definitions.into_iter().enumerate() {
        if count != 1 {
            return Err(NormalizedBodyVerifyError::DefinitionCount {
                value: NValueId::new(index),
                count,
            });
        }
    }
    verify_value_dominance(body)
}

fn verify_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    result: NValueId,
    expr: &NExpr<'db>,
) -> Result<(), NormalizedBodyVerifyError> {
    let result_ty = body
        .value(result)
        .ok_or(NormalizedBodyVerifyError::MissingValue(result))?
        .ty;
    let mut operand_error = None;
    expr.for_each_value_operand(|operand| {
        if operand_error.is_none() && body.value(operand.value).is_none() {
            operand_error = Some(NormalizedBodyVerifyError::MissingValue(operand.value));
        }
    });
    if let Some(error) = operand_error {
        return Err(error);
    }
    let mut place_error = None;
    expr.for_each_place_operand(|place| {
        if place_error.is_none() {
            place_error = verify_place(db, body, place).err();
        }
    });
    if let Some(error) = place_error {
        return Err(error);
    }
    match expr {
        NExpr::Const(value)
            if has_capability(db, body, result_ty)?
                && !is_literal_allocation(db, result_ty, value) =>
        {
            return Err(NormalizedBodyVerifyError::ScalarCapability);
        }
        _ => {}
    }
    match expr {
        NExpr::Forward { src } if operand_ty(body, *src)? != result_ty => {
            Err(NormalizedBodyVerifyError::ForwardType {
                result,
                source: src.value,
            })
        }
        NExpr::ProjectValue { value, path } => {
            let projected = project_path_ty(
                db,
                body.owner,
                &body.values,
                operand_ty(body, *value)?,
                &path.0,
            )?;
            (projected == result_ty)
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::OperandType)
        }
        NExpr::Load { place, .. } => {
            if place.ty != result_ty {
                return Err(NormalizedBodyVerifyError::LoadType);
            }
            Ok(())
        }
        NExpr::Borrow { place, kind, .. } => {
            let result_borrow = result_ty.as_borrow(db);
            if result_borrow
                .is_none_or(|(result_kind, target)| result_kind != *kind || target != place.ty)
            {
                return Err(NormalizedBodyVerifyError::BorrowType {
                    result,
                    expected: *kind,
                    actual: result_borrow.map(|(kind, _)| kind),
                    target_matches: result_borrow.is_some_and(|(_, target)| target == place.ty),
                });
            }
            if matches!(kind, BorrowKind::Mut) {
                verify_mutation(db, body, place, false)?;
            }
            Ok(())
        }
        NExpr::MakeView {
            place,
            access: ViewAccess::Read,
        } => (result_ty.as_view(db) == Some(place.ty))
            .then_some(())
            .ok_or(NormalizedBodyVerifyError::ExpressionType),
        NExpr::Unary { op, value } => {
            verify_scalar_ty(db, body, *value)?;
            verify_scalar_result(db, body, result_ty)?;
            let value_ty = operand_ty(body, *value)?;
            let valid = match op {
                UnaryOp::Neg(_) => {
                    value_ty == result_ty
                        && int_ty_shape(db, value_ty).is_some_and(|(_, signed)| signed)
                }
                UnaryOp::BitNot => value_ty == result_ty && value_ty.is_integral(db),
                UnaryOp::Not => value_ty.is_bool(db) && result_ty.is_bool(db),
            };
            valid
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::Binary { op, lhs, rhs } => {
            verify_scalar_ty(db, body, *lhs)?;
            verify_scalar_ty(db, body, *rhs)?;
            verify_scalar_result(db, body, result_ty)?;
            let lhs_ty = operand_ty(body, *lhs)?;
            let rhs_ty = operand_ty(body, *rhs)?;
            let valid = match op {
                BinaryOp::Comp(_) => {
                    lhs_ty == rhs_ty
                        && result_ty.is_bool(db)
                        && (lhs_ty.is_integral(db) || lhs_ty.is_bool(db) || lhs_ty.is_string(db))
                }
                op => {
                    lhs_ty == rhs_ty
                        && lhs_ty == result_ty
                        && (lhs_ty.is_integral(db)
                            || lhs_ty.is_bool(db)
                                && matches!(
                                    op,
                                    BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor
                                ))
                }
            };
            valid
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::PointerCast { value, to } => {
            let from = operand_ty(body, *value)?;
            let valid = match (from.as_ptr(db), to.as_ptr(db)) {
                (Some((_, from_space)), Some((_, to_space))) => from_space == to_space,
                (Some(_), None) => to.is_integral(db),
                (None, Some(_)) => from.is_integral(db),
                (None, None) => false,
            };
            (valid && *to == result_ty)
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::ScalarCast { value, to } => {
            verify_scalar_ty(db, body, *value)?;
            if *to != result_ty {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            verify_scalar_result(db, body, result_ty)
        }
        NExpr::Const(value) => {
            let value_ty = match value {
                SConst::Value(value) => sem_const_ty(db, value.value()),
                SConst::Description(value) | SConst::Evidence(value) | SConst::Invalid(value) => {
                    sem_const_ty(db, *value)
                }
                SConst::Ref(value) => value.ty(db),
            };
            let value_ty = body.owner.normalized_ty(db, value_ty);
            if matches!(value_ty.as_capability(db), Some((CapabilityKind::Mut, _)))
                || matches!(result_ty.as_capability(db), Some((CapabilityKind::Mut, _)))
            {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            let value_ty = capability_target_ty(db, value_ty);
            let result_ty = capability_target_ty(db, result_ty);
            let direct_quote_type_hole = result_ty.is_type_val(db)
                == Some(crate::analysis::ty::ty_def::Kind::Star)
                && value_ty.is_type_val(db).is_some()
                && is_direct_quote_type_hole_value(db, body, result);
            (direct_quote_type_hole || type_is_boundary_compatible(db, body, value_ty, result_ty))
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::GetEnumTag { value } => {
            let enum_ty = capability_target_ty(db, operand_ty(body, *value)?);
            if enum_ty.as_enum(db).is_none() {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            let expected = enum_tag_ty(db, enum_ty);
            (result_ty == expected)
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::IsEnumVariant { value, variant } => {
            let enum_ty = capability_target_ty(db, operand_ty(body, *value)?);
            let adt = enum_ty
                .adt_def(db)
                .filter(|adt| matches!(adt.adt_ref(db), AdtRef::Enum(_)))
                .ok_or(NormalizedBodyVerifyError::ExpressionType)?;
            (result_ty.is_bool(db) && (variant.0 as usize) < adt.fields(db).len())
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::CodeRegionOffset { .. } | NExpr::CodeRegionLen { .. } => (result_ty
            == TyId::u256(db))
        .then_some(())
        .ok_or(NormalizedBodyVerifyError::ExpressionType),
        NExpr::Call {
            callee,
            args,
            effect_args,
            ..
        } => {
            let callee = SemanticInstance::new(db, callee.key);
            let typed_body = callee.key(db).typed_body(db);
            let param_tys: Vec<_> = typed_body
                .input_bindings()
                .iter()
                .map(|&binding| callee.normalized_binding_ty(db, binding))
                .collect();
            // A variadic call passes C scalars after its parameters.
            let Some(extras) = args
                .get(param_tys.len()..)
                .filter(|extras| extras.is_empty() || callee.key(db).owner(db).is_variadic(db))
            else {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            };
            for (arg, expected) in args.iter().zip(param_tys) {
                let actual = operand_ty(body, *arg)?;
                if !expected.has_invalid(db) && !call_arg_type_is_compatible(db, actual, expected) {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                }
            }
            for arg in extras {
                if !is_c_scalar(db, operand_ty(body, *arg)?) {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                }
            }
            let requirements = callee.call_effect_requirements(db);
            // The callee takes its effects in the order its body numbers them.
            if !effect_args.is_sorted_by(|a, b| a.binding_idx < b.binding_idx) {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            for arg in effect_args {
                let Some(requirement) = requirements
                    .iter()
                    .find(|requirement| requirement.binding_idx == arg.binding_idx)
                else {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                };
                if requirement.is_mut != arg.required_mut
                    || arg.provider_target_ty.is_some_and(|ty| ty.has_invalid(db))
                {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                }
                let arg_ty = arg.place.ty;
                let semantics = provider_semantics(db, arg_ty);
                if let Some(target_ty) = arg.provider_target_ty
                    && !structural_types_are_boundary_compatible(
                        db,
                        body.owner,
                        semantics.target_ty.unwrap_or(arg_ty),
                        target_ty,
                    )
                {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                }
                if arg.required_mut {
                    verify_mutation(db, body, &arg.place, false)?;
                }
            }
            if effect_args.len() != requirements.len()
                && typed_body.smir_lowering_issues(db).is_empty()
            {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            let expected = callee.normalized_result_ty(db);
            let compatible = expected.has_invalid(db)
                || structural_types_are_boundary_compatible(db, body.owner, result_ty, expected)
                || expected.is_never(db);
            compatible
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::ExpressionType)
        }
        NExpr::CodeRegionRef { .. } if has_capability(db, body, result_ty)? => {
            Err(NormalizedBodyVerifyError::ScalarCapability)
        }
        NExpr::StructuralRepack { value, mapping } => {
            verify_repack(db, body, operand_ty(body, *value)?, result_ty, mapping)
        }
        NExpr::ArrayRepeat { ty, value } => {
            let (_, args) = ty.decompose_ty_app(db);
            let element = operand_ty(body, *value)?;
            if *ty != result_ty || !ty.is_array(db) || args.first().copied() != Some(element) {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            if !ty_is_copy(
                db,
                body.template_owner.scope(),
                element,
                body.owner.assumptions(db),
            ) {
                return Err(NormalizedBodyVerifyError::ArrayRepeatRequiresCopy);
            }
            Ok(())
        }
        NExpr::AggregateMake { ty, fields } => {
            let field_tys = fields
                .iter()
                .map(|field| operand_ty(body, *field))
                .collect::<Result<Vec<_>, _>>()?;
            let fields_match = if ty.is_array(db) {
                let element = ty
                    .decompose_ty_app(db)
                    .1
                    .first()
                    .copied()
                    .map(|element| body.owner.normalized_ty(db, element));
                ty.array_len(db) == Some(fields.len())
                    && element.is_some_and(|element| {
                        field_tys.iter().all(|field_ty| *field_ty == element)
                    })
            } else if ty.is_product(db) {
                body.owner.normalized_field_types(db, *ty).as_slice() == field_tys
            } else {
                false
            };
            if *ty != result_ty || !fields_match {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            Ok(())
        }
        NExpr::EnumMake {
            enum_ty,
            variant,
            fields,
        } => {
            let adt = enum_ty
                .adt_def(db)
                .filter(|adt| matches!(adt.adt_ref(db), AdtRef::Enum(_)))
                .ok_or(NormalizedBodyVerifyError::ExpressionType)?;
            let Some(expected) = adt.fields(db).get(variant.0 as usize) else {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            };
            if *enum_ty != result_ty || expected.num_types() != fields.len() {
                return Err(NormalizedBodyVerifyError::ExpressionType);
            }
            for (index, field) in fields.iter().enumerate() {
                if operand_ty(body, *field)?
                    != body
                        .owner
                        .normalized_enum_variant_field_tys(db, *enum_ty, *variant)[index]
                {
                    return Err(NormalizedBodyVerifyError::ExpressionType);
                }
            }
            Ok(())
        }
        NExpr::Forward { .. }
        | NExpr::CodeRegionRef { .. }
        | NExpr::ConstructType { .. }
        | NExpr::ItemQuote { .. } => Ok(()),
    }
}

fn verify_terminator<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    terminator: &NTerminatorKind<'db>,
) -> Result<(), NormalizedBodyVerifyError> {
    match terminator {
        NTerminatorKind::Goto(target) => verify_successor(body, target),
        NTerminatorKind::Branch {
            cond,
            then_target,
            else_target,
        } => {
            if !operand_ty(body, *cond)?.is_bool(db) {
                return Err(NormalizedBodyVerifyError::OperandType);
            }
            verify_successor(body, then_target)?;
            verify_successor(body, else_target)
        }
        NTerminatorKind::MatchEnum {
            value,
            enum_ty,
            cases,
            default,
        } => {
            let value_ty = operand_ty(body, *value)?;
            let match_ty = value_ty
                .as_capability(db)
                .map_or(value_ty, |(_, target)| target);
            let adt = enum_ty
                .adt_def(db)
                .filter(|adt| matches!(adt.adt_ref(db), AdtRef::Enum(_)))
                .ok_or(NormalizedBodyVerifyError::OperandType)?;
            if match_ty != *enum_ty {
                return Err(NormalizedBodyVerifyError::OperandType);
            }
            let mut variants = FxHashSet::default();
            for (variant, target) in cases {
                if !variants.insert(*variant) || variant.0 as usize >= adt.fields(db).len() {
                    return Err(NormalizedBodyVerifyError::OperandType);
                }
                verify_successor(body, target)?;
            }
            if let Some(target) = default {
                verify_successor(body, target)?;
            }
            Ok(())
        }
        NTerminatorKind::Return(Some(value)) | NTerminatorKind::Yield { value, .. } => {
            let actual = operand_ty(body, *value)?;
            let expected = body.owner.normalized_result_ty(db);
            let compatible = expected.has_invalid(db) || actual == expected;
            compatible
                .then_some(())
                .ok_or(NormalizedBodyVerifyError::OperandType)?;
            match terminator {
                NTerminatorKind::Yield { resume, .. } => verify_successor(body, resume),
                _ => Ok(()),
            }
        }
        // A projection's slide completes without a value.
        NTerminatorKind::Return(None) => {
            if body.template_owner.body(db).is_some() && !body.owner.is_projection(db) {
                let expected = body.owner.normalized_result_ty(db);
                (expected == TyId::unit(db) || expected.has_invalid(db))
                    .then_some(())
                    .ok_or(NormalizedBodyVerifyError::OperandType)?;
            }
            Ok(())
        }
        NTerminatorKind::Fail(_) | NTerminatorKind::Unreachable => Ok(()),
    }
}

fn capability_target_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
    ty.as_capability(db).map_or(ty, |(_, target)| target)
}

fn is_direct_quote_type_hole_value<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    target: NValueId,
) -> bool {
    let Some(hir_body) = body.template_owner.body(db) else {
        return false;
    };
    let mut used_in_type_hole = false;
    let mut used_elsewhere = false;

    for block in &body.blocks {
        for statement in &block.statements {
            match &statement.kind {
                NStatementKind::Define {
                    expr: NExpr::ItemQuote { expression, holes },
                    ..
                } => {
                    let hir_holes = match expression.data(db, hir_body) {
                        crate::hir_def::Partial::Present(crate::hir_def::Expr::ItemQuote {
                            holes,
                            ..
                        }) => Some(holes.as_slice()),
                        _ => None,
                    };
                    for (idx, op) in holes.iter().enumerate() {
                        if op.value == target {
                            if hir_holes.and_then(|h| h.get(idx)).is_some_and(|(_, exp)| {
                                matches!(exp, crate::core::meta::QuoteHoleExpect::Type)
                            }) {
                                used_in_type_hole = true;
                            } else {
                                used_elsewhere = true;
                            }
                        }
                    }
                }
                NStatementKind::Define { expr, .. } => {
                    expr.for_each_value_operand(|op| {
                        if op.value == target {
                            used_elsewhere = true;
                        }
                    });
                }
                NStatementKind::Store { value, .. } => {
                    if value.value == target {
                        used_elsewhere = true;
                    }
                }
                NStatementKind::End { access }
                | NStatementKind::Drop {
                    target: NDropTarget::Value(access),
                } => {
                    if *access == target {
                        used_elsewhere = true;
                    }
                }
                NStatementKind::Drop {
                    target: NDropTarget::Place(_),
                } => {}
                NStatementKind::CheckIndex { index, .. } => {
                    if *index == NIndex::Value(target) {
                        used_elsewhere = true;
                    }
                }
            }
        }
        match &block.terminator.kind {
            NTerminatorKind::Branch { cond, .. } => {
                if cond.value == target {
                    used_elsewhere = true;
                }
            }
            NTerminatorKind::MatchEnum { value, .. }
            | NTerminatorKind::Return(Some(value))
            | NTerminatorKind::Yield { value, .. } => {
                if value.value == target {
                    used_elsewhere = true;
                }
            }
            NTerminatorKind::Goto(_)
            | NTerminatorKind::Fail(_)
            | NTerminatorKind::Unreachable
            | NTerminatorKind::Return(None) => {}
        }
        for succ in block.terminator.kind.successors() {
            if succ.args.iter().any(|op| op.value == target) {
                used_elsewhere = true;
            }
        }
    }

    used_in_type_hole && !used_elsewhere
}

fn type_is_boundary_compatible<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    actual: TyId<'db>,
    expected: TyId<'db>,
) -> bool {
    if actual == expected {
        return true;
    }
    if expected.is_type_val(db) == Some(crate::analysis::ty::ty_def::Kind::Star)
        && actual.is_type_val(db).is_some()
        && crate::core::meta::owner_has_core_reflect_effect(db, body.template_owner)
    {
        return true;
    }
    if let Some((kind, actual)) = actual.as_capability(db)
        && expected.as_capability(db).is_none()
        && (kind == CapabilityKind::View
            || ty_is_copy(
                db,
                body.template_owner.scope(),
                actual,
                body.owner.assumptions(db),
            ))
    {
        return type_is_boundary_compatible(db, body, actual, expected);
    }
    match (actual.as_capability(db), expected.as_capability(db)) {
        (Some((actual_kind, actual)), Some((expected_kind, expected))) => {
            actual_kind == expected_kind
                && structural_types_are_boundary_compatible(db, body.owner, actual, expected)
        }
        (None, None) => structural_types_are_boundary_compatible(db, body.owner, actual, expected),
        (Some(_), None) | (None, Some(_)) => false,
    }
}

fn call_arg_type_is_compatible<'db>(
    db: &'db dyn HirAnalysisDb,
    actual: TyId<'db>,
    expected: TyId<'db>,
) -> bool {
    match (actual.as_capability(db), expected.as_capability(db)) {
        (Some((actual_kind, actual_target)), Some((expected_kind, expected_target))) => {
            actual_kind.rank() >= expected_kind.rank() && actual_target == expected_target
        }
        // A value representation can select or materialize backing at runtime.
        // Its type conversion must already be explicit in normalized IR.
        (None, Some((_, expected_target))) => actual == expected_target,
        (_, None) => actual == expected,
    }
}

fn verify_successor(
    body: &NormalizedBody<'_>,
    successor: &NSuccessor,
) -> Result<(), NormalizedBodyVerifyError> {
    let block = body
        .block(successor.block)
        .ok_or(NormalizedBodyVerifyError::MissingBlock(successor.block))?;
    if block.params.len() != successor.args.len() {
        return Err(NormalizedBodyVerifyError::SuccessorArity {
            block: successor.block,
            expected: block.params.len(),
            actual: successor.args.len(),
        });
    }
    for (index, (param, arg)) in block.params.iter().zip(successor.args.iter()).enumerate() {
        let param_ty = body
            .value(*param)
            .ok_or(NormalizedBodyVerifyError::MissingValue(*param))?
            .ty;
        let arg_ty = operand_ty(body, *arg)?;
        if param_ty != arg_ty {
            return Err(NormalizedBodyVerifyError::SuccessorType {
                block: successor.block,
                index,
            });
        }
    }
    Ok(())
}

fn verify_place<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    place: &NPlace<'db>,
) -> Result<(), NormalizedBodyVerifyError> {
    let base_ty = body
        .place_base_ty(db, place.base)
        .ok_or(NormalizedBodyVerifyError::InvalidPlaceBase)?;
    let projected = project_path_ty(db, body.owner, &body.values, base_ty, &place.path)?;
    (projected == place.ty)
        .then_some(())
        .ok_or(NormalizedBodyVerifyError::PlaceType)
}

pub(crate) fn project_path_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    values: &[NValue<'db>],
    ty: TyId<'db>,
    path: &NDataPath,
) -> Result<TyId<'db>, NormalizedBodyVerifyError> {
    project_path_ty_indexing(db, instance, values, ty, path, |_, _| {})
}

/// `project_path_ty`, calling `indexed` with each `Index` step's index and the
/// array type it indexes.
pub(crate) fn project_path_ty_indexing<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    values: &[NValue<'db>],
    mut ty: TyId<'db>,
    path: &NDataPath,
    mut indexed: impl FnMut(NIndex, TyId<'db>),
) -> Result<TyId<'db>, NormalizedBodyVerifyError> {
    ty = instance.normalized_ty(db, ty);
    for projection in path.iter() {
        ty = match *projection {
            NDataProjection::Field(FieldIndex(field)) => instance
                .normalized_field_types(db, ty)
                .get(field as usize)
                .copied()
                .ok_or(NormalizedBodyVerifyError::InvalidProjection)?,
            NDataProjection::VariantField {
                variant: VariantIndex(variant),
                field: FieldIndex(field),
            } => {
                let adt = ty
                    .adt_def(db)
                    .filter(|adt| matches!(adt.adt_ref(db), AdtRef::Enum(_)))
                    .ok_or(NormalizedBodyVerifyError::InvalidProjection)?;
                let variant = variant as usize;
                let field = field as usize;
                if adt
                    .fields(db)
                    .get(variant)
                    .is_none_or(|fields| field >= fields.num_types())
                {
                    return Err(NormalizedBodyVerifyError::InvalidProjection);
                }
                *instance
                    .normalized_enum_variant_field_tys(db, ty, VariantIndex(variant as u16))
                    .get(field)
                    .ok_or(NormalizedBodyVerifyError::InvalidProjection)?
            }
            NDataProjection::Index(index) => {
                indexed(index, ty);
                match index {
                    NIndex::Const(index) => {
                        if ty.array_len(db).is_some_and(|len| index >= len) {
                            return Err(NormalizedBodyVerifyError::InvalidProjection);
                        }
                    }
                    NIndex::Value(value) => {
                        let index_ty = values
                            .get(value.index())
                            .ok_or(NormalizedBodyVerifyError::MissingValue(value))?
                            .ty;
                        if !matches!(
                            index_ty.data(db),
                            TyData::TyBase(TyBase::Prim(PrimTy::Usize))
                        ) {
                            return Err(NormalizedBodyVerifyError::InvalidIndexType(value));
                        }
                    }
                }
                let (_, args) = ty.decompose_ty_app(db);
                instance.normalized_ty(
                    db,
                    *args
                        .first()
                        .filter(|_| ty.is_array(db))
                        .ok_or(NormalizedBodyVerifyError::InvalidProjection)?,
                )
            }
            NDataProjection::Entry(key) => {
                let (key_ty, output_ty) = instance
                    .state_index_tys(db, ty)
                    .ok_or(NormalizedBodyVerifyError::InvalidProjection)?;
                let given = values
                    .get(key.index())
                    .ok_or(NormalizedBodyVerifyError::MissingValue(key))?
                    .ty;
                if instance.normalized_ty(db, given) != key_ty {
                    return Err(NormalizedBodyVerifyError::InvalidIndexType(key));
                }
                output_ty
            }
        };
    }
    Ok(ty)
}

fn operand_ty<'db>(
    body: &NormalizedBody<'db>,
    operand: NOperand,
) -> Result<TyId<'db>, NormalizedBodyVerifyError> {
    body.value(operand.value)
        .map(|value| value.ty)
        .ok_or(NormalizedBodyVerifyError::MissingValue(operand.value))
}

// This is a representation check at normalization, not a runtime escape
// decision. Boundary policy examines populated leaves of solved values.
fn has_capability<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    ty: TyId<'db>,
) -> Result<bool, NormalizedBodyVerifyError> {
    Ok(contains_capability(
        db,
        body.owner.key(db).impl_env(db).normalization_scope(db),
        body.owner.assumptions(db),
        ty,
    ))
}

fn verify_scalar_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    operand: NOperand,
) -> Result<(), NormalizedBodyVerifyError> {
    let ty = operand_ty(body, operand)?;
    if has_capability(db, body, ty)? {
        Err(NormalizedBodyVerifyError::ScalarOperandCapability(
            operand.value,
        ))
    } else if !ty_has_scalar_repr(db, ty) {
        Err(NormalizedBodyVerifyError::ExpressionType)
    } else {
        Ok(())
    }
}

fn verify_scalar_result<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    result_ty: TyId<'db>,
) -> Result<(), NormalizedBodyVerifyError> {
    if has_capability(db, body, result_ty)? {
        Err(NormalizedBodyVerifyError::ScalarCapability)
    } else if !ty_has_scalar_repr(db, result_ty) {
        Err(NormalizedBodyVerifyError::ExpressionType)
    } else {
        Ok(())
    }
}

fn ty_has_scalar_repr<'db>(db: &'db dyn HirAnalysisDb, mut ty: TyId<'db>) -> bool {
    let mut visiting = FxHashSet::default();
    while ty.is_product(db) {
        if !visiting.insert(ty) {
            return false;
        }
        let fields = ty.field_types(db);
        if fields.len() != 1 {
            return false;
        }
        ty = fields[0];
    }
    ty.is_integral(db) || ty.is_bool(db) || ty.is_string(db)
}

fn verify_mutation<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    place: &NPlace<'db>,
    allow_local_initialization: bool,
) -> Result<(), NormalizedBodyVerifyError> {
    let capability = match place.base {
        NPlaceBase::CapabilityTarget { carrier } => body
            .value(carrier)
            .and_then(|value| value.ty.as_capability(db))
            .map(|(kind, _)| kind),
        NPlaceBase::Root(_) | NPlaceBase::Deref { .. } => None,
    };
    let mutable = match place.base {
        NPlaceBase::Root(root) => {
            let root = body
                .root(root)
                .ok_or(NormalizedBodyVerifyError::MissingRoot(root))?;
            root.mutability == crate::analysis::semantic::Mutability::Mutable
                || (allow_local_initialization
                    && place.path.is_empty()
                    && matches!(root.kind, NRootKind::LocalSlot { .. }))
        }
        NPlaceBase::CapabilityTarget { carrier } => {
            capability == Some(CapabilityKind::Mut)
                || carrier_has_mutable_view_authority(db, body, carrier)
        }
        NPlaceBase::Deref { .. } => true,
    };
    if mutable {
        Ok(())
    } else {
        Err(NormalizedBodyVerifyError::ImmutableMutation {
            place: place.base,
            capability,
        })
    }
}

fn carrier_has_mutable_view_authority<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    carrier: NValueId,
) -> bool {
    let Some(value) = body.value(carrier) else {
        return false;
    };
    if value.mutability != Mutability::Mutable {
        return false;
    }
    value_has_mutable_view_origin(db, body, carrier, &mut FxHashSet::default())
}

fn value_has_mutable_view_origin<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    value: NValueId,
    visiting: &mut FxHashSet<NValueId>,
) -> bool {
    if !visiting.insert(value) {
        return false;
    }
    let Some(value_data) = body.value(value) else {
        return false;
    };
    if value_data.mutability == Mutability::Mutable
        && value_data
            .ty
            .as_capability(db)
            .is_some_and(|(kind, _)| kind == CapabilityKind::View)
    {
        return true;
    }
    let NValueDefinition::Statement { block, statement } = value_data.definition else {
        return false;
    };
    let Some(NStatement {
        kind: NStatementKind::Define { expr, .. },
        ..
    }) = body
        .block(block)
        .and_then(|block| block.statements.get(statement as usize))
    else {
        return false;
    };
    let source = match expr {
        NExpr::Forward { src } | NExpr::StructuralRepack { value: src, .. } => Some(src.value),
        NExpr::ProjectValue { value, .. } => Some(value.value),
        NExpr::Load { place, .. } | NExpr::Borrow { place, .. } | NExpr::MakeView { place, .. } => {
            match place.base {
                NPlaceBase::CapabilityTarget { carrier } => Some(carrier),
                NPlaceBase::Root(_) | NPlaceBase::Deref { .. } => None,
            }
        }
        NExpr::CodeRegionRef { .. }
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
        | NExpr::Call { .. }
        | NExpr::CodeRegionOffset { .. }
        | NExpr::CodeRegionLen { .. }
        | NExpr::ConstructType { .. }
        | NExpr::ItemQuote { .. } => None,
    };
    source.is_some_and(|source| value_has_mutable_view_origin(db, body, source, visiting))
}

fn normalized_dominators(
    body: &NormalizedBody<'_>,
) -> Result<Vec<FxHashSet<NBlockId>>, NormalizedBodyVerifyError> {
    let mut predecessors = vec![Vec::new(); body.blocks.len()];
    for (block_index, block) in body.blocks.iter().enumerate() {
        for successor in terminator_successors(&block.terminator.kind) {
            predecessors
                .get_mut(successor.index())
                .ok_or(NormalizedBodyVerifyError::MissingBlock(successor))?
                .push(NBlockId::new(block_index));
        }
    }
    let mut reachable = vec![false; body.blocks.len()];
    let mut pending = vec![body.entry];
    while let Some(block) = pending.pop() {
        let Some(is_reachable) = reachable.get_mut(block.index()) else {
            return Err(NormalizedBodyVerifyError::MissingBlock(block));
        };
        if *is_reachable {
            continue;
        }
        *is_reachable = true;
        pending.extend(terminator_successors(
            &body.blocks[block.index()].terminator.kind,
        ));
    }
    let reachable_blocks = reachable
        .iter()
        .enumerate()
        .filter_map(|(block, reachable)| reachable.then_some(NBlockId::new(block)))
        .collect::<FxHashSet<_>>();
    let mut dominators = reachable
        .iter()
        .enumerate()
        .map(|(block, reachable)| {
            if !reachable || block == body.entry.index() {
                FxHashSet::from_iter([NBlockId::new(block)])
            } else {
                reachable_blocks.clone()
            }
        })
        .collect::<Vec<_>>();
    loop {
        let mut changed = false;
        for block_index in 0..body.blocks.len() {
            if !reachable[block_index] || block_index == body.entry.index() {
                continue;
            }
            let mut incoming = predecessors[block_index]
                .iter()
                .filter(|predecessor| reachable[predecessor.index()]);
            let mut next = incoming
                .next()
                .map(|predecessor| dominators[predecessor.index()].clone())
                .unwrap_or_default();
            for predecessor in incoming {
                next.retain(|dominator| dominators[predecessor.index()].contains(dominator));
            }
            next.insert(NBlockId::new(block_index));
            if next != dominators[block_index] {
                dominators[block_index] = next;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    Ok(dominators)
}

fn verify_value_dominance(body: &NormalizedBody<'_>) -> Result<(), NormalizedBodyVerifyError> {
    let dominators = normalized_dominators(body)?;
    for (block_index, block) in body.blocks.iter().enumerate() {
        let block_id = NBlockId::new(block_index);
        for (statement_index, statement) in block.statements.iter().enumerate() {
            let mut uses = Vec::new();
            match &statement.kind {
                NStatementKind::Define { expr, .. } => {
                    expr.for_each_value_operand(|operand| uses.push(operand.value));
                    expr.for_each_place_operand(|place| uses.extend(body.place_values(place)));
                }
                NStatementKind::Store { destination, value } => {
                    uses.push(value.value);
                    uses.extend(body.place_values(destination));
                }
                NStatementKind::End { access }
                | NStatementKind::Drop {
                    target: NDropTarget::Value(access),
                } => uses.push(*access),
                NStatementKind::Drop {
                    target: NDropTarget::Place(place),
                } => uses.extend(body.place_values(place)),
                NStatementKind::CheckIndex { index, .. } => {
                    if let NIndex::Value(value) = index {
                        uses.push(*value);
                    }
                }
            }
            for value in uses {
                verify_value_dominates_use(body, &dominators, value, block_id, statement_index)?;
            }
        }
        let mut uses = Vec::new();
        collect_terminator_values(&block.terminator.kind, &mut uses);
        for value in uses {
            verify_value_dominates_use(body, &dominators, value, block_id, block.statements.len())?;
        }
    }
    Ok(())
}

fn terminator_successors(terminator: &NTerminatorKind<'_>) -> Vec<NBlockId> {
    match terminator {
        NTerminatorKind::Goto(target) => vec![target.block],
        NTerminatorKind::Branch {
            then_target,
            else_target,
            ..
        } => vec![then_target.block, else_target.block],
        NTerminatorKind::MatchEnum { cases, default, .. } => cases
            .iter()
            .map(|(_, target)| target.block)
            .chain(default.iter().map(|target| target.block))
            .collect(),
        NTerminatorKind::Yield { resume, .. } => vec![resume.block],
        NTerminatorKind::Fail(_) | NTerminatorKind::Unreachable | NTerminatorKind::Return(_) => {
            Vec::new()
        }
    }
}

fn collect_terminator_values(terminator: &NTerminatorKind<'_>, values: &mut Vec<NValueId>) {
    match terminator {
        NTerminatorKind::Goto(target) => {
            values.extend(target.args.iter().map(|argument| argument.value));
        }
        NTerminatorKind::Branch {
            cond,
            then_target,
            else_target,
        } => {
            values.push(cond.value);
            values.extend(then_target.args.iter().map(|argument| argument.value));
            values.extend(else_target.args.iter().map(|argument| argument.value));
        }
        NTerminatorKind::MatchEnum {
            value,
            cases,
            default,
            ..
        } => {
            values.push(value.value);
            for (_, target) in cases {
                values.extend(target.args.iter().map(|argument| argument.value));
            }
            if let Some(target) = default {
                values.extend(target.args.iter().map(|argument| argument.value));
            }
        }
        NTerminatorKind::Return(Some(value)) => values.push(value.value),
        NTerminatorKind::Yield { value, resume } => {
            values.push(value.value);
            values.extend(resume.args.iter().map(|argument| argument.value));
        }
        NTerminatorKind::Fail(_) | NTerminatorKind::Unreachable | NTerminatorKind::Return(None) => {
        }
    }
}

fn verify_value_dominates_use(
    body: &NormalizedBody<'_>,
    dominators: &[FxHashSet<NBlockId>],
    value: NValueId,
    use_block: NBlockId,
    use_statement: usize,
) -> Result<(), NormalizedBodyVerifyError> {
    let definition = body
        .value(value)
        .ok_or(NormalizedBodyVerifyError::MissingValue(value))?
        .definition;
    let dominates = match definition {
        NValueDefinition::EntryParam { .. } => true,
        NValueDefinition::BlockParam { block, .. } => {
            block == use_block || dominators[use_block.index()].contains(&block)
        }
        NValueDefinition::Statement { block, statement } => {
            if block == use_block {
                (statement as usize) < use_statement
            } else {
                dominators[use_block.index()].contains(&block)
            }
        }
    };
    if dominates {
        Ok(())
    } else {
        Err(NormalizedBodyVerifyError::UseBeforeDefinition {
            value,
            block: use_block,
        })
    }
}

fn verify_repack<'db>(
    db: &'db dyn HirAnalysisDb,
    body: &NormalizedBody<'db>,
    source: TyId<'db>,
    target: TyId<'db>,
    mapping: &StructuralRepack,
) -> Result<(), NormalizedBodyVerifyError> {
    let mut expected_sources = Vec::new();
    collect_structural_leaves(
        db,
        body.owner,
        source,
        NDataPath::empty(),
        &mut expected_sources,
        &mut FxHashSet::default(),
    )?;
    let mut expected_targets = Vec::new();
    collect_structural_leaves(
        db,
        body.owner,
        target,
        NDataPath::empty(),
        &mut expected_targets,
        &mut FxHashSet::default(),
    )?;
    let mut sources = FxHashSet::default();
    let mut targets = FxHashSet::default();
    for (target_path, source_path) in &mapping.fields {
        if !sources.insert(source_path.clone()) || !targets.insert(target_path.clone()) {
            return Err(NormalizedBodyVerifyError::InvalidRepack);
        }
        let source_ty = project_path_ty(db, body.owner, &body.values, source, source_path)?;
        let target_ty = project_path_ty(db, body.owner, &body.values, target, target_path)?;
        if structural_repack_mapping(db, body.owner, source_ty, target_ty).is_none() {
            return Err(NormalizedBodyVerifyError::InvalidRepack);
        }
    }
    (sources == FxHashSet::from_iter(expected_sources)
        && targets == FxHashSet::from_iter(expected_targets))
    .then_some(())
    .ok_or(NormalizedBodyVerifyError::InvalidRepack)
}

fn collect_structural_leaves<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    mut ty: TyId<'db>,
    path: NDataPath,
    leaves: &mut Vec<NDataPath>,
    visiting: &mut FxHashSet<TyId<'db>>,
) -> Result<(), NormalizedBodyVerifyError> {
    ty = instance.normalized_ty(db, ty);
    if !visiting.insert(ty) {
        return Ok(());
    }
    if ty.as_capability(db).is_some() {
        leaves.push(path);
    } else if ty.is_array(db) {
        if ty.array_len(db) != Some(0) {
            let element = ty
                .decompose_ty_app(db)
                .1
                .first()
                .copied()
                .ok_or(NormalizedBodyVerifyError::InvalidRepack)?;
            collect_structural_leaves(
                db,
                instance,
                instance.normalized_ty(db, element),
                path.appended(NDataProjection::Index(NIndex::Const(0))),
                leaves,
                visiting,
            )?;
        }
    } else if let Some(adt) = ty.adt_def(db)
        && matches!(adt.adt_ref(db), AdtRef::Enum(_))
    {
        for (variant, fields) in adt.fields(db).iter().enumerate() {
            for field in 0..fields.num_types() {
                collect_structural_leaves(
                    db,
                    instance,
                    instance.normalized_enum_variant_field_tys(
                        db,
                        ty,
                        VariantIndex(variant as u16),
                    )[field],
                    path.appended(NDataProjection::VariantField {
                        variant: VariantIndex(variant as u16),
                        field: FieldIndex(field as u16),
                    }),
                    leaves,
                    visiting,
                )?;
            }
        }
    } else {
        let fields = instance.normalized_field_types(db, ty);
        if fields.is_empty() {
            if !ty.is_zero_sized(db) {
                leaves.push(path);
            }
        } else {
            for (field, field_ty) in fields.into_iter().enumerate() {
                collect_structural_leaves(
                    db,
                    instance,
                    *field_ty,
                    path.appended(NDataProjection::Field(FieldIndex(field as u16))),
                    leaves,
                    visiting,
                )?;
            }
        }
    }
    visiting.remove(&ty);
    Ok(())
}
