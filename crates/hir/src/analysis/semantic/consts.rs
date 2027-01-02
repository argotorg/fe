use common::layout::{EnumMemoryLayout, MemoryLayout, PlacedFields, enum_tag_bits};
use num_bigint::{BigInt, Sign};
use num_traits::ToPrimitive;
use rustc_hash::{FxHashMap, FxHashSet};
use salsa::SalsaValue;

use crate::analysis::{
    HirAnalysisDb,
    semantic::SemanticInstance,
    ty::{
        AddressSpace,
        adt_def::{AdtDef, ConcreteTypeView, instantiate_adt_field_for_concrete_demand},
        const_ty::{
            ConcreteArrayLengthError, ConstTyData, ConstTyId, const_ty_from_sem_const,
            demand_concrete_array_length, evaluate_type_level_const_ty,
            normalize_const_tys_for_comparison, ty_is_fully_ground,
        },
        fold::{TyFoldable, TyFolder},
        subst::substitute_complete,
        ty_def::{InvalidCause, Kind, PrimTy, TyBase, TyData, TyId, TyVarSort, prim_int_bits},
        ty_error::first_invalid_ty_cause,
    },
};

use super::ir::VariantIndex;

#[salsa::interned]
#[derive(Debug)]
pub struct SemConstId<'db> {
    pub value: SemConstValue<'db>,
}

impl<'db> SemConstId<'db> {
    pub fn pretty_print(self, db: &'db dyn HirAnalysisDb) -> String {
        self.pretty_print_with_opts(db, crate::analysis::ty::ty_def::TyPrintOptions::default())
    }

    pub(crate) fn pretty_print_with_opts(
        self,
        db: &'db dyn HirAnalysisDb,
        opts: crate::analysis::ty::ty_def::TyPrintOptions<'db>,
    ) -> String {
        match self.value(db) {
            SemConstValue::Unit => "()".to_string(),
            SemConstValue::Type(ty) => ty.represented.pretty_print_with_opts(db, opts),
            SemConstValue::Scalar { value, .. } => match value {
                SemConstScalar::Bool(value) => value.to_string(),
                SemConstScalar::Int { value } => value.to_string(),
                SemConstScalar::Bytes(bytes) => {
                    let hex = bytes
                        .iter()
                        .map(|byte| format!("{byte:02x}"))
                        .collect::<String>();
                    format!("0x{hex}")
                }
            },
            SemConstValue::Description(term) => term.pretty_print_with_mode_and_opts(
                db,
                crate::analysis::ty::const_ty::TypePrintMode::Concrete,
                opts,
            ),
            SemConstValue::Tuple { elems, .. } => {
                let elems = elems
                    .iter()
                    .map(|elem| elem.pretty_print_with_opts(db, opts))
                    .collect::<Vec<_>>();
                if elems.len() == 1 {
                    format!("({},)", elems[0])
                } else {
                    format!("({})", elems.join(", "))
                }
            }
            SemConstValue::Struct { ty, fields } => {
                let fields = fields
                    .iter()
                    .map(|field| field.pretty_print_with_opts(db, opts))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{}({fields})", ty.pretty_print_with_opts(db, opts))
            }
            SemConstValue::Array { elems, .. } => {
                let elems = elems
                    .iter()
                    .map(|elem| elem.pretty_print_with_opts(db, opts))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("[{elems}]")
            }
            SemConstValue::Enum {
                ty,
                variant,
                fields,
            } => {
                let variant_name = ty
                    .as_enum(db)
                    .and_then(|enum_| enum_.variants(db).nth(variant.0 as usize))
                    .and_then(|variant| variant.name(db))
                    .map_or_else(|| "<unknown>".to_string(), |name| name.data(db).to_string());
                let fields = fields
                    .iter()
                    .map(|field| field.pretty_print_with_opts(db, opts))
                    .collect::<Vec<_>>()
                    .join(", ");
                let ty_str = ty.pretty_print_with_opts(db, opts);
                if fields.is_empty() {
                    format!("{ty_str}::{variant_name}")
                } else {
                    format!("{ty_str}::{variant_name}({fields})")
                }
            }
            SemConstValue::Meta { ty, .. } => {
                format!("<meta:{}>", ty.pretty_print_with_opts(db, opts))
            }
        }
    }
}

/// The reflected type and the kind visible to the consumer are distinct.
/// Reflection operations returning opaque `Type` retain the full payload
/// for subsequent inspection and quotation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct SemTypeValue<'db> {
    pub represented: TyId<'db>,
    opaque: bool,
}

impl<'db> SemTypeValue<'db> {
    pub(crate) fn precise(represented: TyId<'db>) -> Self {
        Self {
            represented,
            opaque: false,
        }
    }

    pub(crate) fn reflected(db: &'db dyn HirAnalysisDb, represented: TyId<'db>) -> Self {
        Self {
            represented,
            opaque: !represented.is_star_kind(db),
        }
    }

    fn visible_kind(self, db: &'db dyn HirAnalysisDb) -> Kind<'db> {
        if self.opaque {
            Kind::Star
        } else {
            self.represented.kind(db).clone()
        }
    }

    pub(crate) fn value_ty(self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        TyId::type_of_kind(db, self.visible_kind(db))
    }

    pub(crate) fn map(self, f: impl FnOnce(TyId<'db>) -> TyId<'db>) -> Self {
        Self {
            represented: f(self.represented),
            ..self
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum SemConstValue<'db> {
    Unit,
    /// A compile-time-only type value (`Type`).
    Type(SemTypeValue<'db>),
    /// A compile-time-only reflection handle, identifier, or code fragment.
    Meta {
        ty: TyId<'db>,
        value: crate::core::meta::MetaValue<'db>,
    },
    Scalar {
        ty: TyId<'db>,
        value: SemConstScalar,
    },
    Description(ConstTyId<'db>),
    Tuple {
        ty: TyId<'db>,
        elems: Box<[SemConstId<'db>]>,
    },
    Struct {
        ty: TyId<'db>,
        fields: Box<[SemConstId<'db>]>,
    },
    Array {
        ty: TyId<'db>,
        elems: Box<[SemConstId<'db>]>,
    },
    Enum {
        ty: TyId<'db>,
        variant: VariantIndex,
        fields: Box<[SemConstId<'db>]>,
    },
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub enum SemConstScalar {
    Bool(bool),
    Int { value: BigInt },
    Bytes(Vec<u8>),
}

pub fn sem_const_ty<'db>(db: &'db dyn HirAnalysisDb, value: SemConstId<'db>) -> TyId<'db> {
    match value.value(db) {
        SemConstValue::Unit => TyId::unit(db),
        SemConstValue::Type(ty) => ty.value_ty(db),
        SemConstValue::Description(term) => term.ty(db),
        SemConstValue::Scalar { ty, .. }
        | SemConstValue::Meta { ty, .. }
        | SemConstValue::Tuple { ty, .. }
        | SemConstValue::Struct { ty, .. }
        | SemConstValue::Array { ty, .. }
        | SemConstValue::Enum { ty, .. } => *ty,
    }
}

pub(crate) fn retype_sem_const_description<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
    ty: TyId<'db>,
) -> Option<SemConstId<'db>> {
    let value = match value.value(db).clone() {
        SemConstValue::Unit if ty == TyId::unit(db) => SemConstValue::Unit,
        SemConstValue::Unit => return None,
        SemConstValue::Type(inner)
            if ty
                .is_type_val(db)
                .is_some_and(|expected| inner.visible_kind(db).does_match(&expected)) =>
        {
            SemConstValue::Type(inner)
        }
        SemConstValue::Type(_) => return None,
        SemConstValue::Meta { value, .. } => {
            if let crate::core::meta::MetaValue::Code(ref code) = value
                && crate::core::meta::code_kind_from_ty(db, ty) != Some(code.kind())
            {
                return None;
            }
            SemConstValue::Meta { ty, value }
        }
        SemConstValue::Scalar { value, .. } => SemConstValue::Scalar { ty, value },
        SemConstValue::Description(term) => {
            let term = term.swap_ty(db, ty);
            if term.ty(db).has_invalid(db) {
                return None;
            }
            return sem_const_from_ty(db, TyId::const_ty(db, term));
        }
        SemConstValue::Tuple { elems, .. } => SemConstValue::Tuple { ty, elems },
        SemConstValue::Struct { fields, .. } => SemConstValue::Struct { ty, fields },
        SemConstValue::Array { elems, .. } => SemConstValue::Array { ty, elems },
        SemConstValue::Enum {
            variant, fields, ..
        } => SemConstValue::Enum {
            ty,
            variant,
            fields,
        },
    };
    let value = SemConstId::new(db, value);
    verify_sem_const_description_shape(db, value).ok()?;
    Some(value)
}

pub(crate) fn fixed_string_capacity_bytes<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<usize> {
    if !ty.is_string(db) {
        return None;
    }
    let (_, args) = ty.decompose_ty_app(db);
    let len_ty = args.first().copied()?;
    let TyData::ConstTy(const_ty) = len_ty.data(db) else {
        return None;
    };
    const_ty.integer_value(db)?.to_usize()
}

/// Compares types by their const identities, so a deferred extent and the
/// value it evaluates to name the same type.
pub(crate) fn const_identity_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
    #[derive(Default)]
    struct ConstIdentity<'db> {
        memo: FxHashMap<TyId<'db>, TyId<'db>>,
    }

    impl<'db> TyFolder<'db> for ConstIdentity<'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            if let Some(&normalized) = self.memo.get(&ty) {
                return normalized;
            }
            let normalized = normalize_const_tys_for_comparison(db, ty.super_fold_with(db, self));
            self.memo.insert(ty, normalized);
            normalized
        }
    }

    ty.fold_with(db, &mut ConstIdentity::default())
}

fn verify_sem_const_children<'db>(
    db: &'db dyn HirAnalysisDb,
    children: &[SemConstId<'db>],
    expected: impl ExactSizeIterator<Item = TyId<'db>>,
    allow_dependent: bool,
) -> Result<(), &'static str> {
    if children.len() != expected.len() {
        return Err("constant aggregate arity differs from its type");
    }
    for (child, expected_ty) in children.iter().copied().zip(expected) {
        verify_sem_const_shape_impl(db, child, allow_dependent)?;
        let actual_ty = sem_const_ty(db, child);
        let actual_ty = actual_ty.as_view(db).unwrap_or(actual_ty);
        let expected_ty = expected_ty.as_view(db).unwrap_or(expected_ty);
        if !expected_ty.has_param(db)
            && !expected_ty.has_var(db)
            && !expected_ty.has_projection(db)
            && actual_ty != expected_ty
            && const_identity_ty(db, actual_ty) != const_identity_ty(db, expected_ty)
        {
            return Err("constant child type differs from its aggregate field type");
        }
    }
    Ok(())
}

/// Check the immutable payload before it receives a verified-value witness.
/// Generic metadata may remain unresolved when the concrete payload does not
/// depend on it, but every available shape and child type must agree.
pub(crate) fn verify_sem_const_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
) -> Result<(), &'static str> {
    verify_sem_const_shape_impl(db, value, false)
}

pub(crate) fn verify_sem_const_description_shape<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
) -> Result<(), &'static str> {
    verify_sem_const_shape_impl(db, value, true)
}

// Evaluation loads the same constants repeatedly, and each value is immutable.
#[salsa::tracked(returns(copy))]
fn verify_sem_const_shape_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
    allow_dependent: bool,
) -> Result<(), &'static str> {
    match value.value(db) {
        SemConstValue::Unit => Ok(()),
        SemConstValue::Type(SemTypeValue {
            represented: inner, ..
        }) => {
            if inner.has_invalid(db) {
                Err("compile-time type value contains an invalid type")
            } else if let Some(message) = inner
                .runtime_shape(
                    db,
                    crate::analysis::ty::trait_resolution::PredicateListId::empty_list(db),
                )
                .type_value_error()
            {
                Err(message)
            } else {
                Ok(())
            }
        }
        SemConstValue::Meta { value, .. } => {
            if value.has_unclosed_scopes() {
                Err("scoped binding escaped its closing callback")
            } else {
                Ok(())
            }
        }
        SemConstValue::Description(term) if allow_dependent && !term.ty(db).has_invalid(db) => {
            match term.data(db) {
                ConstTyData::Value(..) | ConstTyData::Invalid(..) => {
                    Err("dependent description does not contain an unresolved term")
                }
                ConstTyData::Description(value) => verify_sem_const_shape_impl(db, *value, true),
                _ => Ok(()),
            }
        }
        SemConstValue::Description(..) => Err("verified constant contains a dependent value"),
        SemConstValue::Scalar { ty, value } => {
            let ty = ty.as_view(db).unwrap_or(*ty);
            match value {
                SemConstScalar::Bool(_) if ty.is_bool(db) => Ok(()),
                SemConstScalar::Int { value }
                    if int_ty_shape(db, ty).is_some() || ty.is_integral_var(db) =>
                {
                    if normalize_int(db, ty, value.clone()) == *value {
                        Ok(())
                    } else {
                        Err("constant integer exceeds its declared type")
                    }
                }
                SemConstScalar::Bytes(_) if ty.is_string(db) || ty.is_core_dyn_string(db) => Ok(()),
                SemConstScalar::Bytes(bytes)
                    if ty.is_array(db)
                        && ty.array_len(db) == Some(bytes.len())
                        && ty.decompose_ty_app(db).1.first().copied() == Some(TyId::u8(db)) =>
                {
                    Ok(())
                }
                SemConstScalar::Bytes(_) if matches!(ty.data(db), TyData::TyVar(var) if matches!(var.sort, TyVarSort::String { .. })) => {
                    Ok(())
                }
                _ => Err("constant scalar payload differs from its type"),
            }
        }
        SemConstValue::Tuple { ty, elems } => {
            let ty = ty.as_view(db).unwrap_or(*ty);
            if !ty.is_tuple(db) {
                return Err("constant tuple payload has a non-tuple type");
            }
            verify_sem_const_children(db, elems, ty.field_types(db).into_iter(), allow_dependent)
        }
        SemConstValue::Struct { ty, fields } => {
            let ty = ty.as_view(db).unwrap_or(*ty);
            // A function item value is a fieldless record of its item type.
            if ty.is_func(db) && fields.is_empty() {
                return Ok(());
            }
            // A closure's value is the record of its captures.
            if !ty.is_struct(db) && ty.as_closure(db).is_none() {
                return Err("constant record payload has a non-record type");
            }
            verify_sem_const_children(db, fields, ty.field_types(db).into_iter(), allow_dependent)
        }
        SemConstValue::Array { ty, elems } => {
            let ty = ty.as_view(db).unwrap_or(*ty);
            if !ty.is_array(db) {
                return Err("constant array payload has a non-array type");
            }
            if ty.array_len(db).is_some_and(|len| len != elems.len()) {
                return Err("constant array length differs from its type");
            }
            let (_, args) = ty.decompose_ty_app(db);
            let elem_ty = args
                .first()
                .copied()
                .ok_or("constant array type has no element type")?;
            verify_sem_const_children(
                db,
                elems,
                std::iter::repeat_n(elem_ty, elems.len()),
                allow_dependent,
            )
        }
        SemConstValue::Enum {
            ty,
            variant,
            fields,
        } => {
            let ty = ty.as_view(db).unwrap_or(*ty);
            let enum_ = ty
                .as_enum(db)
                .ok_or("constant enum payload has a non-enum type")?;
            let args = ty.generic_args(db);
            let variant = enum_
                .variants(db)
                .nth(variant.0 as usize)
                .ok_or("constant enum variant is outside its type")?;
            let field_tys = variant
                .field_tys(db)
                .into_iter()
                .map(|field| field.instantiate(db, args))
                .collect::<Vec<_>>();
            verify_sem_const_children(db, fields, field_tys.into_iter(), allow_dependent)
        }
    }
}

pub fn sem_const_eq<'db>(
    db: &'db dyn HirAnalysisDb,
    lhs: SemConstId<'db>,
    rhs: SemConstId<'db>,
) -> bool {
    fn fixed_string_runtime_bytes<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        bytes: &[u8],
    ) -> Vec<u8> {
        let Some(len) = fixed_string_capacity_bytes(db, ty) else {
            return bytes.to_vec();
        };
        let suffix = if bytes.len() > len {
            &bytes[bytes.len() - len..]
        } else {
            bytes
        };
        let mut out = vec![0u8; len];
        let offset = len - suffix.len();
        out[offset..].copy_from_slice(suffix);
        out
    }

    fn fixed_string_bytes_eq<'db>(
        db: &'db dyn HirAnalysisDb,
        lhs_ty: TyId<'db>,
        lhs_bytes: &[u8],
        rhs_ty: TyId<'db>,
        rhs_bytes: &[u8],
    ) -> bool {
        fn trim_leading_zeros(bytes: &[u8]) -> &[u8] {
            let mut idx = 0usize;
            while idx < bytes.len() && bytes[idx] == 0 {
                idx += 1;
            }
            &bytes[idx..]
        }

        let lhs_bytes = fixed_string_runtime_bytes(db, lhs_ty, lhs_bytes);
        let rhs_bytes = fixed_string_runtime_bytes(db, rhs_ty, rhs_bytes);
        trim_leading_zeros(&lhs_bytes) == trim_leading_zeros(&rhs_bytes)
    }

    fn is_string_like<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> bool {
        let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
        if ty.is_string(db) {
            return true;
        }

        let base = ty.base_ty(db);
        matches!(
            base.data(db),
            TyData::TyVar(var) if matches!(var.sort, TyVarSort::String { .. })
        )
    }

    if lhs == rhs {
        return true;
    }
    match (lhs.value(db), rhs.value(db)) {
        (SemConstValue::Unit, SemConstValue::Unit) => true,
        (SemConstValue::Type(lhs_ty), SemConstValue::Type(rhs_ty)) => {
            const_identity_ty(db, lhs_ty.represented) == const_identity_ty(db, rhs_ty.represented)
        }
        (
            SemConstValue::Meta {
                ty: lhs_ty,
                value: lhs_val,
            },
            SemConstValue::Meta {
                ty: rhs_ty,
                value: rhs_val,
            },
        ) => {
            const_identity_ty(db, *lhs_ty) == const_identity_ty(db, *rhs_ty)
                && lhs_val.semantic_eq(db, rhs_val)
        }
        (
            SemConstValue::Scalar {
                ty: lhs_ty,
                value: lhs_value,
            },
            SemConstValue::Scalar {
                ty: rhs_ty,
                value: rhs_value,
            },
        ) => {
            if is_string_like(db, *lhs_ty)
                && is_string_like(db, *rhs_ty)
                && let (SemConstScalar::Bytes(lhs_bytes), SemConstScalar::Bytes(rhs_bytes)) =
                    (lhs_value, rhs_value)
            {
                return fixed_string_bytes_eq(
                    db,
                    *lhs_ty,
                    lhs_bytes.as_slice(),
                    *rhs_ty,
                    rhs_bytes.as_slice(),
                );
            }
            if lhs_ty != rhs_ty {
                return false;
            }
            lhs_value == rhs_value
        }
        (SemConstValue::Description(lhs_term), SemConstValue::Description(rhs_term)) => {
            lhs_term.ty(db) == rhs_term.ty(db)
                && if lhs_term == rhs_term {
                    true
                } else {
                    let lhs_value = sem_const_from_ty(db, TyId::const_ty(db, *lhs_term));
                    let rhs_value = sem_const_from_ty(db, TyId::const_ty(db, *rhs_term));
                    match (lhs_value, rhs_value) {
                        (Some(lhs_value), Some(rhs_value))
                            if !matches!(lhs_value.value(db), SemConstValue::Description(..))
                                && !matches!(
                                    rhs_value.value(db),
                                    SemConstValue::Description(..)
                                ) =>
                        {
                            sem_const_eq(db, lhs_value, rhs_value)
                        }
                        _ => false,
                    }
                }
        }
        (
            SemConstValue::Tuple {
                ty: lhs_ty,
                elems: lhs_elems,
            },
            SemConstValue::Tuple {
                ty: rhs_ty,
                elems: rhs_elems,
            },
        ) => {
            lhs_ty == rhs_ty
                && lhs_elems.len() == rhs_elems.len()
                && lhs_elems
                    .iter()
                    .copied()
                    .zip(rhs_elems.iter().copied())
                    .all(|(lhs, rhs)| sem_const_eq(db, lhs, rhs))
        }
        (
            SemConstValue::Struct {
                ty: lhs_ty,
                fields: lhs_fields,
            },
            SemConstValue::Struct {
                ty: rhs_ty,
                fields: rhs_fields,
            },
        )
        | (
            SemConstValue::Array {
                ty: lhs_ty,
                elems: lhs_fields,
            },
            SemConstValue::Array {
                ty: rhs_ty,
                elems: rhs_fields,
            },
        ) => {
            lhs_ty == rhs_ty
                && lhs_fields.len() == rhs_fields.len()
                && lhs_fields
                    .iter()
                    .copied()
                    .zip(rhs_fields.iter().copied())
                    .all(|(lhs, rhs)| sem_const_eq(db, lhs, rhs))
        }
        (
            SemConstValue::Enum {
                ty: lhs_ty,
                variant: lhs_variant,
                fields: lhs_fields,
            },
            SemConstValue::Enum {
                ty: rhs_ty,
                variant: rhs_variant,
                fields: rhs_fields,
            },
        ) => {
            lhs_ty == rhs_ty
                && lhs_variant == rhs_variant
                && lhs_fields.len() == rhs_fields.len()
                && lhs_fields
                    .iter()
                    .copied()
                    .zip(rhs_fields.iter().copied())
                    .all(|(lhs, rhs)| sem_const_eq(db, lhs, rhs))
        }
        _ => false,
    }
}

/// Instantiate a declaration-owned constant exactly once. Returned parameters
/// belong to the caller's environment, even when their indices match this
/// declaration's parameters. Evaluation and reification never substitute them.
pub(crate) fn instantiate_const_template<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    template: ConstTyId<'db>,
) -> ConstTyId<'db> {
    let subst = instance.key(db).subst(db);
    let Some(mapping) = subst.mapping(db).as_ref() else {
        return template;
    };
    // Declaration templates include inherited parameters from enclosing impls
    // and traits. The instance substitution ranges over the full schema.
    let instantiated = substitute_complete(db, TyId::const_ty(db, template), mapping)
        .expect("semantic const uses its instance substitution domain");
    let TyData::ConstTy(const_ty) = instantiated.data(db) else {
        unreachable!("instantiating a const template must retain its constant representation")
    };
    *const_ty
}

pub fn sem_const_from_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Option<SemConstId<'db>> {
    let TyData::ConstTy(const_ty) = ty.data(db) else {
        return None;
    };

    match const_ty.data(db) {
        ConstTyData::Value(value) => Some(value.value()),
        ConstTyData::Description(value) => Some(*value),
        ConstTyData::Invalid(_) => None,
        ConstTyData::TyVar(..)
        | ConstTyData::TyParam(..)
        | ConstTyData::Abstract(..)
        | ConstTyData::Computation { .. }
        | ConstTyData::UnEvaluated { ty: Some(..), .. } => {
            Some(SemConstId::new(db, SemConstValue::Description(*const_ty)))
        }
        ConstTyData::UnEvaluated { ty: None, .. } => None,
    }
}

/// Reify a declaration-owned const value, specializing its expected type once
/// with the instance's arguments. For values whose expected type already comes
/// from an instantiated body, use `reify_runtime_const_for_ty` instead.
#[salsa::tracked(returns(copy))]
pub fn reify_runtime_const<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    value: SemConstId<'db>,
) -> Option<SemConstId<'db>> {
    let instantiated = instantiate_const_template(db, instance, const_ty_from_sem_const(db, value));
    let value = sem_const_from_ty(db, TyId::const_ty(db, instantiated))?;
    let expected_ty = sem_const_ty(db, value);
    reify_runtime_const_for_ty(db, instance, expected_ty, value)
}

/// Reify an instantiated constant against an already-instantiated expected
/// type. Both belong to their current environment; this operation performs no
/// generic substitution. Use `reify_runtime_const` for declaration templates.
#[salsa::tracked(returns(copy))]
pub fn reify_runtime_const_for_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
    expected_ty: TyId<'db>,
    value: SemConstId<'db>,
) -> Option<SemConstId<'db>> {
    reify_runtime_const_impl(db, Some(instance), value, expected_ty)
}

/// Retype a fully executed value without interpreting any dependent term.
/// This is a verified transformation only when the caller already owns a
/// complete value and the resulting tree matches the requested type.
pub(crate) fn retype_verified_sem_const<'db>(
    db: &'db dyn HirAnalysisDb,
    value: SemConstId<'db>,
    expected_ty: TyId<'db>,
) -> Option<SemConstId<'db>> {
    if matches!(
        value.value(db),
        SemConstValue::Type(_) | SemConstValue::Meta { .. }
    ) {
        return (sem_const_ty(db, value) == expected_ty).then_some(value);
    }
    let value = reify_runtime_const_impl(db, None, value, expected_ty)?;
    (sem_const_ty(db, value) == expected_ty).then_some(value)
}

fn reify_runtime_const_impl<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: Option<SemanticInstance<'db>>,
    value: SemConstId<'db>,
    expected_ty: TyId<'db>,
) -> Option<SemConstId<'db>> {
    // An instance's expected type may still name a projection, such as a
    // trait const typed `<Key as SolCompat>::S`; the value's shape is that of
    // the normalized type.
    let expected_ty = instance.map_or(expected_ty, |instance| {
        instance.normalized_ty(db, expected_ty)
    });
    let reified = match value.value(db) {
        SemConstValue::Unit => unit_const(db),
        SemConstValue::Type(_) | SemConstValue::Meta { .. } => return None,
        SemConstValue::Scalar { ty, value } => {
            let ty = if ty.pretty_print(db) == "{integer}" || ty.is_integral_var(db) {
                expected_ty
            } else {
                *ty
            };
            match value {
                SemConstScalar::Bool(value) => bool_const(db, *value),
                SemConstScalar::Int { value } => int_const(db, ty, value.clone()),
                SemConstScalar::Bytes(bytes) => bytes_const(db, ty, bytes.clone()),
            }
        }
        SemConstValue::Description(term) => {
            let instance = instance?;
            let ty = term.ty(db);
            let ty = if ty.pretty_print(db) == "{integer}" || ty.is_integral_var(db) {
                expected_ty
            } else {
                ty
            };
            let evaluated = evaluate_type_level_const_ty(db, *term, Some(ty));
            let value = sem_const_from_ty(db, TyId::const_ty(db, evaluated))?;
            if matches!(value.value(db), SemConstValue::Description(..)) {
                return None;
            }
            reify_runtime_const_impl(db, Some(instance), value, expected_ty)?
        }
        SemConstValue::Tuple { ty: _, elems } => {
            let ty = expected_ty.as_view(db).unwrap_or(expected_ty);
            if !ty.is_tuple(db) {
                return None;
            }
            let field_tys = ty.field_types(db);
            if field_tys.len() != elems.len() {
                return None;
            }
            tuple_const(
                db,
                ty,
                elems
                    .iter()
                    .copied()
                    .zip(field_tys)
                    .map(|(elem, field_ty)| reify_runtime_const_impl(db, instance, elem, field_ty))
                    .collect::<Option<Vec<_>>>()?
                    .into_boxed_slice(),
            )
        }
        SemConstValue::Struct { ty: _, fields } => {
            let ty = expected_ty.as_view(db).unwrap_or(expected_ty);
            if ty.is_func(db) && fields.is_empty() {
                return Some(struct_const(db, ty, Box::new([])));
            }
            if !ty.is_struct(db) && ty.as_closure(db).is_none() {
                return None;
            }
            let field_tys = ty.field_types(db);
            if field_tys.len() != fields.len() {
                return None;
            }
            struct_const(
                db,
                ty,
                fields
                    .iter()
                    .copied()
                    .zip(field_tys)
                    .map(|(field, field_ty)| {
                        reify_runtime_const_impl(db, instance, field, field_ty)
                    })
                    .collect::<Option<Vec<_>>>()?
                    .into_boxed_slice(),
            )
        }
        SemConstValue::Array { ty: _, elems } => {
            let ty = expected_ty.as_view(db).unwrap_or(expected_ty);
            if !ty.is_array(db) || ty.array_len(db).is_some_and(|len| len != elems.len()) {
                return None;
            }
            let (_, args) = ty.decompose_ty_app(db);
            let elem_ty = args.first().copied()?;
            array_const(
                db,
                ty,
                elems
                    .iter()
                    .copied()
                    .map(|elem| reify_runtime_const_impl(db, instance, elem, elem_ty))
                    .collect::<Option<Vec<_>>>()?
                    .into_boxed_slice(),
            )
        }
        SemConstValue::Enum {
            ty: _,
            variant,
            fields,
        } => {
            let ty = expected_ty.as_view(db).unwrap_or(expected_ty);
            let enum_ = ty.as_enum(db)?;
            let args = ty.generic_args(db);
            let field_tys = enum_
                .variants(db)
                .nth(variant.0 as usize)?
                .field_tys(db)
                .into_iter()
                .map(|field| field.instantiate(db, args))
                .collect::<Vec<_>>();
            if field_tys.len() != fields.len() {
                return None;
            }
            enum_const(
                db,
                ty,
                *variant,
                fields
                    .iter()
                    .copied()
                    .zip(field_tys)
                    .map(|(field, field_ty)| {
                        reify_runtime_const_impl(db, instance, field, field_ty)
                    })
                    .collect::<Option<Vec<_>>>()?
                    .into_boxed_slice(),
            )
        }
    };
    // An implicit view describes access to an immutable value, not a
    // different value type. Required-value checks use the same convention.
    let actual_ty = sem_const_ty(db, reified);
    let actual_ty = actual_ty.as_view(db).unwrap_or(actual_ty);
    let expected_ty = expected_ty.as_view(db).unwrap_or(expected_ty);
    (actual_ty == expected_ty
        || instance.is_some_and(|instance| {
            instance.normalized_ty(db, actual_ty) == instance.normalized_ty(db, expected_ty)
        }))
    .then_some(reified)
}

pub fn unit_const<'db>(db: &'db dyn HirAnalysisDb) -> SemConstId<'db> {
    SemConstId::new(db, SemConstValue::Unit)
}

pub fn type_const<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> SemConstId<'db> {
    SemConstId::new(db, SemConstValue::Type(SemTypeValue::precise(ty)))
}

pub fn bool_const<'db>(db: &'db dyn HirAnalysisDb, value: bool) -> SemConstId<'db> {
    SemConstId::new(
        db,
        SemConstValue::Scalar {
            ty: TyId::bool(db),
            value: SemConstScalar::Bool(value),
        },
    )
}

pub fn int_const<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, value: BigInt) -> SemConstId<'db> {
    SemConstId::new(
        db,
        SemConstValue::Scalar {
            ty,
            value: SemConstScalar::Int {
                value: normalize_int(db, ty, value),
            },
        },
    )
}

pub fn bytes_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    bytes: Vec<u8>,
) -> SemConstId<'db> {
    SemConstId::new(
        db,
        SemConstValue::Scalar {
            ty,
            value: SemConstScalar::Bytes(bytes),
        },
    )
}

pub fn tuple_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    elems: Box<[SemConstId<'db>]>,
) -> SemConstId<'db> {
    SemConstId::new(db, SemConstValue::Tuple { ty, elems })
}

pub fn struct_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    fields: Box<[SemConstId<'db>]>,
) -> SemConstId<'db> {
    SemConstId::new(db, SemConstValue::Struct { ty, fields })
}

pub fn array_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    elems: Box<[SemConstId<'db>]>,
) -> SemConstId<'db> {
    SemConstId::new(db, SemConstValue::Array { ty, elems })
}

pub fn enum_const<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    variant: VariantIndex,
    fields: Box<[SemConstId<'db>]>,
) -> SemConstId<'db> {
    SemConstId::new(
        db,
        SemConstValue::Enum {
            ty,
            variant,
            fields,
        },
    )
}

pub fn scalar_bool(value: SemConstScalar) -> Option<bool> {
    let SemConstScalar::Bool(value) = value else {
        return None;
    };
    Some(value)
}

pub fn scalar_int(value: &SemConstScalar) -> Option<&BigInt> {
    let SemConstScalar::Int { value } = value else {
        return None;
    };
    Some(value)
}

pub fn normalize_int<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>, value: BigInt) -> BigInt {
    let Some((bits, signed)) = int_ty_shape(db, ty) else {
        return value;
    };
    normalize_int_to_shape(value, bits, signed)
}

pub fn normalize_int_to_shape(value: BigInt, bits: u16, signed: bool) -> BigInt {
    if bits == 0 {
        return BigInt::default();
    }

    let modulus = BigInt::from(1u8) << usize::from(bits);
    let mut normalized = value % &modulus;
    if normalized.sign() == Sign::Minus {
        normalized += &modulus;
    }
    if signed {
        let sign_bit = BigInt::from(1u8) << usize::from(bits - 1);
        if normalized >= sign_bit {
            normalized -= modulus;
        }
    }
    normalized
}

pub fn int_ty_shape<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<(u16, bool)> {
    // A view of an integer has the integer's value shape.
    let ty = ty.as_view(db).unwrap_or(ty);
    let prim = ty.as_prim(db)?;
    let bits = prim_int_bits(prim, db.compilation_settings().target(db))?;
    Some((bits as u16, prim.is_signed_int()))
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RuntimeSizeError<'db> {
    Overflow,
    InvalidType(InvalidCause<'db>),
    UnavailableConcrete,
}

pub fn runtime_size_bytes<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Result<Option<u64>, RuntimeSizeError<'db>> {
    runtime_size_bytes_with_source(db, ConcreteTypeView::identity(ty))
}

/// The fields of one variant of `ty`, an application of `adt`, each paired
/// with its view through `source`, which must name the same application.
fn adt_variant_field_views<'db>(
    db: &'db dyn HirAnalysisDb,
    adt: AdtDef<'db>,
    variant_idx: usize,
    ty: TyId<'db>,
    source: TyId<'db>,
) -> Result<Vec<ConcreteTypeView<'db>>, RuntimeSizeError<'db>> {
    let args = ty.generic_args(db);
    let source_args = source.generic_args(db);
    if source.adt_def(db) != Some(adt) || source_args.len() != args.len() {
        return Err(RuntimeSizeError::UnavailableConcrete);
    }
    Ok((0..adt.fields(db)[variant_idx].num_types())
        .map(|field_idx| {
            instantiate_adt_field_for_concrete_demand(
                db,
                adt,
                variant_idx,
                field_idx,
                args,
                source_args,
            )
        })
        .collect())
}

pub(crate) fn runtime_size_bytes_with_source<'db>(
    db: &'db dyn HirAnalysisDb,
    view: ConcreteTypeView<'db>,
) -> Result<Option<u64>, RuntimeSizeError<'db>> {
    fn array_len<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        source: TyId<'db>,
    ) -> Result<Option<u64>, RuntimeSizeError<'db>> {
        let (_, args) = ty.decompose_ty_app(db);
        let (_, source_args) = source.decompose_ty_app(db);
        let (Some(&canonical), Some(&source)) = (args.get(1), source_args.get(1)) else {
            return Ok(None);
        };
        demand_concrete_array_length(db, canonical, source)
            .map_err(|error| match error {
                ConcreteArrayLengthError::Invalid(cause) => RuntimeSizeError::InvalidType(cause),
                ConcreteArrayLengthError::Mismatch => RuntimeSizeError::UnavailableConcrete,
            })?
            .map(|len| len.to_u64().ok_or(RuntimeSizeError::Overflow))
            .transpose()
    }

    #[derive(Default)]
    struct LayoutState<'db> {
        visiting: FxHashSet<TyId<'db>>,
        completed: FxHashMap<(TyId<'db>, TyId<'db>), (MemoryLayout, bool)>,
    }

    /// `fields` placed like a struct's, if every field has a layout, together
    /// with whether any field is uninhabited.
    fn place_fields<'db>(
        db: &'db dyn HirAnalysisDb,
        fields: impl IntoIterator<Item = ConcreteTypeView<'db>>,
        state: &mut LayoutState<'db>,
    ) -> Result<Option<(PlacedFields, bool)>, RuntimeSizeError<'db>> {
        let Some(entries) = fields
            .into_iter()
            .map(|field| inner(db, field.canonical, field.source, state))
            .collect::<Result<Option<Vec<_>>, _>>()?
        else {
            return Ok(None);
        };
        let uninhabited = entries.iter().any(|&(_, uninhabited)| uninhabited);
        let layouts = entries
            .into_iter()
            .map(|(layout, _)| layout)
            .collect::<Vec<_>>();
        let placed = PlacedFields::new(layouts).ok_or(RuntimeSizeError::Overflow)?;
        Ok(Some((placed, uninhabited)))
    }

    fn struct_layout<'db>(
        db: &'db dyn HirAnalysisDb,
        fields: impl IntoIterator<Item = ConcreteTypeView<'db>>,
        state: &mut LayoutState<'db>,
    ) -> Result<Option<(MemoryLayout, bool)>, RuntimeSizeError<'db>> {
        place_fields(db, fields, state)?
            .map(|(fields, uninhabited)| {
                if uninhabited {
                    Ok((EMPTY, true))
                } else {
                    fields
                        .struct_layout()
                        .map(|layout| (layout, false))
                        .ok_or(RuntimeSizeError::Overflow)
                }
            })
            .transpose()
    }

    const EMPTY: MemoryLayout = MemoryLayout { size: 0, align: 1 };

    fn inner<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        source: TyId<'db>,
        state: &mut LayoutState<'db>,
    ) -> Result<Option<(MemoryLayout, bool)>, RuntimeSizeError<'db>> {
        if !state.visiting.insert(ty) {
            return Ok(None);
        }
        if let Some(&layout) = state.completed.get(&(ty, source)) {
            state.visiting.remove(&ty);
            return Ok(Some(layout));
        }
        let target = db.compilation_settings().target(db);

        let result = if let Some(cause) = ty.invalid_cause(db) {
            return Err(RuntimeSizeError::InvalidType(cause));
        } else if ty.has_invalid(db) {
            return Err(RuntimeSizeError::InvalidType(
                first_invalid_ty_cause(db, ty).unwrap_or(InvalidCause::Other),
            ));
        } else if ty.has_var(db) {
            None
        } else if ty.is_never(db) {
            Some((EMPTY, true))
        } else if ty.has_param(db) {
            None
        } else if ty.is_tuple(db) || ty.as_closure(db).is_some() {
            let canonical_fields = ty.field_types(db);
            let source_fields = source.field_types(db);
            if canonical_fields.len() != source_fields.len() {
                return Err(RuntimeSizeError::UnavailableConcrete);
            }
            struct_layout(
                db,
                canonical_fields
                    .into_iter()
                    .zip(source_fields)
                    .map(|(canonical, source)| ConcreteTypeView::new(canonical, source)),
                state,
            )?
        } else if matches!(
            ty.base_ty(db).data(db),
            TyData::TyBase(TyBase::Func(_) | TyBase::Contract(_))
        ) {
            Some((EMPTY, false))
        } else if ty.is_array(db) {
            if !source.is_array(db) {
                return Err(RuntimeSizeError::UnavailableConcrete);
            }
            let (_, args) = ty.decompose_ty_app(db);
            let (_, source_args) = source.decompose_ty_app(db);
            match (args.first().copied(), array_len(db, ty, source)?) {
                (Some(elem), Some(len)) => {
                    let source_elem = source_args.first().copied().unwrap_or(elem);
                    inner(db, elem, source_elem, state)?
                        .map(|(elem, elem_uninhabited)| {
                            let uninhabited = len > 0 && elem_uninhabited;
                            if uninhabited {
                                Ok((EMPTY, true))
                            } else {
                                len.checked_mul(elem.size)
                                    .map(|size| {
                                        (
                                            MemoryLayout {
                                                size,
                                                align: elem.align,
                                            },
                                            false,
                                        )
                                    })
                                    .ok_or(RuntimeSizeError::Overflow)
                            }
                        })
                        .transpose()?
                }
                _ => None,
            }
        } else if let TyData::TyBase(TyBase::Prim(prim)) = ty.base_ty(db).data(db) {
            match prim {
                PrimTy::Bool => Some((target.scalar_memory_layout(1), false)),
                PrimTy::View | PrimTy::BorrowMut | PrimTy::BorrowRef => {
                    let (_, args) = ty.decompose_ty_app(db);
                    let (_, source_args) = source.decompose_ty_app(db);
                    match args.first().copied() {
                        Some(inner_ty) => {
                            let source_inner_ty = source_args.first().copied().unwrap_or(inner_ty);
                            inner(db, inner_ty, source_inner_ty, state)?.map(|(_, uninhabited)| {
                                if uninhabited {
                                    (EMPTY, true)
                                } else {
                                    (target.pointer_memory_layout(), false)
                                }
                            })
                        }
                        None => Some((target.pointer_memory_layout(), false)),
                    }
                }
                // A memory address is a `usize`; a state pointer is its slot word.
                PrimTy::Ptr(AddressSpace::Memory) => Some((target.pointer_memory_layout(), false)),
                PrimTy::String | PrimTy::Ptr(_) => Some((target.scalar_memory_layout(256), false)),
                PrimTy::Array | PrimTy::Tuple(_) => None,
                _ => prim_int_bits(*prim, target)
                    .map(|bits| (target.scalar_memory_layout(bits as u16), false)),
            }
        } else if ty.is_struct(db) {
            let adt = ty.adt_def(db).expect("struct has an ADT definition");
            struct_layout(db, adt_variant_field_views(db, adt, 0, ty, source)?, state)?
        } else if let Some(enum_) = ty.as_enum(db) {
            let adt = enum_.as_adt(db);
            let tag = target.scalar_memory_layout(enum_tag_bits(enum_.len_variants(db)));
            (0..adt.fields(db).len())
                .map(|variant_idx| {
                    let fields = adt_variant_field_views(db, adt, variant_idx, ty, source)?;
                    place_fields(db, fields, state)
                })
                .collect::<Result<Option<Vec<_>>, _>>()?
                .map(|variants| {
                    if variants.iter().all(|(_, uninhabited)| *uninhabited) {
                        return Ok((EMPTY, true));
                    }
                    let placed: Vec<_> = variants.into_iter().map(|(placed, _)| placed).collect();
                    EnumMemoryLayout::new(tag, &placed)
                        .map(|layout| (layout.layout, false))
                        .ok_or(RuntimeSizeError::Overflow)
                })
                .transpose()?
        } else {
            None
        };

        // A part is never larger than its whole, so this bounds every part.
        if result.is_some_and(|(layout, _)| layout.size > target.max_memory_size()) {
            return Err(RuntimeSizeError::Overflow);
        }
        state.visiting.remove(&ty);
        // A back edge propagates None through every enclosing layout.
        if let Some(layout) = result {
            state.completed.insert((ty, source), layout);
        }
        Ok(result)
    }

    let layout = inner(db, view.canonical, view.source, &mut LayoutState::default())?;
    if layout.is_none() && ty_is_fully_ground(db, view.canonical) {
        return Err(RuntimeSizeError::UnavailableConcrete);
    }
    Ok(layout.map(|(layout, _)| layout.size))
}

/// The first evaluation fault in the layout of `ty`: in the type itself, in
/// an array extent, or in a field instantiated for its application, walked as
/// capability shapes walk it, with each part normalized by `normalize`.
/// Unlike [`runtime_size_bytes`], it looks past generic components and
/// sizes, so a known fault is found however the rest of the layout turns out.
pub(crate) fn concrete_layout_fault<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    normalize: &dyn Fn(TyId<'db>) -> TyId<'db>,
) -> Option<InvalidCause<'db>> {
    // The walk stops at the first fault, so a view seen before is either on
    // the current path or free of faults.
    fn inner<'db>(
        db: &'db dyn HirAnalysisDb,
        ty: TyId<'db>,
        source: TyId<'db>,
        normalize: &dyn Fn(TyId<'db>) -> TyId<'db>,
        seen: &mut FxHashSet<(TyId<'db>, TyId<'db>)>,
    ) -> Option<InvalidCause<'db>> {
        // An instantiated field may still be a projection. The source view
        // keeps its anonymous const bodies for checked evaluation, so only a
        // projection is resolved there.
        let ty = normalize(ty);
        let source = if source.has_projection(db) {
            normalize(source)
        } else {
            source
        };
        if let Some(cause) = ty.invalid_cause(db) {
            return Some(cause);
        }
        if ty.has_invalid(db) {
            return Some(first_invalid_ty_cause(db, ty).unwrap_or(InvalidCause::Other));
        }
        if ty.has_var(db) || !seen.insert((ty, source)) {
            return None;
        }
        let parts = if let Some(target) = ty.as_view(db) {
            vec![ConcreteTypeView::new(
                target,
                source.as_view(db).unwrap_or(target),
            )]
        } else if ty.is_tuple(db) {
            let source_fields = source.field_types(db);
            ty.field_types(db)
                .into_iter()
                .enumerate()
                .map(|(index, field)| {
                    ConcreteTypeView::new(field, source_fields.get(index).copied().unwrap_or(field))
                })
                .collect()
        } else if ty.is_array(db) {
            let (_, args) = ty.decompose_ty_app(db);
            let (_, source_args) = source.decompose_ty_app(db);
            let source_args = if source.is_array(db) {
                source_args
            } else {
                args
            };
            // An extent faults once the arguments it reads are concrete, even
            // while other generic arguments its body captures are not.
            if let (Some(&len), Some(&source_len)) = (args.get(1), source_args.get(1))
                && let Err(ConcreteArrayLengthError::Invalid(cause)) =
                    demand_concrete_array_length(db, len, source_len)
            {
                return Some(cause);
            }
            args.first()
                .map(|&elem| {
                    ConcreteTypeView::new(elem, source_args.first().copied().unwrap_or(elem))
                })
                .into_iter()
                .collect()
        } else if let Some(adt) = ty.adt_def(db) {
            (0..adt.fields(db).len())
                .filter_map(|variant| adt_variant_field_views(db, adt, variant, ty, source).ok())
                .flatten()
                .collect()
        } else {
            Vec::new()
        };
        parts
            .into_iter()
            .find_map(|part| inner(db, part.canonical, part.source, normalize, seen))
    }

    inner(db, ty, ty, normalize, &mut FxHashSet::default())
}
