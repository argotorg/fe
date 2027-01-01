//! Mapping from semantic Fe types to Solidity ABI types.
//!
//! Shared by the declaration-time `msg` selector signature check
//! (`analysis::ty::msg_selector`) and JSON ABI emission in the `fe` crate.

use std::fmt;

use common::ingot::IngotKind;
use num_traits::ToPrimitive;
use ruint::aliases::U256;

use crate::analysis::HirAnalysisDb;
use crate::analysis::semantic::{
    EvalOutcome, GenericSubst, SemConstScalar, SemConstValue, eval_body_owner_const,
    eval_body_owner_const_with_args, sem_const_ty,
};
use crate::analysis::ty::corelib::{concrete_usize, resolve_lib_trait_path, resolve_lib_type_path};
use crate::analysis::ty::evidence::prove;
use crate::analysis::ty::normalize::normalize_ty;
use crate::analysis::ty::trait_def::{TraitInstId, assoc_const_body_template_for_trait_inst};
use crate::analysis::ty::trait_resolution::PredicateListId;
use crate::analysis::ty::trait_resolution::TraitSolveCx;
use crate::analysis::ty::ty_check::BodyOwner;
use crate::analysis::ty::{
    adt_def::{AdtRef, ConcreteTypeView, instantiate_adt_field_for_concrete_demand},
    const_ty::{ConcreteArrayLengthError, demand_concrete_array_length},
    ty_def::{InvalidCause, PrimTy, TyBase, TyData, TyId},
};
use crate::core::hir_def::scope_graph::ScopeId;
use crate::hir_def::IdentId;
use crate::span::{DesugaredOrigin, HirOrigin};

/// The Solidity ABI type of a semantic Fe type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AbiTypeDesc {
    /// JSON ABI `type` string (`"tuple"` for structs and tuples).
    pub abi_type: String,
    /// Canonical type as it appears in a selector signature
    /// (e.g. `uint256`, `(uint256,address)`).
    pub canonical_type: String,
    /// Component types for tuples and structs.
    pub components: Option<Vec<AbiComponent>>,
}

/// A named component of a tuple/struct ABI type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AbiComponent {
    pub name: String,
    pub ty: String,
    pub components: Option<Vec<AbiComponent>>,
}

/// Why a semantic Fe type cannot be represented as a Solidity ABI type.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AbiTypeError<'db> {
    /// The type contains an invalid nominal recursion cycle.
    Recursive {
        message: String,
        /// Whether `AdtDefAnalysisPass` already reports this cycle at a cycle
        /// member's definition.
        reported_at_definition: bool,
    },
    /// The type has no supported Solidity ABI representation.
    Unsupported(String),
    /// A concrete const in the ABI shape failed evaluation at its source.
    InvalidConst {
        cause: InvalidCause<'db>,
        message: String,
    },
}

impl AbiTypeError<'_> {
    fn unsupported(message: impl Into<String>) -> Self {
        Self::Unsupported(message.into())
    }
}

impl fmt::Display for AbiTypeError<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Recursive { message, .. }
            | Self::Unsupported(message)
            | Self::InvalidConst { message, .. } => message.fmt(f),
        }
    }
}

impl AbiTypeDesc {
    fn simple(ty: &str) -> Self {
        Self {
            abi_type: ty.to_string(),
            canonical_type: ty.to_string(),
            components: None,
        }
    }

    fn tuple(components: Vec<AbiComponent>, canonical_type: String) -> Self {
        Self {
            abi_type: "tuple".to_string(),
            canonical_type,
            components: Some(components),
        }
    }

    fn array(self, len: &str) -> Self {
        Self {
            abi_type: format!("{}[{len}]", self.abi_type),
            canonical_type: format!("{}[{len}]", self.canonical_type),
            components: self.components,
        }
    }
}

fn canonical_tuple_type(component_descs: &[AbiTypeDesc]) -> String {
    let mut out = String::from("(");
    for (idx, desc) in component_descs.iter().enumerate() {
        if idx > 0 {
            out.push(',');
        }
        out.push_str(&desc.canonical_type);
    }
    out.push(')');
    out
}

/// Compute the Solidity ABI type of a semantic Fe type.
pub fn semantic_ty_to_abi_desc<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
) -> Result<AbiTypeDesc, AbiTypeError<'db>> {
    semantic_ty_to_abi_desc_with_source(db, ConcreteTypeView::identity(ty))
}

pub(crate) fn semantic_ty_to_abi_desc_with_source<'db>(
    db: &'db dyn HirAnalysisDb,
    view: ConcreteTypeView<'db>,
) -> Result<AbiTypeDesc, AbiTypeError<'db>> {
    let ConcreteTypeView {
        canonical: ty,
        source,
    } = view;
    if let Some((_, inner)) = ty.as_capability(db) {
        let source_inner = source
            .as_capability(db)
            .map(|(_, inner)| inner)
            .ok_or_else(|| {
                AbiTypeError::unsupported("ABI source and canonical capabilities differ")
            })?;
        return semantic_ty_to_abi_desc_with_source(db, ConcreteTypeView::new(inner, source_inner));
    }

    if ty == TyId::unit(db) {
        return Err(AbiTypeError::unsupported(
            "unit type is not a valid external ABI parameter",
        ));
    }

    match ty.runtime_shape(db, PredicateListId::empty_list(db)) {
        crate::analysis::ty::adt_def::RuntimeShape::Representable => {}
        crate::analysis::ty::adt_def::RuntimeShape::CompileTimeOnly => {
            return Err(AbiTypeError::unsupported(format!(
                "compile-time-only type `{}` is not a valid ABI type",
                ty.pretty_print(db)
            )));
        }
        crate::analysis::ty::adt_def::RuntimeShape::LimitExceeded => {
            return Err(AbiTypeError::unsupported(format!(
                "runtime shape traversal limit exceeded for `{}`",
                ty.pretty_print(db)
            )));
        }
    }

    if ty.is_tuple(db) {
        let components = ty.field_types(db);
        let source_components = source.field_types(db);
        if !source.is_tuple(db) || components.len() != source_components.len() {
            return Err(AbiTypeError::unsupported(
                "ABI source and canonical tuple shapes differ",
            ));
        }
        let component_descs: Vec<_> = components
            .into_iter()
            .zip(source_components)
            .map(|(field_ty, source_ty)| {
                semantic_ty_to_abi_desc_with_source(db, ConcreteTypeView::new(field_ty, source_ty))
            })
            .collect::<Result<_, _>>()?;
        return Ok(AbiTypeDesc::tuple(
            component_descs
                .iter()
                .map(|desc| AbiComponent {
                    name: String::new(),
                    ty: desc.abi_type.clone(),
                    components: desc.components.clone(),
                })
                .collect(),
            canonical_tuple_type(&component_descs),
        ));
    }

    if ty.is_array(db) {
        let (_, args) = ty.decompose_ty_app(db);
        let (_, source_args) = source.decompose_ty_app(db);
        if !source.is_array(db) || args.len() != source_args.len() {
            return Err(AbiTypeError::unsupported(
                "ABI source and canonical array shapes differ",
            ));
        }
        let elem_ty = args
            .first()
            .copied()
            .ok_or_else(|| AbiTypeError::unsupported("array type is missing its element type"))?;
        let len_ty = args
            .get(1)
            .copied()
            .ok_or_else(|| AbiTypeError::unsupported("array type is missing its length"))?;
        let len = array_len_to_string(db, len_ty, source_args[1])?;
        let elem_desc = semantic_ty_to_abi_desc_with_source(
            db,
            ConcreteTypeView::new(elem_ty, source_args[0]),
        )?;
        return Ok(elem_desc.array(&len));
    }

    if let Some(elem_ty) = std_dyn_array_elem_ty(db, ty) {
        let source_elem = std_dyn_array_elem_ty(db, source).ok_or_else(|| {
            AbiTypeError::unsupported("ABI source and canonical dynamic arrays differ")
        })?;
        let elem_desc =
            semantic_ty_to_abi_desc_with_source(db, ConcreteTypeView::new(elem_ty, source_elem))?;
        return Ok(elem_desc.array(""));
    }

    if is_core_dyn_string_ty(db, ty) {
        return Ok(AbiTypeDesc::simple("string"));
    }

    if is_core_bytes_ty(db, ty) {
        return Ok(AbiTypeDesc::simple("bytes"));
    }

    if ty.is_string(db) {
        return Ok(AbiTypeDesc::simple("string"));
    }

    match ty.base_ty(db).data(db) {
        TyData::TyBase(TyBase::Prim(prim)) => match prim {
            PrimTy::Bool => Ok(AbiTypeDesc::simple("bool")),
            PrimTy::U8 => Ok(AbiTypeDesc::simple("uint8")),
            PrimTy::U16 => Ok(AbiTypeDesc::simple("uint16")),
            PrimTy::U32 => Ok(AbiTypeDesc::simple("uint32")),
            PrimTy::U64 => Ok(AbiTypeDesc::simple("uint64")),
            PrimTy::U128 => Ok(AbiTypeDesc::simple("uint128")),
            PrimTy::U256 | PrimTy::Usize => Ok(AbiTypeDesc::simple("uint256")),
            PrimTy::I8 => Ok(AbiTypeDesc::simple("int8")),
            PrimTy::I16 => Ok(AbiTypeDesc::simple("int16")),
            PrimTy::I32 => Ok(AbiTypeDesc::simple("int32")),
            PrimTy::I64 => Ok(AbiTypeDesc::simple("int64")),
            PrimTy::I128 => Ok(AbiTypeDesc::simple("int128")),
            PrimTy::I256 | PrimTy::Isize => Ok(AbiTypeDesc::simple("int256")),
            PrimTy::String | PrimTy::Array | PrimTy::Tuple(_) => unreachable!(),
            PrimTy::Ptr(_) | PrimTy::View | PrimTy::BorrowMut | PrimTy::BorrowRef => {
                Err(AbiTypeError::unsupported(format!(
                    "unsupported ABI type `{}`",
                    ty.pretty_print(db)
                )))
            }
        },
        TyData::TyBase(TyBase::Adt(adt)) => {
            let adt_ref = adt.adt_ref(db);
            if is_std_address_ty(db, adt_ref) {
                return Ok(AbiTypeDesc::simple("address"));
            }
            if let Some(sol_type) = std_sol_compat_abi_type(db, ty, source, adt_ref)? {
                return Ok(AbiTypeDesc::simple(&sol_type));
            }
            match adt_ref {
                AdtRef::Struct(struct_) => {
                    // Hand-written codecs can give a struct a scalar or array
                    // wire type. Derived records retain their named components
                    // without evaluating the generated tuple's SolCompat impl.
                    let declared = if matches!(
                        struct_.origin(db),
                        HirOrigin::Desugared(DesugaredOrigin::AbiStruct(_))
                    ) {
                        None
                    } else {
                        declared_sol_compat_abi_type(db, ty, struct_.scope())
                    };
                    if let Some(sol_type) = &declared
                        && is_canonical_non_tuple_sol_type(sol_type)
                    {
                        return Ok(AbiTypeDesc::simple(sol_type));
                    }
                    if let Some(cycle) = adt_ref.as_adt(db).recursive_cycle_through_arguments(db) {
                        let reported_at_definition = cycle.iter().any(|member| {
                            crate::analysis::ty::adt_reported_recursive_cycle(db, member.adt)
                                .is_some()
                        });
                        return Err(AbiTypeError::Recursive {
                            message: format!("recursive ABI type `{}`", ty.pretty_print(db)),
                            reported_at_definition,
                        });
                    }
                    if source.adt_def(db) != Some(adt_ref.as_adt(db))
                        || source.generic_args(db).len() != ty.generic_args(db).len()
                    {
                        return Err(AbiTypeError::unsupported(
                            "ABI source and canonical struct shapes differ",
                        ));
                    }
                    let field_count = adt_ref.as_adt(db).fields(db)[0].num_types();
                    let hir_fields = struct_.hir_fields(db).data(db);
                    if hir_fields.len() != field_count {
                        return Err(AbiTypeError::unsupported(format!(
                            "field count mismatch: {} HIR fields vs {} semantic fields",
                            hir_fields.len(),
                            field_count
                        )));
                    }
                    let component_descs: Vec<(String, AbiTypeDesc)> = hir_fields
                        .iter()
                        .enumerate()
                        .map(|(idx, field)| {
                            let field_ty = instantiate_adt_field_for_concrete_demand(
                                db,
                                adt_ref.as_adt(db),
                                0,
                                idx,
                                ty.generic_args(db),
                                source.generic_args(db),
                            );
                            // Tuple struct fields are named by position only
                            // for `.0` lookups; in the ABI they are unnamed,
                            // like tuple components.
                            let name = field
                                .name
                                .to_opt()
                                .filter(|_| !struct_.is_tuple(db))
                                .map(|ident| ident.data(db).to_string())
                                .unwrap_or_default();
                            Ok((name, semantic_ty_to_abi_desc_with_source(db, field_ty)?))
                        })
                        .collect::<Result<_, AbiTypeError<'db>>>()?;
                    let canonical = canonical_tuple_type(
                        &component_descs
                            .iter()
                            .map(|(_, desc)| desc.clone())
                            .collect::<Vec<_>>(),
                    );
                    if let Some(sol_type) = declared
                        && sol_type != canonical
                    {
                        return Err(AbiTypeError::unsupported(format!(
                            "unsupported ABI struct type `{}`: its `SolCompat::SOL_TYPE` `{sol_type}` is neither a canonical non-tuple Solidity ABI type nor its structural tuple type `{canonical}`",
                            ty.pretty_print(db)
                        )));
                    }
                    Ok(AbiTypeDesc::tuple(
                        component_descs
                            .into_iter()
                            .map(|(name, desc)| AbiComponent {
                                name,
                                ty: desc.abi_type,
                                components: desc.components,
                            })
                            .collect(),
                        canonical,
                    ))
                }
                // An enum has no structural ABI shape; it is represented by
                // the Solidity type its `SolCompat` impl declares, e.g. a
                // Solidity enum as `uint8`.
                AdtRef::Enum(enum_) => match declared_sol_compat_abi_type(db, ty, enum_.scope()) {
                    Some(sol_type) if is_canonical_non_tuple_sol_type(&sol_type) => {
                        Ok(AbiTypeDesc::simple(&sol_type))
                    }
                    Some(sol_type) => Err(AbiTypeError::unsupported(format!(
                        "unsupported ABI enum type `{}`: its `SolCompat::SOL_TYPE` `{sol_type}` is not a non-tuple Solidity ABI type",
                        ty.pretty_print(db)
                    ))),
                    None => Err(AbiTypeError::unsupported(format!(
                        "unsupported ABI enum type `{}`: an enum needs a `std::abi::SolCompat` impl naming its Solidity type, such as `uint8`",
                        ty.pretty_print(db)
                    ))),
                },
            }
        }
        TyData::Invalid(_) => Err(AbiTypeError::unsupported(format!(
            "unresolved ABI type `{}`",
            ty.pretty_print(db)
        ))),
        _ => Err(AbiTypeError::unsupported(format!(
            "unsupported ABI type `{}`",
            ty.pretty_print(db)
        ))),
    }
}

fn array_len_to_string<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    source: TyId<'db>,
) -> Result<String, AbiTypeError<'db>> {
    match demand_concrete_array_length(db, ty, source) {
        Ok(Some(value)) => Ok(value.to_string()),
        Err(ConcreteArrayLengthError::Invalid(cause)) => Err(AbiTypeError::InvalidConst {
            message: cause.pretty_print(db),
            cause,
        }),
        Err(ConcreteArrayLengthError::Mismatch) => Err(AbiTypeError::unsupported(format!(
            "ABI source and canonical array lengths differ: `{}` vs `{}`",
            source.pretty_print(db),
            ty.pretty_print(db)
        ))),
        Ok(None) => Err(AbiTypeError::unsupported(format!(
            "array length `{}` is not a concrete integer",
            ty.pretty_print(db)
        ))),
    }
}

fn is_lib_adt_at<'db>(
    db: &'db dyn HirAnalysisDb,
    adt_ref: AdtRef<'db>,
    kind: IngotKind,
    path: &str,
) -> bool {
    adt_ref.scope().ingot(db).kind(db) == kind
        && resolve_lib_type_path(db, adt_ref.scope(), path).and_then(|ty| ty.adt_def(db))
            == Some(adt_ref.as_adt(db))
}

fn is_std_address_ty<'db>(db: &'db dyn HirAnalysisDb, adt_ref: AdtRef<'db>) -> bool {
    adt_ref
        .name(db)
        .is_some_and(|name| name.data(db) == "Address")
        && is_lib_adt_at(db, adt_ref, IngotKind::Std, "std::evm::Address")
}

fn std_dyn_array_elem_ty<'db>(db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> Option<TyId<'db>> {
    if let Some((_, inner)) = ty.as_capability(db) {
        return std_dyn_array_elem_ty(db, inner);
    }

    let (base, args) = ty.decompose_ty_app(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return None;
    };
    let adt_ref = adt.adt_ref(db);
    let name = adt_ref.name(db)?;
    if name.data(db) != "DynArray"
        || !is_lib_adt_at(db, adt_ref, IngotKind::Std, "std::abi::DynArray")
    {
        return None;
    }

    args.first().copied()
}

fn is_core_abi_adt(db: &dyn HirAnalysisDb, ty: TyId<'_>, expected_name: &str, path: &str) -> bool {
    if let Some((_, inner)) = ty.as_capability(db) {
        return is_core_abi_adt(db, inner, expected_name, path);
    }

    let base = ty.base_ty(db);
    let TyData::TyBase(TyBase::Adt(adt)) = base.data(db) else {
        return false;
    };
    let adt_ref = adt.adt_ref(db);
    adt_ref
        .name(db)
        .is_some_and(|name| name.data(db) == expected_name)
        && is_lib_adt_at(db, adt_ref, IngotKind::Core, path)
}

fn is_core_bytes_ty(db: &dyn HirAnalysisDb, ty: TyId<'_>) -> bool {
    is_core_abi_adt(db, ty, "Bytes", "core::abi::Bytes")
}

fn is_core_dyn_string_ty(db: &dyn HirAnalysisDb, ty: TyId<'_>) -> bool {
    is_core_abi_adt(db, ty, "DynString", "core::abi::DynString")
}

pub(crate) fn is_dynamic_event_ty(db: &dyn HirAnalysisDb, ty: TyId<'_>) -> bool {
    let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    // Fixed arrays inherit their element's ABI dynamism, including through aliases.
    if ty.is_array(db) {
        let (_, args) = ty.decompose_ty_app(db);
        return args
            .first()
            .is_some_and(|&elem_ty| is_dynamic_event_ty(db, elem_ty));
    }
    ty.is_string(db)
        || is_core_bytes_ty(db, ty)
        || is_core_dyn_string_ty(db, ty)
        || std_dyn_array_elem_ty(db, ty).is_some()
}

/// Fixed arrays, tuples and `#[abi]` structs. Solidity hashes the encoding
/// of such an indexed value into its topic, which `#[event]` does not
/// generate; only one-word values implement `TopicValue`.
pub(crate) fn is_composite_event_ty(db: &dyn HirAnalysisDb, ty: TyId<'_>) -> bool {
    let ty = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    ty.is_array(db)
        || ty.is_tuple(db)
        || matches!(
            ty.adt_ref(db),
            Some(AdtRef::Struct(struct_))
                if matches!(struct_.origin(db), HirOrigin::Desugared(DesugaredOrigin::AbiStruct(_)))
        )
}

/// The value of `<ty as SolCompat>::SOL_TYPE` as a string, if `ty`
/// implements `std::abi::SolCompat` and the value's `AsBytes` conversion
/// evaluates at compile time.
fn declared_sol_compat_abi_type<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    scope: ScopeId<'db>,
) -> Option<String> {
    let solve_cx = TraitSolveCx::new(db, scope);
    let sol_compat = resolve_lib_trait_path(db, scope, "std::abi::SolCompat")?;
    let inst = TraitInstId::new_simple(db, sol_compat, vec![ty]);
    let sol_type_name = IdentId::new(db, "SOL_TYPE".to_string());
    let (body, template_ty, subst) =
        assoc_const_body_template_for_trait_inst(db, solve_cx, inst, sol_type_name)?;
    let expected = normalize_ty(
        db,
        template_ty,
        body.scope(),
        PredicateListId::empty_list(db),
    );
    let EvalOutcome::Ready(value) = eval_body_owner_const(
        db,
        BodyOwner::AnonConstBody { body, expected },
        GenericSubst::complete(db, subst),
    ) else {
        return None;
    };

    // `SolCompat::S` is any `AsBytes` type, so read the bytes the way the
    // event `TOPIC0` hash does: through its `as_bytes` method.
    let as_bytes = resolve_lib_trait_path(db, scope, "core::AsBytes")?;
    let inst = TraitInstId::new_simple(db, as_bytes, vec![sem_const_ty(db, value)]);
    let method = prove(db, solve_cx, inst)?.answering(db, inst)?.method(
        db,
        IdentId::new(db, "as_bytes".to_string()),
        None,
    )?;
    let func = method.body()?;
    let subst = method.complete_body_args(db, inst.args(db)).ok()?;
    let EvalOutcome::Ready(bytes) = eval_body_owner_const_with_args(
        db,
        BodyOwner::func(db, func),
        GenericSubst::complete(db, subst),
        vec![value],
    ) else {
        return None;
    };
    // The result is a `PackedBytes<N>`: its first `N` bytes, big-endian
    // across its `u256` words.
    let len = concrete_usize(db, *sem_const_ty(db, bytes).generic_args(db).first()?)?;
    let SemConstValue::Struct { fields, .. } = bytes.value(db) else {
        return None;
    };
    let SemConstValue::Array { elems: words, .. } = fields.first()?.value(db) else {
        return None;
    };
    let mut bytes = words
        .iter()
        .map(|word| match word.value(db) {
            SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } => Some(
                U256::try_from_be_slice(&value.to_biguint()?.to_bytes_be())?.to_be_bytes::<32>(),
            ),
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?
        .concat();
    bytes.truncate(len);
    String::from_utf8(bytes).ok()
}

/// Whether `name` is a canonical non-tuple Solidity ABI type, such as
/// `uint8`, `bytes32`, `fixed128x18` or `address[2][]`.
fn is_canonical_non_tuple_sol_type(name: &str) -> bool {
    let mut base = name;
    while let Some(rest) = base.strip_suffix(']') {
        let Some((elem, len)) = rest.rsplit_once('[') else {
            return false;
        };
        let valid_len = len.is_empty()
            || len == "0"
            || (len.bytes().all(|b| b.is_ascii_digit()) && !len.starts_with('0'));
        if !valid_len {
            return false;
        }
        base = elem;
    }

    let width = |digits: &str| -> Option<u16> {
        if !digits.bytes().all(|b| b.is_ascii_digit()) || digits.starts_with('0') {
            return None;
        }
        digits.parse().ok()
    };
    let int_bits = |bits: u16| (8..=256).contains(&bits) && bits.is_multiple_of(8);
    match base {
        "address" | "bool" | "string" | "bytes" | "function" => true,
        _ => {
            if let Some(len) = base.strip_prefix("bytes") {
                width(len).is_some_and(|len| (1..=32).contains(&len))
            } else if let Some(mxn) = base
                .strip_prefix("ufixed")
                .or_else(|| base.strip_prefix("fixed"))
            {
                // `fixed<M>x<N>`: M as for integers, 0 < N <= 80.
                mxn.split_once('x').is_some_and(|(bits, decimals)| {
                    width(bits).is_some_and(int_bits) && width(decimals).is_some_and(|n| n <= 80)
                })
            } else if let Some(bits) = base
                .strip_prefix("uint")
                .or_else(|| base.strip_prefix("int"))
            {
                width(bits).is_some_and(int_bits)
            } else {
                false
            }
        }
    }
}

/// Recognise `std::abi::sol` SolCompat wrapper types like `Uint160` / `Int24`
/// and the `std::evm::units` types (`Wei`, `Timestamp`, `Duration`) and return
/// their Solidity ABI type string (e.g. `"uint160"`, `"int24"`, `"uint256"`).
fn std_sol_compat_abi_type<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    source: TyId<'db>,
    adt_ref: AdtRef<'db>,
) -> Result<Option<String>, AbiTypeError<'db>> {
    if adt_ref.scope().ingot(db).kind(db) != IngotKind::Std {
        return Ok(None);
    }
    let Some(name) = adt_ref.name(db) else {
        return Ok(None);
    };
    let name = name.data(db).to_string();

    // The `std::evm::units` newtypes are plain `uint256` words.
    if matches!(name.as_str(), "Wei" | "Timestamp" | "Duration")
        && is_lib_adt_at(
            db,
            adt_ref,
            IngotKind::Std,
            &format!("std::evm::units::{name}"),
        )
    {
        return Ok(Some("uint256".to_string()));
    }

    if name == "FixedBytes" && is_lib_adt_at(db, adt_ref, IngotKind::Std, "std::abi::FixedBytes") {
        let (_, args) = ty.decompose_ty_app(db);
        let (_, source_args) = source.decompose_ty_app(db);
        if source.adt_def(db) != Some(adt_ref.as_adt(db)) || args.len() != source_args.len() {
            return Err(AbiTypeError::unsupported(
                "ABI source and canonical `FixedBytes` shapes differ",
            ));
        }
        let (Some(&len_ty), Some(&source_len)) = (args.first(), source_args.first()) else {
            return Err(AbiTypeError::unsupported(format!(
                "unsupported ABI type `{}`: `FixedBytes` is missing its byte width",
                ty.pretty_print(db)
            )));
        };
        let len = fixed_bytes_len(db, ty, len_ty, source_len)?;
        return Ok(Some(format!("bytes{len}")));
    }

    // Match Uint{N} or Int{N} where N is a valid Solidity bit width (8..=256, multiple of 8)
    let (prefix, digits) = if let Some(rest) = name.strip_prefix("Uint") {
        ("uint", rest)
    } else {
        let Some(rest) = name.strip_prefix("Int") else {
            return Ok(None);
        };
        ("int", rest)
    };

    let Ok(bits) = digits.parse::<u16>() else {
        return Ok(None);
    };
    if (8..=256).contains(&bits)
        && bits.is_multiple_of(8)
        && is_lib_adt_at(
            db,
            adt_ref,
            IngotKind::Std,
            &format!("std::abi::sol::{name}"),
        )
    {
        Ok(Some(format!("{prefix}{bits}")))
    } else {
        Ok(None)
    }
}

fn fixed_bytes_len<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    len_ty: TyId<'db>,
    source_len: TyId<'db>,
) -> Result<u16, AbiTypeError<'db>> {
    match demand_concrete_array_length(db, len_ty, source_len) {
        Ok(Some(value)) => {
            if let Some(len) = value.to_u16()
                && (1..=32).contains(&len)
            {
                Ok(len)
            } else {
                Err(AbiTypeError::unsupported(format!(
                    "unsupported ABI type `{}`: `FixedBytes` width must be between 1 and 32, got {value}",
                    ty.pretty_print(db)
                )))
            }
        }
        Err(ConcreteArrayLengthError::Invalid(cause)) => Err(AbiTypeError::InvalidConst {
            message: cause.pretty_print(db),
            cause,
        }),
        Err(ConcreteArrayLengthError::Mismatch) => Err(AbiTypeError::unsupported(format!(
            "ABI source and canonical `FixedBytes` widths differ: `{}` vs `{}`",
            source_len.pretty_print(db),
            len_ty.pretty_print(db)
        ))),
        Ok(None) => Err(AbiTypeError::unsupported(format!(
            "unsupported ABI type `{}`: `FixedBytes` width `{}` is not a concrete integer",
            ty.pretty_print(db),
            len_ty.pretty_print(db)
        ))),
    }
}

/// A selector signature literal such as `transfer(address,uint256)`, split
/// into its function name and canonical argument types.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParsedFunctionSignature {
    pub name: String,
    pub arg_types: Vec<String>,
}

/// Parse a selector signature literal of the form `name(type,...)`.
pub fn parse_function_signature(signature: &str) -> Result<ParsedFunctionSignature, String> {
    let (name, args) = signature
        .split_once('(')
        .ok_or_else(|| "selector signature must be of the form `name(type,...)`".to_string())?;
    let args = args
        .strip_suffix(')')
        .ok_or_else(|| "selector signature must end with `)`".to_string())?;
    let mut name_chars = name.chars();
    let valid_name = name_chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_' || c == '$')
        && name_chars.all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '$');
    if !valid_name {
        return Err("selector function name must be a single identifier".to_string());
    }
    if args.chars().any(char::is_whitespace) {
        return Err("selector signature must not contain whitespace".to_string());
    }

    Ok(ParsedFunctionSignature {
        name: name.to_string(),
        arg_types: split_signature_args(args)?,
    })
}

fn split_signature_args(args: &str) -> Result<Vec<String>, String> {
    if args.is_empty() {
        return Ok(Vec::new());
    }

    let mut arg_types = Vec::new();
    let mut start = 0;
    let mut tuple_depth = 0usize;
    let mut array_depth = 0usize;

    for (idx, ch) in args.char_indices() {
        match ch {
            '(' => tuple_depth += 1,
            ')' => {
                if tuple_depth == 0 {
                    return Err("unbalanced `)` in selector signature".to_string());
                }
                tuple_depth -= 1;
            }
            '[' => array_depth += 1,
            ']' => {
                if array_depth == 0 {
                    return Err("unbalanced `]` in selector signature".to_string());
                }
                array_depth -= 1;
            }
            ',' if tuple_depth == 0 && array_depth == 0 => {
                let arg = args[start..idx].trim();
                if arg.is_empty() {
                    return Err("empty selector argument type".to_string());
                }
                arg_types.push(arg.to_string());
                start = idx + 1;
            }
            _ => {}
        }
    }

    if tuple_depth != 0 || array_depth != 0 {
        return Err("unbalanced selector argument list".to_string());
    }

    let last = args[start..].trim();
    if last.is_empty() {
        return Err("empty selector argument type".to_string());
    }
    arg_types.push(last.to_string());
    Ok(arg_types)
}

/// The Fe type to suggest when a selector signature names a Solidity type
/// whose semantic counterpart mismatches a field's type.
///
/// This is the single source of suggestions for selector/field ABI type
/// mismatch diagnostics; extend it here when new ABI wrapper types are added
/// to the standard library.
pub fn suggested_fe_type_for_sol_type(sol_ty: &str) -> Option<String> {
    match sol_ty {
        "string" => return Some("std::abi::DynString".to_string()),
        "bytes" => return Some("std::abi::Bytes".to_string()),
        "address" => return Some("std::evm::Address".to_string()),
        _ => {}
    }

    if let Some(digits) = sol_ty.strip_prefix("bytes") {
        let len: u16 = digits.parse().ok()?;
        return (1..=32)
            .contains(&len)
            .then(|| format!("std::abi::Bytes{len}"));
    }

    let (native_prefix, wrapper_prefix, digits) = if let Some(rest) = sol_ty.strip_prefix("uint") {
        ("u", "Uint", rest)
    } else {
        let rest = sol_ty.strip_prefix("int")?;
        ("i", "Int", rest)
    };

    let bits: u16 = digits.parse().ok()?;
    if !(8..=256).contains(&bits) || !bits.is_multiple_of(8) {
        return None;
    }
    if matches!(bits, 8 | 16 | 32 | 64 | 128 | 256) {
        Some(format!("{native_prefix}{bits}"))
    } else {
        Some(format!("std::abi::{wrapper_prefix}{bits}"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::analysis::ty::ty_check::check_func_body;
    use crate::test_db::{HirAnalysisTestDb, find_func};

    #[test]
    fn mismatched_concrete_lengths_report_disagreement() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "mismatched_lengths.fe".into(),
            "fn pair(a: [u8; 2], b: [u8; 3]) { let _ = (a, b) }\n",
        );
        let (top_mod, _) = db.top_mod(file);
        let func = find_func(&db, top_mod, "pair");
        let (_, typed_body) = check_func_body(&db, func);
        let arr_a = typed_body.binding_ty(&db, typed_body.param_binding(0).expect("param 0"));
        let arr_b = typed_body.binding_ty(&db, typed_body.param_binding(1).expect("param 1"));

        let err = semantic_ty_to_abi_desc_with_source(&db, ConcreteTypeView::new(arr_a, arr_b))
            .expect_err("mismatched array lengths");
        assert!(
            matches!(
                &err,
                AbiTypeError::Unsupported(msg)
                    if msg.contains("ABI source and canonical array lengths differ")
            ),
            "unexpected array mismatch error: {err:?}"
        );

        let (_, args_a) = arr_a.decompose_ty_app(&db);
        let (_, args_b) = arr_b.decompose_ty_app(&db);
        let err = fixed_bytes_len(&db, arr_a, args_a[1], args_b[1])
            .expect_err("mismatched FixedBytes widths");
        assert!(
            matches!(
                &err,
                AbiTypeError::Unsupported(msg)
                    if msg.contains("ABI source and canonical `FixedBytes` widths differ")
            ),
            "unexpected FixedBytes mismatch error: {err:?}"
        );
    }
}
