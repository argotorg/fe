use rustc_hash::FxHashMap;

use parser::{
    SyntaxNode,
    ast::{self, AttrListOwner as _, prelude::*},
};

use crate::analysis::semantic::{Escape, EvidenceSink, PackageEvidence};
use crate::analysis::ty::abi_ty::{
    AbiTypeError, parse_function_signature, semantic_ty_to_abi_desc,
    semantic_ty_to_abi_desc_evaluated, suggested_fe_type_for_sol_type,
};
use crate::analysis::ty::adt_def::{
    AdtRef, ConcreteTypeView, instantiate_adt_field_source_for_concrete_demand,
};
use crate::analysis::ty::corelib::{resolve_core_trait, resolve_lib_type_path};
use crate::analysis::ty::diagnostics::FuncBodyDiag;
use crate::analysis::ty::trait_def::TraitInstId;
use crate::analysis::ty::trait_resolution::{
    GoalSatisfiability, TraitSolveCx, is_goal_satisfiable,
};
use crate::analysis::ty::ty_check::eval_msg_variant_selector;
use crate::analysis::ty::ty_def::{InvalidCause, TyId};
use crate::analysis::ty::ty_error::diag_from_invalid_cause;
use crate::analysis::{
    HirAnalysisDb, analysis_pass::ModuleAnalysisPass, diagnostics::DiagnosticVoucher,
};
use crate::hir_def::{ItemKind, Mod, Struct, TopLevelMod};
use crate::lower::parse_file_impl;
use crate::semantic::get_variant_selector_info;
use crate::span::{DesugaredOrigin, HirOrigin, MsgDesugaredFocus};
use crate::{MsgDiagnostic, MsgDiagnosticKind};

pub struct MsgAnalysisPass;

impl ModuleAnalysisPass for MsgAnalysisPass {
    fn run_on_module<'db>(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        top_mod: TopLevelMod<'db>,
    ) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
        let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = vec![];
        let mut ty_diags: Vec<FuncBodyDiag<'db>> = vec![];

        for &msg_mod in top_mod
            .all_mods(db)
            .iter()
            .filter(|&&m| is_msg_desugared_mod(db, m))
        {
            diags.extend(check_msg_mod(db, top_mod, msg_mod, &mut ty_diags));
        }

        diags.extend(ty_diags.iter().map(|d| d.to_voucher()));
        diags
    }
}

fn is_msg_desugared_mod<'db>(db: &'db dyn HirAnalysisDb, mod_: Mod<'db>) -> bool {
    matches!(
        mod_.origin(db).clone(),
        HirOrigin::Desugared(DesugaredOrigin::Msg(_))
    )
}

fn check_msg_mod<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    msg_mod: Mod<'db>,
    ty_diags: &mut Vec<FuncBodyDiag<'db>>,
) -> Vec<Box<dyn DiagnosticVoucher + 'db>> {
    let file = top_mod.file(db);

    let mut seen: FxHashMap<u32, (parser::TextRange, String)> = FxHashMap::default();
    let mut diags: Vec<Box<dyn DiagnosticVoucher + 'db>> = vec![];

    for struct_ in msg_variant_structs(db, msg_mod) {
        let Some(name) = struct_.name(db).to_opt() else {
            continue;
        };
        let variant_name = name.data(db).to_string();

        let variant_ty = TyId::adt(db, AdtRef::from(struct_).as_adt(db));

        check_variant_field_abi_requirements(
            db,
            top_mod,
            struct_,
            &variant_name,
            &mut diags,
            ty_diags,
        );
        check_variant_signature_types(db, top_mod, struct_, variant_ty, &variant_name, &mut diags);

        let Some(selector) = eval_msg_variant_selector(db, variant_ty, struct_.scope(), ty_diags)
        else {
            continue;
        };

        let range = msg_variant_focus_range(db, top_mod, struct_, MsgDesugaredFocus::Selector);

        if let Some((first_range, first_name)) = seen.get(&selector) {
            diags.push(Box::new(MsgDiagnostic {
                kind: MsgDiagnosticKind::Duplicate {
                    first_variant_name: first_name.clone(),
                    selector,
                },
                file,
                primary_range: range,
                secondary_range: Some(*first_range),
                variant_name: variant_name.clone(),
            }) as _);
        } else {
            seen.insert(selector, (range, variant_name));
        }
    }

    diags
}

/// Why a msg variant's field fails the requirements of the variant's
/// generated impls.
enum FieldAbiFailure<'db> {
    /// An invalid or recursive type, which is reported where it is written.
    ReportedElsewhere,
    /// A const in the type's ABI shape that failed evaluation.
    InvalidConst {
        cause: InvalidCause<'db>,
        message: String,
    },
    /// A type with no ABI representation.
    Unsupported(String),
    /// The codec traits the type doesn't implement.
    MissingTraits(Vec<&'static str>),
}

/// The fields of the msg variant `struct_` that fail the requirements of its
/// generated impls, with their indices and types.
fn field_abi_failures<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> Vec<(usize, TyId<'db>, FieldAbiFailure<'db>)> {
    field_abi_failures_evaluated(
        db,
        struct_,
        &mut EvidenceSink::escape(Escape::SameKeyRecordedElsewhere),
    )
}

/// `field_abi_failures`, adding to `evidence` the unsafe code that the
/// evaluations of the fields' ABI types used.
fn field_abi_failures_evaluated<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
    evidence: &mut EvidenceSink<'db>,
) -> Vec<(usize, TyId<'db>, FieldAbiFailure<'db>)> {
    let (Some(sol_ty), Some(abi_size_trait), Some(encode_trait), Some(decode_trait)) = (
        resolve_lib_type_path(db, struct_.scope(), "std::abi::Sol"),
        resolve_core_trait(db, struct_.scope(), &["abi", "AbiSize"]),
        resolve_core_trait(db, struct_.scope(), &["abi", "Encode"]),
        resolve_core_trait(db, struct_.scope(), &["abi", "Decode"]),
    ) else {
        return Vec::new();
    };

    let solve_cx = TraitSolveCx::new(db, struct_.scope());
    let adt = AdtRef::from(struct_).as_adt(db);
    struct_
        .field_tys(db)
        .into_iter()
        .map(|ty| ty.instantiate_identity())
        .enumerate()
        .filter_map(|(idx, field_ty)| {
            if field_ty.has_invalid(db) {
                return Some((idx, field_ty, FieldAbiFailure::ReportedElsewhere));
            }
            let source = instantiate_adt_field_source_for_concrete_demand(db, adt, 0, idx, &[]);
            let failure = match semantic_ty_to_abi_desc_evaluated(
                db,
                ConcreteTypeView::new(field_ty, source),
                evidence,
            ) {
                Err(AbiTypeError::Recursive(_)) => FieldAbiFailure::ReportedElsewhere,
                Err(AbiTypeError::InvalidConst { cause, message }) => {
                    FieldAbiFailure::InvalidConst { cause, message }
                }
                Err(AbiTypeError::Unsupported(reason)) => FieldAbiFailure::Unsupported(reason),
                Ok(_) => {
                    let traits: Vec<_> = [
                        ("AbiSize", abi_size_trait, vec![field_ty]),
                        ("Encode<Sol>", encode_trait, vec![field_ty, sol_ty]),
                        ("Decode<Sol>", decode_trait, vec![field_ty, sol_ty]),
                    ]
                    .into_iter()
                    .filter(|(_, trait_, args)| {
                        let goal = TraitInstId::new_simple(db, *trait_, args.clone());
                        matches!(
                            is_goal_satisfiable(db, solve_cx, goal),
                            GoalSatisfiability::UnSat(_)
                                | GoalSatisfiability::NeedsConfirmation { .. }
                        )
                    })
                    .map(|(name, ..)| name)
                    .collect();
                    if traits.is_empty() {
                        return None;
                    }
                    FieldAbiFailure::MissingTraits(traits)
                }
            };
            Some((idx, field_ty, failure))
        })
        .collect()
}

/// The unsafe code that checking the fields of the msg variant `struct_`
/// used: the evaluation of the `SolCompat` types of its fields, which the
/// check of the variant's fields and of its `sol("...")` signature make.
pub(crate) fn msg_variant_abi_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> PackageEvidence<'db> {
    let evidence = msg_variant_abi_evidence_cached(db, struct_);
    evidence.record_for_oracle(db);
    evidence
}

#[salsa::tracked(returns(copy))]
fn msg_variant_abi_evidence_cached<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> PackageEvidence<'db> {
    let mut evidence = EvidenceSink::for_query();
    field_abi_failures_evaluated(db, struct_, &mut evidence);
    evidence.finish(db)
}

/// The unsafe code that checking `item` used, when it is the variant struct of
/// a `msg` (`msg_variant_abi_evidence`).
pub(crate) fn msg_variant_item_abi_evidence<'db>(
    db: &'db dyn HirAnalysisDb,
    item: ItemKind<'db>,
) -> Option<PackageEvidence<'db>> {
    let ItemKind::Struct(struct_) = item else {
        return None;
    };
    let Some(ItemKind::Mod(mod_)) = struct_.scope().parent_item(db) else {
        return None;
    };
    is_msg_desugared_mod(db, mod_).then(|| msg_variant_abi_evidence(db, struct_))
}

/// Whether the generated impls of the msg variant `struct_` go undiagnosed,
/// because its fields are reported instead.
pub(crate) fn msg_variant_reported_at_source<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> bool {
    !field_abi_failures(db, struct_).is_empty()
}

fn check_variant_field_abi_requirements<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    struct_: Struct<'db>,
    variant_name: &str,
    diags: &mut Vec<Box<dyn DiagnosticVoucher + 'db>>,
    ty_diags: &mut Vec<FuncBodyDiag<'db>>,
) {
    for (idx, field_ty, failure) in field_abi_failures(db, struct_) {
        let ty = field_ty.pretty_print(db).to_string();
        let kind = match failure {
            FieldAbiFailure::ReportedElsewhere => continue,
            FieldAbiFailure::InvalidConst { cause, message } => {
                let span = struct_.span().fields().field(idx).ty().into();
                if let Some(diag) = diag_from_invalid_cause(span, &cause) {
                    ty_diags.push(diag.into());
                    continue;
                }
                MsgDiagnosticKind::UnsupportedAbiField {
                    ty,
                    reason: message,
                }
            }
            FieldAbiFailure::Unsupported(reason) => {
                MsgDiagnosticKind::UnsupportedAbiField { ty, reason }
            }
            FieldAbiFailure::MissingTraits(traits) => {
                MsgDiagnosticKind::MissingAbiTraits { ty, traits }
            }
        };

        let primary_range = msg_variant_field(db, top_mod, struct_, idx).map_or_else(
            || msg_variant_focus_range(db, top_mod, struct_, MsgDesugaredFocus::Selector),
            |field| {
                field
                    .ty()
                    .map_or(field.syntax().text_range(), |ty| ty.syntax().text_range())
            },
        );
        diags.push(Box::new(MsgDiagnostic {
            kind,
            file: top_mod.file(db),
            primary_range,
            secondary_range: None,
            variant_name: variant_name.to_string(),
        }));
    }
}

/// Checks the argument types declared in a variant's `sol("...")` selector
/// signature against the semantic ABI types of the variant's fields. Variants
/// whose selector is not a recoverable signature string (e.g. a plain integer
/// literal) are skipped; malformed signatures are reported here so they are
/// caught before the (wrong) keccak-derived selector is used.
fn check_variant_signature_types<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    struct_: Struct<'db>,
    variant_ty: TyId<'db>,
    variant_name: &str,
    diags: &mut Vec<Box<dyn DiagnosticVoucher + 'db>>,
) {
    let file = top_mod.file(db);

    let Some(signature) = get_variant_selector_info(db, variant_ty, struct_.scope()).signature
    else {
        return;
    };
    let parsed = match parse_function_signature(&signature) {
        Ok(parsed) => parsed,
        Err(reason) => {
            let range = msg_variant_focus_range(db, top_mod, struct_, MsgDesugaredFocus::Selector);
            diags.push(Box::new(MsgDiagnostic {
                kind: MsgDiagnosticKind::MalformedSignature { signature, reason },
                file,
                primary_range: range,
                secondary_range: None,
                variant_name: variant_name.to_string(),
            }) as _);
            return;
        }
    };

    let field_tys: Vec<_> = struct_
        .field_tys(db)
        .into_iter()
        .map(|ty| ty.instantiate_identity())
        .collect();

    if parsed.arg_types.len() != field_tys.len() {
        let range = msg_variant_focus_range(db, top_mod, struct_, MsgDesugaredFocus::Selector);
        diags.push(Box::new(MsgDiagnostic {
            kind: MsgDiagnosticKind::ArityMismatch {
                signature_arity: parsed.arg_types.len(),
                field_count: field_tys.len(),
            },
            file,
            primary_range: range,
            secondary_range: None,
            variant_name: variant_name.to_string(),
        }) as _);
        return;
    }

    let hir_fields = struct_.hir_fields(db).data(db);
    for (idx, (selector_ty, field_ty)) in parsed.arg_types.iter().zip(field_tys).enumerate() {
        let Ok(desc) = semantic_ty_to_abi_desc(db, field_ty) else {
            continue;
        };
        if &desc.canonical_type == selector_ty {
            continue;
        }

        let field_name = hir_fields
            .get(idx)
            .and_then(|field| field.name.to_opt())
            .map(|name| name.data(db).to_string())
            .unwrap_or_default();
        let range = msg_variant_field(db, top_mod, struct_, idx).map_or_else(
            || msg_variant_focus_range(db, top_mod, struct_, MsgDesugaredFocus::Selector),
            |field| field.syntax().text_range(),
        );
        diags.push(Box::new(MsgDiagnostic {
            kind: MsgDiagnosticKind::AbiTypeMismatch {
                selector_ty: selector_ty.clone(),
                field_name,
                field_abi_ty: desc.canonical_type,
                suggestion: suggested_fe_type_for_sol_type(selector_ty),
            },
            file,
            primary_range: range,
            secondary_range: None,
            variant_name: variant_name.to_string(),
        }) as _);
    }
}

fn msg_variant_field<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    struct_: Struct<'db>,
    field_idx: usize,
) -> Option<ast::RecordFieldDef> {
    let (msg_ptr, variant_idx) = msg_origin_for_variant_struct(db, struct_)?;
    let root = SyntaxNode::new_root(parse_file_impl(db, top_mod).root.clone());
    let msg_node = msg_ptr.to_node(&root);
    let variant = msg_node.variants()?.into_iter().nth(variant_idx)?;
    variant.params()?.into_iter().nth(field_idx)
}

fn msg_variant_structs<'db>(
    db: &'db dyn HirAnalysisDb,
    msg_mod: Mod<'db>,
) -> impl Iterator<Item = Struct<'db>> + 'db {
    msg_mod
        .children_non_nested(db)
        .filter_map(|item| match item {
            ItemKind::Struct(s) => Some(s),
            _ => None,
        })
}

fn msg_variant_focus_range<'db>(
    db: &'db dyn HirAnalysisDb,
    top_mod: TopLevelMod<'db>,
    struct_: Struct<'db>,
    focus: MsgDesugaredFocus,
) -> parser::TextRange {
    let Some((msg_ptr, variant_idx)) = msg_origin_for_variant_struct(db, struct_) else {
        return parser::TextRange::new(0.into(), 0.into());
    };

    let root = SyntaxNode::new_root(parse_file_impl(db, top_mod).root.clone());
    let msg_node = msg_ptr.to_node(&root);

    if !matches!(focus, MsgDesugaredFocus::Selector) {
        return msg_node.syntax().text_range();
    }

    let Some(variant) = msg_node
        .variants()
        .and_then(|v| v.into_iter().nth(variant_idx))
    else {
        return msg_node.syntax().text_range();
    };

    if let Some(attr_list) = variant.attr_list() {
        for attr in attr_list {
            if let ast::AttrKind::Normal(normal) = attr.kind()
                && let Some(path) = normal.path()
                && path.text() == "selector"
            {
                return attr.syntax().text_range();
            }
        }
    }

    variant
        .name()
        .map_or_else(|| variant.syntax().text_range(), |name| name.text_range())
}

fn msg_origin_for_variant_struct<'db>(
    db: &'db dyn HirAnalysisDb,
    struct_: Struct<'db>,
) -> Option<(parser::ast::AstPtr<ast::Msg>, usize)> {
    let HirOrigin::Desugared(DesugaredOrigin::Msg(msg)) = struct_.origin(db).clone() else {
        return None;
    };
    Some((msg.msg.clone(), msg.variant_idx?))
}
