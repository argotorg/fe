//! This module defines the diagnostics that salsa queries return, in
//! span-agnostic forms. All diagnostics stored in salsa-db should implement
//! [`DiagnosticVoucher`] which defines the conversion into
//! [`CompleteDiagnostic`].

use crate::analysis::{
    HirAnalysisDb,
    name_resolution::{
        diagnostics::{ImportDiag, PathResDiag},
        is_scope_visible_from,
    },
    ty::{
        AddressSpace,
        closure::func_item_callable_inst,
        diagnostics::{
            BodyDiag, CallConstraintDiagInfo, ContractFieldLayoutIssue, DefConflictError,
            ExportIssue, FuncBodyDiag, ImplDiag, KindParamIssue, MarkerPosition, MustUseSubject,
            MutabilityFix, ReadOnlyProvider, RevealedBy, TraitConstraintDiag,
            TraitImplConflictPrimary, TraitLowerDiag, TyDiagCollection, TyLowerDiag, VariadicIssue,
        },
        trait_def::TraitInstId,
        ty_check::{EffectParamOwner, EvaluationStop, RecordLike, RequirementFailure},
        ty_def::{BorrowKind, FamilyCon, Kind, PrimTy, TyBase, TyData, TyId, TyVarSort},
        ty_lower::collect_generic_params,
    },
};
use crate::{
    ParserError, SpannedHirDb,
    core::semantic::ZeroInvalidReason,
    hir_def::{
        AssocTyDecl, CallableDef, FieldIndex, Func, GenericParamOwner, ManualContractRootAttrError,
        ModeMarker, PathKind, Trait, TypeMode, params::FuncParamMode,
    },
    span::{DynLazySpan, LazySpan},
};
use common::diagnostics::{
    CompleteDiagnostic, DiagnosticPass, GlobalErrorCode, LabelStyle, Severity, Span, SpanKind,
    SubDiagnostic, cmp_complete_diagnostics,
};
use either::Either;
use itertools::Itertools;
use parser::TextRange;
use std::cmp::Ordering;

use common::file::File;

fn format_kind_mismatch<'db>(
    db: &dyn HirAnalysisDb,
    expected: &Kind<'db>,
    given: Option<&str>,
    actual: &Kind<'db>,
) -> String {
    if *actual == Kind::Const {
        return match given {
            Some(given) => format!(
                "expected `{}` kind, but `{given}` is a const value where a type is expected",
                expected.pretty_print(db),
            ),
            None => format!(
                "expected `{}` kind, but a const value is given",
                expected.pretty_print(db),
            ),
        };
    }
    let base = match given {
        Some(given) => format!(
            "expected `{}` kind, but `{given}` has `{}` kind",
            expected.pretty_print(db),
            actual.pretty_print(db),
        ),
        None => format!(
            "expected `{}` kind, but the given type has `{}` kind",
            expected.pretty_print(db),
            actual.pretty_print(db),
        ),
    };
    match expected.const_slot_mismatch_detail(db, actual, given) {
        Some(detail) => format!("{base}: {detail}"),
        None => base,
    }
}

fn pretty_print_ty_for_mismatch<'db>(db: &'db dyn SpannedHirAnalysisDb, ty: TyId<'db>) -> String {
    match ty.data(db) {
        TyData::TyVar(_) | TyData::TyParam(_) | TyData::TypeEval(_) => {
            ty.pretty_print(db).to_string()
        }
        TyData::AssocTy(assoc_ty) => {
            let self_ty = pretty_print_ty_for_mismatch(db, assoc_ty.trait_.self_ty(db));
            format!(
                "<{} as {}>::{}",
                self_ty,
                assoc_ty.trait_.as_predicate(db).pretty_print(db, false),
                assoc_ty.name.data(db)
            )
        }
        TyData::QualifiedTy(trait_inst) => {
            let self_ty = pretty_print_ty_for_mismatch(db, trait_inst.self_ty(db));
            format!("<{} as {}>", self_ty, trait_inst.pretty_print(db, false))
        }
        TyData::TyApp(_, _) => pretty_print_ty_app_for_mismatch(db, ty),
        TyData::TyBase(base) => match base {
            TyBase::Adt(adt) => adt
                .scope(db)
                .pretty_path(db)
                .unwrap_or_else(|| ty.pretty_print(db).to_string()),
            TyBase::Contract(contract) => contract
                .scope()
                .pretty_path(db)
                .unwrap_or_else(|| ty.pretty_print(db).to_string()),
            TyBase::Prim(_)
            | TyBase::Func(_)
            | TyBase::Closure(_)
            | TyBase::Shape(_)
            | TyBase::TypeVal(_) => ty.pretty_print(db).to_string(),
            TyBase::TraitFamily(family) => family.render(db, &family_path(db, *family), &[]),
        },
        TyData::ConstTy(_) => ty.pretty_print(db).to_string(),
        TyData::Never => "!".to_string(),
        TyData::Invalid(cause) => format!("invalid({})", cause.pretty_print(db)),
    }
}

/// The path of the trait of `family`, or its name where it has no path.
fn family_path<'db>(db: &'db dyn SpannedHirAnalysisDb, family: FamilyCon<'db>) -> String {
    family
        .trait_(db)
        .scope()
        .pretty_path(db)
        .unwrap_or_else(|| {
            family
                .trait_(db)
                .name(db)
                .to_opt()
                .map_or("<missing>".to_string(), |name| name.data(db).clone())
        })
}

fn pretty_print_ty_app_for_mismatch<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    ty: TyId<'db>,
) -> String {
    let (base, args) = ty.decompose_ty_app(db);
    match base.data(db) {
        // A trait family prints as the goal it stands for, with the trait by
        // its path.
        TyData::TyBase(TyBase::TraitFamily(family)) => {
            let filled: Vec<_> = args
                .iter()
                .map(|&arg| pretty_print_ty_for_mismatch(db, arg))
                .collect();
            family.render(db, &family_path(db, *family), &filled)
        }
        TyData::TyBase(TyBase::Prim(PrimTy::BorrowMut)) => {
            let Some(inner) = args.first().copied() else {
                return "mut <missing>".to_string();
            };
            format!("mut {}", pretty_print_ty_for_mismatch(db, inner))
        }
        TyData::TyBase(TyBase::Prim(PrimTy::BorrowRef)) => {
            let Some(inner) = args.first().copied() else {
                return "ref <missing>".to_string();
            };
            format!("ref {}", pretty_print_ty_for_mismatch(db, inner))
        }
        TyData::TyBase(TyBase::Prim(PrimTy::View)) => {
            let Some(inner) = args.first().copied() else {
                return "view <missing>".to_string();
            };
            format!("view {}", pretty_print_ty_for_mismatch(db, inner))
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Array)) => {
            let Some(elem) = args.first().copied() else {
                return "[<missing>; <missing>]".to_string();
            };
            let Some(len) = args.get(1).copied() else {
                return format!("[{}; <missing>]", pretty_print_ty_for_mismatch(db, elem));
            };
            format!(
                "[{}; {}]",
                pretty_print_ty_for_mismatch(db, elem),
                pretty_print_ty_for_mismatch(db, len)
            )
        }
        TyData::TyBase(TyBase::Prim(PrimTy::Tuple(_))) => {
            let mut rendered = String::from("(");
            if let Some((first, rest)) = args.split_first() {
                rendered.push_str(&pretty_print_ty_for_mismatch(db, *first));
                for arg in rest {
                    rendered.push_str(", ");
                    rendered.push_str(&pretty_print_ty_for_mismatch(db, *arg));
                }
            }
            rendered.push(')');
            rendered
        }
        _ => {
            let mut rendered = pretty_print_ty_for_mismatch(db, base);
            if let Some((first, rest)) = args.split_first() {
                rendered.push('<');
                rendered.push_str(&pretty_print_ty_for_mismatch(db, *first));
                for arg in rest {
                    rendered.push_str(", ");
                    rendered.push_str(&pretty_print_ty_for_mismatch(db, *arg));
                }
                rendered.push('>');
            }
            rendered
        }
    }
}

fn format_type_mismatch_message<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    expected: TyId<'db>,
    given: TyId<'db>,
) -> String {
    let expected_plain = expected.pretty_print(db);
    let given_plain = given.pretty_print(db);
    if expected_plain != given_plain {
        return format!("expected `{expected_plain}`, but `{given_plain}` is given");
    }

    let expected_detailed = pretty_print_ty_for_mismatch(db, expected);
    let given_detailed = pretty_print_ty_for_mismatch(db, given);
    if expected_detailed != given_detailed {
        return format!("expected `{expected_detailed}`, but `{given_detailed}` is given");
    }

    format!("expected `{expected_plain}`, but `{given_plain}` is given")
}

impl RequirementFailure<'_> {
    /// Why the requirement does not hold, as the use's label says it.
    pub(crate) fn message(self) -> &'static str {
        match self {
            Self::False => "condition evaluated to `false`",
            Self::Recursive => "recursive const requirement cannot establish itself",
            Self::Evaluation(EvaluationStop::DivisionByZero) => {
                "constant evaluation encountered division by zero"
            }
            Self::Evaluation(EvaluationStop::Overflow) => "constant evaluation overflowed",
            Self::Evaluation(EvaluationStop::StepLimit) => {
                "constant evaluation exceeded its step limit"
            }
            Self::Evaluation(EvaluationStop::RecursionLimit) => {
                "constant evaluation exceeded its recursion limit"
            }
            Self::Evaluation(EvaluationStop::RecursiveConst) => "recursive constant evaluation",
            Self::Evaluation(EvaluationStop::BodyCheck(_)) => {
                "constant evaluation runs a body that fails its analysis"
            }
            Self::NotEstablished => {
                "condition could not be established; the predicate must be a well-formed, \
                 evaluable bool"
            }
            Self::NotInstantiable => {
                "the condition could not be instantiated with these generic arguments"
            }
            Self::NoMatchingPremise => {
                "no matching const requirement in the caller after substitution"
            }
            Self::NotForwardable => {
                "symbolic forwarding of this expression is not supported; concrete evaluation \
                 is required"
            }
            Self::PartiallyAppliedRecord => {
                "partially applied records with const requirements are not supported; supply \
                 all arguments"
            }
            Self::PartiallyAppliedEnum => {
                "partially applied enums with const requirements are not supported; supply all \
                 arguments"
            }
        }
    }
}

fn const_requirement_diag(
    severity: Severity,
    primary: &crate::span::DynLazySpan<'_>,
    predicate: &crate::span::DynLazySpan<'_>,
    reason: &str,
    error_code: GlobalErrorCode,
    db: &dyn SpannedHirAnalysisDb,
) -> CompleteDiagnostic {
    let mut diag = primary_diag(
        severity,
        "const requirement is not satisfied",
        reason,
        primary.resolve(db),
        error_code,
    );
    diag.sub_diagnostics.push(SubDiagnostic::new(
        LabelStyle::Secondary,
        "required by this predicate".to_string(),
        predicate.resolve(db),
    ));
    diag
}

/// A const fault that a use reveals in a computation written elsewhere: the use
/// is primary, and the faulting computation keeps its own label.
fn revealed_const_fault(
    db: &dyn SpannedHirAnalysisDb,
    fault: &TyDiagCollection,
    use_label: &str,
    use_span: &crate::span::DynLazySpan,
    error_code: GlobalErrorCode,
) -> CompleteDiagnostic {
    revealed_const_fault_with_span(db, fault, use_label, use_span.resolve(db), error_code)
}

pub(crate) fn revealed_const_fault_with_span(
    db: &dyn SpannedHirAnalysisDb,
    fault: &TyDiagCollection,
    use_label: &str,
    use_span: Option<Span>,
    error_code: GlobalErrorCode,
) -> CompleteDiagnostic {
    let mut diag = fault.to_complete(db);
    for sub in &mut diag.sub_diagnostics {
        if sub.style == LabelStyle::Primary {
            sub.style = LabelStyle::Secondary;
        }
    }
    diag.sub_diagnostics.insert(
        0,
        SubDiagnostic::new(LabelStyle::Primary, use_label.into(), use_span),
    );
    diag.error_code = error_code;
    diag
}

/// A diagnostic whose only label is a primary one on `span`.
fn primary_diag(
    severity: Severity,
    message: impl Into<String>,
    label: impl Into<String>,
    span: Option<Span>,
    error_code: GlobalErrorCode,
) -> CompleteDiagnostic {
    CompleteDiagnostic::new(
        severity,
        message.into(),
        vec![SubDiagnostic::new(LabelStyle::Primary, label.into(), span)],
        vec![],
        error_code,
    )
}

/// A `core::meta::fail` report can pass through several constant evaluations
/// before reaching the diagnostic voucher. Resolve its locations only there.
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct UserReport<'db> {
    pub message: String,
    pub site: Option<DynLazySpan<'db>>,
    pub call_site: Option<DynLazySpan<'db>>,
}

impl UserReport<'_> {
    fn complete(
        &self,
        db: &dyn SpannedHirAnalysisDb,
        code: GlobalErrorCode,
        fallback: impl FnOnce(Option<&Span>) -> Option<Span>,
    ) -> CompleteDiagnostic {
        let call = self.call_site.as_ref().and_then(|s| s.resolve(db));
        let primary = self
            .site
            .as_ref()
            .and_then(|s| s.resolve(db))
            .or_else(|| fallback(call.as_ref()));
        let mut diag = primary_diag(Severity::Error, &self.message, &self.message, primary, code);
        Self::label(&mut diag, call, "reported here");
        diag
    }

    fn label(diag: &mut CompleteDiagnostic, span: Option<Span>, message: &str) {
        if let Some(span) = span
            && !diag
                .sub_diagnostics
                .iter()
                .any(|d| d.span.as_ref() == Some(&span))
        {
            diag.sub_diagnostics.push(SubDiagnostic::new(
                LabelStyle::Secondary,
                message.into(),
                Some(span),
            ));
        }
    }

    pub(crate) fn for_request(
        &self,
        db: &dyn SpannedHirAnalysisDb,
        key: &common::generation::RequestKey,
    ) -> CompleteDiagnostic {
        use common::generation::RequestKind;

        let request = db
            .workspace()
            .get(db, &key.file)
            .map(|file| Span::new(file, key.range, SpanKind::Original));
        let code = GlobalErrorCode::new(DiagnosticPass::TyCheck, 90);
        let mut diag = self.complete(db, code, |_| request.clone());
        let note = match key.kind {
            RequestKind::Module => "while expanding this generated module request",
            RequestKind::Derive => "while expanding this derive request",
        };
        Self::label(&mut diag, request, note);
        diag
    }
}

/// The label that says where to annotate the string literal a call waits on.
fn literal_label(
    db: &dyn SpannedHirAnalysisDb,
    literal: &Option<DynLazySpan<'_>>,
) -> Option<SubDiagnostic> {
    literal.as_ref().map(|literal| {
        SubDiagnostic::new(
            LabelStyle::Secondary,
            "the call waits for the type of this literal; annotate it as `String<N>` or `DynString`"
                .to_string(),
            literal.resolve(db),
        )
    })
}

fn cmp_trait_inst_by_name<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    a: &TraitInstId<'db>,
    b: &TraitInstId<'db>,
) -> Ordering {
    let a_name = a.def(db).name(db).unwrap().data(db);
    let b_name = b.def(db).name(db).unwrap().data(db);
    a_name
        .cmp(b_name)
        .then_with(|| {
            let a_self = a.self_ty(db).pretty_print(db).to_string();
            let b_self = b.self_ty(db).pretty_print(db).to_string();
            a_self.cmp(&b_self)
        })
        .then_with(|| qualifying_trait_path(db, *a).cmp(&qualifying_trait_path(db, *b)))
}

/// The trait with its type arguments, as written after `as` in `<T as Trait<A>>`.
/// Associated type bindings are left out: they are not part of the path.
fn qualifying_trait_path<'db>(db: &'db dyn SpannedHirAnalysisDb, inst: TraitInstId<'db>) -> String {
    inst.trait_ref(db).as_predicate(db).pretty_print(db, false)
}

/// A method's parameter type with its mode, or a product's parts with
/// theirs, where the method is used at `mode`.
fn format_method_param_ty<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    callable: CallableDef<'db>,
    param_idx: usize,
    ty: TyId<'db>,
    mode: Option<BorrowKind>,
) -> String {
    if let Some(product) = callable.param_product(db, param_idx, mode) {
        return product.skip_binder().pretty_print_product(db);
    }
    let ty = ty.pretty_print(db).to_string();
    let Some(param) = (match callable {
        CallableDef::Func(func) => func.params(db).nth(param_idx),
        CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) => None,
    }) else {
        return ty;
    };

    let mode = match param.mode_at(db, None) {
        _ if param.is_maybe_mut(db) => "mut? ",
        FuncParamMode::View => "",
        FuncParamMode::Mut => "mut ",
        FuncParamMode::Own if param.is_mut(db) => "mut own ",
        FuncParamMode::Own => "own ",
    };
    format!("{mode}{ty}")
}

fn format_call_constraint_source<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    required_by: &CallConstraintDiagInfo<'db>,
) -> String {
    let callable_name = required_by
        .callable_def
        .name(db)
        .map_or_else(|| "callable".to_string(), |name| name.data(db).to_string());
    format!("required by this bound on `{callable_name}`")
}

/// All diagnostics stored in salsa-db should implement
/// [`DiagnosticVoucher`] which defines the conversion into
/// [`CompleteDiagnostic`].
///
/// All types that implement `DiagnosticVoucher` must NOT have a span
/// information which invalidates cache in salsa-db. Instead of it, the all
/// information is given by [`SpannedHirDb`] to allow evaluating span lazily.
///
/// The reason why we use `DiagnosticVoucher` is that we want to evaluate span
/// lazily to avoid invalidating cache in salsa-db.
///
/// To obtain a span from HIR nodes in a lazy manner, it's recommended to use
/// `[LazySpan]`(crate::core::span::LazySpan) and types that implement `LazySpan`.
pub trait DiagnosticVoucher: Send + Sync {
    /// Makes a [`CompleteDiagnostic`].
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic;
}

impl DiagnosticVoucher for CompleteDiagnostic {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        self.clone()
    }
}

#[salsa::db]
pub trait SpannedHirAnalysisDb:
    salsa::Database + crate::HirDb + crate::SpannedHirDb + HirAnalysisDb
{
}

#[salsa::db]
impl<T> SpannedHirAnalysisDb for T where T: HirAnalysisDb + SpannedHirDb {}

pub fn format_diags<'a, D>(
    db: &dyn SpannedHirAnalysisDb,
    diags: impl IntoIterator<Item = &'a D>,
) -> String
where
    D: DiagnosticVoucher + 'a,
{
    use codespan_reporting::term::{
        self,
        termcolor::{BufferWriter, ColorChoice},
    };

    let writer = BufferWriter::stderr(ColorChoice::Never);
    let mut buffer = writer.buffer();
    let config = term::Config::default();

    let mut completes: Vec<_> = diags.into_iter().map(|diag| diag.to_complete(db)).collect();
    completes.sort_by(cmp_complete_diagnostics);

    for diag in completes {
        term::emit(
            &mut buffer,
            &config,
            &CsDbWrapper(db),
            &complete_to_cs(diag),
        )
        .expect("diagnostic render should succeed");
    }

    std::str::from_utf8(buffer.as_slice())
        .expect("diagnostic output is valid utf8")
        .to_string()
}

fn complete_to_cs(
    complete: CompleteDiagnostic,
) -> codespan_reporting::diagnostic::Diagnostic<File> {
    use codespan_reporting::diagnostic as cs_diag;

    let severity = match complete.severity {
        Severity::Error => cs_diag::Severity::Error,
        Severity::Warning => cs_diag::Severity::Warning,
        Severity::Note => cs_diag::Severity::Note,
    };
    let code = Some(complete.error_code.to_string());

    let labels = complete
        .sub_diagnostics
        .into_iter()
        .filter_map(|sub| {
            let span = sub.span?;
            let style = match sub.style {
                LabelStyle::Primary => cs_diag::LabelStyle::Primary,
                LabelStyle::Secondary => cs_diag::LabelStyle::Secondary,
            };
            Some(cs_diag::Label::new(style, span.file, span.range).with_message(sub.message))
        })
        .collect();

    cs_diag::Diagnostic {
        severity,
        code,
        message: complete.message,
        labels,
        notes: complete.notes,
    }
}

struct CsDbWrapper<'a>(pub &'a dyn SpannedHirAnalysisDb);

impl<'db> codespan_reporting::files::Files<'db> for CsDbWrapper<'db> {
    type FileId = File;
    type Name = &'db camino::Utf8Path;
    type Source = &'db str;

    fn name(
        &'db self,
        file_id: Self::FileId,
    ) -> Result<Self::Name, codespan_reporting::files::Error> {
        match file_id.path(self.0) {
            Some(path) => Ok(path.as_path()),
            None => Err(codespan_reporting::files::Error::FileMissing),
        }
    }

    fn source(
        &'db self,
        file_id: Self::FileId,
    ) -> Result<Self::Source, codespan_reporting::files::Error> {
        Ok(file_id.text(self.0))
    }

    fn line_index(
        &'db self,
        file_id: Self::FileId,
        byte_index: usize,
    ) -> Result<usize, codespan_reporting::files::Error> {
        let starts: Vec<_> = codespan_reporting::files::line_starts(file_id.text(self.0)).collect();
        Ok(starts
            .binary_search(&byte_index)
            .unwrap_or_else(|next_line| next_line - 1))
    }

    fn line_range(
        &'db self,
        file_id: Self::FileId,
        line_index: usize,
    ) -> Result<std::ops::Range<usize>, codespan_reporting::files::Error> {
        let line_starts: Vec<_> =
            codespan_reporting::files::line_starts(file_id.text(self.0)).collect();

        let start =
            *line_starts
                .get(line_index)
                .ok_or(codespan_reporting::files::Error::LineTooLarge {
                    given: line_index,
                    max: line_starts.len().saturating_sub(1),
                })?;

        let end = if line_index == line_starts.len().saturating_sub(1) {
            file_id.text(self.0).len()
        } else {
            *line_starts.get(line_index + 1).ok_or(
                codespan_reporting::files::Error::LineTooLarge {
                    given: line_index + 1,
                    max: line_starts.len().saturating_sub(1),
                },
            )?
        };

        Ok(std::ops::Range { start, end })
    }
}

// `ParseError` has span information, but this is not a problem because the
// parsing procedure itself depends on the file content, and thus span
// information.
impl DiagnosticVoucher for ParserError {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::Parse, 1);
        let span = Span::new(self.file, self.error.range(), SpanKind::Original);
        CompleteDiagnostic::new(
            Severity::Error,
            self.error.msg(),
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                self.error.label(),
                Some(span),
            )],
            vec![],
            error_code,
        )
    }
}

impl DiagnosticVoucher for crate::AttrMisuseError {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let span = Span::new(self.file, self.primary_range, SpanKind::Original);
        let target = if let Some(name) = &self.item_name {
            format!("{} `{}`", self.target, name)
        } else {
            self.target.to_string()
        };
        let attr = format!("#[{}]", self.attr_name);
        let (local_code, message, label) = match &self.kind {
            crate::AttrMisuseErrorKind::UnsupportedTarget { supported_targets } => (
                1,
                format!("unsupported `{attr}` attribute on {target}"),
                format!("`{attr}` is only supported on {supported_targets}"),
            ),
            crate::AttrMisuseErrorKind::InvalidForm { expected_form } => (
                2,
                format!("invalid `{attr}` attribute form on {target}"),
                format!("expected {expected_form}"),
            ),
            crate::AttrMisuseErrorKind::Duplicate => (
                3,
                format!("duplicate `{attr}` attribute on {target}"),
                format!("remove the extra `{attr}` attribute"),
            ),
            crate::AttrMisuseErrorKind::UnknownInRestrictedContext { expected_attrs } => (
                4,
                format!("unsupported `{attr}` attribute on {target}"),
                format!("expected {expected_attrs}"),
            ),
            crate::AttrMisuseErrorKind::Unknown { suggestion } => (
                8,
                format!("unknown attribute `{attr}` on {target}"),
                match suggestion {
                    Some(name) => format!("did you mean `#[{name}]`?"),
                    None => "the compiler does not recognize this attribute".to_string(),
                },
            ),
        };

        CompleteDiagnostic::new(
            Severity::Error,
            message,
            vec![SubDiagnostic::new(LabelStyle::Primary, label, Some(span))],
            vec![],
            GlobalErrorCode::new(DiagnosticPass::AttrMisuse, local_code),
        )
    }
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct ManualContractRootAttrDiag<'db> {
    pub(crate) func: Func<'db>,
    pub(crate) kind: ManualContractRootAttrError,
    pub(crate) attr_name: &'db str,
    pub(crate) source_idx: Option<usize>,
}

impl DiagnosticVoucher for ManualContractRootAttrDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let span = self
            .source_idx
            .and_then(|idx| self.func.span().attributes().attr(idx).resolve(db))
            .or_else(|| self.func.span().resolve(db));
        let target = match self.func.name(db).to_opt() {
            Some(name) => format!("fn `{}`", name.data(db)),
            None => "fn".to_string(),
        };
        let attr = format!("#[{}]", self.attr_name);
        let (local_code, message, label) = match self.kind {
            ManualContractRootAttrError::WrongTarget => (
                1,
                format!("unsupported `{attr}` attribute on {target}"),
                format!(
                    "`{attr}` is only supported on parameterless non-generic unit-returning free functions"
                ),
            ),
            ManualContractRootAttrError::InvalidForm => (
                2,
                format!("invalid `{attr}` attribute form on {target}"),
                format!("expected `#[{}(Name)]`", self.attr_name),
            ),
            ManualContractRootAttrError::Duplicate => (
                3,
                format!("duplicate `{attr}` attribute on {target}"),
                "remove the extra manual contract root attribute".to_string(),
            ),
        };

        CompleteDiagnostic::new(
            Severity::Error,
            message,
            vec![SubDiagnostic::new(LabelStyle::Primary, label, span)],
            vec![],
            GlobalErrorCode::new(DiagnosticPass::AttrMisuse, local_code),
        )
    }
}

impl DiagnosticVoucher for crate::FieldModifierError {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::FieldModifierErrorKind;

        let span = Span::new(self.file, self.primary_range, SpanKind::Original);
        let target = if let Some(name) = &self.field_name {
            format!("{} `{}`", self.field_kind, name)
        } else {
            self.field_kind.to_string()
        };

        let (local_code, message, label, notes) = match self.kind {
            FieldModifierErrorKind::UnsupportedMut => (
                5,
                format!("unsupported `mut` modifier on {target}"),
                "`mut` is only supported on contract fields".to_string(),
                vec!["remove `mut`, or move the field into a contract if it represents contract state"
                    .to_string()],
            ),
        };

        CompleteDiagnostic::new(
            Severity::Error,
            message,
            vec![SubDiagnostic::new(LabelStyle::Primary, label, Some(span))],
            notes,
            GlobalErrorCode::new(DiagnosticPass::AttrMisuse, local_code),
        )
    }
}

impl DiagnosticVoucher for crate::VariadicParamError {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let span = Span::new(self.file, self.primary_range, SpanKind::Original);
        let (local_code, message, label) = match self.kind {
            crate::VariadicParamErrorKind::OutsideExtern => (
                6,
                "`...` outside an `extern` function",
                "only an `extern` function takes variadic arguments",
            ),
            crate::VariadicParamErrorKind::NotLast => (
                7,
                "`...` must be the last parameter",
                "a parameter follows `...`",
            ),
        };
        CompleteDiagnostic::new(
            Severity::Error,
            message.to_string(),
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                label.to_string(),
                Some(span),
            )],
            vec![],
            GlobalErrorCode::new(DiagnosticPass::AttrMisuse, local_code),
        )
    }
}

impl DiagnosticVoucher for crate::MsgDiagnostic {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::MsgDiagnosticKind;

        let primary_span = Span::new(self.file, self.primary_range, SpanKind::Original);

        let (code, message, label, notes, secondary) = match &self.kind {
            MsgDiagnosticKind::Overflow => (
                1,
                format!(
                    "selector value overflows u32 for msg variant `{}`",
                    self.variant_name
                ),
                "selector value exceeds u32::MAX".to_string(),
                vec!["selector must be a u32 integer".to_string()],
                None,
            ),
            MsgDiagnosticKind::InvalidType => (
                2,
                format!(
                    "selector must be an integer for msg variant `{}`",
                    self.variant_name
                ),
                "expected integer literal".to_string(),
                vec!["use an integer literal like `#[selector = 0x01]`".to_string()],
                None,
            ),
            MsgDiagnosticKind::Missing => (
                3,
                format!("missing selector for msg variant `{}`", self.variant_name),
                "no #[selector] attribute found".to_string(),
                vec!["add a #[selector = <value>] attribute to the variant".to_string()],
                None,
            ),
            MsgDiagnosticKind::InvalidForm => (
                5,
                format!(
                    "invalid selector attribute form for msg variant `{}`",
                    self.variant_name
                ),
                "expected `#[selector = <value>]` form".to_string(),
                vec!["use `#[selector = 0x01]` instead of `#[selector(0x01)]`".to_string()],
                None,
            ),
            MsgDiagnosticKind::Duplicate {
                first_variant_name,
                selector,
            } => (
                4,
                "duplicate selector in msg block".to_string(),
                format!(
                    "`{}` has selector {:#010x} which conflicts with `{}`",
                    self.variant_name, selector, first_variant_name
                ),
                vec!["each variant in a msg block must have a unique selector".to_string()],
                self.secondary_range.map(|range| SubDiagnostic {
                    style: LabelStyle::Secondary,
                    message: format!(
                        "`{first_variant_name}` with selector {selector:#010x} declared here"
                    ),
                    span: Some(Span::new(self.file, range, SpanKind::Original)),
                }),
            ),
            MsgDiagnosticKind::AbiTypeMismatch {
                selector_ty,
                field_name,
                field_abi_ty,
                suggestion,
            } => (
                6,
                format!(
                    "selector declares `{selector_ty}` but field `{field_name}` has ABI type `{field_abi_ty}`"
                ),
                format!("expected a `{selector_ty}`-typed value"),
                suggestion
                    .iter()
                    .map(|suggestion| {
                        format!("`{suggestion}` decodes and encodes Solidity `{selector_ty}`")
                    })
                    .collect(),
                None,
            ),
            MsgDiagnosticKind::ArityMismatch {
                signature_arity,
                field_count,
            } => (
                7,
                format!(
                    "selector signature declares {signature_arity} argument(s) but msg variant `{}` has {field_count} field(s)",
                    self.variant_name
                ),
                "selector signature arity does not match the variant's fields".to_string(),
                vec![],
                None,
            ),
            MsgDiagnosticKind::MalformedSignature { signature, reason } => (
                9,
                format!(
                    "malformed selector signature `{signature}` for msg variant `{}`",
                    self.variant_name
                ),
                reason.clone(),
                vec![
                    "expected a canonical Solidity signature such as `transfer(address,uint256)`"
                        .to_string(),
                ],
                None,
            ),
            MsgDiagnosticKind::UnsupportedAbiField { ty, reason } => (
                8,
                format!(
                    "unsupported ABI field type in msg variant `{}`",
                    self.variant_name
                ),
                format!("`{ty}` cannot be represented in the Solidity ABI"),
                vec![reason.clone()],
                None,
            ),
            MsgDiagnosticKind::UnsupportedAbiReturn { ty, reason } => (
                8,
                format!(
                    "unsupported ABI return type in msg variant `{}`",
                    self.variant_name
                ),
                format!("`{ty}` cannot be represented in the Solidity ABI"),
                vec![reason.clone()],
                None,
            ),
            MsgDiagnosticKind::MissingAbiTraits { ty, traits } => (
                8,
                format!(
                    "message field does not satisfy ABI requirements in msg variant `{}`",
                    self.variant_name
                ),
                format!("`{ty}` does not satisfy `{}`", traits.iter().format("`, `")),
                vec![
                    "message fields must implement `AbiSize`, `Encode<Sol>`, and `Decode<Sol>`"
                        .to_string(),
                ],
                None,
            ),
        };

        let error_code = GlobalErrorCode::new(DiagnosticPass::MsgLower, code);

        let mut sub_diagnostics = vec![SubDiagnostic {
            style: LabelStyle::Primary,
            message: label,
            span: Some(primary_span),
        }];
        if let Some(sec) = secondary {
            sub_diagnostics.push(sec);
        }

        CompleteDiagnostic {
            severity: Severity::Error,
            message,
            sub_diagnostics,
            notes,
            error_code,
        }
    }
}

impl DiagnosticVoucher for crate::EventError {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::EventErrorKind;

        let primary_span = Span::new(self.file, self.primary_range, SpanKind::Original);

        let (code, message, label, notes) = match &self.kind {
            EventErrorKind::GenericEventStruct => (
                3,
                "`#[event]` structs must be non-generic".to_string(),
                "generics are not supported on `#[event]` structs".to_string(),
                vec!["remove generic parameters from the event struct".to_string()],
            ),
            EventErrorKind::TooManyIndexedFields { indexed_count } => (
                6,
                "too many indexed fields in event".to_string(),
                format!("EVM supports at most 3 indexed fields (found {indexed_count})"),
                vec!["remove `#[indexed]` from fields until there are at most 3".to_string()],
            ),
            EventErrorKind::IndexedDynamicField { ty } => (
                8,
                "indexed dynamic event fields are not supported".to_string(),
                format!("`{ty}` requires Solidity's special indexed-value hashing"),
                vec![
                    "remove `#[indexed]` from this field; dynamic event data is supported"
                        .to_string(),
                ],
            ),
            EventErrorKind::IndexedCompositeField { ty } => (
                9,
                "indexed composite event fields are not supported".to_string(),
                format!("`{ty}` requires Solidity's hashing of its encoding into the topic"),
                vec![
                    "remove `#[indexed]` from this field; arrays and `#[abi]` structs are supported as event data"
                        .to_string(),
                ],
            ),
        };

        let error_code = GlobalErrorCode::new(DiagnosticPass::EventLower, code);

        CompleteDiagnostic::new(
            Severity::Error,
            message,
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                label,
                Some(primary_span),
            )],
            notes,
            error_code,
        )
    }
}

impl DiagnosticVoucher for crate::AbiFieldDiagnostic {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::{AbiFieldContext, AbiFieldDiagnosticKind};

        let primary_span = Span::new(self.file, self.primary_range, SpanKind::Original);
        let (diagnostic_pass, field_context) = match self.context {
            AbiFieldContext::Event => (DiagnosticPass::EventLower, "an event"),
            AbiFieldContext::Error => (DiagnosticPass::ErrorLower, "a custom error"),
        };
        let code = match (self.kind, self.context) {
            (
                AbiFieldDiagnosticKind::Unsupported | AbiFieldDiagnosticKind::UnsupportedArray,
                AbiFieldContext::Event,
            ) => 7,
            (
                AbiFieldDiagnosticKind::Unsupported | AbiFieldDiagnosticKind::UnsupportedArray,
                AbiFieldContext::Error,
            ) => 4,
            (AbiFieldDiagnosticKind::MissingSolCompat, AbiFieldContext::Event) => 11,
            (AbiFieldDiagnosticKind::MissingSolCompat, AbiFieldContext::Error) => 7,
        };
        let ty = &self.ty;
        let (message, label, note) = match self.kind {
            AbiFieldDiagnosticKind::Unsupported => (
                "unsupported ABI field type",
                format!("`{ty}` is not supported as {field_context} field"),
                "tuples are not supported in event or custom error fields; use a struct type for grouped data"
                    .to_string(),
            ),
            AbiFieldDiagnosticKind::UnsupportedArray => (
                "unsupported ABI field type",
                format!("`{ty}` is not supported as {field_context} field"),
                "fixed-size arrays are not supported in event or custom error fields yet; use `std::abi::DynArray` for array data".to_string(),
            ),
            AbiFieldDiagnosticKind::MissingSolCompat => (
                "ABI field type has no Solidity type name",
                format!("`{ty}` does not implement `SolCompat`"),
                format!(
                    "the signature of {field_context} names the Solidity type of each field, which `std::abi::SolCompat` provides"
                ),
            ),
        };

        CompleteDiagnostic::new(
            Severity::Error,
            message.to_string(),
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                label,
                Some(primary_span),
            )],
            vec![note],
            GlobalErrorCode::new(diagnostic_pass, code),
        )
    }
}

impl DiagnosticVoucher for crate::ErrorDiagnostic {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::ErrorDiagnosticKind;

        let primary_span = Span::new(self.file, self.primary_range, SpanKind::Original);

        let (code, message, label, notes) = match &self.kind {
            ErrorDiagnosticKind::GenericErrorStruct => (
                3,
                "`#[error]` structs must be non-generic".to_string(),
                "generics are not supported on `#[error]` structs".to_string(),
                vec!["remove generic parameters from the error struct".to_string()],
            ),
            ErrorDiagnosticKind::EventErrorAttrConflict => (
                5,
                "`#[error]` cannot be combined with `#[event]`".to_string(),
                "`#[error]` conflicts with `#[event]` on the same struct".to_string(),
                vec!["split this into separate structs or remove one attribute".to_string()],
            ),
        };

        let error_code = GlobalErrorCode::new(DiagnosticPass::ErrorLower, code);

        CompleteDiagnostic::new(
            Severity::Error,
            message,
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                label,
                Some(primary_span),
            )],
            notes,
            error_code,
        )
    }
}

impl DiagnosticVoucher for crate::AbiStructDiagnostic {
    fn to_complete(&self, _db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        use crate::AbiStructDiagnosticKind;

        let (code, message, label, note) = match &self.kind {
            AbiStructDiagnosticKind::GenericStruct => (
                1,
                "`#[abi]` structs must be non-generic",
                "generics are not supported on `#[abi]` structs".to_string(),
                "remove generic parameters from the struct",
            ),
            AbiStructDiagnosticKind::AttrConflict => (
                2,
                "`#[abi]` cannot be combined with `#[event]` or `#[error]`",
                "this struct already gets an ABI encoding from `#[event]` or `#[error]`"
                    .to_string(),
                "remove `#[abi]`",
            ),
            AbiStructDiagnosticKind::UnsupportedFieldType { ty, missing } => (
                4,
                "unsupported `#[abi]` struct field type",
                format!(
                    "`{ty}` does not implement `{}`",
                    missing.iter().format("`, `")
                ),
                "`#[abi]` struct fields must implement `AbiSize`, `AbiSpan<Sol>`, `Encode<Sol>` and `Decode<Sol>`, as ABI types and other `#[abi]` structs do",
            ),
        };

        CompleteDiagnostic::new(
            Severity::Error,
            message.to_string(),
            vec![SubDiagnostic::new(
                LabelStyle::Primary,
                label,
                Some(Span::new(self.file, self.primary_range, SpanKind::Original)),
            )],
            vec![note.to_string()],
            GlobalErrorCode::new(DiagnosticPass::AbiStructLower, code),
        )
    }
}

pub trait LazyDiagnostic<'db> {
    fn to_complete(&self, db: &'db dyn SpannedHirAnalysisDb) -> CompleteDiagnostic;
}

impl DiagnosticVoucher for DefConflictError<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let mut items = self.0.iter();
        let first = items.next().unwrap();
        let name = first.name(db).unwrap().data(db);
        CompleteDiagnostic {
            severity: Severity::Error,
            message: format!("conflicting definitions of `{name}`",),
            sub_diagnostics: {
                let mut subs = vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("`{name}` is defined here"),
                    first.name_span().unwrap().resolve(db),
                )];
                subs.extend(items.map(|item| {
                    SubDiagnostic::new(
                        LabelStyle::Secondary,
                        format!("`{name}` is redefined here"),
                        item.name_span().unwrap().resolve(db),
                    )
                }));
                subs
            },
            notes: vec![],
            error_code: GlobalErrorCode::new(DiagnosticPass::TypeDefinition, 100),
        }
    }
}

impl DiagnosticVoucher for FuncBodyDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        match self {
            Self::Ty(diag) => diag.to_complete(db),
            Self::Body(diag) => diag.to_complete(db),
            Self::NameRes(diag) => diag.to_complete(db),
        }
    }
}

impl DiagnosticVoucher for TyDiagCollection<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        match self {
            Self::Ty(diag) => diag.to_complete(db),
            Self::PathRes(diag) => diag.to_complete(db),
            Self::Satisfiability(diag) => diag.to_complete(db),
            Self::TraitLower(diag) => diag.to_complete(db),
            Self::Impl(diag) => diag.to_complete(db),
        }
    }
}

impl DiagnosticVoucher for PathResDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::NameResolution, self.local_code());
        let severity = Severity::Error;
        match self {
            Self::Conflict(ident, conflicts) => {
                let ident = ident.data(db);
                let mut spans: Vec<_> = conflicts
                    .iter()
                    .filter_map(|span| span.resolve(db))
                    .collect();
                spans.sort_unstable();
                let mut spans = spans.into_iter();
                let mut diags = Vec::with_capacity(conflicts.len());
                diags.push(SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("`{ident}` is defined here"),
                    spans.next(),
                ));
                for sub_span in spans {
                    diags.push(SubDiagnostic::new(
                        LabelStyle::Secondary,
                        format!("`{ident}` is redefined here"),
                        Some(sub_span),
                    ));
                }

                CompleteDiagnostic {
                    severity,
                    message: format!("`{ident}` conflicts with other definitions"),
                    sub_diagnostics: diags,
                    notes: vec![],
                    error_code,
                }
            }

            Self::NotFound(prim_span, ident) => {
                let ident = ident.data(db);
                let span = prim_span.resolve(db).or_else(|| {
                    let top_mod = prim_span.top_mod(db)?;
                    Some(Span::new(
                        top_mod.file(db),
                        TextRange::new(0.into(), 0.into()),
                        SpanKind::NotFound,
                    ))
                });
                primary_diag(
                    severity,
                    format!("`{ident}` is not found"),
                    format!("`{ident}` is not found"),
                    span,
                    error_code,
                )
            }

            Self::MethodNotFound {
                primary,
                method_name,
                receiver,
            } => {
                let (recv_name, recv_ty, recv_kind) = match receiver {
                    Either::Left(ty) => (
                        ty.pretty_print(db),
                        Some(ty),
                        RecordLike::Type(*ty).kind_name(db),
                    ),
                    Either::Right(trait_) => {
                        let name = trait_.def(db).name(db).unwrap().data(db);
                        (name, None, "trait".to_string())
                    }
                };

                let method_str = method_name.data(db);
                let message =
                    format!("no method named `{method_str}` found for {recv_kind} `{recv_name}`");

                if let Some(ty) = recv_ty
                    && let Some(field_ty) = RecordLike::Type(*ty).record_field_ty(db, *method_name)
                {
                    return primary_diag(
                        Severity::Error,
                        message,
                        format!(
                            "field `{}` in `{}` has type `{}`",
                            method_str,
                            recv_name,
                            field_ty.pretty_print(db)
                        ),
                        primary.resolve(db),
                        error_code,
                    );
                }

                primary_diag(
                    Severity::Error,
                    message,
                    format!("method not found in `{recv_name}`"),
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::Invisible(prim_span, ident, span) => {
                let subject = ident.map_or_else(
                    || "computed type".to_owned(),
                    |id| format!("`{}`", id.data(db)),
                );

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("{subject} is not visible"),
                    span: prim_span.resolve(db),
                }];
                if let Some(span) = span {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("{subject} is defined here"),
                        span: span.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: format!("{subject} is not visible"),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::Ambiguous(prim_span, ident, candidates) => {
                let ident = ident.data(db);
                let mut diags = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{ident}` is ambiguous"),
                    span: prim_span.resolve(db),
                }];

                let mut cand_spans: Vec<_> = candidates
                    .iter()
                    .filter_map(|(span, from_implicit)| {
                        span.resolve(db).map(|resolved| (resolved, *from_implicit))
                    })
                    .collect();
                cand_spans.sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
                diags.extend(cand_spans.into_iter().enumerate().map(
                    |(i, (span, from_implicit))| {
                        let label = if from_implicit {
                            format!("candidate {} (from implicit import)", i + 1)
                        } else {
                            format!("candidate {}", i + 1)
                        };
                        SubDiagnostic::new(LabelStyle::Secondary, label, Some(span))
                    },
                ));

                CompleteDiagnostic {
                    severity,
                    message: format!("`{ident}` is ambiguous"),
                    sub_diagnostics: diags,
                    notes: vec![],
                    error_code,
                }
            }

            Self::AmbiguousAssociatedType {
                span,
                name,
                candidates,
            } => {
                let name = name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("associated type `{name}` is ambiguous"),
                    span: span.resolve(db),
                }];

                for (trait_inst, ty) in candidates {
                    let trait_def = trait_inst.def(db);
                    let trait_path = qualifying_trait_path(db, *trait_inst);
                    let span = |t: &Trait| t.span().name().resolve(db);
                    let span = span(&trait_def);

                    let msg = match ty.data(db) {
                        TyData::AssocTy(_) | TyData::Invalid(_) | TyData::Never => {
                            format!("candidate: `{trait_path}`")
                        }
                        _ => {
                            // Render as: candidate: <Self as Trait>::Name = Ty
                            let self_ty = trait_inst.self_ty(db).pretty_print(db);
                            let ty_str = ty.pretty_print(db);
                            format!("candidate: <{self_ty} as {trait_path}>::{name} = {ty_str}")
                        }
                    };

                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: msg,
                        span,
                    });
                }

                let (inst, _) = candidates
                    .iter()
                    .min_by(|(a, _), (b, _)| cmp_trait_inst_by_name(db, a, b))
                    .unwrap();
                let trait_path = qualifying_trait_path(db, *inst);
                let self_ty = inst.self_ty(db).pretty_print(db);
                let hint = format!(
                    "hint: specify the trait explicitly: `<{self_ty} as {trait_path}>::{name}`"
                );

                CompleteDiagnostic {
                    severity,
                    message: format!("ambiguous associated type `{name}`"),
                    sub_diagnostics,
                    notes: vec![hint],
                    error_code,
                }
            }

            Self::InfiniteBoundRecursion(span, msg) => primary_diag(
                severity,
                "infinite trait bound recursion",
                msg.to_string(),
                span.resolve(db),
                error_code,
            ),

            Self::InvalidPathSegment {
                span: prim_span,
                segment,
                defined_at,
            } => {
                let segment = *segment;
                let label = match segment.kind(db) {
                    PathKind::Ident { ident, .. } => ident
                        .to_opt()
                        .map_or_else(|| segment.pretty_print(db), |id| id.data(db).to_owned()),
                    PathKind::BoundItem { display, .. } => display.data(db).to_owned(),
                    PathKind::QualifiedType { type_, trait_ } => {
                        let ty = type_.pretty_print(db);
                        let trait_name = trait_.pretty_print(db);
                        format!("<{ty} as {trait_name}>")
                    }
                    PathKind::Type(type_) => {
                        let printed = type_.pretty_print(db);
                        if matches!(type_.data(db), crate::hir_def::TypeKind::Expr(_, _))
                            && (printed.starts_with("if ") || printed.starts_with("match "))
                        {
                            format!("({printed})")
                        } else {
                            printed
                        }
                    }
                };
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{label}` can't be used as a middle segment of a path"),
                    span: prim_span.resolve(db),
                }];

                if let Some(span) = defined_at {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{label}` is defined here"),
                        span: span.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: format!("`{label}` can't be used as a middle segment of a path"),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }

            Self::ExpectedType(prim_span, name, given_kind) => {
                let name = name.data(db);
                primary_diag(
                    severity,
                    "expected type item here",
                    format!("expected type here, but found {given_kind} `{name}`"),
                    prim_span.resolve(db),
                    error_code,
                )
            }

            Self::ExpectedTrait(prim_span, name, given_kind) => {
                let name = name.data(db);
                primary_diag(
                    Severity::Error,
                    "expected trait item here",
                    format!("expected trait here, but found {given_kind} `{name}`"),
                    prim_span.resolve(db),
                    error_code,
                )
            }

            Self::ExpectedValue(prim_span, name, given_kind) => {
                let name = name.data(db);
                primary_diag(
                    Severity::Error,
                    "expected value here",
                    format!("expected value here, but found {given_kind} `{name}`"),
                    prim_span.resolve(db),
                    error_code,
                )
            }

            Self::ArgNumMismatch {
                span,
                ident,
                expected,
                given,
            } => primary_diag(
                Severity::Error,
                format!(
                    "incorrect number of generic arguments for `{}`; expected {expected}, given {given}",
                    ident.data(db)
                ),
                format!("expected {expected} arguments, but {given} were given"),
                span.resolve(db),
                error_code,
            ),

            Self::ArgKindMismatch {
                span,
                ident,
                expected,
                given,
            } => {
                let given_display = given.pretty_print(db);
                primary_diag(
                    Severity::Error,
                    format!("invalid type argument kind for `{}`", ident.data(db)),
                    format_kind_mismatch(db, expected, Some(given_display), given.kind(db)),
                    span.resolve(db),
                    error_code,
                )
            }

            Self::ArgTypeMismatch {
                span,
                ident,
                expected,
                given,
            } => {
                let (header, message) = match (expected, given) {
                    (Some(exp), Some(giv)) => (
                        format!("const type mismatch for `{}`", ident.data(db)),
                        format!(
                            "expected `{}`, given `{}`",
                            exp.pretty_print(db),
                            giv.pretty_print(db)
                        ),
                    ),

                    (Some(exp), None) => (
                        format!("const generic argument expected for `{}`", ident.data(db),),
                        format!("expected const argument of type `{}`", exp.pretty_print(db)),
                    ),
                    (None, Some(giv)) => (
                        "unexpected const generic argument".to_string(),
                        format!(
                            "expected type generic argument, given const `{}`",
                            giv.pretty_print(db)
                        ),
                    ),
                    (None, None) => (
                        "invalid const argument".to_string(),
                        "unexpected const argument".to_string(),
                    ),
                };
                primary_diag(
                    Severity::Error,
                    header,
                    message,
                    span.resolve(db),
                    error_code,
                )
            }

            Self::TypeMustBeKnown(span) => primary_diag(
                Severity::Error,
                "type must be known here",
                "type must be known here",
                span.resolve(db),
                error_code,
            ),

            Self::AmbiguousInherentMethod {
                primary,
                method_name,
                candidates,
            } => {
                let method_name = method_name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{method_name}` is ambiguous"),
                    span: primary.resolve(db),
                }];

                for cand in candidates {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{method_name}` is defined here"),
                        span: cand.name_span().resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "ambiguous method".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::AmbiguousTrait {
                primary,
                method_name,
                trait_insts,
            } => {
                let method_name = method_name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{method_name}` is ambiguous"),
                    span: primary.resolve(db),
                }];

                // Name-resolution flavor: sort lexicographically by printed trait name
                let mut sorted: Vec<_> = trait_insts.iter().copied().collect();
                sorted.sort_by_key(|inst| inst.pretty_print(db, false));
                for inst in sorted.into_iter().rev() {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!(
                            "candidate: `{}::{method_name}`",
                            inst.pretty_print(db, false)
                        ),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "multiple trait candidates found".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::InvisibleAmbiguousTrait { primary, traits } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message:
                        "consider importing one of the following traits into the scope to resolve the ambiguity"
                            .to_string(),
                    span: primary.resolve(db),
                }];

                for trait_ in traits {
                    if let Some(path) = trait_.scope().pretty_path(db) {
                        sub_diagnostics.push(SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`use {path}`"),
                            span: primary.resolve(db),
                        });
                    }
                }

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "trait is not in the scope".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::AmbiguousAssociatedConst {
                primary,
                name,
                trait_insts,
            } => {
                let const_name = name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{const_name}` is ambiguous"),
                    span: primary.resolve(db),
                }];

                // Candidate labels at the trait declarations
                for inst in trait_insts {
                    let trait_def = inst.def(db);
                    let trait_path = qualifying_trait_path(db, *inst);
                    let trait_name_span = trait_def.span().name().resolve(db);
                    let self_ty = inst.self_ty(db).pretty_print(db);
                    let msg = format!("candidate: `<{self_ty} as {trait_path}>::{const_name}`");
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: msg,
                        span: trait_name_span,
                    });
                }

                let inst = trait_insts
                    .iter()
                    .min_by(|a, b| cmp_trait_inst_by_name(db, a, b))
                    .unwrap();
                let trait_path = qualifying_trait_path(db, *inst);
                let self_ty = inst.self_ty(db).pretty_print(db);
                let hint = format!(
                    "hint: specify the trait explicitly: `<{self_ty} as {trait_path}>::{const_name}`"
                );

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "multiple trait candidates found".to_string(),
                    sub_diagnostics,
                    notes: vec![hint],
                    error_code,
                }
            }
        }
    }
}

impl DiagnosticVoucher for ImportDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(
            DiagnosticPass::NameResolution,
            match self {
                ImportDiag::Conflict(..) => 1,
                ImportDiag::NotFound(..) => 2,
                ImportDiag::Invisible(..) => 3,
                ImportDiag::Ambiguous(..) => 4,
                ImportDiag::InvalidPathSegment(..) => 5,
            },
        );
        let severity = Severity::Error;
        match self {
            ImportDiag::Conflict(ident, conflicts) => {
                let ident = ident.data(db);
                let mut spans: Vec<_> = conflicts
                    .iter()
                    .filter_map(|span| span.resolve(db))
                    .collect();
                spans.sort_unstable();
                let mut spans = spans.into_iter();
                let mut diags = Vec::with_capacity(conflicts.len());
                diags.push(SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("`{ident}` is defined here"),
                    spans.next(),
                ));
                for sub_span in spans {
                    diags.push(SubDiagnostic::new(
                        LabelStyle::Secondary,
                        format!("`{ident}` is redefined here"),
                        Some(sub_span),
                    ));
                }

                CompleteDiagnostic {
                    severity,
                    message: format!("`{ident}` conflicts with other definitions"),
                    sub_diagnostics: diags,
                    notes: vec![],
                    error_code,
                }
            }
            ImportDiag::NotFound(prim_span, ident) => {
                let ident = ident.data(db);
                primary_diag(
                    severity,
                    format!("`{ident}` is not found"),
                    format!("`{ident}` is not found"),
                    prim_span.resolve(db),
                    error_code,
                )
            }
            ImportDiag::Invisible(prim_span, ident, span) => {
                let ident = ident.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{ident}` is not visible"),
                    span: prim_span.resolve(db),
                }];
                if let Some(span) = span {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{ident}` is defined here"),
                        span: span.resolve(db),
                    });
                }
                CompleteDiagnostic {
                    severity,
                    message: format!("`{ident}` is not visible"),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            ImportDiag::Ambiguous(prim_span, ident, candidates) => {
                let ident = ident.data(db);
                let mut diags = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{ident}` is ambiguous"),
                    span: prim_span.resolve(db),
                }];
                let mut cand_spans: Vec<_> = candidates
                    .iter()
                    .filter_map(|span| span.resolve(db))
                    .collect();
                cand_spans.sort_unstable();
                diags.extend(cand_spans.into_iter().enumerate().map(|(i, span)| {
                    SubDiagnostic::new(
                        LabelStyle::Secondary,
                        format!("candidate {}", i + 1),
                        Some(span),
                    )
                }));
                CompleteDiagnostic {
                    severity,
                    message: format!("`{ident}` is ambiguous"),
                    sub_diagnostics: diags,
                    notes: vec![],
                    error_code,
                }
            }
            ImportDiag::InvalidPathSegment(prim_span, name, res_span) => {
                let name = name.data(db);
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{name}` can't be used as a middle segment of a path"),
                    span: prim_span.resolve(db),
                }];
                if let Some(span) = res_span {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{name}` is defined here"),
                        span: span.resolve(db),
                    });
                }
                CompleteDiagnostic {
                    severity,
                    message: format!("`{name}` can't be used as a middle segment of a path"),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }
        }
    }
}

impl DiagnosticVoucher for TyLowerDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::TypeDefinition, self.local_code());
        match self {
            Self::ViewTypeMode { span, ty, mode } => primary_diag(
                Severity::Error,
                format!("`{}` is a `#[view]` type", ty.pretty_print(db)),
                format!("a `#[view]` type cannot be {mode}"),
                span.resolve(db),
                error_code,
            ),

            Self::CompileTimeOnlyType { span, ty, shape: crate::analysis::ty::adt_def::RuntimeShape::LimitExceeded, .. } => primary_diag(
                Severity::Error,
                format!("runtime shape traversal limit exceeded for `{}`", ty.pretty_print(db)),
                "could not verify the runtime representation of this type".to_string(),
                span.resolve(db), error_code,
            ),
            Self::CompileTimeOnlyType { span, ty, position, .. } => primary_diag(
                Severity::Error,
                format!("`{}` is a compile-time-only type", ty.pretty_print(db)),
                format!("a compile-time-only type cannot be {position}"),
                span.resolve(db),
                error_code,
            ),

            Self::RootEffectTypeInValuePosition { span, ty, position } => primary_diag(
                Severity::Error,
                format!("`{}` is a target root provider type", ty.pretty_print(db)),
                format!("a target root provider type cannot be {position}"),
                span.resolve(db),
                error_code,
            ),

            Self::GpuU64RequiresCapability { span } => primary_diag(
                Severity::Error,
                "`u64` is not available on the `gpu` target without `std::root::U64`".to_string(),
                "bare `u64` requires the `std::root::U64` root capability on `gpu`".to_string(),
                span.resolve(db),
                error_code,
            ),

            Self::StateOnlyValue {
                span,
                ty,
                collection,
                position,
            } => {
                let ty_name = ty.pretty_print(db);
                let collection_name = collection.pretty_print(db);
                let mut diag = primary_diag(
                    Severity::Error,
                    format!("`{ty_name}` is state-only"),
                    format!("a state-only type cannot be {position}"),
                    span.resolve(db),
                    error_code,
                );
                diag.notes.push(match (collection.pin(db), ty == collection) {
                    (Some(space), true) => format!(
                        "`{ty_name}` is pinned to {} by its `Pinned` implementation",
                        space.pretty()
                    ),
                    (Some(space), false) => format!(
                        "`{ty_name}` holds `{collection_name}`, which is pinned to {}",
                        space.pretty()
                    ),
                    (None, true) => {
                        format!("`{ty_name}` is pinned to a state space for some of its parameters")
                    }
                    (None, false) => format!(
                        "`{ty_name}` holds `{collection_name}`, which is pinned to a state space for some of its parameters"
                    ),
                });
                diag.notes.push(
                    "a state-only type lives at its place in storage or transient storage; name it with an access, such as `let m = mut store.balances`, or pass it as a `mut` or view parameter".into(),
                );
                diag
            }

            Self::ModeNotType(span) => primary_diag(
                Severity::Error,
                "`ref` and `mut` are not types",
                "modes are only allowed on parameters and in projection returns",
                span.resolve(db),
                error_code,
            ),

            Self::ShapeWithoutMode(span) => primary_diag(
                Severity::Error,
                "an associated shape needs a mode here",
                "write `<ref>` or `<mut>` after it, as in `D::Step<ref>`; only a `mut?` item's own signature names one without",
                span.resolve(db),
                error_code,
            ),

            Self::ModeArgNotShape(span) => primary_diag(
                Severity::Error,
                "a mode argument names an associated shape's mode",
                "only an associated shape takes `ref` or `mut`, as in `D::Step<ref>`",
                span.resolve(db),
                error_code,
            ),

            Self::NamedKindInType(span) => primary_diag(
                Severity::Error,
                "named kinds are unsupported in `Type`",
                "use a concrete kind here",
                span.resolve(db),
                error_code,
            ),
            Self::KindArgOutsideType(span) => primary_diag(
                Severity::Error,
                "kind arguments are only allowed on `Type`",
                "use a kind argument in `Type<K>`",
                span.resolve(db),
                error_code,
            ),
            Self::InferArgOutsideCall(span) => primary_diag(
                Severity::Error,
                "`_` is only allowed as a call's generic argument",
                "`_` stands for a whole generic argument of a call, as in `f<_, u8>(x)`",
                span.resolve(db),
                error_code,
            ),

            Self::AssocBindingNotOnTrait(span) => primary_diag(
                Severity::Error,
                "an associated type binding names a trait's associated type",
                "only a trait takes a binding, as in `T: Tr<Item = u8>`",
                span.resolve(db),
                error_code,
            ),

            Self::ModeOnProduct { span, shape } => {
                let (message, label) = if *shape {
                    (
                        "an associated shape carries its own modes",
                        "remove the mode before it: the shape is named at its mode, as `D::Step<ref>`",
                    )
                } else {
                    (
                        "a product's parts carry its modes",
                        "remove the mode before it: each part takes its own",
                    )
                };
                primary_diag(Severity::Error, message, label, span.resolve(db), error_code)
            }

            Self::ProductReceiver(span) => primary_diag(
                Severity::Error,
                "a receiver cannot be a product",
                "`self` takes one mode: `self`, `mut self` or `own self`",
                span.resolve(db),
                error_code,
            ),

            Self::ProductParamNotDestructured { span, closure } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "a product parameter must be destructured".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "its parts are passed apart, which no single name holds".to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![if *closure {
                    "bind each part: `|(i, ref x)| ..`".to_string()
                } else {
                    "bind each part: `_ (i, ref x): (own usize, ref T)`".to_string()
                }],
                error_code,
            },

            Self::DestructuredParamWithoutBody(span) => CompleteDiagnostic {
                severity: Severity::Error,
                message: "a parameter pattern needs a body to bind it".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this function has no body".to_string(),
                    span: span.resolve(db),
                }],
                notes: vec!["name the parameter instead: `_ x: T`".to_string()],
                error_code,
            },

            Self::InvalidCAbi {
                span,
                ty,
                mutable,
                exported,
            } => {
                let prefix = if *mutable { "mut " } else { "" };
                let kind = if *exported {
                    "an `#[unsafe(export)]`"
                } else {
                    "an `extern`"
                };
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("{kind} function cannot pass this type to or from C"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{prefix}{}` has no C form", ty.pretty_print(db)),
                        span: span.resolve(db),
                    }],
                    notes: vec![
                        "C functions take and return `i32`, `u32`, `i64`, `u64`, `isize`, `usize` \
                         and raw pointers, and may return nothing"
                            .to_string(),
                    ],
                    error_code,
                }
            }
            Self::InvalidVariadic { span, issue } => {
                let (message, label) = match issue {
                    VariadicIssue::NotNative => (
                        "a variadic `extern` function is only supported on the native target",
                        "variadic arguments",
                    ),
                    VariadicIssue::Generic => (
                        "a variadic `extern` function cannot be generic",
                        "generic parameters",
                    ),
                    VariadicIssue::Effects => (
                        "a variadic `extern` function cannot take effects",
                        "effects",
                    ),
                    VariadicIssue::Const => (
                        "a variadic `extern` function cannot be `const`",
                        "`const`",
                    ),
                };
                primary_diag(
                    Severity::Error,
                    message,
                    label,
                    span.resolve(db),
                    error_code,
                )
            }
            Self::InvalidMainReturn { span, ty } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "a native `main` must return `i32` or nothing".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`main` returns `{}`", ty.pretty_print(db)),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "the `i32` is the process's exit status, and a `main` that returns nothing \
                     exits with 0"
                        .to_string(),
                ],
                error_code,
            },
            Self::InvalidExport { span, issue } => {
                let (message, label, note) = match issue {
                    ExportIssue::NotPub => (
                        "an `#[unsafe(export)]` function must be `pub`",
                        "this function is not `pub`",
                        None,
                    ),
                    ExportIssue::Generic => (
                        "an `#[unsafe(export)]` function cannot be generic",
                        "generic parameters",
                        Some("a C caller or WebAssembly host supplies no generic arguments: export a function for each one"),
                    ),
                    ExportIssue::Effects => (
                        "an `#[unsafe(export)]` function cannot take effects",
                        "effects",
                        Some("a C caller provides no effects: provide them in the body with `with`; a WebAssembly export takes those of `std::wasm::Host`"),
                    ),
                };
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: message.to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: label.to_string(),
                        span: span.resolve(db),
                    }],
                    notes: note.into_iter().map(str::to_string).collect(),
                    error_code,
                }
            }

            Self::MaybeMutBound(span) => primary_diag(
                Severity::Error,
                "`mut?` bound of an item without a mode",
                "only a function or an implementation is used at a mode",
                span.resolve(db),
                error_code,
            ),

            Self::DuplicateAssocBinding {
                span,
                first,
                name,
                mode,
            } => {
                let mode = match mode {
                    Some(TypeMode::Ref) => "<ref>",
                    Some(TypeMode::Mut) => "<mut>",
                    _ => "",
                };
                let name = format!("{}{mode}", name.data(db));
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("`{name}` is bound more than once"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{name}` is bound again here"),
                            span: span.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`{name}` is first bound here"),
                            span: first.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::UnknownAssocBinding {
                span,
                name,
                trait_,
                declared_by,
                shape,
            } => {
                let kind = if *shape { "shape" } else { "type" };
                let trait_name = |trait_: Trait<'_>| {
                    trait_
                        .name(db)
                        .to_opt()
                        .map_or_else(|| "<missing>".to_string(), |name| name.data(db).to_string())
                };
                let name = name.data(db);
                let trait_label = trait_name(*trait_);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("`{trait_label}` has no associated {kind} `{name}`"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{name}` is not declared by `{trait_label}`"),
                        span: span.resolve(db),
                    }],
                    notes: declared_by
                        .iter()
                        .map(|declared_by| {
                            let declared_by = trait_name(*declared_by);
                            format!("`{name}` is declared by `{declared_by}`; bind it on that trait")
                        })
                        .collect(),
                    error_code,
                }
            }

            Self::MaybeMutInShape(span) => primary_diag(
                Severity::Error,
                "`mut?` in a shape argument",
                "a shape's modes are concrete: write `ref` or `mut`",
                span.resolve(db),
                error_code,
            ),

            Self::MisplacedSpread(span) => primary_diag(
                Severity::Error,
                "a spread parameter is a trait method declaration's last",
                "`..A` spreads a shape's parameters in a bodiless trait method",
                span.resolve(db),
                error_code,
            ),

            Self::SpreadOfNonShape { span, ty } => primary_diag(
                Severity::Error,
                format!("`{}` is not a shape", ty.pretty_print(db)),
                "a spread takes the parameters of a shape parameter, `..A` with `shape A`",
                span.resolve(db),
                error_code,
            ),

            Self::MaybeMutRowEffect { span, entry } => {
                let (message, label) = if *entry {
                    ("`mut?` on a row", "a row's effects carry their own modes")
                } else {
                    (
                        "`mut?` effect of a row",
                        "a row has no mode: only a function is used at a mode",
                    )
                };
                primary_diag(Severity::Error, message, label, span.resolve(db), error_code)
            }

            Self::EffectKeyNamedTwice { span, first, key } => {
                let key = key.pretty_print(db);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("effect `{key}` is required twice"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{key}` is required again here"),
                            span: span.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`{key}` is first required here"),
                            span: first.resolve(db),
                        },
                    ],
                    notes: vec![
                        "an effect is identified by its key, and a caller provides one value per key"
                            .to_string(),
                    ],
                    error_code,
                }
            }

            Self::EffectNameBoundTwice { span, first, name } => {
                let name = name.data(db);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("`{name}` is bound by more than one effect"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{name}` is bound again here"),
                            span: span.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`{name}` is first bound here"),
                            span: first.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::FamilyNonPlainConstParam {
                span,
                trait_,
                param_idx,
                param,
            } => {
                let trait_label = trait_
                    .name(db)
                    .to_opt()
                    .map_or_else(|| "<missing>".to_string(), |name| name.data(db).to_string());
                let param_label = param.map_or_else(
                    || "a const parameter".to_string(),
                    |name| format!("const parameter `{}`", name.data(db)),
                );
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{trait_label}` has {param_label} whose type is not a primitive, non-generic struct or enum, or plain type alias"
                    ),
                    span: span.resolve(db),
                }];
                let param_view = GenericParamOwner::Trait(*trait_).param_view(db, *param_idx);
                let param_span = param_view
                    .span()
                    .into_const_param()
                    .ty()
                    .resolve(db)
                    .or_else(|| param_view.span().resolve(db));
                if param_span.is_some() {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("type of {param_label} is declared here"),
                        span: param_span,
                    });
                }
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "a family of a trait whose const parameter type is not a plain type is not supported yet"
                        .to_string(),
                    sub_diagnostics,
                    notes: vec![
                        "const parameter types that need evaluation are not yet supported in trait families (argotorg/fe#2126)"
                            .to_string(),
                    ],
                    error_code,
                }
            }

            Self::MaybeMutWithoutResult(span) => CompleteDiagnostic {
                severity: Severity::Error,
                message: "a `mut?` function's result needs a `mut?` part".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "nothing this function returns is `mut?`".to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "a call is at `mut` only when a use of its result asks for `mut`, so this function's `mut` body would never run"
                        .to_string(),
                ],
                error_code,
            },

            Self::ExpectedStarKind(span) => {
                // find expected ty name, num of generic args, etc
                primary_diag(
                    Severity::Error,
                    "expected `*` kind in this context",
                    "expected `*` kind here",
                    span.resolve(db),
                    error_code,
                )
            }

            Self::InvalidTypeArgKind {
                span,
                given,
                expected,
            } => {
                let msg = if let Some(expected) = expected {
                    let arg_kind = given.kind(db);
                    debug_assert!(!expected.does_match(arg_kind));

                    let given_display = (!given.has_invalid(db)).then(|| given.pretty_print(db));
                    format_kind_mismatch(db, expected, given_display.map(String::as_str), arg_kind)
                } else {
                    "too many generic arguments".to_string()
                };

                primary_diag(
                    Severity::Error,
                    "invalid type argument kind",
                    msg,
                    span.resolve(db),
                    error_code,
                )
            }

            Self::TooManyGenericArgs {
                span,
                expected,
                given,
            } => primary_diag(
                Severity::Error,
                format!("too many generic args; expected {expected}, given {given}"),
                format!("expected {expected} arguments, but {given} were given"),
                span.resolve(db),
                error_code,
            ),

            // TODO: add hint about indirection (eg *T)
            Self::RecursiveType(cycle) | Self::GrowingRecursiveType(cycle) => {
                let growing = matches!(self, Self::GrowingRecursiveType(_));
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: if growing {
                        "recursive type grows without bound"
                    } else {
                        "recursive type definition"
                    }
                    .to_string(),
                    sub_diagnostics: {
                        let head = cycle.first().unwrap();
                        let mut subs = vec![SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "recursive type definition here".to_string(),
                            span: head.adt.adt_ref(db).name_span(db).resolve(db),
                        }];
                        subs.extend(cycle.iter().map(|m| SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "recursion occurs here".to_string(),
                            span: m.adt.variant_ty_span(db, m.field_idx, m.ty_idx).resolve(db),
                        }));
                        subs
                    },
                    notes: if growing {
                        vec![
                            "each pass through this recursion can grow a type argument, so the type can refer to infinitely many distinct types"
                                .to_string(),
                        ]
                    } else {
                        vec![]
                    },
                    error_code,
                }
            }
            Self::UnboundTypeAliasParam {
                span,
                alias,
                n_given_args: _,
            } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "all type parameters of type alias must be given".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: {
                            use crate::hir_def::GenericParamOwner;
                            let n_params = GenericParamOwner::TypeAlias(*alias).params(db).count();
                            format!("expected at least {n_params} arguments here")
                        },
                        span: span.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "type alias defined here".to_string(),
                        span: alias.span().resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::TypeAliasCycle { cycle } => {
                let mut cycle = cycle.clone();
                cycle.sort_by_key(|a| a.span().resolve(db));

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "type alias cycle".to_string(),
                    sub_diagnostics: {
                        let mut iter = cycle.iter();
                        let mut labels = vec![SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "cycle happens here".to_string(),
                            span: iter.next_back().unwrap().span().ty().resolve(db),
                        }];
                        labels.extend(iter.map(|type_alias| SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "type alias defined here".to_string(),
                            span: type_alias.span().alias().resolve(db),
                        }));
                        labels
                    },
                    notes: vec![],
                    error_code,
                }
            }

            Self::StringTooLarge { span, max, given } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "string type exceeds inline capacity".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`String<{given}>` exceeds the inline limit of `String<{max}>`"),
                    span: span.resolve(db),
                }],
                notes: vec![format!(
                    "a `String<N>` packs its bytes into one word, so it holds at most {max} bytes; use `DynString` for longer text"
                )],
                error_code,
            },

            Self::InconsistentKindBound { span, ty, bound } => {
                let ty_display = ty.pretty_print(db);
                let actual_kind = ty.kind(db);
                let mut msg = format!(
                    "`{ty_display}` is already declared with `{}` kind, but found `{}` kind here",
                    actual_kind.pretty_print(db),
                    bound.pretty_print(db)
                );
                if let Some(detail) =
                    bound.const_slot_mismatch_detail(db, actual_kind, Some(ty_display))
                {
                    msg.push_str(": ");
                    msg.push_str(&detail);
                }

                CompleteDiagnostic {
                    severity: Severity::Error,
                    // TODO improve message
                    message: "duplicate type bound is not allowed.".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: msg,
                        span: span.resolve(db),
                    }],
                    notes: vec![],
                    error_code,
                }
            }

            Self::KindBoundNotAllowed(span) => primary_diag(
                Severity::Error,
                "kind bound is not allowed",
                "kind bound is not allowed here",
                span.resolve(db),
                error_code,
            ),
            Self::KindParam { span, name, issue } => {
                let name = name.data(db);
                let (title, detail) = match issue {
                    KindParamIssue::Unbound => (
                        "unknown kind",
                        format!("kind `{name}` is not in scope"),
                    ),
                    KindParamIssue::Unused => (
                        "unused kind binder",
                        format!("kind binder `{name}` is unused. Remove it or use it in a parameter kind such as `F: {name} -> *`"),
                    ),
                    KindParamIssue::Reserved => (
                        "reserved kind name",
                        format!("`{name}` is reserved and cannot name a kind binder"),
                    ),
                    KindParamIssue::Duplicate => (
                        "duplicate kind binder",
                        format!("kind binder `{name}` is declared more than once"),
                    ),
                    KindParamIssue::ConflictsWithParam => (
                        "conflicting parameter names",
                        format!("kind binder `{name}` has the same name as a generic parameter"),
                    ),
                };
                primary_diag(Severity::Error, title, detail, span.resolve(db), error_code)
            }

            Self::GenericParamAlreadyDefinedInParent {
                span,
                conflict_with,
                name,
            } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "generic parameter is already defined in the parent item".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is already defined", name.data(db)),
                        span: span.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "conflict with this generic parameter".to_string(),
                        span: conflict_with.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::DuplicateArgName(func, idxs) => {
                let views: Vec<_> = func.params(db).collect();
                let name = views[idxs[0] as usize]
                    .name(db)
                    .expect("param name")
                    .data(db);

                let pspan = func.span().params();
                let spans = idxs
                    .iter()
                    .map(|i| pspan.clone().param(*i as usize).name().resolve(db));

                let message = if let Some(name) = func.name(db).to_opt() {
                    format!("duplicate argument name in function `{}`", name.data(db))
                } else {
                    "duplicate argument name in function definition".into()
                };

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message,
                    sub_diagnostics: duplicate_name_subdiags(name, spans),
                    notes: vec![],
                    error_code,
                }
            }

            Self::DuplicateFieldName(parent, idxs) => {
                let name = parent
                    .fields(db)
                    .nth(idxs[0] as usize)
                    .and_then(|v| v.name(db))
                    .expect("field not found")
                    .data(db);

                let spans = idxs
                    .iter()
                    .map(|i| parent.field_name_span(*i as usize).resolve(db));

                let kind = parent.kind_name();
                let message = if let Some(name) = parent.name(db) {
                    format!("duplicate field name in {kind} `{name}`")
                } else {
                    format!("duplicate field name in {kind} definition")
                };

                CompleteDiagnostic {
                    severity: Severity::Error,
                    message,
                    sub_diagnostics: duplicate_name_subdiags(name, spans),
                    notes: vec![],
                    error_code,
                }
            }

            Self::DuplicateVariantName(enum_, idxs) => {
                let message = if let Some(name) = enum_.name(db).to_opt() {
                    format!("duplicate variant name in enum `{}`", name.data(db))
                } else {
                    "duplicate variant name in enum definition".into()
                };

                let name = enum_
                    .variants(db)
                    .nth(idxs[0] as usize)
                    .and_then(|v| v.name(db))
                    .expect("variant not found")
                    .data(db);
                let spans = idxs
                    .iter()
                    .map(|i| enum_.span().variants().variant(*i as usize).resolve(db));
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message,
                    sub_diagnostics: duplicate_name_subdiags(name, spans),
                    notes: vec![],
                    error_code,
                }
            }

            Self::DuplicateGenericParamName(owner, idxs) => {
                let message = if let Some(name) = owner.name(db) {
                    format!(
                        "duplicate generic parameter name in {} `{}`",
                        owner.kind_name(),
                        name.data(db)
                    )
                } else {
                    format!(
                        "duplicate generic parameter name in {} definition",
                        owner.kind_name()
                    )
                };

                let name = owner
                    .params(db)
                    .next()
                    .map(|p| p.param.name().unwrap().data(db))
                    .expect("should be at least one generic param");

                let spans = offending_generic_param_spans(*owner, idxs.as_slice(), db);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message,
                    sub_diagnostics: duplicate_name_subdiags(name, spans),
                    notes: vec![],
                    error_code,
                }
            }

            Self::InvalidConstParamTy(span) => primary_diag(
                Severity::Error,
                "invalid const parameter type",
                "only integer, bool, or unit-variant enum types are allowed as a const parameter type"
                        .to_string(),
                span.resolve(db),
                error_code,
            ),

            Self::RecursiveConstParamTy(span) => primary_diag(
                Severity::Error,
                "recursive const parameter type is not allowed",
                "recursive const parameter type is detected here",
                span.resolve(db),
                error_code,
            ),

            Self::ConstTyMismatch {
                span,
                expected,
                given,
            } => primary_diag(
                Severity::Error,
                "given type doesn't match the expected const type",
                format!(
                        "expected `{}` type here, but `{}` is given",
                        expected.pretty_print(db),
                        given.pretty_print(db)
                    ),
                span.resolve(db),
                error_code,
            ),

            Self::ConstTyExpected { span, expected } => primary_diag(
                Severity::Error,
                "expected const type",
                format!(
                        "expected const type of `{}` here",
                        expected.pretty_print(db)
                    ),
                span.resolve(db),
                error_code,
            ),

            Self::NormalTypeExpected { span, given } => primary_diag(
                Severity::Error,
                "expected a normal type",
                format!(
                        "expected a normal type here, but `{}` is given",
                        given.pretty_print(db)
                    ),
                span.resolve(db),
                error_code,
            ),









            Self::RevealedConstFault {
                site,
                revealed_by,
                fault,
            } => revealed_const_fault(
                db,
                fault,
                match revealed_by {
                    RevealedBy::AppliedDefault => "in a default this reference applies",
                    RevealedBy::Evaluation => "while evaluating this",
                },
                site,
                error_code,
            ),

            Self::ContractFieldCallPointer { span, ty, pointer } => {
                let (space, note) = match pointer.as_ptr(db) {
                    Some((_, AddressSpace::Calldata)) => (
                        "calldata",
                        "calldata lasts for one call, so a later one could not follow the pointer",
                    ),
                    Some((_, AddressSpace::Code)) => (
                        "code",
                        "code pointers depend on the executing bytecode, so a pointer created in init cannot be followed at runtime",
                    ),
                    _ => (
                        "memory",
                        "memory lasts for one call, so a later one could not follow the pointer",
                    ),
                };
                let label = if ty == pointer {
                    format!("`{}` is a {space} pointer", ty.pretty_print(db))
                } else {
                    format!(
                        "`{}` holds the {space} pointer `{}`",
                        ty.pretty_print(db),
                        pointer.pretty_print(db)
                    )
                };
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("contract state cannot hold a {space} pointer"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: label,
                        span: span.resolve(db),
                    }],
                    notes: vec![note.to_string()],
                    error_code,
                }
            }

            Self::ContractFieldPersistentUnderTransient {
                span,
                ty,
                collection,
            } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "a persistent collection cannot lie in transient storage".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{}` keeps `{}` in transient storage",
                        ty.pretty_print(db),
                        collection.pretty_print(db)
                    ),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "its entries would persist after the transient value holding it is gone"
                        .to_string(),
                ],
                error_code,
            },

            Self::ContractFieldEntryLayout {
                span,
                ty,
                entry,
                reason,
            } => CompleteDiagnostic {
                severity: Severity::Error,
                message: format!(
                    "the entries of `{}` cannot be laid out in storage",
                    ty.pretty_print(db)
                ),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("an entry `{}`: {reason}", entry.pretty_print(db)),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "a collection lays each entry out like a field, at the slots it locates"
                        .to_string(),
                ],
                error_code,
            },

            Self::ContractFieldZeroInvalid {
                span,
                ty,
                invalid,
                reason,
            } => {
                let (reason, note) = match reason {
                    ZeroInvalidReason::UnsafeFields => (
                        "has `unsafe` fields",
                        "state starts zeroed, and the all-zero representation is no value of a type whose `unsafe` fields carry an invariant",
                    ),
                    ZeroInvalidReason::Uninhabited => (
                        "is uninhabited",
                        "state starts zeroed, and an uninhabited type has no valid values",
                    ),
                    ZeroInvalidReason::UninhabitedFirstVariant => (
                        "has an uninhabited first variant",
                        "state starts zeroed, and tag 0 selects an uninhabited variant",
                    ),
                };
                let label = if ty == invalid {
                    format!("`{}` {reason}", ty.pretty_print(db))
                } else {
                    format!(
                        "`{}` holds `{}`, which {reason}",
                        ty.pretty_print(db),
                        invalid.pretty_print(db)
                    )
                };
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!(
                        "contract state cannot hold `{}`",
                        invalid.pretty_print(db)
                    ),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: label,
                        span: span.resolve(db),
                    }],
                    notes: vec![note.to_string()],
                    error_code,
                }
            }


            Self::ContractFieldSlotNotConst { span } => CompleteDiagnostic::new(
                Severity::Error,
                "the slot is not a constant `u256`".to_string(),
                vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    "this must evaluate to a `u256` at compile time".to_string(),
                    span.resolve(db),
                )],
                vec!["write the slot as a literal, a `const`, or a `const fn` call".to_string()],
                error_code,
            ),

            Self::ContractFieldSlotInCode { span } => primary_diag(
                Severity::Error,
                "a field that lives in code has no slot",
                "`#[slot]` places a storage or transient field",
                span.resolve(db),
                error_code,
            ),

            Self::ContractFieldSlotOverlap { span, field, other } => CompleteDiagnostic::new(
                Severity::Error,
                format!(
                    "`{}` overlaps the slots of `{}`",
                    field.data(db),
                    other.data(db)
                ),
                vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("the slots from here overlap `{}`'s", other.data(db)),
                    span.resolve(db),
                )],
                vec![
                    "fields placed with `#[slot]` cannot share slots in one address space"
                        .to_string(),
                ],
                error_code,
            ),

            Self::ContractFieldLayoutInvariant { span, ty, issue } => {
                let (message, label, note) = match issue {
                    ContractFieldLayoutIssue::ExtentOverflow => (
                        "contract-field layout extent overflowed",
                        "this field's inline span is too large",
                        "all layout extents and row-major strides are computed with checked arithmetic",
                    ),
                    ContractFieldLayoutIssue::IncompleteProjection => (
                        "contract-field layout is incomplete",
                        "this field contains an ADT or array application that cannot be projected completely",
                        "every layout-bearing application must have its full declared generic arity and every array must have a known length",
                    ),
                    ContractFieldLayoutIssue::InconsistentArrayLength => (
                        "contract-field array length is inconsistent",
                        "this field's source expression and canonical type disagree on an array length",
                        "a concrete array length must agree across source evaluation and canonical layout",
                    ),
                };
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: label.to_string(),
                    span: span.resolve(db),
                }];
                if let Some(name_span) = ty.name_span(db) {
                    let type_name = ty.base_ty(db).pretty_print(db);
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{type_name}` is defined here"),
                        span: name_span.resolve(db),
                    });
                }
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: message.to_string(),
                    sub_diagnostics,
                    notes: vec![note.to_string()],
                    error_code,
                }
            }


            Self::RefSelfType { span } => primary_diag(
                Severity::Error,
                "`self: ref Self` is not a receiver",
                "write `self` for a view receiver",
                span.resolve(db),
                error_code,
            ),

            Self::VarParamNotOwned { span } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "`var` makes an owned parameter mutable".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`var x: T` is only allowed when `T` is `own ...`".to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "use `x: mut T` for a mutable borrow, or `var x: own T` for a mutable owned parameter"
                        .to_string(),
                ],
                error_code,
            },

            Self::MixedRefSelfPrefixWithExplicitType { span } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "invalid mixed receiver syntax".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`ref self: ...` cannot be used with an explicit `self` type"
                        .to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "use shorthand receiver syntax instead: `ref self`".to_string(),
                    "or move the mode into the type and remove the prefix: `self: ref ...`"
                        .to_string(),
                ],
                error_code,
            },

            Self::MixedOwnSelfPrefixWithExplicitType { span } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "invalid mixed receiver syntax".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`own self: ...` cannot be used with an explicit `self` type"
                        .to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "use shorthand receiver syntax instead: `own self`".to_string(),
                    "or move the mode into the type and remove the prefix: `self: own ...`"
                        .to_string(),
                ],
                error_code,
            },

            Self::MixedMutSelfPrefixWithExplicitType { span } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "invalid mixed receiver syntax".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`mut self: ...` cannot be used with an explicit `self` type"
                        .to_string(),
                    span: span.resolve(db),
                }],
                notes: vec![
                    "use shorthand receiver syntax instead: `mut self`".to_string(),
                    "or move the mode into the type and remove the prefix: `self: mut ...`"
                        .to_string(),
                ],
                error_code,
            },

            Self::InvalidVarSelfWithExplicitType { span } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "invalid mixed receiver syntax".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`var self: own Self` is written with the shorthand".to_string(),
                    span: span.resolve(db),
                }],
                notes: vec!["use shorthand receiver syntax instead: `var own self`".to_string()],
                error_code,
            },

            Self::InvalidConstTyExpr(span) => primary_diag(
                Severity::Error,
                "the expression is not supported in a const type context",
                "expected a literal, const, or const fn call",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalUnsupported(span) => primary_diag(
                Severity::Error,
                "the expression cannot be evaluated at compile time",
                "unsupported in const evaluation",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalAssertionFailed { span, message } => CompleteDiagnostic {
                severity: Severity::Error,
                message: "assertion failed in const context".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`assert!` evaluated to `false`".to_string(),
                    span: span.resolve(db),
                }],
                notes: message
                    .as_ref()
                    .map(|message| format!("assertion message: {message}"))
                    .into_iter()
                    .collect(),
                error_code,
            },

            Self::ConstEvalAborted { span, abort } => primary_diag(
                Severity::Error,
                abort.headline(),
                abort.label(db),
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalNonConstCall(span) => primary_diag(
                Severity::Error,
                "unsupported call in const context",
                "cannot be called in const context",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalCapabilityDenied { span, required } => {
                let opt_in = match required {
                    super::ty::const_check::EvalProfile::Assets => "uses (Assets)",
                    super::ty::const_check::EvalProfile::ReflectAndAssets => {
                        "uses (Reflect, Assets)"
                    }
                    _ => "uses (Reflect)",
                };
                primary_diag(
                    Severity::Error,
                    format!(
                        "compile-time capability `{}` required",
                        required.name()
                    ),
                    format!(
                        "requires `{}` capability profile (opt in with `{opt_in}`)",
                        required.name()
                    ),
                    span.resolve(db),
                    error_code,
                )
            }

            Self::ConstEvalDivisionByZero(span) => primary_diag(
                Severity::Error,
                "division by zero in const context",
                "cannot divide by zero",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalOutOfBounds(span) => primary_diag(
                Severity::Error,
                "index out of bounds in const context",
                "index is outside the evaluated value",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalInvalidOperation { span, message } => primary_diag(
                Severity::Error,
                "invalid operation in const context",
                message,
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalUserFail { span, report } => {
                report.complete(db, error_code, |call| call.cloned().or_else(|| span.resolve(db)))
            }

            Self::ConstEvalInvalidBorrow(span) => primary_diag(
                Severity::Error,
                "invalid borrow in const context",
                "this borrow cannot be evaluated at compile time",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalInvalidProviderUse(span) => primary_diag(
                Severity::Error,
                "invalid effect provider in const context",
                "this provider cannot be used at compile time",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalVariantMismatch(span) => primary_diag(
                Severity::Error,
                "variant mismatch in const context",
                "the evaluated value has a different enum variant",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalUninitializedLocal(span) => primary_diag(
                Severity::Error,
                "uninitialized value in const context",
                "this value was read before initialization",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalInvariant { span, message } => primary_diag(
                Severity::Error,
                "compiler invariant failed during const evaluation",
                message,
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalArithmeticOverflow(span) => primary_diag(
                Severity::Error,
                "arithmetic overflow in const context",
                "checked arithmetic overflowed during const evaluation",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalNegativeExponent(span) => primary_diag(
                Severity::Error,
                "negative exponent in const context",
                "exponents in const evaluation must be non-negative",
                span.resolve(db),
                error_code,
            ),

            Self::IntLiteralOutOfRange { span, literal, ty } => primary_diag(
                Severity::Error,
                "integer literal out of range",
                format!("`{literal}` is not representable in `{}`", ty.pretty_print(db)),
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalStepLimitExceeded(span) => primary_diag(
                Severity::Error,
                "const evaluation exceeded the step limit",
                "const evaluation takes too many steps",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalRecursionLimitExceeded(span) => primary_diag(
                Severity::Error,
                "const evaluation exceeded the recursion limit",
                "const evaluation recurses too deeply",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalRecursiveConst(span) => primary_diag(
                Severity::Error,
                "recursive constant definition",
                "this constant requires its own value",
                span.resolve(db),
                error_code,
            ),

            Self::ConstEvalBodyCheck(diagnostic) => diagnostic.to_complete(db),

            Self::TypeLoweringCycle(span) => primary_diag(
                Severity::Error,
                "cycle detected while resolving this type",
                "this type's definition depends on itself",
                span.resolve(db),
                error_code,
            ),

            Self::TypeNormalizationLimit(span) => primary_diag(
                Severity::Error,
                "type normalization limit exceeded",
                "the associated types here cannot be resolved within the limit",
                span.resolve(db),
                error_code,
            ),

            Self::NonTrailingDefaultGenericParam(span) => primary_diag(
                Severity::Error,
                "generic parameters with a default must be trailing",
                "must not be followed by a parameter with no default",
                span.resolve(db),
                error_code,
            ),

            Self::GenericDefaultForwardRef { span, name } => primary_diag(
                Severity::Error,
                "cannot reference generic parameter before it is declared",
                format!("cannot reference `{}` before it's declared", name.data(db)),
                span.resolve(db),
                error_code,
            ),
        }
    }
}

fn offending_generic_param_spans<'db>(
    owner: crate::core::hir_def::GenericParamOwner<'db>,
    idxs: &'db [u16],
    db: &'db dyn SpannedHirAnalysisDb,
) -> impl Iterator<Item = Option<Span>> + 'db {
    let params_vec: Vec<_> = owner.params(db).collect();
    idxs.iter()
        .map(move |i| params_vec[*i as usize].span().resolve(db))
}

fn duplicate_name_subdiags<I>(name: &str, spans: I) -> Vec<SubDiagnostic>
where
    I: Iterator<Item = Option<Span>>,
{
    let mut spans = spans;
    let mut subs = vec![SubDiagnostic::new(
        LabelStyle::Primary,
        format!("`{name}` is defined here"),
        spans.next().unwrap(),
    )];
    subs.extend(spans.map(|span| {
        SubDiagnostic::new(
            LabelStyle::Secondary,
            format!("`{name}` is redefined here"),
            span,
        )
    }));
    subs
}

impl DiagnosticVoucher for BodyDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::TyCheck, self.local_code());
        let severity = self.severity();

        let mut complete = match self {
            Self::TypeMismatch {
                span,
                expected,
                given,
            } => primary_diag(
                severity,
                "type mismatch",
                format_type_mismatch_message(db, *expected, *given),
                span.resolve(db),
                error_code,
            ),
            Self::InfiniteOccurrence(span) => primary_diag(
                severity,
                "infinite sized type found",
                "infinite sized type found",
                span.resolve(db),
                error_code,
            ),

            Self::DuplicatedBinding {
                primary,
                conflicat_with,
                name,
            } => CompleteDiagnostic {
                severity,
                message: format!("duplicate binding `{}` in pattern", name.data(db)),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is defined again here", name.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("first definition of `{}` in this pattern", name.data(db)),
                        span: conflicat_with.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::BindingsInOrPat(span) => primary_diag(
                severity,
                "bindings in `|` patterns are not supported",
                "split this into separate arms or remove the binding",
                span.resolve(db),
                error_code,
            ),

            Self::DuplicatedRestPat(span) => primary_diag(
                severity,
                "duplicate `..` in pattern",
                "`..` can be used only once",
                span.resolve(db),
                error_code,
            ),

            Self::UnexpectedRestPat(span) => primary_diag(
                severity,
                "unexpected `..` in pattern",
                "`..` is only allowed inside tuple and record patterns",
                span.resolve(db),
                error_code,
            ),

            Self::InvalidPathDomainInPat { primary, resolved } => {
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "expected type or enum variant here".to_string(),
                    span: primary.resolve(db),
                }];

                if let Some(resolved) = resolved {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "this item given".to_string(),
                        span: resolved.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "invalid item is given here".to_string(),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }

            Self::UnitVariantExpected {
                primary,
                kind_name,
                hint,
            } => {
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: if let Some(kind_name) = kind_name {
                        format!("expected unit variant here, but found {kind_name}")
                    } else {
                        "expected unit variant here".to_string()
                    },
                    span: primary.resolve(db),
                }];

                if let Some(hint) = hint {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("Consider using `{hint}` instead"),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "expected unit variant".to_string(),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }

            Self::TupleVariantExpected {
                primary,
                kind_name,
                hint,
            } => {
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: if let Some(kind_name) = kind_name {
                        format!("expected tuple variant here, but found {kind_name}")
                    } else {
                        "expected tuple variant here".to_string()
                    },
                    span: primary.resolve(db),
                }];

                if let Some(hint) = hint {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("Consider using `{hint}` instead"),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "expected tuple variant".to_string(),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }

            Self::RecordExpected {
                primary,
                kind_name,
                hint,
            } => {
                let mut labels = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: if let Some(kind_name) = kind_name {
                        format!("expected record variant or struct here, but found {kind_name}")
                    } else {
                        "expected record variant or struct here".to_string()
                    },
                    span: primary.resolve(db),
                }];

                if let Some(hint) = hint {
                    labels.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("Consider using `{hint}` instead"),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "expected record variant or struct".to_string(),
                    sub_diagnostics: labels,
                    notes: vec![],
                    error_code,
                }
            }

            Self::MismatchedFieldCount {
                primary,
                expected,
                given,
            } => primary_diag(
                severity,
                "field count mismatch",
                format!("expected {expected} fields here, but {given} given"),
                primary.resolve(db),
                error_code,
            ),

            Self::DuplicatedRecordFieldBind {
                primary,
                first_use,
                name,
            } => CompleteDiagnostic {
                severity,
                message: "duplicated record field binding".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("duplicate field binding `{}`", name.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("first use of `{}`", name.data(db)),
                        span: first_use.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::RecordFieldNotFound { span, label } => primary_diag(
                severity,
                "specified field not found",
                format!("field `{}` not found", label.data(db)),
                span.resolve(db),
                error_code,
            ),

            Self::ExplicitLabelExpectedInRecord { primary, hint } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "explicit label is required".to_string(),
                    span: primary.resolve(db),
                }];

                if let Some(hint) = hint {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("Consider using `{hint}` instead"),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "explicit label is required".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::MissingRecordFields {
                primary,
                missing_fields,
                hint,
            } => {
                let missing = missing_fields
                    .iter()
                    .map(|id| id.data(db).as_str())
                    .collect::<Vec<_>>()
                    .join(", ");

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("missing `{missing}`"),
                    span: primary.resolve(db),
                }];

                if let Some(hint) = hint {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("Consider using `{hint}` instead"),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "missing fields in record pattern".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::UndefinedVariable(primary, ident, assoc_fn) => {
                let ident = ident.data(db);
                CompleteDiagnostic {
                    severity,
                    message: "undefined variable".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("undefined variable `{ident}`"),
                        span: primary.resolve(db),
                    }],
                    notes: assoc_fn
                        .map(|(container, is_method)| {
                            let call = if is_method {
                                format!("self.{ident}(..)")
                            } else {
                                format!("Self::{ident}(..)")
                            };
                            format!(
                                "`{ident}` is a function of the enclosing `{container}`, which is not in scope as a bare name; call it as `{call}`"
                            )
                        })
                        .into_iter()
                        .collect(),
                    error_code,
                }
            }

            Self::ContractFieldNotInUses { primary, field } => {
                let field = field.data(db);
                CompleteDiagnostic {
                    severity,
                    message: format!("contract field `{field}` is not in this handler's `uses`"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{field}` is not reachable here"),
                        span: primary.resolve(db),
                    }],
                    notes: vec![format!(
                        "name it in the handler's `uses` clause: `uses ({field})` to read it, `uses (mut {field})` to write it"
                    )],
                    error_code,
                }
            }

            Self::InvalidEffectKey { owner, key, idx } => {
                let idx = *idx;
                let key_str = key.pretty_print(db);
                let span = owner.effect_param_ty_span(db, idx).resolve(db);
                let effect = owner.effects(db).data(db).get(idx);
                let is_labeled = effect.and_then(|e| e.name).is_some();
                let is_contract_scoped_uses = match owner {
                    EffectParamOwner::Const(_)
                    | EffectParamOwner::Contract(_)
                    | EffectParamOwner::ImplTraitRow { .. } => false,
                    EffectParamOwner::ContractInit { .. } => true,
                    EffectParamOwner::ContractRecvArm { .. } => true,
                    EffectParamOwner::Func(func) => matches!(
                        func.scope().parent_item(db),
                        Some(crate::hir_def::ItemKind::Contract(_))
                    ),
                };

                let message = "unresolved effect".to_string();
                if is_contract_scoped_uses && !is_labeled {
                    CompleteDiagnostic {
                        severity,
                        message,
                        sub_diagnostics: vec![SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("unknown effect `{key_str}`"),
                            span,
                        }],
                        notes: vec![
                            "add it to the contract `uses (...)` clause or add a matching contract field"
                                .to_string(),
                        ],
                        error_code,
                    }
                } else {
                    CompleteDiagnostic {
                        severity,
                        message,
                        sub_diagnostics: vec![SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("cannot resolve `{key_str}` as a type or trait"),
                            span,
                        }],
                        notes: vec![
                            format!("consider defining a type or trait named `{}`", key_str),
                            "or bind the effect value with `uses (name: Type)`".to_string(),
                        ],
                        error_code,
                    }
                }
            }

            Self::AmbiguousEffectRow {
                owner,
                key,
                idx,
                candidates,
            } => {
                let key_str = key.pretty_print(db);
                let span = owner.effect_param_ty_span(db, *idx).resolve(db);
                let key_path = key.as_path(db);
                let row_name = key_path
                    .and_then(|path| path.ident(db).to_opt())
                    .map_or("E", |ident| ident.data(db));
                let target_name = key_path.and_then(|path| path.parent(db)).map(|parent| {
                    let text = parent.pretty_print(db);
                    text.strip_suffix("::").unwrap_or(&text).to_string()
                });
                let notes = candidates
                    .iter()
                    .map(|inst| {
                        let self_name = target_name
                            .clone()
                            .unwrap_or_else(|| inst.self_ty(db).pretty_print(db).to_string());
                        format!(
                            "help: qualify the row as `<{} as {}>::{}`",
                            self_name,
                            inst.pretty_print(db, false),
                            row_name
                        )
                    })
                    .collect();

                CompleteDiagnostic {
                    severity,
                    message: "ambiguous effect row".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("multiple bounds define the effect row `{key_str}`"),
                        span,
                    }],
                    notes,
                    error_code,
                }
            }

            Self::ContractRootEffectTraitNotImplemented {
                owner,
                idx,
                root_ty,
                trait_req,
            } => {
                let span = owner.effect_param_ty_span(db, *idx).resolve(db);
                let root = root_ty.pretty_print(db);

                CompleteDiagnostic {
                    severity,
                    message: "unsupported contract effect".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "contract root effect `{root}` does not implement `{}`",
                            trait_req.pretty_print(db, false),
                        ),
                        span,
                    }],
                    notes: vec![format!(
                        "contract-scoped trait effects must be implemented by the target `RootEffect` (`{root}`)"
                    )],
                    error_code,
                }
            }

            Self::EntryEffectNotProvided {
                owner,
                key,
                idx,
                root_ty,
            } => {
                let root = root_ty.pretty_print(db);
                let note = match owner {
                    EffectParamOwner::Const(_) => format!(
                        "a `const` item receives its effects from the compile-time root effect, `{root}`"
                    ),
                    EffectParamOwner::Func(func) if func.is_exported(db) || func.is_manual_contract_root(db) => format!(
                        "this entry receives its effects from the target's root effect, `{root}`"
                    ),
                    _ => format!(
                        "a test or `main` receives its effects from the target's root effect, `{root}`"
                    ),
                };
                CompleteDiagnostic {
                    severity,
                    message: "unsupported entry effect".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "the root effect `{root}` does not provide `{}`",
                            key.pretty_print(db)
                        ),
                        span: owner.effect_param_ty_span(db, *idx).resolve(db),
                    }],
                    notes: vec![note],
                    error_code,
                }
            }

            Self::RootUnavailable { primary, reason } => primary_diag(
                severity, (*reason).to_owned(), "no root provider is available here".to_owned(),
                primary.resolve(db), error_code,
            ),
            Self::ContractRootEffectTypeMismatch {
                owner,
                key,
                idx,
                given,
            } => {
                let idx = *idx;
                let span = owner.effect_param_ty_span(db, idx).resolve(db);
                let key_str = key.pretty_print(db);
                let given_str = given.pretty_print(db);

                CompleteDiagnostic {
                    severity,
                    message: "unsupported contract effect".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "contract type effects must match the target root provider, but `{key_str}` resolves to `{given_str}`"
                        ),
                        span,
                    }],
                    notes: vec![
                        "use a trait effect (implemented by the target `RootEffect`) or request the root provider itself".to_string(),
                    ],
                    error_code,
                }
            }

            Self::MissingEffect {
                primary,
                func,
                key,
                mode,
                site,
                compile_time_only,
            } => {
                use crate::analysis::ty::diagnostics::MissingEffectSite;
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);
                let mode_key = format!("{}{key_str}", mode.prefix());

                CompleteDiagnostic {
                    severity,
                    message: format!("missing effect `{key_str}` required by `{func_name}`"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "`{func_name}` requires effect `{key_str}` to be in scope"
                        ),
                        span: primary.resolve(db),
                    }],
                    notes: match site {
                        MissingEffectSite::AnonConst => {
                            let mut notes = vec![
                                "type-level constant expressions cannot inherit effects from the enclosing item".to_string(),
                            ];
                            if *compile_time_only {
                                notes.push(if *mode == ModeMarker::None {
                                    format!(
                                        "compute the value in a named constant requesting `{key_str}` in `uses` and use that constant here"
                                    )
                                } else {
                                    "compile-time root effects cannot be requested mutably on a `const` item"
                                        .to_string()
                                });
                            }
                            notes
                        }
                        MissingEffectSite::Const if *compile_time_only => vec![
                            format!("only the compile-time root can provide `{key_str}`"),
                            if *mode == ModeMarker::None {
                                format!(
                                    "request `{key_str}` in this constant's `uses` clause before `=`"
                                )
                            } else {
                                "compile-time root effects cannot be requested mutably on a `const` item"
                                    .to_string()
                            },
                        ],
                        MissingEffectSite::Const => vec![format!(
                            "provide `{mode_key}` locally in the constant initializer with a `with` block"
                        )],
                        MissingEffectSite::ModGenerate => vec![
                            "generated module expressions only receive compile-time root effects (`Reflect`, `Assets`, or `CompileTime`)".to_string(),
                            format!("provide a local `{key_str}` inside the module generator expression with `with (provider) {{ .. }}`"),
                        ],
                        MissingEffectSite::Function if *compile_time_only => vec![
                            format!("only the compile-time root can provide `{key_str}`"),
                            format!("require `{mode_key}` in the enclosing `uses` clause"),
                        ],
                        MissingEffectSite::Drop => {
                            let mut notes = vec![
                                "a `drop` declares no effects: it runs where no call is written, so no caller provides one"
                                    .to_string(),
                            ];
                            if !compile_time_only {
                                notes.push(format!(
                                    "provide `{mode_key}` locally inside this `drop` with a `with` block"
                                ));
                            }
                            notes
                        }
                        MissingEffectSite::Function => vec![
                            format!("require `{mode_key}` in the enclosing `uses` clause"),
                            format!("or provide `{mode_key}` locally in a `with` block"),
                        ],
                    },
                    error_code,
                }
            }

            Self::MissingRow {
                primary,
                func,
                row,
                qualified,
                qualify_assoc_tys,
                scope,
                site,
            } => {
                use crate::analysis::ty::diagnostics::MissingEffectSite;
                use crate::analysis::ty::ty_def::TyPrintOptions;
                let func_name = func
                    .name(db)
                    .to_opt()
                    .map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let row = row.pretty_print_with(
                    db,
                    *qualified,
                    TyPrintOptions {
                        qualify_assoc_tys: *qualify_assoc_tys,
                        scope: Some(*scope),
                    },
                );
                CompleteDiagnostic {
                    severity,
                    message: format!("missing effect row `{row}` required by `{func_name}`"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{func_name}` requires the row `{row}`"),
                        span: primary.resolve(db),
                    }],
                    notes: vec![match site {
                        MissingEffectSite::AnonConst => {
                            "type-level constant expressions cannot inherit effects from the enclosing item"
                                .to_string()
                        }
                        MissingEffectSite::ModGenerate => {
                            "generated module expressions only receive compile-time root effects (`Reflect`, `Assets`, or `CompileTime`) and cannot forward an abstract effect row"
                                .to_string()
                        }
                        MissingEffectSite::Const => {
                            "a `const` item receives its effects from the compile-time root and cannot forward an abstract effect row"
                                .to_string()
                        }
                        MissingEffectSite::Drop => {
                            "a `drop` declares no effects: it runs where no call is written, so nothing provides a row whose implementation is not known here"
                                .to_string()
                        }
                        MissingEffectSite::Function => format!(
                            "a row whose implementation is not known here is forwarded: require `{row}` in the enclosing `uses` clause"
                        ),
                    }],
                    error_code,
                }
            }

            Self::AmbiguousEffect { primary, func, key } => {
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);

                CompleteDiagnostic {
                    severity,
                    message: "multiple effect candidates found".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "effect `{key_str}` is ambiguous when calling `{func_name}`"
                        ),
                        span: primary.resolve(db),
                    }],
                    notes: vec![format!("choose a single provider for `{key_str}`")],
                    error_code,
                }
            }

            Self::EffectMutabilityMismatch {
                primary,
                func,
                key,
                provided_span,
                read_only,
                split,
            } => {
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{func_name}` requires `mut {key_str}`"),
                    span: primary.resolve(db),
                }];

                if let Some(span) = provided_span.as_ref().map(|s| s.resolve(db)) {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("effect `{key_str}` is provided here"),
                        span,
                    });
                }
                sub_diagnostics.extend(split_demand_label(db, split));

                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "effect `{key_str}` must be mutable when calling `{func_name}`"
                    ),
                    sub_diagnostics,
                    notes: vec![match read_only {
                        Some(ReadOnlyProvider::Binding(name)) => format!(
                            "`{}` is `mut?`, which a `mut?` function's `ref` body only reads",
                            name.data(db)
                        ),
                        Some(ReadOnlyProvider::Call(callee)) => format!(
                            "the `with` value calls `{}`, which is `mut?`, at `ref`: write `mut` before the call to provide `{key_str}` mutably",
                            callee
                                .name(db)
                                .to_opt()
                                .map_or("<unknown>", |name| name.data(db))
                        ),
                        None => {
                            "use a mutable binding or pass a mutable reference in the `with` block"
                                .to_string()
                        }
                    }],
                    error_code,
                }
            }

            Self::LateClosureEffect {
                primary,
                func,
                key,
                is_mut,
                closure,
                literal,
            } => {
                let func_name = func
                    .name(db)
                    .to_opt()
                    .map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let mode = if *is_mut { "mut " } else { "" };
                let key = format!("{mode}{}", key.pretty_print(db));
                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "`{func_name}` needs `{key}` after its closure's effects are inferred"
                    ),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "this call's effects are known only after the closure's body is checked"
                                .to_string(),
                            span: primary.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!(
                                "this closure's effects are inferred from its body, without `{key}`"
                            ),
                            span: closure.resolve(db),
                        },
                    ]
                    .into_iter()
                    .chain(literal_label(db, literal))
                    .collect(),
                    notes: vec![
                        "annotate the types the call depends on in the closure's body, so that it resolves there"
                            .to_string(),
                    ],
                    error_code,
                }
            }

            Self::EffectTypeMismatch {
                primary,
                func,
                key,
                expected,
                given,
                provided_span,
            } => {
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);
                let expected_ty = expected.pretty_print(db).to_string();
                let given_ty = given.pretty_print(db).to_string();

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "expected `{expected_ty}` for effect `{key_str}`, found `{given_ty}`"
                    ),
                    span: primary.resolve(db),
                }];

                if let Some(span) = provided_span.as_ref().map(|s| s.resolve(db)) {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("effect `{key_str}` is provided here"),
                        span,
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "effect `{key_str}` provided to `{func_name}` has type `{given_ty}`, but `{expected_ty}` is required"
                    ),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::EffectProviderMismatch {
                primary,
                func,
                key,
                expected,
                given,
                provided_span,
            } => {
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);
                let expected_ty = expected.pretty_print(db).to_string();
                let given_ty = given.pretty_print(db).to_string();

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "expected effect provider `{expected_ty}`, found `{given_ty}` for `{key_str}`"
                    ),
                    span: primary.resolve(db),
                }];

                if let Some(span) = provided_span.as_ref().map(|s| s.resolve(db)) {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("effect `{key_str}` is provided here"),
                        span,
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "effect provider mismatch for `{key_str}` when calling `{func_name}`"
                    ),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::EffectTraitUnsatisfied {
                primary,
                func,
                key,
                trait_req,
                given,
                provided_span,
            } => {
                let func_name = func
                    .name(db)
                    .to_opt().map_or_else(|| "<unknown>".to_string(), |n| n.data(db).to_string());
                let key_str = key.pretty_print(db);
                let trait_str = trait_req.pretty_print(db, false);
                let given_ty = given.pretty_print(db).to_string();

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{given_ty}` must implement `{trait_str}` for effect `{key_str}`"
                    ),
                    span: primary.resolve(db),
                }];

                if let Some(span) = provided_span.as_ref().map(|s| s.resolve(db)) {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("effect `{key_str}` is provided here"),
                        span,
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "effect `{key_str}` supplied to `{func_name}` does not satisfy `{trait_str}`"
                    ),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::WithEffectTraitUnsatisfied {
                primary,
                key,
                trait_req,
                given,
            } => {
                let key_str = key.pretty_print(db);
                let trait_str = trait_req.pretty_print(db, false);
                let given_ty = given.pretty_print(db).to_string();

                primary_diag(severity, format!(
                        "keyed effect binding `{key_str}` requires `{given_ty}` to implement `{trait_str}`"
                    ), format!(
                            "`{given_ty}` does not implement `{trait_str}` for effect `{key_str}`"
                        ), primary.resolve(db), error_code)
            }

            Self::WithRootOnlyEffect {
                primary,
                key,
                given,
            } => {
                let given_ty = given.pretty_print(db);
                let (message, label) = if let Some(key) = key {
                    let key_str = key.pretty_print(db);
                    (
                        format!("root-only effect `{key_str}` cannot be bound with `with`"),
                        format!("`{key_str}` is supplied only by the target root"),
                    )
                } else {
                    (
                        format!(
                            "provider `{given_ty}` implements a root-only effect and cannot be bound with `with`"
                        ),
                        format!("`{given_ty}` cannot shadow root-only target capabilities"),
                    )
                };
                primary_diag(severity, message, label, primary.resolve(db), error_code)
            }

            Self::GpuU64RequiresCapability { primary } => primary_diag(
                severity,
                "`u64` is not available on the `gpu` target without `std::root::U64`".to_string(),
                "bare `u64` requires the `std::root::U64` root capability on `gpu`".to_string(),
                primary.resolve(db),
                error_code,
            ),

            Self::DuplicateWithKey {
                primary,
                first,
                key,
            } => {
                let key_str = key.pretty_print(db);
                CompleteDiagnostic {
                    severity,
                    message: format!("effect `{key_str}` is provided twice in one `with`"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{key_str}` is provided again here"),
                            span: primary.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`{key_str}` is first provided here"),
                            span: first.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::WithEffectTypeUnsatisfied {
                primary,
                key,
                expected,
                given,
            } => {
                let key_str = key.pretty_print(db);
                let expected_ty = pretty_print_ty_for_mismatch(db, *expected);
                let given_ty = pretty_print_ty_for_mismatch(db, *given);

                primary_diag(severity, format!(
                        "keyed effect binding `{key_str}` requires a provider compatible with `{expected_ty}`, but `{given_ty}` is given",
                    ), format!(
                            "`{given_ty}` is not compatible with keyed effect `{key_str}`",
                        ), primary.resolve(db), error_code)
            }

            Self::ReturnedTypeMismatch {
                primary,
                actual,
                expected,
                func,
            } => {
                let actual = actual.pretty_print(db);
                let expected = expected.pretty_print(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("expected `{expected}`, but `{actual}` is returned"),
                    span: primary.resolve(db),
                }];

                if let Some(func) = func {
                    let has_explicit = match func {
                        CallableDef::Func(f) => f.has_explicit_return_ty(db),
                        CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) => false,
                    };

                    // For explicit return types, point at the return type span;
                    // otherwise, point at the function name span (where a return
                    // type could be added).
                    let name_span = func.name_span();
                    let span = match (has_explicit, func) {
                        (true, CallableDef::Func(f)) => f.span().ret_ty().into(),
                        _ => name_span,
                    };

                    if has_explicit {
                        sub_diagnostics.push(SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("this function expects `{expected}` to be returned"),
                            span: span.resolve(db),
                        });
                    } else {
                        sub_diagnostics.push(SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("try adding `-> {actual}`"),
                            span: span.resolve(db),
                        });
                    }
                }

                CompleteDiagnostic {
                    severity,
                    message: "returned type mismatch".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            Self::TypeMustBeKnown(span) => primary_diag(
                severity,
                "type must be known",
                "type must be known here",
                span.resolve(db),
                error_code,
            ),

            Self::StringLiteralTypeNeeded { primary, literal } => {
                let mut sub_diagnostics = vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    if literal.is_some() {
                        "the type of this string literal is needed here".to_string()
                    } else {
                        "the type of this string literal is needed here; annotate it as `String<N>` or `DynString`"
                            .to_string()
                    },
                    primary.resolve(db),
                )];
                if let Some(literal) = literal {
                    sub_diagnostics.push(SubDiagnostic::new(
                        LabelStyle::Secondary,
                        "annotate this literal as `String<N>` or `DynString`".to_string(),
                        literal.resolve(db),
                    ));
                }
                CompleteDiagnostic::new(
                    severity,
                    "type must be known".to_string(),
                    sub_diagnostics,
                    vec![],
                    error_code,
                )
            }

            Self::TypeSizeOverflow { primary, ty } => primary_diag(
                severity,
                "type is too large",
                format!(
                    "`{}` exceeds the supported {}-bit raw-memory layout size",
                    ty.pretty_print(db),
                    db.compilation_settings().target(db).memory_size_bits()
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::NoStorageLayout { primary, ty, reason } => primary_diag(
                severity,
                "type has no storage layout",
                format!("`{}` cannot be laid out in storage: {reason}", ty.pretty_print(db)),
                primary.resolve(db),
                error_code,
            ),

            Self::WhereConstPredicateFailed(span) => primary_diag(
                severity,
                "const where predicate failed",
                "condition evaluated to `false`",
                span.resolve(db),
                error_code,
            ),
            Self::ConstRequirementNotSatisfied {
                primary,
                predicate,
                reason,
                inferred,
            } => {
                let mut diag = match reason {
                    // The body evaluation ran reports its own error, which
                    // the use reveals.
                    RequirementFailure::Evaluation(EvaluationStop::BodyCheck(fault)) => {
                        let mut diag = revealed_const_fault(
                            db,
                            &TyLowerDiag::ConstEvalBodyCheck(*fault).into(),
                            reason.message(),
                            primary,
                            error_code,
                        );
                        diag.sub_diagnostics.push(SubDiagnostic::new(
                            LabelStyle::Secondary,
                            "required by this predicate".to_string(),
                            predicate.resolve(db),
                        ));
                        diag
                    }
                    _ => const_requirement_diag(
                        severity,
                        primary,
                        predicate,
                        reason.message(),
                        error_code,
                        db,
                    ),
                };
                if let Some(ty) = inferred {
                    diag.notes.push(format!(
                        "the type `{}` is inferred here",
                        ty.pretty_print(db)
                    ));
                }
                diag
            }
            Self::RecursiveConstRequirement(span) => primary_diag(
                severity,
                "recursive const requirement",
                "a requirement cannot establish itself",
                span.resolve(db),
                error_code,
            ),
            Self::GenericConstPredicateUnsupported(span) => {
                let mut diag = primary_diag(
                    severity,
                    "const where predicates are not supported here yet",
                    "not yet supported in traits, trait impls with generic parameters, \
                     generic `impl` blocks, or items nested in generic items",
                    span.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "const where predicates are supported on functions, structs, enums, and \
                     inherent methods, including methods of generic `impl` blocks; inside an \
                     `impl`, the conditions of the types in its header hold without restating \
                     them"
                        .to_string(),
                );
                diag
            }
            Self::WhereTypeBoundMissing(span) => {
                let mut diag = primary_diag(
                    severity,
                    "missing type bound for `where` predicate",
                    "expected `:` and a trait bound after this type",
                    span.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a `where` predicate without `:` is a const condition and must be \
                     a `bool` value"
                        .to_string(),
                );
                diag
            }

            Self::RuntimeParameterInConst { primary, path } => CompleteDiagnostic {
                severity,
                message: "runtime parameter cannot be used in a type-level const expression".to_string(),
                sub_diagnostics: vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!("`{}` resolves to a function parameter here", path.pretty_print(db)),
                    primary.resolve(db),
                )],
                notes: vec!["if a function or constant has the same name, rename the parameter or qualify the item path".to_string()],
                error_code,
            },
            Self::ConstValueMustBeKnown(span) => primary_diag(
                severity,
                "const value must be resolvable during type checking",
                "requires fully-resolved const value",
                span.resolve(db),
                error_code,
            ),

            Self::ConstDependencyMustBeKnown {
                primary,
                dependency,
            } => primary_diag(
                severity,
                "const value must be resolvable during type checking",
                format!("requires {dependency}"),
                primary.resolve(db),
                error_code,
            ),

            Self::ConstEvaluationFailed {
                primary,
                const_name,
                origin,
                reason,
            } => {
                let message = format!("failed to evaluate constant `{const_name}`");
                let label = format!("`{const_name}` from {origin} {reason}");
                primary_diag(
                    severity,
                    &message,
                    &label,
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::CallReturnTypeConstFault { call, fault } => revealed_const_fault(
                db,
                fault,
                "in the return type of this call",
                call,
                error_code,
            ),

            Self::CallParamTypeConstFault { call, fault } => revealed_const_fault(
                db,
                fault,
                "in a parameter type of this call",
                call,
                error_code,
            ),

            Self::FieldTypeConstFault { field, fault } => revealed_const_fault(
                db,
                fault,
                "in the type of this field",
                field,
                error_code,
            ),

            Self::StaticAssertFailed {
                primary,
                comparison,
            } => {
                let mut notes = Vec::new();
                if let Some(comparison) = comparison {
                    notes.push(format!("left: `{}`", comparison.lhs));
                    notes.push(format!("right: `{}`", comparison.rhs));
                    notes.push(format!("operator: `{}`", comparison.op.symbol()));
                }

                CompleteDiagnostic {
                    severity,
                    message: "static assertion failed".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "`static_assert` evaluated to `false`".to_string(),
                        span: primary.resolve(db),
                    }],
                    notes,
                    error_code,
                }
            }

            Self::InvalidCast {
                primary,
                from,
                to,
                lossy,
                note,
            } => {
                CompleteDiagnostic {
                    severity,
                    message: if *lossy {
                        "cast is not provably lossless"
                    } else {
                        "invalid cast"
                    }
                    .to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "cannot cast `{}` to `{}` with `as`",
                            from.pretty_print(db),
                            to.pretty_print(db),
                        ),
                        span: primary.resolve(db),
                    }],
                    notes: vec![note.clone()],
                    error_code,
                }
            }
            Self::IntLiteralOutOfRange {
                primary,
                literal,
                ty,
            } => primary_diag(severity, "integer literal out of range", format!(
                        "`{literal}` is not representable in `{}`",
                        ty.pretty_print(db),
                    ), primary.resolve(db), error_code),
            Self::ArrayIndexOutOfBounds { primary, index, len } => primary_diag(
                severity,
                "index out of bounds",
                format!(
                        "index `{}` is out of bounds for array of length `{len}`",
                        index.data(db),
                    ),
                primary.resolve(db),
                error_code,
            ),
            Self::AccessedFieldNotFound {
                primary,
                given_ty,
                index,
            } => {
                let message = match index {
                    FieldIndex::Ident(ident) => format!(
                        "field `{}` is not found in `{}`",
                        ident.data(db),
                        given_ty.pretty_print(db)
                    ),
                    FieldIndex::Index(index) => format!(
                        "field `{}` is not found in `{}`",
                        index.data(db),
                        given_ty.pretty_print(db)
                    ),
                };

                primary_diag(
                    severity,
                    "invalid field index",
                    message,
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::OpsTraitNotImplemented {
                span,
                ty,
                op,
                trait_path,
                wraps,
                needs_bound,
            } => {
                let trait_path_str = trait_path.pretty_print(db);
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` can't be applied to `{}`", op.data(db), ty),
                        span: span.resolve(db),
                    },
                    // TODO move to hint
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: if *needs_bound {
                            format!("Add a `{ty}: {trait_path_str}` bound")
                        } else {
                            format!("Try implementing `{trait_path_str}` for `{ty}`")
                        },
                        span: span.resolve(db),
                    },
                ];

                let notes = if *wraps {
                    vec![format!(
                        "arithmetic is unchecked here, so `{}` wraps on overflow, which calls `{trait_path_str}`",
                        op.data(db),
                    )]
                } else {
                    vec![]
                };
                CompleteDiagnostic {
                    severity,
                    message: format!("`{}` trait is not implemented", trait_path.pretty_print(db)),
                    sub_diagnostics,
                    notes,
                    error_code,
                }
            }
            Self::BlackBoxNonScalar { primary, ty } => primary_diag(
                severity,
                "`core::hint::black_box` requires a scalar argument",
                format!("expected an integer or `bool`, but found `{}`", ty.pretty_print(db)),
                primary.resolve(db),
                error_code,
            ),
            Self::UnsupportedMacroCall(primary) => primary_diag(
                severity,
                "unsupported macro call",
                "the macros are `assert!`, `format!`, `write!`, `writeln!`, `print!`, `println!`, `eprint!` and `eprintln!`",
                primary.resolve(db),
                error_code,
            ),
            Self::UnsupportedUnaryPlus(primary) => primary_diag(
                severity,
                "unary `+` is not supported",
                "remove the unary `+`",
                primary.resolve(db),
                error_code,
            ),

            Self::BorrowFromNonPlace { primary } => primary_diag(
                severity,
                "cannot borrow from this expression",
                "expected a place expression",
                primary.resolve(db),
                error_code,
            ),

            Self::CannotBorrowMut {
                primary,
                binding,
                maybe_mut,
                split,
            } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "cannot borrow as `mut`".to_string(),
                    span: primary.resolve(db),
                }];

                let mut notes = Vec::new();
                if let Some((name, span)) = binding {
                    let name = name.data(db);
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{name}` does not provide mutable access"),
                        span: span.resolve(db),
                    });
                    if *maybe_mut {
                        notes.push(format!(
                            "`{name}` is `mut?`, which a `mut?` function's `ref` body only reads"
                        ));
                    }
                }
                sub_diagnostics.extend(split_demand_label(db, split));

                CompleteDiagnostic {
                    severity,
                    message: "mutable borrow requires a mutable place".to_string(),
                    sub_diagnostics,
                    notes,
                    error_code,
                }
            }

            Self::BorrowArgMustBePlace {
                primary,
                kind,
                split,
            } => {
                let kw = match kind {
                    BorrowKind::Mut => "mut",
                    BorrowKind::Ref => "ref",
                };

                CompleteDiagnostic {
                    severity,
                    message: format!("`{kw}` argument must be a place"),
                    sub_diagnostics: [SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "temporaries and literal values cannot be used where `{kw}` is expected"
                        ),
                        span: primary.resolve(db),
                    }]
                    .into_iter()
                    .chain(split_demand_label(db, split))
                    .collect(),
                    notes: vec![format!(
                        "help: bind the value to a named local first, then pass `{kw} <place>`"
                    )],
                    error_code,
                }
            }

            Self::ExplicitBorrowRequired {
                primary,
                kind,
                suggestion,
                split,
            } => {
                let kw = match kind {
                    BorrowKind::Mut => "mut",
                    BorrowKind::Ref => "ref",
                };

                CompleteDiagnostic {
                    severity,
                    message: "explicit borrow required".to_string(),
                    sub_diagnostics: [SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("this argument must be explicitly borrowed as `{kw}`"),
                        span: primary.resolve(db),
                    }]
                    .into_iter()
                    .chain(split_demand_label(db, split))
                    .collect(),
                    notes: vec![
                        suggestion
                            .as_ref()
                            .map_or_else(
                                || format!("help: try `{kw} <place>`"),
                                |s| format!("help: try `{s}`"),
                            ),
                    ],
                    error_code,
                }
            }

            Self::AccessNotValue { primary, literal } => CompleteDiagnostic {
                severity,
                message: "an access is not a value".to_string(),
                sub_diagnostics: [SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this access is used as a value".to_string(),
                    span: primary.resolve(db),
                }]
                .into_iter()
                .chain(literal_label(db, literal))
                .collect(),
                notes: vec![
                    "bind an access with `let`, pass it to a `mut` or view parameter, or yield it from a projection"
                        .to_string(),
                ],
                error_code,
            },

            Self::AccessChoiceNeedsProjection { primary } => CompleteDiagnostic {
                severity,
                message: "a runtime choice between accesses needs a projection".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this chooses between accesses at runtime".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "move the choice into a projection, whose branches are yield sites: `fn pick(mut self, _ c: bool) -> mut T { if c { mut self.a } else { mut self.b } }`"
                        .to_string(),
                ],
                error_code,
            },

            Self::UnsafeSplitOperand { primary, callee } => CompleteDiagnostic {
                severity,
                message: "an unsafe split component is a place or a `#[raw_place]` call"
                    .to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{}` is not declared `#[raw_place]`", callee.data(db)),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "an ordinary projection may keep accesses for code after its yield, which one split session cannot merge; bind its result with its own `let`"
                        .to_string(),
                ],
                error_code,
            },

            Self::RefBindingRequired { primary, ty } => CompleteDiagnostic {
                severity,
                message: "a read access needs a `ref` binding".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "this binds a read access of `{}`, which is not `Copy`",
                        ty.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "mark the binding `ref` to hold the access, as `let x = ref …`, `(i, ref x)` or `for ref x in …`"
                        .to_string(),
                ],
                error_code,
            },

            Self::MutBindingRequired { primary, ty } => CompleteDiagnostic {
                severity,
                message: "a `mut` result needs a `mut` binding".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "this binds a mutable access of `{}` under a plain name",
                        ty.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "a plain `let` binds a value; write `let x = mut …`, or `unsafe { mut … }` for a block's result, to hold the access"
                        .to_string(),
                ],
                error_code,
            },

            Self::MissingRecvView { primary, ty } => CompleteDiagnostic {
                severity,
                message: format!("cannot borrow `{}` in a `recv` pattern", ty.pretty_print(db)),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "expected a `DecodeView` implementation with a `#[view]` result for this input".into(),
                    span: primary.resolve(db),
                }],
                notes: vec!["remove `ref` to decode an owned value".into()],
                error_code,
            },

            Self::MarkedBindingWithoutAccess { primary, marker } => {
                let (marker, fix) = if *marker {
                    ("mut", "write `var` for a mutable value")
                } else {
                    ("ref", "remove `ref`: an owned value is bound by value")
                };
                CompleteDiagnostic {
                    severity,
                    message: format!("a `{marker}` binding needs a place or an access"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "this binds an owned value".to_string(),
                        span: primary.resolve(db),
                    }],
                    notes: vec![fix.to_string()],
                    error_code,
                }
            }

            Self::VarOfAccess { primary } => CompleteDiagnostic {
                severity,
                message: "`var` binds a value, not an access".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this binds a value, but its initializer names an access".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "remove `ref` or `mut` from the initializer to copy its value, or bind the access with `let`"
                        .to_string(),
                ],
                error_code,
            },

            Self::MaybeMutWithoutMode { primary } => CompleteDiagnostic {
                severity,
                message: "`mut?` outside a `mut?` function".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`mut?` is the mode of the function it is in".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "a function has a mode when its signature writes `mut?`: `mut? self`, `x: mut? T`, `-> mut? T`, `uses (x: mut? T)` or a `mut?` bound"
                        .to_string(),
                ],
                error_code,
            },

            Self::MutBindingOfRead {
                primary,
                split_reads,
            } => CompleteDiagnostic {
                severity,
                message: "a `mut` binding needs a mutable place or access".to_string(),
                sub_diagnostics: [SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this binds part of a read access".to_string(),
                    span: primary.resolve(db),
                }]
                .into_iter()
                .chain(split_read_labels(db, split_reads))
                .collect(),
                notes: vec![
                    "write `var` for a mutable copy, or use the `mut` projection to write through"
                        .to_string(),
                ],
                error_code,
            },

            Self::UnsafeFieldRequiresUnsafe {
                primary,
                name,
                write,
            } => CompleteDiagnostic {
                severity,
                message: format!(
                    "{} an `unsafe` field requires an `unsafe` block",
                    if *write { "writing" } else { "initializing" }
                ),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{}` is an `unsafe` field", name.data(db)),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "its type's safe methods trust its value; in an `unsafe` block, the code vouches that the new value keeps that promise"
                        .to_string(),
                ],
                error_code,
            },

            Self::VarOfNoValue { primary, ty } => CompleteDiagnostic {
                severity,
                message: format!("`{}` has no value for `var` to hold", ty.pretty_print(db)),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "`var` binds a value, and a `#[view]` or state-only type has none"
                        .to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "bind it with `let` for its access, or `let x = mut …` to write through it"
                        .to_string(),
                ],
                error_code,
            },

            Self::InitializerMarker {
                primary,
                marker,
                position,
                names,
            } => {
                let marker = if *marker { "mut" } else { "ref" };
                let (message, note) = match position {
                    MarkerPosition::Scrutinee | MarkerPosition::Initializer => {
                        let whole = if *position == MarkerPosition::Scrutinee {
                            "the scrutinee"
                        } else {
                            "a destructured initializer"
                        };
                        (
                            format!("`{marker}` goes on the bound names, not on {whole}"),
                            if marker == "mut" {
                                "a `mut` there would make plain names write through; a plain name binds a value"
                            } else {
                                "a `ref` there would hold all of it, not just the components the names bind"
                            },
                        )
                    }
                    MarkerPosition::LoopBase => (
                        format!("`{marker}` goes on the loop's item, not on its base"),
                        if marker == "mut" {
                            "the item pattern chooses the traversal: `for mut x in xs` writes each element"
                        } else {
                            "the item pattern chooses the traversal: `for ref x in xs` reads each element in place"
                        },
                    ),
                };
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("remove `{marker}` here"),
                    span: primary.resolve(db),
                }];
                sub_diagnostics.extend(names.iter().map(|(name, span)| SubDiagnostic {
                    style: LabelStyle::Secondary,
                    message: format!("write `{marker} {}`", name.data(db)),
                    span: span.resolve(db),
                }));
                CompleteDiagnostic {
                    severity,
                    message,
                    sub_diagnostics,
                    notes: vec![note.to_string()],
                    error_code,
                }
            }

            Self::MutAccessCopied { primary, ty } => CompleteDiagnostic {
                severity,
                message: "`var` copies a `mut` access".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "this binds a copy of the `{}`, so writes to it do not reach its place",
                        ty.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "bind it with `let` to write through the access, or call the read projection to copy"
                        .to_string(),
                ],
                error_code,
            },

            Self::TupleOfAccesses { primary } => CompleteDiagnostic {
                severity,
                message: "a tuple does not hold accesses".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this tuple's elements are accesses".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "bind each access with its own `let`; accesses that are disjoint by a promise the checker cannot see form an unsafe split, `unsafe { (a, b) }`"
                        .to_string(),
                ],
                error_code,
            },

            Self::InvalidYield { primary, shape } => primary_diag(
                severity,
                "invalid yield",
                format!("this does not yield `{shape}`"),
                primary.resolve(db),
                error_code,
            ),

            Self::RefutableLetPattern { primary } => primary_diag(
                severity,
                "refutable pattern in `let`",
                "this pattern may not match; handle the other cases with `let … else`",
                primary.resolve(db),
                error_code,
            ),

            Self::ProductArgExpected { primary, expected } => primary_diag(
                severity,
                "a product parameter takes a tuple of its parts",
                format!("pass a part for each of `{}`", expected.pretty_print_product(db)),
                primary.resolve(db),
                error_code,
            ),

            Self::ProductArgTooWeak {
                primary,
                given,
                expected,
                raised,
                split_reads,
            } => {
                let taker = if *raised {
                    "the call at `mut`"
                } else {
                    "the parameter"
                };
                CompleteDiagnostic {
                    severity,
                    message: "this argument grants a product's parts too weakly".to_string(),
                    sub_diagnostics: [SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "it grants `{}`, but {taker} takes `{}`",
                            given.pretty_print_product(db),
                            expected.pretty_print_product(db)
                        ),
                        span: primary.resolve(db),
                    }]
                    .into_iter()
                    .chain(split_read_labels(db, split_reads))
                    .collect(),
                    notes: Vec::new(),
                    error_code,
                }
            }

            Self::RefutableParamPattern { primary } => primary_diag(
                severity,
                "refutable pattern in a parameter",
                "this pattern may not match every argument",
                primary.resolve(db),
                error_code,
            ),

            Self::RefutableLoopPattern { primary } => primary_diag(
                severity,
                "refutable pattern in `for`",
                "this pattern may not match every step",
                primary.resolve(db),
                error_code,
            ),

            Self::RefutableRecvArmPattern { primary } => primary_diag(
                severity,
                "refutable pattern in a recv arm",
                "this pattern may not match every value of its variant",
                primary.resolve(db),
                error_code,
            ),

            Self::ConstPatternType { primary, ty } => primary_diag(
                severity,
                "unsupported constant pattern",
                format!(
                    "a constant pattern must be an integer or `bool`, but this has type `{}`",
                    ty.pretty_print(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::GenericConstPattern { primary } => primary_diag(
                severity,
                "unsupported constant pattern",
                "a constant pattern can't depend on generic parameters",
                primary.resolve(db),
                error_code,
            ),

            Self::InvalidConstPattern { primary } => primary_diag(
                severity,
                "failed to evaluate constant pattern",
                "this constant's definition is invalid or depends on this pattern",
                primary.resolve(db),
                error_code,
            ),

            Self::LoopDriverBase {
                primary,
                driver,
                base,
                receiver,
            } => {
                let (driver, base) = (driver.pretty_print(db), base.pretty_print(db));
                let (message, label, note) = match receiver {
                    Some(receiver) => {
                        let receiver = receiver.pretty_print(db);
                        (
                            format!("`{driver}` drives `{base}`, not `{receiver}`"),
                            format!("this loop's collection is `{receiver}`"),
                            format!(
                                "a driver runs over its own base: use one over `{receiver}`, or bound a parameter as `Driver<Base = {receiver}>`"
                            ),
                        )
                    }
                    None => (
                        format!("`{driver}` is a driver over `{base}`, but the loop has no collection"),
                        "this drives no collection".to_string(),
                        "drive a collection with it, as `xs.by(d)`".to_string(),
                    ),
                };
                CompleteDiagnostic {
                    severity,
                    message,
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: label,
                        span: primary.resolve(db),
                    }],
                    notes: vec![note],
                    error_code,
                }
            }

            Self::ParamBindsTwice {
                primary,
                first,
                name,
                effect,
            } => CompleteDiagnostic {
                severity,
                message: if *effect {
                    format!("`{}` is also bound by an effect", name.data(db))
                } else {
                    format!("`{}` is bound by more than one parameter", name.data(db))
                },
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is bound again here", name.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{}` is first bound here", name.data(db)),
                        span: first.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::LetElseMustDiverge { primary } => primary_diag(
                severity,
                "`let … else` block must diverge",
                "this block must return, break, continue or revert",
                primary.resolve(db),
                error_code,
            ),

            Self::TryOnNonSum { primary, ty } => primary_diag(
                severity,
                "`?` needs an `Option` or a `Result`",
                format!("this has type `{}`", ty.pretty_print(db)),
                primary.resolve(db),
                error_code,
            ),

            Self::TryReturnMismatch {
                primary,
                operand,
                ret,
            } => primary_diag(
                severity,
                "`?` cannot return from this function",
                format!(
                    "`?` on `{}` may exit early, but `{}` cannot carry its `None` or `Err`",
                    operand.pretty_print(db),
                    ret.pretty_print(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::ViewInstantiation {
                primary,
                ty,
                position,
            } => primary_diag(
                severity,
                format!(
                    "this call instantiates its callee at the `#[view]` type `{}`",
                    ty.pretty_print(db)
                ),
                format!("a `#[view]` type cannot be {position}"),
                primary.resolve(db),
                error_code,
            ),

            Self::YieldOutsideProjection { primary } => primary_diag(
                severity,
                "`yield` outside a projection",
                "only a function returning `ref`, `mut` or a yield shape can yield",
                primary.resolve(db),
                error_code,
            ),

            Self::ShapeNotDestructured { primary, part } => {
                let (message, label) = if *part {
                    (
                        "a product's part that is a product must be destructured",
                        "bind its parts with a tuple pattern",
                    )
                } else {
                    (
                        "a projection's yield shape must be destructured",
                        "bind the shape's components with a tuple or variant pattern",
                    )
                };
                primary_diag(severity, message, label, primary.resolve(db), error_code)
            }

            Self::ArrayRepeatRequiresCopy { primary, ty } => CompleteDiagnostic {
                severity,
                message: "array repetition requires `Copy`".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "the element type `{}` does not implement `Copy`",
                        ty.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "build the array with an explicit literal, or use a `Copy` element type"
                        .to_string(),
                ],
                error_code,
            },

            Self::NonAssignableExpr(primary) => primary_diag(
                severity,
                "not assignable left-hand side of assignment",
                "cant assign to this expression",
                primary.resolve(db),
                error_code,
            ),

            Self::ImmutableAssignment { primary, binding } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "immutable assignment".to_string(),
                    span: primary.resolve(db),
                }];

                if let Some((name, span, fix)) = binding {
                    let name = name.data(db);
                    let message = match fix {
                        MutabilityFix::Var => format!("write `var {name}` for a mutable value"),
                        MutabilityFix::MutComponent => {
                            format!("write `mut {name}` to write through to its place")
                        }
                        MutabilityFix::ReadAccess => {
                            format!("`{name}` is a read access; bind it with `mut` to write through it")
                        }
                        MutabilityFix::RefPart => format!(
                            "`{name}` binds a `ref` part: declare the part `mut` and bind `mut {name}` to write through it"
                        ),
                        MutabilityFix::OwnParam => {
                            format!("write `var {name}` to make this owned parameter mutable")
                        }
                        MutabilityFix::ProductParam => format!(
                            "`{name}` is a product parameter, whose owned and `ref` parts are read-only"
                        ),
                        MutabilityFix::ViewParam => format!(
                            "a view parameter is read-only; write `{name}: mut …` for a mutable borrow"
                        ),
                        MutabilityFix::ViewSelf => {
                            "write `mut self` for a mutable borrow".to_string()
                        }
                        MutabilityFix::MaybeMut => format!(
                            "`{name}` is `mut?`, which a `mut?` function's `ref` body only reads"
                        ),
                        MutabilityFix::OwnSelf => {
                            "write `var own self` for a mutable owned receiver".to_string()
                        }
                        MutabilityFix::Effect => {
                            format!("write `mut {name}` in `uses` to write it")
                        }
                        MutabilityFix::Calldata => {
                            format!("`{name}` points into calldata, which is read-only")
                        }
                        MutabilityFix::Code => {
                            format!("`{name}` points into code, which is read-only")
                        }
                    };
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message,
                        span: span.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "left-hand side of assignment is immutable".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::ImmutableContractFieldNotInitialized {
                primary,
                field,
                init,
            } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{}` must be assigned in `init` on every successful path",
                        field.data(db)
                    ),
                    span: primary.resolve(db),
                }];

                if let Some(init) = init {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!(
                            "this init block may finish without assigning `{}`",
                            field.data(db)
                        ),
                        span: init.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "immutable contract field is not initialized".to_string(),
                    sub_diagnostics,
                    notes: vec![format!(
                        "assign `{}` in `init` with `uses (mut {})`, or mark the field `mut` to store it in contract storage",
                        field.data(db),
                        field.data(db)
                    )],
                    error_code,
                }
            }

            Self::UnsupportedContractInitParamAbiType {
                primary,
                ty,
                reason,
            } => CompleteDiagnostic::new(
                severity,
                "unsupported ABI parameter type in contract `init`".to_string(),
                vec![SubDiagnostic::new(
                    LabelStyle::Primary,
                    format!(
                        "`{}` cannot be represented in the Solidity ABI",
                        ty.pretty_print(db)
                    ),
                    primary.resolve(db),
                )],
                vec![reason.clone()],
                error_code,
            ),

            Self::UnsupportedContractFieldAddressSpace {
                primary,
                field,
                space,
            } => CompleteDiagnostic {
                severity,
                message: format!("{}-backed contract fields are not supported", space.pretty()),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{}` has a {}-backed contract field type",
                        field.data(db),
                        space.pretty(),
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![match space {
                    AddressSpace::Memory => "memory handles cannot be persisted as contract fields; use a plain immutable field for code-backed data or a plain `mut` field for storage-backed state".to_string(),
                    AddressSpace::Calldata => "calldata belongs to one call and has no stable contract-field location; access receive arguments or calldata handles locally instead".to_string(),
                    AddressSpace::Storage
                    | AddressSpace::Transient
                    | AddressSpace::Code => unreachable!("supported contract field address space"),
                }],
                error_code,
            },

            Self::ImmutableContractFieldMutBinding {
                primary,
                field,
                field_span,
            } => CompleteDiagnostic {
                severity,
                message: "cannot bind immutable contract field as `mut`".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is not declared `mut`", field.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{}` declared here", field.data(db)),
                        span: field_span.resolve(db),
                    },
                ],
                notes: vec![
                    "immutable contract fields can only be assigned in `init`; mark the field `mut` to make it mutable contract state"
                        .to_string(),
                ],
                error_code,
            },

            Self::ImmutableContractEffectMutBinding {
                primary,
                effect,
                effect_span,
            } => CompleteDiagnostic {
                severity,
                message: "cannot bind immutable contract effect as `mut`".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is not declared `mut`", effect.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{}` declared here", effect.data(db)),
                        span: effect_span.resolve(db),
                    },
                ],
                notes: vec![
                    "mark the contract's effect `mut` to use it mutably in `init` or a recv arm"
                        .to_string(),
                ],
                error_code,
            },

            Self::LoopControlOutsideOfLoop { primary, is_break } => {
                let stmt = if *is_break { "break" } else { "continue" };

                primary_diag(
                    severity,
                    format!("`{stmt}` is not allowed outside of a loop"),
                    format!("`{stmt}` is not allowed here"),
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::TraitNotImplemented {
                primary,
                ty,
                trait_name,
            } => {
                let trait_name = trait_name.data(db);

                CompleteDiagnostic {
                    severity,
                    message: format!("`{trait_name}` needs to be implemented for {ty}"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{trait_name}` needs to be implemented for `{ty}`"),
                            span: primary.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("consider implementing `{trait_name}` for `{ty}`"),
                            span: primary.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::NotCallable(primary, ty) => {
                let ty = ty.pretty_print(db);
                primary_diag(severity, format!("expected function, found `{ty}`"), format!(
                            "call expression requires function; `{ty}` is not callable"
                        ), primary.resolve(db), error_code)
            }

            Self::CallableFieldCalledAsMethod {
                primary,
                field,
                receiver_ty,
                receiver,
            } => {
                let field = field.data(db);
                let receiver = receiver.map_or("…".to_string(), |name| name.data(db).to_string());
                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "no method named `{field}` found for `{}`",
                        receiver_ty.pretty_print(db)
                    ),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{field}` is a field holding a callable value"),
                        span: primary.resolve(db),
                    }],
                    notes: vec![format!(
                        "to call the field's value, parenthesize the field: `({receiver}.{field})(..)`"
                    )],
                    error_code,
                }
            }

            Self::TooManyCallGenericArgs {
                primary,
                def_span,
                given,
                expected,
            } => CompleteDiagnostic {
                severity,
                message: "too many generic arguments".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: match expected {
                            0 => format!("expected no generic arguments, but {given} given"),
                            1 => format!("expected at most 1 generic argument, but {given} given"),
                            _ => format!(
                                "expected at most {expected} generic arguments, but {given} given"
                            ),
                        },
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "function defined here".to_string(),
                        span: def_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::CallArgNumMismatch {
                primary,
                def_span,
                given,
                expected,
            } => CompleteDiagnostic {
                severity,
                message: "argument number mismatch".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("expected {expected} arguments, but {given} given"),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "function defined here".to_string(),
                        span: def_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::OpaqueShapeBound { primary, shape } => primary_diag(
                severity,
                format!("a value of `{}` can only be passed on", shape.pretty_print(db)),
                "its parts are not known here: return it, or pass it to a parameter of the same shape",
                primary.resolve(db),
                error_code,
            ),

            Self::SpreadNotKnown {
                primary,
                def_span,
                shape,
            } => CompleteDiagnostic {
                severity,
                message: "the callee's parameters are not known".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "its spread is `..{}`, which lists no known parameters",
                            shape.pretty_print(db)
                        ),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "function defined here".to_string(),
                        span: def_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::AssertArgNumMismatch {
                primary,
                given,
            } => primary_diag(
                severity,
                "`assert!` argument number mismatch",
                format!("expected 1 or 2 arguments, but {given} given"),
                primary.resolve(db),
                error_code,
            ),

            Self::AssertMessageMustBeStringLiteral { primary } => primary_diag(
                severity,
                "`assert!` message must be a string literal",
                "use a string literal for the revert message",
                primary.resolve(db),
                error_code,
            ),

            Self::CallArgLabelMismatch {
                primary,
                def_span,
                given,
                expected,
            } => {
                let mut sub_diagnostics = if let Some(given) = given {
                    vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "expected `{}` label, but `{}` given",
                            expected.data(db),
                            given.data(db)
                        ),
                        span: primary.resolve(db),
                    }]
                } else {
                    vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("expected `{}` label", expected.data(db)),
                        span: primary.resolve(db),
                    }]
                };

                sub_diagnostics.push(SubDiagnostic {
                    style: LabelStyle::Secondary,
                    message: "function defined here".to_string(),
                    span: def_span.resolve(db),
                });

                CompleteDiagnostic {
                    severity,
                    message: "argument label mismatch".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::NotAMethod {
                span,
                receiver_ty,
                func_name,
                func_ty,
            } => CompleteDiagnostic {
                severity,
                message: format!("`{}` is not a method", func_name.data(db)),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "`{}` is an associated function, not a method",
                            func_name.data(db),
                        ),
                        span: span.clone().method_name().resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "help: use associated function syntax instead: `{}::{}`",
                            receiver_ty.pretty_print(db),
                            func_name.data(db)
                        ),
                        span: span.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "function defined here".to_string(),
                        span: func_ty.name_span(db).unwrap().resolve(db),
                    },
                ],
                notes: vec![
                    "note: to be used as a method, a function must have a `self` parameter"
                        .to_string(),
                ],
                error_code,
            },

            Self::AmbiguousInherentMethodCall {
                primary,
                method_name,
                candidates,
            } => {
                let method_name = method_name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{method_name}` is ambiguous"),
                    span: primary.resolve(db),
                }];

                for cand in candidates {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{method_name}` is defined here"),
                        span: cand.name_span().resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "ambiguous method call".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::AmbiguousTrait {
                primary,
                method_name,
                traits,
            } => {
                let method_name = method_name.data(db);
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("`{method_name}` is ambiguous"),
                    span: primary.resolve(db),
                }];

                // Body-diag flavor: prefer lexical trait name asc; if candidates share the
                // same trait and have generic args, order by first arg desc (u32 before i32).
                let mut sorted: Vec<_> = traits.iter().copied().collect();
                let names: Vec<String> = sorted
                    .iter()
                    .map(|t| {
                        t.pretty_print(db, false)
                            .split('<')
                            .next()
                            .unwrap_or("")
                            .to_string()
                    })
                    .collect();
                let all_same_trait = names.iter().all(|n| *n == names[0]);
                let has_first_arg = sorted.iter().any(|t| t.args(db).get(1).is_some());
                if all_same_trait && has_first_arg {
                    sorted.sort_by(|a, b| {
                        let sa: String = a
                            .args(db)
                            .get(1)
                            .map_or(String::new(), |t| t.pretty_print(db).to_string());
                        let sb: String = b
                            .args(db)
                            .get(1)
                            .map_or(String::new(), |t| t.pretty_print(db).to_string());
                        sb.cmp(&sa)
                    });
                } else {
                    // Sort by trait name lexicographically
                    sorted.sort_by(|a, b| {
                        let na: String = a
                            .def(db)
                            .name(db)
                            .to_opt().map_or_else(|| {
                                a.pretty_print(db, false)
                                    .split('<')
                                    .next()
                                    .unwrap_or("")
                                    .to_string()
                            }, |id| id.data(db).to_string());
                        let nb: String = b
                            .def(db)
                            .name(db)
                            .to_opt().map_or_else(|| {
                                b.pretty_print(db, false)
                                    .split('<')
                                    .next()
                                    .unwrap_or("")
                                    .to_string()
                            }, |id| id.data(db).to_string());
                        na.cmp(&nb)
                    });
                }
                for trait_ in sorted.into_iter().rev() {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!(
                            "candidate: `{}::{method_name}`",
                            trait_.pretty_print(db, false)
                        ),
                        span: primary.resolve(db),
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "multiple trait candidates found".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::AmbiguousTraitInst {
                primary,
                cands,
                required_by,
            } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "multiple implementations are found".to_string(),
                    span: primary.resolve(db),
                }];

                if let Some(required_by) = required_by {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format_call_constraint_source(db, required_by),
                        span: required_by.bound_span.resolve(db),
                    });
                }

                let mut sorted: Vec<_> = cands.iter().copied().collect();
                sorted.sort_by_key(|a| a.pretty_print(db, false));
                for cand in sorted {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("candidate: {}", cand.pretty_print(db, false)),
                        span: primary.resolve(db), // TODO cand span??
                    });
                }

                CompleteDiagnostic {
                    severity,
                    message: "ambiguous trait implementation".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::InvisibleAmbiguousTrait { primary, traits } => {
                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "consider importing one of the following traits into the scope to resolve the ambiguity".to_string(),
                    span: primary.resolve(db),
                }];

                for trait_ in traits {
                    if let Some(path) = trait_.scope().pretty_path(db) {
                        sub_diagnostics.push(SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: format!("`use {path}`"),
                            span: primary.resolve(db),
                        });
                    }
                }

                CompleteDiagnostic {
                    severity,
                    message: "trait is not in the scope".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }

            Self::NotValue { primary, given } => primary_diag(
                severity,
                "value is expected",
                format!(
                        "`{}` cannot be used as a value",
                        match given {
                            Either::Left(item) => item.kind_name(),
                            Either::Right(_) => "type",
                        }
                    ),
                primary.resolve(db),
                error_code,
            ),

            Self::VariadicArgLabel(primary) => primary_diag(
                severity,
                "a variadic argument takes no label",
                "no parameter has this label",
                primary.resolve(db),
                error_code,
            ),
            Self::InvalidVariadicArg { primary, ty } => {
                let narrow = matches!(
                    ty.as_prim(db),
                    Some(PrimTy::Bool | PrimTy::I8 | PrimTy::U8 | PrimTy::I16 | PrimTy::U16)
                );
                let note = if narrow {
                    "cast it to `i32`, which C passes in its place"
                } else {
                    "a variadic argument is an `i32`, `u32`, `i64`, `u64`, `isize`, `usize` or a raw pointer"
                };
                CompleteDiagnostic {
                    severity,
                    message: "a variadic argument must be a C integer or a raw pointer".to_string(),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` cannot pass to C here", ty.pretty_print(db)),
                        span: primary.resolve(db),
                    }],
                    notes: vec![note.to_string()],
                    error_code,
                }
            }
            Self::TypeAnnotationNeeded {
                span: primary,
                ty,
                variadic,
            } => {
                // A function's own generic parameter that its call leaves
                // open is named, with the arguments that would close it.
                let uninferred_param = || {
                    let (base, args) = ty.decompose_ty_app(db);
                    let TyData::TyBase(TyBase::Func(CallableDef::Func(func))) = base.data(db)
                    else {
                        return None;
                    };
                    let params = collect_generic_params(db, (*func).into());
                    let explicit = args.get(params.offset_to_explicit_params_position(db)..)?;
                    let idx = explicit.iter().position(|arg| arg.has_var(db))?;
                    let kind = match params.explicit_params(db).get(idx)? {
                        param if param.is_const_ty(db) => "const",
                        param if *param.kind(db) == Kind::Shape => "shape",
                        _ => "type",
                    };
                    let param = GenericParamOwner::Func(*func)
                        .params(db)
                        .nth(idx)?
                        .name()
                        .to_opt()?
                        .data(db);
                    let name = func.name(db).to_opt()?.data(db);
                    let args = explicit[..idx]
                        .iter()
                        .map(|arg| {
                            if arg.has_var(db) {
                                "_".to_string()
                            } else {
                                arg.pretty_print(db).to_string()
                            }
                        })
                        .chain([param.to_string()])
                        .join(", ");
                    Some((
                        format!("cannot infer the {kind} parameter `{param}` of `{name}`"),
                        format!("consider giving it explicitly: `{name}<{args}>`"),
                    ))
                };
                let (label, hint) = uninferred_param().unwrap_or_else(|| {
                    let hint = match ty.base_ty(db).data(db) {
                        _ if *variadic => "a variadic argument has no parameter to take a type \
                                           from: give it one, as in `0 as i32`"
                            .to_string(),
                        TyData::TyVar(var) if var.sort == TyVarSort::Integral => {
                            "no default type is provided for an integer type. consider giving integer type".to_string()
                        }
                        TyData::TyVar(_) => "consider giving `: Type` here".to_string(),
                        _ => format!("consider giving `: {}` here", ty.pretty_print(db)),
                    };
                    ("type annotation is needed".to_string(), hint)
                });

                CompleteDiagnostic {
                    severity,
                    message: "type annotation is needed".to_string(),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: label,
                            span: primary.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: hint,
                            span: primary.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::UnusedMustUse { primary, subject } => {
                let (subject_name, note) = match subject {
                    MustUseSubject::Type(ty) => (
                        format!("value of type `{}`", ty.pretty_print(db)),
                        "this type is marked `#[must_use]`".to_string(),
                    ),
                    MustUseSubject::Function(CallableDef::Func(func)) => {
                        let name = func
                            .name(db)
                            .to_opt()
                    .map_or_else(|| "<anonymous>".to_string(), |name| name.data(db).to_string());
                        (
                            format!("return value of function `{name}`"),
                            "this function is marked `#[must_use]`".to_string(),
                        )
                    }
                    MustUseSubject::Function(CallableDef::VariantCtor(_) | CallableDef::StructCtor(_)) => unreachable!(),
                };

                CompleteDiagnostic {
                    severity,
                    message: format!("unused {subject_name}"),
                    sub_diagnostics: vec![SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "use this value or explicitly discard it with `let _ = ...`"
                            .to_string(),
                        span: primary.resolve(db),
                    }],
                    notes: vec![note],
                    error_code,
                }
            }
            BodyDiag::NonExhaustiveMatch {
                primary,
                scrutinee_ty,
                missing_patterns,
            } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "match expression does not cover all possible values".to_string(),
                    span: primary.resolve(db),
                }];
                let notes = if !missing_patterns.is_empty() {
                    let message = if missing_patterns.len() == 1 {
                        format!("Not covered: `{}`", missing_patterns[0])
                    } else {
                        format!("Not covered: `{}`", missing_patterns.join("`, `"))
                    };
                    vec![message]
                } else {
                    vec![]
                };
                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "non-exhaustive patterns: type `{}` is not covered",
                        scrutinee_ty.pretty_print(db)
                    ),
                    sub_diagnostics,
                    notes,
                    error_code,
                }
            }
            BodyDiag::UnreachablePattern { primary } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "this pattern is unreachable".to_string(),
                    span: primary.resolve(db),
                }];
                let notes = vec!["previous patterns already cover all possible values".to_string()];
                CompleteDiagnostic {
                    severity,
                    message: "unreachable pattern".to_string(),
                    sub_diagnostics,
                    notes,
                    error_code,
                }
            }
            BodyDiag::PatternAnalysisInconclusive { primary, reason } => CompleteDiagnostic {
                severity,
                message: "pattern analysis could not be completed".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "match exhaustiveness could not be determined".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![reason.clone()],
                error_code,
            },
            BodyDiag::RecvExpectedMsgType { primary, given } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "expected `msg` module, but `{}` is given",
                        given.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "recv block expects a msg module".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            },
            BodyDiag::RecvExpectedMsgModule {
                primary,
                given,
                given_kind,
            } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "expected `msg` module, but {given_kind} `{}` is given",
                        given.data(db)
                    ),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "recv block expects a msg module".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvArmNotMsgVariant { primary, msg_name } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("expected variant of `{}`", msg_name.data(db)),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "recv arm pattern is not a variant of the msg type".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvArmRetTypeMissing { primary, expected } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "return type must be annotated as `{}` to match the msg variant",
                        expected.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "recv arm return type annotation required".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvArmDuplicateVariant {
                primary,
                first_use,
                variant,
            } => {
                let name = variant.data(db);
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("duplicate handling of `{name}`"),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "first handled here".to_string(),
                        span: first_use.resolve(db),
                    },
                ];
                CompleteDiagnostic {
                    severity,
                    message: "duplicate msg variant in recv block".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvMissingMsgVariants { primary, variants } => {
                let missing = variants
                    .iter()
                    .map(|ident| ident.data(db).to_string())
                    .collect::<Vec<_>>()
                    .join(", ");
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!("missing variants: {missing}"),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "recv block missing msg variants".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvDuplicateMsgBlock {
                primary,
                first_use,
                msg_name,
            } => {
                let msg = msg_name.data(db);
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("duplicate recv block for `{msg}`"),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "first declared here".to_string(),
                        span: first_use.resolve(db),
                    },
                ];
                CompleteDiagnostic {
                    severity,
                    message: "duplicate recv block".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvDuplicateSelector {
                primary,
                first_use,
                selector,
                first_variant,
                second_variant,
            } => {
                let first = first_variant.data(db);
                let second = second_variant.data(db);
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "`{second}` has selector 0x{selector:08x} which conflicts with `{first}`"
                        ),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{first}` with selector 0x{selector:08x} declared here"),
                        span: first_use.resolve(db),
                    },
                ];
                CompleteDiagnostic {
                    severity,
                    message: "duplicate selector across recv blocks".to_string(),
                    sub_diagnostics,
                    notes: vec![
                        "each msg variant in a contract must have a unique selector".to_string(),
                    ],
                    error_code,
                }
            }
            BodyDiag::RecvArmNotVariantOfMsg {
                primary,
                variant_ty,
                msg_name,
            } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{}` is not a variant of `{}`",
                        variant_ty.pretty_print(db),
                        msg_name.data(db)
                    ),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "type is not a variant of the specified msg".to_string(),
                    sub_diagnostics,
                    notes: vec![
                        "in a named recv block, only variants defined in that `msg` block are allowed".to_string(),
                    ],
                    error_code,
                }
            }
            BodyDiag::RecvArmNotMsgVariantTrait { primary, given_ty } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "`{}` does not implement `MsgVariant`",
                        given_ty.pretty_print(db)
                    ),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "type does not implement MsgVariant trait".to_string(),
                    sub_diagnostics,
                    notes: vec![],
                    error_code,
                }
            }
            BodyDiag::RecvDuplicateHandler {
                primary,
                first_use,
                handler_ty,
            } => {
                let ty_str = handler_ty.pretty_print(db).to_string();
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{ty_str}` is already handled"),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format!("`{ty_str}` first handled here"),
                        span: first_use.resolve(db),
                    },
                ];
                CompleteDiagnostic {
                    severity,
                    message: "duplicate message handler".to_string(),
                    sub_diagnostics,
                    notes: vec![
                        "each message type can only be handled once in a contract".to_string(),
                    ],
                    error_code,
                }
            }
            BodyDiag::RecvFallbackOnlyInBareBlock { primary } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "fallback arm `_` is only allowed in `recv { ... }`".to_string(),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "fallback arm is only allowed in a bare recv block".to_string(),
                    sub_diagnostics,
                    notes: vec![
                        "named recv blocks remain exhaustive over their declared msg root"
                            .to_string(),
                    ],
                    error_code,
                }
            }
            BodyDiag::RecvDuplicateFallback { primary, first_use } => {
                let sub_diagnostics = vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "duplicate fallback arm".to_string(),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "first fallback arm declared here".to_string(),
                        span: first_use.resolve(db),
                    },
                ];
                CompleteDiagnostic {
                    severity,
                    message: "duplicate fallback arm".to_string(),
                    sub_diagnostics,
                    notes: vec!["a contract can define at most one fallback arm".to_string()],
                    error_code,
                }
            }
            BodyDiag::RecvFallbackReturnTypeNotAllowed { primary } => {
                let sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "remove the return type from this fallback arm".to_string(),
                    span: primary.resolve(db),
                }];
                CompleteDiagnostic {
                    severity,
                    message: "fallback arm cannot declare a return type".to_string(),
                    sub_diagnostics,
                    notes: vec!["fallback arms are unit-returning in this version".to_string()],
                    error_code,
                }
            }

            BodyDiag::ConstItemMutableEffect(primary) => primary_diag(
                severity,
                "mutable effect in a `const` item",
                "compile-time root effects cannot be requested mutably",
                primary.resolve(db),
                error_code,
            ),
            BodyDiag::ConstFnEffectsNotAllowed(primary) => primary_diag(
                severity,
                "unsupported effects in a `const fn`",
                "a `const fn` may only use memory-backed effect providers",
                primary.resolve(db),
                error_code,
            ),

            BodyDiag::ConstFnNonConstCall { primary, callee } => {
                let name = callee
                    .name(db)
                    .map_or("<unknown>", |n| n.data(db).as_str());
                CompleteDiagnostic::new(
                    severity,
                    "unsupported call in `const fn`".to_string(),
                    vec![
                        SubDiagnostic::new(
                            LabelStyle::Primary,
                            format!("`{name}` cannot be called in const context"),
                            primary.resolve(db),
                        ),
                        SubDiagnostic::new(
                            LabelStyle::Secondary,
                            "callee defined here".to_string(),
                            callee.name_span().resolve(db),
                        ),
                    ],
                    vec![],
                    error_code,
                )
            }

            BodyDiag::ConstFnCapabilityDenied {
                primary,
                callee,
                required,
            } => {
                let name = callee
                    .name(db)
                    .map_or("<unknown>", |n| n.data(db).as_str());
                CompleteDiagnostic::new(
                    severity,
                    format!(
                        "compile-time capability `{}` required",
                        required.name()
                    ),
                    vec![
                        SubDiagnostic::new(
                            LabelStyle::Primary,
                            format!(
                                "`{name}` requires `{}` capability profile (opt in with `{}`)",
                                required.name(),
                                match required {
                                    super::ty::const_check::EvalProfile::Assets => "uses (Assets)",
                                    super::ty::const_check::EvalProfile::ReflectAndAssets => {
                                        "uses (Reflect, Assets)"
                                    }
                                    _ => "uses (Reflect)",
                                }
                            ),
                            primary.resolve(db),
                        ),
                        SubDiagnostic::new(
                            LabelStyle::Secondary,
                            "callee defined here".to_string(),
                            callee.name_span().resolve(db),
                        ),
                    ],
                    vec![],
                    error_code,
                )
            }

            BodyDiag::ConstFnEffectfulCall { primary, callee } => {
                let name = callee
                    .name(db)
                    .map_or("<unknown>", |n| n.data(db).as_str());
                CompleteDiagnostic::new(
                    severity,
                    "unsupported effectful call in `const fn`".to_string(),
                    vec![
                        SubDiagnostic::new(
                            LabelStyle::Primary,
                            format!("`{name}` needs effects not supported in const context"),
                            primary.resolve(db),
                        ),
                        SubDiagnostic::new(
                            LabelStyle::Secondary,
                            "callee defined here".to_string(),
                            callee.name_span().resolve(db),
                        ),
                    ],
                    vec![],
                    error_code,
                )
            }

            BodyDiag::UnsafeDerefRequiresUnsafe { primary } => primary_diag(
                severity,
                "dereference of raw pointer requires an `unsafe` block or function",
                "dereference of raw pointer",
                primary.resolve(db),
                error_code,
            ),

            BodyDiag::UncoveredStateAccess {
                primary,
                is_mut,
                in_closure,
            } => CompleteDiagnostic {
                severity,
                message: if *in_closure {
                    "an access through a state pointer in a closure needs the closure's own authority"
                } else {
                    "an access through a state pointer needs the function's own authority"
                }
                .to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "this {} state the {} does not cover",
                        if *is_mut { "writes" } else { "reads" },
                        if *in_closure {
                            "closure's row"
                        } else {
                            "function's `uses`"
                        }
                    ),
                    span: primary.resolve(db),
                }],
                notes: vec![if *in_closure {
                    format!(
                        "a closure takes none of the enclosing function's authority; use `storage_at`, or a function with `uses (storage: {}RawStorage)`, whose requirement the closure's row takes",
                        if *is_mut { "mut " } else { "" }
                    )
                } else {
                    format!(
                        "require it via `uses (storage: {}RawStorage)`; `unsafe` does not grant authority",
                        if *is_mut { "mut " } else { "" }
                    )
                }],
                error_code,
            },

            BodyDiag::ClosureInConstContext { primary } => primary_diag(
                severity,
                "closures cannot be used in constant contexts",
                "constant evaluation cannot evaluate a closure",
                primary.resolve(db),
                error_code,
            ),

            BodyDiag::ClosureArityMismatch {
                primary,
                expected,
                given,
                untupled,
            } => CompleteDiagnostic {
                severity,
                message: "closure has the wrong number of parameters".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: format!(
                        "expected a closure taking {expected} parameter{}, found {given}",
                        if *expected == 1 { "" } else { "s" }
                    ),
                    span: primary.resolve(db),
                }],
                notes: untupled
                    .then(|| "the closure is passed one tuple; take it apart with a pattern, as in `|(i, x)|`".to_string())
                    .into_iter()
                    .collect(),
                error_code,
            },

            BodyDiag::WriteToCapture { primary, name } => CompleteDiagnostic {
                severity,
                message: format!("cannot write to `{}`, which a closure captures", name.data(db)),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "the closure only reads its copy".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![
                    "closures capture by copy or move; thread state through parameters and results instead"
                        .to_string(),
                ],
                error_code,
            },

            BodyDiag::DropCalledDirectly { primary } => CompleteDiagnostic {
                severity,
                message: "`Drop::drop` cannot be called directly".to_string(),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "a value is destroyed once, where its owner gives it up".to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec!["call `core::mem::drop` to destroy a value early".to_string()],
                error_code,
            },

            BodyDiag::AccessCapture { primary, name } => CompleteDiagnostic {
                severity,
                message: format!("a closure cannot capture the access `{}`", name.data(db)),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: "an access of a non-`Copy` value is neither copied nor moved"
                        .to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec!["pass the value to the closure as a parameter instead".to_string()],
                error_code,
            },


            BodyDiag::UnsafeCallRequiresUnsafe { primary, callee } => {
                let name = callee
                    .name(db)
                    .map_or("<unknown>", |n| n.data(db).as_str());
                CompleteDiagnostic::new(
                    severity,
                    format!(
                        "call to unsafe function `{name}` requires an `unsafe` block or function"
                    ),
                    vec![
                        SubDiagnostic::new(
                            LabelStyle::Primary,
                            "call to unsafe function".to_string(),
                            primary.resolve(db),
                        ),
                        SubDiagnostic::new(
                            LabelStyle::Secondary,
                            "callee defined here".to_string(),
                            callee.name_span().resolve(db),
                        ),
                    ],
                    vec![],
                    error_code,
                )
            }
        };
        complete.severity = severity;
        complete
    }
}

impl DiagnosticVoucher for TraitLowerDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code =
            GlobalErrorCode::new(DiagnosticPass::ImplTraitDefinition, self.local_code());
        match self {
            Self::ExternalTraitForExternalType(impl_trait) => primary_diag(
                Severity::Error,
                "external trait cannot be implemented for external type",
                "external trait cannot be implemented for external type",
                impl_trait.span().resolve(db),
                error_code,
            ),

            Self::AccessItemDefault { primary, name } => primary_diag(
                Severity::Error,
                "a trait's effect row has no default",
                format!(
                    "effect row `{}` is given by each implementation, not the trait",
                    name.data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::UnsafeLocalBoundBlanketImpl(impl_trait) => primary_diag(
                Severity::Error,
                "external trait blanket impl is not anchored by a sealed local marker".to_string(),
                "external trait blanket impl must be anchored by a sealed local marker trait implemented only for local types",
                impl_trait.span().resolve(db),
                error_code,
            ),

            Self::ConflictTraitImpl {
                primary,
                conflict_with,
            } => match primary {
                TraitImplConflictPrimary::ImplTrait(primary) => CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "conflicting trait implementations".to_string(),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "this trait implementation".to_string(),
                            span: primary.span().ty().resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "conflicts with this trait implementation".to_string(),
                            span: conflict_with.span().ty().resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                },
                TraitImplConflictPrimary::VirtualContract(contract) => CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "conflicting trait implementations".to_string(),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "this trait implementation".to_string(),
                            span: conflict_with.span().ty().resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message:
                                "conflicts with the implicit `Contract` implementation for this contract"
                                    .to_string(),
                            span: contract.span().name().resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                },
            },

            Self::CyclicSuperTraits(traits) => {
                let span = |t: &Trait| t.span().name().resolve(db);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: "cyclic trait bounds are not allowed".to_string(),
                    sub_diagnostics: {
                        let mut subs = vec![SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: "trait cycle detected here".to_string(),
                            span: span(traits.first().unwrap()),
                        }];
                        subs.extend(traits.iter().skip(1).map(|t| SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "cycle continues here".to_string(),
                            span: span(t),
                        }));
                        subs
                    },
                    notes: vec![],
                    error_code,
                }
            }

            Self::CyclicTraitRef(impl_trait) => primary_diag(
                Severity::Error,
                "cyclic trait reference prevented lowering this impl",
                "trait lowering entered a dependency cycle here",
                impl_trait.span().trait_ref().resolve(db),
                error_code,
            ),

            Self::ImplHeaderAssocTypeBinding { span, name } => {
                let name = name.data(db);
                primary_diag(
                    Severity::Error,
                    "associated type bindings are not allowed in an impl header",
                    format!("define `{name}` in the impl body with `type {name} = ...`"),
                    span.resolve(db),
                    error_code,
                )
            }

            Self::DuplicateMember {
                primary,
                conflict_with,
                name,
            } => {
                let name = name.data(db);
                CompleteDiagnostic {
                    severity: Severity::Error,
                    message: format!("duplicate definition of `{name}`"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("`{name}` is defined more than once"),
                            span: primary.resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "conflicts with this definition".to_string(),
                            span: conflict_with.resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }
        }
    }
}

impl DiagnosticVoucher for TraitConstraintDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::TraitSatisfaction, self.local_code());
        let severity = Severity::Error;
        match self {
            Self::KindMismatch { primary, trait_def } => CompleteDiagnostic {
                severity,
                message: "type doesn't satisfy required kind bound".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "type doesn't satisfy required kind bound here".to_string(),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "trait is defined here".to_string(),
                        span: trait_def.span().name().resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::TraitArgNumMismatch {
                span,
                expected,
                given,
            } => primary_diag(
                severity,
                "given trait argument number mismatch",
                format!("expected {expected} arguments here, but {given} given"),
                span.resolve(db),
                error_code,
            ),

            Self::TraitArgKindMismatch {
                span,
                expected,
                actual,
            } => {
                let actual_kind = actual.kind(db);
                let ty_display = actual.pretty_print(db);

                primary_diag(
                    severity,
                    "given trait argument kind mismatch",
                    format_kind_mismatch(db, expected, Some(ty_display), actual_kind),
                    span.resolve(db),
                    error_code,
                )
            }

            Self::TraitBoundNotSat {
                span,
                primary_goal,
                unsat_subgoal,
                required_by,
            } => {
                let msg = format!(
                    "`{}` doesn't implement `{}`",
                    primary_goal.self_ty(db).pretty_print(db),
                    primary_goal.pretty_print(db, false)
                );

                // Only surface the specific unsatisfied sub-goal when its trait
                // is visible from where the error is reported. A bound on a
                // trait the reader cannot name (e.g. a private sealed marker in
                // another module) is unactionable noise, so we keep just the
                // primary goal in that case.
                let visible_unsat = unsat_subgoal.filter(|unsat| {
                    let Some(from_scope) = span.scope() else {
                        return true;
                    };
                    is_scope_visible_from(db, unsat.def(db).scope(), from_scope)
                });

                let unsat_subgoal = visible_unsat.map(|unsat| {
                    format!(
                        "trait bound `{}` is not satisfied",
                        unsat.pretty_print(db, true)
                    )
                });

                let mut sub_diagnostics = vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message: msg,
                    span: span.resolve(db),
                }];

                if let Some(subgoal) = unsat_subgoal {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: subgoal,
                        span: span.resolve(db),
                    });
                }

                if let Some(required_by) = required_by {
                    sub_diagnostics.push(SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: format_call_constraint_source(db, required_by),
                        span: required_by.bound_span.resolve(db),
                    });
                }

                // A function item's type names it alone; give its shape.
                let notes = func_item_callable_inst(db, *primary_goal)
                    .map(|inst| {
                        format!(
                            "`{}` is `{}`",
                            primary_goal.self_ty(db).pretty_print(db),
                            inst.pretty_print(db, false)
                        )
                    })
                    .into_iter()
                    .collect();

                CompleteDiagnostic {
                    severity,
                    message: "trait bound is not satisfied".to_string(),
                    sub_diagnostics,
                    notes,
                    error_code,
                }
            }

            Self::InfiniteBoundRecursion(span, msg) => primary_diag(
                severity,
                "infinite trait bound recursion",
                msg.to_string(),
                span.resolve(db),
                error_code,
            ),

            Self::ConcreteTypeBound(span, ty) => primary_diag(
                severity,
                "trait bound for concrete type is not allowed",
                format!("`{}` is a concrete type", ty.pretty_print(db)),
                span.resolve(db),
                error_code,
            ),

            Self::ConstTyBound(span, ty) => primary_diag(
                severity,
                "trait bound for const type is not allowed",
                format!("`{}` is a const type", ty.pretty_print(db)),
                span.resolve(db),
                error_code,
            ),

            Self::SelfDefinedAssocTy(span, ty) => {
                let (kind, name) = match ty.data(db) {
                    TyData::AssocTy(assoc) => (
                        if assoc.is_shape(db) { "shape" } else { "type" },
                        format!(
                            "<{} as {}>::{}",
                            assoc.trait_.self_ty(db).pretty_print(db),
                            assoc.trait_.as_predicate(db).pretty_print(db, false),
                            assoc.name.data(db)
                        ),
                    ),
                    _ => ("type", ty.pretty_print(db).to_string()),
                };
                primary_diag(
                    severity,
                    format!("associated {kind} is defined by itself"),
                    format!("`{name}` is given a {kind} that contains it"),
                    span.resolve(db),
                    error_code,
                )
            }
        }
    }
}

impl DiagnosticVoucher for ImplDiag<'_> {
    fn to_complete(&self, db: &dyn SpannedHirAnalysisDb) -> CompleteDiagnostic {
        let error_code = GlobalErrorCode::new(DiagnosticPass::TraitSatisfaction, self.local_code());
        let severity = Severity::Error;

        match self {
            Self::ConflictMethodImpl {
                primary,
                conflict_with,
            } => CompleteDiagnostic {
                severity,
                message: "conflicting method implementations".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "".into(),
                        span: primary.name_span().resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "".into(),
                        span: conflict_with.name_span().resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::MethodNotDefinedInTrait {
                primary,
                trait_,
                method_name,
            } => primary_diag(
                severity,
                "method not defined in trait",
                format!(
                    "method `{}` is not defined in trait `{}`",
                    method_name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::NotAllTraitItemsImplemented {
                primary,
                not_implemented,
            } => {
                let missing = not_implemented
                    .iter()
                    .map(|id| id.data(db).as_str())
                    .collect::<Vec<_>>()
                    .join(", ");

                primary_diag(
                    severity,
                    "not all trait methods are implemented",
                    format!("missing implementations: {missing}"),
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::MethodTypeParamNumMismatch { trait_m, impl_m } => {
                let impl_params = impl_m.explicit_params(db);
                let trait_params = trait_m.explicit_params(db);

                primary_diag(
                    severity,
                    "method type parameter count mismatch",
                    format!(
                        "expected {} type parameters, but {} given",
                        trait_params.len(),
                        impl_params.len(),
                    ),
                    impl_m.name_span().resolve(db),
                    error_code,
                )
            }

            Self::MethodTypeParamKindMismatch {
                trait_m,
                impl_m,
                param_idx,
                expected_const_ty,
                given_const_ty,
            } => {
                let trait_param = trait_m.explicit_params(db)[*param_idx];
                let impl_param = impl_m.explicit_params(db)[*param_idx];
                let message = match (*expected_const_ty, *given_const_ty) {
                    (None, None) => {
                        format_kind_mismatch(db, trait_param.kind(db), None, impl_param.kind(db))
                    }
                    (None, Some(impl_const_ty)) => {
                        let trait_kind = trait_param.kind(db).pretty_print(db);
                        if impl_const_ty.has_invalid(db) {
                            format!(
                                "expected a type parameter of `{trait_kind}` kind, but a const parameter is given"
                            )
                        } else {
                            format!(
                                "expected a type parameter of `{trait_kind}` kind, but a const parameter of type `{}` is given",
                                impl_const_ty.pretty_print(db),
                            )
                        }
                    }
                    (Some(trait_const_ty), None) => {
                        let impl_kind = impl_param.kind(db).pretty_print(db);
                        if trait_const_ty.has_invalid(db) {
                            format!(
                                "expected a const parameter, but a type parameter of `{impl_kind}` kind is given"
                            )
                        } else {
                            format!(
                                "expected a const parameter of type `{}`, but a type parameter of `{impl_kind}` kind is given",
                                trait_const_ty.pretty_print(db),
                            )
                        }
                    }
                    (Some(trait_const_ty), Some(impl_const_ty)) => format!(
                        "expected a const parameter of type `{}`, but a const parameter of type `{}` is given",
                        trait_const_ty.pretty_print(db),
                        impl_const_ty.pretty_print(db),
                    ),
                };

                // Prefer to highlight the specific generic type parameter that
                // mismatches, falling back to the whole parameter list if we
                // cannot resolve it (e.g., for variant constructors).
                let span = match impl_m {
                    CallableDef::Func(func) => {
                        let owner = GenericParamOwner::Func(*func);

                        owner
                            .params(db)
                            .nth(*param_idx)
                            .and_then(|p| {
                                p.name_span().resolve(db).or_else(|| p.span().resolve(db))
                            })
                            .or_else(|| impl_m.param_list_span().resolve(db))
                    }
                    _ => impl_m.param_list_span().resolve(db),
                };

                primary_diag(
                    severity,
                    "method type parameter kind mismatch",
                    message,
                    span,
                    error_code,
                )
            }

            Self::MethodArgNumMismatch {
                impl_m, expected, ..
            } => primary_diag(
                severity,
                "method argument count mismatch",
                format!(
                    "expected {expected} arguments, but {} given",
                    impl_m.arg_tys(db).len(),
                ),
                impl_m.param_list_span().resolve(db),
                error_code,
            ),

            Self::SpreadNotListed {
                trait_m,
                impl_m,
                shape,
            } => CompleteDiagnostic {
                severity,
                message: format!(
                    "cannot implement `{}`: its parameters are not known",
                    impl_m.name(db).expect("methods have names").data(db)
                ),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "the trait's spread is `..{}` here, which lists no known parameters",
                            shape.pretty_print(db)
                        ),
                        span: impl_m.param_list_span().resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "spread declared here".to_string(),
                        span: trait_m
                            .param_span(trait_m.spread(db).expect("the trait method spreads"))
                            .resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::MethodArgLabelMismatch {
                trait_m,
                impl_m,
                param_idx,
            } => CompleteDiagnostic {
                severity,
                message: "method argument label mismatch".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "expected `{}` label, but the given label is `{}`",
                            trait_m
                                .param_label_or_name(db, trait_m.declared_param(db, *param_idx))
                                .unwrap()
                                .pretty_print(db),
                            impl_m
                                .param_label_or_name(db, *param_idx)
                                .unwrap()
                                .pretty_print(db),
                        ),
                        span: impl_m.param_span(*param_idx).resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "argument label defined here".to_string(),
                        span: trait_m
                            .param_span(trait_m.declared_param(db, *param_idx))
                            .resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::MethodArgTyMismatch {
                trait_m,
                impl_m,
                trait_m_ty,
                impl_m_ty,
                param_idx,
                trait_mode,
                impl_mode,
                spread_part,
            } => {
                let method_name = impl_m.name(db).expect("methods have names").data(db);
                let expected = match spread_part {
                    Some(part) => part.pretty_print_product(db),
                    None => {
                        format_method_param_ty(db, *trait_m, *param_idx, *trait_m_ty, *trait_mode)
                    }
                };
                let found = format_method_param_ty(db, *impl_m, *param_idx, *impl_m_ty, *impl_mode);

                CompleteDiagnostic {
                    severity,
                    message: format!("method `{method_name}` has incompatible argument type"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!("expected `{expected}`, found `{found}`"),
                            span: impl_m.param_span(*param_idx).resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "trait requires this type".to_string(),
                            span: trait_m
                                .param_span(trait_m.declared_param(db, *param_idx))
                                .resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::MethodRetTyMismatch {
                trait_m,
                impl_m,
                trait_ty,
                impl_ty,
                trait_mode,
                impl_mode,
            } => {
                let method_name = impl_m.name(db).expect("methods have names").data(db);
                // A projection's return is its shape.
                let render = |callable: &CallableDef, ty: &TyId, mode| {
                    callable.ret_shape(db, mode).map_or_else(
                        || ty.pretty_print(db).to_string(),
                        |shape| shape.skip_binder().pretty_print(db),
                    )
                };

                CompleteDiagnostic {
                    severity,
                    message: format!("method `{method_name}` has incompatible return type"),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: format!(
                                "expected `{}`, found `{}`",
                                render(trait_m, trait_ty, *trait_mode),
                                render(impl_m, impl_ty, *impl_mode),
                            ),
                            span: impl_m.name_span().resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "trait requires this return type".to_string(),
                            span: trait_m.name_span().resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::MethodEffectMismatch {
                trait_m,
                impl_m,
                mode,
            } => {
                let count = |m: CallableDef| match m {
                    CallableDef::Func(func) => {
                        func.effect_requirements(db, func.modes(db)[0]).len()
                    }
                    CallableDef::VariantCtor(_) | CallableDef::StructCtor(_) => 0,
                };
                let (trait_count, impl_count) = (count(*trait_m), count(*impl_m));
                let detail = if trait_count == impl_count {
                    let at = match mode {
                        Some(BorrowKind::Ref) => " at `ref`",
                        Some(BorrowKind::Mut) => " at `mut`",
                        None => "",
                    };
                    format!("effect keys or mutability differ from the trait method{at}")
                } else {
                    format!("expected {trait_count} effects, found {impl_count}")
                };
                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "method `{}` has incompatible effects",
                        impl_m.name(db).expect("methods have names").data(db),
                    ),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: detail,
                            span: impl_m.name_span().resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: "trait requires these effects".to_string(),
                            span: trait_m.name_span().resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::PartialMutImpl {
                primary,
                given,
                missing,
            } => CompleteDiagnostic {
                severity,
                message: format!(
                    "this implementation gives `{}` its `mut` mode but not `{}`",
                    given.data(db),
                    missing.data(db)
                ),
                sub_diagnostics: vec![SubDiagnostic {
                    style: LabelStyle::Primary,
                    message:
                        "every `mut?` method of the trait has its `mut` mode here, or none does"
                            .to_string(),
                    span: primary.resolve(db),
                }],
                notes: vec![format!(
                    "write `{}` with `mut?` or add its `mut` body, or write `{}` without `mut?`",
                    missing.data(db),
                    given.data(db)
                )],
                error_code,
            },

            Self::MethodMaybeMutMismatch { trait_m, impl_m } => CompleteDiagnostic {
                severity,
                message: format!(
                    "method `{}` is `mut?`, but the trait method is not",
                    impl_m.name(db).expect("methods have names").data(db),
                ),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: "this method takes the mode it is called at".to_string(),
                        span: impl_m.name_span().resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "trait method has no mode".to_string(),
                        span: trait_m.name_span().resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::MethodUnsafeMismatch { trait_m, impl_m } => {
                let (impl_label, trait_label) = if matches!(trait_m, CallableDef::Func(func) if func.is_unsafe(db))
                {
                    ("this method is not `unsafe`", "trait method is `unsafe`")
                } else {
                    ("this method is `unsafe`", "trait method is not `unsafe`")
                };
                CompleteDiagnostic {
                    severity,
                    message: format!(
                        "method `{}` must match the unsafety of the trait method",
                        impl_m.name(db).expect("methods have names").data(db),
                    ),
                    sub_diagnostics: vec![
                        SubDiagnostic {
                            style: LabelStyle::Primary,
                            message: impl_label.to_string(),
                            span: impl_m.name_span().resolve(db),
                        },
                        SubDiagnostic {
                            style: LabelStyle::Secondary,
                            message: trait_label.to_string(),
                            span: trait_m.name_span().resolve(db),
                        },
                    ],
                    notes: vec![],
                    error_code,
                }
            }

            Self::MethodStricterBound {
                span,
                stricter_bounds,
            } => {
                // TODO sort!
                // unsatisfied_goals.sort_by_key(|goal| goal.self_ty(db).pretty_print(db));

                let message = format!(
                    "method has stricter bounds than the declared method in the trait: {}",
                    stricter_bounds
                        .iter()
                        .map(|pred| format!("`{}`", pred.pretty_print(db, true)))
                        .join(", ")
                );
                primary_diag(
                    severity,
                    "method has stricter bounds than trait",
                    message,
                    span.resolve(db),
                    error_code,
                )
            }

            Self::InvalidSelfType {
                span,
                expected,
                given,
            } => {
                let message = if expected.is_trait_self(db) {
                    format!(
                        "type of `self` must start with `Self`, but the given type is `{}`",
                        given.pretty_print(db),
                    )
                } else {
                    format!(
                        "type of `self` must start with `Self` or `{}`, but the given type is `{}`",
                        expected.pretty_print(db),
                        given.pretty_print(db),
                    )
                };

                primary_diag(
                    severity,
                    "invalid type for `self` parameter",
                    message,
                    span.resolve(db),
                    error_code,
                )
            }

            Self::InherentImplIsNotAllowed {
                primary,
                ty,
                is_nominal,
                is_goal,
            } => {
                let msg = if *is_goal {
                    format!(
                        "inherent impl is not allowed for `{ty}`, which names a trait requirement"
                    )
                } else if *is_nominal {
                    format!("inherent impl is not allowed for foreign type `{ty}`")
                } else {
                    "inherent impl is not allowed for non nominal type".to_string()
                };

                primary_diag(
                    severity,
                    "invalid inherent implementation",
                    msg,
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::TypeNotDefinedInTrait {
                primary,
                trait_,
                type_name,
            } => primary_diag(
                severity,
                "associated type not defined in trait",
                format!(
                    "associated type `{}` is not defined in trait `{}`",
                    type_name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::AccessItemNotDefinedInTrait {
                primary,
                trait_,
                name,
            } => primary_diag(
                severity,
                "associated effect row not defined in trait",
                format!(
                    "associated effect row `{}` is not defined in trait `{}`",
                    name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::CompilerImplementedTrait { primary, trait_ } => primary_diag(
                severity,
                "trait implemented by the compiler",
                format!(
                    "`{}` is implemented by the compiler and cannot be implemented",
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::CopyFieldNotCopy {
                primary,
                ty,
                field_ty,
            } => {
                let ty = ty.pretty_print(db);
                let field_ty = field_ty.pretty_print(db);
                let mut diag = primary_diag(
                    severity,
                    format!("`{ty}` cannot be `Copy`"),
                    format!("`{ty}` has a field of type `{field_ty}`, which is not `Copy`"),
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a copy copies every field, so two copies of a field that owns memory would be two owners of it; a generic field needs a `Copy` bound on the implementation"
                        .to_string(),
                );
                diag
            }

            Self::CyclicEffectRow { primary, name } => {
                let name = name.data(db);
                let mut diag = primary_diag(
                    severity,
                    format!("the effect row `{name}` names itself"),
                    format!("expanding `{name}` through the rows it names comes back to it"),
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "an effect row must end in effects, or in other rows that do".to_string(),
                );
                diag
            }

            Self::DropImplNotGeneric { primary, ty } => {
                let ty = ty.pretty_print(db);
                let mut diag = primary_diag(
                    severity,
                    format!("`Drop` cannot be implemented for `{ty}`"),
                    "not a struct or enum applied to the implementation's own distinct parameters",
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a drop runs for every value of a type, so its implementation covers the whole type, as `impl<T> Drop for Buf<T>` does"
                        .to_string(),
                );
                diag
            }

            Self::DropStricterBound {
                primary,
                ty,
                stricter_bounds,
            } => {
                let ty = ty.pretty_print(db);
                let mut diag = primary_diag(
                    severity,
                    format!("`Drop` for `{ty}` has bounds `{ty}` does not declare"),
                    format!(
                        "not declared by `{ty}`: {}",
                        stricter_bounds
                            .iter()
                            .map(|pred| format!("`{}`", pred.pretty_print(db, true)))
                            .join(", ")
                    ),
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a drop runs for every value of a type, so its implementation needs only the type's own bounds"
                        .to_string(),
                );
                diag
            }

            Self::DropEffects { primary } => {
                let mut diag = primary_diag(
                    severity,
                    "`drop` cannot declare effects".to_string(),
                    "a drop runs where no call is written, so nothing provides these".to_string(),
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a destructor may use only the value it destroys and what that value holds"
                        .to_string(),
                );
                diag
            }

            Self::DropOnCopy { primary, ty } => {
                let ty = ty.pretty_print(db);
                let mut diag = primary_diag(
                    severity,
                    format!("`{ty}` cannot implement both `Copy` and `Drop`"),
                    format!("`{ty}` has a `Copy` implementation"),
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a copy duplicates whatever the value owns, and each copy would destroy it again"
                        .to_string(),
                );
                diag
            }

            Self::BlanketCopy { primary } => {
                let mut diag = primary_diag(
                    severity,
                    "`Copy` cannot be implemented for a type parameter",
                    "this would make every type the bounds admit `Copy`",
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "a `Copy` type's fields must be `Copy`, and a `#[view]` or state-only type has no copies; implement `Copy` for each type, where those are checked"
                        .to_string(),
                );
                diag
            }

            Self::UnsafeImplMismatch { primary, trait_ } => {
                let name = trait_.name(db).unwrap().data(db);
                if trait_.is_unsafe(db) {
                    let mut diag = primary_diag(
                        severity,
                        format!("implementing `{name}` requires `unsafe impl`"),
                        format!("`{name}` is an `unsafe trait`"),
                        primary.resolve(db),
                        error_code,
                    );
                    diag.notes.push(
                        "an `unsafe impl` asserts the contract the trait documents, which the compiler relies on without checking it"
                            .to_string(),
                    );
                    diag
                } else {
                    primary_diag(
                        severity,
                        format!("`{name}` is not an `unsafe trait`"),
                        "remove `unsafe` from this `impl`",
                        primary.resolve(db),
                        error_code,
                    )
                }
            }

            Self::PinNotStateSpace { primary } => {
                let mut diag = primary_diag(
                    severity,
                    "a type is pinned to a state space",
                    "this type is not `Storage` or `Transient`",
                    primary.resolve(db),
                    error_code,
                );
                diag.notes.push(
                    "give `type Space = Storage` or `type Space = Transient` (`core::marker`), or another pinned type's space, `P::Space`"
                        .to_string(),
                );
                diag
            }

            Self::MissingAssociatedType {
                primary,
                type_name,
                trait_,
            } => {
                let item = if trait_
                    .assoc_ty(db, *type_name)
                    .is_some_and(AssocTyDecl::is_shape)
                {
                    "shape"
                } else {
                    "type"
                };
                primary_diag(
                    severity,
                    format!("missing associated {item} in trait implementation"),
                    format!(
                        "missing associated {item} `{}` from trait `{}`",
                        type_name.data(db),
                        trait_.name(db).unwrap().data(db)
                    ),
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::ShapeGrantsMut {
                primary,
                name,
                param,
                bound,
            } => primary_diag(
                severity,
                format!(
                    "`{}` grants `mut` where it is named at `ref`",
                    name.data(db)
                ),
                match param {
                    Some(param) => format!(
                        "`{}` is a shape parameter, whose accesses may be `mut` at any mode",
                        param.pretty_print(db)
                    ),
                    None if *bound => format!(
                        "a shape's accesses are at most its mode: bind `{}<mut>` for a `mut` access",
                        name.data(db)
                    ),
                    None => {
                        "a shape's accesses are at most its mode: write `mut?` for an access at it"
                            .to_string()
                    }
                },
                primary.resolve(db),
                error_code,
            ),

            Self::ShapeWithoutAccess {
                primary,
                name,
                trait_,
            } => primary_diag(
                severity,
                format!("`{}` has no access", name.data(db)),
                format!(
                    "`{}` returns it as a projection, so it needs a `ref`, `mut?` or `mut` part",
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::AssocShapeMismatch {
                primary,
                trait_,
                name,
                is_shape,
            } => {
                let item = if *is_shape { "shape" } else { "type" };
                primary_diag(
                    severity,
                    format!(
                        "`{}` is an associated {item} of `{}`",
                        name.data(db),
                        trait_.name(db).unwrap().data(db)
                    ),
                    format!("give it with `{item} {} = ..`", name.data(db)),
                    primary.resolve(db),
                    error_code,
                )
            }

            Self::MissingAssociatedConstValue {
                primary,
                const_name,
                trait_,
            } => primary_diag(
                severity,
                "missing associated const value in trait implementation",
                format!(
                    "missing value for associated const `{}` from trait `{}`",
                    const_name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::ConstNotDefinedInTrait {
                primary,
                trait_,
                const_name,
            } => primary_diag(
                severity,
                "associated const not defined in trait",
                format!(
                    "associated const `{}` is not defined in trait `{}`",
                    const_name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::MissingAssociatedConst {
                primary,
                const_name,
                trait_,
            } => primary_diag(
                severity,
                "missing associated const in trait implementation",
                format!(
                    "missing associated const `{}` from trait `{}`",
                    const_name.data(db),
                    trait_.name(db).unwrap().data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::ConstTyMismatchWithTrait {
                primary,
                trait_decl_span,
                const_name,
                trait_ty,
                impl_ty,
            } => CompleteDiagnostic {
                severity,
                message: format!(
                    "associated const `{}` has incompatible type",
                    const_name.data(db)
                ),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "expected `{}`, found `{}`",
                            trait_ty.pretty_print(db),
                            impl_ty.pretty_print(db),
                        ),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "trait requires this type".to_string(),
                        span: trait_decl_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::RecursiveAssocConst {
                primary,
                const_name,
            } => primary_diag(
                severity,
                format!(
                    "associated const `{}` has a recursive definition",
                    const_name.data(db)
                ),
                format!(
                    "`{}` cannot be evaluated to a concrete value",
                    const_name.data(db)
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::InherentConstMissingValue {
                primary,
                const_name,
            } => primary_diag(
                severity,
                "missing value for associated const",
                format!(
                    "associated const `{}` in an `impl` block must have a value",
                    const_name.data(db),
                ),
                primary.resolve(db),
                error_code,
            ),

            Self::InherentConstConflict {
                primary,
                conflict_with,
                const_name,
            } => CompleteDiagnostic {
                severity,
                message: "conflicting associated const definitions".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!("`{}` is defined more than once", const_name.data(db)),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "previous definition here".into(),
                        span: conflict_with.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::InherentConstShadowsVariant {
                primary,
                variant_span,
                const_name,
            } => CompleteDiagnostic {
                severity,
                message: "associated const conflicts with enum variant".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "associated const `{}` has the same name as a variant of the enum",
                            const_name.data(db),
                        ),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "variant defined here".into(),
                        span: variant_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },

            Self::InherentConstShadowsFn {
                primary,
                fn_span,
                const_name,
            } => CompleteDiagnostic {
                severity,
                message: "associated const conflicts with associated function".to_string(),
                sub_diagnostics: vec![
                    SubDiagnostic {
                        style: LabelStyle::Primary,
                        message: format!(
                            "associated const `{}` has the same name as an associated function, \
                             which it would make unreachable",
                            const_name.data(db),
                        ),
                        span: primary.resolve(db),
                    },
                    SubDiagnostic {
                        style: LabelStyle::Secondary,
                        message: "function defined here".into(),
                        span: fn_span.resolve(db),
                    },
                ],
                notes: vec![],
                error_code,
            },
        }
    }
}

/// The label naming the unsafe split whose `mut` binding asked a call in it
/// for `mut`.
fn split_demand_label<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    split: &Option<DynLazySpan<'db>>,
) -> Option<SubDiagnostic> {
    split.as_ref().map(|split| SubDiagnostic {
        style: LabelStyle::Secondary,
        message: "a `mut` binding of this unsafe split asks each access in it for `mut`"
            .to_string(),
        span: split.resolve(db),
    })
}

/// The labels naming the read accesses that kept an unsafe split from
/// granting `mut`.
fn split_read_labels<'db>(
    db: &'db dyn SpannedHirAnalysisDb,
    split_reads: &[DynLazySpan<'db>],
) -> impl Iterator<Item = SubDiagnostic> {
    split_reads.iter().map(move |span| SubDiagnostic {
        style: LabelStyle::Secondary,
        message: "this read access keeps the unsafe split from granting `mut`".to_string(),
        span: span.resolve(db),
    })
}

#[cfg(test)]
mod tests {
    use super::DiagnosticVoucher;
    use crate::analysis::ty::{
        diagnostics::{BodyDiag, EffectDiagKey, MissingEffectSite},
        effects::rows::RowKey,
        trait_def::TraitInstId,
        ty_def::{InvalidCause, TyId},
        ty_lower::collect_generic_params,
    };
    use crate::hir_def::{ItemKind, ModeMarker};
    use crate::test_db::HirAnalysisTestDb;
    use camino::Utf8PathBuf;
    use common::indexmap::IndexMap;

    #[test]
    fn effect_provider_mismatch_prints_instantiated_trait_key() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("effect_provider_mismatch_key.fe"),
            r#"
pub trait TraitStore<B> {
    fn flush(mut self)
}
fn callee<B>() uses (s: TraitStore<B>) {}
fn caller<A>() {
    callee<A>()
}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let mut trait_def = None;
        let mut callee = None;
        let mut caller = None;
        for item in top_mod.children_non_nested(&db) {
            match item {
                ItemKind::Trait(t)
                    if t.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "TraitStore") =>
                {
                    trait_def = Some(t);
                }
                ItemKind::Func(f)
                    if f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "callee") =>
                {
                    callee = Some(f);
                }
                ItemKind::Func(f)
                    if f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "caller") =>
                {
                    caller = Some(f);
                }
                _ => {}
            }
        }
        let trait_def = trait_def.unwrap();
        let callee = callee.unwrap();
        let caller = caller.unwrap();
        let caller_a = collect_generic_params(&db, caller.into()).params(&db)[0];
        let hir = callee.effects(&db).data(&db)[0].key_ty.to_opt().unwrap();
        let inst = TraitInstId::new(
            &db,
            trait_def,
            vec![TyId::invalid(&db, InvalidCause::Other), caller_a],
            IndexMap::new(),
            ModeMarker::None,
        );
        let span: crate::span::DynLazySpan<'_> = caller.span().name().into();
        let diag = BodyDiag::EffectProviderMismatch {
            primary: span.clone(),
            func: callee,
            key: Box::new(EffectDiagKey::Trait {
                hir,
                inst,
                qualify_assoc_tys: false,
                scope: caller.scope(),
            }),
            expected: TyId::u8(&db),
            given: TyId::u256(&db),
            provided_span: Some(span),
        };
        let complete = diag.to_complete(&db);
        assert_eq!(
            complete.message,
            "effect provider mismatch for `TraitStore<A>` when calling `callee`"
        );
        assert_eq!(
            complete.sub_diagnostics[0].message,
            "expected effect provider `u8`, found `u256` for `TraitStore<A>`"
        );
        assert_eq!(
            complete.sub_diagnostics[1].message,
            "effect `TraitStore<A>` is provided here"
        );
        assert_eq!(
            EffectDiagKey::written(hir).pretty_print(&db),
            "TraitStore<B>"
        );
    }

    #[test]
    fn missing_row_formats_qualified_and_const_sites() {
        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("missing_row_sites.fe"),
            r#"
pub trait Handles<M> {
    uses E
}
pub struct Blur {}
fn callee<A: Handles<Blur>>() uses (<A as Handles<Blur>>::E) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let mut handles = None;
        let mut blur = None;
        let mut callee = None;
        for item in top_mod.children_non_nested(&db) {
            match item {
                ItemKind::Trait(t)
                    if t.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "Handles") =>
                {
                    handles = Some(t);
                }
                ItemKind::Struct(s)
                    if s.name(&db).to_opt().is_some_and(|n| n.data(&db) == "Blur") =>
                {
                    blur = Some(s);
                }
                ItemKind::Func(f)
                    if f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "callee") =>
                {
                    callee = Some(f);
                }
                _ => {}
            }
        }
        let handles = handles.unwrap();
        let blur = blur.unwrap();
        let callee = callee.unwrap();
        let caller_a = collect_generic_params(&db, callee.into()).params(&db)[0];
        let blur_ty = TyId::adt(&db, crate::core::adt_lower::lower_adt(&db, blur.into()));
        let inst = TraitInstId::new(
            &db,
            handles,
            vec![caller_a, blur_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let row = RowKey { inst, row: 0 };
        let span: crate::span::DynLazySpan<'_> = callee.span().name().into();

        let qualified_fn = BodyDiag::MissingRow {
            primary: span.clone(),
            func: callee,
            row,
            qualified: true,
            qualify_assoc_tys: false,
            scope: callee.scope(),
            site: MissingEffectSite::Function,
        }
        .to_complete(&db);
        assert_eq!(
            qualified_fn.message,
            "missing effect row `<A as Handles<Blur>>::E` required by `callee`"
        );
        assert_eq!(
            qualified_fn.notes,
            vec![
                "a row whose implementation is not known here is forwarded: require `<A as Handles<Blur>>::E` in the enclosing `uses` clause"
            ]
        );

        let unqualified_const = BodyDiag::MissingRow {
            primary: span.clone(),
            func: callee,
            row,
            qualified: false,
            qualify_assoc_tys: false,
            scope: callee.scope(),
            site: MissingEffectSite::Const,
        }
        .to_complete(&db);
        assert_eq!(
            unqualified_const.message,
            "missing effect row `A::E` required by `callee`"
        );
        assert_eq!(
            unqualified_const.notes,
            vec![
                "a `const` item receives its effects from the compile-time root and cannot forward an abstract effect row"
            ]
        );

        let anon_const = BodyDiag::MissingRow {
            primary: span.clone(),
            func: callee,
            row,
            qualified: true,
            qualify_assoc_tys: false,
            scope: callee.scope(),
            site: MissingEffectSite::AnonConst,
        }
        .to_complete(&db);
        assert_eq!(
            anon_const.notes,
            vec!["type-level constant expressions cannot inherit effects from the enclosing item"]
        );

        let mut assoc_db = HirAnalysisTestDb::default();
        let assoc_file = assoc_db.new_stand_alone(
            Utf8PathBuf::from("missing_row_assoc_qual.fe"),
            r#"
pub trait Bump {
    uses E
}
pub trait Left {
    type Inner: Bump
}
fn need_left<H: Left>() uses (<H as Left>::Inner::E) {}
"#,
        );
        let (assoc_mod, _) = assoc_db.top_mod(assoc_file);
        let mut bump = None;
        let mut left = None;
        let mut need_left = None;
        for item in assoc_mod.children_non_nested(&assoc_db) {
            match item {
                ItemKind::Trait(t)
                    if t.name(&assoc_db)
                        .to_opt()
                        .is_some_and(|n| n.data(&assoc_db) == "Bump") =>
                {
                    bump = Some(t);
                }
                ItemKind::Trait(t)
                    if t.name(&assoc_db)
                        .to_opt()
                        .is_some_and(|n| n.data(&assoc_db) == "Left") =>
                {
                    left = Some(t);
                }
                ItemKind::Func(f)
                    if f.name(&assoc_db)
                        .to_opt()
                        .is_some_and(|n| n.data(&assoc_db) == "need_left") =>
                {
                    need_left = Some(f);
                }
                _ => {}
            }
        }
        let bump = bump.unwrap();
        let left = left.unwrap();
        let need_left = need_left.unwrap();
        let h_ty = collect_generic_params(&assoc_db, need_left.into()).params(&assoc_db)[0];
        let left_ref = crate::analysis::ty::trait_def::TraitRefId::new(&assoc_db, left, vec![h_ty]);
        let inner_name = crate::hir_def::IdentId::new(&assoc_db, "Inner".to_string());
        let inner_ty = TyId::assoc_ty(&assoc_db, left_ref, inner_name);
        let bump_inst = TraitInstId::new(
            &assoc_db,
            bump,
            vec![inner_ty],
            IndexMap::new(),
            ModeMarker::None,
        );
        let assoc_row = RowKey {
            inst: bump_inst,
            row: 0,
        };
        let assoc_span: crate::span::DynLazySpan<'_> = need_left.span().name().into();
        let assoc_diag = BodyDiag::MissingRow {
            primary: assoc_span,
            func: need_left,
            row: assoc_row,
            qualified: false,
            qualify_assoc_tys: true,
            scope: need_left.scope(),
            site: MissingEffectSite::Function,
        }
        .to_complete(&assoc_db);
        assert_eq!(
            assoc_diag.message,
            "missing effect row `<H as Left>::Inner::E` required by `need_left`"
        );
    }

    #[test]
    fn cross_ingot_effect_diag_distinguishes_same_named_traits() {
        use common::{
            InputDb,
            dependencies::{DependencyAlias, DependencyArguments},
        };
        use url::Url;

        let mut db = HirAnalysisTestDb::default();
        let alpha_url = Url::parse("file:///alpha/").unwrap();
        let beta_url = Url::parse("file:///beta/").unwrap();
        let app_url = Url::parse("file:///app/").unwrap();

        db.workspace().touch(
            &mut db,
            alpha_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"alpha\"\nversion = \"0.1.0\"\n".into()),
        );
        db.workspace().touch(
            &mut db,
            alpha_url.join("src/lib.fe").unwrap(),
            Some("pub trait Store<T> {}\npub fn read_alpha<T>() uses (s: Store<T>) {}\n".into()),
        );
        db.workspace().touch(
            &mut db,
            beta_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"beta\"\nversion = \"0.1.0\"\n".into()),
        );
        db.workspace().touch(
            &mut db,
            beta_url.join("src/lib.fe").unwrap(),
            Some("pub trait Store<T> {}\npub fn read_beta<T>() uses (s: Store<T>) {}\n".into()),
        );
        db.workspace().touch(
            &mut db,
            app_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n".into()),
        );
        let app_lib = db.workspace().touch(
            &mut db,
            app_url.join("src/lib.fe").unwrap(),
            Some(
                r#"
fn caller<A>() {
    alpha::read_alpha<A>()
    beta::read_beta<A>()
}
"#
                .into(),
            ),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &app_url,
            &alpha_url,
            DependencyAlias::new("alpha"),
            DependencyArguments::default(),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &app_url,
            &beta_url,
            DependencyAlias::new("beta"),
            DependencyArguments::default(),
        );

        let (app_mod, _) = db.top_mod(app_lib);
        use crate::analysis::analysis_pass::ModuleAnalysisPass;
        let diags = crate::analysis::analysis_pass::ParsingPass {}.run_on_module(&db, app_mod);
        assert!(
            diags.is_empty(),
            "unexpected parse diags: {:?}",
            diags
                .iter()
                .map(|d| d.to_complete(&db).message)
                .collect::<Vec<_>>()
        );
        let body_diags = crate::analysis::ty::ty_check::check_func_body(
            &db,
            app_mod
                .children_non_nested(&db)
                .find_map(|item| match item {
                    ItemKind::Func(f) => Some(f),
                    _ => None,
                })
                .unwrap(),
        );
        let messages: Vec<String> = body_diags
            .0
            .iter()
            .map(|d| d.to_complete(&db).message)
            .collect();
        assert!(
            messages
                .iter()
                .any(|m| m.contains("missing effect `alpha::Store<A>`")),
            "expected alpha::Store<A>, got {messages:?}"
        );
        assert!(
            messages
                .iter()
                .any(|m| m.contains("missing effect `beta::Store<A>`")),
            "expected beta::Store<A>, got {messages:?}"
        );
        assert!(
            !messages.iter().any(|m| m.contains("lib::Store<A>")),
            "unexpected lib::Store<A> fallback in {messages:?}"
        );
    }

    #[test]
    fn const_expr_invocation_on_impl_and_impl_trait_keeps_owner() {
        use crate::analysis::semantic::{
            EffectProviderSubst, GenericSubst, ImplEnv, SemanticInstanceKey,
        };
        use crate::analysis::ty::const_expr::{ConstExpr, ConstExprId, ConstInvocation};
        use crate::analysis::ty::const_ty::{ConstTyData, ConstTyId};
        use crate::analysis::ty::evidence::EvidenceList;
        use crate::analysis::ty::ty_check::BodyOwner;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            Utf8PathBuf::from("const_expr_invocation_owner.fe"),
            r#"
struct Bucket<const K: usize> {}
struct ImplLeft {}
struct GenericImplLeft<T> {}
trait Marker {
    const fn width<const N: usize>() -> usize
}

impl ImplLeft {
    pub const fn width<const N: usize>() -> usize {
        var i: usize = 0
        while i < N {
            i = i + 1
        }
        i
    }
}

impl<T> GenericImplLeft<T> {
    pub const fn width<const N: usize>() -> usize {
        var i: usize = 0
        while i < N {
            i = i + 1
        }
        i
    }
}

impl Marker for ImplLeft {
    const fn width<const N: usize>() -> usize {
        var i: usize = 0
        while i < N {
            i = i + 1
        }
        i
    }
}

fn caller<A, const M: usize>() uses (b: Bucket<0>) {}
"#,
        );
        let (top_mod, _) = db.top_mod(file);
        let mut bucket = None;
        let mut caller = None;
        let mut impl_width = None;
        let mut generic_impl_width = None;
        let mut trait_impl_width = None;

        for item in top_mod.children_non_nested(&db) {
            match item {
                ItemKind::Struct(s)
                    if s.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "Bucket") =>
                {
                    bucket = Some(s);
                }
                ItemKind::Func(f)
                    if f.name(&db)
                        .to_opt()
                        .is_some_and(|n| n.data(&db) == "caller") =>
                {
                    caller = Some(f);
                }
                ItemKind::Impl(impl_) => {
                    let ty_name = impl_.ty(&db).pretty_print(&db).to_string();
                    for func in impl_.funcs(&db) {
                        if func
                            .name(&db)
                            .to_opt()
                            .is_some_and(|n| n.data(&db) == "width")
                        {
                            if ty_name == "ImplLeft" {
                                impl_width = Some(func);
                            } else {
                                generic_impl_width = Some(func);
                            }
                        }
                    }
                }
                ItemKind::ImplTrait(impl_trait) => {
                    for func in impl_trait.methods(&db) {
                        if func
                            .name(&db)
                            .to_opt()
                            .is_some_and(|n| n.data(&db) == "width")
                        {
                            trait_impl_width = Some(func);
                        }
                    }
                }
                _ => {}
            }
        }

        let bucket_ty = TyId::adt(&db, bucket.unwrap().as_adt(&db));
        let caller = caller.unwrap();
        let caller_params = collect_generic_params(&db, caller.into()).params(&db);
        let caller_a = caller_params[0];
        let caller_m = caller_params[1];
        let hir = caller.effects(&db).data(&db)[0].key_ty.to_opt().unwrap();
        let span: crate::span::DynLazySpan<'_> = caller.span().name().into();

        let render = |func: crate::hir_def::Func<'_>, args: Vec<TyId<'_>>| {
            let key = SemanticInstanceKey::of(
                &db,
                BodyOwner::Func(func, None),
                GenericSubst::for_owner(&db, func.into(), args),
                EffectProviderSubst::empty(&db),
                ImplEnv::empty(&db, func.scope()),
                EvidenceList::none(&db),
            );
            let inv = ConstInvocation::new(&db, key, Vec::new());
            let expr = ConstExprId::new(&db, ConstExpr::Invocation(inv));
            let const_ty = ConstTyId::new(&db, ConstTyData::Abstract(expr, TyId::usize(&db)));
            let carrier = TyId::app(&db, bucket_ty, TyId::const_ty(&db, const_ty));
            let diag = BodyDiag::MissingEffect {
                primary: span.clone(),
                func,
                key: Box::new(EffectDiagKey::Type {
                    hir,
                    carrier,
                    qualify_assoc_tys: false,
                    scope: caller.scope(),
                }),
                mode: ModeMarker::None,
                site: MissingEffectSite::Function,
                compile_time_only: false,
            };
            diag.to_complete(&db).message
        };

        let impl_msg = render(impl_width.unwrap(), vec![caller_m]);
        assert!(
            impl_msg.contains("Bucket<ImplLeft::width<const M: usize>()>"),
            "unexpected impl message: {impl_msg}"
        );

        let generic_msg = render(generic_impl_width.unwrap(), vec![caller_a, caller_m]);
        assert!(
            generic_msg.contains("Bucket<GenericImplLeft<A>::width<const M: usize>()>"),
            "unexpected generic impl message: {generic_msg}"
        );

        let trait_impl_msg = render(trait_impl_width.unwrap(), vec![caller_m]);
        assert!(
            trait_impl_msg.contains("Bucket<<ImplLeft as Marker>::width<const M: usize>()>"),
            "unexpected impl trait message: {trait_impl_msg}"
        );
    }

    #[test]
    fn cross_ingot_effect_diag_distinguishes_transitive_and_unlinked_same_named_ingots() {
        use common::{
            InputDb,
            dependencies::{DependencyAlias, DependencyArguments},
        };
        use url::Url;

        let mut db = HirAnalysisTestDb::default();
        let common_a_url = Url::parse("file:///vendor-a/common/").unwrap();
        let common_b_url = Url::parse("file:///vendor-b/common/").unwrap();
        let alpha_url = Url::parse("file:///alpha/").unwrap();
        let beta_url = Url::parse("file:///beta/").unwrap();
        let unlinked_a_url = Url::parse("file:///unlinked-a/common/").unwrap();
        let unlinked_b_url = Url::parse("file:///unlinked-b/common/").unwrap();
        let app_url = Url::parse("file:///app/").unwrap();

        for (url, name) in [
            (&common_a_url, "common"),
            (&common_b_url, "common"),
            (&unlinked_a_url, "common"),
            (&unlinked_b_url, "common"),
        ] {
            db.workspace().touch(
                &mut db,
                url.join("fe.toml").unwrap(),
                Some(format!("[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n")),
            );
            db.workspace().touch(
                &mut db,
                url.join("src/lib.fe").unwrap(),
                Some("pub trait Store<T> {}\n".into()),
            );
        }

        db.workspace().touch(
            &mut db,
            alpha_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"alpha\"\nversion = \"0.1.0\"\n".into()),
        );
        db.workspace().touch(
            &mut db,
            alpha_url.join("src/lib.fe").unwrap(),
            Some("pub fn read_alpha<T>() uses (s: common::Store<T>) {}\n".into()),
        );
        db.workspace().touch(
            &mut db,
            beta_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"beta\"\nversion = \"0.1.0\"\n".into()),
        );
        db.workspace().touch(
            &mut db,
            beta_url.join("src/lib.fe").unwrap(),
            Some("pub fn read_beta<T>() uses (s: common::Store<T>) {}\n".into()),
        );
        db.workspace().touch(
            &mut db,
            app_url.join("fe.toml").unwrap(),
            Some("[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n".into()),
        );
        let app_lib = db.workspace().touch(
            &mut db,
            app_url.join("src/lib.fe").unwrap(),
            Some(
                r#"
fn caller<A>() {
    alpha::read_alpha<A>()
    beta::read_beta<A>()
}
"#
                .into(),
            ),
        );

        db.dependency_graph().add_dependency(
            &mut db,
            &alpha_url,
            &common_a_url,
            DependencyAlias::new("common"),
            DependencyArguments::default(),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &beta_url,
            &common_b_url,
            DependencyAlias::new("common"),
            DependencyArguments::default(),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &app_url,
            &alpha_url,
            DependencyAlias::new("alpha"),
            DependencyArguments::default(),
        );
        db.dependency_graph().add_dependency(
            &mut db,
            &app_url,
            &beta_url,
            DependencyAlias::new("beta"),
            DependencyArguments::default(),
        );

        let (app_mod, _) = db.top_mod(app_lib);
        use crate::analysis::analysis_pass::ModuleAnalysisPass;
        let diags = crate::analysis::analysis_pass::ParsingPass {}.run_on_module(&db, app_mod);
        assert!(
            diags.is_empty(),
            "unexpected parse diags: {:?}",
            diags
                .iter()
                .map(|d| d.to_complete(&db).message)
                .collect::<Vec<_>>()
        );
        let caller = app_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => Some(f),
                _ => None,
            })
            .unwrap();
        let body_diags = crate::analysis::ty::ty_check::check_func_body(&db, caller);
        let messages: Vec<String> = body_diags
            .0
            .iter()
            .map(|d| d.to_complete(&db).message)
            .collect();
        assert!(
            messages
                .iter()
                .any(|m| m.contains("missing effect `alpha->common::Store<A>`")),
            "expected alpha->common::Store<A>, got {messages:?}"
        );
        assert!(
            messages
                .iter()
                .any(|m| m.contains("missing effect `beta->common::Store<A>`")),
            "expected beta->common::Store<A>, got {messages:?}"
        );
        assert!(
            !messages.iter().any(|m| m.contains("`common::Store<A>`")),
            "unexpected ambiguous common::Store<A> in {messages:?}"
        );
        assert!(
            !messages.iter().any(|m| m.contains("lib::Store<A>")),
            "unexpected lib::Store<A> fallback in {messages:?}"
        );

        let caller_a = collect_generic_params(&db, caller.into()).params(&db)[0];
        let alpha_lib = db
            .workspace()
            .get(&db, &alpha_url.join("src/lib.fe").unwrap())
            .unwrap();
        let (alpha_mod, _) = db.top_mod(alpha_lib);
        let hir = alpha_mod
            .children_non_nested(&db)
            .find_map(|item| match item {
                ItemKind::Func(f) => f.effects(&db).data(&db)[0].key_ty.to_opt(),
                _ => None,
            })
            .unwrap();

        let render_unlinked = |url: &Url| {
            let file = db
                .workspace()
                .get(&db, &url.join("src/lib.fe").unwrap())
                .unwrap();
            let (top_mod, _) = db.top_mod(file);
            let trait_def = top_mod
                .children_non_nested(&db)
                .find_map(|item| match item {
                    ItemKind::Trait(t) => Some(t),
                    _ => None,
                })
                .unwrap();
            let inst = TraitInstId::new(
                &db,
                trait_def,
                vec![TyId::invalid(&db, InvalidCause::Other), caller_a],
                IndexMap::new(),
                ModeMarker::None,
            );
            EffectDiagKey::Trait {
                hir,
                inst,
                qualify_assoc_tys: false,
                scope: caller.scope(),
            }
            .pretty_print(&db)
        };
        assert_eq!(
            render_unlinked(&unlinked_a_url),
            "common@0.1.0 (file:///unlinked-a/common)::Store<A>"
        );
        assert_eq!(
            render_unlinked(&unlinked_b_url),
            "common@0.1.0 (file:///unlinked-b/common)::Store<A>"
        );
    }
}
