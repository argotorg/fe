//! What a written trait family gets wrong that needs no subject to see.
//!
//! [`family_faults`] is shared by lowering and the written-type visitor. The
//! visitor reports each fault at its span through [`FamilyFault::diag`].
//! Lowering leaves a family with an unsupported const parameter type unavailable.
//! The visitor checks the declaration before reporting that refusal.

use crate::analysis::name_resolution::{
    NameResKind,
    diagnostics::PathResDiag,
    path_resolver::{PathResErrorKind, early_type_definition},
};
use crate::{
    analysis::{
        HirAnalysisDb,
        ty::{
            const_ty::{ConstBodyLowering, LoweringContext},
            diagnostics::{ImplDiag, TyDiagCollection, TyLowerDiag},
            generic_defaults::{check_argument, const_parameter_expectation},
            subst::ParameterSubst,
            trait_resolution::PredicateListId,
            ty_def::{InvalidCause, ShapeMode, TyData, TyId},
            ty_error::{first_invalid_ty_cause, maybe_mut_part_positions},
            ty_lower::{
                ParamDomainId, ParamSchemaId, PartialSubst, SourceParamIndex,
                lower_generic_arg_list, super_trait_declaring,
            },
        },
    },
    core::semantic::mut_grant,
    hir_def::{
        GenericArg, GenericParam, GenericParamOwner, IdentId, ItemKind, Partial, PathId, PathKind,
        Trait, TypeAlias, TypeId, TypeKind, TypeMode, scope_graph::ScopeId,
    },
    visitor::prelude::DynLazySpan,
};

/// A const parameter of a trait whose declared type is not plain (or whose
/// evaluated type is invalid without a declaration diagnostic).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct NonPlainConstParam<'db> {
    pub(crate) param_idx: usize,
    pub(crate) name: Option<IdentId<'db>>,
}

/// Whether `hir_ty` written in `scope` is plain: a path with no projections
/// and no generic arguments on any segment that resolves in the type namespace
/// to a primitive, a non-generic struct or enum, or a non-generic type alias
/// whose right-hand side is itself plain.
fn is_plain_const_param_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    hir_ty: TypeId<'db>,
    visited_aliases: &mut Vec<TypeAlias<'db>>,
) -> bool {
    let TypeKind::Path(Partial::Present(path)) = hir_ty.data(db) else {
        return false;
    };
    if !std::iter::successors(Some(*path), |segment| segment.parent(db)).all(|segment| {
        matches!(
            segment.kind(db),
            PathKind::Ident {
                ident: Partial::Present(_),
                generic_args,
            } if generic_args.is_empty(db)
        )
    }) {
        return false;
    }
    let definition = match early_type_definition(db, *path, scope, true) {
        // The evaluated parameter type carries the dependency. Its shape
        // cannot be rejected until the definition is available.
        Err(PathResErrorKind::PendingDependency(..)) => return true,
        Err(_) => return false,
        Ok(definition) => definition,
    };
    match definition {
        Some(NameResKind::Prim(_)) => true,
        Some(NameResKind::Scope(ScopeId::Item(ItemKind::Struct(struct_)))) => {
            GenericParamOwner::Struct(struct_)
                .params(db)
                .next()
                .is_none()
        }
        Some(NameResKind::Scope(ScopeId::Item(ItemKind::Enum(enum_)))) => {
            GenericParamOwner::Enum(enum_).params(db).next().is_none()
        }
        Some(NameResKind::Scope(ScopeId::Item(ItemKind::TypeAlias(alias)))) => {
            if GenericParamOwner::TypeAlias(alias)
                .params(db)
                .next()
                .is_some()
                || visited_aliases.contains(&alias)
            {
                return false;
            }
            let Some(rhs) = alias.type_ref(db).to_opt() else {
                return false;
            };
            visited_aliases.push(alias);
            is_plain_const_param_ty(db, alias.scope(), rhs, visited_aliases)
        }
        _ => false,
    }
}

/// The first const parameter of `trait_` whose declared type is not plain.
/// Decided purely from the HIR of the trait declaration and type-namespace
/// name resolution, without evaluating types, constraints, or defaults.
#[salsa::tracked(returns(copy))]
pub(crate) fn first_non_plain_const_param<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> Option<NonPlainConstParam<'db>> {
    non_plain_const_params(db, trait_).next()
}

fn non_plain_const_params<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> impl Iterator<Item = NonPlainConstParam<'db>> {
    let mut visited_aliases = Vec::new();
    GenericParamOwner::Trait(trait_)
        .params(db)
        .filter_map(move |view| {
            let GenericParam::Const(const_param) = view.param else {
                return None;
            };
            let ty = const_param.ty.to_opt()?;
            visited_aliases.clear();
            (!is_plain_const_param_ty(db, trait_.scope(), ty, &mut visited_aliases)).then_some(
                NonPlainConstParam {
                    param_idx: view.idx,
                    name: const_param.name.to_opt(),
                },
            )
        })
}

pub(crate) struct WrittenFamilyParam<'db> {
    pub(crate) formal: TyId<'db>,
    pub(crate) expected: Option<TyId<'db>>,
}

/// The expectations available in each written slot before forming the family.
/// Only successfully checked written arguments enter the prefix. The subject
/// is free, and a failed argument leaves its slot unbound.
pub(crate) fn refused_family_params<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    path: PathId<'db>,
    scope: ScopeId<'db>,
    assumptions: PredicateListId<'db>,
    lowering_cx: &LoweringContext<'db>,
) -> Vec<Option<WrittenFamilyParam<'db>>> {
    let list = path.generic_args(db);
    let set = trait_.param_set(db);
    let schema = ParamSchemaId::full(db, trait_.into());
    let mut prefix = PartialSubst::new(db, ParamDomainId::full(db, schema));
    let lowered = lower_generic_arg_list(
        db,
        list,
        Some(trait_.into()),
        scope,
        assumptions,
        lowering_cx,
    );
    list.data(db)
        .iter()
        .zip(lowered)
        .filter(|(arg, _)| !matches!(arg, GenericArg::AssocType(_)))
        .enumerate()
        .map(|(index, (_, arg))| {
            let formal = set.param_by_original_idx(db, index)?;
            if matches!(formal.data(db), TyData::Invalid(_)) {
                return None;
            }
            let index = SourceParamIndex(index);
            let domain = schema.allowed_default_dependencies(db, index)?;
            let subst = ParameterSubst::Written {
                subst: &prefix,
                domain,
            };
            let evaluate = lowering_cx.const_bodies() == ConstBodyLowering::Eager
                || !arg.preserves_const_arg_metadata(db);
            let expected = const_parameter_expectation(db, formal, subst);
            if let Ok(expected) = expected
                && let Ok(arg) = check_argument(db, arg, formal.kind(db), expected, evaluate)
            {
                let key = schema.source_key(db, index).expect("written source slot");
                prefix
                    .bind(db, key, arg)
                    .expect("one argument per source slot");
            }
            Some(WrittenFamilyParam {
                formal,
                expected: expected.ok().flatten(),
            })
        })
        .collect()
}

/// The first const parameter of `trait_` whose evaluated type is invalid,
/// paired with whether that invalidity has no declaration diagnostic of its
/// own (`Other` or `CycleRecovery` on a syntactically present parameter).
/// Call only after [`first_non_plain_const_param`] returns `None`.
pub(crate) fn first_invalid_const_param<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> Option<(NonPlainConstParam<'db>, bool)> {
    let owner = GenericParamOwner::Trait(trait_);
    let evaluated = trait_.original_params(db);
    for view in owner.params(db) {
        let GenericParam::Const(const_param) = view.param else {
            continue;
        };
        let Some(&param) = evaluated.get(view.idx) else {
            continue;
        };
        let has_decl = const_param.name.is_present() && const_param.ty.is_present();
        if let Some(undiagnosed) = invalid_const_param(db, param, has_decl) {
            return Some((
                NonPlainConstParam {
                    param_idx: view.idx,
                    name: const_param.name.to_opt(),
                },
                undiagnosed,
            ));
        }
    }
    None
}

fn invalid_const_param<'db>(
    db: &'db dyn HirAnalysisDb,
    param: TyId<'db>,
    has_decl: bool,
) -> Option<bool> {
    let ty = match param.data(db) {
        TyData::Invalid(_) => param,
        TyData::ConstTy(const_ty) => const_ty.ty(db),
        _ => return None,
    };
    ty.has_invalid(db).then(|| {
        has_decl
            && matches!(
                first_invalid_ty_cause(db, ty),
                Some(InvalidCause::Other | InvalidCause::CycleRecovery)
            )
    })
}

/// Finds the refusal to report at the family use. An invalid type already
/// reported at its declaration still prevents forming the family.
fn const_param_refusal<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
) -> Option<FamilyFault<'db>> {
    let param = if first_non_plain_const_param(db, trait_).is_some() {
        non_plain_const_params(db, trait_)
            .find(|param| !const_param_declaration_reports(db, trait_, param.param_idx))
    } else {
        first_invalid_const_param(db, trait_)
            .and_then(|(param, undiagnosed)| undiagnosed.then_some(param))
    }?;
    Some(FamilyFault::NonPlainConstParam {
        trait_,
        param_idx: param.param_idx,
        param: param.name,
    })
}

#[salsa::tracked(cycle_initial = const_param_declaration_reports_cycle_initial)]
fn const_param_declaration_reports<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    index: usize,
) -> bool {
    let owner = GenericParamOwner::Trait(trait_);
    let view = owner.param_view(db, index);
    let has_decl = view.name().is_present();
    let Some(&ty) = trait_.original_params(db).get(index) else {
        return false;
    };
    if invalid_const_param(db, ty, has_decl) != Some(false) {
        return false;
    }
    owner
        .diags_const_param_types_in(db, [view])
        .into_iter()
        .any(|diag| {
            // The declaration can itself contain a family. Its refusal cannot
            // establish that the underlying parameter type was already diagnosed.
            !matches!(
                diag,
                TyDiagCollection::Ty(TyLowerDiag::FamilyNonPlainConstParam { .. })
            )
        })
}

fn const_param_declaration_reports_cycle_initial(
    _db: &dyn HirAnalysisDb,
    _: salsa::Id,
    _trait: Trait<'_>,
    _index: usize,
) -> bool {
    false
}

/// A part of the generic arguments of the trait path of a family.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum FaultSite {
    /// The whole written trait family, `trait Name<..>`.
    Family,
    /// The name of the trait.
    Trait,
    /// Generic argument `arg`.
    Arg(usize),
    /// The name of the binding that is generic argument `arg`.
    BindingName(usize),
    /// The mode of the binding that is generic argument `arg`: `<ref>` in
    /// `Step<ref> = u8`.
    BindingMode(usize),
    /// The type of generic argument `arg`, a trait argument or the value of a
    /// binding, or the part of it that `part` leads to through tuple
    /// elements.
    Ty { arg: usize, part: Vec<usize> },
}

/// A fault of a written family.
#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum FamilyFault<'db> {
    /// The trait declares a const parameter whose declared type is not plain
    /// (or whose evaluated type is invalid without a declaration diagnostic).
    NonPlainConstParam {
        trait_: Trait<'db>,
        param_idx: usize,
        param: Option<IdentId<'db>>,
    },
    /// `_` written as a trait argument.
    InferArg { arg: usize },
    /// A mode written as a trait argument.
    ModeArg { arg: usize },
    /// A kind written as a trait argument.
    KindArg { arg: usize },
    /// The path writes more arguments than the trait takes or fewer than it
    /// requires, with `_`, modes, and kinds counted as written.
    ArgNum {
        ident: IdentId<'db>,
        expected: usize,
        given: usize,
    },
    /// A binding that repeats the item and mode of the binding at `first`.
    DuplicateBinding {
        arg: usize,
        first: usize,
        name: IdentId<'db>,
        mode: Option<TypeMode>,
    },
    /// A binding of an item the trait does not declare; `declared_by` is a
    /// super trait that does. `shape` is set when it is written at a mode.
    UnknownBinding {
        arg: usize,
        trait_: Trait<'db>,
        name: IdentId<'db>,
        declared_by: Option<Trait<'db>>,
        shape: bool,
    },
    /// An associated shape bound without a mode.
    ShapeWithoutMode { arg: usize },
    /// An item that is no shape bound at a mode.
    ModeOnNonShape { arg: usize },
    /// A shape with a part written `mut?`, which names no mode `mut?` could
    /// take.
    MaybeMutInShape { arg: usize, part: Vec<usize> },
    /// A shape bound at `ref` that grants `mut`, written or through the shape
    /// parameter `param`.
    ShapeGrantsMut {
        arg: usize,
        name: IdentId<'db>,
        param: Option<TyId<'db>>,
    },
}

impl<'db> FamilyFault<'db> {
    /// The fault in words, for a message that names the cause of an invalid
    /// type.
    pub(crate) fn describe(&self, db: &dyn HirAnalysisDb) -> String {
        let name = |ident: &IdentId<'_>| ident.data(db).to_string();
        let trait_name = |trait_: &Trait<'_>| {
            trait_
                .name(db)
                .to_opt()
                .map_or_else(|| "<missing>".to_string(), |ident| name(&ident))
        };
        match self {
            Self::NonPlainConstParam { trait_, param, .. } => match param {
                Some(param) => format!(
                    "const parameter `{}` of `{}` does not have a plain type",
                    name(param),
                    trait_name(trait_),
                ),
                None => format!(
                    "a const parameter of `{}` does not have a plain type",
                    trait_name(trait_),
                ),
            },
            Self::InferArg { .. } => "`_` as an argument of a trait".to_string(),
            Self::ModeArg { .. } => "a mode as an argument of a trait".to_string(),
            Self::KindArg { .. } => "a kind as an argument of a trait".to_string(),
            Self::ArgNum {
                ident,
                expected,
                given,
            } => format!(
                "wrong number of arguments for {}: expected {expected}, given {given}",
                name(ident)
            ),
            Self::DuplicateBinding { name: item, .. } => {
                format!("binding of {} written twice", name(item))
            }
            Self::UnknownBinding {
                trait_, name: item, ..
            } => format!("unknown binding {} of {}", name(item), trait_name(trait_)),
            Self::ShapeWithoutMode { .. } => "shape bound without a mode".to_string(),
            Self::ModeOnNonShape { .. } => "mode on a binding that is no shape".to_string(),
            Self::MaybeMutInShape { .. } => "`mut?` in a shape".to_string(),
            Self::ShapeGrantsMut { name: item, .. } => {
                format!(
                    "shape {} grants `mut` where it is named at `ref`",
                    name(item)
                )
            }
        }
    }

    /// The diagnostic of the fault. `span` gives the span of the part of the
    /// family that the fault names, or one span for the whole family where
    /// the parts are not known.
    ///
    /// Not inlined: the report of an invalid cause is on the path of the check of
    /// every nested type, and inlined here it grows the stack frame of each
    /// level, which lowers the depth to which an ordinary type can nest.
    #[inline(never)]
    pub(crate) fn diag(
        &self,
        mut span: impl FnMut(FaultSite) -> DynLazySpan<'db>,
    ) -> TyDiagCollection<'db> {
        match self.clone() {
            Self::NonPlainConstParam {
                trait_,
                param_idx,
                param,
            } => TyLowerDiag::FamilyNonPlainConstParam {
                span: span(FaultSite::Family),
                trait_,
                param_idx,
                param,
            }
            .into(),
            Self::InferArg { arg } => {
                TyLowerDiag::InferArgOutsideCall(span(FaultSite::Arg(arg))).into()
            }
            Self::ModeArg { arg } => TyLowerDiag::ModeArgNotShape(span(FaultSite::Arg(arg))).into(),
            Self::KindArg { arg } => {
                TyLowerDiag::KindArgOutsideType(span(FaultSite::Arg(arg))).into()
            }
            Self::ArgNum {
                ident,
                expected,
                given,
            } => PathResDiag::ArgNumMismatch {
                span: span(FaultSite::Trait),
                ident,
                expected,
                given,
            }
            .into(),
            Self::DuplicateBinding {
                arg,
                first,
                name,
                mode,
            } => TyLowerDiag::DuplicateAssocBinding {
                span: span(FaultSite::BindingName(arg)),
                first: span(FaultSite::BindingName(first)),
                name,
                mode,
            }
            .into(),
            Self::UnknownBinding {
                arg,
                trait_,
                name,
                declared_by,
                shape,
            } => TyLowerDiag::UnknownAssocBinding {
                span: span(FaultSite::BindingName(arg)),
                name,
                trait_,
                declared_by,
                shape,
            }
            .into(),
            Self::ShapeWithoutMode { arg } => {
                TyLowerDiag::ShapeWithoutMode(span(FaultSite::BindingName(arg))).into()
            }
            Self::ModeOnNonShape { arg } => {
                TyLowerDiag::ModeArgNotShape(span(FaultSite::BindingMode(arg))).into()
            }
            Self::MaybeMutInShape { arg, part } => {
                TyLowerDiag::MaybeMutInShape(span(FaultSite::Ty { arg, part })).into()
            }
            Self::ShapeGrantsMut { arg, name, param } => ImplDiag::ShapeGrantsMut {
                primary: span(FaultSite::Ty {
                    arg,
                    part: Vec::new(),
                }),
                name,
                param,
                bound: true,
            }
            .into(),
        }
    }
}

/// The faults of the family `trait Name<..>` written as `path`, whose trait is
/// `trait_`, in the order that the first of them is the cause of an invalid
/// family. Nothing is completed from the defaults of the trait, so nothing is
/// found that a subject would decide, and the types the arguments write are
/// not checked here: the written-type visitor checks every written slot and
/// child independently.
pub(crate) fn family_faults<'db>(
    db: &'db dyn HirAnalysisDb,
    trait_: Trait<'db>,
    path: PathId<'db>,
    mut ref_binding_value: impl FnMut(IdentId<'db>, TypeId<'db>) -> Option<TyId<'db>>,
) -> Vec<FamilyFault<'db>> {
    let args = path.generic_args(db).data(db);
    let mut faults = Vec::new();
    faults.extend(const_param_refusal(db, trait_));

    // `_` and a mode are no argument of a trait, and count as written.
    let mut written = 0;
    for (arg, generic_arg) in args.iter().enumerate() {
        match generic_arg {
            GenericArg::Infer => {
                written += 1;
                faults.push(FamilyFault::InferArg { arg });
            }
            GenericArg::Mode(_) => {
                written += 1;
                faults.push(FamilyFault::ModeArg { arg });
            }
            GenericArg::Type(_) | GenericArg::Const(_) => written += 1,
            GenericArg::AssocType(_) => {}
            GenericArg::Kind(_) => {
                written += 1;
                faults.push(FamilyFault::KindArg { arg });
            }
        }
    }

    // A binding fixes each associated item, at each mode, once.
    let mut bound: Vec<(_, usize)> = Vec::new();
    for (arg, generic_arg) in args.iter().enumerate() {
        if let GenericArg::AssocType(binding) = generic_arg
            && let Some(name) = binding.name.to_opt()
        {
            match bound.iter().find(|(key, _)| *key == (name, binding.mode)) {
                Some(&(_, first)) => faults.push(FamilyFault::DuplicateBinding {
                    arg,
                    first,
                    name,
                    mode: binding.mode,
                }),
                None => bound.push(((name, binding.mode), arg)),
            }
        }
    }

    // A family that cannot be applied to any subject is refused where it is
    // written.
    let params = trait_.param_set(db);
    let expected = params.explicit_param_count(db);
    if (written > expected || written < params.required_explicit_param_count(db))
        && let Some(ident) = trait_.name(db).to_opt()
    {
        faults.push(FamilyFault::ArgNum {
            ident,
            expected,
            given: written,
        });
    }

    for (arg, generic_arg) in args.iter().enumerate() {
        let GenericArg::AssocType(binding) = generic_arg else {
            continue;
        };
        let (Some(name), Some(ty)) = (binding.name.to_opt(), binding.ty.to_opt()) else {
            continue;
        };
        let Some(decl) = trait_.assoc_ty(db, name) else {
            faults.push(FamilyFault::UnknownBinding {
                arg,
                trait_,
                name,
                declared_by: super_trait_declaring(db, trait_, name),
                shape: binding.mode.is_some(),
            });
            continue;
        };
        // An associated shape is bound to a shape at a mode, and nothing else
        // is bound at one.
        match (decl.is_shape(), binding.mode) {
            (true, None) => faults.push(FamilyFault::ShapeWithoutMode { arg }),
            (false, Some(_)) => faults.push(FamilyFault::ModeOnNonShape { arg }),
            (false, None) => {}
            (true, Some(mode)) => {
                // A bound names concrete modes, and at `ref` no access is
                // `mut`. Both checks run independently on the shape parts.
                let parts = maybe_mut_part_positions(db, ty);
                faults.extend(
                    parts
                        .into_iter()
                        .map(|part| FamilyFault::MaybeMutInShape { arg, part }),
                );
                if mode == TypeMode::Mut {
                    continue;
                }
                if let Some(value) = ref_binding_value(name, ty)
                    && let Some(param) = mut_grant(
                        db,
                        &value.at_shape_mode(db, ShapeMode::Ref).as_shape_part(db),
                    )
                {
                    faults.push(FamilyFault::ShapeGrantsMut { arg, name, param });
                }
            }
        }
    }

    // A tuple with a `mut?` part is already a parameter product by syntax.
    // Classifying other tuples by lowering their children cannot expose more
    // `mut?` parts at this argument's shape positions.
    for (arg, generic_arg) in args.iter().enumerate() {
        if let GenericArg::Type(type_arg) = generic_arg
            && let Some(ty) = type_arg.ty.to_opt()
            && matches!(ty.data(db), TypeKind::Tuple(_))
        {
            faults.extend(
                maybe_mut_part_positions(db, ty)
                    .into_iter()
                    .map(|part| FamilyFault::MaybeMutInShape { arg, part }),
            );
        }
    }
    faults
}
