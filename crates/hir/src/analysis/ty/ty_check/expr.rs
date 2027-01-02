use either::Either;
use num_bigint::{BigInt, BigUint, Sign};
use num_traits::ToPrimitive;
use rustc_hash::FxHashMap;
use smallvec1::SmallVec;

use crate::core::{
    hir_def::{
        ArithBinOp, BinOp, BindingMarker, CallArg as HirCallArg, CallableDef, CompBinOp, Cond,
        CondId, Expr, ExprId, FieldIndex, Func, FuncParam, FuncParamListId, FuncParamMode, IdentId,
        IntegerId, LitKind, LogicalBinOp, ModeMarker, Partial, Pat, PatId, PathId, PathKind, Stmt,
        StmtId, TypeId as HirTyId, TypeKind, TypeMode, UnOp, VariantKind, WithBinding,
    },
    semantic::{EffectRequirement, EffectRequirementKey as SemanticEffectRequirementKey},
};
use crate::span::{DynLazySpan, types::LazyTySpan};

use super::{
    BodyOwner, BodyPathSite, BuiltinOp, CodeRegionIntrinsicKind, ConstIntrinsicKind, ConstRef,
    DeferredResult, EffectArg, EffectArgTarget, PathUse, RecordLike, SemanticExprLowering,
    SumShapeOp, Typeable, ValuePathRef,
    effect_env::{FrameLookupResult, MatchedKeyedEntry},
    env::{
        BindingAccess, ClosureExpectation, EffectOrigin, EffectParamSite, ExprProp, LocalBinding,
        ParamSite, PendingEffects, PendingEffectsTarget, PendingMethodCandidate, PendingNegation,
        Prober, ProvidedEffect, TraitObligation, TraitObligationOrigin, TyCheckEnv, hir_param,
        string_literal_default_ty,
    },
    has_invisible_newtype_field, merged_borrow_provider,
    path::ResolvedPathInBody,
    stmt::ForLoopCall,
    transparent_newtype_field_ty,
};
use crate::analysis::place::{Place, PlaceBase};
use crate::analysis::semantic::{RuntimeSizeError, runtime_size_bytes};
use crate::analysis::ty::{
    AddressSpace,
    assoc_const::{AssocConstUse, InherentConstUse},
    canonical::{Canonicalized, Solution},
    const_ty::{ConstructorUse, LoweringContext, instantiate_inherent_const_decl_ty},
    corelib::{
        resolve_core_range_types, resolve_core_trait, resolve_lib_func_path, resolve_lib_type_path,
    },
    diagnostics::{
        BodyDiag, FuncBodyDiag, MarkerPosition, MustUseSubject, MutabilityFix, ReadOnlyProvider,
        TraitConstraintDiag, TyDiagCollection, TyLowerDiag,
    },
    effects::{
        EffectKeyKind, EffectPatternKey, EffectQuery, EffectRequirementDecl, EffectWitness,
        ForwardedEffectKey, PatternSlotKind, StoredEffectKey, StoredTraitKey, StoredTypeKey,
        TraitKeySchema, TraitPatternKey, TypePatternKey,
        elaborate::{
            build_barrier_pattern_for_with_key,
            build_conservative_same_family_barrier_pattern_in_scope, build_effect_query_for_call,
            contains_projection_or_invalid_query_state, effect_requirement_decls_for_callable,
            finalize_stored_effect_key, query_contains_unresolved_inference,
            seed_forwarder_from_requirement,
        },
        instantiate_trait_effect_key,
        match_::{
            KeyMatchCommit, apply_key_match_commit, instantiate_trait_pattern_in,
            instantiate_trait_pattern_in_with_bindings,
        },
        normalize_effect_identity_trait, place_effect_provider_param_index_map,
        rows::{RowExpansion, RowKey, RowPath, expand_rows},
        stored_value_contains_implicit_layout_params, stored_value_contains_out_of_scope_params,
    },
    fold::{TyFoldable as _, TyFolder},
    generic_defaults::visit_trait_default_types,
    instantiate_trait_self,
    normalize::normalize_with_trait_evidence,
    provider::provider_semantics_for_specialized_call,
    shape::{
        Shape, SumKind, check_param_product, is_param_product, lower_opaque_param,
        lower_param_product, may_name_shape, sum_kind,
    },
    trait_def::TraitInstId,
    trait_lower::{complete_impl_trait, lower_impl_trait},
    trait_resolution::{
        GoalSatisfiability, PredicateListId, TraitGoalSolution, TraitSolveCx,
        explicit_trait_path_arg_count, is_goal_satisfiable,
    },
    ty_check::callable::{
        Callable, EffectArgProvider, EffectProviderProvenance, EffectProviderSpecialization,
    },
    ty_def::{
        BorrowKind, ClosureCallKind, ClosureDef, Kind, MAX_INLINE_STRING_BYTES, PrimTy, TyBase,
        TyData, TyFlags, TyVarSort, inference_keys, int_literal_fits_prim, prim_int_bits,
    },
    ty_error::{
        WrittenPath, diag_from_invalid_cause, emit_invalid_ty_error, first_invalid_ty_cause,
        generic_arg_list_diags, written_path_diags,
    },
    unify::UnificationTable,
};
use crate::analysis::{
    HirAnalysisDb, Spanned,
    name_resolution::{
        EarlyNameQueryId, ExpectedPathKind, NameDomain, NameResBucket, NameResolutionError,
        PathRes, PathResError, PathResErrorKind, QueryDirective,
        diagnostics::PathResDiag,
        is_scope_visible_from,
        method_selection::{
            AmbiguousTraitMethods, MethodCandidate, MethodSelectionError, TraitFilter,
            TraitMethodCand, select_callable_value_method, select_filtered_method,
            select_method_candidate, select_trait_method_candidates,
        },
        resolve_name_res_with_minter, resolve_query,
    },
    place::resolve_place_field,
    semantic::{
        BinaryOp, CtfeConfig, EvalOutcome, Overflow, SemConstScalar, SemConstValue, SemOrigin,
        UnaryOp, eval_const_ref, force_const_term_value, instance::resolve_semantic_const_ref,
        int_const,
    },
    ty::{
        const_ty::{ConstTyId, const_ty_from_sem_const, try_eval_const_int_expr},
        normalize::normalize_ty,
        ty_check::{RecordInitLowering, TyChecker, path::RecordInitChecker},
        ty_def::{InvalidCause, TyId},
    },
};
use crate::core::semantic::storage_slot_span;
use crate::hir_def::{BlockKind, FieldParent, ItemKind, Trait, scope_graph::ScopeId};
use common::{compilation::Target, indexmap::IndexMap};

#[derive(Debug, Clone, Copy)]
pub(super) struct KeyedWitnessBuildScope<'db> {
    pub(super) scope: ScopeId<'db>,
    pub(super) assumptions: PredicateListId<'db>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct KeyedWitnessBuildOptions<'db> {
    pub(super) scope: KeyedWitnessBuildScope<'db>,
    pub(super) emit_diag: bool,
    pub(super) mode: WitnessBuildMode,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum WitnessBuildMode {
    ExplicitKeyedWith,
    SeededRequirement,
}

/// A provider that satisfies an effect query.
#[derive(Debug, Clone)]
struct EffectEvidence<'db> {
    provider: ProvidedEffect<'db>,
    /// The type a type key is provided as; a trait key has none.
    target_ty: Option<TyId<'db>>,
    commit: EffectCommitPlan<'db>,
}

/// An open string literal: its root variable, its length and its default type.
pub(super) struct OpenLiteral<'db> {
    pub(super) var: TyId<'db>,
    pub(super) min_len: usize,
    pub(super) default: TyId<'db>,
}

/// A deferred call on an open string literal: what it waits on, for the label
/// that tells where to annotate.
pub(super) struct DeferredLiteralCall<'db> {
    call: ExprId,
    args: Vec<ExprId>,
    result: TyId<'db>,
    /// Where the literal is written, if known.
    literal: Option<DynLazySpan<'db>>,
}

/// One of the two types an open string literal can take.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum LiteralSide {
    /// An inline `String` of an open length.
    Inline,
    Dyn,
}

/// What must settle before a method can be selected.
#[derive(Clone, Copy, PartialEq, Eq)]
enum MethodDeferral {
    Overload,
    Literal,
    /// Visibility still depends on which intrinsic methods exist.
    ClosureReceiver,
}

/// How a method looks up on one of the two types of a literal.
enum StringSide<'db> {
    Missing,
    Inherent,
    /// The traits it comes from.
    Traits(Vec<Trait<'db>>),
    /// Found, but selection reports something other than a method: an
    /// ambiguity among inherent methods.
    Unusable,
}

/// A trait that has the method, and the string types that implement it.
pub(super) struct LiteralTrait<'db> {
    def: Trait<'db>,
    inline: bool,
    dyn_: bool,
}

/// The types an open string literal can take as the receiver of a method:
/// see `string_receiver_choice`.
pub(super) enum StringReceiver<'db> {
    /// The receiver is not an open string literal.
    NotLiteral,
    /// Neither type has the method; the type is the literal's default.
    Neither(TyId<'db>),
    /// Only this type has it, as an inherent method.
    InherentOnly(LiteralSide),
    /// Every type that has it has it from a trait.
    Traits(Vec<LiteralTrait<'db>>),
    /// Both types have it, at least one as an inherent method: the call needs
    /// the literal's type.
    Shared,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AssignLhsStatus {
    Assignable,
    Immutable,
    NonAssignable,
}

#[derive(Debug, Clone, Default)]
pub(super) struct EffectCommitPlan<'db> {
    key_match: Option<KeyMatchCommit<'db>>,
    trait_solutions: SmallVec<[(TraitInstId<'db>, Solution<'db, TraitGoalSolution<'db>>); 2]>,
}

#[derive(Debug, Clone)]
enum EffectResolution<'db> {
    Chosen(Box<EffectEvidence<'db>>),
    BlockedByBarrier,
    Missing,
    Ambiguous,
}

/// The one viable provider of a frame; two are ambiguous, whatever their
/// names: `with (Key = value)` chooses one.
fn choose_effect_evidence<'db>(
    viable: SmallVec<[EffectEvidence<'db>; 2]>,
) -> EffectResolution<'db> {
    match viable.as_slice() {
        [only] => EffectResolution::Chosen(Box::new(only.clone())),
        _ => EffectResolution::Ambiguous,
    }
}

fn keyed_effect_evidence<'db>(matched: MatchedKeyedEntry<'db>) -> EffectEvidence<'db> {
    let (provider, target_ty, key_commit) = match matched {
        MatchedKeyedEntry::Witness(matched) => (
            matched.witness.provider,
            match matched.witness.key {
                StoredEffectKey::Type(stored) => Some(stored.carrier),
                StoredEffectKey::Trait(_) => None,
            },
            matched.key_commit,
        ),
        MatchedKeyedEntry::Forwarder(matched) => (
            matched.forwarder.provider,
            // The body's own binding provides its key directly: its type is
            // the key with the layout its caller supplied, which the key's
            // pattern leaves open.
            matches!(matched.forwarder.key, ForwardedEffectKey::Type(_))
                .then_some(matched.forwarder.provider.ty),
            matched.key_commit,
        ),
    };
    EffectEvidence {
        provider,
        target_ty,
        commit: EffectCommitPlan {
            key_match: Some(key_commit),
            trait_solutions: SmallVec::new(),
        },
    }
}

impl<'db> TyChecker<'db> {
    pub(super) fn check_inherent_const(
        &mut self,
        impl_: crate::hir_def::Impl<'db>,
        recv_ty: TyId<'db>,
        name: IdentId<'db>,
        span: DynLazySpan<'db>,
    ) -> Option<TyId<'db>> {
        let (ty, bounds) =
            instantiate_inherent_const_decl_ty(self.db, &mut self.table, impl_, recv_ty, name)?;
        match bounds {
            Err(reason) => self.env.defer_for(reason),
            Ok(bounds) => {
                for &goal in bounds.list(self.db) {
                    self.env.register_trait_obligation(TraitObligation {
                        goal,
                        origin: TraitObligationOrigin::GenericConfirmation,
                        span: span.clone(),
                    });
                }
            }
        }
        Some(ty)
    }

    fn code_region_intrinsic_kind(
        &self,
        callable_def: CallableDef<'db>,
    ) -> Option<CodeRegionIntrinsicKind> {
        let CallableDef::Func(func) = callable_def else {
            return None;
        };
        let offset = resolve_lib_func_path(
            self.db,
            self.env.scope(),
            "std::evm::intrinsic::code_region_offset",
        );
        let len = resolve_lib_func_path(
            self.db,
            self.env.scope(),
            "std::evm::intrinsic::code_region_len",
        );
        Some(if Some(func) == offset {
            CodeRegionIntrinsicKind::Offset
        } else if Some(func) == len {
            CodeRegionIntrinsicKind::Len
        } else {
            return None;
        })
    }

    pub(super) fn code_region_method_kind(
        &self,
        receiver_ty: TyId<'db>,
        method_name: IdentId<'db>,
    ) -> Option<CodeRegionIntrinsicKind> {
        let evm_ty = resolve_lib_type_path(self.db, self.env.scope(), "std::evm::Evm")?;
        if receiver_ty != evm_ty {
            return None;
        }
        let name = method_name.data(self.db);
        Some(if name == "code_region_offset" {
            CodeRegionIntrinsicKind::Offset
        } else if name == "code_region_len" {
            CodeRegionIntrinsicKind::Len
        } else {
            return None;
        })
    }

    fn const_intrinsic_kind(&self, callable_def: CallableDef<'db>) -> Option<ConstIntrinsicKind> {
        let CallableDef::Func(func) = callable_def else {
            return None;
        };
        let path = |path| resolve_lib_func_path(self.db, self.env.scope(), path) == Some(func);
        if path("core::size_of") {
            Some(ConstIntrinsicKind::SizeOf)
        } else if path("core::intrinsic::storage_slots") {
            Some(ConstIntrinsicKind::StorageSlots)
        } else {
            None
        }
    }

    /// The `Option` or `Result` method `callable_def` is, if it works on a sum
    /// shape.
    fn sum_shape_op(&self, callable_def: CallableDef<'db>) -> Option<SumShapeOp> {
        let CallableDef::Func(func) = callable_def else {
            return None;
        };
        [
            (
                "core::option::Option::is_some",
                SumShapeOp::Test { payload: true },
            ),
            (
                "core::option::Option::is_none",
                SumShapeOp::Test { payload: false },
            ),
            ("core::option::Option::unwrap", SumShapeOp::Unwrap),
            (
                "core::result::Result::is_ok",
                SumShapeOp::Test { payload: true },
            ),
            (
                "core::result::Result::is_err",
                SumShapeOp::Test { payload: false },
            ),
            ("core::result::Result::unwrap", SumShapeOp::Unwrap),
        ]
        .into_iter()
        .find_map(|(path, op)| {
            (resolve_lib_func_path(self.db, self.env.scope(), path) == Some(func)).then_some(op)
        })
    }

    /// Checks `op` on `receiver`, a sum shape of `sum_ty` whose payload is
    /// `payload`. The call consumes the shape: a test ends its access, and
    /// `unwrap` grants the payload's, as `?` does, calling the core function
    /// the method's empty variant panics with.
    fn check_sum_shape_op(
        &mut self,
        expr: ExprId,
        receiver: ExprId,
        sum_ty: TyId<'db>,
        payload: Shape<'db>,
        method: Callable<'db>,
        op: SumShapeOp,
    ) -> ExprProp<'db> {
        self.consume_access(receiver);
        let (prop, panic) = match op {
            SumShapeOp::Test { .. } => (ExprProp::new(TyId::bool(self.db), true), None),
            SumShapeOp::Unwrap => {
                let panic = self.sum_shape_panic(sum_ty, expr.span(self.body()).into());
                let shape = (!matches!(payload, Shape::Owned(_))).then(|| payload.clone());
                // The payload is mutable as a call's result is.
                let prop = ExprProp {
                    is_mut: matches!(shape, None | Some(Shape::Access(BorrowKind::Mut, _))),
                    shape,
                    ..ExprProp::new(payload.erased_ty(self.db), true)
                };
                (prop, Some(panic))
            }
        };
        self.env.register_semantic_expr_lowering(
            expr,
            SemanticExprLowering::SumShape { op, method, panic },
        );
        prop
    }

    /// The core function `unwrap` of the `Option` or `Result` `sum_ty` panics
    /// with on its empty variant: `panic`, or `panic_unwrap_err` of the error.
    fn sum_shape_panic(&mut self, sum_ty: TyId<'db>, span: DynLazySpan<'db>) -> Callable<'db> {
        let kind = sum_kind(self.db, self.env.scope(), sum_ty)
            .expect("a sum shape is an `Option` or a `Result`");
        // `panic_unwrap_err` is `pub(ingot)`, and resolves from any scope
        // here: resolving a library path doesn't check visibility.
        let path = match kind {
            SumKind::Option => "core::panic",
            SumKind::Result => "core::panic_unwrap_err",
        };
        let func = resolve_lib_func_path(self.db, self.env.scope(), path)
            .expect("core declares `panic` and `panic_unwrap_err`");
        let func_ty = self.instantiate_to_term(TyId::func(self.db, CallableDef::Func(func)));
        let callable = Callable::new(self.db, func_ty, span, None)
            .unwrap_or_else(|_| panic!("`{path}` is callable"));
        if kind == SumKind::Result {
            self.table
                .unify(callable.generic_args()[0], sum_ty.generic_args(self.db)[0])
                .expect("`panic_unwrap_err` takes any error");
        }
        callable
    }

    fn check_and_register_const_intrinsic(
        &mut self,
        expr: ExprId,
        callable: Callable<'db>,
        kind: ConstIntrinsicKind,
    ) -> bool {
        if let Some(ty) = callable.generic_args().first().copied() {
            let ty = self.normalize_ty(ty);
            let primary = expr.span(self.body()).into();
            match kind {
                ConstIntrinsicKind::SizeOf
                    if matches!(
                        runtime_size_bytes(self.db, ty),
                        Err(RuntimeSizeError::Overflow)
                    ) =>
                {
                    self.push_diag(BodyDiag::TypeSizeOverflow { primary, ty });
                    return false;
                }
                ConstIntrinsicKind::StorageSlots => {
                    if let Err(error) = storage_slot_span(self.db, ty) {
                        self.push_diag(BodyDiag::NoStorageLayout {
                            primary,
                            ty,
                            reason: error.summary(),
                        });
                        return false;
                    }
                }
                _ => {}
            }
        }
        self.env.register_const_intrinsic(expr, callable, kind);
        true
    }

    /// An expression's type can reach the normalization limit only once
    /// generic arguments are filled in, as in a call to
    /// `fn get<T: Tr>() -> T::Out`. The limit leaves an invalid type, which
    /// matches any type, so report it at the first expression that has it;
    /// enclosing expressions that inherit the type are not reported again,
    /// nor is a type that came from the expected type, which is reported
    /// where that type is written.
    fn report_normalization_limit(&mut self, expr: ExprId, ty: TyId<'db>, expected: TyId<'db>) {
        let is_limit =
            |ty| first_invalid_ty_cause(self.db, ty) == Some(InvalidCause::TypeNormalizationLimit);
        if !is_limit(ty) || is_limit(expected) {
            return;
        }
        let reported = self.diags.iter().any(|diag| {
            matches!(
                diag,
                FuncBodyDiag::Ty(TyDiagCollection::Ty(TyLowerDiag::TypeNormalizationLimit(_)))
            )
        });
        if !reported {
            self.push_diag(TyDiagCollection::from(TyLowerDiag::TypeNormalizationLimit(
                expr.span(self.body()).into(),
            )));
        }
    }

    pub(super) fn check_expr(&mut self, expr: ExprId, expected: TyId<'db>) -> ExprProp<'db> {
        self.check_expr_with_result_context(expr, expected, false)
    }

    pub(super) fn check_expr_unknown(&mut self, expr: ExprId) -> ExprProp<'db> {
        let t = self.fresh_ty();
        self.check_expr(expr, t)
    }

    pub(super) fn check_expr_with_discarded_result(
        &mut self,
        expr: ExprId,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let prop = self.check_expr_with_result_context(expr, expected, true);
        if !self.expr_propagates_discarded_result(expr) {
            self.check_unused_must_use(expr, prop.clone());
        }
        prop
    }

    fn check_expr_with_result_context(
        &mut self,
        expr: ExprId,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        let Partial::Present(expr_data) = self.env.expr_data(expr) else {
            let typed = ExprProp::invalid(self.db);
            self.env.type_expr(expr, typed.clone());
            return typed;
        };

        let expected = normalize_ty(self.db, expected, self.env.scope(), self.env.assumptions());

        self.env.set_never_coercion(expr, false);
        self.env.enter_expr(expr);
        let mut actual = match expr_data {
            Expr::Lit(LitKind::String(string_id)) => {
                let ty = self.string_literal_ty(*string_id, expected);
                if ty.is_ty_var(self.db) {
                    self.string_literal_spans
                        .push((ty, expr.span(self.body()).into()));
                }
                ExprProp::new(ty, true)
            }
            Expr::Lit(LitKind::Int(integer)) if integer.data(self.db).bits() > 256 => {
                // No primitive integer type can represent more than one EVM word.
                // Reject before lowering can silently discard the high bits, even
                // when the literal's contextual type has not been inferred yet.
                self.push_diag(BodyDiag::IntLiteralOutOfRange {
                    primary: expr.span(self.body()).into(),
                    literal: integer.data(self.db).to_string(),
                    ty: TyId::u256(self.db),
                });
                ExprProp::invalid(self.db)
            }
            Expr::Lit(lit) => ExprProp::new(self.lit_ty_for_expected(lit, expected), true),
            Expr::Block(..) => self.check_block(expr, expr_data, expected, result_discarded),
            Expr::Closure {
                params,
                ret_ty,
                body,
            } => self.check_closure(expr, *params, *ret_ty, *body),
            Expr::Un(..) => self.check_unary(expr, expr_data),
            Expr::Cast(inner, ty) => self.check_cast(expr, *inner, *ty),
            Expr::Try(inner) => self.check_try(expr, *inner),
            Expr::Bin(lhs, rhs, op) => self.check_binary(expr, *lhs, *rhs, *op),
            Expr::Call(..) => self.check_call(expr, expr_data),
            Expr::Assert(args) => self.check_assert(expr, args),
            Expr::UnsupportedMacroCall => {
                self.push_diag(BodyDiag::UnsupportedMacroCall(
                    expr.span(self.body()).into(),
                ));
                ExprProp::invalid(self.db)
            }
            Expr::MethodCall(..) => self.check_method_call(expr, expr_data, expected, None),
            Expr::Path(..) => self.check_path(expr, expr_data, expected),
            Expr::RecordInit(..) => self.check_record_init(expr, expr_data, expected),
            Expr::Field(..) => self.check_field(expr, expr_data),
            Expr::Tuple(..) => self.check_tuple(expr, expr_data, expected),
            Expr::Array(..) => self.check_array(expr, expr_data, expected),
            Expr::ArrayRep(..) => self.check_array_rep(expr, expr_data, expected),
            Expr::If(..) => self.check_if(expr, expr_data, expected, result_discarded),
            Expr::Match(..) => self.check_match(expr, expr_data, expected, result_discarded),
            Expr::Assign(..) => self.check_assign(expr, expr_data),
            Expr::AugAssign(..) => self.check_aug_assign(expr, expr_data),
            Expr::With(bindings, body) => {
                self.check_with(expr, bindings, *body, expected, result_discarded)
            }
            Expr::ItemQuote { candidates, holes } => {
                self.check_item_quote(candidates, holes, expected)
            }
        };
        self.env.leave_expr();
        // Only `ref p`, `mut p`, projection calls and a product parameter grant
        // accesses; a block (`unsafe { mut *p }`) forwards its tail's. An `if`
        // or `match` is not a place, so it grants none.
        if !matches!(
            expr_data,
            Expr::Un(_, UnOp::Ref | UnOp::Mut | UnOp::MaybeMut)
                | Expr::Path(_)
                | Expr::Call(..)
                | Expr::MethodCall(..)
                | Expr::Bin(_, _, BinOp::Index)
                | Expr::Block(..)
                | Expr::Try(..)
        ) {
            actual.shape = None;
        }

        actual.ty = normalize_ty(self.db, actual.ty, self.env.scope(), self.env.assumptions());
        self.report_normalization_limit(expr, actual.ty, expected);
        let typeable = Typeable::Expr(expr, actual.clone());
        actual.ty = self.unify_ty(typeable, actual.ty, expected);
        actual
    }

    fn expr_propagates_discarded_result(&self, expr: ExprId) -> bool {
        matches!(
            self.env.expr_data(expr),
            Partial::Present(Expr::Block(..) | Expr::If(..) | Expr::Match(..) | Expr::With(..))
        )
    }

    fn lit_ty_for_expected(&mut self, lit: &LitKind<'db>, expected: TyId<'db>) -> TyId<'db> {
        match lit {
            LitKind::String(_) if expected.is_core_dyn_string(self.db) => expected,
            _ => self.lit_ty(lit),
        }
    }

    fn check_block(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        let Expr::Block(stmts, kind) = expr_data else {
            unreachable!()
        };

        if stmts.is_empty() {
            ExprProp::new(TyId::unit(self.db), true)
        } else {
            self.env.enter_scope(expr);
            for &stmt in stmts[..stmts.len() - 1].iter() {
                self.check_discarded_stmt(stmt);
            }

            let last_stmt = stmts[stmts.len() - 1];
            let res = if result_discarded {
                let expected = if expected == TyId::unit(self.db) {
                    self.fresh_ty()
                } else {
                    expected
                };
                ExprProp::new(
                    self.check_discarded_stmt_with_expected(last_stmt, expected),
                    true,
                )
            } else if expected == TyId::unit(self.db) {
                self.check_discarded_stmt(last_stmt);
                ExprProp::new(TyId::unit(self.db), true)
            } else {
                match self.env.stmt_data(last_stmt) {
                    Partial::Present(Stmt::Expr(expr)) => self.check_expr(*expr, expected),
                    Partial::Present(_) => {
                        ExprProp::new(self.check_stmt(last_stmt, expected), true)
                    }
                    Partial::Absent => ExprProp::invalid(self.db),
                }
            };
            self.env.leave_scope();
            if *kind == BlockKind::Unsafe
                && let Partial::Present(Stmt::Expr(tail)) = self.env.stmt_data(last_stmt)
                && let Some(shape) = self.check_unsafe_split(*tail)
            {
                return ExprProp {
                    is_mut: !shape.has_access_of(self.db, BorrowKind::Ref),
                    shape: Some(shape),
                    ..res
                };
            }
            res
        }
    }

    /// The shape of an unsafe split: an `unsafe` block's tail `tail` that is a
    /// tuple of accesses grants each of them, in one session whose
    /// separation the block promises.
    fn check_unsafe_split(&mut self, tail: ExprId) -> Option<Shape<'db>> {
        let Partial::Present(Expr::Tuple(elems)) = self.env.expr_data(tail) else {
            return None;
        };
        let elems = elems.clone();
        let shapes: Vec<_> = elems
            .iter()
            .map(|elem| {
                let prop = self.env.typed_expr(*elem)?;
                Some(prop.shape.unwrap_or(Shape::Owned(prop.ty)))
            })
            .collect::<Option<_>>()?;
        if !shapes.iter().any(|shape| !matches!(shape, Shape::Owned(_))) {
            return None;
        }
        // Access components are places or calls of `#[raw_place]`
        // projections, which keep nothing for after their yield.
        for (elem, shape) in elems.iter().zip(&shapes) {
            if matches!(shape, Shape::Owned(_)) {
                continue;
            }
            let mut call = *elem;
            while let Partial::Present(Expr::Un(inner, UnOp::Mut | UnOp::MaybeMut | UnOp::Ref)) =
                self.env.expr_data(call)
            {
                call = *inner;
            }
            if matches!(
                self.env.expr_data(call),
                Partial::Present(Expr::Call(..) | Expr::MethodCall(..))
            ) && let Some(CallableDef::Func(func)) = self
                .result_signature(call)
                .map(|callable| callable.callable_def)
                && !func.is_raw_place(self.db)
                && let Some(callee) = func.name(self.db).to_opt()
            {
                self.push_diag(BodyDiag::UnsafeSplitOperand {
                    primary: elem.span(self.body()).into(),
                    callee,
                });
            }
        }
        for elem in elems {
            self.consume_access(elem);
        }
        // The split is as mutable as its grants: a `ref` one makes it read.
        let shape = Shape::Tuple(shapes);
        let prop = self.env.typed_expr(tail)?;
        self.env.type_expr(
            tail,
            ExprProp {
                is_mut: !shape.has_access_of(self.db, BorrowKind::Ref),
                shape: Some(shape.clone()),
                ..prop
            },
        );
        self.env.record_unsafe_split(tail);
        Some(shape)
    }

    fn check_discarded_stmt(&mut self, stmt: StmtId) {
        let ty = self.fresh_ty();
        self.check_discarded_stmt_with_expected(stmt, ty);
    }

    fn check_discarded_stmt_with_expected(
        &mut self,
        stmt: StmtId,
        expected: TyId<'db>,
    ) -> TyId<'db> {
        match self.env.stmt_data(stmt) {
            Partial::Present(Stmt::Expr(expr)) => {
                self.check_expr_with_discarded_result(*expr, expected).ty
            }
            Partial::Present(_) => self.check_stmt(stmt, expected),
            Partial::Absent => TyId::invalid(self.db, InvalidCause::ParseError),
        }
    }

    fn check_unused_must_use(&mut self, expr: ExprId, prop: ExprProp<'db>) {
        if prop.ty.has_invalid(self.db) {
            return;
        }

        if let Some(adt_ref) = prop.ty.adt_ref(self.db)
            && adt_ref.is_must_use(self.db)
        {
            self.push_diag(BodyDiag::UnusedMustUse {
                primary: expr.span(self.body()).into(),
                subject: MustUseSubject::Type(prop.ty),
            });
            return;
        }

        let Partial::Present(expr_data) = self.env.expr_data(expr) else {
            return;
        };
        if matches!(expr_data, Expr::Call(..) | Expr::MethodCall(..))
            && let Some(callable) = self.result_signature(expr)
            && callable.callable_def().is_must_use(self.db)
        {
            self.push_diag(BodyDiag::UnusedMustUse {
                primary: expr.span(self.body()).into(),
                subject: MustUseSubject::Function(callable.callable_def()),
            });
        }
    }

    /// Checks a closure expression and its body, inline: the body sees the
    /// enclosing bindings, and each one it uses is a capture, copied or
    /// moved into the closure's environment.
    fn check_closure(
        &mut self,
        expr: ExprId,
        params: FuncParamListId<'db>,
        ret_ty: Option<HirTyId<'db>>,
        body: ExprId,
    ) -> ExprProp<'db> {
        let def = ClosureDef {
            body: self.body(),
            expr,
            mode: self.env.owner().mode(),
        };
        let params = params.data(self.db);
        let span: DynLazySpan<'db> = expr.span(self.body()).into();
        if matches!(self.env.owner(), BodyOwner::AnonConstBody { .. })
            && !crate::analysis::ty::const_check::body_supports_const_closures(self.db, self.body())
        {
            self.push_diag(BodyDiag::ClosureInConstContext {
                primary: span.clone(),
            });
        }

        // The shape the callee the closure is passed to expects types its
        // unannotated parameters and its result in context. Against a shape
        // of another arity they are invalid, so the body does not cascade.
        let expectation = self.env.take_closure_expectation(expr).map(|expectation| {
            if expectation.params.len() == params.len() {
                return expectation;
            }
            // One pair, a product's or a tuple's, taken as two parameters.
            let untupled = matches!(&expectation.params[..], [param] if match param {
                Shape::Tuple(parts) => parts.len() == params.len(),
                _ if param.param_mode().is_some() => {
                    let ty = param.erased_ty(self.db);
                    ty.is_tuple(self.db) && ty.generic_args(self.db).len() == params.len()
                }
                _ => false,
            });
            self.push_diag(BodyDiag::ClosureArityMismatch {
                primary: span.clone(),
                expected: expectation.params.len(),
                given: params.len(),
                untupled,
            });
            let invalid = TyId::invalid(self.db, InvalidCause::Other);
            ClosureExpectation {
                params: vec![Shape::Access(BorrowKind::Ref, invalid); params.len()],
                ret: expectation.ret,
            }
        });

        self.env.enter_closure(def);
        let closure_span = expr.span(self.body()).into_closure_expr();
        let site = ParamSite::Closure(def);
        let mut param_shapes = Vec::new();
        for (idx, param) in params.iter().enumerate() {
            let expected = expectation
                .as_ref()
                .map(|expectation| &expectation.params[idx]);
            let param_span = closure_span.clone().params().param(idx);
            // A spread belongs only in a trait method's declaration.
            let shape = if param.is_spread() {
                self.push_diag(TyDiagCollection::from(TyLowerDiag::MisplacedSpread(
                    param_span.clone().into(),
                )));
                Shape::Owned(TyId::invalid(self.db, InvalidCause::Other))
            } else {
                self.closure_param(param, expected, param_span.clone().ty())
            };
            // A product parameter's binding owns the carriers of its parts,
            // which its pattern takes apart.
            // A parameter of an opaque shape takes a value of it whole.
            let mode = shape.param_mode().unwrap_or_else(|| {
                if !param.is_destructured() && !matches!(shape, Shape::Opaque(_)) {
                    self.push_diag(TyDiagCollection::from(
                        TyLowerDiag::ProductParamNotDestructured {
                            span: param_span.into(),
                            closure: true,
                        },
                    ));
                }
                self.env.register_param_product(site, idx, shape.clone());
                FuncParamMode::Own
            });
            let binding = LocalBinding::Param {
                site,
                idx,
                mode,
                ty: shape.erased_ty(self.db),
                is_mut: param.is_mut,
            };
            self.env
                .register_closure_param(param.binding_name(), binding);
            param_shapes.push(shape);
        }
        let ret = match ret_ty {
            Some(ret_ty) => self.lower_ty(ret_ty, closure_span.ret_ty()),
            None => expectation
                .and_then(|expectation| expectation.ret)
                .unwrap_or_else(|| self.fresh_ty()),
        };

        self.closure_results.insert(expr, ret);
        self.check_expr(body, ret);
        // A call deferred in the body resolves while the row can still take
        // its effects.
        self.resolve_pending(Some(def));
        let closure = self.leave_closure(def, param_shapes, ret);
        ExprProp::new(TyId::closure(self.db, closure), true)
    }

    /// An enclosing body's effect binding used in a closure body: the
    /// closure's row's component with its key, which each call's caller
    /// provides.
    fn capture_effect(&mut self, binding: LocalBinding<'db>) -> ExprProp<'db> {
        let LocalBinding::EffectParam {
            site,
            idx,
            binding_name,
            is_mut,
            ..
        } = binding
        else {
            unreachable!("an effect binding is captured")
        };
        // A binding whose requirement does not resolve has its error already.
        let Some((component, provided)) =
            self.env
                .semantic_effect_requirement(site, idx)
                .and_then(|requirement| {
                    self.env.closure_effect(
                        requirement.key,
                        binding_name,
                        requirement.binding_ty,
                        is_mut,
                    )
                })
        else {
            return ExprProp::invalid(self.db);
        };
        if let Some(provided) = provided {
            self.seed_closure_effect(provided);
        }
        let ty = self.env.lookup_binding_ty(&component);
        ExprProp {
            binding: Some(component),
            borrow_provider: self.concrete_borrow_provider_for_binding(component),
            ..ExprProp::new(ty, is_mut)
        }
    }

    /// Makes `req`, which no provider in a closure body meets, a component
    /// of the closure's row, returning whether it did. Rows cannot be.
    fn provide_closure_effect(
        &mut self,
        req: &EffectRequirementDecl<'db>,
        query: &EffectQuery<'db>,
    ) -> bool {
        if !self.env.in_closure() || self.env.fixed_closure().is_some() {
            return false;
        }
        let key = match &query.key {
            EffectPatternKey::Type(key) => {
                SemanticEffectRequirementKey::Type(self.table.fold_ty(self.db, key.carrier))
            }
            EffectPatternKey::Trait(key) => SemanticEffectRequirementKey::Trait(
                TraitKeySchema {
                    def: key.def,
                    args_no_self: key.args_no_self.clone(),
                    assoc_bindings: key.assoc_bindings.clone(),
                }
                .into_trait_inst(self.db)
                .fold_with(self.db, &mut self.table),
            ),
        };
        let has_var = match &key {
            SemanticEffectRequirementKey::Trait(inst) => {
                inst.args(self.db).iter().any(|ty| ty.has_var(self.db))
                    || inst
                        .assoc_ty_bindings(self.db)
                        .iter()
                        .any(|(_, ty)| ty.has_var(self.db))
            }
            key => key.binding_ty(self.db).is_none_or(|ty| ty.has_var(self.db)),
        };
        if has_var {
            return false;
        }
        let name = req
            .name
            .or_else(|| req.key_ty.as_path(self.db)?.ident(self.db).to_opt())
            .unwrap_or_else(|| IdentId::new(self.db, "effect".to_string()));
        let Some((_, provided)) = self
            .env
            .closure_effect(key, name, req.key_ty, req.required_mut)
        else {
            return false;
        };
        if let Some(provided) = provided {
            self.seed_closure_effect(provided);
        }
        true
    }

    /// Provides a new component of a closure's row in its body, below any
    /// `with` the body opens.
    fn seed_closure_effect(&mut self, provided: ProvidedEffect<'db>) {
        let Some(LocalBinding::EffectParam { site, idx, .. }) = provided.binding() else {
            return;
        };
        let (scope, assumptions) = (self.env.owner().scope(), self.env.assumptions());
        if let Some(requirement) = self.env.semantic_effect_requirement(site, idx)
            && let Some(req) = EffectRequirementDecl::from_effect_requirement(self.db, &requirement)
            && let Some(forwarder) =
                seed_forwarder_from_requirement(self, &req, provided, scope, assumptions)
        {
            self.env
                .effect_env_mut()
                .insert_base_forwarder(self.db, forwarder, scope, assumptions);
        }
    }

    /// `op` with `mut?` taken at the body's mode. A body without a mode has
    /// no `mut?`, which `expr` reports, taken as `ref`.
    pub(super) fn access_op(&mut self, expr: ExprId, op: UnOp) -> UnOp {
        if op != UnOp::MaybeMut {
            return op;
        }
        if self.env.owner().mode().is_none() {
            self.push_diag(BodyDiag::MaybeMutWithoutMode {
                primary: expr.span(self.body()).into(),
            });
        }
        match self.maybe_mut_kind() {
            BorrowKind::Mut => UnOp::Mut,
            BorrowKind::Ref => UnOp::Ref,
        }
    }

    /// The shape of a closure parameter: as annotated, where a product
    /// carries its parts' modes, else as `expected`, the shape the closure's
    /// callable bound gives the parameter, has it, else a view of an inferred
    /// type. A mode written without a type (`x: own`) keeps the mode and
    /// infers the type.
    fn closure_param(
        &mut self,
        param: &FuncParam<'db>,
        expected: Option<&Shape<'db>>,
        span: LazyTySpan<'db>,
    ) -> Shape<'db> {
        let db = self.db;
        let annotation = param.ty.to_opt();
        let (mode, payload, payload_span) = match annotation.map(|ty| ty.data(db)) {
            Some(TypeKind::Mode(mode, payload)) => (
                Some(match mode {
                    TypeMode::Own => FuncParamMode::Own,
                    TypeMode::Mut => FuncParamMode::Mut,
                    TypeMode::Ref => FuncParamMode::View,
                    // `mut?` is the mode of the `mut?` function that defines
                    // the closure.
                    TypeMode::MaybeMut => {
                        if self.env.owner().mode().is_none() {
                            self.push_diag(BodyDiag::MaybeMutWithoutMode {
                                primary: span.clone().into(),
                            });
                        }
                        match self.maybe_mut_kind() {
                            BorrowKind::Mut => FuncParamMode::Mut,
                            BorrowKind::Ref => FuncParamMode::View,
                        }
                    }
                }),
                payload.to_opt(),
                span.clone().into_mode_type().inner(),
            ),
            _ => (None, annotation, span.clone()),
        };
        let param_mode = mode
            .or_else(|| expected.and_then(Shape::param_mode))
            .unwrap_or(FuncParamMode::View);
        match payload {
            // A product's parts carry its modes.
            Some(ty) if is_param_product(db, ty) && mode.is_some() => {
                self.push_diag(TyDiagCollection::from(TyLowerDiag::ModeOnProduct {
                    span: span.into(),
                    shape: false,
                }));
                Shape::Owned(TyId::invalid(db, InvalidCause::Other))
            }
            Some(ty) if is_param_product(db, ty) => {
                let (scope, assumptions) = (self.env.scope(), self.env.assumptions());
                let diags =
                    check_param_product(db, ty, scope, span, assumptions, &LoweringContext::new());
                if !diags.is_empty() {
                    diags.into_iter().for_each(|diag| self.push_diag(diag));
                    return Shape::Owned(TyId::invalid(db, InvalidCause::Other));
                }
                lower_param_product(db, ty, scope, assumptions, self.env.owner().mode())
                    .expect("a product lowers to its shape")
                    .map_tys(self.db, &mut |ty| self.normalize_ty(ty))
            }
            // An associated shape's value, taken whole.
            Some(ty)
                if mode.is_none()
                    && may_name_shape(db, ty, self.env.owner().mode().is_some())
                    && let Some(opaque) = lower_opaque_param(
                        db,
                        ty,
                        self.env.scope(),
                        self.env.assumptions(),
                        self.env.owner().mode(),
                    ) =>
            {
                opaque.map_tys(self.db, &mut |ty| self.normalize_ty(ty))
            }
            Some(ty) => {
                let lowered = self.lower_ty(ty, payload_span);
                match expected {
                    // A mode-free annotation constrains a product's type and
                    // keeps its parts' modes.
                    Some(expected @ Shape::Tuple(_)) if mode.is_none() => {
                        self.equate_ty(lowered, expected.erased_ty(db), span.into());
                        expected.clone()
                    }
                    _ => Shape::param(param_mode, lowered),
                }
            }
            None => match expected {
                Some(expected) if mode.is_none() => expected.clone(),
                _ => {
                    let ty = expected.map_or_else(|| self.fresh_ty(), |shape| shape.erased_ty(db));
                    Shape::param(param_mode, ty)
                }
            },
        }
    }

    fn check_unary(&mut self, expr: ExprId, expr_data: &Expr<'db>) -> ExprProp<'db> {
        let Expr::Un(lhs, op) = expr_data else {
            unreachable!()
        };
        let op = &self.access_op(expr, *op);
        let mut prop = self.check_expr_unknown(*lhs);
        if prop.ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        // The result of a method on an open literal has no type to apply an
        // operator to yet.
        if matches!(op, UnOp::Plus | UnOp::Minus | UnOp::Not | UnOp::BitNot)
            && self.refuse_waiting_literal(prop.ty, lhs.span(self.body()).into())
        {
            return ExprProp::invalid(self.db);
        }

        if *op == UnOp::Deref {
            // Calldata and code are read-only spaces.
            if let Some((pointee, space)) = prop.ty.as_ptr(self.db) {
                return ExprProp::new(
                    pointee,
                    !matches!(space, AddressSpace::Calldata | AddressSpace::Code),
                );
            }

            let expected = TyId::ptr_to(self.db, self.fresh_ty());
            self.push_diag(BodyDiag::TypeMismatch {
                span: lhs.span(self.body()).into(),
                expected,
                given: prop.ty,
            });
            return ExprProp::invalid(self.db);
        }

        if prop.ty.is_integral_var(self.db)
            && matches!(op, UnOp::Plus | UnOp::Minus | UnOp::Not | UnOp::BitNot)
        {
            if *op == UnOp::Plus {
                return prop;
            }
            // Every integer type has `!` and `~`. `-` needs a signed type,
            // which is checked once the operand's type is known.
            let builtin = if *op == UnOp::Minus {
                self.env
                    .register_pending_negation(PendingNegation { expr, inner: *lhs });
                UnaryOp::Neg(self.overflow)
            } else {
                UnaryOp::BitNot
            };
            self.env
                .register_builtin_op(expr, BuiltinOp::Unary(builtin));
            return ExprProp::new(prop.ty, true);
        }

        if matches!(op, UnOp::Mut | UnOp::Ref) {
            if *op == UnOp::Mut && self.select_mut_place(*lhs) {
                prop = self.env.typed_expr(*lhs).expect("selected place is typed");
            }
            // A value of an opaque shape is passed on whole, at its mode:
            // `mut d.at()` calls the projection at `mut`.
            if let Some(shape @ Shape::Opaque(_)) = &prop.shape {
                self.consume_access(*lhs);
                if *op == UnOp::Mut && !shape.has_access_of(self.db, BorrowKind::Mut) {
                    self.report_cannot_borrow_mut(*lhs, expr.span(self.body()).into());
                    return ExprProp::invalid(self.db);
                }
                return prop;
            }
            if !self.env.is_place_expr(*lhs) {
                self.push_diag(BodyDiag::BorrowFromNonPlace {
                    primary: expr.span(self.body()).into(),
                });
                return ExprProp::invalid(self.db);
            }
            // A projection's result is a place: `mut v.at(i)` opens an
            // access inside the projection's grant.
            self.consume_access(*lhs);
            self.env
                .record_place_use(*lhs, super::env::PlaceUse::Borrow);

            let place_ty = prop.ty;
            let borrow_provider = self.access_provider(*lhs);

            let kind = if *op == UnOp::Mut {
                if !prop.is_mut {
                    self.report_cannot_borrow_mut(*lhs, expr.span(self.body()).into());
                    return ExprProp::invalid(self.db);
                }
                BorrowKind::Mut
            } else {
                BorrowKind::Ref
            };
            return ExprProp {
                is_mut: kind == BorrowKind::Mut,
                borrow_provider,
                shape: Some(Shape::Access(kind, place_ty)),
                ..ExprProp::new(place_ty, false)
            };
        }

        if prop.ty.contains_type_eval(self.db) {
            prop.ty = self.normalize_ty(prop.ty);
            if prop.ty.has_invalid(self.db) {
                if let Some(diag) =
                    emit_invalid_ty_error(self.db, prop.ty, lhs.span(self.body()).into())
                {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
        }

        let base_ty = prop.ty.base_ty(self.db);
        if base_ty.is_ty_var(self.db) {
            self.report_type_must_be_known(prop.ty, lhs.span(self.body()).into());
            return ExprProp::invalid(self.db);
        }

        if *op == UnOp::Plus {
            if prop.ty.is_integral(self.db) {
                return prop;
            }
            let diag = BodyDiag::UnsupportedUnaryPlus(expr.span(self.body()).into());
            self.push_diag(diag);
            return ExprProp::invalid(self.db);
        }

        if let Some(builtin) = self.builtin_unary_op(prop.ty, *op) {
            self.env
                .register_builtin_op(expr, BuiltinOp::Unary(builtin));
            return ExprProp::new(prop.ty, true);
        }
        let op = self.mode_op(prop.ty, *op);
        self.check_ops_trait(expr, prop.ty, &op, None)
    }

    /// The operator `op` on an operand of type `ty` as written in this body.
    /// In unchecked code, an operator that can overflow calls its wrapping
    /// trait. On a concrete type that doesn't implement it for any right
    /// operand, it calls the trait it calls in checked code. So does a type
    /// parameter or associated type whose bounds don't say it implements it,
    /// if the mode comes from configuration, which code doesn't choose. An
    /// `#[arithmetic(unchecked)]` over the code requires the bound.
    fn mode_op<T: Copy>(&mut self, ty: TyId<'db>, op: T) -> ModeOp<T>
    where
        ModeOp<T>: TraitOps,
    {
        let mode_op = ModeOp {
            op,
            overflow: self.overflow,
        };
        if !mode_op.wraps() {
            return mode_op;
        }
        let Some(trait_def) =
            resolve_core_trait(self.db, self.env.scope(), &mode_op.trait_path_segments())
        else {
            return mode_op;
        };
        let ty = ty.fold_with(self.db, &mut self.table);
        if matches!(ty.data(self.db), TyData::TyParam(_) | TyData::AssocTy(_))
            && self
                .env
                .owner()
                .scope()
                .source_arithmetic_mode(self.db)
                .is_some()
        {
            return mode_op;
        }
        let snapshot = self.snapshot_state();
        let mut args = vec![ty];
        args.extend(self.fresh_tys_n(trait_def.params(self.db).len() - 1));
        let goal = TraitInstId::new_simple(self.db, trait_def, args);
        let solve_cx =
            TraitSolveCx::new(self.db, self.env.scope()).with_assumptions(self.env.assumptions());
        let implemented = !matches!(
            is_goal_satisfiable(self.db, solve_cx, goal),
            GoalSatisfiability::UnSat(_) | GoalSatisfiability::ContainsInvalid
        );
        self.rollback_state(snapshot);
        if implemented {
            mode_op
        } else {
            ModeOp {
                op,
                overflow: Overflow::Checked,
            }
        }
    }

    /// The built-in operation of the unary operator `op` on an operand of
    /// type `ty`. Operators on integers and `bool`s are built in, not calls of
    /// operator traits.
    fn builtin_unary_op(&mut self, ty: TyId<'db>, op: UnOp) -> Option<UnaryOp> {
        let ty = ty.fold_with(self.db, &mut self.table);
        Some(match op {
            UnOp::Minus if ty.as_prim(self.db).is_some_and(PrimTy::is_signed_int) => {
                UnaryOp::Neg(self.overflow)
            }
            UnOp::Not if ty.is_bool(self.db) => UnaryOp::Not,
            UnOp::Not | UnOp::BitNot if ty.is_integral(self.db) => UnaryOp::BitNot,
            _ => return None,
        })
    }

    /// The built-in operation of the binary operator `op` on a left operand
    /// of type `ty`, whose right operand has the same type. Operators on
    /// integers and `bool`s are built in, not calls of operator traits.
    fn builtin_binary_op(&mut self, ty: TyId<'db>, op: BinOp) -> Option<BinaryOp> {
        let ty = ty.fold_with(self.db, &mut self.table);
        let builtin = BinaryOp::new(op, self.overflow)?;
        (ty.is_integral(self.db)
            || ty.is_bool(self.db)
                && matches!(
                    builtin,
                    BinaryOp::BitAnd
                        | BinaryOp::BitOr
                        | BinaryOp::BitXor
                        | BinaryOp::Comp(CompBinOp::Eq | CompBinOp::NotEq)
                ))
        .then_some(builtin)
    }

    /// `e?` on an `Option` or `Result`, a value or a sum shape: the payload,
    /// or else an early exit with the operand's empty variant, which the
    /// function's return must be able to carry (the same kind of sum, with
    /// the same error type).
    fn check_try(&mut self, expr: ExprId, inner: ExprId) -> ExprProp<'db> {
        let prop = self.check_expr_unknown(inner);
        let ty = prop.ty.fold_with(self.db, &mut self.table);
        let ty = self.normalize_ty(ty);
        if ty.has_invalid(self.db) {
            self.env.reject_expr_for_lowering(expr);
            return ExprProp::invalid(self.db);
        }
        let scope = self.env.scope();
        let Some(kind) = sum_kind(self.db, scope, ty) else {
            self.env.reject_expr_for_lowering(expr);
            self.push_diag(BodyDiag::TryOnNonSum {
                primary: inner.span(self.body()).into(),
                ty,
            });
            return ExprProp::invalid(self.db);
        };
        let (result, projection) = self.return_target(self.regions().expr(expr));
        let exit = super::env::TryExit {
            expr,
            scope,
            kind,
            plan: if matches!(&prop.shape, Some(Shape::Sum { .. })) {
                super::TryPlan::GrantPayload
            } else {
                super::TryPlan::ReadValue
            },
            operand: ty,
            // The empty variant must be constructible in the actual
            // result carrier. A grant of the entire sum is not a sum.
            result: projection.map_or(result, |shape| shape.carrier_ty(self.db)),
        };
        if self.check_try_exit(exit, false) == Some(false) {
            return ExprProp::invalid(self.db);
        }
        if let Some(Shape::Sum { payload, .. }) = prop.shape {
            self.consume_access(inner);
            let shape = (!matches!(*payload, Shape::Owned(_))).then(|| (*payload).clone());
            // The payload is mutable as a call's result is.
            return ExprProp {
                is_mut: matches!(shape, None | Some(Shape::Access(BorrowKind::Mut, _))),
                shape,
                ..ExprProp::new(payload.erased_ty(self.db), true)
            };
        }
        let args = ty.generic_args(self.db);
        ExprProp::new(args[kind.payload_arg()], true)
    }

    /// The payload can be used while the enclosing result is still open.
    /// Return None only when the requirement has been queued for another pass.
    pub(super) fn check_try_exit(
        &mut self,
        exit: super::env::TryExit<'db>,
        final_pass: bool,
    ) -> Option<bool> {
        let db = self.db;
        let previous = self.env.replace_scope(exit.scope);
        let operand = self.normalize_ty(exit.operand);
        let ret = self.normalize_ty(exit.result);
        self.env.replace_scope(previous);
        let kind = sum_kind(db, exit.scope, ret);
        if !final_pass && kind.is_none() && ret.has_var(db) {
            self.env.register_try_exit(exit);
            return None;
        }
        let valid = kind == Some(exit.kind)
            && (exit.kind == SumKind::Option
                || self.can_forward_error(operand.generic_args(db)[0], ret.generic_args(db)[0]));
        if valid {
            self.env.record_try_plan(exit.expr, exit.plan);
        } else {
            self.env.reject_expr_for_lowering(exit.expr);
            if !ret.has_invalid(db) {
                self.push_diag(BodyDiag::TryReturnMismatch {
                    primary: exit.expr.span(self.body()).into(),
                    operand,
                    ret,
                });
            }
        }
        Some(valid)
    }

    /// An impossible failure transfers no payload. Otherwise the error is
    /// forwarded unchanged, so even nested types must agree after inference.
    /// Ordinary unification alone allows `!` on either side at any depth.
    pub(super) fn can_forward_error(&mut self, from: TyId<'db>, to: TyId<'db>) -> bool {
        let [from, to] = [from, to].map(|ty| self.normalize_ty(ty));
        if from.is_never(self.db) {
            return true;
        }
        let snapshot = self.table.snapshot();
        if self.table.unify(from, to).is_ok()
            && from.fold_with(self.db, &mut self.table) == to.fold_with(self.db, &mut self.table)
        {
            self.table.commit(snapshot);
            true
        } else {
            self.table.rollback_to(snapshot);
            false
        }
    }

    fn check_cast(
        &mut self,
        expr: ExprId,
        inner_expr: ExprId,
        target_ty: Partial<crate::hir_def::TypeId<'db>>,
    ) -> ExprProp<'db> {
        let Some(hir_target_ty) = target_ty.to_opt() else {
            return ExprProp::invalid(self.db);
        };

        let span = expr.span(self.body()).into_cast_expr().ty();
        let target_ty = self.lower_ty(hir_target_ty, span);
        if target_ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        // A fixed String cast supplies the width of a string literal, just
        // as an annotation does. Other casts still infer the source type
        // independently before checking whether the conversion is allowed.
        let inner_prop = if target_ty.is_string(self.db)
            && matches!(
                inner_expr.data(self.db, self.body()),
                Partial::Present(Expr::Lit(LitKind::String(_)))
            ) {
            self.check_expr(inner_expr, target_ty)
        } else {
            self.check_expr_unknown(inner_expr)
        };
        if inner_prop.ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        let from = self.normalize_ty(inner_prop.ty);
        let to = self.normalize_ty(target_ty);

        if self.refuse_waiting_literal(from, inner_expr.span(self.body()).into()) {
            return ExprProp::invalid(self.db);
        }

        if from == to {
            // Semantic lowering uses the operand whole for these casts.
            return ExprProp::new(to, true);
        }

        let from_leaf = self.peel_transparent_newtypes(from);
        let to_leaf = self.peel_transparent_newtypes(to);
        let literal = match inner_expr.data(self.db, self.body()) {
            Partial::Present(Expr::Lit(LitKind::Int(integer))) => Some((*integer, false)),
            Partial::Present(Expr::Un(inner, UnOp::Minus)) => {
                match inner.data(self.db, self.body()) {
                    Partial::Present(Expr::Lit(LitKind::Int(integer))) => Some((*integer, true)),
                    _ => None,
                }
            }
            Partial::Present(Expr::Un(inner, UnOp::Plus)) => {
                match inner.data(self.db, self.body()) {
                    Partial::Present(Expr::Lit(LitKind::Int(integer))) => Some((*integer, false)),
                    _ => None,
                }
            }
            _ => None,
        };
        let literal = if let Some((int_id, negative)) = literal {
            if negative {
                self.env.take_pending_negation(inner_expr);
            }
            let value = int_id.data(self.db);
            if !negative
                && to.is_string(self.db)
                && self.int_literal_fits_in_ty(value, TyId::u256(self.db))
            {
                let _ = self.table.unify(from, TyId::u256(self.db));
                return ExprProp::new(to, true);
            }

            // Unify the literal's type variable with the target leaf type, or
            // with a word for a target no literal converts to, so it doesn't
            // remain unresolved and report a spurious "type annotation needed".
            // A negated literal takes the signed word, which holds it.
            let leaf_or_word = if to_leaf.is_integral(self.db) {
                to_leaf
            } else if negative {
                TyId::new(self.db, TyData::TyBase(TyBase::Prim(PrimTy::I256)))
            } else {
                TyId::u256(self.db)
            };
            let _ = self.table.unify(from, leaf_or_word);
            let fits = if negative {
                self.negated_int_literal_fits_in_ty(value, to)
            } else {
                self.int_literal_fits_in_ty(value, to)
            };
            if fits {
                return self.finish_newtype_cast(expr, to);
            }
            Some((value, negative))
        } else {
            None
        };

        if literal.is_none() {
            // Fail if the source type is unknown.
            if from.base_ty(self.db).is_ty_var(self.db) {
                self.report_type_must_be_known(from, inner_expr.span(self.body()).into());
                return ExprProp::invalid(self.db);
            }

            if self.is_lossless_cast(from, to)
                || self.is_provably_lossless_cast_expr(inner_expr, from, to)
            {
                // A non-identity cast unwraps the operand down to its leaf.
                self.env
                    .record_place_use(inner_expr, super::env::PlaceUse::Read(from_leaf));
                return self.finish_newtype_cast(expr, to);
            }
        }

        // Only a conversion between integers can fail for being lossy; any
        // other failing cast is one `as` has no rule for.
        let db = self.db;
        let lossy = from_leaf.is_integral(db) && to_leaf.is_integral(db);
        let note = if let Some((value, negative)) = literal
            && to_leaf.is_integral(db)
        {
            format!(
                "integer literal `{}{value}` is not representable in `{}`",
                if negative { "-" } else { "" },
                to_leaf.pretty_print(db),
            )
        } else if has_invisible_newtype_field(db, self.env.scope(), from)
            || has_invisible_newtype_field(db, self.env.scope(), to)
        {
            "cast is not allowed because the struct field is not `pub`".to_string()
        } else if lossy {
            "try using `.downcast()` for checked narrowing/sign changes, or \
             `.downcast_truncate()` / `.downcast_saturate()` / `.downcast_unchecked()`"
                .to_string()
        } else if from_leaf.as_ptr(db).is_some() && to_leaf.as_ptr(db).is_some() {
            "a pointer cannot change its address space".to_string()
        } else if from_leaf.as_ptr(db).is_some() || to_leaf.as_ptr(db).is_some() {
            "a memory pointer converts only to and from its `usize` address, and a state \
             pointer to and from its `u256` slot or offset"
                .to_string()
        } else if from_leaf.is_string(db) || to_leaf.is_string(db) {
            "a `String` converts only to and from `u256`".to_string()
        } else if from_leaf.is_unit_variant_only_enum(db) && to_leaf.is_integral(db) {
            format!(
                "`as` does not convert `{}`: a fieldless enum has no integer conversion; use a \
                 `match` to map its variants to values",
                from_leaf.pretty_print(db),
            )
        } else if !(from_leaf.is_integral(db) || from_leaf.is_bool(db)) {
            format!("`as` does not convert `{}`", from_leaf.pretty_print(db))
        } else {
            // An integer or `bool` source converts to any integer.
            format!("`as` does not convert to `{}`", to_leaf.pretty_print(db))
        };

        let diag = BodyDiag::InvalidCast {
            primary: expr.span(self.body()).into(),
            from,
            to,
            lossy,
            note,
        };
        self.push_diag(diag);
        ExprProp::invalid(self.db)
    }

    fn finish_newtype_cast(&mut self, expr: ExprId, target: TyId<'db>) -> ExprProp<'db> {
        let mut layer = target;
        while let Some(inner) = transparent_newtype_field_ty(self.db, self.env.scope(), layer) {
            if !self.check_carry_construction(layer, expr.span(self.body()).into()) {
                return ExprProp::invalid(self.db);
            }
            layer = inner;
        }
        ExprProp::new(target, true)
    }

    // Allow eg `(some_u256 >> 224) as u32`
    fn is_provably_lossless_cast_expr(&self, expr: ExprId, from: TyId<'db>, to: TyId<'db>) -> bool {
        let body = self.body();
        let (from, to) = (
            self.peel_transparent_newtypes(from),
            self.peel_transparent_newtypes(to),
        );
        if let Partial::Present(Expr::Bin(_, rhs, BinOp::Arith(ArithBinOp::RShift))) =
            expr.data(self.db, body)
            && let Partial::Present(Expr::Lit(LitKind::Int(shift_int))) = rhs.data(self.db, body)
            && let Some(shift) = shift_int.data(self.db).to_usize()
        {
            Target::ALL.into_iter().all(|target| {
                matches!(
                    (
                        self.prim_int_signed_bits(from, target),
                        self.prim_int_signed_bits(to, target),
                    ),
                    (Some((false, from_bits)), Some((false, to_bits)))
                        if to_bits >= from_bits.saturating_sub(shift)
                )
            })
        } else {
            false
        }
    }

    fn is_lossless_cast(&self, from: TyId<'db>, to: TyId<'db>) -> bool {
        if from == to {
            return true;
        }

        let from_leaf = self.peel_transparent_newtypes(from);
        let to_leaf = self.peel_transparent_newtypes(to);

        if from_leaf == to_leaf {
            return true;
        }

        if from_leaf.is_bool(self.db) {
            return self.prim_int_signed_bits(to_leaf, Target::Evm).is_some();
        }

        if to_leaf.is_bool(self.db) {
            return false;
        }

        if self.is_string_word_cast(from_leaf, to_leaf) {
            return true;
        }

        if self.is_pointer_cast(from_leaf, to_leaf)
            || self.is_pointer_address_cast(from_leaf, to_leaf)
        {
            return true;
        }

        self.is_lossless_int_cast(from_leaf, to_leaf)
    }

    fn is_string_word_cast(&self, from: TyId<'db>, to: TyId<'db>) -> bool {
        (from.is_string(self.db) && self.is_plain_u256(to))
            || (self.is_plain_u256(from) && to.is_string(self.db))
    }

    /// A cast between pointers into one space.
    fn is_pointer_cast(&self, from: TyId<'db>, to: TyId<'db>) -> bool {
        matches!(
            (from.as_ptr(self.db), to.as_ptr(self.db)),
            (Some((_, from)), Some((_, to))) if from == to
        )
    }

    /// A memory pointer is its `usize` address; a state pointer is the `u256`
    /// slot or offset it names.
    fn is_pointer_address_cast(&self, from: TyId<'db>, to: TyId<'db>) -> bool {
        let is_address = |ptr: TyId<'db>, address: TyId<'db>| {
            ptr.as_ptr(self.db).is_some_and(|(_, space)| {
                if space == AddressSpace::Memory {
                    address.as_prim(self.db) == Some(PrimTy::Usize)
                } else {
                    self.is_plain_u256(address)
                }
            })
        };
        is_address(from, to) || is_address(to, from)
    }

    fn is_plain_u256(&self, ty: TyId<'db>) -> bool {
        matches!(
            ty.base_ty(self.db).data(self.db),
            TyData::TyBase(TyBase::Prim(PrimTy::U256))
        )
    }

    fn check_carry_construction(&mut self, ty: TyId<'db>, span: DynLazySpan<'db>) -> bool {
        let Some(adt) = ty.adt_def(self.db).map(|adt| adt.adt_ref(self.db)) else {
            return true;
        };
        // A quoted path can resolve using its producer's scope. Construction
        // belongs to the body where that path is actually used.
        if adt.permits_construction_from(self.db, self.env.owner().scope()) {
            return true;
        }
        self.push_diag(BodyDiag::CarryConstruction {
            primary: span,
            ty,
            definition: adt.name_span(self.db),
        });
        false
    }

    /// Constructing or destructuring a tuple struct requires all of its fields
    /// to be visible. Reports the first invisible field at `span` and returns
    /// `false` if one exists.
    pub(super) fn check_tuple_struct_fields_visible(
        &mut self,
        ty: TyId<'db>,
        span: DynLazySpan<'db>,
    ) -> bool {
        let Some(struct_) = ty.as_tuple_struct(self.db) else {
            return true;
        };
        let parent = FieldParent::Struct(struct_);
        for (idx, field) in parent.fields(self.db).enumerate() {
            let scope = ScopeId::Field(parent, idx as u16);
            if !is_scope_visible_from(self.db, scope, self.env.scope()) {
                let Some(name) = field.name(self.db) else {
                    continue;
                };
                self.push_diag(PathResDiag::Invisible(
                    span,
                    Some(name),
                    scope.name_span(self.db),
                ));
                return false;
            }
        }
        true
    }

    fn peel_transparent_newtypes(&self, mut ty: TyId<'db>) -> TyId<'db> {
        while let Some(inner) = transparent_newtype_field_ty(self.db, self.env.scope(), ty) {
            ty = inner;
        }
        ty
    }

    fn prim_int_signed_bits(&self, ty: TyId<'db>, target: Target) -> Option<(bool, usize)> {
        let prim = ty.as_prim(self.db)?;
        Some((prim.is_signed_int(), prim_int_bits(prim, target)?))
    }

    /// `usize` and `isize` take the target's width, so a cast must be
    /// lossless on every target.
    fn is_lossless_int_cast(&self, from: TyId<'db>, to: TyId<'db>) -> bool {
        Target::ALL.into_iter().all(|target| {
            match (
                self.prim_int_signed_bits(from, target),
                self.prim_int_signed_bits(to, target),
            ) {
                (Some((from_signed, from_bits)), Some((to_signed, to_bits))) => {
                    match (from_signed, to_signed) {
                        (false, false) | (true, true) => to_bits >= from_bits,
                        (false, true) => to_bits > from_bits,
                        (true, false) => false,
                    }
                }
                _ => false,
            }
        })
    }

    fn int_literal_fits_in_ty(&self, value: &BigUint, target_ty: TyId<'db>) -> bool {
        self.peel_transparent_newtypes(target_ty)
            .as_prim(self.db)
            .is_some_and(|prim| {
                int_literal_fits_prim(
                    self.db.compilation_settings().target(self.db),
                    prim,
                    value,
                    false,
                )
            })
    }

    fn negated_int_literal_fits_in_ty(&self, value: &BigUint, target_ty: TyId<'db>) -> bool {
        self.peel_transparent_newtypes(target_ty)
            .as_prim(self.db)
            .is_some_and(|prim| {
                int_literal_fits_prim(
                    self.db.compilation_settings().target(self.db),
                    prim,
                    value,
                    true,
                )
            })
    }

    fn check_binary(
        &mut self,
        expr: ExprId,
        lhs_expr: ExprId,
        rhs_expr: ExprId,
        op: BinOp,
    ) -> ExprProp<'db> {
        // Logical operands must be bools
        if let BinOp::Logical(_) = op {
            let bool = TyId::bool(self.db);
            let lhs = self.check_expr(lhs_expr, bool);
            let rhs = self.check_expr(rhs_expr, bool);
            return if lhs.ty.is_bool(self.db) && rhs.ty.is_bool(self.db) {
                ExprProp::new(bool, true)
            } else {
                ExprProp::invalid(self.db)
            };
        }

        // Range expressions construct Range types directly
        if matches!(op, BinOp::Arith(ArithBinOp::Range)) {
            return self.check_range_expr(expr, lhs_expr, rhs_expr);
        }

        let lhs = self.check_expr_unknown(lhs_expr);
        if lhs.ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        let lhs_place_ty = lhs.ty;
        if matches!(op, BinOp::Index) {
            // The indexed base is a place, possibly a projection's result.
            self.consume_access(lhs_expr);
        }
        if matches!(op, BinOp::Index) && lhs_place_ty.is_array(self.db) {
            // Built-in array indexing (TODO: move to trait impl)
            let args = lhs_place_ty.generic_args(self.db);
            let elem_ty = args[0];
            let index_ty = args[1].const_ty_ty(self.db).unwrap();
            self.check_expr(rhs_expr, index_ty);
            // Check the index for static array
            if let Some(index) = self.try_eval_static_int(rhs_expr, index_ty)
                && let Some(len) = lhs_place_ty.array_len(self.db)
                && index.data(self.db) >= &BigUint::from(len)
            {
                self.push_diag(BodyDiag::ArrayIndexOutOfBounds {
                    primary: rhs_expr.span(self.body()).into(),
                    index,
                    len,
                })
            }
            return ExprProp::new(elem_ty, lhs.is_mut);
        }
        if matches!(op, BinOp::Index) {
            let base_ty = self.normalize_ty(lhs_place_ty);
            if let Some((key_ty, output_ty)) = crate::analysis::ty::state_index_tys(
                self.db,
                self.env.scope(),
                base_ty,
                self.env.assumptions(),
            ) {
                // An entry of a collection whose elements are places is a
                // place, mutable through a mutable base, like an array element.
                self.check_expr(rhs_expr, key_ty);
                self.env.record_place_entry(expr);
                return ExprProp::new(output_ty, lhs.is_mut);
            }
        }

        let mut lhs = lhs;
        if lhs.ty.contains_type_eval(self.db) {
            lhs.ty = self.normalize_ty(lhs.ty);
            if lhs.ty.has_invalid(self.db) {
                if let Some(diag) =
                    emit_invalid_ty_error(self.db, lhs.ty, lhs_expr.span(self.body()).into())
                {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
        }

        // The operators on integers, including ones whose type is not yet
        // known, and on bools are built in.
        if let Some(builtin) = self.builtin_binary_op(lhs.ty, op) {
            self.check_expr(rhs_expr, lhs.ty);
            self.env
                .register_builtin_op(expr, BuiltinOp::Binary(builtin));
            let ty = if matches!(op, BinOp::Comp(_)) {
                TyId::bool(self.db)
            } else {
                lhs.ty
            };
            return ExprProp::new(ty, true);
        }

        if self.refuse_waiting_literal(lhs.ty, lhs_expr.span(self.body()).into()) {
            // The right operand is checked against no type, so that a literal
            // there does not report a type annotation as well.
            let no_ty = TyId::invalid(self.db, InvalidCause::Other);
            self.check_expr(rhs_expr, no_ty);
            return ExprProp::invalid(self.db);
        }

        // Fail if lhs ty is unknown. An open string literal's operator is
        // looked up on the types the literal may take.
        if let TyData::TyVar(var) = lhs.ty.base_ty(self.db).data(self.db)
            && !matches!(var.sort, TyVarSort::String { .. })
        {
            self.check_expr_unknown(rhs_expr);
            self.report_type_must_be_known(lhs.ty, lhs_expr.span(self.body()).into());
            return ExprProp::invalid(self.db);
        }

        let op = self.mode_op(lhs.ty, op);
        self.check_ops_trait(expr, lhs.ty, &op, Some(rhs_expr))
    }

    /// Checks `-x` on an integer whose type was not known where it is
    /// written, once it is: a negated literal must fit the type, and the type
    /// must be signed. Returns whether the type is known.
    pub(super) fn check_pending_negation(&mut self, pending: PendingNegation) -> bool {
        let PendingNegation { expr, inner } = pending;
        let Some(inner_prop) = self.env.typed_expr(inner) else {
            return true;
        };
        let operand_ty = {
            let mut prober = super::env::Prober::new(
                &mut self.table,
                self.env.scope(),
                &self.env.finalized_closures,
            );
            inner_prop.ty.fold_with(self.db, &mut prober)
        };
        let operand_ty = self.normalize_ty(operand_ty);
        if operand_ty.has_invalid(self.db) {
            return true;
        }
        if operand_ty.is_integral_var(self.db) || operand_ty.base_ty(self.db).is_ty_var(self.db) {
            return false;
        }
        if let Some(int_id) = self.try_get_literal_int(inner) {
            let literal = int_id.data(self.db);
            if self.negated_int_literal_fits_in_ty(literal, operand_ty) {
                return true;
            }
            if self
                .peel_transparent_newtypes(operand_ty)
                .base_ty(self.db)
                .is_prim(self.db)
            {
                self.push_diag(BodyDiag::IntLiteralOutOfRange {
                    primary: expr.span(self.body()).into(),
                    literal: format!("-{literal}"),
                    ty: operand_ty,
                });
                return true;
            }
        }
        if self.builtin_unary_op(operand_ty, UnOp::Minus).is_none() {
            let diag = BodyDiag::ops_trait_not_implemented(
                self.db,
                expr.span(self.body()).into(),
                operand_ty,
                &UnOp::Minus,
            );
            self.push_diag(diag);
        }
        true
    }

    fn check_let_condition(&mut self, pat: PatId, scrutinee: ExprId) -> ExprProp<'db> {
        let scrutinee_ty = self.fresh_ty();
        let scrutinee_prop = self.check_expr(scrutinee, scrutinee_ty);
        self.take_initializer_marker(scrutinee, &[pat], MarkerPosition::Scrutinee);
        let scrutinee_prop = self.open_matched_place(scrutinee, scrutinee_prop, [pat]);
        let pat_ty = self.scrutinee_pat_ty(scrutinee, scrutinee_prop.ty, &[pat]);
        self.check_refutable_pat(pat, pat_ty);
        self.bind_pattern_source(pat, scrutinee, &scrutinee_prop, false);

        ExprProp::new(TyId::bool(self.db), true)
    }

    pub(super) fn check_cond(&mut self, cond: CondId) -> ExprProp<'db> {
        let Partial::Present(cond_data) = cond.data(self.db, self.body()) else {
            return ExprProp::invalid(self.db);
        };

        match cond_data {
            Cond::Expr(expr) => self.check_expr(*expr, TyId::bool(self.db)),
            Cond::Let(pat, scrutinee) => self.check_let_condition(*pat, *scrutinee),
            Cond::Bin(lhs, rhs, op) => {
                let lhs = self.check_cond(*lhs);
                match op {
                    LogicalBinOp::And => self.env.flush_pending_bindings(),
                    LogicalBinOp::Or => self.env.clear_pending_bindings(),
                }
                let rhs = self.check_cond(*rhs);
                if lhs.ty.is_bool(self.db) && rhs.ty.is_bool(self.db) {
                    ExprProp::new(TyId::bool(self.db), true)
                } else {
                    ExprProp::invalid(self.db)
                }
            }
        }
    }

    /// Check a range expression `start..end` and return the Range type.
    ///
    /// Both operands must be `usize`. The result type depends on whether bounds
    /// are compile-time constants:
    /// - `Range<Known<S>, Known<E>>` when both are literals (0 words)
    /// - `Range<Known<S>, Unknown>` when only start is literal (1 word)
    /// - `Range<Unknown, Known<E>>` when only end is literal (1 word)
    /// - `Range<Unknown, Unknown>` when neither is literal (2 words)
    fn check_range_expr(
        &mut self,
        _expr: ExprId,
        start_expr: ExprId,
        end_expr: ExprId,
    ) -> ExprProp<'db> {
        let usize_ty = TyId::new(self.db, TyData::TyBase(TyBase::Prim(PrimTy::Usize)));

        // Check that both operands are usize
        self.check_expr(start_expr, usize_ty);
        self.check_expr(end_expr, usize_ty);

        // Try to detect if bounds are literal integers
        let start_lit = self.try_get_literal_int(start_expr);
        let end_lit = self.try_get_literal_int(end_expr);

        // Resolve Range types from core library
        match resolve_core_range_types(self.db, self.env.scope()) {
            Some(types) => {
                // Construct appropriate bound types based on constness
                let start_bound =
                    self.make_range_bound(start_lit, types.known, types.unknown, usize_ty);
                let end_bound =
                    self.make_range_bound(end_lit, types.known, types.unknown, usize_ty);

                // Construct Range<StartBound, EndBound>
                let range_s = TyId::app(self.db, types.range, start_bound);
                let range_full = TyId::app(self.db, range_s, end_bound);
                ExprProp::new(range_full, true)
            }
            _ => {
                // Fallback: if Range/Known/Unknown isn't found, return invalid
                // This shouldn't happen in normal usage
                ExprProp::invalid(self.db)
            }
        }
    }

    /// Try to extract a literal integer value from an expression.
    /// Returns `Some(IntegerId)` if the expression is a literal integer, `None` otherwise.
    fn try_get_literal_int(&self, expr: ExprId) -> Option<IntegerId<'db>> {
        let Partial::Present(expr_data) = self.env.expr_data(expr) else {
            return None;
        };

        match expr_data {
            Expr::Lit(LitKind::Int(int_id)) => Some(*int_id),
            _ => None,
        }
    }

    fn try_eval_static_int(&self, expr: ExprId, expected: TyId<'db>) -> Option<IntegerId<'db>> {
        if let Some(value) = self.try_get_literal_int(expr) {
            // A literal out of its type's range is reported as such, not as
            // a value.
            return self
                .int_literal_fits_in_ty(value.data(self.db), expected)
                .then_some(value);
        }
        if let Some(const_ref) = self.env.expr_const_ref(expr)
            && let Some(const_ref) =
                resolve_semantic_const_ref(self.db, const_ref, expected, SemOrigin::Expr(expr))
            && let EvalOutcome::Ready(value) = eval_const_ref(self.db, const_ref)
            && let SemConstValue::Scalar {
                value: SemConstScalar::Int { value },
                ..
            } = value.value(self.db)
        {
            let (sign, bytes) = value.to_bytes_be();
            if sign != Sign::Minus {
                return Some(IntegerId::new(self.db, BigUint::from_bytes_be(&bytes)));
            }
        }
        let value = try_eval_const_int_expr(self.db, self.body(), expr, expected)?;
        let (sign, bytes) = value.to_bytes_be();
        (sign != Sign::Minus).then(|| IntegerId::new(self.db, BigUint::from_bytes_be(&bytes)))
    }

    /// Create a range bound type: either `Known<N>` for a literal or `Unknown`.
    fn make_range_bound(
        &self,
        lit: Option<IntegerId<'db>>,
        known_base: TyId<'db>,
        unknown_ty: TyId<'db>,
        usize_ty: TyId<'db>,
    ) -> TyId<'db> {
        match lit {
            Some(int_id) => {
                // Create Known<N> where N is the literal value
                let const_ty = const_ty_from_sem_const(
                    self.db,
                    int_const(
                        self.db,
                        usize_ty,
                        BigInt::from(int_id.data(self.db).clone()),
                    ),
                );
                let const_ty_id = TyId::const_ty(self.db, const_ty);
                TyId::app(self.db, known_base, const_ty_id)
            }
            None => unknown_ty,
        }
    }

    fn check_item_quote(
        &mut self,
        candidates: &[crate::core::meta::CodeKind],
        holes: &[(ExprId, crate::core::meta::QuoteHoleExpect)],
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        use crate::core::meta::{CodeKind, QuoteHoleExpect, code_kind_from_ty, code_ty_for_kind};

        let expected_resolved = self.table.instantiate_to_term(expected);
        let default_kind = candidates.first().copied().unwrap_or(CodeKind::Item);
        let chosen_kind = code_kind_from_ty(self.db, expected_resolved)
            .filter(|kind| candidates.contains(kind))
            .unwrap_or(default_kind);

        let ident_ty = |tc: &Self| {
            crate::analysis::ty::corelib::resolve_lib_type_path(
                tc.db,
                tc.env.scope(),
                "core::meta::Ident",
            )
            .unwrap_or_else(|| TyId::invalid(tc.db, InvalidCause::Other))
        };
        let body = self.body();
        for &(hole_expr, hole_expect) in holes {
            let hole_expect = match hole_expect {
                QuoteHoleExpect::BlockTopLevel => match chosen_kind {
                    CodeKind::Item => QuoteHoleExpect::Item,
                    CodeKind::Pat => QuoteHoleExpect::Pat,
                    _ => QuoteHoleExpect::StmtOrExpr,
                },
                other => other,
            };
            match hole_expect {
                QuoteHoleExpect::Spread(expected_spread_kind) => {
                    let expected_spread_ty =
                        code_ty_for_kind(self.db, self.env.scope(), expected_spread_kind)
                            .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other));
                    self.check_expr(hole_expr, expected_spread_ty);
                }
                QuoteHoleExpect::Item => {
                    let expected_item_ty =
                        code_ty_for_kind(self.db, self.env.scope(), CodeKind::Item)
                            .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other));
                    self.check_expr(hole_expr, expected_item_ty);
                }
                QuoteHoleExpect::Arm => {
                    let expected_arm_ty =
                        code_ty_for_kind(self.db, self.env.scope(), CodeKind::Arm)
                            .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other));
                    self.check_expr(hole_expr, expected_arm_ty);
                }
                QuoteHoleExpect::Ident => {
                    self.check_expr(hole_expr, ident_ty(self));
                }
                QuoteHoleExpect::BlockTopLevel => {
                    unreachable!("BlockTopLevel is resolved before matching")
                }
                QuoteHoleExpect::Expr
                | QuoteHoleExpect::StmtOrExpr
                | QuoteHoleExpect::Type
                | QuoteHoleExpect::TypeHead
                | QuoteHoleExpect::Pat
                | QuoteHoleExpect::FieldAccess => {
                    let hole_expected = self.fresh_ty();
                    let prev_type_hole = if matches!(
                        hole_expect,
                        QuoteHoleExpect::Type | QuoteHoleExpect::TypeHead
                    ) {
                        self.direct_type_quote_hole
                            .replace((hole_expr, hole_expect))
                    } else {
                        self.direct_type_quote_hole.take()
                    };
                    let hole_prop = self.check_expr(hole_expr, hole_expected);
                    self.direct_type_quote_hole = prev_type_hole;
                    let hole_ty = self.table.instantiate_to_term(hole_prop.ty);
                    // An unconstrained name splice still infers Ident. A head
                    // with its own constructor kind keeps that type instead.
                    if hole_expect == QuoteHoleExpect::TypeHead
                        && let TyData::TyVar(var) = hole_ty.data(self.db)
                        && matches!(var.sort, TyVarSort::General)
                    {
                        self.unify_ty((hole_expr, hole_prop), hole_ty, ident_ty(self));
                        continue;
                    }
                    if !hole_ty.has_invalid(self.db)
                        && !is_valid_single_splice_ty(self.db, hole_ty, hole_expect)
                    {
                        let expected_ty = match hole_expect {
                            QuoteHoleExpect::TypeHead => Some(TyId::type_ty(self.db)),
                            QuoteHoleExpect::Type => {
                                code_ty_for_kind(self.db, self.env.scope(), CodeKind::Ty)
                            }
                            QuoteHoleExpect::Pat => {
                                code_ty_for_kind(self.db, self.env.scope(), CodeKind::Pat)
                            }
                            QuoteHoleExpect::FieldAccess => {
                                crate::analysis::ty::corelib::resolve_lib_type_path(
                                    self.db,
                                    self.env.scope(),
                                    "core::reflect::Field",
                                )
                            }
                            _ => code_ty_for_kind(self.db, self.env.scope(), CodeKind::Expr),
                        }
                        .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other));
                        self.push_diag(BodyDiag::TypeMismatch {
                            span: hole_expr.span(body).into(),
                            expected: expected_ty,
                            given: hole_ty,
                        });
                    }
                }
            }
        }

        let ty = code_ty_for_kind(self.db, self.env.scope(), chosen_kind)
            .unwrap_or_else(|| TyId::invalid(self.db, InvalidCause::Other));
        ExprProp::new(ty, false)
    }

    fn check_with(
        &mut self,
        expr: ExprId,
        bindings: &[WithBinding<'db>],
        body_expr: ExprId,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        self.env.effect_env_mut().push_frame();
        // The keys this `with` provides, each with its binding's span.
        let mut keyed: Vec<(StoredEffectKey<'db>, DynLazySpan<'db>)> = Vec::new();

        let params = expr.span(self.body()).into_with_expr().params();
        for (idx, binding) in bindings.iter().enumerate() {
            let value_prop = self.check_expr_unknown(binding.value);
            // A provider confers authority over its place for the body; it
            // opens no access.
            self.consume_access(binding.value);
            self.env
                .record_place_use(binding.value, super::env::PlaceUse::Borrow);
            let is_mut = value_prop.is_mut;
            if self.provider_covered(binding.value) {
                self.env.cover_provider(binding.value);
            }

            let provided = ProvidedEffect {
                origin: EffectOrigin::With {
                    value_expr: binding.value,
                    binding: value_prop.binding,
                },
                ty: self.table.fold_ty(self.db, value_prop.ty),
                is_mut,
            };

            match binding.key_path {
                Some(key_path) => {
                    if let Some(key_path) = key_path.to_opt() {
                        let diags = written_path_diags(
                            self.db,
                            key_path,
                            params.clone().param(idx).path(),
                            self.env.scope(),
                            self.env.assumptions(),
                            WrittenPath::EffectKey,
                        );
                        self.diags.extend(diags.into_iter().map(FuncBodyDiag::Ty));
                        let folded_provider_ty = self.table.fold_ty(self.db, provided.ty);
                        let is_root_only_key = match crate::analysis::name_resolution::resolve_path(
                            self.db,
                            key_path,
                            self.env.scope(),
                            self.env.assumptions(),
                            false,
                        ) {
                            Ok(PathRes::Trait(trait_inst)) => {
                                crate::analysis::ty::is_root_only_trait(
                                    self.db,
                                    trait_inst.def(self.db),
                                )
                            }
                            Ok(PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _)) => {
                                crate::analysis::ty::is_restricted_root_provider_ty(self.db, ty)
                            }
                            Err(PathResError {
                                kind: PathResErrorKind::PendingDependency(module),
                                ..
                            }) => {
                                self.defer_path(key_path, module);
                                continue;
                            }
                            _ => false,
                        };
                        if is_root_only_key {
                            self.push_diag(BodyDiag::WithRootOnlyEffect {
                                primary: params.clone().param(idx).path().into(),
                                key: Some(key_path),
                                given: folded_provider_ty,
                            });
                            continue;
                        }
                        match self.validate_keyed_with(
                            key_path,
                            ProvidedEffect {
                                ty: folded_provider_ty,
                                ..provided
                            },
                            binding.value.span(self.body()).into(),
                        ) {
                            Ok((witness, commit)) => {
                                let committed = self.apply_effect_commit_plan(commit);
                                debug_assert!(
                                    committed,
                                    "validated keyed `with` binding commit failed"
                                );
                                if !committed {
                                    let pattern =
                                        build_barrier_pattern_for_with_key(self, key_path).expect(
                                            "validated keyed binding should have a barrier pattern",
                                        );
                                    self.insert_effect_barrier(key_path, pattern);
                                    continue;
                                }
                                let span: DynLazySpan<'db> = binding.value.span(self.body()).into();
                                if let Some((_, first)) =
                                    keyed.iter().find(|(key, _)| *key == witness.key)
                                {
                                    self.push_diag(BodyDiag::DuplicateWithKey {
                                        primary: span,
                                        first: first.clone(),
                                        key: key_path,
                                    });
                                    continue;
                                }
                                keyed.push((witness.key.clone(), span));
                                let (scope, assumptions) =
                                    (self.env.scope(), self.env.assumptions());
                                self.env.effect_env_mut().insert_witness(
                                    self.db,
                                    witness,
                                    scope,
                                    assumptions,
                                );
                            }
                            Err(pattern) => self.insert_effect_barrier(key_path, *pattern),
                        }
                    }
                }
                None => {
                    let folded_provider_ty = self.table.fold_ty(self.db, provided.ty);
                    if crate::analysis::ty::denies_unkeyed_provider(
                        self.db,
                        self.env.scope(),
                        self.env.assumptions(),
                        folded_provider_ty,
                    ) {
                        self.push_diag(BodyDiag::WithRootOnlyEffect {
                            primary: binding.value.span(self.body()).into(),
                            key: None,
                            given: folded_provider_ty,
                        });
                    } else {
                        self.env.effect_env_mut().insert_unkeyed(provided);
                    }
                }
            }
        }

        let result = if result_discarded {
            self.check_expr_with_discarded_result(body_expr, expected)
        } else {
            self.check_expr(body_expr, expected)
        };
        self.env.effect_env_mut().pop_frame();
        result
    }

    fn check_call(&mut self, expr: ExprId, expr_data: &Expr<'db>) -> ExprProp<'db> {
        let Expr::Call(callee, args) = expr_data else {
            unreachable!()
        };
        let callee_prop = self.check_expr_unknown(*callee);
        if callee_prop.ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        // Only a path names the function it calls; any other callee, even one
        // of a function item's type, is a value the call evaluates first.
        let is_path = matches!(
            callee.data(self.db, self.body()),
            Partial::Present(Expr::Path(..))
        );
        let mut callable = if is_path && let Some(existing) = self.env.callable_expr(*callee) {
            existing.clone()
        } else if !callee_prop.ty.base_ty(self.db).is_ty_var(self.db)
            && (!is_path || !callee_prop.ty.is_func(self.db))
        {
            if let Some(closure) = callee_prop.ty.as_closure(self.db)
                && ClosureCallKind::resolved(self.db, closure).is_none()
            {
                // All receiver modes have the same explicit parameters and
                // result. Let the context constrain them before choosing one.
                self.env.record_value_call(expr);
                for (idx, arg) in args.iter().enumerate() {
                    if let Some(param) = closure.params(self.db).get(idx) {
                        self.check_expr(arg.expr, param.erased_ty(self.db));
                    } else {
                        self.check_expr_unknown(arg.expr);
                    }
                }
                let mut site = self.env.call_site();
                if !args.is_empty() {
                    self.env.save_argument_scopes(&mut site);
                }
                self.env.defer_dispatch(&mut site);
                self.env.register_pending_closure_call(expr, site);
                return ExprProp::new(closure.ret_ty(self.db), true);
            }
            return self.check_value_call(expr, *callee, callee_prop, args, false);
        } else {
            match Callable::new(
                self.db,
                callee_prop.ty,
                callee.span(self.body()).into(),
                None,
            ) {
                Ok(callable) => callable,
                Err(diag) => {
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
            }
        };

        let call_span = expr.span(self.body()).into_call_expr();

        if let Some(kind) = self.code_region_intrinsic_kind(callable.callable_def())
            && args.len() == 1
        {
            return self.check_code_region_intrinsic(
                expr,
                &mut callable,
                args,
                kind,
                None,
                Some(*callee),
            );
        }

        callable.check_args(self, expr, args, call_span.clone().args(), None, false);

        // The callee's bounds infer what its rows need, such as the
        // arguments of a function item passed for an `F: Fn(..)`.
        callable.process_constraints(self, expr, call_span.callee().into());
        self.check_callable_effects(expr, &mut callable);
        // A trait-path call `Trait::method(literal, ..)` is typed as the method
        // form is.
        let literal = callable.trait_inst().map(|inst| inst.self_ty(self.db));
        self.finish_literal_call(expr, callable, literal)
    }

    /// Checks a call `f(..)` of a callable value as the call `f.call(..)` of
    /// the callable trait it implements, or `f.call_mut(..)` of an
    /// `FnMut` shape: the callee is the method's receiver.
    pub(super) fn check_value_call(
        &mut self,
        expr: ExprId,
        callee: ExprId,
        callee_prop: ExprProp<'db>,
        args: &[HirCallArg<'db>],
        already_typed: bool,
    ) -> ExprProp<'db> {
        let call_span = expr.span(self.body()).into_call_expr();
        let callee_span: DynLazySpan<'db> = callee.span(self.body()).into();
        let callee_ty = if callee_prop.ty.contains_type_eval(self.db) {
            let normalized = self.normalize_ty(callee_prop.ty);
            if normalized.has_invalid(self.db) {
                if let Some(diag) = emit_invalid_ty_error(self.db, normalized, callee_span) {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
            normalized
        } else {
            callee_prop.ty
        };
        let canonical = Canonicalized::new(self.db, callee_ty);
        let candidate = match select_callable_value_method(
            self.db,
            &canonical,
            self.env.scope(),
            self.env.assumptions(),
        ) {
            Ok(candidate) => candidate,
            Err(MethodSelectionError::AmbiguousTraitMethod(ambiguous)) => {
                self.env.record_value_call(expr);
                return self.defer_method_call(
                    expr,
                    callee_ty,
                    &canonical,
                    ambiguous,
                    args,
                    MethodDeferral::Overload,
                    callee_span,
                );
            }
            Err(MethodSelectionError::ReceiverTypeMustBeKnown) => {
                self.push_diag(BodyDiag::TypeMustBeKnown(callee_span));
                return ExprProp::invalid(self.db);
            }
            Err(MethodSelectionError::PendingDependency(reason)) => {
                self.env.defer_for(reason);
                return ExprProp::invalid(self.db);
            }
            Err(_) => {
                self.push_diag(BodyDiag::NotCallable(callee_span, callee_ty));
                return ExprProp::invalid(self.db);
            }
        };
        let (func_ty, trait_inst) = self.selected_method_ty(
            candidate,
            &canonical,
            callee_ty,
            expr.span(self.body()).into(),
        );
        let mut callable = match Callable::new(self.db, func_ty, callee_span.clone(), trait_inst) {
            Ok(callable) => callable,
            Err(diag) => {
                self.push_diag(diag);
                return ExprProp::invalid(self.db);
            }
        };
        let Some(params) = self.call_params(&callable, call_span.clone().args().into()) else {
            return ExprProp::invalid(self.db);
        };
        let expected = params.len() - 1;
        if args.len() != expected {
            let def_span = callee_ty
                .as_closure(self.db)
                .map_or(callee_span, |closure| {
                    let def = closure.def(self.db);
                    def.expr.span(def.body).into()
                });
            self.push_diag(BodyDiag::CallArgNumMismatch {
                primary: call_span.args().into(),
                def_span,
                given: args.len(),
                expected,
            });
            return ExprProp::invalid(self.db);
        }
        self.env.record_value_call(expr);
        callable.check_args(
            self,
            expr,
            args,
            call_span.clone().args(),
            Some((callee, callee_prop)),
            already_typed,
        );
        callable.process_constraints(self, expr, call_span.callee().into());
        self.check_callable_effects(expr, &mut callable);
        self.finish_call(expr, callable)
    }

    /// Whether a value of type `ty` has a field `name` that holds a callable
    /// value: a function, or a value a call `f(..)` calls.
    fn is_callable_field(&self, ty: TyId<'db>, name: IdentId<'db>) -> bool {
        let Some(field_ty) = RecordLike::from_ty(ty).record_field_ty(self.db, name) else {
            return false;
        };
        if field_ty.has_invalid(self.db) {
            return false;
        }
        field_ty.is_func(self.db)
            || !matches!(
                select_callable_value_method(
                    self.db,
                    &Canonicalized::new(self.db, field_ty),
                    self.env.scope(),
                    self.env.assumptions(),
                ),
                Err(MethodSelectionError::NotFound | MethodSelectionError::ReceiverTypeMustBeKnown)
            )
    }

    /// The function type of the method `candidate` selects for a receiver of
    /// type `receiver_ty`, and the instance of its trait, if any. A
    /// candidate that needs confirmation obliges the call at `span` to prove
    /// its trait bound.
    fn selected_method_ty(
        &mut self,
        candidate: MethodCandidate<'db>,
        canonical: &Canonicalized<'db, TyId<'db>>,
        receiver_ty: TyId<'db>,
        span: DynLazySpan<'db>,
    ) -> (TyId<'db>, Option<TraitInstId<'db>>) {
        let method_name = candidate.name(self.db);
        match candidate {
            MethodCandidate::InherentMethod(cand) => (
                self.extract_inherent_method_to_term(cand, receiver_ty),
                None,
            ),
            MethodCandidate::TraitMethod(cand) => {
                let inst = canonical.extract_solution(&mut self.table, cand.inst);
                let inst = self.specialize_same_trait_method_inst(method_name, inst);
                let func_ty = self.instantiate_trait_method_to_term(cand.method, receiver_ty, inst);
                (func_ty, Some(inst))
            }
            MethodCandidate::NeedsConfirmation(cand) => {
                let inst = canonical.extract_solution(&mut self.table, cand.inst);
                let inst = self.specialize_same_trait_method_inst(method_name, inst);
                self.env.register_trait_obligation(TraitObligation {
                    goal: inst,
                    origin: TraitObligationOrigin::GenericConfirmation,
                    span,
                });
                let func_ty = self.instantiate_trait_method_to_term(cand.method, receiver_ty, inst);
                (func_ty, Some(inst))
            }
        }
    }

    /// The candidates of a call whose method is one of several trait methods.
    fn pending_method_candidates(
        &mut self,
        ambiguous: AmbiguousTraitMethods<'db>,
        canonical: &Canonicalized<'db, TyId<'db>>,
        method_name: IdentId<'db>,
    ) -> Vec<PendingMethodCandidate<'db>> {
        ambiguous
            .candidates
            .into_iter()
            .map(|candidate| {
                let (inst, refinements) =
                    canonical.defer_solution(&mut self.table, candidate.cand.inst);
                let inst = self.specialize_same_trait_method_inst(method_name, inst);
                PendingMethodCandidate {
                    refinements,
                    inst,
                    method: candidate.cand.method,
                    needs_confirmation: candidate.needs_confirmation,
                    pending: candidate.pending,
                    literal_self: false,
                }
            })
            .collect()
    }

    /// How a method looks up on one of the two types an open string literal
    /// can take: see `string_receiver_choice`.
    fn string_side(&mut self, ty: Option<TyId<'db>>, method_name: IdentId<'db>) -> StringSide<'db> {
        let db = self.db;
        let snapshot = self.snapshot_state();
        let ty = ty.unwrap_or_else(|| self.fresh_inline_string_ty());
        let canonical = Canonicalized::new(db, ty);
        let selected = select_method_candidate(
            db,
            &canonical,
            method_name,
            self.env.scope(),
            self.env.assumptions(),
            None,
        );
        // A trait the type reaches only through a bound it does not satisfy,
        // as every `ByteSource` type reaches `ByteInput::len`, is not one the
        // type has.
        let unproven: Vec<(&TraitMethodCand<'db>, bool)> = match &selected {
            Ok(MethodCandidate::TraitMethod(cand)) => vec![(cand, false)],
            Ok(MethodCandidate::NeedsConfirmation(cand)) => vec![(cand, true)],
            Err(MethodSelectionError::AmbiguousTraitMethod(ambiguous)) => ambiguous
                .candidates
                .iter()
                .map(|candidate| (&candidate.cand, candidate.needs_confirmation))
                .collect(),
            _ => Vec::new(),
        };
        let solve_cx =
            TraitSolveCx::new(db, self.env.scope()).with_assumptions(self.env.assumptions());
        let mut unsat = Vec::new();
        for (cand, needs_confirmation) in unproven {
            if needs_confirmation {
                let inst = canonical.preview_solution(&mut self.table, cand.inst);
                if matches!(
                    is_goal_satisfiable(db, solve_cx, inst),
                    GoalSatisfiability::UnSat(_)
                ) {
                    unsat.push(cand.method);
                }
            }
        }
        self.rollback_state(snapshot);
        let trait_of = |cand: &TraitMethodCand<'db>| cand.method.containing_trait(db);
        match selected {
            Ok(MethodCandidate::InherentMethod(_)) => StringSide::Inherent,
            Ok(MethodCandidate::TraitMethod(cand) | MethodCandidate::NeedsConfirmation(cand)) => {
                if unsat.contains(&cand.method) {
                    return StringSide::Missing;
                }
                trait_of(&cand).map_or(StringSide::Unusable, |def| StringSide::Traits(vec![def]))
            }
            Err(MethodSelectionError::AmbiguousTraitMethod(ambiguous)) => {
                let mut traits = Vec::new();
                let mut unusable = false;
                for candidate in &ambiguous.candidates {
                    if unsat.contains(&candidate.cand.method) {
                        continue;
                    }
                    match trait_of(&candidate.cand) {
                        Some(def) if !traits.contains(&def) => traits.push(def),
                        Some(_) => {}
                        None => unusable = true,
                    }
                }
                match (traits.is_empty(), unusable) {
                    (false, _) => StringSide::Traits(traits),
                    (true, true) => StringSide::Unusable,
                    (true, false) => StringSide::Missing,
                }
            }
            // A method the call site cannot see is missing on that side: it is not
            // one the call could run.
            Err(
                MethodSelectionError::NotFound
                | MethodSelectionError::InvisibleInherentMethod(_)
                | MethodSelectionError::InvisibleTraitMethod(_),
            ) => StringSide::Missing,
            Err(MethodSelectionError::PendingDependency(reason)) => {
                self.env.defer_for(reason);
                StringSide::Unusable
            }
            Err(_) => StringSide::Unusable,
        }
    }

    /// An inline `String` of an open length.
    fn fresh_inline_string_ty(&mut self) -> TyId<'db> {
        let string = TyId::new(self.db, TyData::TyBase(TyBase::Prim(PrimTy::String)));
        self.table.instantiate_to_term(string)
    }

    /// The root variable of `ty`, if it is an open string literal, and the type
    /// it takes when nothing else decides it.
    pub(super) fn open_literal_sort(&mut self, ty: TyId<'db>) -> Option<OpenLiteral<'db>> {
        let var = ty.fold_with(self.db, &mut self.table);
        let TyData::TyVar(data) = var.data(self.db) else {
            return None;
        };
        let TyVarSort::String { min_len, fallback } = data.sort else {
            return None;
        };
        let default = string_literal_default_ty(self.db, self.env.scope(), min_len, fallback);
        Some(OpenLiteral {
            var,
            min_len,
            default,
        })
    }

    pub(super) fn dyn_string_ty(&self) -> Option<TyId<'db>> {
        resolve_lib_type_path(self.db, self.env.scope(), "core::abi::DynString")
    }

    /// The type of `side`: an inline `String` of an open length, or a
    /// `DynString`.
    pub(super) fn literal_side_ty(&mut self, side: LiteralSide) -> TyId<'db> {
        match side {
            LiteralSide::Inline => self.fresh_inline_string_ty(),
            LiteralSide::Dyn => self
                .dyn_string_ty()
                .expect("a literal receiver is classified only with `DynString` in scope"),
        }
    }

    /// Which of the two string types a method looked up on `ty` can be found
    /// on, if `ty` is an open string literal: the inline `String` (only for a
    /// literal that is inline by default) and `DynString`. Selection on the
    /// inline type uses an open length and only classifies: it never builds
    /// the callee.
    pub(super) fn string_receiver_choice(
        &mut self,
        ty: TyId<'db>,
        method_name: IdentId<'db>,
    ) -> StringReceiver<'db> {
        // The sort of the root variable, not the one the type was made with: a
        // literal unified with a longer one takes its length.
        let Some(OpenLiteral {
            min_len, default, ..
        }) = self.open_literal_sort(ty)
        else {
            return StringReceiver::NotLiteral;
        };
        let Some(dyn_ty) = self.dyn_string_ty() else {
            return StringReceiver::NotLiteral;
        };
        // A literal of more than 31 bytes cannot be an inline `String`; one that
        // begins with a zero byte can, if the context asks for it.
        let inline_side = if min_len > MAX_INLINE_STRING_BYTES {
            StringSide::Missing
        } else {
            self.string_side(None, method_name)
        };
        let dyn_side = self.string_side(Some(dyn_ty), method_name);
        match (inline_side, dyn_side) {
            (StringSide::Missing, StringSide::Missing) => StringReceiver::Neither(default),
            (StringSide::Missing, StringSide::Inherent | StringSide::Unusable) => {
                StringReceiver::InherentOnly(LiteralSide::Dyn)
            }
            (StringSide::Inherent | StringSide::Unusable, StringSide::Missing) => {
                StringReceiver::InherentOnly(LiteralSide::Inline)
            }
            (StringSide::Missing, StringSide::Traits(traits)) => StringReceiver::Traits(
                traits
                    .into_iter()
                    .map(|def| LiteralTrait {
                        def,
                        inline: false,
                        dyn_: true,
                    })
                    .collect(),
            ),
            (StringSide::Traits(traits), StringSide::Missing) => StringReceiver::Traits(
                traits
                    .into_iter()
                    .map(|def| LiteralTrait {
                        def,
                        inline: true,
                        dyn_: false,
                    })
                    .collect(),
            ),
            (StringSide::Traits(inline), StringSide::Traits(dyn_)) => {
                let mut all = inline.clone();
                for def in &dyn_ {
                    if !all.contains(def) {
                        all.push(*def);
                    }
                }
                StringReceiver::Traits(
                    all.into_iter()
                        .map(|def| LiteralTrait {
                            def,
                            inline: inline.contains(&def),
                            dyn_: dyn_.contains(&def),
                        })
                        .collect(),
                )
            }
            // Both have it, and at least one as an inherent method. Core has no
            // method both types have inherently; a user trait can give one type
            // a method the other has inherently.
            _ => StringReceiver::Shared,
        }
    }

    /// `inst` with `new_self` for its `Self`.
    fn trait_inst_with_self(
        &mut self,
        inst: TraitInstId<'db>,
        new_self: TyId<'db>,
    ) -> TraitInstId<'db> {
        struct ReplaceSelf<'db> {
            from: TyId<'db>,
            to: TyId<'db>,
        }

        impl<'db> TyFolder<'db> for ReplaceSelf<'db> {
            fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
                if ty == self.from {
                    return self.to;
                }
                ty.super_fold_with(db, self)
            }
        }

        let db = self.db;
        let mut folder = ReplaceSelf {
            from: inst.self_ty(db),
            to: new_self,
        };
        let args = inst
            .args(db)
            .iter()
            .map(|&ty| ty.fold_with(db, &mut folder))
            .collect::<Vec<_>>();
        let assoc_type_bindings: IndexMap<_, _> = inst
            .assoc_type_bindings(db)
            .iter()
            .map(|(name, ty)| (*name, ty.fold_with(db, &mut folder)))
            .collect();
        TraitInstId::new(db, inst.def(db), args, assoc_type_bindings, inst.mode(db))
    }

    /// The instance of `def` that `Trait::method(receiver, ..)` has: `receiver`
    /// for `Self` and an open type for each other parameter.
    pub(super) fn trait_inst_for_receiver(
        &mut self,
        def: Trait<'db>,
        receiver_ty: TyId<'db>,
    ) -> TraitInstId<'db> {
        let args = self
            .table
            .instantiate_with_fresh_vars(def.params(self.db).to_vec());
        let inst = TraitInstId::new_simple(self.db, def, args);
        self.trait_inst_with_self(inst, receiver_ty)
    }

    /// The type of a call on an open literal when it is the same whichever
    /// string type the literal takes, and known without inference variables:
    /// `"ab".s()` with `type Out = u8` in both implementations. `None` if it
    /// depends on the literal's type, which then decides it.
    fn literal_result_known_either_way(
        &mut self,
        callable: &Callable<'db>,
        receiver_ty: TyId<'db>,
    ) -> Option<TyId<'db>> {
        let db = self.db;
        let ret = self.normalize_ty(callable.ret_ty(db));
        let literal = self.open_literal_sort(receiver_ty)?.var;
        let literal_keys = inference_keys(db, &literal);
        if !super::depends_on_type_inference(db, ret)
            || !inference_keys(db, &ret)
                .iter()
                .any(|key| literal_keys.contains(key))
        {
            return None;
        }
        let mut results = Vec::with_capacity(2);
        for side in [LiteralSide::Inline, LiteralSide::Dyn] {
            let snapshot = self.snapshot_state();
            let side_ty = self.literal_side_ty(side);
            let result = self
                .table
                .unify(literal, side_ty)
                .ok()
                .map(|()| self.normalize_ty(callable.ret_ty(db)));
            self.rollback_state(snapshot);
            results.push(result.filter(|ty| !ty.has_var(db))?);
        }
        (results[0] == results[1]).then_some(results[0])
    }

    /// The type a pattern is checked against, given the type `ty` of its scrutinee
    /// `scrutinee`: invalid, after a report, if `ty` waits on an open string
    /// literal and a pattern in `pats` destructures it.
    pub(super) fn scrutinee_pat_ty(
        &mut self,
        scrutinee: ExprId,
        ty: TyId<'db>,
        pats: &[PatId],
    ) -> TyId<'db> {
        if pats.iter().any(|&pat| self.pat_destructures(pat))
            && self.refuse_waiting_literal(ty, scrutinee.span(self.body()).into())
        {
            return TyId::invalid(self.db, InvalidCause::Other);
        }
        ty
    }

    /// Whether `pat` takes its scrutinee apart: a literal, a tuple, a variant or
    /// a record, as opposed to a binding or `_`.
    fn pat_destructures(&self, pat: PatId) -> bool {
        match pat.data(self.db, self.body()) {
            Partial::Present(
                Pat::Lit(..) | Pat::Tuple(..) | Pat::PathTuple(..) | Pat::Record(..),
            ) => true,
            Partial::Present(Pat::Or(lhs, rhs)) => {
                self.pat_destructures(*lhs) || self.pat_destructures(*rhs)
            }
            _ => false,
        }
    }

    /// The open string literal that the projection type `ty` waits on: `ty`
    /// is a trait's associated type of it, which nothing can be said of until
    /// the literal's type is decided.
    fn waiting_literal(&mut self, ty: TyId<'db>) -> Option<TyId<'db>> {
        let db = self.db;
        let ty = self.normalize_ty(ty);
        let TyData::AssocTy(assoc) = ty.data(db) else {
            return None;
        };
        self.open_literal_sort(assoc.trait_.self_ty(db))
            .map(|literal| literal.var)
    }

    /// Reports at `at` that the type of the string literal `ty` waits on is
    /// needed, if it does. Returns whether it did.
    pub(super) fn refuse_waiting_literal(&mut self, ty: TyId<'db>, at: DynLazySpan<'db>) -> bool {
        let Some(literal) = self.waiting_literal(ty) else {
            return false;
        };
        self.refuse_string_literal_type(literal, at);
        true
    }

    /// Reports at `at` that the type of the open literal `literal` is needed.
    fn refuse_string_literal_type(&mut self, literal: TyId<'db>, at: DynLazySpan<'db>) {
        let literal = self
            .open_literal_sort(literal)
            .and_then(|literal| self.string_literal_span(literal.var));
        self.push_diag(BodyDiag::StringLiteralTypeNeeded {
            primary: at,
            literal,
        });
    }

    /// Where the literal whose root variable is `var` is written.
    fn string_literal_span(&mut self, var: TyId<'db>) -> Option<DynLazySpan<'db>> {
        (0..self.string_literal_spans.len()).find_map(|i| {
            let (ty, span) = self.string_literal_spans[i].clone();
            (ty.fold_with(self.db, &mut self.table) == var).then_some(span)
        })
    }

    /// Reports at `at` that the type `ty` must be known; if `ty` is the result of
    /// a deferred call on an open literal, as that literal's type is needed.
    fn report_type_must_be_known(&mut self, ty: TyId<'db>, at: DynLazySpan<'db>) {
        let ty = ty.fold_with(self.db, &mut self.table);
        let call = (0..self.deferred_literal_calls.len()).find(|&i| {
            let result = self.deferred_literal_calls[i].result;
            result.fold_with(self.db, &mut self.table) == ty
        });
        let diag = match call {
            Some(i) => BodyDiag::StringLiteralTypeNeeded {
                primary: at,
                literal: self.deferred_literal_calls[i].literal.clone(),
            },
            None => BodyDiag::TypeMustBeKnown(at),
        };
        self.push_diag(diag);
    }

    /// Where the literal a deferred call waits on is written, for the call
    /// `expr` or one of its arguments.
    pub(super) fn deferred_literal_label(&self, expr: ExprId) -> Option<DynLazySpan<'db>> {
        self.deferred_literal_calls
            .iter()
            .find(|call| call.call == expr || call.args.contains(&expr))
            .and_then(|call| call.literal.clone())
    }

    /// Defers a call whose method is one of several trait methods, which
    /// argument and result types choose once the body is checked, unless the
    /// arguments already leave one. `span` is the method's name, or a value
    /// call's callee.
    #[allow(clippy::too_many_arguments)]
    fn defer_method_call(
        &mut self,
        expr: ExprId,
        receiver_ty: TyId<'db>,
        canonical: &Canonicalized<'db, TyId<'db>>,
        ambiguous: AmbiguousTraitMethods<'db>,
        args: &[HirCallArg<'db>],
        deferral: MethodDeferral,
        span: DynLazySpan<'db>,
    ) -> ExprProp<'db> {
        let method_name = ambiguous.candidates[0]
            .cand
            .method
            .name(self.db)
            .to_opt()
            .expect("trait methods have names");
        let candidates = self.pending_method_candidates(ambiguous, canonical, method_name);
        self.defer_pending_method(
            expr,
            receiver_ty,
            method_name,
            candidates,
            args,
            span,
            deferral,
        )
        .expect("a call without a candidate is deferred")
    }

    /// Defers a call to the best of `candidates`: see `defer_method_call`.
    /// A literal with no fitting candidate is checked on its default type.
    #[allow(clippy::too_many_arguments)]
    fn defer_pending_method(
        &mut self,
        expr: ExprId,
        receiver_ty: TyId<'db>,
        method_name: IdentId<'db>,
        candidates: Vec<PendingMethodCandidate<'db>>,
        args: &[HirCallArg<'db>],
        span: DynLazySpan<'db>,
        deferral: MethodDeferral,
    ) -> Option<ExprProp<'db>> {
        let typed = if matches!(
            self.deferred_results.get(&expr),
            Some(DeferredResult::AwaitingConfirmation(_))
        ) {
            self.env
                .typed_expr(expr)
                .expect("a projection awaiting confirmation is typed")
        } else {
            ExprProp::new(self.fresh_ty(), true)
        };
        self.env.type_expr(expr, typed.clone());
        if let Some(literal) = self.open_literal_sort(receiver_ty) {
            let literal = self.string_literal_span(literal.var);
            self.deferred_literal_calls.push(DeferredLiteralCall {
                call: expr,
                args: args.iter().map(|arg| arg.expr).collect(),
                result: typed.ty,
                literal,
            });
        }
        // Before visibility settles, only the independently typed arguments
        // can constrain the probe. The selected signature supplies the rest.
        if deferral != MethodDeferral::ClosureReceiver {
            for arg in args {
                if self.env.typed_expr(arg.expr).is_none() {
                    self.check_expr_unknown(arg.expr);
                }
            }
        }
        let mut pending = super::env::PendingMethod {
            expr,
            recv_ty: receiver_ty,
            method_name,
            candidates,
            span,
            site: self.env.call_site(),
        };
        // Inference only narrows the candidates, unless one is rejected on a
        // projection that waits on it, and the call's type is not yet
        // constrained, so a single fitting candidate is the one the deferred
        // call would resolve to. Resolving it now types the call for an
        // operator applied to it: `!s.eq(t)`.
        if let Some(parts) = super::pending_call_parts(self.db, self.body(), &self.env, expr) {
            let recv_ty = receiver_ty.fold_with(self.db, &mut self.table);
            let (viable, undecided) =
                self.viable_pending_candidates(&pending, recv_ty, typed.ty, parts, false);
            if deferral != MethodDeferral::ClosureReceiver
                && !undecided
                && let [candidate] = viable[..]
            {
                self.resolve_pending_method(&pending, candidate, recv_ty, typed.ty, parts);
                return self.env.typed_expr(expr);
            }
            if deferral == MethodDeferral::Literal && !undecided && viable.is_empty() {
                return None;
            }
            // For the same reason, a type all fitting candidates return is
            // the call's: `!s.eq("serve")` is a `bool` whichever impl the
            // literal picks.
            if !undecided
                && let Some(ret_tys) = viable
                    .iter()
                    .map(|&candidate| {
                        self.method_viability(&pending, recv_ty, typed.ty, parts, candidate)
                            .ret_ty
                    })
                    .collect::<Option<Vec<_>>>()
                && let [ret_ty, rest @ ..] = &ret_tys[..]
                && rest.iter().all(|ty| ty == ret_ty)
            {
                self.equate_ty(typed.ty, *ret_ty, pending.span.clone());
            }
        }
        if !self.deferred_results.contains_key(&expr) {
            let result = self.preview_projection(expr, receiver_ty, typed.ty).map_or(
                DeferredResult::AwaitingSelection,
                DeferredResult::AwaitingConfirmation,
            );
            self.deferred_results.insert(expr, result);
        }
        if !args.is_empty() {
            self.env.save_argument_scopes(&mut pending.site);
        }
        if deferral == MethodDeferral::ClosureReceiver {
            // Even a unique signature match may be hidden after inference.
            // Retry lookup at the original site, retaining the common result.
            let mut site = pending.site;
            self.env.defer_dispatch(&mut site);
            self.env.register_pending_closure_call(expr, site);
        } else {
            if self.env.continues_dispatch() {
                self.env.defer_dispatch(&mut pending.site);
            }
            self.env.register_pending_method(pending);
        }
        self.env.typed_expr(expr)
    }

    /// Only the result may guide consumers. Checking even one argument here
    /// could raise a producer's effect before the method has been selected.
    fn preview_projection(
        &mut self,
        expr: ExprId,
        receiver: TyId<'db>,
        result: TyId<'db>,
    ) -> Option<Box<Callable<'db>>> {
        let &(method, owner) = self.projection_methods.get(&expr)?;
        let inst = self.trait_inst_for_receiver(owner, receiver);
        let ty = self.instantiate_trait_method_to_term(method, receiver, inst);
        let signature =
            Callable::new(self.db, ty, expr.span(self.body()).into(), Some(inst)).ok()?;
        let ret = self.normalize_ty(signature.ret_ty(self.db));
        self.table.unify(result, ret).ok()?;
        let prop = self.call_result(&signature, ret);
        self.retype_expr_or_pat(Typeable::Expr(expr, prop), result);
        Some(Box::new(signature))
    }

    /// A callee's return type with the call's generic arguments filled in can
    /// hold a const that fails to evaluate only now, such as `S<{N - 5}>` at
    /// `N = 2`. The failure leaves an invalid type, which matches any type and
    /// so would let the call pass checking. Report it instead.
    fn report_instantiated_const_fault(
        &mut self,
        callable: &Callable<'db>,
        ret_ty: TyId<'db>,
        expr: ExprId,
    ) {
        // A failure already in the declared return type is reported with the
        // callee's signature.
        let declared = callable
            .callable_def()
            .ret_ty(self.db)
            .instantiate_identity();
        if declared.has_invalid(self.db) {
            return;
        }
        let call: DynLazySpan<'db> = expr.span(self.body()).into();
        if let Some(cause) = first_invalid_ty_cause(self.db, ret_ty)
            && cause.const_eval_fault().is_some()
            && let Some(fault) = diag_from_invalid_cause(call.clone(), &cause)
        {
            self.push_diag(BodyDiag::CallReturnTypeConstFault {
                call,
                fault: Box::new(fault),
            });
        }
    }

    pub(super) fn report_instantiated_param_const_fault(
        &mut self,
        param_ty: TyId<'db>,
        ret_ty: TyId<'db>,
        arg_span: DynLazySpan<'db>,
    ) {
        if let Some(cause) = first_invalid_ty_cause(self.db, param_ty)
            && cause.const_eval_fault().is_some()
            && first_invalid_ty_cause(self.db, ret_ty).as_ref() != Some(&cause)
            && let Some(fault) = diag_from_invalid_cause(arg_span.clone(), &cause)
        {
            self.push_diag(BodyDiag::CallParamTypeConstFault {
                call: arg_span,
                fault: Box::new(fault),
            });
        }
    }

    /// A field's type with the initializer's generic arguments filled in can
    /// hold a const that fails to evaluate only now, such as `[u256; N - 1]`
    /// at `N = 0`. The failure leaves an invalid type, which matches any
    /// value. Report it instead.
    fn report_field_const_fault(&mut self, field_ty: TyId<'db>, field: DynLazySpan<'db>) {
        if let Some(cause) = first_invalid_ty_cause(self.db, field_ty)
            && cause.const_eval_fault().is_some()
            && let Some(fault) = diag_from_invalid_cause(field.clone(), &cause)
        {
            self.push_diag(BodyDiag::FieldTypeConstFault {
                field,
                fault: Box::new(fault),
            });
        }
    }

    fn check_assert(&mut self, expr: ExprId, args: &[HirCallArg<'db>]) -> ExprProp<'db> {
        if !(1..=2).contains(&args.len()) {
            for arg in args {
                self.check_expr_unknown(arg.expr);
            }
            self.push_diag(BodyDiag::AssertArgNumMismatch {
                primary: expr.span(self.body()).into_macro_call_expr().args().into(),
                given: args.len(),
            });
            return ExprProp::invalid(self.db);
        }

        self.check_expr(args[0].expr, TyId::bool(self.db));
        if let Some(message_arg) = args.get(1) {
            let message = message_arg.expr;
            let Partial::Present(Expr::Lit(LitKind::String(string_id))) =
                message.data(self.db, self.body())
            else {
                self.check_expr_unknown(message);
                self.push_diag(BodyDiag::AssertMessageMustBeStringLiteral {
                    primary: message.span(self.body()).into(),
                });
                return ExprProp::invalid(self.db);
            };

            let expected = self.string_literal_byte_array_ty(string_id.len_bytes(self.db));
            self.check_expr(message, expected);
        }
        ExprProp::new(TyId::unit(self.db), true)
    }

    fn check_code_region_intrinsic(
        &mut self,
        expr: ExprId,
        callable: &mut Callable<'db>,
        args: &[crate::hir_def::CallArg<'db>],
        kind: CodeRegionIntrinsicKind,
        receiver: Option<(ExprId, ExprProp<'db>)>,
        direct_callee: Option<ExprId>,
    ) -> ExprProp<'db> {
        let arg_expr = args[0].expr;
        callable.check_args(
            self,
            expr,
            args,
            expr.span(self.body()).into_call_expr().args(),
            receiver,
            false,
        );
        if let Some(callee) = direct_callee {
            self.env
                .type_expr(callee, ExprProp::new(callable.ty(self.db), true));
        }
        self.env
            .register_code_region_intrinsic(expr, callable.clone(), arg_expr, kind);
        ExprProp::new(TyId::u256(self.db), true)
    }

    pub(super) fn check_callable_effects(&mut self, expr: ExprId, callable: &mut Callable<'db>) {
        let waiting = self.rows_awaiting_inference(callable);
        if !waiting.is_empty() || !self.resolve_call_effects(expr, callable, false) {
            let site = self.pending_effect_site(&waiting);
            self.env.register_pending_effects(PendingEffects {
                target: PendingEffectsTarget::Call(expr),
                site,
            });
        }
    }

    pub(super) fn pending_effect_site(
        &mut self,
        waiting: &[RowKey<'db>],
    ) -> super::env::CallSite<'db> {
        let mut site = self.env.call_site();
        // A forwarding implementation can hide the closure inside a
        // receiver or a trait argument. Inspect the whole row obligation.
        let open = |ty: &TyId<'db>| ty.flags(self.db).contains(TyFlags::HAS_OPEN_CLOSURE);
        if self.env.continues_dispatch()
            || waiting.iter().any(|row| {
                row.inst.args(self.db).iter().any(open)
                    || row
                        .inst
                        .assoc_ty_bindings(self.db)
                        .iter()
                        .any(|(_, ty)| open(ty))
            })
        {
            self.env.defer_dispatch(&mut site);
        }
        site
    }

    fn resolve_call_effects(
        &mut self,
        expr: ExprId,
        callable: &mut Callable<'db>,
        force: bool,
    ) -> bool {
        let call_span: DynLazySpan<'db> = expr.span(self.body()).into();
        let Some(args) = self.resolve_callable_effects(
            call_span,
            callable,
            PendingEffectsTarget::Call(expr),
            force,
        ) else {
            return false;
        };
        for arg in args {
            self.env.push_call_effect_arg(expr, arg);
        }
        true
    }

    /// The rows of `callable`'s callee that stay abstract only because
    /// inference hasn't finished with their instances, so whether their
    /// implementations give them effects isn't known yet.
    pub(super) fn rows_awaiting_inference(&mut self, callable: &Callable<'db>) -> Vec<RowKey<'db>> {
        let CallableDef::Func(func) = callable.callable_def else {
            return Vec::new();
        };
        if !func.has_effects(self.db) {
            return Vec::new();
        }
        let unbound_provider_vars: Vec<_> = place_effect_provider_param_index_map(self.db, func)
            .iter()
            .flatten()
            .filter_map(|&idx| {
                let ty = callable
                    .generic_args()
                    .get(idx)
                    .copied()?
                    .fold_with(self.db, &mut self.table);
                matches!(ty.data(self.db), TyData::TyVar(_)).then_some(ty)
            })
            .collect();
        let provider_keys = inference_keys(self.db, &unbound_provider_vars);
        let rows = self.callee_rows(callable, func);
        rows.abstract_rows
            .iter()
            .map(|&(_, row)| row)
            .chain(
                rows.components
                    .iter()
                    .filter_map(|component| component.requirement.key.key_row()),
            )
            .filter(|row| {
                inference_keys(self.db, &row.inst)
                    .iter()
                    .any(|key| !provider_keys.contains(key))
            })
            .collect()
    }

    /// Resolves the effects `pending` waits for, at its call site. If its rows
    /// still wait, registers it again and returns false, unless `force`, which
    /// binds each open literal in them to its fallback type: their effects
    /// depend on that type, so it can't change afterwards.
    pub(super) fn resolve_pending_effects(
        &mut self,
        mut pending: PendingEffects<'db>,
        force: bool,
    ) -> bool {
        let callables: Vec<_> = match pending.target {
            PendingEffectsTarget::Call(expr) => {
                self.env.callable_expr(expr).into_iter().cloned().collect()
            }
            PendingEffectsTarget::Loop(stmt) => self
                .env
                .for_loop_plan(stmt)
                .into_iter()
                .flat_map(|plan| &plan.calls)
                .map(|call| call.callable.clone())
                .collect(),
        };
        let waiting: Vec<_> = callables
            .iter()
            .flat_map(|callable| self.rows_awaiting_inference(callable))
            .collect();
        if !force && !waiting.is_empty() {
            self.env.register_pending_effects(pending);
            return false;
        }
        let scope = self.env.scope();
        for &arg in waiting.iter().flat_map(|row| row.inst.args(self.db)) {
            let settled = arg.fold_with(
                self.db,
                &mut Prober::new(&mut self.table, scope, &self.env.finalized_closures),
            );
            self.table.unify(arg, settled).ok();
        }
        let context = self.env.enter_call_site(&mut pending.site);
        let mut resolved = true;
        match pending.target {
            PendingEffectsTarget::Call(expr) => {
                for mut callable in callables {
                    if self.resolve_call_effects(expr, &mut callable, force) {
                        self.env
                            .set_call_effect_providers(expr, callable.effect_providers());
                    } else {
                        resolved = false;
                        break;
                    }
                }
            }
            PendingEffectsTarget::Loop(stmt) => {
                if let Some(plan) = self.env.for_loop_plan(stmt) {
                    let span: DynLazySpan<'db> = plan.base.span(self.body()).into();
                    let mut loop_calls = Vec::with_capacity(callables.len());
                    for mut callable in callables {
                        let Some(effect_args) = self.resolve_callable_effects(
                            span.clone(),
                            &mut callable,
                            PendingEffectsTarget::Loop(stmt),
                            force,
                        ) else {
                            resolved = false;
                            break;
                        };
                        loop_calls.push(ForLoopCall {
                            callable,
                            effect_args,
                        });
                    }
                    if resolved {
                        for (step, loop_call) in loop_calls.into_iter().enumerate() {
                            self.env.set_for_loop_call(stmt, step, loop_call);
                        }
                    }
                }
            }
        }
        self.env.leave_call_site(context);
        if !resolved {
            self.env.register_pending_effects(pending);
            return false;
        }
        self.complete_dispatch(pending.site);
        true
    }

    /// Resolves the effects `callable` requires where it is called. A missing
    /// effect of a `mut?` call at `ref`, `call`, is reported once the call's
    /// mode is final. Returns `None` when a trait-keyed effect provider
    /// unifies to a type with remaining inference variables needed by row
    /// expansion and `force` is false.
    pub(super) fn resolve_callable_effects(
        &mut self,
        call_span: DynLazySpan<'db>,
        callable: &mut Callable<'db>,
        target: PendingEffectsTarget,
        force: bool,
    ) -> Option<Vec<super::ResolvedEffectArg<'db>>> {
        let CallableDef::Func(func) = callable.callable_def else {
            return Some(Vec::new());
        };

        if !func.has_effects(self.db) {
            return Some(Vec::new());
        }

        let call = match target {
            PendingEffectsTarget::Call(expr) => Some(expr),
            PendingEffectsTarget::Loop(_) => None,
        };
        let mut resolved_args: Vec<super::ResolvedEffectArg<'db>> = Vec::new();
        let mut specialized_providers: FxHashMap<u32, EffectProviderSpecialization<'db>> =
            FxHashMap::default();

        let callee_provider_arg_idx_by_effect =
            place_effect_provider_param_index_map(self.db, func);
        let callee_site = EffectParamSite::Func(func, callable.mode());
        let callee_effect_env = crate::core::semantic::EffectEnvView::new(callee_site);

        let declared_reqs =
            effect_requirement_decls_for_callable(self.db, callable.callable_def, callable.mode());
        let in_drop = self.env.in_drop();
        let diag_start = self.diags.len();
        use crate::analysis::ty::{diagnostics::MissingEffectSite, effects::EffectRequirementKey};
        let db = self.db;
        let site = match self.env.owner() {
            BodyOwner::Const(_) => MissingEffectSite::Const,
            BodyOwner::ModGenerate { .. } => MissingEffectSite::ModGenerate,
            BodyOwner::AnonConstBody { .. } => MissingEffectSite::AnonConst,
            _ if in_drop => MissingEffectSite::Drop,
            _ => MissingEffectSite::Function,
        };
        let missing_start = self.missing_effects.len();
        let mut failed_provider_vars: Vec<TyId<'db>> = Vec::new();
        let mut requested = 0;
        let mut resolve_one =
            |this: &mut Self,
             callable: &mut Callable<'db>,
             path: Option<&RowPath>,
             req: &EffectRequirementDecl<'db>,
             failed_provider_vars: &mut Vec<TyId<'db>>| {
                let key_ty = req.key_ty;
                let mode = if req.required_mut {
                    ModeMarker::Mut
                } else {
                    ModeMarker::None
                };
                let missing = || BodyDiag::MissingEffect {
                    primary: call_span.clone(),
                    func,
                    key: key_ty,
                    mode,
                    site,
                    compile_time_only: match &req.key {
                        EffectRequirementKey::Type(key) => {
                            key.carrier.is_core_compile_time_root(db)
                        }
                        EffectRequirementKey::Trait(key) => {
                            crate::analysis::ty::corelib::resolve_core_trait(
                                db,
                                func.scope(),
                                &["reflect", "Reflect"],
                            ) == Some(key.def)
                        }
                    },
                };
                // A `mut?` call at `ref` may be raised, so its missing effect is
                // reported once its mode is final.
                let defer = call
                    .filter(|_| callable.mode() == Some(BorrowKind::Ref) && path.is_none())
                    .map(|call| (call, req.binding_idx));
                let provider_arg_idx_for_param = path
                    .is_none()
                    .then(|| callee_provider_arg_idx_by_effect.get(req.binding_idx as usize))
                    .flatten()
                    .copied()
                    .flatten();
                let provider_var = provider_arg_idx_for_param
                    .and_then(|idx| callable.generic_args().get(idx).copied());
                let Some(query) = build_effect_query_for_call(this, callable, req) else {
                    if let Some(provider_var) = provider_var {
                        failed_provider_vars.push(provider_var);
                    }
                    return;
                };
                requested += 1;

                let mut resolution = this.resolve_effect_query(query.clone());
                if matches!(resolution, EffectResolution::Missing)
                    && this.provide_closure_effect(req, &query)
                {
                    resolution = this.resolve_effect_query(query.clone());
                }
                match resolution {
                    EffectResolution::Chosen(evidence) => {
                        let EffectEvidence {
                            provider,
                            target_ty: instantiated_key_ty,
                            commit,
                        } = *evidence;
                        let committed = this.apply_effect_commit_plan(commit);
                        debug_assert!(committed, "chosen effect evidence commit failed");
                        if !committed {
                            if let Some(provider_var) = provider_var {
                                failed_provider_vars.push(provider_var);
                            }
                            this.push_missing_effect(defer, missing());
                            return;
                        }

                        if req.required_mut
                            && !this.require_mut_provider(call_span.clone(), func, key_ty, provider)
                        {
                            if let Some(provider_var) = provider_var {
                                failed_provider_vars.push(provider_var);
                            }
                            return;
                        }
                        // A raise to `mut` requires the provider as this does.
                        if let Some(call) = call
                            && callable.mode() == Some(BorrowKind::Ref)
                            && path.is_none()
                        {
                            this.effect_providers
                                .insert((call, req.binding_idx), provider);
                        }
                        let arg = match provider.origin {
                            EffectOrigin::With { value_expr, .. } => EffectArg::With(value_expr),
                            EffectOrigin::Param(binding) => EffectArg::Binding(binding),
                        };
                        // A type key's provider is the place it names, or a
                        // temporary; a trait key's is the provider as it is.
                        let place = instantiated_key_ty.and_then(|_| this.provider_place(provider));
                        let provider_target_ty =
                            instantiated_key_ty.map(|ty| this.table.fold_ty(this.db, ty));
                        // A trait key's provider is of the callee's provider
                        // parameter for the effect.
                        if instantiated_key_ty.is_none()
                            && let Some(provider_var) = provider_var
                        {
                            let given = this.table.fold_ty(this.db, provider.ty);
                            let existing_provider = this.table.fold_ty(this.db, provider_var);
                            let snapshot = this.table.snapshot();
                            if this.table.unify(provider_var, given).is_err() {
                                this.table.rollback_to(snapshot);
                                failed_provider_vars.push(provider_var);
                                this.push_diag(BodyDiag::EffectProviderMismatch {
                                    primary: call_span.clone(),
                                    func,
                                    key: key_ty,
                                    expected: existing_provider,
                                    given,
                                    provided_span: Some(provider.origin.span(this.db, this.body())),
                                });
                            }
                        }
                        let provider_space = match (&place, arg) {
                            (Some(place), _) => this.concrete_borrow_provider_for_place(place),
                            (None, EffectArg::With(value)) => {
                                this.env.typed_expr(value).and_then(|prop| {
                                    prop.borrow_provider.or_else(|| {
                                        this.concrete_borrow_provider_for_capability_ty(prop.ty)
                                    })
                                })
                            }
                            (None, EffectArg::Binding(binding)) => {
                                this.concrete_borrow_provider_for_binding(binding)
                            }
                        }
                        .or_else(|| this.concrete_borrow_provider_for_capability_ty(provider.ty))
                        // A temporary lies in memory.
                        .or_else(|| {
                            (place.is_none() && instantiated_key_ty.is_some())
                                .then_some(AddressSpace::Memory)
                        });
                        // A declared effect's provider has a slot in every view
                        // of the callee. A component's is given one by each
                        // instance of the call.
                        let target = if let Some(path) = path {
                            EffectArgTarget::Component {
                                path: path.clone(),
                                provider: this.effect_arg_provider(
                                    provider,
                                    place.as_ref(),
                                    provider_target_ty,
                                    provider_space,
                                ),
                            }
                        } else {
                            if let Some(binding) = callee_effect_env
                                .resolved_binding(this.db, req.binding_idx as usize)
                            {
                                let provider_idx = binding.provider.provider_idx;
                                let specialization = this
                                    .effect_arg_provider(
                                        provider,
                                        place.as_ref(),
                                        provider_target_ty,
                                        provider_space,
                                    )
                                    .in_slot(provider_idx, binding.provider.source);
                                if let Some(previous) = specialized_providers
                                    .insert(provider_idx, specialization.clone())
                                {
                                    assert_eq!(
                                        previous, specialization,
                                        "conflicting call-site provider specialization for function effect provider slot {provider_idx} at {key_ty:?}",
                                    );
                                }
                            }
                            EffectArgTarget::Declared(req.binding_idx)
                        };
                        resolved_args.push(super::ResolvedEffectArg {
                            target,
                            key: key_ty,
                            arg,
                            required_mut: req.required_mut,
                            key_kind: if instantiated_key_ty.is_some() {
                                EffectKeyKind::Type
                            } else {
                                EffectKeyKind::Trait
                            },
                            instantiated_key_ty,
                            provider_target_ty,
                            provider: provider_space,
                        });
                    }
                    EffectResolution::BlockedByBarrier => {
                        if let Some(provider_var) = provider_var {
                            failed_provider_vars.push(provider_var);
                        }
                    }
                    EffectResolution::Missing => {
                        if let Some(provider_var) = provider_var {
                            failed_provider_vars.push(provider_var);
                        }
                        let diag = match this.env.fixed_closure() {
                            Some(closure) => BodyDiag::LateClosureEffect {
                                primary: call_span.clone(),
                                func,
                                key: key_ty,
                                is_mut: req.required_mut,
                                closure: closure.expr.span(this.body()).into(),
                                literal: call.and_then(|call| this.deferred_literal_label(call)),
                            },
                            None => missing(),
                        };
                        this.push_missing_effect(defer, diag);
                    }
                    EffectResolution::Ambiguous => {
                        if let Some(provider_var) = provider_var {
                            failed_provider_vars.push(provider_var);
                        }
                        this.push_diag(BodyDiag::AmbiguousEffect {
                            primary: call_span.clone(),
                            func,
                            key: key_ty,
                        });
                    }
                }
            };
        // Resolve declared effects before expanding callee rows so trait-keyed
        // effect providers (needed by `stage::E`) unify first.
        for req in &declared_reqs {
            resolve_one(self, callable, None, req, &mut failed_provider_vars);
        }
        let failed_provider_keys = inference_keys(self.db, &failed_provider_vars);
        let rows = self.callee_rows(callable, func);
        let rows_waiting = rows
            .abstract_rows
            .iter()
            .map(|&(_, row)| row)
            .chain(
                rows.components
                    .iter()
                    .filter_map(|component| component.requirement.key.key_row()),
            )
            .any(|row| {
                inference_keys(self.db, &row.inst)
                    .iter()
                    .any(|key| !failed_provider_keys.contains(key))
            });
        if !force && rows_waiting {
            self.diags.truncate(diag_start);
            self.missing_effects.truncate(missing_start);
            return None;
        }
        for component in &rows.components {
            let Some(req) =
                EffectRequirementDecl::from_effect_requirement(self.db, &component.requirement)
            else {
                continue;
            };
            resolve_one(
                self,
                callable,
                Some(&component.path),
                &req,
                &mut failed_provider_vars,
            );
        }
        // A row that stays abstract is the caller's own row, forwarded.
        let effects = func.effect_requirements(self.db, callable.mode());
        let forwarded = rows
            .abstract_rows
            .iter()
            .map(|&(entry, row)| (&effects[entry as usize], RowPath::entry(entry), row))
            .chain(rows.components.iter().filter_map(|component| {
                let row = component.requirement.key.key_row()?;
                Some((&component.requirement, component.path.clone(), row))
            }));
        for (requirement, path, row) in forwarded {
            requested += 1;
            match self.own_row_binding(requirement, row) {
                Some((binding, own)) => resolved_args.push(super::ResolvedEffectArg {
                    target: EffectArgTarget::Forwarded { callee: path, own },
                    key: requirement.binding_ty,
                    arg: EffectArg::Binding(binding),
                    required_mut: requirement.is_mut,
                    key_kind: EffectKeyKind::Row,
                    instantiated_key_ty: None,
                    provider_target_ty: None,
                    provider: None,
                }),
                // A row of an instance no implementation satisfies is the
                // unsatisfied bound's error, reported once.
                None if matches!(
                    is_goal_satisfiable(
                        self.db,
                        TraitSolveCx::new(self.db, self.env.scope())
                            .with_assumptions(self.env.assumptions()),
                        row.inst,
                    ),
                    GoalSatisfiability::UnSat(_)
                ) || inference_keys(self.db, &row.inst)
                    .iter()
                    .any(|key| failed_provider_keys.contains(key)) => {}
                None if self.env.fixed_closure().is_none() && self.ambiguous_row_candidate(row) => {
                }
                None => self.push_diag(match self.env.fixed_closure() {
                    Some(closure) => BodyDiag::LateClosureEffect {
                        primary: call_span.clone(),
                        func,
                        key: requirement.binding_ty,
                        is_mut: requirement.is_mut,
                        closure: closure.expr.span(self.body()).into(),
                        literal: call.and_then(|call| self.deferred_literal_label(call)),
                    },
                    None => BodyDiag::MissingRow {
                        primary: call_span.clone(),
                        func,
                        row,
                        in_drop: self.env.in_drop(),
                    },
                }),
            }
        }
        // Each requested effect contributes one argument or an error.
        // A rejected binding may already have reported the error. Keep
        // checking the call, but never lower a partial provider list.
        if resolved_args.len() < requested {
            self.env.reject_effect_call(target);
        }
        let mut providers = specialized_providers.into_values().collect::<Vec<_>>();
        providers.sort_by_key(|provider| provider.provider.provider_idx);
        *callable.effect_providers_mut() = providers;

        Some(resolved_args)
    }

    /// An ambiguous declaration retains its candidates in the diagnostic.
    /// They explain a missing row but cannot supply a forwarding binding.
    fn ambiguous_row_candidate(&self, row: RowKey<'db>) -> bool {
        self.diags.iter().any(|diag| {
            let FuncBodyDiag::Body(BodyDiag::AmbiguousEffectRow {
                key, candidates, ..
            }) = diag
            else {
                return false;
            };
            let TypeKind::Path(path) = key.data(self.db) else {
                return false;
            };
            path.to_opt()
                .and_then(|path| path.ident(self.db).to_opt())
                .is_some_and(|name| row.name(self.db) == Some(name))
                && candidates.iter().any(|&inst| {
                    normalize_effect_identity_trait(
                        self.db,
                        inst,
                        self.env.scope(),
                        self.env.assumptions(),
                        None,
                    ) == row.inst
                })
        })
    }

    /// The callee's rows as this call instantiates them.
    fn callee_rows(&mut self, callable: &Callable<'db>, func: Func<'db>) -> RowExpansion<'db> {
        let requirements: Vec<_> = func
            .effect_requirements(self.db, callable.mode())
            .iter()
            .map(|requirement| match requirement.key {
                SemanticEffectRequirementKey::Row(row) => {
                    let inst = instantiate_trait_effect_key(self.db, row.inst, callable);
                    let inst = self.probe_pending(inst, false);
                    let inst = normalize_effect_identity_trait(
                        self.db,
                        inst,
                        self.env.scope(),
                        self.env.assumptions(),
                        callable.trait_inst(),
                    );
                    EffectRequirement {
                        key: SemanticEffectRequirementKey::Row(RowKey { inst, row: row.row }),
                        ..requirement.clone()
                    }
                }
                _ => requirement.clone(),
            })
            .collect();
        expand_rows(
            self.db,
            &requirements,
            self.env.scope(),
            self.env.assumptions(),
        )
    }

    /// The caller's own effect binding that forwards the abstract row `row`,
    /// with where `row` sits in it: an entry naming it, or an entry whose row
    /// expands to it here.
    fn own_row_binding(
        &mut self,
        requirement: &EffectRequirement<'db>,
        row: RowKey<'db>,
    ) -> Option<(LocalBinding<'db>, RowPath)> {
        // In a closure's body, a row is a component of the closure's row.
        if self.env.in_closure() {
            let (binding, _) = self.env.closure_effect(
                SemanticEffectRequirementKey::Row(row),
                requirement.binding_name,
                requirement.binding_ty,
                requirement.is_mut,
            )?;
            let LocalBinding::EffectParam { idx, .. } = binding else {
                return None;
            };
            return Some((binding, RowPath::entry(idx as u32)));
        }
        let super::BodyOwner::Func(caller, mode) = self.env.owner() else {
            return None;
        };
        let (scope, assumptions) = (self.env.scope(), self.env.assumptions());
        let names_row = |requirement: &EffectRequirement<'db>| {
            requirement.key.key_row().is_some_and(|own| {
                own.row == row.row
                    && normalize_effect_identity_trait(self.db, own.inst, scope, assumptions, None)
                        == row.inst
            })
        };
        let requirements = caller.effect_requirements(self.db, mode);
        let path = match requirements
            .iter()
            .find(|requirement| names_row(requirement))
        {
            Some(requirement) => RowPath::entry(requirement.binding_idx),
            None => {
                expand_rows(self.db, requirements, scope, assumptions)
                    .components
                    .into_iter()
                    .find(|component| names_row(&component.requirement))?
                    .path
            }
        };
        let entry = requirements
            .iter()
            .find(|requirement| requirement.binding_idx == path.entry)?;
        let binding = LocalBinding::EffectParam {
            site: entry.binding_site,
            idx: entry.binding_idx as usize,
            binding_name: entry.binding_name,
            provider_idx: entry.binding_idx,
            is_mut: entry.is_mut,
        };
        Some((binding, path))
    }

    /// The place a provider names: its `with` value's or effect binding's.
    fn provider_place(&self, provider: ProvidedEffect<'db>) -> Option<Place<'db>> {
        match provider.origin {
            EffectOrigin::With { value_expr, .. } => self.env.expr_place(value_expr),
            EffectOrigin::Param(binding) => Some(Place::new(PlaceBase::Binding(binding))),
        }
    }

    /// Whether the function's own authority covers the resources the `with`
    /// value `value` names: its place lies in an effect provider.
    fn provider_covered(&self, value: ExprId) -> bool {
        self.env.expr_place(value).is_some_and(|place| {
            let PlaceBase::Binding(binding) = place.base;
            self.env.binding_has_authority(&binding)
        })
    }

    fn resolve_effect_query(&mut self, query: EffectQuery<'db>) -> EffectResolution<'db> {
        let mut viable: SmallVec<[EffectEvidence<'db>; 2]> = SmallVec::new();
        let effect_env = self.env.effect_env().clone();
        for frame in effect_env.lookup_effect_frames(&query, self) {
            match frame {
                FrameLookupResult::KeyedMatched {
                    entries,
                    blocked_by_barrier,
                } => {
                    viable.extend(entries.iter().cloned().map(keyed_effect_evidence));
                    if viable.is_empty() {
                        return if blocked_by_barrier {
                            EffectResolution::BlockedByBarrier
                        } else {
                            EffectResolution::Missing
                        };
                    }
                    return choose_effect_evidence(viable);
                }
                FrameLookupResult::KeyedFamily { entries, providers } => {
                    let mut family_viable: SmallVec<[EffectEvidence<'db>; 2]> =
                        entries.iter().cloned().map(keyed_effect_evidence).collect();
                    for provider in providers.iter().copied() {
                        let evidence = match query.key.clone() {
                            EffectPatternKey::Type(type_query) => {
                                self.evaluate_unkeyed_type_provider(type_query, provider)
                            }
                            EffectPatternKey::Trait(trait_query) => {
                                self.evaluate_unkeyed_trait_provider(trait_query, provider)
                            }
                        };
                        if let Some(evidence) = evidence {
                            family_viable.push(evidence);
                        }
                    }
                    if !family_viable.is_empty() {
                        return choose_effect_evidence(family_viable);
                    }
                }
                FrameLookupResult::Unkeyed { providers } => {
                    for provider in providers {
                        let evidence = match query.key.clone() {
                            EffectPatternKey::Type(type_query) => {
                                self.evaluate_unkeyed_type_provider(type_query, provider)
                            }
                            EffectPatternKey::Trait(trait_query) => {
                                self.evaluate_unkeyed_trait_provider(trait_query, provider)
                            }
                        };
                        if let Some(evidence) = evidence {
                            viable.push(evidence);
                        }
                    }
                    if !viable.is_empty() {
                        return choose_effect_evidence(viable);
                    }
                }
            }
        }
        EffectResolution::Missing
    }

    fn evaluate_unkeyed_type_provider(
        &mut self,
        query: TypePatternKey<'db>,
        provider: ProvidedEffect<'db>,
    ) -> Option<EffectEvidence<'db>> {
        let key_match = KeyMatchCommit::QueryToType {
            query,
            actual: provider.ty,
        };
        let snapshot = self.snapshot_state();
        let ok = apply_key_match_commit(self, key_match.clone());
        self.rollback_state(snapshot);
        ok.then(|| EffectEvidence {
            provider,
            target_ty: Some(provider.ty),
            commit: EffectCommitPlan {
                key_match: Some(key_match),
                trait_solutions: SmallVec::new(),
            },
        })
    }

    fn evaluate_unkeyed_trait_provider(
        &mut self,
        query: TraitPatternKey<'db>,
        provider: ProvidedEffect<'db>,
    ) -> Option<EffectEvidence<'db>> {
        let provider_ty = self.table.fold_ty(self.db, provider.ty);
        if provider_ty.has_var(self.db) {
            return None;
        }
        let instantiated = instantiate_trait_pattern_in(self.db, &mut self.table, query);
        let trait_goal = instantiate_trait_self(self.db, instantiated, provider_ty);
        let solution = match self.trait_effect_goal_satisfiability(trait_goal) {
            GoalSatisfiability::Satisfied(solution) => solution,
            GoalSatisfiability::PendingDependency(reason) => {
                self.env.defer_for(reason);
                return None;
            }
            _ => return None,
        };
        Some(EffectEvidence {
            provider,
            target_ty: None,
            commit: EffectCommitPlan {
                key_match: None,
                trait_solutions: SmallVec::from_iter([(trait_goal, solution)]),
            },
        })
    }

    /// Requires `provider`, which passes the effect keyed `key` to a call of
    /// `func`, at `span`, that takes it `mut`, to be mutable: a closure's
    /// effect it provides becomes `mut`, unless the closure's row is already
    /// fixed. Returns whether it is mutable.
    pub(super) fn require_mut_provider(
        &mut self,
        span: DynLazySpan<'db>,
        func: Func<'db>,
        key: HirTyId<'db>,
        provider: ProvidedEffect<'db>,
    ) -> bool {
        if let Some(LocalBinding::EffectParam {
            site: EffectParamSite::Closure(closure),
            idx,
            ..
        }) = provider.binding()
            && !self.env.require_mut_closure_effect(closure, idx)
        {
            self.push_diag(BodyDiag::LateClosureEffect {
                primary: span,
                func,
                key,
                is_mut: true,
                closure: closure.expr.span(self.body()).into(),
                literal: None,
            });
            return false;
        }
        if !provider.is_mut {
            self.push_diag(BodyDiag::EffectMutabilityMismatch {
                primary: span,
                func,
                key,
                provided_span: Some(provider.origin.span(self.db, self.body())),
                read_only: provider
                    .binding()
                    .filter(|&binding| self.binding_is_maybe_mut(binding))
                    .map(|binding| ReadOnlyProvider::Binding(binding.binding_name(&self.env)))
                    .or_else(|| match provider.origin {
                        EffectOrigin::With { value_expr, .. } => self
                            .ref_maybe_mut_callee(value_expr)
                            .map(ReadOnlyProvider::Call),
                        EffectOrigin::Param(_) => None,
                    }),
                split: self
                    .split_demand
                    .map(|split| split.span(self.body()).into()),
            });
        }
        provider.is_mut
    }

    /// The `mut?` function `expr`, or the tail of the block it is, calls at
    /// `ref`: `mut` before the call would call it at `mut`.
    fn ref_maybe_mut_callee(&self, expr: ExprId) -> Option<Func<'db>> {
        match self.env.expr_data(expr) {
            Partial::Present(Expr::Block(stmts, _)) => {
                let Partial::Present(Stmt::Expr(tail)) = stmts.last()?.data(self.db, self.body())
                else {
                    return None;
                };
                self.ref_maybe_mut_callee(*tail)
            }
            Partial::Present(Expr::Call(..) | Expr::MethodCall(..)) => {
                let callable = self.result_signature(expr)?;
                match callable.callable_def() {
                    CallableDef::Func(func) if callable.mode() == Some(BorrowKind::Ref) => {
                        Some(func)
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Reports a missing effect, or keeps it until the mode of the call
    /// `defer` names is final, as its effect's slot there.
    fn push_missing_effect(&mut self, defer: Option<(ExprId, u32)>, diag: BodyDiag<'db>) {
        match defer {
            Some((call, binding_idx)) => self.missing_effects.push((call, binding_idx, diag)),
            None => self.push_diag(diag),
        }
    }

    /// The provider a call gives a callee effect for `provided`, passed as
    /// `place` if it names one: the caller's own, passed on, or one the call
    /// makes.
    fn effect_arg_provider(
        &mut self,
        provided: ProvidedEffect<'db>,
        place: Option<&Place<'db>>,
        provider_target_ty: Option<TyId<'db>>,
        provider_space: Option<AddressSpace>,
    ) -> EffectArgProvider<'db> {
        // A part of a binding is a provider of its own.
        let binding = match place {
            Some(place) => {
                let PlaceBase::Binding(binding) = place.base;
                place.projections.is_empty().then_some(binding)
            }
            None => provided.binding(),
        };
        let owner = self.env.owner();
        let provenance = match (binding, provided.origin) {
            (Some(binding), _) | (None, EffectOrigin::Param(binding)) => {
                EffectProviderProvenance::Binding { owner, binding }
            }
            (None, EffectOrigin::With { value_expr, .. }) => EffectProviderProvenance::Expr {
                owner,
                expr: value_expr,
            },
        };
        let target_ty = provider_target_ty.map(|ty| self.table.fold_ty(self.db, ty));
        let existing = match binding {
            Some(LocalBinding::EffectParam {
                site, provider_idx, ..
            }) => self.env.provider_binding(site, provider_idx),
            Some(LocalBinding::Param {
                site: ParamSite::EffectField(effect_site),
                idx,
                ..
            }) => self.env.resolved_provider_binding(effect_site, idx),
            _ => None,
        };
        if let Some(provider) = existing.filter(|provider| {
            target_ty.is_none_or(|target_ty| provider.effective_target_ty() == target_ty)
        }) {
            return EffectArgProvider {
                provider_ty: provider.provider_ty,
                is_mut: provider.is_mut,
                semantics: provider.semantics,
                source: Some(provider.source),
                provenance,
            };
        }
        // A type key's provider is a place of the key's type.
        let provider_ty = target_ty.unwrap_or_else(|| self.table.fold_ty(self.db, provided.ty));
        let semantics = provider_semantics_for_specialized_call(
            self.db,
            provider_ty,
            target_ty,
            provider_space,
        );
        EffectArgProvider {
            provider_ty,
            is_mut: provided.is_mut,
            semantics,
            source: None,
            provenance,
        }
    }

    pub(super) fn trait_effect_goal_satisfiability(
        &self,
        trait_goal: TraitInstId<'db>,
    ) -> GoalSatisfiability<'db> {
        self.trait_effect_goal_satisfiability_in_scope(
            self.env.scope(),
            self.env.assumptions(),
            trait_goal,
        )
    }

    pub(super) fn trait_effect_goal_satisfiability_in_scope(
        &self,
        scope: crate::hir_def::scope_graph::ScopeId<'db>,
        assumptions: PredicateListId<'db>,
        trait_goal: TraitInstId<'db>,
    ) -> GoalSatisfiability<'db> {
        let solve_cx = TraitSolveCx::new(self.db, scope).with_assumptions(assumptions);
        let query = crate::analysis::ty::trait_resolution::CanonicalGoalQuery::new(
            self.db,
            trait_goal,
            assumptions,
        );
        crate::analysis::ty::trait_resolution::is_goal_query_satisfiable(self.db, solve_cx, &query)
    }

    pub(super) fn commit_trait_goal_solution(
        &mut self,
        trait_goal: TraitInstId<'db>,
        solution: Solution<'db, TraitGoalSolution<'db>>,
    ) -> TraitGoalSolution<'db> {
        let canonical_goal = Canonicalized::new(self.db, trait_goal);
        let solved = canonical_goal.extract_solution(&mut self.table, solution);
        self.table.unify(trait_goal, solved.inst).unwrap();
        solved
    }

    /// The provided type, when it matches the type key `pattern`.
    pub(super) fn apply_effect_commit_plan(&mut self, commit: EffectCommitPlan<'db>) -> bool {
        let snapshot = self.snapshot_state();
        for (goal, solution) in commit.trait_solutions {
            self.commit_trait_goal_solution(goal, solution);
        }
        let ok = commit
            .key_match
            .is_none_or(|key_match| apply_key_match_commit(self, key_match));
        if ok {
            self.commit_state(snapshot);
        } else {
            self.rollback_state(snapshot);
        }
        ok
    }

    fn validate_keyed_with(
        &mut self,
        key_path: PathId<'db>,
        provider: ProvidedEffect<'db>,
        span: DynLazySpan<'db>,
    ) -> Result<
        (
            EffectWitness<'db, ProvidedEffect<'db>>,
            EffectCommitPlan<'db>,
        ),
        Box<EffectPatternKey<'db>>,
    > {
        let Some(pattern) = build_barrier_pattern_for_with_key(self, key_path) else {
            let fallback = build_conservative_same_family_barrier_pattern_in_scope(
                self.db,
                self.env.scope(),
                self.env.assumptions(),
                key_path,
            );
            if let Some(EffectPatternKey::Trait(pattern)) = fallback.clone() {
                self.push_diag(BodyDiag::WithEffectTraitUnsatisfied {
                    primary: span.clone(),
                    key: key_path,
                    trait_req: instantiate_trait_self(
                        self.db,
                        TraitKeySchema {
                            def: pattern.def,
                            args_no_self: pattern.args_no_self.clone(),
                            assoc_bindings: pattern.assoc_bindings.clone(),
                        }
                        .into_trait_inst(self.db),
                        provider.ty,
                    ),
                    given: provider.ty,
                });
                return Err(Box::new(EffectPatternKey::Trait(pattern)));
            }
            let expected = TyId::invalid(self.db, InvalidCause::Other);
            self.push_diag(BodyDiag::WithEffectTypeUnsatisfied {
                primary: span.clone(),
                key: key_path,
                expected,
                given: provider.ty,
            });
            return Err(Box::new(fallback.unwrap_or(EffectPatternKey::Type(
                TypePatternKey {
                    carrier: expected,
                    family: crate::analysis::ty::effects::effect_family_for_type(self.db, expected),
                    slots: crate::analysis::ty::effects::PatternSlots::empty(),
                },
            ))));
        };

        self.build_keyed_witness_from_pattern_in_scope(
            pattern,
            key_path,
            provider,
            span,
            KeyedWitnessBuildOptions {
                scope: KeyedWitnessBuildScope {
                    scope: self.env.scope(),
                    assumptions: self.env.assumptions(),
                },
                emit_diag: true,
                mode: WitnessBuildMode::ExplicitKeyedWith,
            },
        )
    }

    pub(super) fn build_keyed_witness_from_pattern_in_scope(
        &mut self,
        pattern: EffectPatternKey<'db>,
        key_path: PathId<'db>,
        provider: ProvidedEffect<'db>,
        span: DynLazySpan<'db>,
        options: KeyedWitnessBuildOptions<'db>,
    ) -> Result<
        (
            EffectWitness<'db, ProvidedEffect<'db>>,
            EffectCommitPlan<'db>,
        ),
        Box<EffectPatternKey<'db>>,
    > {
        let KeyedWitnessBuildOptions {
            scope: KeyedWitnessBuildScope { scope, assumptions },
            emit_diag,
            mode,
        } = options;
        match pattern {
            EffectPatternKey::Type(pattern) => {
                let explicit = matches!(mode, WitnessBuildMode::ExplicitKeyedWith);
                let key_match = KeyMatchCommit::QueryToType {
                    query: pattern.clone(),
                    actual: provider.ty,
                };
                let omits_arg = explicit
                    && pattern
                        .slots
                        .entries
                        .iter()
                        .any(|slot| slot.kind == PatternSlotKind::OmittedExplicitArg);
                // The key as the provider's type specializes it.
                let key = if omits_arg {
                    None
                } else {
                    let snapshot = self.snapshot_state();
                    let key = apply_key_match_commit(self, key_match.clone())
                        .then(|| self.table.fold_ty(self.db, provider.ty))
                        .and_then(|carrier| {
                            finalize_stored_effect_key(
                                self.db,
                                StoredEffectKey::Type(StoredTypeKey {
                                    carrier,
                                    family: pattern.family,
                                }),
                                scope,
                                assumptions,
                            )
                        });
                    self.rollback_state(snapshot);
                    key.filter(|key| {
                        !matches!(
                            key,
                            StoredEffectKey::Type(stored)
                                if explicit
                                    && (stored_value_contains_implicit_layout_params(
                                        self.db,
                                        stored.carrier,
                                    ) || stored_value_contains_out_of_scope_params(
                                        self.db,
                                        scope,
                                        stored.carrier,
                                    ))
                        )
                    })
                };
                let Some(key) = key else {
                    if emit_diag {
                        self.push_diag(BodyDiag::WithEffectTypeUnsatisfied {
                            primary: span,
                            key: key_path,
                            expected: pattern.carrier,
                            given: provider.ty,
                        });
                    }
                    return Err(Box::new(EffectPatternKey::Type(pattern)));
                };
                Ok((
                    EffectWitness { key, provider },
                    EffectCommitPlan {
                        key_match: Some(key_match),
                        trait_solutions: SmallVec::new(),
                    },
                ))
            }
            EffectPatternKey::Trait(pattern) => {
                if matches!(mode, WitnessBuildMode::ExplicitKeyedWith)
                    && pattern
                        .slots
                        .entries
                        .iter()
                        .any(|slot| slot.kind == PatternSlotKind::OmittedExplicitArg)
                {
                    let trait_req = instantiate_trait_self(
                        self.db,
                        TraitKeySchema {
                            def: pattern.def,
                            args_no_self: pattern.args_no_self.clone(),
                            assoc_bindings: pattern.assoc_bindings.clone(),
                        }
                        .into_trait_inst(self.db),
                        provider.ty,
                    );
                    if emit_diag {
                        self.push_diag(BodyDiag::WithEffectTraitUnsatisfied {
                            primary: span.clone(),
                            key: key_path,
                            trait_req,
                            given: provider.ty,
                        });
                    }
                    return Err(Box::new(EffectPatternKey::Trait(pattern)));
                }
                if provider.ty.has_var(self.db) {
                    if emit_diag {
                        self.push_diag(BodyDiag::TypeAnnotationNeeded {
                            span: span.clone(),
                            ty: provider.ty,
                            variadic: false,
                        });
                    }
                    return Err(Box::new(EffectPatternKey::Trait(pattern)));
                }
                let mut table = UnificationTable::new(self.db);
                let (instantiated, slot_bindings) = instantiate_trait_pattern_in_with_bindings(
                    self.db,
                    &mut table,
                    pattern.clone(),
                );
                let trait_goal = instantiate_trait_self(self.db, instantiated, provider.ty);
                // A fully specified key without associated types needs only a
                // proof. An impl and a caller bound can prove the same key.
                // The impl header itself can still contain declaration parameters.
                let fixed_key = matches!(mode, WitnessBuildMode::ExplicitKeyedWith)
                    && slot_bindings.is_empty()
                    && pattern.assoc_bindings.is_empty()
                    && pattern.def.assoc_types(self.db).next().is_none()
                    && pattern.def.super_trait_bounds(self.db).next().is_none()
                    && trait_goal.args(self.db).iter().all(|ty| {
                        !ty.has_var(self.db)
                            && !ty.has_invalid(self.db)
                            && !ty.has_projection(self.db)
                    });
                let result =
                    self.trait_effect_goal_satisfiability_in_scope(scope, assumptions, trait_goal);
                let specialized = if let GoalSatisfiability::PendingDependency(reason) = result {
                    self.env.defer_for(reason);
                    return Err(Box::new(EffectPatternKey::Trait(pattern)));
                } else if fixed_key && result.proves(self.db, trait_goal) {
                    trait_goal
                } else if !fixed_key && let GoalSatisfiability::Satisfied(solution) = result {
                    let canonical_goal = Canonicalized::new(self.db, trait_goal);
                    let solved = canonical_goal.extract_solution(&mut table, solution);
                    let solved_inst = complete_impl_trait(self.db, solved.implementor)
                        .trait_inst(self.db)
                        .fold_with(self.db, &mut table);
                    let instantiated = reify_unresolved_pattern_slots(
                        self.db,
                        instantiated.fold_with(self.db, &mut table),
                        &slot_bindings,
                    );
                    if matches!(mode, WitnessBuildMode::SeededRequirement)
                        && (stored_value_contains_implicit_layout_params(self.db, solved_inst)
                            || stored_value_contains_out_of_scope_params(
                                self.db,
                                scope,
                                solved_inst,
                            ))
                    {
                        instantiated
                    } else {
                        solved_inst
                    }
                } else {
                    if emit_diag {
                        self.push_diag(BodyDiag::WithEffectTraitUnsatisfied {
                            primary: span.clone(),
                            key: key_path,
                            trait_req: trait_goal,
                            given: provider.ty,
                        });
                    }
                    return Err(Box::new(EffectPatternKey::Trait(pattern)));
                };
                let Some(key) = finalize_stored_effect_key(
                    self.db,
                    StoredEffectKey::Trait(StoredTraitKey {
                        def: specialized.def(self.db),
                        args_no_self: specialized.args(self.db)[1..].iter().copied().collect(),
                        assoc_bindings: specialized
                            .assoc_ty_bindings(self.db)
                            .into_iter()
                            .collect(),
                        family: pattern.family,
                    }),
                    scope,
                    assumptions,
                ) else {
                    return Err(Box::new(EffectPatternKey::Trait(pattern)));
                };
                Ok((
                    EffectWitness { key, provider },
                    EffectCommitPlan {
                        key_match: None,
                        trait_solutions: SmallVec::new(),
                    },
                ))
            }
        }
    }

    /// Hides the key `pattern` of the invalid `with` binding keyed
    /// `key_path` from the frames outside it. A pattern that is not fully
    /// resolved hides its whole family.
    fn insert_effect_barrier(&mut self, key_path: PathId<'db>, pattern: EffectPatternKey<'db>) {
        let precise = !query_contains_unresolved_inference(self.db, &pattern)
            && !contains_projection_or_invalid_query_state(self.db, &pattern);
        let pattern = if precise {
            Some(pattern)
        } else {
            build_conservative_same_family_barrier_pattern_in_scope(
                self.db,
                self.env.scope(),
                self.env.assumptions(),
                key_path,
            )
        };
        if let Some(pattern) = pattern {
            self.env.effect_env_mut().insert_barrier(pattern);
        }
    }

    fn specialize_same_trait_method_inst(
        &mut self,
        method_name: IdentId<'db>,
        inst: TraitInstId<'db>,
    ) -> TraitInstId<'db> {
        let Some(CallableDef::Func(current_func)) = self.env.func() else {
            return inst;
        };
        if current_func.name(self.db).to_opt() != Some(method_name) {
            return inst;
        }

        let Some(enclosing_inst) = (match current_func.scope().parent_item(self.db) {
            Some(ItemKind::Trait(trait_)) => Some(TraitInstId::new_simple(
                self.db,
                trait_,
                trait_.params(self.db).to_vec(),
            )),
            Some(ItemKind::ImplTrait(impl_trait)) => impl_trait.trait_inst_result(self.db).ok(),
            _ => None,
        }) else {
            return inst;
        };

        if enclosing_inst.def(self.db) != inst.def(self.db) {
            return inst;
        }

        let enclosing_args = enclosing_inst.args(self.db);
        let inst_args = inst.args(self.db);
        if inst_args.len() != enclosing_args.len() || inst_args.is_empty() {
            return inst;
        }

        // The enclosing impl's arguments fill in what method selection left
        // open, as when forwarding to a field. They must not replace
        // arguments it already found, as for `self.inner.eq(other.inner)`
        // inside `impl<T> Eq for Wrap<T>`.
        let snapshot = self.snapshot_state();
        let compatible = inst_args[1..]
            .iter()
            .zip(&enclosing_args[1..])
            .all(|(&arg, &enclosing)| self.table.unify(arg, enclosing).is_ok());
        self.rollback_state(snapshot);
        if !compatible {
            return inst;
        }

        let mut args = inst_args.to_vec();
        args[1..].clone_from_slice(&enclosing_args[1..]);
        TraitInstId::new(
            self.db,
            inst.def(self.db),
            args,
            enclosing_inst.assoc_type_bindings(self.db).clone(),
            inst.mode(self.db),
        )
    }

    /// Type each argument once, before probing individual overrides. An
    /// ordinary overload uses the argument's inferred type. A sole method
    /// can instead supply a Type hint, and the override itself may be that
    /// method when there is no known provider yet.
    fn check_unhinted_method_args(
        &mut self,
        args: &[HirCallArg<'db>],
        known: &Result<MethodCandidate<'db>, MethodSelectionError<'db>>,
    ) {
        let db = self.db;
        for (i, arg) in args.iter().enumerate() {
            let unhinted = match self.env.expr_data(arg.expr) {
                Partial::Present(Expr::Closure { .. } | Expr::Lit(..)) => false,
                // These checkers never take an expected type.
                Partial::Present(
                    Expr::Call(..)
                    | Expr::Cast(..)
                    | Expr::Field(..)
                    | Expr::Un(..)
                    | Expr::Bin(..)
                    | Expr::Try(..),
                ) => true,
                _ => match known {
                    // Until receiver eligibility settles, an extension can
                    // still supply a contextual type for this expression.
                    Err(MethodSelectionError::AmbiguousTraitMethod(_)) => true,
                    Ok(MethodCandidate::TraitMethod(cand)) => {
                        let params = cand.method.arg_tys(db);
                        params.len() == args.len() + 1
                            && matches!(
                                params[i + 1].instantiate_identity().base_ty(db).data(db),
                                TyData::TyBase(base) if !matches!(base, TyBase::TypeVal(_))
                            )
                    }
                    _ => false,
                },
            };
            if unhinted && self.env.typed_expr(arg.expr).is_none() {
                self.check_expr_unknown(arg.expr);
            }
        }
    }

    /// Read argument types without committing context-dependent expression
    /// checking to a pending override. Unknown arguments cannot rule it out.
    pub(super) fn override_argument_ty(
        &mut self,
        callable: &Callable<'db>,
        arg: ExprId,
        param: TyId<'db>,
    ) -> Option<TyId<'db>> {
        let db = self.db;
        if let Some(ty) = callable.compile_time_string_literal_arg_expected(self, arg, param) {
            return Some(ty);
        }
        if let Some(given) = self.env.typed_expr(arg) {
            return Some(self.normalize_ty(given.ty));
        }
        let path = match self.env.expr_data(arg) {
            Partial::Present(Expr::Lit(lit)) => return Some(self.lit_ty_for_expected(lit, param)),
            Partial::Present(Expr::Path(Partial::Present(path))) => *path,
            _ => return None,
        };
        let resolved = if path.is_bare_ident(db) {
            let span = arg.span(self.body()).into_path_expr();
            resolve_ident_expr(
                db,
                &self.env,
                path,
                span.clone().path(),
                span.into(),
                ExpectedPathKind::Value,
                &LoweringContext::new(),
            )
        } else {
            ResolvedPathInBody::Reso(
                crate::analysis::name_resolution::resolve_path(
                    db,
                    path,
                    self.env.scope(),
                    self.env.assumptions(),
                    true,
                )
                .ok()?,
            )
        };
        match resolved {
            ResolvedPathInBody::Binding(binding) => {
                Some(self.normalize_ty(self.env.lookup_binding_ty(&binding)))
            }
            ResolvedPathInBody::Reso(PathRes::Const(_, ty)) => Some(self.normalize_ty(ty)),
            _ => None,
        }
    }

    pub(super) fn check_method_call(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
        checked_receiver: Option<ExprProp<'db>>,
    ) -> ExprProp<'db> {
        let Expr::MethodCall(receiver, method_name, generic_args, args) = expr_data else {
            unreachable!()
        };
        let call_span = expr.span(self.body()).into_method_call_expr();
        let Some(method_name) = method_name.to_opt() else {
            return ExprProp::invalid(self.db);
        };

        let mut args_typed = checked_receiver.is_some()
            && args
                .iter()
                .any(|arg| self.env.typed_expr(arg.expr).is_some());
        let receiver_prop = if let Some(prop) = checked_receiver {
            prop
        } else {
            let prop = self.check_expr_unknown(*receiver);
            let arg_diags = generic_arg_list_diags(
                self.db,
                *generic_args,
                call_span.clone().generic_args(),
                self.env.scope(),
                self.env.assumptions(),
            );
            if !arg_diags.is_empty() || prop.ty.has_invalid(self.db) {
                self.diags.extend(arg_diags.into_iter().map(Into::into));
                return ExprProp::invalid(self.db);
            }
            prop
        };

        // An open string literal is an inline `String` or a `DynString`, and a
        // call on it means one thing whichever it is: a trait method is that
        // trait's method on the literal, as `Trait::method(literal, ..)`; a
        // method only one type has makes the literal that type; a method both
        // have as inherent methods is typed by the signature they share. The
        // context decides the type, else the default.
        let mut selected_receiver_ty = receiver_prop.ty;
        if selected_receiver_ty.contains_type_eval(self.db) {
            selected_receiver_ty = self.normalize_ty(selected_receiver_ty);
            if selected_receiver_ty.has_invalid(self.db) {
                if let Some(diag) = emit_invalid_ty_error(
                    self.db,
                    selected_receiver_ty,
                    receiver.span(self.body()).into(),
                ) {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
        }
        let mut literal_trait = None;
        let method_span: DynLazySpan<'db> = call_span.clone().method_name().into();
        match self.string_receiver_choice(receiver_prop.ty, method_name) {
            StringReceiver::NotLiteral => {}
            StringReceiver::Neither(ty) => selected_receiver_ty = ty,
            StringReceiver::InherentOnly(side) => {
                let ty = self.literal_side_ty(side);
                self.equate_ty(receiver_prop.ty, ty, receiver.span(self.body()).into());
                selected_receiver_ty = ty;
            }
            StringReceiver::Shared => {
                // One string type has the method inherently and the other gets it from
                // a trait: which one runs depends on the literal's type, which the
                // call cannot wait for.
                self.refuse_string_literal_type(receiver_prop.ty, method_span);
                return ExprProp::invalid(self.db);
            }
            StringReceiver::Traits(traits) if traits.len() == 1 => {
                let chosen = &traits[0];
                // A trait that only one string type implements fixes the
                // literal to it.
                let only_side = match (chosen.inline, chosen.dyn_) {
                    (true, false) => Some(LiteralSide::Inline),
                    (false, true) => Some(LiteralSide::Dyn),
                    _ => None,
                };
                if let Some(side) = only_side {
                    let ty = self.literal_side_ty(side);
                    self.equate_ty(receiver_prop.ty, ty, receiver.span(self.body()).into());
                }
                literal_trait = Some((chosen.def, chosen.inline && chosen.dyn_));
            }
            StringReceiver::Traits(traits) => {
                // Several traits give the method: which one is chosen when the
                // whole body is known, as for a receiver of a known type, each
                // with the literal as its `Self`.
                let candidates = traits
                    .iter()
                    .filter_map(|literal_trait| {
                        let method = *literal_trait.def.method_defs(self.db).get(&method_name)?;
                        let inst =
                            self.trait_inst_for_receiver(literal_trait.def, receiver_prop.ty);
                        Some(PendingMethodCandidate {
                            refinements: None,
                            inst,
                            method,
                            needs_confirmation: true,
                            pending: None,
                            literal_self: true,
                        })
                    })
                    .collect();
                if let Some(deferred) = self.defer_pending_method(
                    expr,
                    receiver_prop.ty,
                    method_name,
                    candidates,
                    args,
                    method_span.clone(),
                    MethodDeferral::Literal,
                ) {
                    return deferred;
                }
                // No trait takes these arguments: the call is checked on the
                // default type, which reports the mismatch.
                args_typed = true;
                let Some(sort) = self.open_literal_sort(receiver_prop.ty) else {
                    return ExprProp::invalid(self.db);
                };
                self.equate_ty(
                    receiver_prop.ty,
                    sort.default,
                    receiver.span(self.body()).into(),
                );
                selected_receiver_ty = sort.default;
            }
        }

        let (func_ty, trait_inst, either_way) = if let Some((def, either_way)) = literal_trait {
            let Some(&method) = def.method_defs(self.db).get(&method_name) else {
                return ExprProp::invalid(self.db);
            };
            let inst = self.trait_inst_for_receiver(def, receiver_prop.ty);
            self.env.register_trait_obligation(TraitObligation {
                goal: inst,
                origin: TraitObligationOrigin::GenericConfirmation,
                span: method_span.clone(),
            });
            let func_ty = self.instantiate_trait_method_to_term(method, receiver_prop.ty, inst);
            (func_ty, Some(inst), either_way)
        } else {
            let method_assumptions = self.env.assumptions();
            let canonical_r_ty = Canonicalized::new(self.db, selected_receiver_ty);
            let candidate = if let Some(origin) = self.body().expr_quote_origin(self.db, expr) {
                let producer_scope = origin.producer.resolve(self.db);
                let producer_cand = select_method_candidate(
                    self.db,
                    &canonical_r_ty,
                    method_name,
                    producer_scope,
                    method_assumptions,
                    None,
                );
                match producer_cand {
                    Err(MethodSelectionError::NotFound) => {
                        if let Some(gms) =
                            crate::analysis::name_resolution::path_resolver::enclosing_generated_item_mod_scope(
                                self.db,
                                self.env.scope(),
                            )
                        {
                            let frame_id = origin.frame_id;
                            let cand_in_frame = |cand: &MethodCandidate<'db>| match cand {
                                MethodCandidate::InherentMethod(probed) => match probed.def {
                                    CallableDef::Func(f) => {
                                        f.scope().data(self.db).quote_frame_id == Some(frame_id)
                                    }
                                    CallableDef::VariantCtor(v) => {
                                        v.enum_.scope().data(self.db).quote_frame_id
                                            == Some(frame_id)
                                    }
                                    CallableDef::StructCtor(s) => {
                                        s.scope().data(self.db).quote_frame_id == Some(frame_id)
                                    }
                                },
                                MethodCandidate::TraitMethod(t)
                                | MethodCandidate::NeedsConfirmation(t) => t
                                    .method
                                    .containing_trait(self.db)
                                    .is_some_and(|tr| {
                                        tr.scope().data(self.db).quote_frame_id == Some(frame_id)
                                    }),
                            };
                            match select_method_candidate(
                                self.db,
                                &canonical_r_ty,
                                method_name,
                                gms,
                                method_assumptions,
                                None,
                            ) {
                                Ok(cand) if cand_in_frame(&cand) => Ok(cand),
                                Err(MethodSelectionError::AmbiguousTraitMethod(mut amb)) => {
                                    amb.candidates.retain(|c| {
                                        c.cand
                                            .method
                                            .containing_trait(self.db)
                                            .is_some_and(|tr| {
                                                tr.scope().data(self.db).quote_frame_id
                                                    == Some(frame_id)
                                            })
                                    });
                                    match amb.candidates.len() {
                                        0 => producer_cand,
                                        1 => {
                                            let c = amb.candidates.pop().unwrap();
                                            Ok(if c.needs_confirmation {
                                                MethodCandidate::NeedsConfirmation(c.cand)
                                            } else {
                                                MethodCandidate::TraitMethod(c.cand)
                                            })
                                        }
                                        _ => Err(MethodSelectionError::AmbiguousTraitMethod(amb)),
                                    }
                                }
                                _ => producer_cand,
                            }
                        } else {
                            producer_cand
                        }
                    }
                    Err(MethodSelectionError::AmbiguousTraitMethod(_) | MethodSelectionError::InvisibleInherentMethod(_)) => {
                        // A producer ambiguity or visibility error can only be resolved by an
                        // inherent method declared in the same quotation fragment; a
                        // same-frame trait method does not disambiguate producer traits.
                        if let Some(gms) =
                            crate::analysis::name_resolution::path_resolver::enclosing_generated_item_mod_scope(
                                self.db,
                                self.env.scope(),
                            )
                        {
                            let frame_id = origin.frame_id;
                            match select_method_candidate(
                                self.db,
                                &canonical_r_ty,
                                method_name,
                                gms,
                                method_assumptions,
                                None,
                            ) {
                                Ok(cand @ MethodCandidate::InherentMethod(probed))
                                    if match probed.def {
                                        CallableDef::Func(f) => {
                                            f.scope().data(self.db).quote_frame_id == Some(frame_id)
                                        }
                                        CallableDef::VariantCtor(v) => {
                                            v.enum_.scope().data(self.db).quote_frame_id
                                                == Some(frame_id)
                                        }
                                        CallableDef::StructCtor(s) => {
                                            s.scope().data(self.db).quote_frame_id == Some(frame_id)
                                        }
                                    } =>
                                {
                                    Ok(cand)
                                }
                                _ => producer_cand,
                            }
                        } else {
                            producer_cand
                        }
                    }
                    other => other,
                }
            } else {
                select_filtered_method(
                    self.db,
                    &canonical_r_ty,
                    method_name,
                    self.env.scope(),
                    method_assumptions,
                    TraitFilter::Any,
                    |method, known| {
                        let params = method.arg_tys(self.db);
                        if params.len() != args.len() + 1 {
                            return false;
                        }
                        if !args_typed {
                            self.check_unhinted_method_args(args, known);
                            args_typed = true;
                        }
                        let snapshot = self.snapshot_state();
                        let fits = (|| {
                            let db = self.db;
                            // An impl parameter and a method parameter can
                            // share a kind. Open both in the same probe.
                            let def = CallableDef::Func(method);
                            let fresh = self
                                .table
                                .instantiate_with_fresh_vars(def.params(db).to_vec());
                            let func_ty = TyId::foldl(db, TyId::func(db, def), &fresh);
                            let Ok(mut callable) =
                                Callable::new(db, func_ty, method_span.clone(), None)
                            else {
                                return false;
                            };
                            if let Err(error) = super::unify_explicit_call_generic_args(
                                &mut callable,
                                self,
                                *generic_args,
                                super::CallGenericArgPhase::Probe,
                                |tc, _, given, current| tc.probe_method_types(given, *current),
                            ) {
                                return matches!(error, super::CallGenericArgUnifyError::InvalidArgument(error) if matches!(error.cause, InvalidCause::PendingDependency(..)));
                            }
                            for (arg, param) in std::iter::once(*receiver)
                                .chain(args.iter().map(|arg| arg.expr))
                                .zip(params)
                            {
                                let param = self
                                    .normalize_ty(param.instantiate(db, callable.generic_args()));
                                if let Some(given) =
                                    self.override_argument_ty(&callable, arg, param)
                                    && !self.probe_method_types(given, param)
                                {
                                    return false;
                                }
                            }
                            let ret = self.normalize_ty(callable.ret_ty(db));
                            self.probe_method_types(expected, ret)
                        })();
                        self.rollback_state(snapshot);
                        fits
                    },
                )
            };
            let deferral = if matches!(
                candidate,
                Err(MethodSelectionError::PendingClosureReceiver(_))
            ) {
                self.check_unhinted_method_args(args, &candidate);
                MethodDeferral::ClosureReceiver
            } else {
                MethodDeferral::Overload
            };
            let candidate = match candidate {
                Ok(candidate) => candidate,
                Err(MethodSelectionError::PendingDependency(reason)) => {
                    self.env.defer_for(reason);
                    return ExprProp::invalid(self.db);
                }
                Err(
                    MethodSelectionError::AmbiguousTraitMethod(ambiguous)
                    | MethodSelectionError::PendingClosureReceiver(ambiguous),
                ) => {
                    return self.defer_method_call(
                        expr,
                        selected_receiver_ty,
                        &canonical_r_ty,
                        ambiguous,
                        args,
                        deferral,
                        call_span.method_name().into(),
                    );
                }
                Err(MethodSelectionError::NotFound)
                    if self.is_callable_field(selected_receiver_ty, method_name) =>
                {
                    let receiver = match receiver.data(self.db, self.body()) {
                        Partial::Present(Expr::Path(Partial::Present(path)))
                            if path.is_bare_ident(self.db) =>
                        {
                            path.ident(self.db).to_opt()
                        }
                        _ => None,
                    };
                    self.push_diag(BodyDiag::CallableFieldCalledAsMethod {
                        primary: call_span.method_name().into(),
                        field: method_name,
                        receiver_ty: selected_receiver_ty,
                        receiver,
                    });
                    return ExprProp::invalid(self.db);
                }
                Err(err) => {
                    // A result that depends on a literal's type is not a type
                    // to look a method up on yet.
                    if self.refuse_waiting_literal(
                        selected_receiver_ty,
                        receiver.span(self.body()).into(),
                    ) {
                        return ExprProp::invalid(self.db);
                    }
                    if err == MethodSelectionError::ReceiverTypeMustBeKnown {
                        self.report_type_must_be_known(
                            selected_receiver_ty,
                            receiver.span(self.body()).into(),
                        );
                        return ExprProp::invalid(self.db);
                    }
                    let diag = body_diag_from_method_selection_err(
                        self.db,
                        err,
                        Spanned::new(selected_receiver_ty, receiver.span(self.body()).into()),
                        Spanned::new(method_name, call_span.method_name().into()),
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
            };

            let (func_ty, trait_inst) = self.selected_method_ty(
                candidate,
                &canonical_r_ty,
                selected_receiver_ty,
                call_span.clone().into(),
            );
            (func_ty, trait_inst, false)
        };

        let mut callable = match Callable::new(
            self.db,
            func_ty,
            receiver.span(self.body()).into(),
            trait_inst,
        ) {
            Ok(callable) => callable,
            Err(diag) => {
                self.push_diag(diag);
                return ExprProp::invalid(self.db);
            }
        };

        if !callable.unify_generic_args(self, expr, *generic_args, call_span.clone().generic_args())
        {
            return ExprProp::invalid(self.db);
        }

        if !callable.callable_def.is_method(self.db) {
            let diag = BodyDiag::NotAMethod {
                span: call_span,
                receiver_ty: receiver_prop.ty,
                func_name: method_name,
                func_ty,
            };
            self.push_diag(diag);
            return ExprProp::invalid(self.db);
        }

        // The methods take no arguments; a call with any is checked as usual,
        // which reports them.
        if let Some(Shape::Sum { ty, payload, .. }) = &receiver_prop.shape
            && args.is_empty()
            && let Some(op) = self.sum_shape_op(callable.callable_def())
        {
            let (sum_ty, payload) = (*ty, (**payload).clone());
            return self.check_sum_shape_op(expr, *receiver, sum_ty, payload, callable, op);
        }

        if let Some(kind) = self
            .code_region_intrinsic_kind(callable.callable_def())
            .or_else(|| self.code_region_method_kind(selected_receiver_ty, method_name))
            && args.len() == 1
        {
            return self.check_code_region_intrinsic(
                expr,
                &mut callable,
                args,
                kind,
                Some((*receiver, receiver_prop.clone())),
                None,
            );
        }

        let literal_ty = receiver_prop.ty;
        callable.check_args(
            self,
            expr,
            args,
            call_span.clone().args(),
            Some((*receiver, receiver_prop)),
            args_typed,
        );

        callable.process_constraints(self, expr, call_span.method_name().into());
        self.check_callable_effects(expr, &mut callable);
        self.finish_literal_call(expr, callable, either_way.then_some(literal_ty))
    }

    /// Registers a checked call, as `finish_call` does. A result that is the same
    /// whichever type the open literal `literal` takes is known now; the
    /// projection keeps it consistent with the type chosen.
    fn finish_literal_call(
        &mut self,
        expr: ExprId,
        callable: Callable<'db>,
        literal: Option<TyId<'db>>,
    ) -> ExprProp<'db> {
        let known =
            literal.and_then(|literal| self.literal_result_known_either_way(&callable, literal));
        let mut prop = self.finish_call(expr, callable);
        if let Some(known) = known
            && !prop.ty.has_invalid(self.db)
        {
            self.env.register_type_equality(super::env::TypeEquality {
                actual: prop.ty,
                expected: known,
                span: expr.span(self.body()).into(),
            });
            prop.ty = known;
        }
        prop
    }

    /// Registers a checked call and types its result. A projection's result
    /// is a place granted by the call's session; its shape says which parts
    /// are accesses.
    pub(super) fn finish_call(&mut self, expr: ExprId, callable: Callable<'db>) -> ExprProp<'db> {
        let Ok(require_mut) = self.confirm_projection(expr, &callable) else {
            return ExprProp::invalid(self.db);
        };
        self.check_drop_call(expr, callable.callable_def());
        let ret_ty = callable.ret_ty(self.db);
        let ret_ty = self.normalize_ty(ret_ty);
        // black_box returns its argument type. Diagnose known non-scalar
        // arguments here, while the source call span is still available.
        if let CallableDef::Func(func) = callable.callable_def()
            && Some(func)
                == resolve_lib_func_path(self.db, self.env.scope(), "core::hint::black_box")
            && (ret_ty.is_array(self.db)
                || ret_ty.is_tuple(self.db)
                || ret_ty.adt_ref(self.db).is_some()
                || ret_ty.as_ptr(self.db).is_some())
        {
            self.push_diag(BodyDiag::BlackBoxNonScalar {
                primary: expr.span(self.body()).into(),
                ty: ret_ty,
            });
            return ExprProp::invalid(self.db);
        }
        self.report_instantiated_const_fault(&callable, ret_ty, expr);
        let result = self.call_result(&callable, ret_ty);
        if let Some(kind) = self.const_intrinsic_kind(callable.callable_def()) {
            if !self.check_and_register_const_intrinsic(expr, callable, kind) {
                return ExprProp::invalid(self.db);
            }
        } else {
            self.env.register_semantic_call(expr, callable);
            if require_mut && self.select_mut_call(expr, result.clone()) {
                return self
                    .env
                    .typed_expr(expr)
                    .expect("the selected call has a result");
            }
        }
        result
    }

    pub(super) fn call_result(
        &mut self,
        callable: &Callable<'db>,
        ret_ty: TyId<'db>,
    ) -> ExprProp<'db> {
        let shape = callable
            .ret_shape(self.db)
            .map(|shape| shape.map_tys(self.db, &mut |ty| self.normalize_ty(ty)));
        ExprProp {
            is_mut: matches!(shape, None | Some(Shape::Access(BorrowKind::Mut, _))),
            shape,
            ..ExprProp::new(ret_ty, true)
        }
    }

    /// `Drop::drop` runs only where the compiler destroys a value.
    fn check_drop_call(&mut self, expr: ExprId, callee: CallableDef<'db>) {
        let CallableDef::Func(func) = callee else {
            return;
        };
        let trait_ = func.containing_trait(self.db).or_else(|| {
            lower_impl_trait(self.db, func.containing_impl_trait(self.db)?)
                .map(|implementor| implementor.trait_def(self.db))
        });
        if trait_.is_some()
            && trait_ == resolve_core_trait(self.db, self.env.scope(), &["ops", "Drop"])
        {
            self.push_diag(BodyDiag::DropCalledDirectly {
                primary: expr.span(self.body()).into(),
            });
        }
    }

    fn try_check_dynamic_type_app(
        &mut self,
        expr: ExprId,
        path: PathId<'db>,
        path_span: crate::span::path::LazyPathSpan<'db>,
        path_expr_span: crate::span::expr::LazyPathExprSpan<'db>,
    ) -> Option<ExprProp<'db>> {
        use super::{TypeConstructArg, TypeConstructLowering};
        use crate::hir_def::GenericArg;

        let bindings = TypeOperands { tc: self }.application(path)?;

        let head_path = path.strip_generic_args(self.db);
        let mut lowering_cx = self.operand_lowering_context().recording_resolutions();
        lowering_cx.constructor_head = Some((head_path, ConstructorUse::DynamicApplication));
        let head_res = self
            .resolve_path(
                head_path,
                PathUse::ConstructorHead,
                path_span.clone(),
                path_expr_span.clone().into(),
                BodyPathSite::Expr(self.body(), expr),
                &lowering_cx,
            )
            .ok()?;
        use super::TypeConstructor;
        let (base, mut cur_kind, head_ty) = match &head_res {
            PathRes::Ty(ty) => {
                if ty.const_ty_ty(self.db).is_some() || ty.applicable_ty(self.db).is_none() {
                    return None;
                }
                (TypeConstructor::Base(*ty), ty.kind(self.db).clone(), *ty)
            }
            PathRes::TyAlias(alias, ty, ..) => {
                let kind =
                    crate::analysis::ty::ty_def::kind_from_params(self.db, alias.params(self.db));
                (TypeConstructor::Alias(alias.clone()), kind, *ty)
            }
            _ => return None,
        };
        let head_formed = lowering_cx.take_formed_types();
        let head_alias_apps = lowering_cx.take_formed_alias_apps();
        let (mut formed_types, mut formed_alias_apps) =
            crate::analysis::ty::ty_lower::LoweredTypePaths {
                ty: head_ty,
                resolutions: lowering_cx.into_resolutions(),
                formed_types: head_formed,
                formed_alias_apps: head_alias_apps,
            }
            .into_template_obligations(self.db);
        let mut args = Vec::with_capacity(bindings.len());
        for ((arg, arg_span), binding) in
            crate::analysis::ty::ty_error::path_generic_args(self.db, path, path_span).zip(bindings)
        {
            let (param_kind, expected_const_ty, next_kind) = match &cur_kind {
                crate::analysis::ty::ty_def::Kind::Abs(pair) => {
                    (Some(pair.0.clone()), None, pair.1.clone())
                }
                crate::analysis::ty::ty_def::Kind::ConstAbs(pair) => {
                    (None, Some(pair.0.ty()), pair.1.clone())
                }
                _ => return None,
            };
            if let Some(binding) = binding {
                let binding_ty = self
                    .env
                    .lookup_binding_ty(&binding)
                    .fold_with(self.db, &mut self.table);
                if self.env.binding_is_capture(binding) {
                    self.env.record_capture(binding, binding_ty);
                }
                let expected_arg_ty = if let Some(const_ty) = expected_const_ty {
                    const_ty
                } else if let Some(ref k) = param_kind {
                    TyId::type_of_kind(self.db, k.clone())
                } else {
                    TyId::type_ty(self.db)
                };
                let _ = self.unify_ty(
                    (expr, ExprProp::new(binding_ty, false)),
                    binding_ty,
                    expected_arg_ty,
                );
                cur_kind = next_kind;
                args.push(TypeConstructArg::Local(binding));
                continue;
            }
            let (lowered, arg_formed, arg_alias_apps) = match arg {
                GenericArg::Type(ty_arg) => {
                    let operand_cx = self.operand_lowering_context().recording_resolutions();
                    let lowered = crate::analysis::ty::ty_lower::lower_type_arg(
                        self.db,
                        ty_arg.ty,
                        self.env.scope(),
                        self.env.assumptions(),
                        &operand_cx,
                    );
                    self.env
                        .const_dependencies
                        .extend(operand_cx.take_const_dependencies());
                    let arg_formed = operand_cx.take_formed_types();
                    let arg_alias_apps = operand_cx.take_formed_alias_apps();
                    let (arg_formed, arg_alias_apps) =
                        crate::analysis::ty::ty_lower::LoweredTypePaths {
                            ty: lowered,
                            resolutions: operand_cx.into_resolutions(),
                            formed_types: arg_formed,
                            formed_alias_apps: arg_alias_apps,
                        }
                        .into_template_obligations(self.db);
                    (lowered, arg_formed, arg_alias_apps)
                }
                GenericArg::Const(const_arg) => {
                    let const_ty = const_arg.value.to_opt().map_or_else(
                        || ConstTyId::invalid(self.db, InvalidCause::ParseError),
                        |body| ConstTyId::from_body(self.db, body, expected_const_ty, None),
                    );
                    (TyId::const_ty(self.db, const_ty), Vec::new(), Vec::new())
                }
                _ => return None,
            };
            let lowered = lowered
                .check_argument_const(self.db, expected_const_ty, true)
                .unwrap_or_else(|failure| TyId::invalid(self.db, failure.into_cause()));
            let cause = lowered.invalid_cause(self.db).or_else(|| {
                let expected = param_kind?;
                (!expected.does_match(lowered.kind(self.db))).then_some(
                    InvalidCause::KindMismatch {
                        expected: Some(expected),
                        given: lowered,
                    },
                )
            });
            if let Some(cause) = cause {
                let diag = diag_from_invalid_cause(arg_span.into(), &cause)?;
                self.push_diag(diag);
                return Some(ExprProp::invalid(self.db));
            }
            if expected_const_ty.is_none() {
                let shape = lowered.runtime_shape(self.db, self.env.assumptions());
                if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable {
                    self.push_diag(TyDiagCollection::from(
                        crate::analysis::ty::diagnostics::TyLowerDiag::CompileTimeOnlyType {
                            shape,
                            span: path_expr_span.clone().into(),
                            ty: lowered,
                            position: "a `Type` value",
                        },
                    ));
                    return Some(ExprProp::invalid(self.db));
                }
            }
            formed_types.extend(arg_formed);
            formed_alias_apps.extend(arg_alias_apps);
            cur_kind = next_kind;
            args.push(TypeConstructArg::Static(lowered));
        }

        // Alias instantiation fills defaults or rejects missing parameters.
        if let TypeConstructor::Alias(alias) = &base {
            let target = alias.alias_to(self.db).instantiate_identity();
            cur_kind = target.kind(self.db).clone();
        } else if let TypeConstructor::Base(ty) = &base {
            let (adt_base, prefix_args) = ty.decompose_ty_app(self.db);
            if let TyData::TyBase(TyBase::Adt(adt)) = adt_base.data(self.db) {
                // Only count defaults here. CTFE substitutes the actual local values.
                let params = adt.param_set(self.db).params(self.db);
                let owner = adt.as_generic_param_owner(self.db);
                let mut supplied = prefix_args.len() + args.len();
                while supplied < params.len()
                    && matches!(
                        crate::analysis::ty::generic_defaults::generic_default(
                            self.db, owner, supplied
                        ),
                        Ok(Some(_))
                    )
                {
                    supplied += 1;
                }
                if supplied > prefix_args.len() + args.len() {
                    cur_kind =
                        crate::analysis::ty::ty_def::kind_from_params(self.db, &params[supplied..]);
                }
            }
        }
        let mut seen_formed = rustc_hash::FxHashSet::default();
        formed_types.retain(|&ty| seen_formed.insert(ty));
        let mut seen_alias_apps = rustc_hash::FxHashSet::default();
        formed_alias_apps.retain(|app| seen_alias_apps.insert(app.clone()));
        self.env.register_type_construct_lowering(
            expr,
            TypeConstructLowering::Apply {
                base,
                args,
                formed_types,
                formed_alias_apps,
            },
        );
        let result_ty = TyId::type_of_kind(self.db, cur_kind);
        Some(ExprProp::new(result_ty, true))
    }

    fn expected_type_value_kind(&mut self, expected: TyId<'db>) -> Option<Kind<'db>> {
        expected
            .fold_with(self.db, &mut self.table)
            .is_type_val(self.db)
            .or_else(|| (self.reflected_type_input == Some(expected)).then_some(Kind::Star))
    }

    fn check_path(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let Expr::Path(path) = expr_data else {
            unreachable!()
        };

        let Partial::Present(path) = path else {
            return ExprProp::invalid(self.db);
        };
        let path = *path;

        let path_expr_span = expr.span(self.body()).into_path_expr();
        let path_span = path_expr_span.clone().path();

        let is_call_callee = self.env.parent_expr().is_some_and(|parent| {
            matches!(
                self.body().exprs(self.db)[parent],
                Partial::Present(Expr::Call(callee, _)) if callee == expr
            )
        });

        let idx = path.segment_index(self.db);
        let generic_args = path.generic_args(self.db);
        let generic_args_span = path_span.clone().segment(idx).generic_args();
        let mut lowering_cx = self.operand_lowering_context();
        if !is_call_callee
            && let Some(prop) = self.try_check_dynamic_type_app(
                expr,
                path,
                path_span.clone(),
                path_expr_span.clone(),
            )
        {
            return prop;
        }
        let unify_generic_args = |tc: &mut Self, callable: &mut Callable<'db>| {
            callable.unify_generic_args(tc, expr, generic_args, generic_args_span.clone())
        };

        let direct_type_hole_expect = self
            .direct_type_quote_hole
            .and_then(|(hole_expr, expect)| (hole_expr == expr).then_some(expect));
        let in_reflect_context =
            direct_type_hole_expect.is_some() || self.reflected_type_input == Some(expected);
        let expected_type_kind = if is_call_callee {
            None
        } else {
            self.expected_type_value_kind(expected)
                .or_else(|| direct_type_hole_expect.map(|_| Kind::Star))
        };
        if let Some(kind) = &expected_type_kind
            && !generic_args.is_given(self.db)
            && !path.is_self_ty(self.db)
            && matches!(
                path.kind(self.db),
                PathKind::Ident { .. }
                    | PathKind::BoundItem {
                        exact_constructor: false,
                        ..
                    }
            )
        {
            let usage =
                if direct_type_hole_expect == Some(crate::core::meta::QuoteHoleExpect::TypeHead) {
                    ConstructorUse::QuotedApplication
                } else {
                    ConstructorUse::TypeValue(kind.clone())
                };
            lowering_cx.constructor_head = Some((path, usage));
        }
        let res = if path.is_bare_ident(self.db) {
            let ident_span: DynLazySpan<'db> = path_expr_span.clone().into();
            let expected_kind = if is_call_callee {
                ExpectedPathKind::Function
            } else {
                ExpectedPathKind::Value
            };
            resolve_ident_expr(
                self.db,
                &self.env,
                path,
                path_span.clone(),
                ident_span,
                expected_kind,
                &lowering_cx,
            )
        } else {
            let usage = if in_reflect_context
                || matches!(expected_type_kind, Some(Kind::Abs(_) | Kind::ConstAbs(_)))
            {
                PathUse::TypeValue
            } else {
                PathUse::Value
            };
            match self.resolve_path(
                path,
                usage,
                path_span.clone(),
                path_expr_span.clone().into(),
                BodyPathSite::Expr(self.body(), expr),
                &lowering_cx,
            ) {
                Ok(r) => ResolvedPathInBody::Reso(r),
                Err(err) => {
                    let expected_kind = if is_call_callee {
                        ExpectedPathKind::Function
                    } else {
                        ExpectedPathKind::Value
                    };

                    if let Some(diag) =
                        err.into_diag(self.db, path, path_span.clone(), expected_kind)
                    {
                        self.push_diag(diag)
                    }
                    ResolvedPathInBody::Invalid
                }
            }
        };
        match res {
            ResolvedPathInBody::Binding(binding) => {
                let ty = self
                    .env
                    .lookup_binding_ty(&binding)
                    .fold_with(self.db, &mut self.table);
                let ty = self.normalize_ty(ty);
                let access = self.env.binding_access(&binding);
                // Captured bindings are fields of the closure's environment.
                let captured = self.env.binding_is_capture(binding);
                if captured {
                    if matches!(binding, LocalBinding::EffectParam { .. }) {
                        return self.capture_effect(binding);
                    }
                    // A value of an opaque shape is only passed on, never
                    // copied into a closure.
                    if let Some(Shape::Opaque(shape)) = self.env.param_product(&binding) {
                        let shape = *shape;
                        self.env.reject_expr_for_lowering(expr);
                        self.push_diag(BodyDiag::OpaqueShapeBound {
                            primary: path_expr_span.clone().into(),
                            shape,
                        });
                    }
                    // A known product's accesses are captured as any access
                    // is. An access's type still being inferred is checked
                    // once it is known.
                    let is_access = access.is_some()
                        || self.env.param_product(&binding).is_some_and(|shape| {
                            !matches!(shape, Shape::Opaque(_)) && shape.has_access()
                        });
                    if is_access && ty.has_var(self.db) {
                        self.env.record_access_capture(expr, binding, ty);
                    } else if is_access && !self.ty_is_copy(ty) {
                        self.env.reject_expr_for_lowering(expr);
                        self.push_diag(BodyDiag::AccessCapture {
                            primary: path_expr_span.into(),
                            name: binding.binding_name(&self.env),
                        });
                    }
                    self.env.record_capture(binding, ty);
                    self.env.record_capture_place(expr);
                }
                // A product parameter of one access part is that access.
                let access = access.or(match self.env.param_product(&binding) {
                    Some(Shape::Access(BorrowKind::Mut, _)) => Some(BindingAccess::Mut),
                    Some(Shape::Access(BorrowKind::Ref, _)) => Some(BindingAccess::Ref),
                    _ => None,
                });
                let is_mut = !captured && access.map_or(binding.is_mut(), BindingAccess::is_mut);
                ExprProp {
                    binding: Some(binding),
                    borrow_provider: self.concrete_borrow_provider_for_binding(binding),
                    // A product parameter is the accesses its parts grant;
                    // a closure's copy of a tuple of them is a value.
                    shape: self
                        .env
                        .param_product(&binding)
                        .filter(|shape| !captured || !matches!(shape, Shape::Tuple(_)))
                        .cloned(),
                    ..ExprProp::new(ty, is_mut)
                }
            }
            ResolvedPathInBody::PendingDependency(module) => {
                self.defer_path(path, module);
                ExprProp::new(
                    TyId::invalid(
                        self.db,
                        InvalidCause::PendingDependency(
                            crate::analysis::ty::trait_resolution::PendingReason::GeneratedModule,
                            Some(module),
                        ),
                    ),
                    true,
                )
            }
            ResolvedPathInBody::NewBinding(ident) => {
                let diag = match self.env.owner() {
                    // A field whose layout failed has reported its own error.
                    BodyOwner::ContractRecvArm { contract, .. }
                    | BodyOwner::ContractInit { contract }
                        if contract
                            .storage_layout(self.db)
                            .field_errors(&ident)
                            .is_some() =>
                    {
                        None
                    }
                    BodyOwner::ContractRecvArm { contract, .. }
                        if contract.fields(self.db).contains_key(&ident) =>
                    {
                        Some(BodyDiag::ContractFieldNotInUses {
                            primary: path_expr_span.into(),
                            field: ident,
                        })
                    }
                    _ => {
                        let assoc_fn = enclosing_assoc_fn(self.db, self.body(), ident);
                        Some(BodyDiag::UndefinedVariable(
                            path_expr_span.into(),
                            ident,
                            assoc_fn,
                        ))
                    }
                };
                if let Some(diag) = diag {
                    self.push_diag(diag);
                }

                ExprProp::invalid(self.db)
            }
            ResolvedPathInBody::Diag(diag) => {
                self.push_diag(diag);
                ExprProp::invalid(self.db)
            }
            ResolvedPathInBody::Invalid => ExprProp::invalid(self.db),

            ResolvedPathInBody::Reso(reso) => match reso {
                PathRes::Ty(ty) | PathRes::TyAlias(_, ty, _) => {
                    if let Some(reason) = crate::analysis::ty::visitor::pending_reason(self.db, ty)
                    {
                        self.env.defer_for(reason);
                    }
                    if let Some(const_ty_ty) = ty.const_ty_ty(self.db) {
                        self.env
                            .register_value_path_ref(expr, ValuePathRef::TypeConst(ty));
                        ExprProp::new(self.table.instantiate_to_term(const_ty_ty), true)
                    } else if let Some(expected_kind) = expected_type_kind {
                        let shape = ty.runtime_shape(self.db, self.env.assumptions());
                        if shape != crate::analysis::ty::adt_def::RuntimeShape::Representable {
                            self.push_diag(TyDiagCollection::from(
                                crate::analysis::ty::diagnostics::TyLowerDiag::CompileTimeOnlyType { shape,
                                    span: path_expr_span.clone().into(),
                                    ty,
                                    position: "a `Type` value",
                                },
                            ));
                            return ExprProp::invalid(self.db);
                        }
                        let actual_ty = if ty.has_invalid(self.db) {
                            TyId::type_of_kind(self.db, expected_kind)
                        } else if direct_type_hole_expect.is_some() && expected_kind == Kind::Star {
                            TyId::type_ty(self.db)
                        } else {
                            TyId::type_of_kind(self.db, ty.kind(self.db).clone())
                        };
                        let value = if in_reflect_context
                            && actual_ty == TyId::type_ty(self.db)
                            && !ty.is_star_kind(self.db)
                        {
                            ValuePathRef::ReflectedType(ty)
                        } else {
                            ValuePathRef::TypeValue(ty)
                        };
                        self.env.register_value_path_ref(expr, value);
                        ExprProp::new(actual_ty, true)
                    } else if matches!(reso, PathRes::Ty(_))
                        && let Some(ctor_ty) = ty.tuple_struct_ctor_ty(self.db)
                    {
                        if !self.check_carry_construction(ty, path_expr_span.clone().into())
                            || !self.check_tuple_struct_fields_visible(
                                ty,
                                path_expr_span.clone().into(),
                            )
                        {
                            return ExprProp::invalid(self.db);
                        }
                        self.env
                            .register_value_path_ref(expr, ValuePathRef::FunctionItem);
                        ExprProp::new(self.instantiate_to_term(ctor_ty), true)
                    } else if ty.has_invalid(self.db) {
                        // Guards already-invalid instantiations in value position so they
                        // report their const-eval fault instead of a spurious `NotValue`.
                        if first_invalid_ty_cause(self.db, ty)
                            .is_some_and(|cause| cause.const_eval_fault().is_some())
                            && let Some(diag) =
                                emit_invalid_ty_error(self.db, ty, path_expr_span.clone().into())
                        {
                            self.push_diag(diag);
                        }
                        ExprProp::invalid(self.db)
                    } else {
                        let diag = if ty.is_struct(self.db) {
                            let record_like = RecordLike::from_ty(ty);
                            BodyDiag::unit_variant_expected(
                                self.db,
                                path_expr_span.clone().into(),
                                Some(record_like),
                            )
                        } else {
                            BodyDiag::NotValue {
                                primary: path_expr_span.clone().into(),
                                given: Either::Right(ty),
                            }
                        };
                        self.push_diag(diag);

                        ExprProp::invalid(self.db)
                    }
                }
                PathRes::Func(ty) => {
                    let ty = self.instantiate_to_term(ty);
                    let mut callable =
                        Callable::new(self.db, ty, expr.span(self.body()).into(), None)
                            .expect("function item path should resolve to callable");
                    if !unify_generic_args(self, &mut callable) {
                        return ExprProp::invalid(self.db);
                    }
                    // A call reports a direct `Drop::drop` as it finishes.
                    if !is_call_callee {
                        self.check_drop_call(expr, callable.callable_def);
                    }

                    self.env
                        .register_value_path_ref(expr, ValuePathRef::FunctionItem);
                    ExprProp::new(callable.ty(self.db), true)
                }
                PathRes::Trait(trait_) => {
                    let diag = BodyDiag::NotValue {
                        primary: path_expr_span.clone().into(),
                        given: Either::Left(trait_.def(self.db).into()),
                    };
                    self.push_diag(diag);
                    ExprProp::invalid(self.db)
                }
                PathRes::EnumVariant(variant) => {
                    let kind = variant.kind(self.db);
                    if !matches!(kind, VariantKind::Record(_))
                        && !self.check_carry_construction(variant.ty, path_expr_span.clone().into())
                    {
                        return ExprProp::invalid(self.db);
                    }
                    let ty = match kind {
                        VariantKind::Unit => {
                            self.env
                                .register_value_path_ref(expr, ValuePathRef::UnitVariant(variant));
                            variant.ty
                        }
                        VariantKind::Tuple(_) => {
                            self.env
                                .register_value_path_ref(expr, ValuePathRef::FunctionItem);
                            let ty = variant.constructor_func_ty(self.db).unwrap();
                            self.instantiate_to_term(ty)
                        }
                        VariantKind::Record(_) => {
                            let record_like = RecordLike::from_variant(variant);
                            let diag = BodyDiag::unit_variant_expected(
                                self.db,
                                expr.span(self.body()).into(),
                                Some(record_like),
                            );
                            self.push_diag(diag);

                            TyId::invalid(self.db, InvalidCause::Other)
                        }
                    };

                    ExprProp::new(self.instantiate_to_term(ty), true)
                }
                PathRes::Const(const_def, ty) => {
                    self.env
                        .register_const_ref(expr, ConstRef::Const(const_def));
                    ExprProp::new(ty, true)
                }
                PathRes::Method(receiver_ty, candidate) => {
                    if let Some(name) = path.ident(self.db).to_opt() {
                        crate::core::generation::record_method_fallback(
                            self.db,
                            self.body(),
                            expr,
                            name,
                        );
                    }
                    let canonical_r_ty = Canonicalized::new(self.db, receiver_ty);
                    let (method_ty, trait_inst) = match candidate {
                        MethodCandidate::InherentMethod(cand) => (
                            self.extract_inherent_method_to_term(cand, receiver_ty),
                            None,
                        ),
                        MethodCandidate::TraitMethod(cand)
                        | MethodCandidate::NeedsConfirmation(cand) => {
                            let inst = canonical_r_ty.extract_solution(&mut self.table, cand.inst);
                            let inst = if inst
                                .self_ty(self.db)
                                .kind(self.db)
                                .does_match(receiver_ty.kind(self.db))
                            {
                                let mut args = inst.args(self.db).to_vec();
                                if let Some(self_arg) = args.first_mut() {
                                    *self_arg = receiver_ty;
                                }
                                TraitInstId::new(
                                    self.db,
                                    inst.def(self.db),
                                    args,
                                    inst.assoc_type_bindings(self.db).clone(),
                                    inst.mode(self.db),
                                )
                            } else {
                                inst
                            };
                            if matches!(candidate, MethodCandidate::NeedsConfirmation(_)) {
                                self.env.register_trait_obligation(TraitObligation {
                                    goal: inst,
                                    origin: TraitObligationOrigin::GenericConfirmation,
                                    span: path_expr_span.clone().into(),
                                });
                            }
                            let method_ty = if cand.method.is_method(self.db) {
                                self.instantiate_trait_method_to_term(
                                    cand.method,
                                    receiver_ty,
                                    inst,
                                )
                            } else {
                                self.instantiate_trait_assoc_fn_to_term(
                                    cand.method.as_callable(self.db).unwrap(),
                                    inst,
                                )
                            };
                            (method_ty, Some(inst))
                        }
                    };

                    let mut callable = Callable::new(
                        self.db,
                        method_ty,
                        expr.span(self.body()).into(),
                        trait_inst,
                    )
                    .expect("method path should resolve to callable");

                    if !unify_generic_args(self, &mut callable) {
                        return ExprProp::invalid(self.db);
                    }

                    let method_ty = callable.ty(self.db);
                    if !is_call_callee {
                        self.check_drop_call(expr, callable.callable_def());
                    }
                    self.env.register_callable(expr, callable);
                    self.env
                        .register_value_path_ref(expr, ValuePathRef::FunctionItem);
                    ExprProp::new(method_ty, true)
                }
                PathRes::TraitMethod(trait_inst, method) => {
                    if let Some(existing) = self.env.callable_expr(expr) {
                        return ExprProp::new(existing.ty(self.db), true);
                    }

                    let inst = if matches!(
                        trait_inst.self_ty(self.db).data(self.db),
                        TyData::TyParam(param) if param.is_trait_self()
                    ) {
                        let new_self = self.table.new_var_from_param(trait_inst.self_ty(self.db));
                        self.trait_inst_with_self(trait_inst, new_self)
                    } else {
                        trait_inst
                    };

                    if let Some(trait_path) = path.parent(self.db)
                        && matches!(trait_path.kind(self.db), PathKind::Ident { .. })
                    {
                        let mut formed = Vec::new();
                        let explicit = explicit_trait_path_arg_count(self.db, trait_path);
                        visit_trait_default_types(self.db, inst, explicit, |ty| {
                            if ty.flags(self.db).intersects(
                                TyFlags::HAS_FAMILY | TyFlags::HAS_PROJECTION | TyFlags::HAS_VAR,
                            ) {
                                formed.push(ty);
                            }
                        });
                        let site = BodyPathSite::Expr(self.body(), expr);
                        self.env.register_path_formed_types(site, formed);
                    }

                    self.env.register_trait_obligation(TraitObligation {
                        goal: inst,
                        origin: TraitObligationOrigin::GenericConfirmation,
                        span: path_expr_span.clone().into(),
                    });

                    let func_ty = self.instantiate_trait_assoc_fn_to_term(
                        method.as_callable(self.db).unwrap(),
                        inst,
                    );

                    let mut callable =
                        Callable::new(self.db, func_ty, expr.span(self.body()).into(), Some(inst))
                            .expect("trait method path should resolve to callable");

                    if !unify_generic_args(self, &mut callable) {
                        return ExprProp::invalid(self.db);
                    }

                    let func_ty = callable.ty(self.db);
                    if !is_call_callee {
                        self.check_drop_call(expr, callable.callable_def());
                    }
                    self.env.register_callable(expr, callable);
                    self.env
                        .register_value_path_ref(expr, ValuePathRef::FunctionItem);
                    ExprProp::new(func_ty, true)
                }
                PathRes::TraitConst(recv_ty, inst, name) => {
                    let mut args = inst.args(self.db).clone();
                    if let Some(self_arg) = args.first_mut() {
                        *self_arg = recv_ty;
                    }
                    let inst = TraitInstId::new(
                        self.db,
                        inst.def(self.db),
                        args,
                        inst.assoc_type_bindings(self.db).clone(),
                        inst.mode(self.db),
                    );

                    let resolution = (!super::trait_const_goal_has_foreign_params(
                        self.db,
                        inst,
                        self.env.scope(),
                    ))
                    .then(|| {
                        is_goal_satisfiable(
                            self.db,
                            TraitSolveCx::new(self.db, self.env.scope())
                                .with_assumptions(self.env.assumptions()),
                            inst,
                        )
                    });
                    if let Some(GoalSatisfiability::PendingDependency(reason)) = resolution {
                        self.env.defer_for(reason);
                    }
                    if matches!(resolution, Some(GoalSatisfiability::UnSat(_))) {
                        self.push_diag(TyDiagCollection::from(
                            TraitConstraintDiag::TraitBoundNotSat {
                                span: path_expr_span.clone().into(),
                                primary_goal: inst,
                                unsat_subgoal: None,
                                required_by: None,
                            },
                        ));
                        return ExprProp::invalid(self.db);
                    }

                    self.env.register_const_ref(
                        expr,
                        ConstRef::TraitConst {
                            use_: AssocConstUse::new(
                                self.env.scope(),
                                self.env.assumptions(),
                                inst,
                                name,
                            ),
                            evidence: None,
                            bound_evidence: None,
                        },
                    );
                    // Look up the associated const's declared type in the trait and
                    // instantiate it with the trait instance's args (including Self).
                    let trait_ = inst.def(self.db);
                    if let Some(const_view) = trait_.const_(self.db, name)
                        && let Some(ty_binder) = const_view.ty_binder(self.db)
                    {
                        // Instantiate with the concrete args of the trait instance
                        let instantiated = ty_binder.instantiate(self.db, inst.args(self.db));
                        let ty = self.table.instantiate_to_term(instantiated);

                        ExprProp::new(ty, true)
                    } else {
                        // Fallback to invalid type if the declaration isn't found
                        ExprProp::invalid(self.db)
                    }
                }
                PathRes::InherentConst(recv_ty, impl_, name) => {
                    if let Some(ty) = self.check_inherent_const(
                        impl_,
                        recv_ty,
                        name,
                        path_expr_span.clone().into(),
                    ) {
                        self.env.register_const_ref(
                            expr,
                            ConstRef::InherentConst(InherentConstUse::new(
                                self.env.scope(),
                                self.env.assumptions(),
                                impl_,
                                recv_ty,
                                name,
                            )),
                        );
                        ExprProp::new(ty, true)
                    } else {
                        ExprProp::invalid(self.db)
                    }
                }
                PathRes::Mod(scope) => {
                    let diag = BodyDiag::NotValue {
                        primary: path_expr_span.clone().into(),
                        given: Either::Left(scope.item()),
                    };
                    self.push_diag(diag);
                    ExprProp::invalid(self.db)
                }
                PathRes::FuncParam(..) => {
                    // An anonymous const body can see the declaration's scope,
                    // but does not have its runtime parameter bindings.
                    self.push_diag(BodyDiag::RuntimeParameterInConst {
                        primary: path_expr_span.clone().into(),
                        path,
                    });
                    ExprProp::invalid(self.db)
                }
            },
        }
    }

    fn check_record_init(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let Expr::RecordInit(path, ..) = expr_data else {
            unreachable!()
        };
        let span = expr.span(self.body()).into_record_init_expr();

        let Partial::Present(path) = path else {
            return ExprProp::invalid(self.db);
        };

        let path_span = span.clone().path();
        let lowering_cx = self.operand_lowering_context();
        let reso = match self.resolve_path(
            *path,
            PathUse::Value,
            path_span.clone(),
            span.clone().into(),
            BodyPathSite::Expr(self.body(), expr),
            &lowering_cx,
        ) {
            Ok(reso) => reso,
            Err(err) => {
                if let Some(diag) =
                    err.into_diag(self.db, *path, path_span, ExpectedPathKind::Record)
                {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
        };

        match reso {
            PathRes::Ty(original) | PathRes::TyAlias(_, original, _) => {
                let ty = self.normalize_nominal_receiver(original);
                if ty.has_invalid(self.db) && original.contains_type_eval(self.db) {
                    if let Some(diag) = emit_invalid_ty_error(self.db, ty, span.path().into()) {
                        self.push_diag(diag);
                    }
                    return ExprProp::invalid(self.db);
                }
                // Use the expected type to constrain the record's generic args
                // before checking fields.
                let snapshot = self.snapshot_state();
                let ty = if self.table.unify(ty, expected).is_ok() {
                    self.commit_state(snapshot);
                    self.canonical_nominal_ty_from_expected(ty, expected)
                } else {
                    self.rollback_state(snapshot);
                    ty.fold_with(self.db, &mut self.table)
                };

                let record_like = RecordLike::from_ty(ty);
                if record_like.is_record(self.db) {
                    if !self.check_carry_construction(ty, span.path().into()) {
                        return ExprProp::invalid(self.db);
                    }
                    self.env
                        .register_record_init_lowering(expr, RecordInitLowering::Struct);
                    self.check_record_init_fields(&record_like, expr);
                    ExprProp::new(ty, true)
                } else {
                    let diag =
                        BodyDiag::record_expected(self.db, span.path().into(), Some(record_like));
                    self.push_diag(diag);
                    ExprProp::invalid(self.db)
                }
            }

            PathRes::Func(ty)
            | PathRes::Const(_, ty)
            | PathRes::TraitConst(ty, ..)
            | PathRes::InherentConst(ty, ..) => {
                let record_like = RecordLike::from_ty(ty);
                let diag =
                    BodyDiag::record_expected(self.db, span.path().into(), Some(record_like));
                self.push_diag(diag);
                ExprProp::invalid(self.db)
            }
            PathRes::TraitMethod(..) | PathRes::Method(..) | PathRes::FuncParam(..) => {
                let diag = BodyDiag::record_expected(self.db, span.path().into(), None);
                self.push_diag(diag);
                ExprProp::invalid(self.db)
            }

            PathRes::EnumVariant(variant) => {
                // Constrain the variant type with the expected type before
                // checking fields (same rationale as record inits).
                let resolved_ty = variant.ty;
                let snapshot = self.snapshot_state();
                let ty = if self.table.unify(resolved_ty, expected).is_ok() {
                    self.commit_state(snapshot);
                    self.canonical_nominal_ty_from_expected(resolved_ty, expected)
                } else {
                    self.rollback_state(snapshot);
                    resolved_ty.fold_with(self.db, &mut self.table)
                };
                let variant = crate::analysis::name_resolution::ResolvedVariant { ty, ..variant };

                let record_like = RecordLike::from_variant(variant);
                if record_like.is_record(self.db) {
                    if !self.check_carry_construction(variant.ty, span.path().into()) {
                        return ExprProp::invalid(self.db);
                    }
                    self.env.register_record_init_lowering(
                        expr,
                        RecordInitLowering::EnumVariant(variant),
                    );
                    self.check_record_init_fields(&record_like, expr);
                    ExprProp::new(ty, true)
                } else {
                    let diag = BodyDiag::record_expected(self.db, span.path().into(), None);
                    self.push_diag(diag);

                    ExprProp::invalid(self.db)
                }
            }
            PathRes::Mod(scope) => {
                let diag = BodyDiag::NotValue {
                    primary: span.into(),
                    given: Either::Left(scope.item()),
                };
                self.push_diag(diag);
                ExprProp::invalid(self.db)
            }
            PathRes::Trait(trait_) => {
                let diag = BodyDiag::NotValue {
                    primary: span.into(),
                    given: Either::Left(trait_.def(self.db).into()),
                };
                self.push_diag(diag);
                ExprProp::invalid(self.db)
            }
        }
    }

    fn check_record_init_fields(&mut self, record_like: &RecordLike<'db>, expr: ExprId) {
        let hir_db = self.db;

        let Partial::Present(Expr::RecordInit(_, fields)) = expr.data(hir_db, self.body()) else {
            unreachable!()
        };
        let span = expr.span(self.body()).into_record_init_expr().fields();

        let declared_field_count = record_like.record_field_count(hir_db);
        let mut seen_slots = declared_field_count.map(|count| vec![false; count]);
        let mut rec_checker = RecordInitChecker::new(self, record_like);
        let mut rejected = declared_field_count != Some(fields.len());

        for (i, field) in fields.iter().enumerate() {
            let label = field.label_eagerly(rec_checker.tc.db, rec_checker.tc.body());
            let field_span: DynLazySpan<'db> = span.clone().field(i).into();

            let expected = match rec_checker.feed_label(label, field_span.clone()) {
                Ok(ty) => {
                    let ty = rec_checker.tc.normalize_ty(ty);
                    rec_checker.tc.report_field_const_fault(ty, field_span);
                    if ty.has_invalid(hir_db) {
                        rejected = true;
                    }
                    if let (Some(slots), Some(label)) = (seen_slots.as_mut(), label)
                        && let Some(idx) = record_like.record_field_idx(hir_db, label)
                        && let Some(slot) = slots.get_mut(idx)
                        && !*slot
                    {
                        *slot = true;
                    } else {
                        rejected = true;
                    }
                    ty
                }
                Err(diag) => {
                    rejected = true;
                    rec_checker.tc.push_diag(diag);
                    TyId::invalid(rec_checker.tc.db, InvalidCause::Other)
                }
            };

            rec_checker.tc.check_expr(field.expr, expected);
        }

        if let Err(diag) = rec_checker.finalize(span.into(), false) {
            rejected = true;
            self.push_diag(diag);
        }
        if seen_slots.is_none_or(|slots| slots.into_iter().any(|filled| !filled)) {
            rejected = true;
        }
        if rejected {
            self.env.reject_expr_for_lowering(expr);
        }
    }

    fn check_field(&mut self, expr: ExprId, expr_data: &Expr<'db>) -> ExprProp<'db> {
        let Expr::Field(lhs, index) = expr_data else {
            unreachable!()
        };
        let Partial::Present(field) = index else {
            return ExprProp::invalid(self.db);
        };

        let lhs_ty = self.fresh_ty();
        let typed_lhs = self.check_expr(*lhs, lhs_ty);
        // The base is a place, possibly a projection's result.
        self.consume_access(*lhs);
        let lhs_place_ty = typed_lhs.ty;

        if lhs_place_ty.has_invalid(self.db) {
            return ExprProp::invalid(self.db);
        }

        if lhs_place_ty.is_ty_var(self.db) {
            self.report_type_must_be_known(lhs_place_ty, lhs.span(self.body()).into());
            return ExprProp::invalid(self.db);
        }

        if self.refuse_waiting_literal(lhs_place_ty, lhs.span(self.body()).into()) {
            return ExprProp::invalid(self.db);
        }

        if let Some(resolved_field) =
            resolve_place_field(self.db, self.env.scope(), lhs_place_ty, *field)
        {
            if let Some(crate::hir_def::body::QuoteExprInfo::FieldOwner(owner)) =
                self.body().quote_info(self.db).expressions.get(&expr)
            {
                let owner = crate::analysis::ty::ty_lower::lower_hir_ty(
                    self.db,
                    *owner,
                    self.env.scope(),
                    self.env.assumptions(),
                );
                self.equate_ty(resolved_field.base_ty, owner, expr.span(self.body()).into());
            }
            let (ty_base, ty_args) = resolved_field.base_ty.decompose_ty_app(self.db);
            // An access part of a product parameter is as writable as its
            // access.
            let part = match self.product_part_shape(*lhs) {
                Some(Shape::Tuple(parts)) => parts.into_iter().nth(resolved_field.index.into()),
                _ => None,
            };
            let is_mut = match part {
                Some(Shape::Access(kind, _)) => kind == BorrowKind::Mut,
                _ => typed_lhs.is_mut || resolved_field.implicit_deref_ty.is_some(),
            };

            // Tuple struct fields are named by their position.
            let label = match field {
                FieldIndex::Ident(label) => Some(*label),
                FieldIndex::Index(index)
                    if resolved_field.base_ty.as_tuple_struct(self.db).is_some() =>
                {
                    Some(IdentId::new(self.db, index.data(self.db).to_string()))
                }
                FieldIndex::Index(_) => None,
            };
            match label {
                Some(label) => {
                    let record_like = RecordLike::from_ty(resolved_field.base_ty);
                    if let Some(field_ty) = record_like.record_field_ty(self.db, label) {
                        if let Some(scope) = record_like.record_field_scope(self.db, label)
                            && !is_scope_visible_from(self.db, scope, self.env.scope())
                        {
                            // Check the visibility of the field.
                            let diag = PathResDiag::Invisible(
                                expr.span(self.body()).into_field_expr().accessor().into(),
                                Some(label),
                                scope.name_span(self.db),
                            );

                            self.push_diag(diag);
                            return ExprProp::invalid(self.db);
                        }
                        self.env
                            .register_resolved_field_index(expr, resolved_field.index);
                        return ExprProp::new(field_ty, is_mut);
                    }
                }

                None => {
                    if ty_base.is_tuple(self.db) {
                        self.env
                            .register_resolved_field_index(expr, resolved_field.index);
                        let ty = ty_args[usize::from(resolved_field.index)];
                        return ExprProp::new(ty, is_mut);
                    }
                }
            }
        }

        let diag = BodyDiag::AccessedFieldNotFound {
            primary: expr.span(self.body()).into(),
            given_ty: lhs_place_ty,
            index: *field,
        };
        self.push_diag(diag);

        ExprProp::invalid(self.db)
    }

    fn check_tuple(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let Expr::Tuple(elems) = expr_data else {
            unreachable!()
        };

        let expected = match self.body().quote_info(self.db).expressions.get(&expr) {
            Some(crate::hir_def::body::QuoteExprInfo::TupleConstructor(ty)) => {
                crate::analysis::ty::ty_lower::lower_hir_ty(
                    self.db,
                    *ty,
                    self.env.scope(),
                    self.env.assumptions(),
                )
            }
            _ => expected,
        };

        if self.expected_type_value_kind(expected).is_some() {
            let type_ty = TyId::type_ty(self.db);
            for elem in elems {
                self.check_expr(*elem, type_ty);
            }
            self.env
                .register_type_construct_lowering(expr, super::TypeConstructLowering::Tuple);
            return ExprProp::new(type_ty, true);
        }

        let elem_tys = match expected.decompose_ty_app(self.db) {
            (base, args) if base.is_tuple(self.db) && args.len() == elems.len() => args.to_vec(),
            _ => self.fresh_tys_n(elems.len()),
        };

        for (elem, elem_ty) in elems.iter().zip(elem_tys.iter()) {
            self.check_expr(*elem, *elem_ty);
        }

        let ty = TyId::tuple_with_elems(self.db, &elem_tys);
        ExprProp::new(ty, true)
    }

    fn check_array(
        &mut self,
        _expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let Expr::Array(elems) = expr_data else {
            unreachable!()
        };

        let mut expected_elem_ty = match expected.decompose_ty_app(self.db) {
            (base, args) if base.is_array(self.db) => args[0],
            _ => self.fresh_ty(),
        };

        for elem in elems {
            expected_elem_ty = self.check_expr(*elem, expected_elem_ty).ty;
        }

        let ty = TyId::array_with_len(self.db, expected_elem_ty, elems.len());
        ExprProp::new(ty, true)
    }

    fn check_array_rep(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
    ) -> ExprProp<'db> {
        let Expr::ArrayRep(elem, len) = expr_data else {
            unreachable!()
        };

        if self.expected_type_value_kind(expected).is_some() {
            let type_ty = TyId::type_ty(self.db);
            self.check_expr(*elem, type_ty);
            let usize_ty = TyId::usize(self.db);
            let len_arg = if let Some(len_body) = len.to_opt() {
                if let Some(binding) = (TypeOperands { tc: self }).constant(len_body) {
                    let binding_ty = self
                        .env
                        .lookup_binding_ty(&binding)
                        .fold_with(self.db, &mut self.table);
                    if self.env.binding_is_capture(binding) {
                        self.env.record_capture(binding, binding_ty);
                    }
                    let _ = self.unify_ty(
                        (expr, ExprProp::new(binding_ty, false)),
                        binding_ty,
                        usize_ty,
                    );
                    super::TypeConstructArg::Local(binding)
                } else {
                    let len_ty = ConstTyId::from_body(self.db, len_body, Some(usize_ty), None);
                    super::TypeConstructArg::Static(TyId::const_ty(self.db, len_ty))
                }
            } else {
                super::TypeConstructArg::Static(TyId::invalid(self.db, InvalidCause::ParseError))
            };
            self.env.register_type_construct_lowering(
                expr,
                super::TypeConstructLowering::Array { len: len_arg },
            );
            return ExprProp::new(type_ty, true);
        }

        let mut expected_elem_ty = match expected.decompose_ty_app(self.db) {
            (base, args) if base.is_array(self.db) => args[0],
            _ => self.fresh_ty(),
        };

        let prop = self.check_expr(*elem, expected_elem_ty);
        expected_elem_ty = prop.ty;
        if !expected_elem_ty.has_invalid(self.db) && !self.ty_is_copy(expected_elem_ty) {
            self.env.reject_expr_for_lowering(expr);
            self.push_diag(BodyDiag::ArrayRepeatRequiresCopy {
                primary: elem.span(self.body()).into(),
                ty: expected_elem_ty,
            });
        }

        let array = TyId::array(self.db, expected_elem_ty);
        let ty = if let Some(len_body) = len.to_opt() {
            let expected_len_ty = array
                .applicable_ty(self.db)
                .and_then(|applicable| applicable.const_ty);

            let len_ty = ConstTyId::from_body(self.db, len_body, expected_len_ty, None);
            let len_ty = TyId::const_ty(self.db, len_ty);
            if self.records_const_dependencies() {
                self.env.const_dependencies.push(len_ty);
            }
            let array_ty = TyId::app(self.db, array, len_ty);

            if let Some(diag) = array_ty.emit_diag(self.db, len_body.span().into()) {
                self.push_diag(diag);
            }

            let mut requires_known_const = false;
            if !array_ty.has_invalid(self.db)
                && let (_, args) = array_ty.decompose_ty_app(self.db)
                && let Some(len_ty) = args.get(1)
                && let TyData::ConstTy(const_ty) = len_ty.data(self.db)
                && !self.array_len_const_is_acceptable(*const_ty)
            {
                requires_known_const = true;
                self.push_diag(BodyDiag::ConstValueMustBeKnown(len_body.span().into()));
            }

            if requires_known_const && expected.base_ty(self.db).is_array(self.db) {
                expected
            } else {
                array_ty
            }
        } else {
            let len_ty = ConstTyId::invalid(self.db, InvalidCause::ParseError);
            let len_ty = TyId::const_ty(self.db, len_ty);
            TyId::app(self.db, array, len_ty)
        };

        ExprProp::new(ty, true)
    }

    /// Whether `const_ty` is acceptable as an array-repeat length. Each
    /// specialization materializes the repeat by forcing its length through
    /// the common CTFE service, so the length must be forceable now or be
    /// blocked only on facts that specialization supplies. Admission depends
    /// on that outcome alone, not on how the length is described: the service
    /// reports a reached fault or an unsupported operation, such as an opaque
    /// extern call with known inputs, as a failure, and any fault behind an
    /// unresolved parameter, selection or type when a concrete use forces it.
    /// Holes and inference variables are never supplied, so a length that
    /// mentions one cannot wait.
    fn array_len_const_is_acceptable(&self, const_ty: ConstTyId<'db>) -> bool {
        let len = TyId::const_ty(self.db, const_ty);
        !len.has_var(self.db)
            && !matches!(
                force_const_term_value(
                    self.db,
                    const_ty,
                    CtfeConfig::default(),
                    SemOrigin::Synthetic
                ),
                EvalOutcome::Failed(_)
            )
    }

    fn check_if(
        &mut self,
        _expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        let Expr::If(cond, then, else_) = expr_data else {
            unreachable!()
        };

        // Keep let-chain bindings scoped to this conditional so they can flow
        // into the then branch (and chained `&&` segments) without leaking to
        // the enclosing scope.
        self.env.enter_lexical_scope();
        self.check_cond(*cond);

        if let Some(else_) = else_ {
            self.env.enter_scope(*then);
            self.env.flush_pending_bindings();
            let then_prop = if result_discarded {
                self.check_expr_with_discarded_result(*then, expected)
            } else {
                self.check_expr(*then, expected)
            };
            self.env.leave_scope();
            self.env.clear_pending_bindings();
            self.env.leave_scope();
            let else_prop = self.check_expr_in_new_scope(*else_, expected, result_discarded);
            let borrow_provider =
                merged_borrow_provider(then_prop.borrow_provider, else_prop.borrow_provider);
            // The conditional only diverges if both branches do.
            let else_ty = else_prop.ty.fold_with(self.db, &mut self.table);
            let then_ty = then_prop.ty.fold_with(self.db, &mut self.table);
            let ty = if else_ty.is_never(self.db) && !then_ty.is_never(self.db) {
                then_prop.ty
            } else {
                else_prop.ty
            };
            ExprProp {
                borrow_provider,
                ..ExprProp::new(ty, true)
            }
        } else {
            let if_ty = self.fresh_ty();
            // If there is no else branch, the if expression itself typed as `()`
            self.env.enter_scope(*then);
            self.env.flush_pending_bindings();
            self.check_expr_with_discarded_result(*then, if_ty);
            self.env.leave_scope();
            self.env.clear_pending_bindings();
            self.env.leave_scope();
            ExprProp::new(TyId::unit(self.db), true)
        }
    }

    fn check_match(
        &mut self,
        expr: ExprId,
        expr_data: &Expr<'db>,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        let Expr::Match(scrutinee, arms) = expr_data else {
            unreachable!()
        };

        let scrutinee_ty = self.fresh_ty();
        let scrutinee_prop = self.check_expr(*scrutinee, scrutinee_ty);

        let Partial::Present(arms) = arms else {
            return ExprProp::invalid(self.db);
        };
        let arm_pats: Vec<_> = arms.iter().map(|arm| arm.pat).collect();
        let scrutinee_pat_ty = self.scrutinee_pat_ty(*scrutinee, scrutinee_prop.ty, &arm_pats);
        self.take_initializer_marker(*scrutinee, &arm_pats, MarkerPosition::Scrutinee);
        let scrutinee_prop = self.open_matched_place(*scrutinee, scrutinee_prop, arm_pats);

        let mut match_ty = expected;
        let mut diverging_arms = 0;
        let mut first_provider: Option<AddressSpace> = None;
        let mut provider_unknown = false;
        let mut provider_conflict = false;
        let mut arm_statuses = Vec::with_capacity(arms.len());

        for arm in arms.iter() {
            let pat_result = self.check_refutable_pat(arm.pat, scrutinee_pat_ty);
            self.bind_pattern_source(arm.pat, *scrutinee, &scrutinee_prop, false);
            arm_statuses.push(pat_result.analysis);

            self.env.enter_scope(arm.body);
            self.env.flush_pending_bindings();
            let arm_prop = if result_discarded {
                self.check_expr_with_discarded_result(arm.body, match_ty)
            } else {
                self.check_expr(arm.body, match_ty)
            };
            // A diverging arm doesn't determine the type of the match, which
            // only diverges if every arm does.
            if arm_prop
                .ty
                .fold_with(self.db, &mut self.table)
                .is_never(self.db)
            {
                diverging_arms += 1;
            } else {
                match_ty = arm_prop.ty;
            }
            self.env.leave_scope();

            if arm_prop.shape.is_some() {
                if let Some(provider) = arm_prop.borrow_provider {
                    if let Some(previous) = first_provider {
                        provider_conflict |=
                            merged_borrow_provider(Some(previous), Some(provider)).is_none();
                    } else {
                        first_provider = Some(provider);
                    }
                } else {
                    provider_unknown = true;
                }
            }
        }

        let mut exhaustive = false;
        if !scrutinee_pat_ty.has_invalid(self.db)
            && arm_statuses.iter().all(|status| status.is_ready())
        {
            let mut prober = super::env::Prober::new(
                &mut self.table,
                self.env.scope(),
                &self.env.finalized_closures,
            );
            let pattern_store = self
                .env
                .pattern_store()
                .clone()
                .fold_with(self.db, &mut prober);
            let scrutinee_pat_ty = scrutinee_pat_ty.fold_with(self.db, &mut prober);
            let roots: Vec<_> = arm_statuses
                .iter()
                .filter_map(|status| status.ready_root())
                .collect();
            let analysis = crate::analysis::ty::pattern_analysis::analyze_match(
                self.db,
                &pattern_store,
                &roots,
                scrutinee_pat_ty,
            );

            for i in analysis.unreachable_arms {
                let diag = BodyDiag::UnreachablePattern {
                    primary: arms[i].pat.span(self.body()).into(),
                };
                self.push_diag(diag);
            }

            match analysis.exhaustiveness {
                crate::analysis::ty::pattern_analysis::MatchExhaustiveness::Exhaustive => {
                    exhaustive = true;
                }
                crate::analysis::ty::pattern_analysis::MatchExhaustiveness::NonExhaustive(
                    missing_patterns,
                ) => {
                    let diag = BodyDiag::NonExhaustiveMatch {
                        primary: expr.span(self.body()).into(),
                        scrutinee_ty: scrutinee_pat_ty,
                        missing_patterns,
                    };
                    self.push_diag(diag);
                }
                crate::analysis::ty::pattern_analysis::MatchExhaustiveness::Inconclusive(
                    reason,
                ) => {
                    let diag = BodyDiag::PatternAnalysisInconclusive {
                        primary: expr.span(self.body()).into(),
                        reason,
                    };
                    self.push_diag(diag);
                }
            }
        }

        if (!arms.is_empty() || exhaustive) && diverging_arms == arms.len() {
            match_ty = TyId::never(self.db);
        }

        ExprProp {
            borrow_provider: if provider_unknown || provider_conflict {
                None
            } else {
                first_provider
            },
            ..ExprProp::new(match_ty, true)
        }
    }

    fn check_assign(&mut self, _expr: ExprId, expr_data: &Expr<'db>) -> ExprProp<'db> {
        let Expr::Assign(lhs, rhs) = expr_data else {
            unreachable!()
        };

        let mut typed_lhs = self.check_expr_unknown(*lhs);
        if self.select_mut_place(*lhs) {
            typed_lhs = self.env.typed_expr(*lhs).expect("selected place is typed");
        }
        // The target is a place, possibly a projection's result.
        self.consume_access(*lhs);
        // Assignment is an expected-type boundary: the value is checked
        // against the target's type.
        let mut rhs_prop = self.check_expr(*rhs, typed_lhs.ty);
        rhs_prop.ty = self.unify_ty(
            Typeable::Expr(*rhs, rhs_prop.clone()),
            rhs_prop.ty,
            typed_lhs.ty,
        );

        self.check_assign_lhs(*lhs, &typed_lhs);

        ExprProp::new(TyId::unit(self.db), true)
    }

    fn check_aug_assign(&mut self, expr: ExprId, expr_data: &Expr<'db>) -> ExprProp<'db> {
        let Expr::AugAssign(lhs, rhs, op) = expr_data else {
            unreachable!()
        };

        let unit = ExprProp::new(TyId::unit(self.db), true);

        let mut typed_lhs = self.check_expr_unknown(*lhs);
        if self.select_mut_place(*lhs) {
            typed_lhs = self.env.typed_expr(*lhs).expect("selected place is typed");
        }
        self.consume_access(*lhs);
        let lhs_place_ty = typed_lhs.ty;
        if typed_lhs.ty.has_invalid(self.db) {
            return unit;
        }
        if self.check_assign_lhs(*lhs, &typed_lhs) == AssignLhsStatus::NonAssignable {
            return unit;
        }

        let lhs_place_ty = if lhs_place_ty.contains_type_eval(self.db) {
            let normalized = self.normalize_ty(lhs_place_ty);
            if normalized.has_invalid(self.db) {
                if let Some(diag) =
                    emit_invalid_ty_error(self.db, normalized, lhs.span(self.body()).into())
                {
                    self.push_diag(diag);
                }
                return unit;
            }
            normalized
        } else {
            lhs_place_ty
        };

        // `x op= y` on an integer or `bool` writes the built-in operation's
        // result back.
        let bin_op = BinOp::Arith(*op);
        if let Some(builtin) = self.builtin_binary_op(lhs_place_ty, bin_op) {
            self.check_expr(*rhs, lhs_place_ty);
            self.env
                .register_builtin_op(expr, BuiltinOp::Binary(builtin));
            return unit;
        }

        let lhs_base_ty = lhs_place_ty.base_ty(self.db);
        if lhs_base_ty.is_ty_var(self.db) {
            self.report_type_must_be_known(lhs_place_ty, lhs.span(self.body()).into());
            return unit;
        }

        // In unchecked code, an operator that can overflow calls its wrapping
        // trait if the type implements it, which has no `*Assign`
        // counterpart: `x += y` is `x = x.wrapping_add(y)`, with the place
        // read and written once. Otherwise `x += y` calls
        // `AddAssign::add_assign`. The assignment is unit even if resolution
        // fails.
        let mode_op = self.mode_op(lhs_place_ty, bin_op);
        if mode_op.wraps() {
            let result = self.check_ops_trait(expr, lhs_place_ty, &mode_op, Some(*rhs));
            if !result.ty.has_invalid(self.db) {
                self.equate_ty(result.ty, lhs_place_ty, expr.span(self.body()).into());
                self.env.register_operator_assign(expr);
            }
        } else {
            self.check_ops_trait(expr, lhs_place_ty, &AugAssignOp(*op), Some(*rhs));
        }
        unit
    }

    /// Resolve a core::ops trait method for an operator on a given LHS type and
    /// optionally check the RHS against the inferred method parameter type.
    /// Returns the fully-instantiated function type and concrete trait instance.
    pub(super) fn check_ops_trait(
        &mut self,
        expr: ExprId,
        lhs_ty: TyId<'db>,
        op: &dyn TraitOps,
        rhs_expr: Option<ExprId>,
    ) -> ExprProp<'db> {
        let lhs_ty = if lhs_ty.contains_type_eval(self.db) {
            let normalized = self.normalize_ty(lhs_ty);
            if normalized.has_invalid(self.db) {
                if let Some(diag) =
                    emit_invalid_ty_error(self.db, normalized, expr.span(self.body()).into())
                {
                    self.push_diag(diag);
                }
                return ExprProp::invalid(self.db);
            }
            normalized
        } else {
            lhs_ty
        };

        let Some(trait_def) =
            resolve_core_trait(self.db, self.env.scope(), &op.trait_path_segments())
        else {
            return ExprProp::invalid(self.db);
        };

        let method_assumptions = self.env.assumptions();
        let mut checked_rhs_ty = None;

        let (method, inst) = if let Some(rhs_expr) = rhs_expr {
            // An open string literal on the left may become an inline
            // `String` or a `DynString`, so the impls of both are candidates.
            let lhs_candidates = match lhs_ty.data(self.db) {
                TyData::TyVar(var) if matches!(var.sort, TyVarSort::String { .. }) => {
                    let string = TyId::new(self.db, TyData::TyBase(TyBase::Prim(PrimTy::String)));
                    let mut candidates = vec![self.table.instantiate_to_term(string)];
                    candidates.extend(resolve_lib_type_path(
                        self.db,
                        self.env.scope(),
                        "core::abi::DynString",
                    ));
                    candidates
                }
                _ => vec![lhs_ty],
            };
            let mut candidates = Vec::new();
            let mut selection_err = None;
            let mut pending = None;
            for &candidate_ty in &lhs_candidates {
                let c_candidate_ty = Canonicalized::new(self.db, candidate_ty);
                match select_trait_method_candidates(
                    self.db,
                    &c_candidate_ty,
                    op.trait_method(self.db),
                    self.env.scope(),
                    method_assumptions,
                    trait_def,
                ) {
                    Ok(methods) => candidates.extend(
                        methods
                            .candidates
                            .into_iter()
                            .map(|method| (candidate_ty, c_candidate_ty.clone(), method)),
                    ),
                    Err(MethodSelectionError::PendingDependency(reason)) => {
                        reason.record(&mut pending);
                    }
                    Err(err) => {
                        selection_err.get_or_insert(err);
                    }
                }
            }

            // A pending receiver alternative can still change which overload wins.
            if let Some(reason) = pending {
                self.env.defer_for(reason);
                return ExprProp::invalid(self.db);
            }
            match selection_err {
                Some(MethodSelectionError::NotFound) | None if candidates.is_empty() => {
                    let diag = BodyDiag::ops_trait_not_implemented(
                        self.db,
                        expr.span(self.body()).into(),
                        lhs_ty,
                        op,
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
                Some(err) if candidates.is_empty() => {
                    let span = expr.span(self.body());
                    let diag = body_diag_from_method_selection_err(
                        self.db,
                        err,
                        Spanned::new(lhs_ty, span.clone().into()),
                        Spanned::new(op.trait_method(self.db), span.into()),
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
                _ => {}
            }
            let rhs = self
                .env
                .typed_expr(rhs_expr)
                .unwrap_or_else(|| self.check_expr_unknown(rhs_expr));
            if rhs.ty.has_invalid(self.db) {
                return ExprProp::invalid(self.db);
            }
            if self.refuse_waiting_literal(rhs.ty, rhs_expr.span(self.body()).into()) {
                return ExprProp::invalid(self.db);
            }

            let mut viable = if lhs_candidates.len() == 1 && candidates.len() == 1 {
                candidates
            } else {
                let mut viable = Vec::new();
                for mut candidate in candidates {
                    let (candidate_ty, c_candidate_ty, method) = &candidate;
                    let snapshot = self.snapshot_state();
                    let keeps_defaults = (|| {
                        self.table.unify(lhs_ty, *candidate_ty).ok()?;
                        let inst =
                            c_candidate_ty.extract_solution(&mut self.table, method.cand.inst);
                        let func_ty = super::try_instantiate_trait_method(
                            self.db,
                            method.cand.method,
                            &mut self.table,
                            *candidate_ty,
                            inst,
                        )
                        .ok()?;
                        let func_ty = self.table.instantiate_to_term(func_ty);
                        let expected_rhs = self.instantiated_ops_rhs_ty(func_ty, inst)?;
                        self.probe_method_types(rhs.ty, expected_rhs)
                            .then_some(())?;
                        Some(self.keeps_literal_defaults([lhs_ty, rhs.ty]))
                    })();
                    if self.env.pending_dependency.is_some() {
                        crate::analysis::ty::trait_resolution::PendingReason::Input
                            .record(&mut candidate.2.pending);
                    }
                    self.rollback_state(snapshot);
                    if let Some(keeps_defaults) = keeps_defaults {
                        viable.push((candidate, keeps_defaults));
                    }
                }
                // An open string literal takes its default type when that
                // settles the impl: `span == "x"` compares with a `String<1>`.
                super::prefer_literal_defaults(viable)
            };

            match viable.len() {
                0 => {
                    let diag = BodyDiag::ops_trait_not_implemented(
                        self.db,
                        expr.span(self.body()).into(),
                        lhs_ty,
                        op,
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
                1 => {
                    let (selected_lhs_ty, c_lhs_ty, candidate) = viable.pop().unwrap();
                    if let Some(reason) = candidate.pending {
                        self.env.defer_for(reason);
                    }
                    self.equate_ty(lhs_ty, selected_lhs_ty, expr.span(self.body()).into());
                    let inst = c_lhs_ty.extract_solution(&mut self.table, candidate.cand.inst);
                    if candidate.needs_confirmation {
                        self.env.register_trait_obligation(TraitObligation {
                            goal: inst,
                            origin: TraitObligationOrigin::GenericConfirmation,
                            span: expr.span(self.body()).into(),
                        });
                    }
                    let func_ty = self.instantiate_trait_method_to_term(
                        candidate.cand.method,
                        selected_lhs_ty,
                        inst,
                    );
                    if let Some(expected_rhs) = self.instantiated_ops_rhs_ty(func_ty, inst) {
                        checked_rhs_ty = Some(self.equate_ty(
                            rhs.ty,
                            expected_rhs,
                            rhs_expr.span(self.body()).into(),
                        ));
                    }
                    (func_ty, inst)
                }
                _ => {
                    if let Some(reason) = viable
                        .iter()
                        .filter_map(|(_, _, candidate)| candidate.pending)
                        .max()
                    {
                        self.env.defer_for(reason);
                    }
                    let cands = viable
                        .into_iter()
                        .map(|(_, c_lhs_ty, candidate)| {
                            c_lhs_ty.preview_solution(&mut self.table, candidate.cand.inst)
                        })
                        .collect();
                    self.push_diag(BodyDiag::AmbiguousTraitInst {
                        primary: expr.span(self.body()).into(),
                        cands,
                        required_by: None,
                    });
                    return ExprProp::invalid(self.db);
                }
            }
        } else {
            let c_lhs_ty = Canonicalized::new(self.db, lhs_ty);
            let op_scope = self
                .body()
                .expr_quote_origin(self.db, expr)
                .map_or(self.env.scope(), |origin| origin.producer.resolve(self.db));
            let method_candidate = select_method_candidate(
                self.db,
                &c_lhs_ty,
                op.trait_method(self.db),
                op_scope,
                method_assumptions,
                Some(trait_def),
            );

            match method_candidate {
                Ok(MethodCandidate::InherentMethod(_)) => unreachable!(),
                Ok(
                    res @ (MethodCandidate::TraitMethod(cand)
                    | MethodCandidate::NeedsConfirmation(cand)),
                ) => {
                    let inst = c_lhs_ty.extract_solution(&mut self.table, cand.inst);
                    if matches!(res, MethodCandidate::NeedsConfirmation(_)) {
                        self.env.register_trait_obligation(TraitObligation {
                            goal: inst,
                            origin: TraitObligationOrigin::GenericConfirmation,
                            span: expr.span(self.body()).into(),
                        });
                    }

                    let func_ty = self.instantiate_trait_method_to_term(cand.method, lhs_ty, inst);
                    (func_ty, inst)
                }
                Err(MethodSelectionError::PendingDependency(reason)) => {
                    self.env.defer_for(reason);
                    return ExprProp::invalid(self.db);
                }
                Err(MethodSelectionError::AmbiguousTraitMethod(_)) => {
                    unreachable!("unary core::ops ambiguity")
                }
                Err(MethodSelectionError::NotFound) => {
                    let diag = BodyDiag::ops_trait_not_implemented(
                        self.db,
                        expr.span(self.body()).into(),
                        lhs_ty,
                        op,
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
                Err(err) => {
                    let span = expr.span(self.body());
                    let diag = body_diag_from_method_selection_err(
                        self.db,
                        err,
                        Spanned::new(lhs_ty, span.clone().into()),
                        Spanned::new(op.trait_method(self.db), span.into()),
                    );
                    self.push_diag(diag);
                    return ExprProp::invalid(self.db);
                }
            }
        };

        let mut callable =
            Callable::new(self.db, method, expr.span(self.body()).into(), Some(inst))
                .expect("failed to create Callable for core::ops trait method");

        let mut checked_inputs = vec![self.normalize_ty(lhs_ty)];
        if let Some(rhs_expr) = rhs_expr {
            let rhs_ty = checked_rhs_ty.unwrap_or_else(|| {
                self.env
                    .typed_expr(rhs_expr)
                    .expect("checked operator RHS has a type")
                    .ty
            });
            checked_inputs.push(self.normalize_ty(rhs_ty));
        }
        callable.set_checked_input_tys(checked_inputs);
        self.check_callable_effects(expr, &mut callable);

        let ret_ty = self.normalize_ty(callable.ret_ty(self.db));
        let shape = callable
            .ret_shape(self.db)
            .map(|shape| shape.map_tys(self.db, &mut |ty| self.normalize_ty(ty)));
        self.env.register_semantic_call(expr, callable);
        ExprProp {
            is_mut: matches!(shape, None | Some(Shape::Access(BorrowKind::Mut, _))),
            shape,
            ..ExprProp::new(ret_ty, true)
        }
    }

    fn instantiated_ops_rhs_ty(
        &mut self,
        func_ty: TyId<'db>,
        inst: TraitInstId<'db>,
    ) -> Option<TyId<'db>> {
        let (base, gen_args) = func_ty.decompose_ty_app(self.db);
        let TyData::TyBase(TyBase::Func(func_def)) = base.data(self.db) else {
            return None;
        };
        let expected_rhs = func_def
            .arg_tys(self.db)
            .get(1)?
            .instantiate(self.db, gen_args);
        let expected_rhs = self.normalize_ty(normalize_with_trait_evidence(
            self.db,
            expected_rhs,
            self.env.scope(),
            inst,
        ));
        Some(expected_rhs)
    }

    fn check_assign_lhs(&mut self, lhs: ExprId, typed_lhs: &ExprProp<'db>) -> AssignLhsStatus {
        if !self.is_assignable_expr(lhs) || !self.env.is_place_expr(lhs) {
            if !typed_lhs.ty.has_invalid(self.db) {
                let diag = BodyDiag::NonAssignableExpr(lhs.span(self.body()).into());
                self.push_diag(diag);
            }

            return AssignLhsStatus::NonAssignable;
        }

        if let Some((pointer, space)) = self.readonly_pointer_of_place(lhs) {
            let fix = match space {
                AddressSpace::Code => MutabilityFix::Code,
                _ => MutabilityFix::Calldata,
            };
            let binding = self.find_base_binding(pointer).map(|binding| {
                (
                    binding.binding_name(&self.env),
                    binding.def_span(&self.env),
                    fix,
                )
            });
            self.push_diag(BodyDiag::ImmutableAssignment {
                primary: lhs.span(self.body()).into(),
                binding,
            });
            return AssignLhsStatus::Immutable;
        }

        if !typed_lhs.is_mut {
            let binding = self.find_base_binding(lhs);
            if self.report_write_to_capture(binding, lhs.span(self.body()).into()) {
                return AssignLhsStatus::Immutable;
            }
            // A `mut` binding of a read access is reported where it binds.
            if let Some(binding @ LocalBinding::Local { pat, .. }) = binding
                && self.env.binding_access(&binding).is_some()
                && let Partial::Present(Pat::Path(_, marker)) = pat.data(self.db, self.body())
                && self.binding_marker(pat, *marker) == BindingMarker::Mut
            {
                return AssignLhsStatus::Immutable;
            }
            let binding = binding.map(|binding| {
                let ident = binding.binding_name(&self.env);
                let fix = match binding {
                    _ if self.binding_is_maybe_mut(binding) => MutabilityFix::MaybeMut,
                    LocalBinding::Local { pat, .. } => {
                        if self.ref_part_bindings.contains(&pat) {
                            MutabilityFix::RefPart
                        } else if self.env.binding_access(&binding).is_some() {
                            MutabilityFix::ReadAccess
                        } else if self.mutable_sources.contains(&pat) {
                            MutabilityFix::MutComponent
                        } else {
                            MutabilityFix::Var
                        }
                    }
                    LocalBinding::Param { .. } if self.env.param_product(&binding).is_some() => {
                        MutabilityFix::ProductParam
                    }
                    LocalBinding::Param { mode, .. } => {
                        match (mode == FuncParamMode::Own, ident.is_self(self.db)) {
                            (true, true) => MutabilityFix::OwnSelf,
                            (true, false) => MutabilityFix::OwnParam,
                            (false, true) => MutabilityFix::ViewSelf,
                            (false, false) => MutabilityFix::ViewParam,
                        }
                    }
                    LocalBinding::ParamPart { .. } => MutabilityFix::ReadAccess,
                    LocalBinding::EffectParam { .. } => MutabilityFix::Effect,
                };
                (ident, binding.def_span(&self.env), fix)
            });
            let diag = BodyDiag::ImmutableAssignment {
                primary: lhs.span(self.body()).into(),
                binding,
            };

            self.push_diag(diag);
            return AssignLhsStatus::Immutable;
        }

        AssignLhsStatus::Assignable
    }

    fn check_expr_in_new_scope(
        &mut self,
        expr: ExprId,
        expected: TyId<'db>,
        result_discarded: bool,
    ) -> ExprProp<'db> {
        self.env.enter_scope(expr);
        let ty = if result_discarded {
            self.check_expr_with_discarded_result(expr, expected)
        } else {
            self.check_expr(expr, expected)
        };
        self.env.leave_scope();

        ty
    }

    pub(super) fn report_cannot_borrow_mut(&mut self, expr: ExprId, primary: DynLazySpan<'db>) {
        let binding = self.find_base_binding(expr);
        if self.report_write_to_capture(binding, primary.clone()) {
            return;
        }
        self.push_diag(BodyDiag::CannotBorrowMut {
            primary,
            binding: binding
                .map(|binding| (binding.binding_name(&self.env), binding.def_span(&self.env))),
            maybe_mut: binding.is_some_and(|binding| self.binding_is_maybe_mut(binding)),
            split: self
                .split_demand
                .map(|split| split.span(self.body()).into()),
        });
    }

    /// Whether `binding` is `mut?`: a `mut?` name, parameter or effect,
    /// which a `mut?` function's `ref` body only reads.
    pub(super) fn binding_is_maybe_mut(&self, binding: LocalBinding<'db>) -> bool {
        match binding {
            LocalBinding::Local { pat, .. } => matches!(
                pat.data(self.db, self.body()),
                Partial::Present(Pat::Path(_, BindingMarker::MaybeMut))
            ),
            LocalBinding::Param { site, idx, .. } => {
                hir_param(self.db, site, idx).is_some_and(|param| param.is_maybe_mut(self.db))
            }
            LocalBinding::EffectParam {
                site: EffectParamSite::Func(func, _),
                idx,
                ..
            } => func
                .effects(self.db)
                .data(self.db)
                .get(idx)
                .is_some_and(|effect| effect.mode == ModeMarker::MaybeMut),
            LocalBinding::EffectParam { .. } | LocalBinding::ParamPart { .. } => false,
        }
    }

    /// Reports a write through `binding` if it is a capture of the closure
    /// being checked, returning whether it is.
    fn report_write_to_capture(
        &mut self,
        binding: Option<LocalBinding<'db>>,
        primary: DynLazySpan<'db>,
    ) -> bool {
        let Some(binding) = binding.filter(|&binding| self.env.binding_is_capture(binding)) else {
            return false;
        };
        self.push_diag(BodyDiag::WriteToCapture {
            primary,
            name: binding.binding_name(&self.env),
        });
        true
    }

    /// Returns the base binding for a given expression if it exists.
    ///
    /// This function traverses the expression tree to find the base binding,
    /// which is the original variable or binding that the expression refers to.
    ///
    /// # Parameters
    ///
    /// - `expr`: The expression ID for which to find the base binding.
    ///
    /// # Returns
    ///
    /// An `Option` containing the `LocalBinding` if a base binding is found,
    /// or `None` if there is no base binding.
    fn find_base_binding(&self, expr: ExprId) -> Option<LocalBinding<'db>> {
        let Partial::Present(expr_data) = self.env.expr_data(expr) else {
            return None;
        };

        match expr_data {
            Expr::Field(lhs, ..) => self.find_base_binding(*lhs),
            Expr::Bin(lhs, _rhs, op) if *op == BinOp::Index => self.find_base_binding(*lhs),
            Expr::Un(inner, UnOp::Deref) => self.find_base_binding(*inner),
            Expr::Path(..) => self.env.typed_expr(expr)?.binding,
            _ => None,
        }
    }

    /// The part of a product parameter `expr` names through tuple fields. A
    /// closure's copy of the parameter is a value, with no parts.
    fn product_part_shape(&self, expr: ExprId) -> Option<Shape<'db>> {
        match self.env.expr_data(expr) {
            Partial::Present(Expr::Path(..)) => {
                let binding = self.env.typed_expr(expr)?.binding?;
                if self.env.binding_is_capture(binding) {
                    return None;
                }
                self.env.param_product(&binding).cloned()
            }
            Partial::Present(Expr::Field(base, ..)) => match self.product_part_shape(*base)? {
                Shape::Tuple(parts) => parts
                    .into_iter()
                    .nth(self.env.resolved_field_index(expr)?.into()),
                _ => None,
            },
            _ => None,
        }
    }

    /// Returns `true`` if the expression can be used as an left hand side of an
    /// assignment.
    /// This method doesn't take mutability into account.
    pub(super) fn is_assignable_expr(&self, expr: ExprId) -> bool {
        let Partial::Present(expr_data) = expr.data(self.db, self.body()) else {
            return false;
        };

        match expr_data {
            Expr::Path(..) | Expr::Field(..) => true,
            Expr::Bin(_, _, op) if *op == BinOp::Index => true,
            Expr::Un(_, UnOp::Deref) => true,
            _ => self.env.is_grant_place(expr),
        }
    }

    /// The read-only pointer (calldata or code) whose pointee holds the place `expr` names.
    fn readonly_pointer_of_place(&mut self, expr: ExprId) -> Option<(ExprId, AddressSpace)> {
        let (base, deref) = match self.env.expr_data(expr) {
            Partial::Present(Expr::Un(inner, UnOp::Deref)) => (*inner, true),
            Partial::Present(Expr::Field(base, ..)) => (*base, false),
            Partial::Present(Expr::Bin(base, _, BinOp::Index)) => {
                return self.readonly_pointer_of_place(*base);
            }
            _ => return None,
        };
        let base_ty = self.env.typed_expr(base)?.ty;
        if let Some((_, space @ (AddressSpace::Calldata | AddressSpace::Code))) =
            self.normalize_ty(base_ty).as_ptr(self.db)
        {
            Some((base, space))
        } else if deref {
            None
        } else {
            self.readonly_pointer_of_place(base)
        }
    }
}

fn reify_unresolved_pattern_slots<'db, T>(
    db: &'db dyn HirAnalysisDb,
    value: T,
    slot_bindings: &FxHashMap<TyId<'db>, TyId<'db>>,
) -> T
where
    T: crate::analysis::ty::fold::TyFoldable<'db>,
{
    struct SlotReifier<'a, 'db> {
        slot_bindings: &'a FxHashMap<TyId<'db>, TyId<'db>>,
    }

    impl<'db> crate::analysis::ty::fold::TyFolder<'db> for SlotReifier<'_, 'db> {
        fn fold_ty(&mut self, db: &'db dyn HirAnalysisDb, ty: TyId<'db>) -> TyId<'db> {
            self.slot_bindings
                .get(&ty)
                .copied()
                .unwrap_or_else(|| ty.super_fold_with(db, self))
        }
    }

    value.fold_with(db, &mut SlotReifier { slot_bindings })
}

pub(super) fn body_diag_from_method_selection_err<'db>(
    db: &'db dyn HirAnalysisDb,
    err: MethodSelectionError<'db>,
    receiver: Spanned<'db, TyId<'db>>,
    method: Spanned<'db, IdentId<'db>>,
) -> FuncBodyDiag<'db> {
    match err {
        MethodSelectionError::PendingDependency(_)
        | MethodSelectionError::PendingClosureReceiver(_)
        | MethodSelectionError::ReceiverTypeMustBeKnown => {
            BodyDiag::TypeMustBeKnown(receiver.span).into()
        }
        MethodSelectionError::AmbiguousInherentMethod(candidates) => {
            BodyDiag::AmbiguousInherentMethodCall {
                primary: method.span,
                method_name: method.data,
                candidates,
            }
            .into()
        }

        MethodSelectionError::AmbiguousTraitMethod(ambiguous) => BodyDiag::AmbiguousTrait {
            primary: method.span,
            method_name: method.data,
            traits: ambiguous.diagnostic_traits,
        }
        .into(),

        MethodSelectionError::NotFound => {
            let base_ty = receiver.data.base_ty(db);
            PathResDiag::MethodNotFound {
                primary: method.span,
                method_name: method.data,
                receiver: Either::Left(base_ty),
            }
            .into()
        }

        MethodSelectionError::InvisibleInherentMethod(func) => {
            PathResDiag::Invisible(method.span, Some(method.data), func.name_span().into()).into()
        }

        MethodSelectionError::InvisibleTraitMethod(traits) => BodyDiag::InvisibleAmbiguousTrait {
            primary: method.span,
            traits,
        }
        .into(),
    }
}

/// A type constructor can take a bare local as a type or const operand.
/// Only the root of a const body participates in this lookup. Its expression
/// IDs belong to that body and must never be visited in the caller.
struct TypeOperands<'a, 'db> {
    tc: &'a TyChecker<'db>,
}

impl<'db> TypeOperands<'_, 'db> {
    fn local(&self, path: PathId<'db>) -> Option<LocalBinding<'db>> {
        let db = self.tc.db;
        let name = path.as_ident(db)?;
        let frame = path.local_quote_origin(db).map(|o| o.frame_id);
        let env = &self.tc.env;
        for idx in (0..=env.current_block_idx()).rev() {
            let block = env.get_block(idx);
            if let Some(binding) = block.lookup_var_for_frame(name, frame) {
                return Some(binding);
            }
            if block.owns_scope {
                let items = block_names(self.tc.db, block.scope, name, frame).ok()?;
                if items
                    .pick_any(&[NameDomain::VALUE, NameDomain::TYPE])
                    .is_ok()
                    || items.errors().any(|(_, err)| {
                        matches!(
                            err,
                            NameResolutionError::Ambiguous(_) | NameResolutionError::Conflict(..)
                        )
                    })
                {
                    return None;
                }
            }
        }
        None
    }

    fn constant(&self, body: crate::hir_def::Body<'db>) -> Option<LocalBinding<'db>> {
        let db = self.tc.db;
        match body.exprs(db).get(body.expr(db))? {
            Partial::Present(Expr::Path(Partial::Present(path))) => self.local(*path),
            _ => None,
        }
    }

    fn application(&self, path: PathId<'db>) -> Option<Vec<Option<LocalBinding<'db>>>> {
        use crate::hir_def::GenericArg;
        let db = self.tc.db;
        let args = path.generic_args(db).data(db);
        if args.is_empty() {
            return None;
        }
        let bindings: Vec<_> = args
            .iter()
            .map(|arg| match arg {
                GenericArg::Type(arg) => self.local(arg.ty.to_opt()?.as_path(db)?),
                GenericArg::Const(arg) => self.constant(arg.value.to_opt()?),
                _ => None,
            })
            .collect();
        bindings.iter().any(Option::is_some).then_some(bindings)
    }
}

/// A lexical block's own items, before lookup proceeds to the next outer block.
fn block_names<'db>(
    db: &'db dyn HirAnalysisDb,
    scope: ScopeId<'db>,
    name: IdentId<'db>,
    frame: Option<usize>,
) -> Result<std::borrow::Cow<'db, NameResBucket<'db>>, crate::hir_def::Mod<'db>> {
    use std::borrow::Cow;
    let directive = QueryDirective::for_scope(db, scope).disallow_lex();
    let query = EarlyNameQueryId::new(db, name, scope, directive);
    if let Some(frame) = frame {
        Ok(Cow::Owned(
            crate::analysis::name_resolution::path_resolver::block_names_in_frame(
                db,
                resolve_query(db, query),
                frame,
            ),
        ))
    } else {
        crate::core::meta_pending::lookup(db, query, NameDomain::VALUE).map(Cow::Borrowed)
    }
}

fn resolve_ident_expr<'db>(
    db: &'db dyn HirAnalysisDb,
    env: &TyCheckEnv<'db>,
    path: PathId<'db>,
    path_span: super::LazyPathSpan<'db>,
    ident_span: DynLazySpan<'db>,
    expected_kind: ExpectedPathKind,
    lowering_cx: &LoweringContext<'db>,
) -> ResolvedPathInBody<'db> {
    let ident = path.ident(db).unwrap();

    let resolve_bucket = |bucket: &NameResBucket<'db>, scope| {
        // First, surface any ambiguity/conflict in the bucket as a dedicated
        // name-resolution diagnostic instead of silently degrading to
        // "undefined variable".
        for (_, err) in bucket.errors() {
            match err {
                NameResolutionError::Ambiguous(cands) => {
                    let mut cand_spans = Vec::new();
                    for name in cands.iter() {
                        if let Some(span) = name.kind.name_span(db) {
                            let from_implicit = name
                                .derivation
                                .use_stmt()
                                .is_some_and(|use_| use_.is_synthetic_use(db));
                            cand_spans.push((span, from_implicit));
                        }
                    }

                    let diag = PathResDiag::Ambiguous(ident_span.clone(), ident, cand_spans);
                    return ResolvedPathInBody::Diag(diag.into());
                }
                NameResolutionError::Conflict(conf_ident, spans) => {
                    let diag = PathResDiag::Conflict(*conf_ident, spans.clone());
                    return ResolvedPathInBody::Diag(diag.into());
                }
                _ => {}
            }
        }

        let Ok(res) = bucket.pick_any(&[NameDomain::VALUE, NameDomain::TYPE]) else {
            return ResolvedPathInBody::Invalid;
        };
        let Ok(reso) =
            resolve_name_res_with_minter(db, res, path, scope, env.assumptions(), lowering_cx)
        else {
            return ResolvedPathInBody::Invalid;
        };
        ResolvedPathInBody::Reso(reso)
    };

    let ref_frame = path.local_quote_origin(db).map(|o| o.frame_id);
    let mut current_idx = env.current_block_idx();

    loop {
        let block = env.get_block(current_idx);
        if let Some(binding) = block.lookup_var_for_frame(ident, ref_frame) {
            return ResolvedPathInBody::Binding(binding);
        }

        if block.owns_scope {
            let bucket = match block_names(db, block.scope, ident, ref_frame) {
                Ok(bucket) => bucket,
                Err(module) => return ResolvedPathInBody::PendingDependency(module),
            };
            let resolved = resolve_bucket(&bucket, block.scope);
            if !matches!(resolved, ResolvedPathInBody::Invalid) {
                return resolved;
            }
        }
        if current_idx == 0 {
            break;
        }
        current_idx -= 1;
    }

    let (lookup_scope, disallow_lex) = if !path.is_self_ty(db)
        && let Some(origin) = path.local_quote_origin(db)
    {
        if let Some(param_scope) =
            crate::analysis::name_resolution::path_resolver::enclosing_quote_frame_generic_param_scope(
                db,
                env.body().scope(),
                ident,
                origin.frame_id,
                true,
            )
        {
            (param_scope, true)
        } else {
            if let Some(gms) =
                crate::analysis::name_resolution::path_resolver::enclosing_generated_item_mod_scope(
                    db,
                    env.body().scope(),
                )
            {
                let local_dir = QueryDirective::for_scope(db, gms).disallow_lex();
                let local_q = EarlyNameQueryId::new(db, ident, gms, local_dir);
                let local_bucket = resolve_query(db, local_q);
                for domain in [NameDomain::VALUE, NameDomain::TYPE] {
                    if let Ok(res) = local_bucket.pick(domain)
                        && crate::analysis::name_resolution::path_resolver::name_res_matches_quote_frame(
                            db,
                            res,
                            origin.frame_id,
                        )
                    {
                        return match resolve_name_res_with_minter(
                            db,
                            res,
                            path,
                            gms,
                            env.assumptions(),
                            lowering_cx,
                        ) {
                            Ok(reso) => ResolvedPathInBody::Reso(reso),
                            Err(err) => {
                                if let Some(diag) = err.into_diag(db, path, path_span, expected_kind)
                                {
                                    ResolvedPathInBody::Diag(diag.into())
                                } else {
                                    ResolvedPathInBody::Invalid
                                }
                            }
                        };
                    }
                }
            }
            (origin.producer.resolve(db), false)
        }
    } else {
        (env.body().scope(), false)
    };
    // Locals and quote-frame bindings above take precedence over imports.
    let mut directive = QueryDirective::for_scope(db, lookup_scope);
    if disallow_lex {
        directive = directive.disallow_lex();
    }
    let query = EarlyNameQueryId::new(db, ident, lookup_scope, directive);
    let bucket = match crate::core::meta_pending::lookup(db, query, NameDomain::VALUE) {
        Ok(bucket) => bucket,
        Err(module) => return ResolvedPathInBody::PendingDependency(module),
    };
    match resolve_bucket(bucket, lookup_scope) {
        ResolvedPathInBody::Invalid => ResolvedPathInBody::NewBinding(ident),
        r => r,
    }
}

/// If `ident` names a function of the `impl`, `impl trait` or `trait` that
/// encloses `body`, returns the container kind (`"impl"` or `"trait"`) and
/// whether that function takes `self`. Such functions are not in scope as bare
/// names.
fn enclosing_assoc_fn<'db>(
    db: &'db dyn HirAnalysisDb,
    body: crate::hir_def::Body<'db>,
    ident: IdentId<'db>,
) -> Option<(&'static str, bool)> {
    let mut scope = body.scope();
    let (container, kind) = loop {
        let item = scope.parent_item(db)?;
        match item {
            ItemKind::Impl(_) | ItemKind::ImplTrait(_) => break (item, "impl"),
            ItemKind::Trait(_) => break (item, "trait"),
            ItemKind::Mod(_) | ItemKind::TopMod(_) => return None,
            _ => scope = ScopeId::from_item(item),
        }
    };
    ScopeId::from_item(container)
        .child_items(db)
        .find_map(|child| match child {
            ItemKind::Func(func) if func.name(db).to_opt() == Some(ident) => {
                Some((kind, func.is_method(db)))
            }
            _ => None,
        })
}

/// This traits are intended to be implemented by the operators that can work as
/// a syntax sugar for a trait method. For example, binary `+` operator
/// implements this trait to be able to work as a syntax sugar for
/// `core::ops::Add` trait method.
///
/// TODO: We need to refine this trait definition to connect core library traits
/// smoothly.
pub(crate) trait TraitOps {
    fn trait_path_segments(&self) -> [&str; 2] {
        ["ops", self.triple()[0]]
    }

    fn core_trait_path<'db>(&self, db: &'db dyn HirAnalysisDb) -> PathId<'db> {
        let mut path = PathId::from_ident(db, IdentId::new(db, "core".to_string()));
        for s in self.trait_path_segments() {
            path = path.push_ident(db, IdentId::new(db, s.to_string()));
        }
        path
    }

    fn trait_method<'db>(&self, db: &'db dyn HirAnalysisDb) -> IdentId<'db> {
        IdentId::new(db, self.triple()[1].to_string())
    }

    fn op_symbol<'db>(&self, db: &'db dyn HirAnalysisDb) -> IdentId<'db> {
        IdentId::new(db, self.triple()[2].to_string())
    }

    /// Whether the operator calls a wrapping trait, as it does in unchecked
    /// code.
    fn wraps(&self) -> bool {
        false
    }

    fn triple(&self) -> [&str; 3];
}

/// An operator in the arithmetic mode of the body it is written in. In
/// unchecked code, `+`, `-`, `*`, `**` and unary `-` call the wrapping traits
/// (`WrappingAdd::wrapping_add`, ...) on a type that implements them; every
/// other operator calls the same trait in either mode.
#[derive(Clone, Copy, Debug)]
struct ModeOp<T> {
    op: T,
    overflow: Overflow,
}

impl TraitOps for ModeOp<BinOp> {
    fn wraps(&self) -> bool {
        self.overflow == Overflow::Wrapping
            && matches!(
                self.op,
                BinOp::Arith(ArithBinOp::Add | ArithBinOp::Sub | ArithBinOp::Mul | ArithBinOp::Pow)
            )
    }

    fn triple(&self) -> [&str; 3] {
        if !self.wraps() {
            return self.op.triple();
        }
        match self.op {
            BinOp::Arith(ArithBinOp::Add) => ["WrappingAdd", "wrapping_add", "+"],
            BinOp::Arith(ArithBinOp::Sub) => ["WrappingSub", "wrapping_sub", "-"],
            BinOp::Arith(ArithBinOp::Mul) => ["WrappingMul", "wrapping_mul", "*"],
            BinOp::Arith(ArithBinOp::Pow) => ["WrappingPow", "wrapping_pow", "**"],
            _ => unreachable!("only `+`, `-`, `*` and `**` wrap"),
        }
    }
}

impl TraitOps for ModeOp<UnOp> {
    fn wraps(&self) -> bool {
        self.overflow == Overflow::Wrapping && self.op == UnOp::Minus
    }

    fn triple(&self) -> [&str; 3] {
        if self.wraps() {
            ["WrappingNeg", "wrapping_neg", "-"]
        } else {
            self.op.triple()
        }
    }
}

impl TraitOps for UnOp {
    fn triple(&self) -> [&str; 3] {
        match self {
            UnOp::Plus => ["UnaryPlus", "add", "+"],
            UnOp::Minus => ["Neg", "neg", "-"],
            UnOp::Not => ["Not", "not", "!"],
            UnOp::BitNot => ["BitNot", "bit_not", "~"],
            UnOp::Mut => ["MutBorrow", "mut_borrow", "mut"],
            UnOp::Ref => ["RefBorrow", "ref_borrow", "ref"],
            UnOp::MaybeMut => unreachable!("`mut?` is the body's mode, never trait-lowered"),
            UnOp::Deref => unreachable!("pointer dereference is not trait-lowered"),
        }
    }
}

impl TraitOps for BinOp {
    fn triple(&self) -> [&str; 3] {
        match self {
            BinOp::Arith(arith_op) => {
                use ArithBinOp::*;

                match arith_op {
                    Add => ["Add", "add", "+"],
                    Sub => ["Sub", "sub", "-"],
                    Mul => ["Mul", "mul", "*"],
                    Div => ["Div", "div", "/"],
                    Rem => ["Rem", "rem", "%"],
                    Pow => ["Pow", "pow", "**"],
                    LShift => ["Shl", "shl", "<<"],
                    RShift => ["Shr", "shr", ">>"],
                    BitAnd => ["BitAnd", "bitand", "&"],
                    BitOr => ["BitOr", "bitor", "|"],
                    BitXor => ["BitXor", "bitxor", "^"],
                    // Range is handled specially - it constructs a Range type
                    // rather than calling a trait method
                    Range => ["Range", "range", ".."],
                }
            }

            BinOp::Comp(comp_op) => {
                use crate::core::hir_def::CompBinOp::*;

                // Comp
                match comp_op {
                    Eq => ["Eq", "eq", "=="],
                    NotEq => ["Eq", "ne", "!="],
                    Lt => ["Ord", "lt", "<"],
                    LtEq => ["Ord", "le", "<="],
                    Gt => ["Ord", "gt", ">"],
                    GtEq => ["Ord", "ge", ">="],
                }
            }

            BinOp::Logical(_) => {
                unreachable!()
            }

            BinOp::Index => ["Index", "index", "[]"],
        }
    }
}

#[derive(Clone, Copy, Debug)]
struct AugAssignOp(ArithBinOp);

impl TraitOps for AugAssignOp {
    fn triple(&self) -> [&str; 3] {
        use ArithBinOp::*;
        match self.0 {
            Add => ["AddAssign", "add_assign", "+="],
            Sub => ["SubAssign", "sub_assign", "-="],
            Mul => ["MulAssign", "mul_assign", "*="],
            Div => ["DivAssign", "div_assign", "/="],
            Rem => ["RemAssign", "rem_assign", "%="],
            Pow => ["PowAssign", "pow_assign", "**="],
            LShift => ["ShlAssign", "shl_assign", "<<="],
            RShift => ["ShrAssign", "shr_assign", ">>="],
            BitAnd => ["BitAndAssign", "bitand_assign", "&="],
            BitOr => ["BitOrAssign", "bitor_assign", "|="],
            BitXor => ["BitXorAssign", "bitxor_assign", "^="],
            // Range doesn't have an augmented assignment form
            Range => unreachable!("Range operator cannot be used in augmented assignment"),
        }
    }
}

fn is_valid_single_splice_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    ty: TyId<'db>,
    expect: crate::core::meta::QuoteHoleExpect,
) -> bool {
    use crate::core::meta::{CodeKind, QuoteHoleExpect, code_kind_from_ty};

    let inner = ty.as_capability(db).map_or(ty, |(_, inner)| inner);
    let is_expr_value = || {
        code_kind_from_ty(db, inner) == Some(CodeKind::Expr)
            || crate::core::meta::is_core_ident_ty(db, inner)
            || inner.is_type_val(db).is_some()
            || inner.is_integral(db)
            || inner.is_bool(db)
            || inner.is_string(db)
            || inner.is_core_dyn_string(db)
            || matches!(
                inner.data(db),
                TyData::TyVar(var) if matches!(var.sort, TyVarSort::String { .. } | TyVarSort::Diverging)
            )
    };
    match expect {
        QuoteHoleExpect::Expr => is_expr_value(),
        QuoteHoleExpect::StmtOrExpr | QuoteHoleExpect::BlockTopLevel => {
            code_kind_from_ty(db, inner) == Some(CodeKind::Stmts) || is_expr_value()
        }
        QuoteHoleExpect::Type => {
            code_kind_from_ty(db, inner) == Some(CodeKind::Ty)
                || inner.is_type_val(db).is_some()
                || crate::core::meta::is_core_ident_ty(db, inner)
        }
        QuoteHoleExpect::Pat => {
            code_kind_from_ty(db, inner) == Some(CodeKind::Pat)
                || crate::core::meta::is_core_ident_ty(db, inner)
        }
        QuoteHoleExpect::FieldAccess => {
            crate::core::meta::is_core_field_ty(db, inner)
                || crate::core::meta::is_core_ident_ty(db, inner)
        }
        QuoteHoleExpect::TypeHead => {
            inner.is_type_val(db).is_some() || crate::core::meta::is_core_ident_ty(db, inner)
        }
        QuoteHoleExpect::Ident => crate::core::meta::is_core_ident_ty(db, inner),
        QuoteHoleExpect::Item => code_kind_from_ty(db, inner) == Some(CodeKind::Item),
        QuoteHoleExpect::Arm => code_kind_from_ty(db, inner) == Some(CodeKind::Arm),
        QuoteHoleExpect::Spread(kind) => code_kind_from_ty(db, inner) == Some(kind),
    }
}
