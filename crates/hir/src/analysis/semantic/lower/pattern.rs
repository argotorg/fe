use common::layout::enum_tag_bits;
use cranelift_entity::EntityRef;
use num_bigint::BigInt;

use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::{
            BinaryOp, FieldIndex, SBlockId, SConst, SExpr, SLocalId, SOperand, SPlace, SStmtKind,
            STerminatorKind, SValueId, SemConstId, SemOrigin, VariantIndex, bool_const,
            bytes_const, capability::semantics::holds_carrier, int_const,
        },
        ty::{
            decision_tree::{
                Case, DecisionTree, LeafNode, Projection, ProjectionPath, SwitchNode,
                build_decision_tree, build_pattern_branch_decision_tree,
            },
            normalize::normalize_ty,
            pattern_ir::{ConstructorKind, PatternStore, ValidatedPatId, ValidatedPatKind},
            pattern_types::{
                PatternProjectionStep, apply_pattern_borrow_mode, destructure_pattern_source,
                pattern_match_expected_ty, project_pattern_child_carrier_ty,
                project_pattern_child_source_ty,
            },
            provider::AddressSpace,
            ty_check::PatBindingMode,
            ty_def::{BorrowKind, PrimTy, TyBase, TyData, TyId},
        },
    },
    hir_def::{LitKind, MatchArm, PatId, expr::CompBinOp},
};

use super::body::SmirLowerCtxt;

/// A switch node that tests an integer against literals: the tested type, the
/// keys with their blocks in case order, and the default block.
struct IntegerSwitch<'db> {
    ty: TyId<'db>,
    cases: Vec<(SemConstId<'db>, SBlockId)>,
    default: SBlockId,
}

#[derive(Clone, Copy)]
pub(super) struct PatternCarrierTy<'db>(pub(super) TyId<'db>);

#[derive(Clone, Copy)]
pub(super) struct PatternValue<'db> {
    pub(super) value: SValueId,
    // Runtime/source type threaded through pattern lowering. This intentionally
    // stays separate from validated-pattern match types and final binding types.
    pub(super) carrier_ty: PatternCarrierTy<'db>,
}

/// What a pattern destructures: a value, or a matched place whose bindings
/// take their components where they lie.
#[derive(Clone)]
pub(super) enum PatternSource<'db> {
    Value(PatternValue<'db>),
    /// A place matched by component: a `ref` or `mut` binding borrows its
    /// component's path, and the others read it, so nothing is opened on the
    /// place beyond them. The tests of an `inspected` place read what they
    /// test instead of borrowing the place. A local holding an access names
    /// what the access reaches.
    Place {
        place: SPlace<'db>,
        ty: TyId<'db>,
        provider: Option<AddressSpace>,
        inspected: bool,
    },
}

#[derive(Clone)]
struct DecisionTreeProjectionCache<'db> {
    entries: Vec<(ProjectionPath<'db>, PatternValue<'db>)>,
    carrier_tys: Vec<(ProjectionPath<'db>, TyId<'db>)>,
    /// A matched place, and what it holds: read through a read access only
    /// when a test first needs its value, and bound by component.
    place: Option<(SPlace<'db>, Option<AddressSpace>, TyId<'db>)>,
    /// Whether the matched place's tests read its value (`inspected`).
    inspected: bool,
    selected: Vec<(ProjectionPath<'db>, ConstructorKind<'db>)>,
}

fn assigned_pattern_child_carrier_ty<'db>(
    db: &'db dyn HirAnalysisDb,
    pattern_store: &PatternStore<'db>,
    parent_carrier_ty: TyId<'db>,
    child: ValidatedPatId,
    projection: PatternProjectionStep<'db>,
) -> TyId<'db> {
    let (container_ty, parent_mode) = destructure_pattern_source(db, parent_carrier_ty);
    let projected_source = project_pattern_child_source_ty(db, container_ty, projection);
    let assigned_match = pattern_store.node(child).match_ty();
    let assigned_carrier = with_source_carriers(db, projected_source, assigned_match);
    apply_pattern_borrow_mode(db, parent_mode, assigned_carrier)
}

/// `matched`, a pattern's match type, with the carriers `source` holds at the
/// same positions. A match type has none, while the carrier of a projection's
/// shape has one per access component, inside its tuples and sums too:
/// `Option<(mut T, mut T)>` matches as `Option<(T, T)>`.
fn with_source_carriers<'db>(
    db: &'db dyn HirAnalysisDb,
    source: TyId<'db>,
    matched: TyId<'db>,
) -> TyId<'db> {
    // A value of an opaque shape is held by the shape's carrier.
    if matched.as_shape_value(db).is_some() {
        return source;
    }
    let (source_base, source_args) = source.decompose_ty_app(db);
    if let Some((_, inner)) = source.as_capability(db)
        && matched.as_capability(db).is_none()
    {
        return TyId::app(db, source_base, with_source_carriers(db, inner, matched));
    }
    let (matched_base, matched_args) = matched.decompose_ty_app(db);
    if source_base != matched_base || source_args.len() != matched_args.len() {
        return matched;
    }
    source_args
        .iter()
        .zip(matched_args)
        .fold(matched_base, |ty, (&source, &matched)| {
            TyId::app(db, ty, with_source_carriers(db, source, matched))
        })
}

impl<'db> DecisionTreeProjectionCache<'db> {
    fn new(
        db: &'db dyn HirAnalysisDb,
        pattern_store: &PatternStore<'db>,
        roots: &[ValidatedPatId],
        source: PatternSource<'db>,
    ) -> Self {
        let (entries, root_ty, place, inspected) = match source {
            PatternSource::Value(root) => (
                vec![(ProjectionPath::default(), root)],
                root.carrier_ty.0,
                None,
                false,
            ),
            PatternSource::Place {
                place,
                ty,
                provider,
                inspected,
            } => (
                Vec::new(),
                if inspected {
                    ty
                } else {
                    TyId::borrow_ref_of(db, ty)
                },
                Some((place, provider, ty)),
                inspected,
            ),
        };
        let mut cache = Self {
            entries,
            carrier_tys: vec![(ProjectionPath::default(), root_ty)],
            place,
            inspected,
            selected: Vec::new(),
        };
        for root in roots {
            cache.collect_pattern_carrier_tys(
                db,
                pattern_store,
                *root,
                root_ty,
                &ProjectionPath::default(),
            );
        }
        cache
    }

    fn collect_pattern_carrier_tys(
        &mut self,
        db: &'db dyn HirAnalysisDb,
        pattern_store: &PatternStore<'db>,
        pat: ValidatedPatId,
        carrier_ty: TyId<'db>,
        path: &ProjectionPath<'db>,
    ) {
        match pattern_store.node(pat).kind() {
            ValidatedPatKind::Wildcard { .. } => {}
            ValidatedPatKind::Or(pats) => {
                for pat in pats {
                    self.collect_pattern_carrier_tys(db, pattern_store, *pat, carrier_ty, path);
                }
            }
            ValidatedPatKind::Constructor { ctor, fields } => {
                for (field_idx, field) in fields.iter().copied().enumerate() {
                    let (projection, pattern_projection) = match ctor {
                        ConstructorKind::Variant(variant, enum_ty) => (
                            Projection::VariantField {
                                variant: *variant,
                                enum_ty: *enum_ty,
                                field_idx,
                            },
                            PatternProjectionStep::VariantField {
                                variant: *variant,
                                field_idx,
                            },
                        ),
                        ConstructorKind::Type(_) => (
                            Projection::Field(field_idx),
                            PatternProjectionStep::Field(field_idx),
                        ),
                        ConstructorKind::Literal(..) => continue,
                    };
                    let child_ty = assigned_pattern_child_carrier_ty(
                        db,
                        pattern_store,
                        carrier_ty,
                        field,
                        pattern_projection,
                    );
                    let mut child_path = path.clone();
                    child_path.push(projection);
                    if let Some((_, existing)) = self
                        .carrier_tys
                        .iter()
                        .find(|(existing_path, _)| existing_path == &child_path)
                    {
                        assert_eq!(
                            *existing, child_ty,
                            "one decision-tree projection must have one carrier type"
                        );
                    } else {
                        self.carrier_tys.push((child_path.clone(), child_ty));
                    }
                    self.collect_pattern_carrier_tys(
                        db,
                        pattern_store,
                        field,
                        child_ty,
                        &child_path,
                    );
                }
            }
        }
    }

    fn get(&self, path: &ProjectionPath<'db>) -> Option<PatternValue<'db>> {
        self.entries
            .iter()
            .find_map(|(cached_path, value)| (cached_path == path).then_some(*value))
    }

    fn insert(&mut self, path: ProjectionPath<'db>, value: PatternValue<'db>) {
        if self.get(&path).is_none() {
            self.entries.push((path, value));
        }
    }

    fn carrier_ty(&self, path: &ProjectionPath<'db>) -> Option<TyId<'db>> {
        self.carrier_tys
            .iter()
            .find_map(|(candidate, ty)| (candidate == path).then_some(*ty))
    }

    fn longest_prefix(
        &self,
        path: &ProjectionPath<'db>,
    ) -> (ProjectionPath<'db>, PatternValue<'db>) {
        self.entries
            .iter()
            .filter(|(cached_path, _)| cached_path.is_prefix_of(path))
            .max_by_key(|(cached_path, _)| cached_path.len())
            .map(|(cached_path, value)| (cached_path.clone(), *value))
            .expect("decision-tree projection cache always contains the root occurrence")
    }
}

/// What a decision-tree leaf does once a pattern row is known to match.
#[derive(Clone, Copy)]
enum DecisionTreeTarget<'a> {
    /// `match` expression: lower the arm body, assign the result, jump to the
    /// join block.
    MatchArms {
        result: SLocalId,
        join_bb: SBlockId,
        arms: &'a [MatchArm],
    },
    /// Refutable single-pattern test (`if let` / `while let`): row 0 is the
    /// pattern (bind, then jump to `then_bb`), row 1 is the synthetic wildcard
    /// fallback (jump to `else_bb`).
    Branch {
        then_bb: SBlockId,
        else_bb: SBlockId,
        pat: PatId,
        /// Whether a matching leaf binds before its jump, or `then_bb` binds.
        bind: bool,
    },
}

impl DecisionTreeTarget<'_> {
    /// Where a test the tree makes on the way to arm `arm` is reported: that
    /// arm's pattern.
    fn test_origin<'db>(&self, arm: Option<usize>) -> SemOrigin<'db> {
        match self {
            Self::MatchArms { arms, .. } => arm
                .and_then(|arm| arms.get(arm))
                .map_or(SemOrigin::Synthetic, |arm| SemOrigin::Pat(arm.pat)),
            Self::Branch { pat, .. } => SemOrigin::Pat(*pat),
        }
    }
}

/// The first arm `tree` can reach.
fn first_arm(tree: &DecisionTree<'_>) -> Option<usize> {
    match tree {
        DecisionTree::Unreachable => None,
        DecisionTree::Leaf(leaf) => Some(leaf.arm_index),
        DecisionTree::Switch(switch) => switch_first_arm(switch),
    }
}

/// The leaves of `tree` where its pattern, arm 0, matches.
fn matched_leaves<'t, 'db>(tree: &'t DecisionTree<'db>, leaves: &mut Vec<&'t LeafNode<'db>>) {
    match tree {
        DecisionTree::Unreachable => {}
        DecisionTree::Leaf(leaf) => {
            if leaf.arm_index == 0 {
                leaves.push(leaf);
            }
        }
        DecisionTree::Switch(switch) => {
            for (_, subtree) in &switch.arms {
                matched_leaves(subtree, leaves);
            }
        }
    }
}

fn switch_first_arm(switch: &SwitchNode<'_>) -> Option<usize> {
    switch
        .arms
        .iter()
        .filter_map(|(_, tree)| first_arm(tree))
        .min()
}

impl<'a, 'db> SmirLowerCtxt<'a, 'db> {
    /// The checked form of the whole pattern `pat`. A body with a pattern that
    /// checking rejected isn't lowered.
    fn validated_root(&self, pat: PatId) -> ValidatedPatId {
        self.typed_body
            .pattern_root(pat)
            .expect("lowering requires checked patterns")
    }

    pub(super) fn pattern_is_irrefutable(&self, pat: PatId) -> bool {
        self.typed_body
            .pattern_store()
            .is_irrefutable(self.db, self.validated_root(pat))
    }

    pub(super) fn bind_pattern(&mut self, pat: PatId, source: PatternSource<'db>) {
        let root = self.validated_root(pat);
        let (place, ty) = match &source {
            PatternSource::Value(value) => (SPlace::new(value.value), value.carrier_ty.0),
            PatternSource::Place { place, ty, .. } => (place.clone(), *ty),
        };
        if self.may_be_linear(ty) && self.pattern_has_alternatives(root) {
            let success = self.new_block();
            let impossible = self.new_block();
            self.lower_pattern_branch(pat, source, success, impossible);
            self.set_synthetic_terminator(impossible, STerminatorKind::Unreachable);
            self.switch_to(success);
            return;
        }
        self.open_pattern(pat, root, place, ty, &ProjectionPath::default(), &[]);
        match source {
            PatternSource::Value(value) => self.bind_validated_pattern(root, value),
            PatternSource::Place {
                place,
                ty,
                provider,
                ..
            } => self.bind_validated_pattern_place(root, place, provider, ty),
        }
    }

    fn pattern_has_alternatives(&self, pat: ValidatedPatId) -> bool {
        match self.typed_body.pattern_store().node(pat).kind() {
            ValidatedPatKind::Or(_) => true,
            ValidatedPatKind::Constructor { fields, .. } => fields
                .iter()
                .any(|&field| self.pattern_has_alternatives(field)),
            ValidatedPatKind::Wildcard { .. } => false,
        }
    }

    /// The source of a pattern matched against `value`.
    pub(super) fn value_pattern_source(&self, value: SValueId) -> PatternSource<'db> {
        PatternSource::Value(self.owned_pattern_value(value, self.locals[value.index()].ty))
    }

    /// The source of a pattern that destructures `value`. A value holding an
    /// access is matched in place, so a `mut` binding of what the access
    /// reaches is an access that ends: a lane's copy is stored back then.
    pub(super) fn destructured_value_source(&self, value: SValueId) -> PatternSource<'db> {
        let ty = self.locals[value.index()].ty;
        if holds_carrier(self.db, ty) {
            PatternSource::Place {
                place: SPlace::new(value),
                ty,
                provider: None,
                inspected: true,
            }
        } else {
            self.value_pattern_source(value)
        }
    }

    /// Test `pat` against `value`, jumping to `then_bb` with the pattern's
    /// bindings assigned, or to `else_bb` if the pattern doesn't match.
    pub(super) fn lower_pattern_branch(
        &mut self,
        pat: PatId,
        source: PatternSource<'db>,
        then_bb: SBlockId,
        else_bb: SBlockId,
    ) {
        let root = self.validated_root(pat);
        let pattern_store = self.typed_body.pattern_store();
        let tree = build_pattern_branch_decision_tree(self.db, pattern_store, root);
        let mut matched = Vec::new();
        matched_leaves(&tree, &mut matched);
        // The leaves of `|` alternatives bind the same names at the same
        // paths, since an alternative binds nothing. Bindings of a place or
        // through an access bind once where the leaves meet: an access
        // binding has one definition. A value's leaves each bind from the
        // parts their tests extracted, which binding again would move twice.
        let joins = match &source {
            PatternSource::Place { .. } => true,
            PatternSource::Value(value) => holds_carrier(self.db, value.carrier_ty.0),
        };
        let bind_bb = (joins && matched.len() > 1).then(|| self.new_block());
        let mut projections =
            DecisionTreeProjectionCache::new(self.db, pattern_store, &[root], source.clone());
        self.lower_decision_tree(
            &tree,
            &mut projections,
            DecisionTreeTarget::Branch {
                then_bb: bind_bb.unwrap_or(then_bb),
                else_bb,
                pat,
                bind: bind_bb.is_none(),
            },
        );
        if let Some(bind_bb) = bind_bb {
            debug_assert!(
                matched
                    .iter()
                    .all(|leaf| leaf.bindings == matched[0].bindings)
            );
            self.switch_to(bind_bb);
            let mut projections =
                DecisionTreeProjectionCache::new(self.db, pattern_store, &[root], source);
            self.bind_decision_tree_leaf(matched[0], &mut projections);
            self.set_terminator(
                self.current,
                SemOrigin::Pat(pat),
                STerminatorKind::Goto(then_bb),
            );
        }
    }

    fn owned_pattern_value(&self, value: SValueId, carrier_ty: TyId<'db>) -> PatternValue<'db> {
        PatternValue {
            value,
            carrier_ty: PatternCarrierTy(carrier_ty),
        }
    }

    fn project_pattern_field(
        &mut self,
        origin: SemOrigin<'db>,
        base: PatternValue<'db>,
        field_idx: usize,
        assigned_ty: Option<TyId<'db>>,
    ) -> PatternValue<'db> {
        let ty = assigned_ty.unwrap_or_else(|| {
            project_pattern_child_carrier_ty(
                self.db,
                base.carrier_ty.0,
                PatternProjectionStep::Field(field_idx),
            )
        });
        let value = self.emit_expr_with_origin(
            origin,
            ty,
            SExpr::Field {
                base: SOperand::synthetic(base.value),
                field: FieldIndex(field_idx as u16),
            },
        );
        PatternValue {
            value,
            carrier_ty: PatternCarrierTy(ty),
        }
    }

    fn project_pattern_variant_field(
        &mut self,
        origin: SemOrigin<'db>,
        base: PatternValue<'db>,
        variant: crate::hir_def::EnumVariant<'db>,
        field_idx: usize,
        assigned_ty: Option<TyId<'db>>,
    ) -> PatternValue<'db> {
        let ty = assigned_ty.unwrap_or_else(|| {
            project_pattern_child_carrier_ty(
                self.db,
                base.carrier_ty.0,
                PatternProjectionStep::VariantField { variant, field_idx },
            )
        });
        let value = self.emit_expr_with_origin(
            origin,
            ty,
            SExpr::ExtractEnumField {
                value: SOperand::synthetic(base.value),
                variant: VariantIndex(variant.idx),
                field: FieldIndex(field_idx as u16),
            },
        );
        PatternValue {
            value,
            carrier_ty: PatternCarrierTy(ty),
        }
    }

    fn debug_assert_pattern_binding_ty_matches(
        &self,
        dst: crate::analysis::semantic::SLocalId,
        src: PatternValue<'db>,
    ) {
        let scope = self.body.scope();
        let src_ty = normalize_ty(self.db, src.carrier_ty.0, scope, self.assumptions);
        let dst_ty = normalize_ty(
            self.db,
            self.locals[dst.index()].ty,
            scope,
            self.assumptions,
        );
        // A by-value binding of an access's part reads through its carrier.
        let src_ty = match src_ty.as_capability(self.db) {
            Some((_, target)) if dst_ty.as_capability(self.db).is_none() => target,
            _ => src_ty,
        };
        debug_assert_eq!(
            src_ty,
            dst_ty,
            "pattern binding type drift: owner={:?} binding={:?} src_local={:?} src_local_source={:?} src_raw={:?} src_data={:?} dst_raw={:?} dst_data={:?} src={} dst={}",
            self.template_owner,
            self.locals[dst.index()].source,
            src.value,
            self.locals[src.value.index()].source,
            src.carrier_ty.0,
            src.carrier_ty.0.data(self.db),
            self.locals[dst.index()].ty,
            self.locals[dst.index()].ty.data(self.db),
            src_ty.pretty_print(self.db),
            dst_ty.pretty_print(self.db),
        );
    }

    fn validated_pattern_child_carrier_ty(
        &self,
        parent: PatternValue<'db>,
        child: ValidatedPatId,
        projection: PatternProjectionStep<'db>,
    ) -> TyId<'db> {
        assigned_pattern_child_carrier_ty(
            self.db,
            self.typed_body.pattern_store(),
            parent.carrier_ty.0,
            child,
            projection,
        )
    }

    /// Binds `pat`'s bindings to the parts of `value` they name. A part no
    /// binding names is not projected, so it stays in `value`: projecting
    /// would move it out, as a value's projection does.
    fn bind_validated_pattern(&mut self, pat: ValidatedPatId, value: PatternValue<'db>) {
        let store = self.typed_body.pattern_store();
        let kind = store.node(pat).kind().clone();
        match kind {
            ValidatedPatKind::Wildcard {
                binding: Some(binding),
            } => self.bind_value(binding.representative_pat, value),
            ValidatedPatKind::Wildcard { binding: None } => {}
            ValidatedPatKind::Constructor { ctor, fields } => match ctor {
                ConstructorKind::Variant(variant, _) => {
                    for (idx, field_pat) in fields
                        .into_iter()
                        .enumerate()
                        .filter(|(_, field)| store.binds(*field))
                    {
                        let assigned_ty = self.validated_pattern_child_carrier_ty(
                            value,
                            field_pat,
                            PatternProjectionStep::VariantField {
                                variant,
                                field_idx: idx,
                            },
                        );
                        let field = self.project_pattern_variant_field(
                            SemOrigin::Synthetic,
                            value,
                            variant,
                            idx,
                            Some(assigned_ty),
                        );
                        self.bind_validated_pattern(field_pat, field);
                    }
                }
                ConstructorKind::Type(_) => {
                    for (idx, field_pat) in fields
                        .into_iter()
                        .enumerate()
                        .filter(|(_, field)| store.binds(*field))
                    {
                        let assigned_ty = self.validated_pattern_child_carrier_ty(
                            value,
                            field_pat,
                            PatternProjectionStep::Field(idx),
                        );
                        let field = self.project_pattern_field(
                            SemOrigin::Synthetic,
                            value,
                            idx,
                            Some(assigned_ty),
                        );
                        self.bind_validated_pattern(field_pat, field);
                    }
                }
                ConstructorKind::Literal(..) => {}
            },
            ValidatedPatKind::Or(pats) => {
                if let Some(first) = pats.first() {
                    self.bind_validated_pattern(*first, value);
                }
            }
        }
    }

    /// Binds `pat`, a binding's pattern, to `value`: the value, or for a
    /// `ref` or `mut` binding the access it is or reads through.
    fn bind_value(&mut self, pat: PatId, value: PatternValue<'db>) {
        let Some(binding) = self.typed_body.pat_binding(pat) else {
            return;
        };
        let dst = self.alloc_binding_local(binding);
        let dst_ty = self.locals[dst.index()].ty;
        let by_borrow = matches!(
            self.typed_body.pat_binding_mode(pat),
            Some(PatBindingMode::Access { .. })
        );
        let source_matches_dst = {
            let scope = self.body.scope();
            normalize_ty(self.db, value.carrier_ty.0, scope, self.assumptions)
                == normalize_ty(self.db, dst_ty, scope, self.assumptions)
        };
        let needs_borrow_read = by_borrow && !source_matches_dst;
        let binding_value = if needs_borrow_read {
            PatternValue {
                value: value.value,
                carrier_ty: PatternCarrierTy(dst_ty),
            }
        } else {
            value
        };
        self.debug_assert_pattern_binding_ty_matches(dst, binding_value);
        self.push_stmt(
            SemOrigin::Pat(pat),
            SStmtKind::Assign {
                dst,
                expr: if needs_borrow_read {
                    SExpr::ReadPlace {
                        place: SPlace::new(value.value),
                    }
                } else {
                    SExpr::UseValue(SOperand::inherited(value.value))
                },
            },
        );
    }

    /// Binds `pat`'s bindings to the components of `place`, which holds a
    /// `ty`, where they lie. A component that holds an access, such as an
    /// access part of a product or of a projection's result, is matched
    /// through it: a `ref` or `mut` binding opens an access on what it
    /// reaches, and any other reads that.
    fn bind_validated_pattern_place(
        &mut self,
        pat: ValidatedPatId,
        mut place: SPlace<'db>,
        mut provider: Option<AddressSpace>,
        mut ty: TyId<'db>,
    ) {
        if through_access(self.db, &mut place, &mut ty) {
            provider = None;
        }
        let store = self.typed_body.pattern_store();
        let kind = store.node(pat).kind().clone();
        match kind {
            ValidatedPatKind::Wildcard {
                binding: Some(binding),
            } => self.bind_place_component(binding.representative_pat, place, provider),
            ValidatedPatKind::Wildcard { binding: None }
            | ValidatedPatKind::Constructor {
                ctor: ConstructorKind::Literal(..),
                ..
            } => {}
            ValidatedPatKind::Constructor { ctor, fields } => {
                for (idx, field_pat) in fields.into_iter().enumerate() {
                    let (projection, step) = match ctor {
                        ConstructorKind::Variant(variant, enum_ty) => (
                            crate::projection::Projection::VariantField {
                                variant: VariantIndex(variant.idx),
                                enum_ty,
                                field_idx: idx,
                            },
                            PatternProjectionStep::VariantField {
                                variant,
                                field_idx: idx,
                            },
                        ),
                        _ => (
                            crate::projection::Projection::Field(idx),
                            PatternProjectionStep::Field(idx),
                        ),
                    };
                    let mut component = place.clone();
                    component.path.push(projection);
                    let field_ty = project_pattern_child_source_ty(self.db, ty, step);
                    self.bind_validated_pattern_place(field_pat, component, provider, field_ty);
                }
            }
            ValidatedPatKind::Or(pats) => {
                if let Some(first) = pats.first() {
                    self.bind_validated_pattern_place(*first, place, provider, ty);
                }
            }
        }
    }

    fn validated_pat_has_access_binding(&self, pat: ValidatedPatId) -> bool {
        let store = self.typed_body.pattern_store();
        match store.node(pat).kind() {
            ValidatedPatKind::Wildcard {
                binding: Some(binding),
            } => matches!(
                self.typed_body.pat_binding_mode(binding.representative_pat),
                Some(PatBindingMode::Access { .. })
            ),
            ValidatedPatKind::Wildcard { binding: None } => false,
            ValidatedPatKind::Constructor { fields, .. } => fields
                .iter()
                .any(|&field| self.validated_pat_has_access_binding(field)),
            ValidatedPatKind::Or(pats) => pats
                .iter()
                .any(|&inner| self.validated_pat_has_access_binding(inner)),
        }
    }

    /// Marks explicit constructors on the selected pattern, before moving
    /// its bindings. Tests and wildcard arms cannot open a shell.
    fn open_pattern(
        &mut self,
        origin: PatId,
        pat: ValidatedPatId,
        place: SPlace<'db>,
        ty: TyId<'db>,
        path: &ProjectionPath<'db>,
        selected: &[(ProjectionPath<'db>, ConstructorKind<'db>)],
    ) {
        if ty.as_capability(self.db).is_some()
            || place
                .path
                .iter()
                .any(|step| matches!(step, crate::projection::Projection::Deref))
        {
            return;
        }
        let store = self.typed_body.pattern_store();
        match store.node(pat).kind() {
            ValidatedPatKind::Wildcard { .. } => {}
            ValidatedPatKind::Or(alternatives) => {
                if let Some(&matched) = alternatives
                    .iter()
                    .find(|&&alternative| pattern_matches_path(store, alternative, path, selected))
                {
                    self.open_pattern(origin, matched, place, ty, path, selected);
                }
            }
            ValidatedPatKind::Constructor { ctor, fields } => {
                if matches!(ctor, ConstructorKind::Literal(..)) {
                    return;
                }
                let ty = normalize_ty(self.db, ty, self.body.scope(), self.assumptions);
                if ty
                    .adt_def(self.db)
                    .is_some_and(|adt| adt.adt_ref(self.db).is_linear(self.db))
                    && !self.validated_pat_has_access_binding(pat)
                {
                    self.push_stmt(
                        SemOrigin::Pat(origin),
                        SStmtKind::OpenCarry {
                            place: place.clone(),
                        },
                    );
                }
                for (idx, &field) in fields.iter().enumerate() {
                    let (projection, projection_step) = pattern_child_projection(*ctor, idx);
                    let mut child = place.clone();
                    child.path.push(semantic_projection(&projection));
                    let mut child_path = path.clone();
                    child_path.push(projection);
                    let ty = project_pattern_child_source_ty(self.db, ty, projection_step);
                    self.open_pattern(origin, field, child, ty, &child_path, selected);
                }
            }
        }
    }

    fn open_leaf_pattern(&mut self, pat: PatId, projections: &DecisionTreeProjectionCache<'db>) {
        let (place, ty) = match &projections.place {
            Some((place, _, ty)) => (place.clone(), *ty),
            None => {
                let value = projections
                    .get(&ProjectionPath::default())
                    .expect("root occurrence");
                (SPlace::new(value.value), value.carrier_ty.0)
            }
        };
        self.open_pattern(
            pat,
            self.validated_root(pat),
            place,
            ty,
            &ProjectionPath::default(),
            &projections.selected,
        );
    }

    /// Binds `pat` to the component `place`: its access for a `ref` or `mut`
    /// binding, or its value.
    fn bind_place_component(
        &mut self,
        pat: PatId,
        place: SPlace<'db>,
        provider: Option<AddressSpace>,
    ) {
        let Some(binding) = self.typed_body.pat_binding(pat) else {
            return;
        };
        let dst = self.alloc_binding_local(binding);
        let expr = match self.typed_body.pat_binding_mode(pat) {
            Some(PatBindingMode::Access { kind, .. }) => SExpr::Borrow {
                place,
                kind,
                provider,
            },
            _ => SExpr::ReadPlace { place },
        };
        self.push_stmt(SemOrigin::Pat(pat), SStmtKind::Assign { dst, expr });
    }

    pub(super) fn lower_match_expr_with_decision_tree(
        &mut self,
        source: PatternSource<'db>,
        result: crate::analysis::semantic::SLocalId,
        join_bb: SBlockId,
        arms: &[MatchArm],
    ) -> SValueId {
        let roots: Vec<_> = arms
            .iter()
            .map(|arm| self.validated_root(arm.pat))
            .collect();
        let tree = build_decision_tree(self.db, self.typed_body.pattern_store(), &roots);
        let mut projections = DecisionTreeProjectionCache::new(
            self.db,
            self.typed_body.pattern_store(),
            &roots,
            source,
        );
        let target = DecisionTreeTarget::MatchArms {
            result,
            join_bb,
            arms,
        };
        let join_reachable = self.lower_decision_tree(&tree, &mut projections, target);
        self.switch_to(join_bb);
        if join_reachable {
            self.hold_defined(result);
        } else {
            self.set_synthetic_terminator(join_bb, STerminatorKind::Goto(join_bb));
        }
        result
    }

    fn lower_decision_tree(
        &mut self,
        tree: &DecisionTree<'db>,
        projections: &mut DecisionTreeProjectionCache<'db>,
        target: DecisionTreeTarget<'_>,
    ) -> bool {
        match tree {
            DecisionTree::Unreachable => match target {
                DecisionTreeTarget::MatchArms { .. } => {
                    self.set_synthetic_terminator(self.current, STerminatorKind::Unreachable);
                    false
                }
                DecisionTreeTarget::Branch { else_bb, .. } => {
                    self.set_synthetic_terminator(self.current, STerminatorKind::Goto(else_bb));
                    true
                }
            },
            DecisionTree::Leaf(leaf) => match target {
                // An arm's scope holds what it binds. An arm with an
                // or-pattern inside, `S { k: 0 | 1, a }`, has a leaf for each
                // alternative, each lowering the arm anew with locals of its
                // own, as each path lowers a compound yield's element.
                DecisionTreeTarget::MatchArms {
                    result,
                    join_bb,
                    arms,
                } => {
                    let bindings = self.binding_locals.clone();
                    self.push_drop_scope(true);
                    let arm = &arms[leaf.arm_index];
                    self.open_leaf_pattern(arm.pat, projections);
                    self.bind_decision_tree_leaf(leaf, projections);
                    let arm_value = self.lower_expr(arm.body);
                    let falls = !self.is_terminated(self.current);
                    if falls {
                        // The arm's value passes to the join, which takes it.
                        let arm_value = self.take_operand(arm.body, arm_value);
                        self.assign_branch_result(result, SOperand::expr(arm_value, arm.body));
                    }
                    self.pop_drop_scope(None);
                    self.binding_locals = bindings;
                    if falls {
                        self.set_terminator(
                            self.current,
                            SemOrigin::Pat(arm.pat),
                            STerminatorKind::Goto(join_bb),
                        );
                    }
                    falls
                }
                DecisionTreeTarget::Branch {
                    then_bb,
                    else_bb,
                    bind,
                    pat,
                } => {
                    if leaf.arm_index == 0 {
                        self.open_leaf_pattern(pat, projections);
                        if bind {
                            self.bind_decision_tree_leaf(leaf, projections);
                        }
                        let origin = target.test_origin(Some(0));
                        self.set_terminator(self.current, origin, STerminatorKind::Goto(then_bb));
                    } else {
                        self.set_synthetic_terminator(self.current, STerminatorKind::Goto(else_bb));
                    }
                    true
                }
            },
            DecisionTree::Switch(switch) => {
                self.lower_decision_tree_switch(switch, projections, target)
            }
        }
    }

    fn lower_decision_tree_switch(
        &mut self,
        switch: &SwitchNode<'db>,
        projections: &mut DecisionTreeProjectionCache<'db>,
        target: DecisionTreeTarget<'_>,
    ) -> bool {
        // A struct or tuple has one constructor, so an inspected place's tests
        // read only the components they test below it.
        if projections.inspected
            && let [(Case::Constructor(ConstructorKind::Type(_)), tree)] = switch.arms.as_slice()
        {
            return self.lower_decision_tree(tree, projections, target);
        }
        let origin = target.test_origin(switch_first_arm(switch));
        let occurrence = self.project_decision_tree_path(origin, projections, &switch.occurrence);
        let case_blocks = switch
            .arms
            .iter()
            .map(|(case, tree)| (case, tree, self.new_block()))
            .collect::<Vec<_>>();

        let mut enum_ty = None;
        let mut enum_cases = Vec::new();
        let mut enum_default = None;
        let mut is_enum_switch = true;
        for (case, _, case_bb) in &case_blocks {
            match case {
                Case::Constructor(ConstructorKind::Variant(variant, case_enum_ty)) => {
                    if enum_ty.is_some_and(|ty| ty != *case_enum_ty) {
                        is_enum_switch = false;
                        break;
                    }
                    enum_ty = Some(*case_enum_ty);
                    enum_cases.push((VariantIndex(variant.idx), *case_bb));
                }
                Case::Default => enum_default = Some(*case_bb),
                Case::Constructor(_) => {
                    is_enum_switch = false;
                    break;
                }
            }
        }

        if is_enum_switch && enum_ty.is_some() {
            // The switch reads the scrutinee's representation: a sum yield
            // shape's payload is a carrier.
            let enum_ty = self.projectable_place_ty(self.locals[occurrence.value.index()].ty);
            self.set_terminator(
                self.current,
                origin,
                STerminatorKind::MatchEnum {
                    value: SOperand::synthetic(occurrence.value),
                    enum_ty,
                    cases: enum_cases.into_boxed_slice(),
                    default: enum_default,
                },
            );
        } else if let Some(IntegerSwitch { ty, cases, default }) =
            self.integer_switch_cases(occurrence.value, &case_blocks)
        {
            // One switch on the integer, as a contract's selector is switched
            // on. How it becomes code (a chain, a search or a table) is the
            // backend's choice.
            self.set_terminator(
                self.current,
                origin,
                STerminatorKind::SwitchInt {
                    value: SOperand::synthetic(occurrence.value),
                    ty,
                    cases: cases.into_boxed_slice(),
                    default,
                },
            );
        } else {
            let mut dispatch_bb = self.current;
            for (idx, (case, case_tree, case_bb)) in case_blocks.iter().enumerate() {
                if idx > 0 {
                    self.switch_to(dispatch_bb);
                }
                // A switch's cases cover every value, so the last one needs no
                // test.
                let is_last = idx + 1 == case_blocks.len();
                match case {
                    Case::Default | Case::Constructor(ConstructorKind::Type(_)) => {
                        self.set_synthetic_terminator(
                            self.current,
                            STerminatorKind::Goto(*case_bb),
                        );
                        break;
                    }
                    Case::Constructor(_) if is_last => {
                        self.set_synthetic_terminator(
                            self.current,
                            STerminatorKind::Goto(*case_bb),
                        );
                        break;
                    }
                    Case::Constructor(ctor) => {
                        let test = match ctor {
                            ConstructorKind::Literal(lit, ty) => {
                                let rhs = self.literal_pattern_value(*ty, *lit);
                                SExpr::Binary {
                                    op: BinaryOp::Comp(CompBinOp::Eq),
                                    lhs: SOperand::synthetic(occurrence.value),
                                    rhs: SOperand::synthetic(rhs),
                                }
                            }
                            ConstructorKind::Variant(variant, _) => SExpr::IsEnumVariant {
                                value: SOperand::synthetic(occurrence.value),
                                variant: VariantIndex(variant.idx),
                            },
                            ConstructorKind::Type(_) => unreachable!(),
                        };
                        let next_bb = self.new_block();
                        let origin = target.test_origin(first_arm(case_tree));
                        let cond = self.emit_expr_with_origin(origin, TyId::bool(self.db), test);
                        self.set_terminator(
                            self.current,
                            origin,
                            STerminatorKind::Branch {
                                cond: SOperand::synthetic(cond),
                                then_bb: *case_bb,
                                else_bb: next_bb,
                            },
                        );
                        dispatch_bb = next_bb;
                    }
                }
            }
        }

        let mut join_reachable = false;
        for (case, subtree, block) in case_blocks {
            self.switch_to(block);
            let mut subtree_projections = projections.clone();
            if let Case::Constructor(ctor) = case {
                subtree_projections
                    .selected
                    .push((switch.occurrence.clone(), *ctor));
            }
            join_reachable |= self.lower_decision_tree(subtree, &mut subtree_projections, target);
        }
        join_reachable
    }

    fn bind_decision_tree_leaf(
        &mut self,
        leaf: &LeafNode<'db>,
        projections: &mut DecisionTreeProjectionCache<'db>,
    ) {
        if let Some((place, provider, place_ty)) = projections.place.clone() {
            for (binding_ref, path) in &leaf.bindings {
                let (component, _, behind_access) =
                    pattern_place_component(self.db, place.clone(), place_ty, path);
                self.bind_place_component(
                    binding_ref.representative_pat,
                    component,
                    provider.filter(|_| !behind_access),
                );
            }
            return;
        }
        for (binding_ref, path) in &leaf.bindings {
            if let Some(binding) = self.typed_body.pat_binding(binding_ref.representative_pat) {
                let dst = self.alloc_binding_local(binding);
                let origin = SemOrigin::Pat(binding_ref.representative_pat);
                let src = self.project_decision_tree_path(origin, projections, path);
                self.debug_assert_pattern_binding_ty_matches(dst, src);
                self.push_stmt(
                    origin,
                    SStmtKind::Assign {
                        dst,
                        expr: SExpr::UseValue(SOperand::inherited(src.value)),
                    },
                );
            }
        }
    }

    /// The value at `path` of the scrutinee, read where `origin` reports.
    fn project_decision_tree_path(
        &mut self,
        origin: SemOrigin<'db>,
        projections: &mut DecisionTreeProjectionCache<'db>,
        path: &ProjectionPath<'db>,
    ) -> PatternValue<'db> {
        if let Some(value) = projections.get(path) {
            return value;
        }
        // Inspect the tested component at its original place. Projecting
        // a non-Copy payload out of a temporary inspection would move it
        // into a second owner. Bindings take it only on the selected edge.
        if projections.inspected
            && let Some((place, _, ty)) = projections.place.clone()
        {
            let (place, ty, behind_access) = pattern_place_component(self.db, place, ty, path);
            let (ty, read) = if behind_access {
                (
                    TyId::borrow_ref_of(self.db, ty),
                    SExpr::Borrow {
                        place,
                        kind: BorrowKind::Ref,
                        provider: None,
                    },
                )
            } else {
                (ty, SExpr::InspectPlace { place })
            };
            let value = self.emit_expr_with_origin(origin, ty, read);
            return self.owned_pattern_value(value, ty);
        }
        // A borrowed match reuses one access until the last test.
        if projections.entries.is_empty()
            && let Some((place, provider, _)) = projections.place.clone()
        {
            let root_path = ProjectionPath::default();
            let carrier_ty = projections
                .carrier_ty(&root_path)
                .expect("a matched place has a root carrier type");
            let read = SExpr::Borrow {
                place,
                kind: BorrowKind::Ref,
                provider,
            };
            let value = self.emit_expr_with_origin(origin, carrier_ty, read);
            projections.insert(
                root_path,
                PatternValue {
                    value,
                    carrier_ty: PatternCarrierTy(carrier_ty),
                },
            );
        }

        let (mut current_path, mut value) = projections.longest_prefix(path);
        for projection in path
            .strip_prefix(&current_path)
            .expect("longest cached prefix should be a prefix")
            .iter()
        {
            current_path.push(projection.clone());
            value = self.project_decision_tree_value(
                origin,
                value,
                projection,
                projections.carrier_ty(&current_path),
            );
            projections.insert(current_path.clone(), value);
        }
        value
    }

    fn project_decision_tree_value(
        &mut self,
        origin: SemOrigin<'db>,
        base: PatternValue<'db>,
        projection: &Projection<'db>,
        assigned_ty: Option<TyId<'db>>,
    ) -> PatternValue<'db> {
        match projection {
            Projection::Field(field) => {
                self.project_pattern_field(origin, base, *field, assigned_ty)
            }
            Projection::VariantField {
                variant, field_idx, ..
            } => {
                self.project_pattern_variant_field(origin, base, *variant, *field_idx, assigned_ty)
            }
            Projection::Discriminant => {
                let ty = enum_tag_ty(
                    self.db,
                    pattern_match_expected_ty(self.db, base.carrier_ty.0),
                );
                let value = self.emit_expr_with_origin(
                    origin,
                    ty,
                    SExpr::GetEnumTag {
                        value: SOperand::synthetic(base.value),
                    },
                );
                PatternValue {
                    value,
                    carrier_ty: PatternCarrierTy(ty),
                }
            }
            Projection::Deref => {
                panic!("decision-tree lowering does not support deref projections yet")
            }
            Projection::Index(_) | Projection::Entry(_) => {
                panic!("decision-tree lowering does not support index projections yet")
            }
        }
    }

    /// The value an integer or byte literal pattern of type `ty` matches.
    fn literal_int_key(&self, ty: TyId<'db>, lit: LitKind<'db>) -> Option<SemConstId<'db>> {
        match lit {
            LitKind::Int(int_id) => Some(int_const(
                self.db,
                ty,
                BigInt::from(int_id.data(self.db).clone()),
            )),
            LitKind::Byte(byte) => Some(int_const(self.db, ty, BigInt::from(byte))),
            LitKind::String(_) | LitKind::Bool(_) => None,
        }
    }

    /// The type, keys and default of a switch node that tests an integer
    /// against literals: every case is an integer or byte literal or the
    /// default, and there is at least one literal. The keys are in the order
    /// of the node's cases. `bool` and string matches are not integer
    /// switches.
    fn integer_switch_cases(
        &self,
        occurrence: SValueId,
        case_blocks: &[(&Case<'db>, &DecisionTree<'db>, SBlockId)],
    ) -> Option<IntegerSwitch<'db>> {
        // Match `place_for_local` in normalization, which strips a single
        // capability layer when reading a scalar scrutinee.
        let local_ty = self.locals[occurrence.index()].ty;
        let ty = local_ty
            .as_capability(self.db)
            .map_or(local_ty, |(_, inner)| inner);
        if !ty.as_prim(self.db).is_some_and(PrimTy::is_integral) {
            return None;
        }
        let mut cases = Vec::new();
        let mut default = None;
        for (case, _, case_bb) in case_blocks {
            match case {
                Case::Constructor(ConstructorKind::Literal(lit, lit_ty)) => {
                    let case_ty = lit_ty
                        .as_capability(self.db)
                        .map_or(*lit_ty, |(_, inner)| inner);
                    if case_ty != ty {
                        return None;
                    }
                    let key = self.literal_int_key(ty, *lit)?;
                    assert!(
                        cases.iter().all(|(seen, _)| *seen != key),
                        "an integer switch has one case for each key: {}",
                        key.pretty_print(self.db),
                    );
                    cases.push((key, *case_bb));
                }
                Case::Default if default.is_none() => default = Some(*case_bb),
                Case::Default | Case::Constructor(_) => return None,
            }
        }
        if cases.is_empty() {
            return None;
        }
        // The integer constructor space is open, so the tree always ends in
        // a default case.
        let default = default.expect("a switch on an integer has a default case");
        Some(IntegerSwitch { ty, cases, default })
    }

    fn literal_pattern_value(&mut self, ty: TyId<'db>, lit: LitKind<'db>) -> SValueId {
        let value = match lit {
            LitKind::Int(_) | LitKind::Byte(_) => self
                .literal_int_key(ty, lit)
                .expect("an integer or byte literal has an integer key"),
            LitKind::String(string_id) => {
                let mut bytes = string_id.data(self.db).as_bytes().to_vec();
                if let Some(capacity) = self.fixed_string_capacity_bytes(ty)
                    && bytes.len() < capacity
                {
                    let mut padded = vec![0u8; capacity - bytes.len()];
                    padded.extend(bytes);
                    bytes = padded;
                }
                bytes_const(self.db, ty, bytes)
            }
            LitKind::Bool(value) => bool_const(self.db, value),
        };
        self.emit_expr(
            ty,
            SExpr::Const(SConst::from_trusted_source(self.db, value)),
        )
    }
}

pub(crate) fn enum_tag_ty<'db>(db: &'db dyn HirAnalysisDb, enum_ty: TyId<'db>) -> TyId<'db> {
    let variant_count = enum_ty
        .as_enum(db)
        .map_or(0, |enum_| enum_.len_variants(db));
    let prim = match enum_tag_bits(variant_count) {
        8 => PrimTy::U8,
        16 => PrimTy::U16,
        32 => PrimTy::U32,
        64 => PrimTy::U64,
        _ => unreachable!("enum tag width must be a primitive integer width"),
    };
    TyId::new(db, TyData::TyBase(TyBase::Prim(prim)))
}

/// The component at `path` of `place`, which holds a `ty`, matched through each
/// access on the way; what it holds; and whether it lies behind an access.
fn pattern_place_component<'db>(
    db: &'db dyn HirAnalysisDb,
    mut place: SPlace<'db>,
    mut ty: TyId<'db>,
    path: &ProjectionPath<'db>,
) -> (SPlace<'db>, TyId<'db>, bool) {
    let mut behind_access = through_access(db, &mut place, &mut ty);
    for projection in path.iter() {
        let step = match projection {
            Projection::Field(field) => PatternProjectionStep::Field(*field),
            Projection::VariantField {
                variant, field_idx, ..
            } => PatternProjectionStep::VariantField {
                variant: *variant,
                field_idx: *field_idx,
            },
            _ => unreachable!("a pattern binds through fields and variant fields"),
        };
        place.path.push(semantic_projection(projection));
        ty = project_pattern_child_source_ty(db, ty, step);
        behind_access |= through_access(db, &mut place, &mut ty);
    }
    (place, ty, behind_access)
}

/// Follows `place`, which holds a `ty`, through the access `ty` is, if it is
/// one. A local's place is already what its carrier reaches.
fn through_access<'db>(
    db: &'db dyn HirAnalysisDb,
    place: &mut SPlace<'db>,
    ty: &mut TyId<'db>,
) -> bool {
    let Some((_, target)) = ty.as_capability(db) else {
        return false;
    };
    if !place.path.is_empty() {
        place.push_deref();
    }
    *ty = target;
    true
}

fn pattern_child_projection<'db>(
    constructor: ConstructorKind<'db>,
    field_idx: usize,
) -> (Projection<'db>, PatternProjectionStep<'db>) {
    match constructor {
        ConstructorKind::Variant(variant, enum_ty) => (
            Projection::VariantField {
                variant,
                enum_ty,
                field_idx,
            },
            PatternProjectionStep::VariantField { variant, field_idx },
        ),
        ConstructorKind::Type(_) => (
            Projection::Field(field_idx),
            PatternProjectionStep::Field(field_idx),
        ),
        ConstructorKind::Literal(..) => unreachable!("literal pattern has no children"),
    }
}

/// Selects an or-pattern alternative using the constructors already tested
/// on the route to its match leaf.
fn pattern_matches_path<'db>(
    store: &PatternStore<'db>,
    pat: ValidatedPatId,
    path: &ProjectionPath<'db>,
    selected: &[(ProjectionPath<'db>, ConstructorKind<'db>)],
) -> bool {
    match store.node(pat).kind() {
        ValidatedPatKind::Wildcard { .. } => true,
        ValidatedPatKind::Or(pats) => pats
            .iter()
            .any(|&pat| pattern_matches_path(store, pat, path, selected)),
        ValidatedPatKind::Constructor { ctor, fields } => {
            (matches!(ctor, ConstructorKind::Type(_))
                || selected
                    .iter()
                    .any(|(tested, matched)| tested == path && matched == ctor))
                && fields.iter().enumerate().all(|(idx, &field)| {
                    let (projection, _) = pattern_child_projection(*ctor, idx);
                    let mut child = path.clone();
                    child.push(projection);
                    pattern_matches_path(store, field, &child, selected)
                })
        }
    }
}

/// A decision-tree path step as a place's projection.
fn semantic_projection<'db>(
    projection: &Projection<'db>,
) -> crate::projection::Projection<TyId<'db>, VariantIndex, SLocalId> {
    match projection {
        Projection::Field(field) => crate::projection::Projection::Field(*field),
        Projection::VariantField {
            variant,
            enum_ty,
            field_idx,
        } => crate::projection::Projection::VariantField {
            variant: VariantIndex(variant.idx),
            enum_ty: *enum_ty,
            field_idx: *field_idx,
        },
        Projection::Discriminant => crate::projection::Projection::Discriminant,
        Projection::Index(_) | Projection::Entry(_) | Projection::Deref => {
            unreachable!("a pattern binds through fields and variant fields")
        }
    }
}
