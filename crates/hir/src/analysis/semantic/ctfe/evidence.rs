//! Package evidence: which packages' `unsafe` code an analysis relies on.
//!
//! The policy that judges it lives in `access::trust`; nothing here knows which
//! packages a build trusts.

use common::ingot::Ingot;
use rustc_hash::FxHashSet;
use salsa::SalsaValue;

use crate::{
    analysis::{
        HirAnalysisDb,
        semantic::{SemanticInstance, access::TrustSite},
        ty::ty_check::BodyOwner,
    },
    hir_def::{HirIngot, TopLevelMod},
};

/// One package's unsafe code that an item relies on: the package that wrote it,
/// the body that relies on it, and where.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, SalsaValue)]
pub struct Reliance<'db> {
    pub author: Ingot<'db>,
    pub user: BodyOwner<'db>,
    pub site: TrustSite<'db>,
}

#[salsa::interned]
#[derive(Debug)]
pub struct EvidenceSet<'db> {
    #[returns(ref)]
    pub entries: Box<[Reliance<'db>]>,
}

/// The packages whose unsafe code is relied on, one entry per author package
/// (the first found). Empty is the common case and costs nothing.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, SalsaValue)]
pub struct PackageEvidence<'db>(Option<EvidenceSet<'db>>);

impl<'db> PackageEvidence<'db> {
    pub fn entries(self, db: &'db dyn HirAnalysisDb) -> &'db [Reliance<'db>] {
        match self.0 {
            Some(set) => set.entries(db),
            None => &[],
        }
    }
}

/// Evidence being gathered for one query.
#[derive(Clone, Debug, Default)]
pub(crate) struct EvidenceBuilder<'db> {
    entries: Vec<Reliance<'db>>,
}

impl<'db> EvidenceBuilder<'db> {
    /// Adds `reliance` unless an entry of its author is already present.
    pub(crate) fn push(&mut self, reliance: Reliance<'db>) {
        if !self
            .entries
            .iter()
            .any(|entry| entry.author == reliance.author)
        {
            self.entries.push(reliance);
        }
    }

    pub(crate) fn finish(self, db: &'db dyn HirAnalysisDb) -> PackageEvidence<'db> {
        if self.entries.is_empty() {
            PackageEvidence::default()
        } else {
            PackageEvidence(Some(EvidenceSet::new(db, self.entries.into_boxed_slice())))
        }
    }
}

/// The packages of the dependency graph, other than the embedded libraries,
/// that contain any `unsafe` fn, `unsafe impl` or `unsafe` block. When this
/// is empty no code can rely on unsafe code of a package that needs trust.
#[salsa::tracked(returns(ref))]
pub fn graph_unsafe_ingots<'db>(
    db: &'db dyn HirAnalysisDb,
    graph: common::dependencies::DependencyGraph,
) -> FxHashSet<Ingot<'db>> {
    let workspace = db.workspace();
    let mut found = FxHashSet::default();
    for url in graph.petgraph(db).node_weights() {
        if common::stdlib::is_embedded_builtin(url) {
            continue;
        }
        let Some(ingot) = workspace.containing_ingot(db, url.clone()) else {
            continue;
        };
        if ingot_has_unsafe(db, ingot) {
            found.insert(ingot);
        }
    }
    found
}

/// The packages of the dependency graph, other than the embedded libraries,
/// that contain an `unsafe impl`.
#[salsa::tracked(returns(ref))]
pub fn graph_unsafe_impl_ingots<'db>(
    db: &'db dyn HirAnalysisDb,
    graph: common::dependencies::DependencyGraph,
) -> FxHashSet<Ingot<'db>> {
    let workspace = db.workspace();
    let mut found = FxHashSet::default();
    for url in graph.petgraph(db).node_weights() {
        if common::stdlib::is_embedded_builtin(url) {
            continue;
        }
        let Some(ingot) = workspace.containing_ingot(db, url.clone()) else {
            continue;
        };
        if ingot_has_unsafe_impl(db, ingot) {
            found.insert(ingot);
        }
    }
    found
}

/// Whether `top_mod` contains an `unsafe` function, `unsafe impl`, or `unsafe`
/// block, without forcing on-demand function bodies into HIR.
#[salsa::tracked(returns(copy))]
fn module_has_unsafe<'db>(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> bool {
    if !top_mod.file(db).text(db).contains("unsafe") {
        return false;
    }
    let root = parser::SyntaxNode::new_root(
        crate::core::lower::parse_file_impl(db, top_mod)
            .root
            .clone(),
    );
    if root
        .descendants()
        .any(|node| node.kind() == parser::SyntaxKind::UnsafeExpr)
    {
        return true;
    }
    top_mod
        .all_impl_traits(db)
        .iter()
        .any(|implementation| implementation.is_unsafe(db))
        || top_mod.all_funcs(db).iter().any(|func| func.is_unsafe(db))
}

#[salsa::tracked(returns(copy))]
fn module_has_unsafe_impl<'db>(db: &'db dyn HirAnalysisDb, top_mod: TopLevelMod<'db>) -> bool {
    if !top_mod.file(db).text(db).contains("unsafe") {
        return false;
    }
    top_mod
        .all_impl_traits(db)
        .iter()
        .any(|implementation| implementation.is_unsafe(db))
}

#[salsa::tracked(returns(copy))]
fn ingot_has_unsafe<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    ingot
        .all_modules(db)
        .iter()
        .any(|&top_mod| module_has_unsafe(db, top_mod))
}

#[salsa::tracked(returns(copy))]
fn ingot_has_unsafe_impl<'db>(db: &'db dyn HirAnalysisDb, ingot: Ingot<'db>) -> bool {
    ingot
        .all_modules(db)
        .iter()
        .any(|&top_mod| module_has_unsafe_impl(db, top_mod))
}

/// Whether code in `origin`, naming only what `what` holds, sees nothing but
/// the embedded libraries: `origin` is one of them, and every type, trait and
/// function that `what` names lies in one. Such code sees only the
/// implementations of the embedded libraries (the implementations visible to a
/// trait goal are those of the ingot it is solved in and of the ingots of the
/// types it names), so no package that needs trust can be relied on by it. The
/// answer does not read the dependency graph: a build of the embedded libraries
/// stays valid when a user's package changes. Anything not plainly inside them
/// (a closure, a constant not yet evaluated) makes the answer `false`.
pub fn within_embedded_libraries<'db, T>(
    db: &'db dyn HirAnalysisDb,
    origin: Ingot<'db>,
    what: &T,
) -> bool
where
    T: crate::analysis::ty::visitor::TyVisitable<'db> + ?Sized,
{
    use crate::analysis::ty::{
        const_ty::{ConstTyData, ConstTyId},
        ty_def::{AssocTy, ClosureTy, TyId},
        visitor::{TyVisitor, walk_assoc_ty, walk_const_ty, walk_ty},
    };

    struct Embedded<'db> {
        db: &'db dyn HirAnalysisDb,
        visited: FxHashSet<TyId<'db>>,
        only: bool,
    }
    impl<'db> Embedded<'db> {
        fn ingot(&mut self, ingot: Ingot<'db>) {
            self.only &= common::stdlib::is_embedded_builtin(ingot.base(self.db));
        }
    }
    impl<'db> TyVisitor<'db> for Embedded<'db> {
        fn db(&self) -> &'db dyn HirAnalysisDb {
            self.db
        }
        fn visit_ty(&mut self, ty: TyId<'db>) {
            if !self.only || !self.visited.insert(ty) {
                return;
            }
            walk_ty(self, ty);
        }
        fn visit_app(&mut self, abs: TyId<'db>, arg: TyId<'db>) {
            if !self.only {
                return;
            }
            self.visit_ty(abs);
            if self.only {
                self.visit_ty(arg);
            }
        }
        fn visit_adt(&mut self, adt: crate::analysis::ty::adt_def::AdtDef<'db>) {
            self.ingot(adt.ingot(self.db));
        }
        fn visit_contract(&mut self, contract: crate::hir_def::Contract<'db>) {
            self.ingot(contract.top_mod(self.db).ingot(self.db));
        }
        fn visit_func(&mut self, func: crate::hir_def::CallableDef<'db>) {
            self.ingot(func.ingot(self.db));
        }
        fn visit_closure(&mut self, _: ClosureTy<'db>) {
            self.only = false;
        }
        fn visit_assoc_ty(&mut self, assoc_ty: &AssocTy<'db>) {
            if !self.only {
                return;
            }
            self.ingot(assoc_ty.trait_.def(self.db).top_mod(self.db).ingot(self.db));
            if self.only {
                walk_assoc_ty(self, assoc_ty);
            }
        }
        fn visit_const_ty(&mut self, const_ty: &ConstTyId<'db>) {
            if !self.only {
                return;
            }
            if matches!(const_ty.data(self.db), ConstTyData::UnEvaluated { .. }) {
                self.only = false;
                return;
            }
            walk_const_ty(self, const_ty);
        }
    }

    if !common::stdlib::is_embedded_builtin(origin.base(db)) {
        return false;
    }
    let mut embedded = Embedded {
        db,
        visited: FxHashSet::default(),
        only: true,
    };
    what.visit_with(&mut embedded);
    embedded.only
}

/// Whether `instance` sees nothing but the embedded libraries
/// (`within_embedded_libraries`): its owner, and its arguments, effect
/// providers and impl environment, and the proofs the call supplies, which
/// select only implementations written there.
#[salsa::tracked(returns(copy))]
pub fn instance_in_embedded_libraries<'db>(
    db: &'db dyn HirAnalysisDb,
    instance: SemanticInstance<'db>,
) -> bool {
    let key = instance.key(db);
    within_embedded_libraries(db, key.owner(db).scope().ingot(db), &key)
        && key
            .evidence(db)
            .entries(db)
            .iter()
            .flatten()
            .all(|&evidence| evidence_in_embedded_libraries(db, evidence))
}

/// Whether the proof `evidence` selects only implementations written in the
/// embedded libraries (the types it names are visited with the instance).
#[salsa::tracked(returns(copy))]
fn evidence_in_embedded_libraries<'db>(
    db: &'db dyn HirAnalysisDb,
    evidence: crate::analysis::ty::evidence::EvidenceId<'db>,
) -> bool {
    use crate::analysis::ty::{evidence::Evidence, trait_def::ImplementorOrigin};
    match evidence.data(db) {
        Evidence::Assumption(_) => true,
        Evidence::Impl {
            selected, conds, ..
        } => {
            (match selected.origin(db) {
                ImplementorOrigin::Hir(implementation) => common::stdlib::is_embedded_builtin(
                    implementation.top_mod(db).ingot(db).base(db),
                ),
                // A contract's own implementation is a user's.
                ImplementorOrigin::VirtualContract(_) => false,
                // A callable's implementation and the structural ones are the
                // compiler's; the types they name are visited with the key.
                ImplementorOrigin::Assumption
                | ImplementorOrigin::Callable
                | ImplementorOrigin::Structural => true,
            }) && conds
                .iter()
                .all(|&cond| evidence_in_embedded_libraries(db, cond))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_db::HirAnalysisTestDb;

    #[test]
    fn within_embedded_libraries_deduplicates_shared_type_dag() {
        use common::stdlib::HasBuiltinCore;

        use crate::{
            analysis::ty::adt_def::AdtRef, analysis::ty::ty_def::TyId, core::adt_lower::lower_adt,
        };

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone("user_dag.fe".into(), "pub struct User {}\n");
        let (module, _) = db.top_mod(file);
        let user = module.all_structs(&db)[0];
        let user_ty = TyId::adt(&db, lower_adt(&db, AdtRef::Struct(user)));

        let mut cur = TyId::u8(&db);
        for _ in 0..30 {
            cur = TyId::tuple_with_elems(&db, &[cur, cur]);
        }
        assert!(within_embedded_libraries(&db, db.builtin_core(), &cur));

        let mut mixed = TyId::tuple_with_elems(&db, &[cur, user_ty]);
        for _ in 0..10 {
            mixed = TyId::tuple_with_elems(&db, &[mixed, cur]);
        }
        assert!(!within_embedded_libraries(&db, db.builtin_core(), &mixed));
    }

    #[test]
    fn evidence_in_embedded_libraries_memoizes_shared_proof_dag() {
        use crate::analysis::ty::{
            adt_def::AdtRef,
            evidence::{Evidence, EvidenceId},
            trait_def::{ImplementorId, ImplementorOrigin, TraitInstId},
            ty_def::TyId,
        };
        use crate::core::adt_lower::lower_adt;
        use common::indexmap::IndexMap;

        let mut db = HirAnalysisTestDb::default();
        let file = db.new_stand_alone(
            "proof_dag.fe".into(),
            "pub struct User {}\npub trait Tr {}\nimpl Tr for User {}\n",
        );
        let (module, _) = db.top_mod(file);
        let user = module.all_structs(&db)[0];
        let user_ty = TyId::adt(&db, lower_adt(&db, AdtRef::Struct(user)));
        let tr = module.all_traits(&db)[0];
        let user_impl = module.all_impl_traits(&db)[0];
        let inst = TraitInstId::new_simple(&db, tr, vec![user_ty]);

        let structural = ImplementorId::new(
            &db,
            inst,
            Vec::new(),
            IndexMap::new(),
            ImplementorOrigin::Structural,
        );
        let mut embedded_dag = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: structural,
                instantiated: structural,
                conds: Vec::new(),
            },
        );
        for _ in 0..30 {
            embedded_dag = EvidenceId::new(
                &db,
                Evidence::Impl {
                    selected: structural,
                    instantiated: structural,
                    conds: vec![embedded_dag, embedded_dag],
                },
            );
        }
        assert!(evidence_in_embedded_libraries(&db, embedded_dag));

        let user_origin = ImplementorId::new(
            &db,
            inst,
            Vec::new(),
            IndexMap::new(),
            ImplementorOrigin::Hir(user_impl),
        );
        let user_leaf = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: user_origin,
                instantiated: user_origin,
                conds: Vec::new(),
            },
        );
        let mut mixed_dag = EvidenceId::new(
            &db,
            Evidence::Impl {
                selected: structural,
                instantiated: structural,
                conds: vec![embedded_dag, user_leaf],
            },
        );
        for _ in 0..10 {
            mixed_dag = EvidenceId::new(
                &db,
                Evidence::Impl {
                    selected: structural,
                    instantiated: structural,
                    conds: vec![mixed_dag, embedded_dag],
                },
            );
        }
        assert!(!evidence_in_embedded_libraries(&db, mixed_dag));
    }

    #[test]
    fn module_has_unsafe_detects_headers_and_blocks_without_lowering_bodies() {
        let mut db = HirAnalysisTestDb::default();
        let safe = db.new_stand_alone(
            "safe_only.fe".into(),
            "// unsafe comment\n\
             pub unsafe trait Marker {}\n\
             pub fn safe() -> usize { 1 }\n",
        );
        let (safe_mod, _) = db.top_mod(safe);
        assert!(!module_has_unsafe(&db, safe_mod));
        assert!(!module_has_unsafe_impl(&db, safe_mod));

        let unsafe_fn = db.new_stand_alone(
            "unsafe_fn.fe".into(),
            "pub unsafe fn raw() -> usize { 1 }\n",
        );
        let (unsafe_fn_mod, _) = db.top_mod(unsafe_fn);
        assert!(module_has_unsafe(&db, unsafe_fn_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_fn_mod));

        let unsafe_impl = db.new_stand_alone(
            "unsafe_impl.fe".into(),
            "pub unsafe trait Tag {}\n\
             pub struct S {}\n\
             unsafe impl Tag for S {}\n",
        );
        let (unsafe_impl_mod, _) = db.top_mod(unsafe_impl);
        assert!(module_has_unsafe(&db, unsafe_impl_mod));
        assert!(module_has_unsafe_impl(&db, unsafe_impl_mod));

        let unsafe_block = db.new_stand_alone(
            "unsafe_block.fe".into(),
            "pub fn f() -> usize { unsafe { 1 } }\n",
        );
        let (unsafe_block_mod, _) = db.top_mod(unsafe_block);
        assert!(module_has_unsafe(&db, unsafe_block_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_block_mod));

        let unsafe_const = db.new_stand_alone(
            "unsafe_const.fe".into(),
            "pub const C: usize = unsafe { 1 }\n",
        );
        let (unsafe_const_mod, _) = db.top_mod(unsafe_const);
        assert!(module_has_unsafe(&db, unsafe_const_mod));
        assert!(!module_has_unsafe_impl(&db, unsafe_const_mod));
    }
}
