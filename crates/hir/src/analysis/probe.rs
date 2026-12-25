//! A probe may fall through only when its layer proves absence.
use super::{
    HirAnalysisDb,
    semantic::ImplEnv,
    ty::{
        const_ty::{ConstTyData, ConstTyId},
        fold::{TyFoldable, TyFolder},
        trait_def::TraitInstId,
        trait_resolution::{PendingReason, ProofEvidence},
        ty_def::{TyData, TyId},
        visitor::{TyVisitable, TyVisitor},
    },
};

#[derive(Debug, Clone, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) enum Choice<T, A = ()> {
    Absent,
    Selected(T),
    Ambiguous(A),
}

#[derive(Debug, Clone, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) enum Stop<K, E> {
    Wait(K),
    Fault(E),
}

pub(crate) type Probe<T, K = PendingReason, E = ()> = Result<T, Stop<K, E>>;

/// A selected answer and the ordered set of impls used to obtain it.
#[must_use]
#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct Witnessed<'db, T> {
    value: T,
    proof: ProofEvidence<'db>,
}

impl<'db, T> Witnessed<'db, T> {
    pub(super) fn new(value: T, proof: ProofEvidence<'db>) -> Self {
        Self { value, proof }
    }
    pub(super) fn map<U>(self, f: impl FnOnce(T) -> U) -> Witnessed<'db, U> {
        Witnessed::new(f(self.value), self.proof)
    }
    pub(super) fn witnesses(&self) -> impl Iterator<Item = crate::hir_def::ImplTrait<'db>> + '_ {
        self.proof.witnesses.iter().copied()
    }
    pub(super) fn value(&self) -> &T {
        &self.value
    }
    pub(super) fn into_parts(self) -> (T, ProofEvidence<'db>) {
        (self.value, self.proof)
    }
    pub(crate) fn and_then<U>(self, f: impl FnOnce(T) -> Witnessed<'db, U>) -> Witnessed<'db, U> {
        let (value, mut proof) = self.into_parts();
        let (result, next) = f(value).into_parts();
        proof.witnesses.extend(next.witnesses);
        Witnessed::new(result, proof)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum Demand<'db> {
    Normalize(TyId<'db>),
    Force(ConstTyId<'db>, TyId<'db>),
    Prove(TraitInstId<'db>),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct ScopedDemand<'db> {
    pub env: ImplEnv<'db>,
    pub term: Demand<'db>,
}

/// Evidence and remaining work at a single execution point. Each demand
/// retains the environment in which the source was elaborated.
pub(crate) type Support<'db> = Witnessed<'db, Vec<ScopedDemand<'db>>>;

#[derive(Clone, Debug, PartialEq, Eq, Hash, salsa::SalsaValue)]
#[must_use]
pub(crate) struct Lowered<'db, T> {
    answer: Witnessed<'db, T>,
    residual: Vec<Demand<'db>>,
}

impl Default for Support<'_> {
    fn default() -> Self {
        Self::new(vec![], Default::default())
    }
}

impl<'db> Support<'db> {
    pub(crate) fn append(&mut self, other: Self) {
        self.value.extend(other.value);
        self.proof.witnesses.extend(other.proof.witnesses);
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.proof.witnesses.is_empty() && self.value.is_empty()
    }
}

impl<'db, T> Lowered<'db, T> {
    pub(crate) fn new(answer: Witnessed<'db, T>, residual: Vec<Demand<'db>>) -> Self {
        Self { answer, residual }
    }
    pub(crate) fn into_parts(self) -> (Witnessed<'db, T>, Vec<Demand<'db>>) {
        (self.answer, self.residual)
    }
    pub(crate) fn discard_witnesses_for_diagnostic(self) -> T {
        self.answer.value
    }
    pub(crate) fn pure(value: T) -> Self {
        Self {
            answer: Witnessed::new(value, Default::default()),
            residual: vec![],
        }
    }

    pub(crate) fn seal(self, env: ImplEnv<'db>) -> (T, Support<'db>) {
        let (value, proof) = self.answer.into_parts();
        (
            value,
            Witnessed::new(
                self.residual
                    .into_iter()
                    .map(|term| ScopedDemand { env, term })
                    .collect(),
                proof,
            ),
        )
    }
}

impl<'db, T: TyFoldable<'db>> TyFoldable<'db> for Witnessed<'db, T> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        self.map(|value| value.fold_with(db, folder))
    }
}

impl<'db, T: TyVisitable<'db>> TyVisitable<'db> for Witnessed<'db, T> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, v: &mut V) {
        self.value.visit_with(v)
    }
}

impl<'db, T: TyFoldable<'db>> TyFoldable<'db> for Lowered<'db, T> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        Self {
            answer: self.answer.fold_with(db, folder),
            residual: self.residual.fold_with(db, folder),
        }
    }
}

impl<'db, T: TyVisitable<'db>> TyVisitable<'db> for Lowered<'db, T> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, v: &mut V) {
        self.answer.visit_with(v);
        self.residual.visit_with(v)
    }
}

impl<'db> TyFoldable<'db> for Demand<'db> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        match self {
            Self::Normalize(t) => Self::Normalize(t.fold_with(db, folder)),
            Self::Force(c, t) => {
                let folded = TyId::const_ty(db, c).fold_with(db, folder);
                let term = match folded.data(db) {
                    TyData::ConstTy(c) => *c,
                    _ => ConstTyId::new(db, ConstTyData::Invalid(folded)),
                };
                Self::Force(term, t.fold_with(db, folder))
            }
            Self::Prove(goal) => Self::Prove(goal.fold_with(db, folder)),
        }
    }
}

impl<'db> TyVisitable<'db> for Demand<'db> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, v: &mut V) {
        match self {
            Self::Normalize(t) => t.visit_with(v),
            Self::Force(c, t) => {
                v.visit_const_ty(c);
                t.visit_with(v)
            }
            Self::Prove(goal) => goal.visit_with(v),
        }
    }
}

impl<'db> TyFoldable<'db> for ScopedDemand<'db> {
    fn super_fold_with<F: TyFolder<'db>>(self, db: &'db dyn HirAnalysisDb, folder: &mut F) -> Self {
        Self {
            env: ImplEnv::new(
                db,
                folder.fold_scope(self.env.normalization_scope(db)),
                self.env.assumptions(db).fold_with(db, folder),
                self.env.witnesses(db).clone().fold_with(db, folder),
            ),
            term: self.term.fold_with(db, folder),
        }
    }
}

impl<'db> TyVisitable<'db> for ScopedDemand<'db> {
    fn visit_with<V: TyVisitor<'db> + ?Sized>(&self, v: &mut V) {
        self.env.assumptions(v.db()).visit_with(v);
        self.env.witnesses(v.db()).visit_with(v);
        self.term.visit_with(v)
    }
}

impl<'db> Demand<'db> {
    /// Structural dependency scans still need the original operand.
    pub(super) fn operand(&self, db: &'db dyn HirAnalysisDb) -> TyId<'db> {
        match *self {
            Self::Normalize(t) => t,
            Self::Force(c, _) => TyId::const_ty(db, c),
            Self::Prove(goal) => TyId::qualified_ty(db, goal),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn empty_support_is_a_successful_proof() {
        let answer = Witnessed::new(1, ProofEvidence::default()).map(|n| n + 1);
        let result: Probe<Choice<_>> = Ok(Choice::Selected(answer));
        assert_ne!(result, Ok(Choice::Absent));
        assert_ne!(result, Err(Stop::Wait(PendingReason::Input)));
        assert_ne!(result, Err(Stop::Fault(())));
        let Ok(Choice::Selected(value)) = result else {
            unreachable!()
        };
        assert_eq!(value.into_parts(), (2, ProofEvidence::default()));
    }
}
