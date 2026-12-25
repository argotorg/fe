//! A probe may fall through only when its layer proves absence.
use super::ty::trait_resolution::{PendingReason, ProofEvidence};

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

#[derive(Clone, Debug, PartialEq, Eq, salsa::SalsaValue)]
pub(crate) struct Witnessed<'db, T> {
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
    pub(super) fn value(&self) -> &T {
        &self.value
    }
    pub(super) fn into_parts(self) -> (T, ProofEvidence<'db>) {
        (self.value, self.proof)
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
