import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Reasoning.Theory Fe Fe.EVM FeTests

private theorem sorted_hash_pure (a b : UInt256) :
    FeTests.hash_pair_sorted a b =
      pure (keccakWords (if a.toNat < b.toNat then #v[a, b] else #v[b, a])) := by
  by_cases hab : a.toNat < b.toNat <;>
    simp [FeTests.hash_pair_sorted, hab, FeTests.keccak_words_2]

private theorem sorted_hash_commutes (a b : UInt256) :
    FeTests.hash_pair_sorted a b = FeTests.hash_pair_sorted b a := by
  rw [sorted_hash_pure, sorted_hash_pure]
  by_cases hab : a.toNat < b.toNat
  · have hba : ¬ b.toNat < a.toNat := by omega
    simp [hab, hba]
  · by_cases hba : b.toNat < a.toNat
    · simp [hab, hba]
    · have heq : a = b := by
        apply u256_inj
        omega
      subst b
      rfl

theorem hash_pair_sorted_commutes : FeTests.Goal_hash_pair_sorted_commutes := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.hash_pair_sorted_commutes, FeTests.any_u256,
    FeTests.sym_u256, FeTests.u256_MASK, FeTests.U256_MASK,
    FeTests.u256_from_word, sorted_hash_commutes, sorted_hash_pure,
    FeTests.«assert»]
  rfl

end Proofs
