import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Reasoning.Theory Fe Fe.EVM FeTests

private theorem sorted_hash_pure (a b : UInt256) :
    FeTests.hash_pair_sorted a b =
      pure (keccakWords (if a.toNat < b.toNat then #v[a, b] else #v[b, a])) := by
  by_cases hab : a.toNat < b.toNat <;>
    simp [FeTests.hash_pair_sorted, hab, FeTests.keccak_words_2]

private theorem ordered_hash_pure (a b : UInt256) :
    FeTests.hash_pair_sorted a b = pure (keccakWords
      #v[if a.toNat ≤ b.toNat then a else b, if a.toNat ≤ b.toNat then b else a]) := by
  rw [sorted_hash_pure]
  by_cases hab : a.toNat < b.toNat
  · have hle : a.toNat ≤ b.toNat := by omega
    simp [hab, hle]
  · by_cases heq : a = b
    · subst b
      simp
    · have hgt : ¬ a.toNat ≤ b.toNat := by
        have hinj : a.toNat ≠ b.toNat := by
          intro h
          apply heq
          exact u256_inj h
        omega
      simp [hab, hgt]

theorem hash_pair_sorted_matches_ordered_preimage :
    FeTests.Goal_hash_pair_sorted_matches_ordered_preimage := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.hash_pair_sorted_matches_ordered_preimage, FeTests.any_u256,
    FeTests.sym_u256, FeTests.u256_MASK, FeTests.U256_MASK,
    FeTests.u256_from_word, ordered_hash_pure, FeTests.keccak_words_2,
    FeTests.«assert»]
  simp (config := { contextual := true })
  rfl

end Proofs
