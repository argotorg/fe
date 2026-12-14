import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 200000
set_option linter.unusedSimpArgs false

private theorem sorted_unique_pure (a b c : UInt256) :
    FeTests.is_sorted_unique_array_u8_3 #v[a, b, c] =
      pure (decide (a.toNat < b.toNat) && decide (b.toNat < c.toNat)) := by
  simp [FeTests.is_sorted_unique_array_u8_3,
    FeTests.array_len_u8_3]
  rw [FeTests.is_sorted_unique_array_u8_3.loop]
  have hi1 : FeTests.array_index_ref_u8_3 #v[a, b, c]
      (UInt256.ofNat 1) = pure b := by rfl
  have hi0 : FeTests.array_index_ref_u8_3 #v[a, b, c]
      (UInt256.ofNat 0) = pure a := by rfl
  have hs1 : checkedSub (UInt256.ofNat 1) (UInt256.ofNat 1) =
      pure (UInt256.ofNat 0) := by rfl
  have ha1 : checkedAdd (UInt256.ofNat 1) (UInt256.ofNat 1) =
      pure (UInt256.ofNat 2) := by rfl
  have hc1 : decide ((UInt256.ofNat 1).toNat < (UInt256.ofNat 3).toNat) = true := by decide
  simp [hc1, hi1, hi0, hs1, ha1, FeTests.u8_lt]
  by_cases hab : a.toNat < b.toNat
  · have hnot : ¬ b.toNat ≤ a.toNat := by omega
    simp [hnot, hab]
    rw [FeTests.is_sorted_unique_array_u8_3.loop]
    have hi2 : FeTests.array_index_ref_u8_3 #v[a, b, c]
        (UInt256.ofNat 2) = pure c := by rfl
    have hs2 : checkedSub (UInt256.ofNat 2) (UInt256.ofNat 1) =
        pure (UInt256.ofNat 1) := by rfl
    have ha2 : checkedAdd (UInt256.ofNat 2) (UInt256.ofNat 1) =
        pure (UInt256.ofNat 3) := by rfl
    have hc2 : decide ((UInt256.ofNat 2).toNat < (UInt256.ofNat 3).toNat) = true := by decide
    have hdone : FeTests.is_sorted_unique_array_u8_3.loop #v[a, b, c]
        (UInt256.ofNat 3) (UInt256.ofNat 3) = pure true := by
      rw [FeTests.is_sorted_unique_array_u8_3.loop]
      rfl
    simp [hc2, hi2, hi1, hs2, ha2, hdone, FeTests.u8_lt]
    by_cases hbc : b.toNat < c.toNat
    · have hnotbc : ¬ c.toNat ≤ b.toNat := by omega
      simp [hbc, hnotbc]
    · have hlebc : c.toNat ≤ b.toNat := by omega
      simp [hbc, hlebc]
  · have hle : b.toNat ≤ a.toNat := by omega
    simp [hle, hab]

theorem sorted_unique_three_symbolic_bytes :
    FeTests.Goal_sorted_unique_three_symbolic_bytes := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨3, ?_⟩
  simp [FeTests.sorted_unique_three_symbolic_bytes,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word,
    sorted_unique_pure]
  simp (config := { contextual := true }) [FeTests.«assert»]
  rfl

end Proofs
