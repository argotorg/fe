import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 200000
set_option linter.unusedSimpArgs false

private theorem byte_bound (a : UInt256) : (truncate 8 a).toNat ≤ 255 := by
  unfold truncate
  rw [UInt256.toNat_ofNat_of_lt (by simp [UInt256.size]; omega)]
  omega

private theorem stride_checked (a : UInt256) :
    checkedAdd (truncate 8 a) (UInt256.ofNat 2) =
      pure (truncate 8 a + UInt256.ofNat 2) := by
  have hb := byte_bound a
  unfold checkedAdd
  simp only [show ¬ UInt256.size ≤ (truncate 8 a).toNat + (UInt256.ofNat 2).toNat by
    change ¬ UInt256.size ≤ (truncate 8 a).toNat + 2
    simp only [UInt256.size]
    omega, ↓reduceIte]

private theorem stride_lower (a : UInt256) :
    2 ≤ (truncate 8 a + UInt256.ofNat 2).toNat := by
  have hb := byte_bound a
  change (2 : Nat) ≤ (((truncate 8 a).val + (UInt256.ofNat 2).val) : Fin UInt256.size).val
  rw [Fin.val_add]
  have hlt : (↑(truncate 8 a).val : Nat) + ↑(UInt256.ofNat 2).val < UInt256.size := by
    change (truncate 8 a).toNat + 2 < UInt256.size
    simp only [UInt256.size]
    omega
  rw [Nat.mod_eq_of_lt hlt]
  have htwo : ((UInt256.ofNat 2).val : Nat) = 2 := by rfl
  rw [htwo]
  omega

private theorem stride_positive (a : UInt256) :
    ¬ (truncate 8 a + UInt256.ofNat 2).toNat ≤ (UInt256.ofNat 0).toNat := by
  have h := stride_lower a
  change ¬ (truncate 8 a + UInt256.ofNat 2).toNat ≤ 0
  omega

private theorem next_from_one (base : Vector UInt256 3) (k : UInt256)
    (hk : 2 ≤ k.toNat) :
    FeTests.StepBy_next_Identity_array_u8_3
      { k := k, inner := {} } base (UInt256.ofNat 1) =
      pure (UInt256.ofNat 3) := by
  simp only [FeTests.StepBy_next_Identity_array_u8_3,
    FeTests.Identity_next_array_u8_3, FeTests.array_next_u8_3,
    FeTests.usize_wrapping_add, pure_bind]
  rw [show UInt256.ofNat 1 + UInt256.ofNat 1 = UInt256.ofNat 2 by rfl]
  rw [FeTests.StepBy_next_Identity_array_u8_3.loop]
  have h1 : (UInt256.ofNat 1).toNat < k.toNat := by
    change 1 < k.toNat
    omega
  simp [h1, show (UInt256.ofNat 2).toNat < (UInt256.ofNat 3).toNat by decide,
    FeTests.Identity_has_array_u8_3, FeTests.array_has_u8_3,
    FeTests.Identity_next_array_u8_3, FeTests.array_next_u8_3,
    FeTests.usize_wrapping_add]
  rw [show checkedAdd (UInt256.ofNat 1) (UInt256.ofNat 1) =
    pure (UInt256.ofNat 2) by rfl]
  simp only [pure_bind]
  rw [show UInt256.ofNat 2 + UInt256.ofNat 1 = UInt256.ofNat 3 by rfl]
  rw [FeTests.StepBy_next_Identity_array_u8_3.loop]
  by_cases h2 : (UInt256.ofNat 2).toNat < k.toNat
  · simp [h2, FeTests.Identity_has_array_u8_3, FeTests.array_has_u8_3]
  · simp [h2]

theorem step_by_next_matches_three_element_cursor_oracle :
    FeTests.Goal_step_by_next_matches_three_element_cursor_oracle := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨1, ?_⟩
  simp [FeTests.step_by_next_matches_three_element_cursor_oracle,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word,
    stride_checked, stride_lower,
    FeTests.step_by_array_u8_3, FeTests.step_by_Identity_array_u8_3,
    FeTests.StepBy_has_Identity_array_u8_3,
    FeTests.Identity_has_array_u8_3, FeTests.array_has_u8_3,
    FeTests.«assert», FeTests.assert_1, next_from_one]
  simp (config := { contextual := true })
    [stride_positive,
     show ¬ (UInt256.ofNat 3).toNat ≤ (UInt256.ofNat 1).toNat by decide]
  rfl

end Proofs
