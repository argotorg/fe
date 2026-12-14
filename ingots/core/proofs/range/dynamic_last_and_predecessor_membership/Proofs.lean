import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

private theorem word_bound (x : UInt256) : x.toNat < 2 ^ 256 := by
  simpa [UInt256.toNat, UInt256.size] using x.val.isLt

private theorem pred_nat (x : UInt256) :
    (x - UInt256.ofNat 1).toNat =
      if x.toNat = 0 then 2 ^ 256 - 1 else x.toNat - 1 := by
  by_cases hz : x.toNat = 0
  · have hx : x = UInt256.ofNat 0 := by
      cases x with
      | mk val =>
        simp only [UInt256.toNat] at hz
        have hv : val = 0 := Fin.ext hz
        subst val
        rfl
    subst x
    decide
  · have h1 : 1 ≤ x.toNat := by omega
    rw [UInt256.toNat_sub_ofNat_of_le h1]
    simp [hz]

private theorem last_membership (lo hi : UInt256) :
    (decide (lo.toNat ≤ (hi - UInt256.ofNat 1).toNat) &&
      decide ((hi - UInt256.ofNat 1).toNat < hi.toNat)) =
      decide (lo.toNat < hi.toNat) := by
  rw [pred_nat]
  split_ifs with hz
  · simp [hz]
  · have hpos : hi.toNat - 1 < hi.toNat := by omega
    have heq : (lo.toNat ≤ hi.toNat - 1) = (lo.toNat < hi.toNat) :=
      propext (by omega)
    simp [hpos, heq]

private theorem before_start_prop (lo hi : UInt256) :
    ¬ (lo.toNat ≤ (lo - UInt256.ofNat 1).toNat ∧
       (lo - UInt256.ofNat 1).toNat < hi.toNat) := by
  rw [pred_nat]
  have hb_hi := word_bound hi
  by_cases hz : lo.toNat = 0 <;> simp [hz] <;> omega

private theorem sub_add_one (x : UInt256) :
    x - UInt256.ofNat 1 + UInt256.ofNat 1 = x := by
  cases x with
  | mk val =>
    change UInt256.mk (val - (UInt256.ofNat 1).val + (UInt256.ofNat 1).val) = UInt256.mk val
    exact congrArg UInt256.mk (sub_add_cancel val (UInt256.ofNat 1).val)

private theorem range_has_pure (c lo hi : UInt256) :
    FeTests.range_has c lo hi =
      pure (decide (lo.toNat ≤ c.toNat) && decide (c.toNat < hi.toNat)) := by
  by_cases h1 : lo.toNat ≤ c.toNat <;>
    by_cases h2 : c.toNat < hi.toNat <;>
    simp [FeTests.range_has, h1, h2]

theorem dynamic_last_and_predecessor_membership :
    FeTests.Goal_dynamic_last_and_predecessor_membership := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.dynamic_last_and_predecessor_membership,
    FeTests.any_usize, FeTests.sym_usize, FeTests.usize_MASK,
    FeTests.usize_from_word, FeTests.Range_Unknown_Unknown_last,
    FeTests.Range_Unknown_Unknown_has, range_has_pure,
    FeTests.Range_Unknown_Unknown_start, FeTests.Range_Unknown_Unknown_prev,
    FeTests.Range_Unknown_Unknown_next, FeTests.usize_wrapping_add,
    FeTests.usize_wrapping_sub, FeTests.«assert»,
    last_membership, before_start_prop]
  simp only [sub_add_one]
  simp
  rfl

end Proofs
