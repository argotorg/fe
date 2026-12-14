import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat
private def base (limit : UInt256) : Range_Known_0_Unknown := ⟨(), limit⟩
private def driver (count : UInt256) : StepBy_Identity_Range_Known_0_Unknown := ⟨count, ⟨⟩⟩
private def expected (count limit : UInt256) : UInt256 :=
  if count.toNat < limit.toNat then count else limit

private theorem loop_finishes (count limit s : UInt256)
    (within_count : s.toNat ≤ count.toNat)
    (within_limit : s.toNat ≤ limit.toNat) :
    StepBy_next_Identity_Range_Known_0_Unknown.loop
      (driver count) (base limit) s s ⟨⟩ ⟨⟩ ⟨⟩ = pure (expected count limit) := by
  rw [StepBy_next_Identity_Range_Known_0_Unknown.loop.eq_1]
  by_cases under_count : s.toNat < count.toNat
  · have h : decide (s.toNat < (driver count).k.toNat) = true := by
      simp [driver, under_count]
    rw [h]
    by_cases under_limit : s.toNat < limit.toNat
    · have zero_nat : (W 0).toNat = 0 := by decide
      have has : Identity_has_Range_Known_0_Unknown (driver count).inner
          (base limit) s = pure true := by
        simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
          base, zero_nat, under_limit]
      simp only [ite_true, has, pure_bind]
      have next : Identity_next_Range_Known_0_Unknown (driver count).inner
          (base limit) s = pure (s + W 1) := by rfl
      rw [next]
      have one : (W 1).toNat = 1 := by decide
      have fits : s.toNat + 1 < UInt256.size := by
        have bound : limit.toNat < UInt256.size := limit.val.isLt
        omega
      have add_ok : checkedAdd s (W 1) = pure (s + W 1) :=
        ite_eq_right (by omega)
      rw [add_ok]
      have next_nat : (s + W 1).toNat = s.toNat + 1 := by
        rw [uadd_toNat]
        simp only [one, Nat.mod_eq_of_lt fits]
      have next_count : (s + W 1).toNat ≤ count.toNat := by omega
      have next_limit : (s + W 1).toNat ≤ limit.toNat := by omega
      simp only [pure_bind]
      exact loop_finishes count limit (s + W 1) next_count next_limit
    · have has : Identity_has_Range_Known_0_Unknown (driver count).inner
          (base limit) s = pure false := by
        simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
          base, under_limit]
      simp only [ite_true, has, pure_bind]
      have equal : s = limit := u256_inj (by omega)
      have not_less : ¬count.toNat < limit.toNat := by omega
      simp [expected, not_less, equal]
  · have h : decide (s.toNat < (driver count).k.toNat) = false := by
      simp [driver, under_count]
    rw [h]
    have equal : s = count := u256_inj (by omega)
    by_cases less : count.toNat < limit.toNat
    · simp [expected, less, equal]
    · have same : count = limit := u256_inj (by omega)
      simp [expected, equal, same]
termination_by limit.toNat - s.toNat


private theorem next_finishes (count limit : UInt256)
    (count_positive : 0 < count.toNat)
    (limit_positive : 0 < limit.toNat) :
    StepBy_next_Identity_Range_Known_0_Unknown (driver count) (base limit) (W 0) =
      pure (expected count limit) := by
  simp only [StepBy_next_Identity_Range_Known_0_Unknown,
    Identity_next_Range_Known_0_Unknown, Range_next_0, usize_wrapping_add,
    pure_bind]
  change StepBy_next_Identity_Range_Known_0_Unknown.loop
      (driver count) (base limit) (W 1) (W 1) ⟨⟩ ⟨⟩ ⟨⟩ =
        pure (expected count limit)
  have one_nat : (W 1).toNat = 1 := by decide
  exact loop_finishes count limit (W 1) (by omega) (by omega)

private theorem make_driver (limit count : UInt256) (positive : 0 < count.toNat) :
    step_by_Range_Known_0_Unknown (base limit) count = pure (driver count) := by
  have zero_nat : (W 0).toNat = 0 := by decide
  simp [step_by_Range_Known_0_Unknown, step_by_Identity_Range_Known_0_Unknown,
    FeTests.«assert», driver, zero_nat, positive]

private def rest (limit stride : UInt256) : FeTest.Run Unit := do
  if decide ((W 0).toNat < limit.toNat) then
    if decide ((W 0).toNat < stride.toNat) then
      let d ← (liftM (step_by_Range_Known_0_Unknown (base limit) stride) : FeTest.Run StepBy_Identity_Range_Known_0_Unknown)
      let cursor ← (liftM (StepBy_next_Identity_Range_Known_0_Unknown d (base limit) (W 0)) : FeTest.Run UInt256)
      if decide (stride.toNat < limit.toNat) then
        let _ ← (liftM (assert_1 (decide (cursor = stride))) : FeTest.Run Unit)
        pure ()
      else
        let _ ← (liftM (assert_1 (decide (cursor = limit))) : FeTest.Run Unit)
        pure ()
    else pure ()
  else pure ()

private theorem lift_pure {α : Type} (x : α) :
    (liftM (pure x : FeM α) : FeTest.Run α) = pure x := rfl

private theorem rest_ok (limit stride : UInt256) : rest limit stride = pure () := by
  unfold rest
  have zero_nat : (W 0).toNat = 0 := by decide
  by_cases limit_pos : 0 < limit.toNat
  · rw [show decide ((W 0).toNat < limit.toNat) = true by simp [zero_nat, limit_pos]]
    by_cases stride_pos : 0 < stride.toNat
    · rw [show decide ((W 0).toNat < stride.toNat) = true by simp [zero_nat, stride_pos]]
      have made : step_by_Range_Known_0_Unknown (base limit) stride =
          pure (driver stride) := make_driver limit stride stride_pos
      have next : StepBy_next_Identity_Range_Known_0_Unknown
          (driver stride) (base limit) (W 0) =
          pure (expected stride limit) := next_finishes stride limit stride_pos limit_pos
      simp only [ite_true, made, next, lift_pure, pure_bind]
      by_cases less : stride.toNat < limit.toNat <;>
        simp [expected, less, assert_1]
    · rw [show decide ((W 0).toNat < stride.toNat) = false by simp [zero_nat, stride_pos]]
      rfl
  · rw [show decide ((W 0).toNat < limit.toNat) = false by simp [zero_nat, limit_pos]]
    rfl

theorem step_by_arbitrary_range_cursor : FeTests.Goal_step_by_arbitrary_range_cursor := by
  unfold FeTests.Goal_step_by_arbitrary_range_cursor
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  change (((do let limit ← any_usize; let stride ← any_usize; rest limit stride) inputs 0).run) = _
  simp only [rest_ok]
  rfl

end Proofs
