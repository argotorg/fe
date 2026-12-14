import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat
private def base (limit : UInt256) : Range_Known_0_Unknown := ⟨(), limit⟩
private def driver (first second : UInt256) :
    Filter_Identity_Range_Known_0_Unknown_IsEitherRangeTarget :=
  ⟨⟨⟩, ⟨first, second⟩⟩
private def expected (second limit : UInt256) : UInt256 :=
  if second.toNat < limit.toNat then second else limit

private theorem loop_finishes (first second limit s : UInt256)
    (within_limit : s.toNat ≤ limit.toNat)
    (within_second : s.toNat ≤ second.toNat)
    (past_first : first.toNat < s.toNat)
    (r1 r2 : Identity_Range_Known_0_Unknown) :
    filtered_Identity_Range_Known_0_Unknown_IsEitherRangeTarget.loop
      (driver first second) (base limit) s r1 r2 = pure (expected second limit) := by
  rw [filtered_Identity_Range_Known_0_Unknown_IsEitherRangeTarget.loop.eq_1]
  by_cases under_limit : s.toNat < limit.toNat
  · have has : Identity_has_Range_Known_0_Unknown (driver first second).inner
        (base limit) s = pure true := by
      simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
        base, under_limit, show (W 0).toNat = 0 by decide]
    rw [has]
    simp only [ite_true, pure_bind]
    have observed : Identity_at_ref_Range_Known_0_Unknown (driver first second).inner
        (base limit) s = pure s := rfl
    rw [observed]
    simp only [pure_bind]
    have ne_first : s ≠ first := by
      intro same
      have eq_nat := congrArg UInt256.toNat same
      omega
    by_cases eq_second : s = second
    · have pred : IsEitherRangeTarget_call (driver first second).p s = pure true := by
        simp [IsEitherRangeTarget_call, driver, eq_second]
      rw [pred]
      have hsecond : second.toNat < limit.toNat := by simpa [eq_second] using under_limit
      simp [expected, eq_second, hsecond]
    · have pred : IsEitherRangeTarget_call (driver first second).p s = pure false := by
        simp [IsEitherRangeTarget_call, driver, ne_first, eq_second]
      rw [pred]
      simp only [pure_bind]
      have next : Identity_next_Range_Known_0_Unknown (driver first second).inner
          (base limit) s = pure (s + W 1) := rfl
      rw [next]
      simp only [pure_bind]
      have strict_second : s.toNat < second.toNat := by
        have neq : s.toNat ≠ second.toNat := by
          intro eq
          exact eq_second (u256_inj eq)
        omega
      have fits : s.toNat + 1 < UInt256.size := by
        have bound : limit.toNat < UInt256.size := limit.val.isLt
        omega
      have next_nat : (s + W 1).toNat = s.toNat + 1 := by
        rw [uadd_toNat]
        simp only [show (W 1).toNat = 1 by decide, Nat.mod_eq_of_lt fits]
      have next_limit : (s + W 1).toNat ≤ limit.toNat := by omega
      have next_second : (s + W 1).toNat ≤ second.toNat := by omega
      have next_past_first : first.toNat < (s + W 1).toNat := by omega
      exact loop_finishes first second limit (s + W 1)
        next_limit next_second next_past_first _ _
  · have has : Identity_has_Range_Known_0_Unknown (driver first second).inner
        (base limit) s = pure false := by
      simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
        base, under_limit, show (W 0).toNat = 0 by decide]
    rw [has]
    simp only [pure_bind]
    have equal : s = limit := u256_inj (by omega)
    have not_less : ¬second.toNat < limit.toNat := by omega
    simp [expected, not_less, equal]
termination_by limit.toNat - s.toNat

private theorem next_finishes (first second limit : UInt256)
    (first_before_second : first.toNat < second.toNat)
    (first_in_range : first.toNat < limit.toNat) :
    Filter_next_Identity_Range_Known_0_Unknown_IsEitherRangeTarget
      (driver first second) (base limit) first = pure (expected second limit) := by
  simp only [Filter_next_Identity_Range_Known_0_Unknown_IsEitherRangeTarget]
  have next : Identity_next_Range_Known_0_Unknown (driver first second).inner
      (base limit) first = pure (first + W 1) := rfl
  rw [next]
  simp only [pure_bind]
  have fits : first.toNat + 1 < UInt256.size := by
    have bound : limit.toNat < UInt256.size := limit.val.isLt
    omega
  have next_nat : (first + W 1).toNat = first.toNat + 1 := by
    rw [uadd_toNat]
    simp only [show (W 1).toNat = 1 by decide, Nat.mod_eq_of_lt fits]
  have within_limit : (first + W 1).toNat ≤ limit.toNat := by omega
  have within_second : (first + W 1).toNat ≤ second.toNat := by omega
  have past_first : first.toNat < (first + W 1).toNat := by omega
  exact loop_finishes first second limit (first + W 1)
    within_limit within_second past_first _ _

private theorem lift_pure {α : Type} (x : α) :
    (liftM (pure x : FeM α) : FeTest.Run α) = pure x := rfl

private theorem branch_ok (limit first second : UInt256) :
    (if decide (first.toNat < second.toNat) = true then
      if decide (first.toNat < limit.toNat) = true then
        (do
          let next ← (liftM
            (Filter_next_Identity_Range_Known_0_Unknown_IsEitherRangeTarget
              ⟨⟨⟩, ⟨first, second⟩⟩ ⟨(), limit⟩ first) : FeTest.Run UInt256)
          if decide (second.toNat < limit.toNat) = true then
            (do
              let _ ← (liftM (FeTests.«assert» (decide (next = second))) : FeTest.Run Unit)
              pure ())
          else
            (do
              let _ ← (liftM (FeTests.«assert» (decide (next = limit))) : FeTest.Run Unit)
              pure ()))
      else pure ()
    else pure ()) = pure () := by
  by_cases h12 : first.toNat < second.toNat
  · by_cases h1l : first.toNat < limit.toNat
    · simp only [show decide (first.toNat < second.toNat) = true by simp [h12],
        show decide (first.toNat < limit.toNat) = true by simp [h1l], ite_true]
      have next_eq : Filter_next_Identity_Range_Known_0_Unknown_IsEitherRangeTarget
          ⟨⟨⟩, ⟨first, second⟩⟩ ⟨(), limit⟩ first = pure (expected second limit) :=
        next_finishes first second limit h12 h1l
      rw [next_eq]
      simp only [lift_pure, pure_bind]
      by_cases h2l : second.toNat < limit.toNat <;>
        simp [h2l, expected, FeTests.«assert»]
    · simp [h12, h1l]
  · simp [h12]

theorem filter_next_finds_later_match_or_end :
    FeTests.Goal_filter_next_finds_later_match_or_end := by
  unfold FeTests.Goal_filter_next_finds_later_match_or_end
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨3, ?_⟩
  simp only [FeTests.filter_next_finds_later_match_or_end,
    filter_Range_Known_0_Unknown_IsEitherRangeTarget,
    filter_Identity_Range_Known_0_Unknown_IsEitherRangeTarget,
    lift_pure, pure_bind]
  simp only [branch_ok]
  rfl

end Proofs
