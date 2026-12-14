import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat
private def base (limit : UInt256) : Range_Known_0_Unknown := ⟨(), limit⟩
private def driver (target : UInt256) : Filter_Identity_Range_Known_0_Unknown_IsRangeTarget := ⟨⟨⟩, ⟨target⟩⟩
private def expected (target limit : UInt256) : UInt256 :=
  if target.toNat < limit.toNat then target else limit

private theorem loop_finishes (target limit s : UInt256)
    (within_limit : s.toNat ≤ limit.toNat)
    (within_target : s.toNat ≤ target.toNat)
    (r1 r2 : Identity_Range_Known_0_Unknown) :
    filtered_Identity_Range_Known_0_Unknown_IsRangeTarget.loop
      (driver target) (base limit) s r1 r2 = pure (expected target limit) := by
  rw [filtered_Identity_Range_Known_0_Unknown_IsRangeTarget.loop.eq_1]
  by_cases under_limit : s.toNat < limit.toNat
  · have has : Identity_has_Range_Known_0_Unknown (driver target).inner
        (base limit) s = pure true := by
      simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
        base, under_limit, show (W 0).toNat = 0 by decide]
    rw [has]
    simp only [ite_true, pure_bind]
    have observed : Identity_at_ref_Range_Known_0_Unknown (driver target).inner
        (base limit) s = pure s := rfl
    rw [observed]
    simp only [pure_bind]
    by_cases eq_target : s = target
    · have pred : IsRangeTarget_call (driver target).p s = pure true := by
        simp [IsRangeTarget_call, driver, eq_target]
      rw [pred]
      have htarget : target.toNat < limit.toNat := by simpa [eq_target] using under_limit
      simp [expected, eq_target, htarget]
    · have pred : IsRangeTarget_call (driver target).p s = pure false := by
        simp [IsRangeTarget_call, driver, eq_target]
      rw [pred]
      simp only [pure_bind]
      have next : Identity_next_Range_Known_0_Unknown (driver target).inner
          (base limit) s = pure (s + W 1) := rfl
      rw [next]
      simp only [pure_bind]
      have strict_target : s.toNat < target.toNat := by
        have neq : s.toNat ≠ target.toNat := by
          intro eq
          exact eq_target (u256_inj eq)
        omega
      have fits : s.toNat + 1 < UInt256.size := by
        have bound : limit.toNat < UInt256.size := limit.val.isLt
        omega
      have next_nat : (s + W 1).toNat = s.toNat + 1 := by
        rw [uadd_toNat]
        simp only [show (W 1).toNat = 1 by decide, Nat.mod_eq_of_lt fits]
      have next_limit : (s + W 1).toNat ≤ limit.toNat := by omega
      have next_target : (s + W 1).toNat ≤ target.toNat := by omega
      exact loop_finishes target limit (s + W 1) next_limit next_target _ _
  · have has : Identity_has_Range_Known_0_Unknown (driver target).inner
        (base limit) s = pure false := by
      simp [Identity_has_Range_Known_0_Unknown, Range_has_0, range_has,
        base, under_limit, show (W 0).toNat = 0 by decide]
    rw [has]
    simp only [pure_bind]
    have equal : s = limit := u256_inj (by omega)
    have not_less : ¬target.toNat < limit.toNat := by omega
    simp [expected, not_less, equal]
termination_by limit.toNat - s.toNat

private theorem start_finishes (target limit : UInt256) :
    Filter_start_Identity_Range_Known_0_Unknown_IsRangeTarget
      (driver target) (base limit) = pure (expected target limit) := by
  simp only [Filter_start_Identity_Range_Known_0_Unknown_IsRangeTarget,
    Identity_start_Range_Known_0_Unknown, Range_start_0, pure_bind]
  have zero_nat : (W 0).toNat = 0 := by decide
  exact loop_finishes target limit (W 0) (by omega) (by omega) _ _

private theorem lift_pure {α : Type} (x : α) :
    (liftM (pure x : FeM α) : FeTest.Run α) = pure x := rfl

private theorem branch_ok (limit target : UInt256) :
    (if decide (target.toNat < limit.toNat) then
      (do
        let _ ← (liftM (FeTests.«assert» (decide (expected target limit = target))) : FeTest.Run Unit)
        pure ())
    else
      (do
        let _ ← (liftM (FeTests.«assert» (decide (expected target limit = limit))) : FeTest.Run Unit)
        pure ())) = pure () := by
  by_cases less : target.toNat < limit.toNat <;>
    simp [expected, less, FeTests.«assert»]

theorem filter_arbitrary_range_finds_target : FeTests.Goal_filter_arbitrary_range_finds_target := by
  unfold FeTests.Goal_filter_arbitrary_range_finds_target
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  have starts (limit target : UInt256) :
      Filter_start_Identity_Range_Known_0_Unknown_IsRangeTarget
        ⟨⟨⟩, ⟨target⟩⟩ ⟨(), limit⟩ = pure (expected target limit) :=
    start_finishes target limit
  simp only [FeTests.filter_arbitrary_range_finds_target,
    filter_Range_Known_0_Unknown_IsRangeTarget,
    filter_Identity_Range_Known_0_Unknown_IsRangeTarget,
    starts, lift_pure, pure_bind]
  simp only [branch_ok]
  rfl

end Proofs
