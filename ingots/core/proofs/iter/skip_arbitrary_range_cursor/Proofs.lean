import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat
private def base (limit : UInt256) : Range_Known_0_Unknown := ⟨(), limit⟩
private def driver (count : UInt256) : Skip_Identity_Range_Known_0_Unknown := ⟨count, ⟨⟩⟩
private def expected (count limit : UInt256) : UInt256 :=
  if count.toNat < limit.toNat then count else limit

private theorem loop_finishes (count limit s : UInt256)
    (within_count : s.toNat ≤ count.toNat)
    (within_limit : s.toNat ≤ limit.toNat) :
    Skip_start_Identity_Range_Known_0_Unknown.loop
      (driver count) (base limit) s s ⟨⟩ ⟨⟩ ⟨⟩ = pure (expected count limit) := by
  rw [Skip_start_Identity_Range_Known_0_Unknown.loop.eq_1]
  by_cases under_count : s.toNat < count.toNat
  · have h : decide (s.toNat < (driver count).n.toNat) = true := by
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
  · have h : decide (s.toNat < (driver count).n.toNat) = false := by
      simp [driver, under_count]
    rw [h]
    have equal : s = count := u256_inj (by omega)
    by_cases less : count.toNat < limit.toNat
    · simp [expected, less, equal]
    · have same : count = limit := u256_inj (by omega)
      simp [expected, equal, same]
termination_by limit.toNat - s.toNat

private theorem start_finishes (count limit : UInt256) :
    Skip_start_Identity_Range_Known_0_Unknown (driver count) (base limit) =
      pure (expected count limit) := by
  simp only [Skip_start_Identity_Range_Known_0_Unknown,
    Identity_start_Range_Known_0_Unknown, Range_start_0, pure_bind]
  have zero_nat : (W 0).toNat = 0 := by decide
  exact loop_finishes count limit (W 0) (by omega) (by omega)

private theorem lift_pure {α : Type} (x : α) :
    (liftM (pure x : FeM α) : FeTest.Run α) = pure x := rfl

private theorem branch_ok (limit count : UInt256) :
    (if decide (count.toNat < limit.toNat) then
      (do
        let _ ← (liftM (FeTests.«assert» (decide (expected count limit = count))) : FeTest.Run Unit)
        pure ())
    else
      (do
        let _ ← (liftM (FeTests.«assert» (decide (expected count limit = limit))) : FeTest.Run Unit)
        pure ())) = pure () := by
  by_cases less : count.toNat < limit.toNat <;>
    simp [expected, less, FeTests.«assert»]

theorem skip_arbitrary_range_cursor : FeTests.Goal_skip_arbitrary_range_cursor := by
  unfold FeTests.Goal_skip_arbitrary_range_cursor
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  have starts (limit count : UInt256) :
      Skip_start_Identity_Range_Known_0_Unknown ⟨count, ⟨⟩⟩ ⟨(), limit⟩ =
        pure (expected count limit) := start_finishes count limit
  simp only [FeTests.skip_arbitrary_range_cursor,
    skip_Range_Known_0_Unknown, skip_Identity_Range_Known_0_Unknown,
    starts, lift_pure, pure_bind]
  simp only [branch_ok]
  rfl

end Proofs
