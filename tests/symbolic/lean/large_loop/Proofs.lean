import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat

private theorem loop_finishes (limit count : UInt256)
    (within : count.toNat ≤ limit.toNat) :
    FeTests.billion_steps_finish.loop limit count = pure () := by
  rw [FeTests.billion_steps_finish.loop.eq_1]
  by_cases more : count.toNat < limit.toNat
  · rw [decide_eq_true more]
    have one : (W 1).toNat = 1 := by decide
    have fits : count.toNat + 1 < UInt256.size := by
      have bound : limit.toNat < UInt256.size := limit.val.isLt
      omega
    have add_ok : checkedAdd count (W 1) = pure (count + W 1) :=
      ite_eq_right (by omega)
    have next_nat : (count + W 1).toNat = count.toNat + 1 := by
      rw [uadd_toNat]
      simp only [one, Nat.mod_eq_of_lt fits]
    have next_within : (count + W 1).toNat ≤ limit.toNat := by omega
    have shrinks : limit.toNat - (count + W 1).toNat < limit.toNat - count.toNat := by
      omega
    simp only [ite_true, add_ok, pure_bind]
    exact loop_finishes limit (count + W 1) next_within
  · rw [decide_eq_false more]
    have equal : count = limit := u256_inj (by omega)
    simp [equal, FeTests.«assert»]
termination_by limit.toNat - count.toNat
decreasing_by all_goals assumption

private theorem test_finishes : FeTests.billion_steps_finish = pure () := by
  change FeTests.billion_steps_finish.loop (W 1000000000) (W 0) = pure ()
  exact loop_finishes _ _ (by decide)

theorem billion_steps_finish : FeTests.Goal_billion_steps_finish := by
  unfold FeTests.Goal_billion_steps_finish
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨0, ?_⟩
  simp [FeTest.liftFe, test_finishes]

end Proofs
