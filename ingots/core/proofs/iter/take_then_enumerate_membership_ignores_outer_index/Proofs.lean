import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 1000000
set_option linter.unusedSimpArgs false

theorem take_then_enumerate_membership_ignores_outer_index :
    FeTests.Goal_take_then_enumerate_membership_ignores_outer_index := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨4, ?_⟩
  simp [FeTests.take_then_enumerate_membership_ignores_outer_index,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word,
    FeTests.take_Range_Known_0_Known_3,
    FeTests.take_Identity_Range_Known_0_Known_3,
    FeTests.enumerate_Take_Identity_Range_Known_0_Known_3,
    FeTests.Enumerate_has_Take_Identity_Range_Known_0_Known_3,
    FeTests.Take_has_Identity_Range_Known_0_Known_3,
    FeTests.Identity_has_Range_Known_0_Known_3,
    FeTests.Range_has_0_3, FeTests.range_has,
    FeTests.«assert»]
  simp (config := { contextual := true }) [FeTests.«assert»,
    show (UInt256.ofNat 0).toNat = 0 by rfl, Nat.zero_le]
  rfl

end Proofs
