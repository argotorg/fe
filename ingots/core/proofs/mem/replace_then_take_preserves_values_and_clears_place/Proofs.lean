import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

theorem replace_then_take_preserves_values_and_clears_place :
    FeTests.Goal_replace_then_take_preserves_values_and_clears_place := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.replace_then_take_preserves_values_and_clears_place,
    FeTests.any_u256, FeTests.sym_u256, FeTests.u256_MASK,
    FeTests.U256_MASK, FeTests.u256_from_word,
    FeTests.replace_u256, FeTests.take_u256,
    FeTests.u256_default, FeTests.«assert»]
  rfl

end Proofs
