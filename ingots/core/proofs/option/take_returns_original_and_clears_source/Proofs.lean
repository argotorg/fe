import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

theorem take_returns_original_and_clears_source :
    FeTests.Goal_take_returns_original_and_clears_source := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.take_returns_original_and_clears_source,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word, FeTests.any_bool,
    FeTests.bool_sym, FeTests.Option_take_u8,
    FeTests.replace_Option_u8, FeTests.Option_u8.Some_0,
    FeTests.«assert»]
  simp (config := { contextual := true })
  rfl

end Proofs
