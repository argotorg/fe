import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

theorem unwrap_or_returns_payload_or_default :
    FeTests.Goal_unwrap_or_returns_payload_or_default := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨4, ?_⟩
  simp [FeTests.unwrap_or_returns_payload_or_default,
    FeTests.any_bool, FeTests.bool_sym,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word,
    FeTests.Result_unwrap_or_u8_u8, FeTests.Result_u8_u8.Ok_0,
    FeTests.«assert»]
  simp (config := { contextual := true })
  rfl

end Proofs
