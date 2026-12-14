import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

theorem digest_preimage_prefix_and_order :
    FeTests.Goal_digest_preimage_prefix_and_order := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  have h0 :
      (UInt256.ofNat 6401 <<< UInt256.ofNat 240) >>> UInt256.ofNat 248 =
        UInt256.ofNat 25 := by decide
  have h1 :
      (UInt256.ofNat 6401 <<< UInt256.ofNat 240) >>> UInt256.ofNat 240 &&&
        UInt256.ofNat 255 = UInt256.ofNat 1 := by decide
  have h2 :
      (UInt256.ofNat 6401 <<< UInt256.ofNat 240) <<< UInt256.ofNat 16 =
        UInt256.ofNat 0 := by decide
  have h10 : UInt256.ofNat 1 ≠ UInt256.ofNat 0 := by decide
  have h20 : UInt256.ofNat 2 ≠ UInt256.ofNat 0 := by decide
  have h21 : UInt256.ofNat 2 ≠ UInt256.ofNat 1 := by decide
  simp [FeTests.digest_preimage_prefix_and_order,
    FeTests.digest_preimage_word, FeTests.any_u256,
    FeTests.sym_u256, FeTests.u256_MASK, FeTests.U256_MASK,
    FeTests.u256_from_word, FeTests.«assert», h0, h1, h2,
    h10, h20, h21]
  rfl

end Proofs
