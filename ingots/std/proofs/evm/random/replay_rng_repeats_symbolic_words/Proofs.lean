import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

private abbrev W := UInt256.ofNat

private theorem next_zero (a b : UInt256) :
    FeTests.ReplayRng_next_2 ⟨#v[a, b], W 0⟩ =
      pure (a, ⟨#v[a, b], W 1⟩) := by
  rfl

private theorem next_one (a b : UInt256) :
    FeTests.ReplayRng_next_2 ⟨#v[a, b], W 1⟩ =
      pure (b, ⟨#v[a, b], W 0⟩) := by
  simp [FeTests.ReplayRng_next_2, checkIndex, checkedAdd, checkedRem,
    UInt256.size, show (W 1).toNat = 1 by decide,
    show W 1 + W 1 = W 2 by decide,
    show W 2 % W 2 = W 0 by decide,
    show W 2 ≠ (⟨0⟩ : UInt256) by decide]

theorem replay_rng_repeats_symbolic_words :
    FeTests.Goal_replay_rng_repeats_symbolic_words := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.replay_rng_repeats_symbolic_words,
    FeTests.any_u256, FeTests.sym_u256, FeTests.u256_MASK,
    FeTests.U256_MASK, FeTests.u256_from_word,
    FeTests.ReplayRng_new_2, next_zero, next_one,
    FeTests.«assert»]
  rfl

end Proofs
