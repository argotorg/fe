import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 200000
set_option linter.unusedSimpArgs false

private theorem bool_pair_pure (p q : Prop) [Decidable p] [Decidable q] :
    (if p then if q then (pure true : FeM Bool) else pure false else pure false) =
      pure (decide p && decide q) := by
  by_cases hp : p <;> by_cases hq : q <;> simp [hp, hq]

private theorem below_two (x : Nat) (h : x < 2) : ¬ 2 ≤ x := by omega

private theorem terminal_branch (x : Nat) (m : FeM Unit) :
    (if x < 2 then (liftM (if 2 ≤ x then m else pure ()) : FeTest.Run Unit)
      else pure ()) = pure () := by
  by_cases h : x < 2
  · simp [h, below_two x h]
  · simp [h]

theorem take_cursor_stops_at_symbolic_limit :
    FeTests.Goal_take_cursor_stops_at_symbolic_limit := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  simp [FeTests.take_cursor_stops_at_symbolic_limit,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word,
    FeTests.take_array_u8_2, FeTests.take_Identity_array_u8_2,
    FeTests.Take_start_Identity_array_u8_2,
    FeTests.Identity_start_array_u8_2, FeTests.array_start_u8_2,
    FeTests.Take_has_Identity_array_u8_2,
    FeTests.Identity_has_array_u8_2, FeTests.array_has_u8_2,
    FeTests.«assert», bool_pair_pure]
  simp (config := { contextual := true }) [FeTests.«assert», terminal_branch]
  simp only [show (UInt256.ofNat 2).toNat = 2 by rfl, terminal_branch]
  simp
  rfl

end Proofs
