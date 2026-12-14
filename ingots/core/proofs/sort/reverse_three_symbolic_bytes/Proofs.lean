import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 1000000

private theorem swap_first_last (a b c : UInt256) :
    FeTests.swap_array_u8_3 #v[a, b, c] (UInt256.ofNat 0) (UInt256.ofNat 2) =
      pure ((), #v[c, b, a]) := by
  rfl

private theorem reverse_three (a b c : UInt256) :
    FeTests.reverse_array_u8_3 #v[a, b, c] = pure ((), #v[c, b, a]) := by
  simp only [FeTests.reverse_array_u8_3, FeTests.array_len_u8_3, pure_bind]
  rw [FeTests.reverse_array_u8_3.loop]
  have hd : checkedDiv (UInt256.ofNat 3) (UInt256.ofNat 2) = pure (UInt256.ofNat 1) := by rfl
  have hs1 : checkedSub (UInt256.ofNat 3) (UInt256.ofNat 1) = pure (UInt256.ofNat 2) := by rfl
  have hs2 : checkedSub (UInt256.ofNat 2) (UInt256.ofNat 0) = pure (UInt256.ofNat 2) := by rfl
  have ha : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 1) = pure (UInt256.ofNat 1) := by rfl
  have hdone : FeTests.reverse_array_u8_3.loop (UInt256.ofNat 3)
      (UInt256.ofNat 1) #v[c, b, a] = pure ((), #v[c, b, a]) := by
    rw [FeTests.reverse_array_u8_3.loop]
    rfl
  simp [hd, hs1, hs2, ha, swap_first_last, hdone]
  intro impossible
  exact False.elim ((by decide : ¬ (UInt256.ofNat 1).toNat ≤ (UInt256.ofNat 0).toNat) impossible)

private theorem reversed_index_zero (a b c : UInt256) :
    (#v[c, b, a] : Vector UInt256 3)[(UInt256.ofNat 0).toNat]! = c := by rfl
private theorem reversed_index_one (a b c : UInt256) :
    (#v[c, b, a] : Vector UInt256 3)[(UInt256.ofNat 1).toNat]! = b := by rfl
private theorem reversed_index_two (a b c : UInt256) :
    (#v[c, b, a] : Vector UInt256 3)[(UInt256.ofNat 2).toNat]! = a := by rfl

theorem reverse_three_symbolic_bytes : FeTests.Goal_reverse_three_symbolic_bytes := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨3, ?_⟩
  simp [FeTests.reverse_three_symbolic_bytes, FeTests.any_u8, FeTests.sym_u8,
    FeTests.u8_MASK, FeTests.U8_MASK, FeTests.u8_from_word, reverse_three,
    reversed_index_zero, reversed_index_one, reversed_index_two]
  simp (config := { contextual := true }) [FeTests.«assert»]
  rfl

end Proofs
