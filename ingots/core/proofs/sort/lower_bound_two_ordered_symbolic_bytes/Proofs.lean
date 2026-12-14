import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 200000
set_option linter.unusedSimpArgs false

private theorem lower_bound_two (lo hi needle : UInt256)
    (horder : lo.toNat ≤ hi.toNat) :
    FeTests.lower_bound_array_u8_2 #v[lo, hi] needle =
      pure (if needle.toNat ≤ lo.toNat then UInt256.ofNat 0
        else if needle.toNat ≤ hi.toNat then UInt256.ofNat 1
        else UInt256.ofNat 2) := by
  simp only [FeTests.lower_bound_array_u8_2, FeTests.array_len_u8_2, pure_bind]
  rw [FeTests.lower_bound_array_u8_2.loop]
  have hs : checkedSub (UInt256.ofNat 2) (UInt256.ofNat 0) =
      pure (UInt256.ofNat 2) := by rfl
  have hd : checkedDiv (UInt256.ofNat 2) (UInt256.ofNat 2) =
      pure (UInt256.ofNat 1) := by rfl
  have ha : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 1) =
      pure (UInt256.ofNat 1) := by rfl
  have hidx : FeTests.array_index_ref_u8_2 #v[lo, hi] (UInt256.ofNat 1) = pure hi := by rfl
  have hc : (UInt256.ofNat 0).toNat < (UInt256.ofNat 2).toNat := by decide
  simp only [hc, ↓reduceIte, hs, hd, ha, hidx, FeTests.u8_lt, pure_bind]
  by_cases hhi : hi.toNat < needle.toNat
  · have hlo : ¬ needle.toNat ≤ lo.toNat := by omega
    have hh : ¬ needle.toNat ≤ hi.toNat := by omega
    have ha2 : checkedAdd (UInt256.ofNat 1) (UInt256.ofNat 1) =
        pure (UInt256.ofNat 2) := by rfl
    have hdone : FeTests.lower_bound_array_u8_2.loop #v[lo, hi] needle
        (UInt256.ofNat 2) (UInt256.ofNat 2) = pure (UInt256.ofNat 2) := by
      rw [FeTests.lower_bound_array_u8_2.loop]
      rfl
    simp [hhi, hlo, hh, ha2, hdone]
  · have hh : needle.toNat ≤ hi.toNat := by omega
    simp only [hhi, ↓reduceIte]
    rw [FeTests.lower_bound_array_u8_2.loop]
    have hs1 : checkedSub (UInt256.ofNat 1) (UInt256.ofNat 0) =
        pure (UInt256.ofNat 1) := by rfl
    have hd1 : checkedDiv (UInt256.ofNat 1) (UInt256.ofNat 2) =
        pure (UInt256.ofNat 0) := by rfl
    have ha1 : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 0) =
        pure (UInt256.ofNat 0) := by rfl
    have hidx0 : FeTests.array_index_ref_u8_2 #v[lo, hi] (UInt256.ofNat 0) = pure lo := by rfl
    have hc1 : (UInt256.ofNat 0).toNat < (UInt256.ofNat 1).toNat := by decide
    have hdone0 : FeTests.lower_bound_array_u8_2.loop #v[lo, hi] needle
        (UInt256.ofNat 0) (UInt256.ofNat 0) = pure (UInt256.ofNat 0) := by
      rw [FeTests.lower_bound_array_u8_2.loop]
      rfl
    have hdone1 : FeTests.lower_bound_array_u8_2.loop #v[lo, hi] needle
        (UInt256.ofNat 1) (UInt256.ofNat 1) = pure (UInt256.ofNat 1) := by
      rw [FeTests.lower_bound_array_u8_2.loop]
      rfl
    simp [hc, hc1, hhi, hh, hs1, hd1, ha1, hidx0, hdone0, hdone1,
      FeTests.u8_lt]
    by_cases hlo : lo.toNat < needle.toNat
    · have hnlo : ¬ needle.toNat ≤ lo.toNat := by omega
      simp [hlo, hnlo, ha, hdone1]
    · have hle : needle.toNat ≤ lo.toNat := by omega
      simp [hlo, hle]

private theorem lower_bound_two_reversed (a b needle : UInt256)
    (hreverse : ¬ a.toNat ≤ b.toNat) :
    FeTests.lower_bound_array_u8_2 #v[b, a] needle =
      pure (if needle.toNat ≤ b.toNat then UInt256.ofNat 0
        else if needle.toNat ≤ a.toNat then UInt256.ofNat 1
        else UInt256.ofNat 2) :=
  lower_bound_two b a needle (by omega)

theorem lower_bound_two_ordered_symbolic_bytes :
    FeTests.Goal_lower_bound_two_ordered_symbolic_bytes := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨3, ?_⟩
  simp [FeTests.lower_bound_two_ordered_symbolic_bytes,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word]
  simp (config := { contextual := true })
    [lower_bound_two, lower_bound_two_reversed, FeTests.«assert»]
  rfl

end Proofs
