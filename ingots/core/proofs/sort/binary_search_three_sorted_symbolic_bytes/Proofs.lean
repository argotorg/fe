import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

set_option maxHeartbeats 400000
set_option linter.unusedSimpArgs false

private theorem word_eq_of_toNat_eq (x y : UInt256) (h : x.toNat = y.toNat) : x = y := by
  cases x with
  | mk xv =>
    cases y with
    | mk yv =>
      congr 1
      exact Fin.ext h

private theorem lower_bound_three (a b c needle : UInt256) :
    FeTests.lower_bound_array_u8_3 #v[a, b, c] needle =
      pure (if b.toNat < needle.toNat then
        if c.toNat < needle.toNat then UInt256.ofNat 3 else UInt256.ofNat 2
        else if a.toNat < needle.toNat then UInt256.ofNat 1 else UInt256.ofNat 0) := by
  have done0 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 0) (UInt256.ofNat 0) = pure (UInt256.ofNat 0) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    rfl
  have done1 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 1) (UInt256.ofNat 1) = pure (UInt256.ofNat 1) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    rfl
  have done2 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 2) (UInt256.ofNat 2) = pure (UInt256.ofNat 2) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    rfl
  have done3 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 3) (UInt256.ofNat 3) = pure (UInt256.ofNat 3) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    rfl
  have step01 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 0) (UInt256.ofNat 1) =
      pure (if a.toNat < needle.toNat then UInt256.ofNat 1 else UInt256.ofNat 0) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    have hc : (UInt256.ofNat 0).toNat < (UInt256.ofNat 1).toNat := by decide
    have hs : checkedSub (UInt256.ofNat 1) (UInt256.ofNat 0) = pure (UInt256.ofNat 1) := by rfl
    have hd : checkedDiv (UInt256.ofNat 1) (UInt256.ofNat 2) = pure (UInt256.ofNat 0) := by rfl
    have ha : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 0) = pure (UInt256.ofNat 0) := by rfl
    have ha1 : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 1) = pure (UInt256.ofNat 1) := by rfl
    have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 0) = pure a := by rfl
    simp [hc, hs, hd, ha, ha1, hi, FeTests.u8_lt, done0, done1]
    split_ifs <;> rfl
  have step23 : FeTests.lower_bound_array_u8_3.loop #v[a, b, c] needle
      (UInt256.ofNat 2) (UInt256.ofNat 3) =
      pure (if c.toNat < needle.toNat then UInt256.ofNat 3 else UInt256.ofNat 2) := by
    rw [FeTests.lower_bound_array_u8_3.loop]
    have hc : (UInt256.ofNat 2).toNat < (UInt256.ofNat 3).toNat := by decide
    have hs : checkedSub (UInt256.ofNat 3) (UInt256.ofNat 2) = pure (UInt256.ofNat 1) := by rfl
    have hd : checkedDiv (UInt256.ofNat 1) (UInt256.ofNat 2) = pure (UInt256.ofNat 0) := by rfl
    have ha : checkedAdd (UInt256.ofNat 2) (UInt256.ofNat 0) = pure (UInt256.ofNat 2) := by rfl
    have ha1 : checkedAdd (UInt256.ofNat 2) (UInt256.ofNat 1) = pure (UInt256.ofNat 3) := by rfl
    have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 2) = pure c := by rfl
    simp [hc, hs, hd, ha, ha1, hi, FeTests.u8_lt, done2, done3]
    split_ifs <;> rfl
  simp only [FeTests.lower_bound_array_u8_3, FeTests.array_len_u8_3, pure_bind]
  rw [FeTests.lower_bound_array_u8_3.loop]
  have hc : (UInt256.ofNat 0).toNat < (UInt256.ofNat 3).toNat := by decide
  have hs : checkedSub (UInt256.ofNat 3) (UInt256.ofNat 0) = pure (UInt256.ofNat 3) := by rfl
  have hd : checkedDiv (UInt256.ofNat 3) (UInt256.ofNat 2) = pure (UInt256.ofNat 1) := by rfl
  have ha : checkedAdd (UInt256.ofNat 0) (UInt256.ofNat 1) = pure (UInt256.ofNat 1) := by rfl
  have ha1 : checkedAdd (UInt256.ofNat 1) (UInt256.ofNat 1) = pure (UInt256.ofNat 2) := by rfl
  have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 1) = pure b := by rfl
  simp [hc, hs, hd, ha, ha1, hi, FeTests.u8_lt, step01, step23]
  split_ifs <;> rfl

private theorem binary_search_three (a b c needle : UInt256)
    (hab : a.toNat ≤ b.toNat) (hbc : b.toNat ≤ c.toNat) :
    FeTests.binary_search_array_u8_3 #v[a, b, c] needle =
      pure (if needle = a then FeTests.Option_usize.Some (UInt256.ofNat 0)
        else if needle = b then FeTests.Option_usize.Some (UInt256.ofNat 1)
        else if needle = c then FeTests.Option_usize.Some (UInt256.ofNat 2)
        else FeTests.Option_usize.None) := by
  have hlt0 : (UInt256.ofNat 0).toNat < (UInt256.ofNat 3).toNat := by decide
  have hlt1 : (UInt256.ofNat 1).toNat < (UInt256.ofNat 3).toNat := by decide
  have hlt2 : (UInt256.ofNat 2).toNat < (UInt256.ofNat 3).toNat := by decide
  by_cases hb : b.toNat < needle.toNat
  · by_cases hc : c.toNat < needle.toNat
    · have hna : needle ≠ a := by intro h; subst needle; omega
      have hnb : needle ≠ b := by intro h; subst needle; omega
      have hnc : needle ≠ c := by intro h; subst needle; omega
      simp [FeTests.binary_search_array_u8_3, lower_bound_three,
        FeTests.array_len_u8_3, hb, hc, hna, hnb, hnc]
    · have hna : needle ≠ a := by intro h; subst needle; omega
      have hnb : needle ≠ b := by intro h; subst needle; omega
      have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 2) = pure c := by rfl
      simp [FeTests.binary_search_array_u8_3, lower_bound_three,
        FeTests.array_len_u8_3, hi, hlt2,
        FeTests.u8_eq, hb, hc, hna, hnb]
      by_cases heq : needle = c
      · subst needle
        simp [hlt2]
      · have hneq : c ≠ needle := Ne.symm heq
        simp [heq, hneq, hlt2]
  · by_cases ha : a.toNat < needle.toNat
    · have hna : needle ≠ a := by intro h; subst needle; omega
      have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 1) = pure b := by rfl
      by_cases hnb : needle = b
      · subst needle
        simp [FeTests.binary_search_array_u8_3, lower_bound_three,
          FeTests.array_len_u8_3, hi, hlt1, FeTests.u8_eq, hb, ha, hna]
      · have hnc : needle ≠ c := by
          intro heq
          subst needle
          have hbeq : b = c := word_eq_of_toNat_eq b c (by omega)
          exact hnb hbeq.symm
        have hnb' : b ≠ needle := Ne.symm hnb
        simp [FeTests.binary_search_array_u8_3, lower_bound_three,
          FeTests.array_len_u8_3, hi, hlt1, FeTests.u8_eq, hb, ha, hna, hnb, hnb', hnc]
    · by_cases hna : needle = a
      · subst needle
        have hba : ¬ b.toNat < a.toNat := by omega
        have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 0) = pure a := by rfl
        simp [FeTests.binary_search_array_u8_3, lower_bound_three,
          FeTests.array_len_u8_3, hi, hlt0, FeTests.u8_eq, hba]
      · have hnb : needle ≠ b := by
          intro heq
          subst needle
          have heq' : a = b := word_eq_of_toNat_eq a b (by omega)
          exact hna heq'.symm
        have hnc : needle ≠ c := by
          intro heq
          subst needle
          have heq' : a = c := word_eq_of_toNat_eq a c (by omega)
          exact hna heq'.symm
        have hi : FeTests.array_index_ref_u8_3 #v[a, b, c] (UInt256.ofNat 0) = pure a := by rfl
        have hna' : a ≠ needle := Ne.symm hna
        simp [FeTests.binary_search_array_u8_3, lower_bound_three,
          FeTests.array_len_u8_3, hi, hlt0,
          FeTests.u8_eq, hb, ha, hna, hna', hnb, hnc]

private theorem draw_bind {α : Type} (mask : UInt256)
    (f : UInt256 → FeTest.Run α) (inputs : Nat → UInt256) (cursor : Nat) :
    ((FeTest.draw mask >>= f) inputs cursor).run =
      (f (inputs cursor &&& mask) inputs (cursor + 1)).run := by
  rfl

theorem binary_search_three_sorted_symbolic_bytes :
    FeTests.Goal_binary_search_three_sorted_symbolic_bytes := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨4, ?_⟩
  simp [FeTests.binary_search_three_sorted_symbolic_bytes,
    FeTests.any_u8, FeTests.sym_u8, FeTests.u8_MASK,
    FeTests.U8_MASK, FeTests.u8_from_word]
  simp (config := { contextual := true })
    [binary_search_three, FeTests.Option_eq_usize,
      FeTests.usize_eq, FeTests.Option_is_none_usize,
      FeTests.Option_is_some_usize, FeTests.«assert»]
  simp only [draw_bind]
  split_ifs <;> simp_all [FeTests.Option_eq_usize, FeTests.usize_eq,
    FeTests.Option_is_none_usize, FeTests.Option_is_some_usize, FeTests.«assert»] <;> rfl

end Proofs
