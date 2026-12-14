import TestModel
import Reasoning.EVMWord

open Ethereum Fe Fe.EVM FeTests Reasoning.Theory
namespace Search

/-- Searching an empty span for a byte-sized Text ends without touching memory. -/
theorem empty (ptr start : UInt256) :
    text_find_Needle {} ⟨ptr, UInt256.ofNat 0⟩ start = pure .None := rfl

/-- The search also returns None beyond the final valid starting byte of any span. -/
theorem no_start (span : MemSlice_u8) (start : UInt256) (outside : span.len.toNat ≤ start.toNat) :
    text_find_Needle {} span start = pure .None := by
  by_cases zero : span.len.toNat = 0
  · cases span with
    | mk ptr len =>
      have e : len = UInt256.ofNat 0 := u256_inj zero
      subst len
      exact empty _ _
  · have positive : 1 ≤ span.len.toNat := by omega
    have guard : ¬ span.len.toNat < (UInt256.ofNat 1).toNat := by exact Nat.not_lt_of_ge positive
    have sub : checkedSub span.len (UInt256.ofNat 1) = pure (UInt256.sub span.len (UInt256.ofNat 1)) :=
      ite_eq_right guard
    unfold text_find_Needle
    simp only [Needle_text_len, MemSlice_len_u8, pure_bind, guard, decide_false, Bool.false_eq_true, ite_false, sub]
    rw [text_find_Needle.loop.eq_1]
    have h : ¬ start.toNat ≤ (UInt256.sub span.len (UInt256.ofNat 1)).toNat := by
      rw [usub_toNat (a := span.len) (b := UInt256.ofNat 1) positive]
      change ¬start.toNat ≤ span.len.toNat - 1
      omega
    simp only [h, decide_false, Bool.false_eq_true, ite_false]

/-- The optimized search for a nonempty word also stops before reading the span. -/
theorem no_word_start (span : MemSlice_u8) (word len start : UInt256)
    (nonempty : 0 < len.toNat) (outside : span.len.toNat ≤ start.toNat) :
    find_word span word len start = pure .None := by
  unfold find_word
  by_cases short : span.len.toNat < len.toNat
  · simp only [MemSlice_len_u8, pure_bind, short, decide_true, ite_true]
  · have sub : checkedSub span.len len = pure (UInt256.sub span.len len) := ite_eq_right short
    have beyond : (UInt256.sub span.len len).toNat < start.toNat := by
      rw [usub_toNat (Nat.le_of_not_gt short)]
      omega
    simp only [MemSlice_len_u8, pure_bind, short, decide_false, Bool.false_eq_true,
      ite_false, sub, beyond, decide_true, ite_true]

private def check (search : MemSlice_u8 → UInt256 → FeM Option_usize) : FeTest.Run Unit := do
  let start ← any_usize
  let span ← MemSlice_empty_u8
  let result ← search span start
  let absent ← Option_is_none_usize result
  let _ ← FeTests.«assert» absent
  return ()

/-- Both Fe tests allocate the empty span through the public API, draw one word and assert None. -/
theorem valid_search (search : MemSlice_u8 → UInt256 → FeM Option_usize)
    (miss : ∀ ptr start, search ⟨ptr, UInt256.ofNat 0⟩ start = pure .None) :
    FeTest.ValidFreshMemory (check search) := by
  intro env world
  let w := { world with memory := ByteArray.empty }
  have success (inputs : Nat → UInt256) :
      ∃ final, (((check search) inputs 0).run.exec env w) = some (.ok (.ok ((), 1), final)) := by
    let start := inputs 0 &&& UInt256.ofNat (2^256-1)
    let finish (m : FeM Option_usize) : FeTest.Run Unit := do
      let x ← m
      let b ← Option_is_none_usize x
      let _ ← FeTests.«assert» b
      return ()
    change ∃ final, ((finish (search ⟨UInt256.ofNat 0, UInt256.ofNat 0⟩ start) inputs 1).run.exec env w)
        = some (.ok (.ok ((), 1), final))
    rw [miss]
    exact ⟨_, rfl⟩
  constructor
  · intro inputs
    obtain ⟨final, ok⟩ := success inputs
    exact ⟨_, final, ok⟩
  · let inputs : Nat → UInt256 := fun _ => UInt256.ofNat 0
    obtain ⟨final, ok⟩ := success inputs
    exact ⟨inputs, 1, final, ok⟩

end Search

namespace Proofs

theorem empty_search_all_offsets : FeTests.Goal_empty_search_all_offsets := by
  apply Search.valid_search (pattern_find_Needle {})
  intro ptr start
  unfold pattern_find_Needle
  rw [Search.no_start _ _ (Nat.zero_le _)]

private abbrev W := UInt256.ofNat

set_option maxRecDepth 8192 in
theorem literal_search_empty_span : FeTests.Goal_literal_search_empty_span := by
  let literal := UInt256.ofNat 120
  apply Search.valid_search (pattern_find_String_1 literal)
  intro ptr start
  unfold pattern_find_String_1 String_text_find_1
  have padded : padded_word_1 literal = pure (W 120) := by
    have shift : (W 1 <<< W 8) = W 256 := by decide +kernel
    have mask : W 120 &&& W 255 = W 120 := by decide +kernel
    unfold padded_word_1
    rw [show checkedMul (W 1) (W 8) = pure (W 8) by rfl]
    simp only [literal, pure_bind, shift, show checkedSub (W 256) (W 1) = pure (W 255) by rfl, mask]
  have clz : IntTy.leadingZeros (.u 256) (UInt256.ofNat 120) = UInt256.ofNat 249 := by decide +kernel
  have length : String_len_1 literal = pure (UInt256.ofNat 1) := by
    unfold String_len_1
    rw [padded]
    simp only [pure_bind, show UInt256.ofNat 120 ≠ UInt256.ofNat 0 by decide, decide_false,
      Bool.false_eq_true, ite_false, clz]
    rfl
  have word : String_text_word_1 literal (W 1) = pure (W 120 <<< W 248) := by
    unfold String_text_word_1
    rw [padded]
    rfl
  simp only [length, word, pure_bind]
  rw [Search.no_word_start _ _ _ _ (by decide) (Nat.zero_le _)]

end Proofs
