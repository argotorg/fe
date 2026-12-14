import TestModel

namespace StepProof
open Ethereum Fe Fe.EVM FeTests

/-- A never-matching pattern starts with the whole span as its only part. -/
theorem first_part (base : MemSlice_u8) (width : UInt256) :
    Split_start_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base =
      pure (UInt256.ofNat 0, base.len) := rfl

/-- The first part exists, regardless of the symbolic width. -/
theorem has_first (base : MemSlice_u8) (width : UInt256) :
    Split_has_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base
      (UInt256.ofNat 0, base.len) = pure true := by
  have zero : (UInt256.ofNat 0).toNat = 0 := by decide
  simp [Split_has_NeverMatch, MemSlice_len_u8, zero]

/-- The sole yielded part has the length of the input byte. -/
theorem at_first (base : MemSlice_u8) (width : UInt256)
    (one_byte : base.len = UInt256.ofNat 1) :
    (do
      let part ← Split_at_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base
        (UInt256.ofNat 0, base.len)
      MemSlice_len_u8 part) = pure (UInt256.ofNat 1) := by
  simp [Split_at_NeverMatch, MemSlice_slice_ref_u8,
    MemSlice_from_raw_parts_ref_u8, elem_u8, usize_wrapping_mul, checkedSub, one_byte]
  rfl

/-- The last step of a one-byte split is safe for every pattern length. -/
theorem final_step_all_widths (base : MemSlice_u8) (width : UInt256)
    (one_byte : base.len = UInt256.ofNat 1) :
    Split_next_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base
      (UInt256.ofNat 0, base.len) =
      pure (UInt256.ofNat 2, UInt256.ofNat 1) := by
  have safe : ¬ UInt256.size ≤ (UInt256.ofNat 1).toNat + (UInt256.ofNat 1).toNat := by decide
  have two : UInt256.ofNat 1 + UInt256.ofNat 1 = UInt256.ofNat 2 := by decide
  simp [Split_next_NeverMatch, MemSlice_len_u8, one_byte, checkedAdd, safe, two]

/-- The state after the last step does not yield another part. -/
theorem has_finished (base : MemSlice_u8) (width : UInt256)
    (one_byte : base.len = UInt256.ofNat 1) :
    Split_has_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base
      (UInt256.ofNat 2, UInt256.ofNat 1) = pure false := by
  simp [Split_has_NeverMatch, MemSlice_len_u8, one_byte]
  rfl

/-- The exported Fe loop runs exactly once for a never-matching pattern. -/
theorem one_iteration (base : MemSlice_u8) (bytes : MemBuffer) (width : UInt256)
    (one_byte : base.len = UInt256.ofNat 1) :
    split_never_matching_pattern_yields_one_part.loop base bytes (UInt256.ofNat 0)
      (Split_NeverMatch.mk (NeverMatch.mk width)) (UInt256.ofNat 0, base.len) =
      pure () := by
  rw [split_never_matching_pattern_yields_one_part.loop.eq_1]
  have no_lt : ¬ (UInt256.ofNat 1).toNat < (UInt256.ofNat 0).toNat := by decide
  have sub : UInt256.sub (UInt256.ofNat 1) (UInt256.ofNat 0) = UInt256.ofNat 1 := by decide
  simp only [has_first]
  simp [Split_at_NeverMatch, MemSlice_slice_ref_u8,
    MemSlice_from_raw_parts_ref_u8, elem_u8, usize_wrapping_mul, checkedSub,
    MemSlice_len_u8, one_byte, no_lt, sub]
  have safe : ¬ UInt256.size ≤ (UInt256.ofNat 0).toNat + (UInt256.ofNat 1).toNat := by decide
  have add : UInt256.ofNat 0 + UInt256.ofNat 1 = UInt256.ofNat 1 := by decide
  have hnext : Split_next_NeverMatch (Split_NeverMatch.mk (NeverMatch.mk width)) base
      (UInt256.ofNat 0, UInt256.ofNat 1) = pure (UInt256.ofNat 2, UInt256.ofNat 1) := by
    simpa [one_byte] using final_step_all_widths base width one_byte
  simp [FeTests.«assert», checkedAdd, safe, add, hnext]
  rw [split_never_matching_pattern_yields_one_part.loop.eq_1]
  simp [has_finished base width one_byte, FeTests.«assert»,
    MemBuffer_drop, dealloc_u8, cast_u8_u8]

end StepProof
