import TestModel

namespace Proofs
open Ethereum Fe Fe.EVM FeTests

private abbrev W := UInt256.ofNat
private abbrev byte (n : Fin 256) := W n.val

-- Compute the single-byte identities once, including the right shift that drops a byte.
private theorem byte_ops : ∀ n : Fin 256,
    let x := byte n
    x &&& W 255 = x ∧ x >>> W 0 = x ∧ x >>> W 8 = W 0 ∧
    x <<< W 0 = x ∧ x ||| W 0 = x ∧ W 0 ||| x = x := by
  decide +kernel

private theorem byte_zeros : ∀ n : Fin 256, byte n ≠ W 0 →
    UInt256.div (IntTy.leadingZeros (.u 256) (byte n)) (W 8) = W 31 := by
  decide +kernel

private theorem padded (n : Fin 256) : padded_word_1 (byte n) = pure (byte n) := by
  change (pure (byte n &&& W 255) : FeM UInt256) = _
  rw [(byte_ops n).1]

private theorem byte_length (n : Fin 256) : String_len_1 (byte n) =
    pure (if byte n = W 0 then W 0 else W 1) := by
  unfold String_len_1
  rw [padded]
  simp only [pure_bind]
  by_cases hz : byte n = W 0
  · simp [hz]
  · simp only [hz, decide_false, Bool.false_eq_true, ite_false]
    change (do
      let v ← checkedSub (W 32) (UInt256.div (IntTy.leadingZeros (.u 256) (byte n)) (W 8))
      word_to_usize v) = _
    rw [byte_zeros n hz]
    rfl

-- Two nonzero bytes occupy distinct positions; zero bytes contribute no text.
private theorem concat_bytes (a b : Fin 256) :
    concat_1_1_2 (byte a) (byte b) = pure
      (if byte a = W 0 then byte b else if byte b = W 0 then byte a
       else (byte a <<< W 8) ||| byte b) := by
  obtain ⟨_, rightA, _, leftA, orZero, _⟩ := byte_ops a
  obtain ⟨_, rightB, _, leftB, _, zeroOr⟩ := byte_ops b
  by_cases ha : byte a = W 0 <;> by_cases hb : byte b = W 0
  all_goals simp only [concat_1_1_2, byte_length, padded, ha, hb,
    ite_true, ite_false, pure_bind]
  · rfl
  · change (pure (((W 0 >>> W 0) <<< W 8) ||| (byte b >>> W 0)) : FeM UInt256) = _
    rw [rightB]
    exact congrArg pure zeroOr
  · change (pure (((byte a >>> W 0) <<< W 0) ||| W 0) : FeM UInt256) = _
    rw [rightA, leftA, orZero]
  · change (pure (((byte a >>> W 0) <<< W 8) ||| (byte b >>> W 0)) : FeM UInt256) = _
    rw [rightA, rightB]

private theorem check_ok (a b : Fin 256) :
    (do
      let actual ← concat_1_1_2 (byte a) (byte b)
      if decide (byte a = W 0) then
        let _ ← FeTests.«assert» (decide (actual = byte b))
        pure ()
      else if decide (byte b = W 0) then
        let _ ← FeTests.«assert» (decide (actual = byte a))
        pure ()
      else
        let _ ← FeTests.«assert» (decide (actual = ((byte a <<< W 8) ||| byte b)))
        pure () : FeTest.Run Unit) = pure () := by
  simp only [concat_bytes]
  by_cases ha : byte a = W 0 <;> by_cases hb : byte b = W 0
  all_goals simp [ha, hb, FeTests.«assert»]

private def drawnByte (w : UInt256) : Fin 256 :=
  ⟨(w &&& W 255).toNat % 256, Nat.mod_lt _ (by decide)⟩

theorem concat_two_bytes_matches_packed_layout :
    FeTests.Goal_concat_two_bytes_matches_packed_layout := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  let check (a b : UInt256) : FeTest.Run Unit := do
    let actual ← concat_1_1_2 a b
    if decide (a = W 0) then
      let _ ← FeTests.«assert» (decide (actual = b))
      pure ()
    else if decide (b = W 0) then
      let _ ← FeTests.«assert» (decide (actual = a))
      pure ()
    else
      let _ ← FeTests.«assert» (decide (actual = ((a <<< W 8) ||| b)))
      pure ()
  change (check (byte (drawnByte (inputs 0))) (byte (drawnByte (inputs 1))) inputs 2).run = _
  simp only [check, check_ok]
  rfl

end Proofs
