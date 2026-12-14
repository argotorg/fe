import TestModel
import Reasoning.EVMWord
open Ethereum Reasoning.Theory Fe Fe.EVM FeTests

namespace Proofs
private abbrev W := UInt256.ofNat

private theorem fits24 (x : UInt256) : (x &&& W 0xffffff).toNat < 2^24 := by
  rw [show (x &&& W 0xffffff).toNat = x.toNat &&& 0xffffff from uland_toNat ..]
  exact Nat.lt_of_le_of_lt Nat.and_le_right (by decide)

private theorem shr24 (v : UInt256) : (v >>> W 24).toNat = (v.toNat >>> 24) % 2^256 := rfl
private theorem shl24 (v : UInt256) : (v <<< W 24).toNat = (v.toNat <<< 24) % 2^256 := rfl
private theorem shr232 (v : UInt256) : (v >>> W 232).toNat = (v.toNat >>> 232) % 2^256 := rfl
private theorem shl232 (v : UInt256) : (v <<< W 232).toNat = (v.toNat <<< 232) % 2^256 := rfl

private theorem shifts (v : UInt256) (h : v.toNat < 2^24) :
    v >>> W 24 = W 0 ∧
    (v <<< W 232) >>> W 232 = v ∧ (v <<< W 232) <<< W 24 = W 0 := by
  have fit : v.toNat * 2^232 < 2^256 := by
    exact Nat.mul_lt_mul_of_pos_right h (by decide : 0 < 2^232)
  constructor
  · apply u256_inj
    rw [shr24, Nat.shiftRight_eq_div_pow, Nat.div_eq_of_lt h]
    rfl
  constructor
  · apply u256_inj
    rw [shr232, shl232, Nat.shiftLeft_eq, Nat.mod_eq_of_lt fit, Nat.shiftRight_eq_div_pow,
        Nat.mul_div_cancel _ (by decide : 0 < 2^232), Nat.mod_eq_of_lt (show v.toNat < 2^256 from v.val.isLt)]
  · apply u256_inj
    rw [shl24, shl232]
    simp only [Nat.shiftLeft_eq]
    rw [Nat.mod_eq_of_lt fit, Nat.mul_assoc,
        show 2^232 * 2^24 = 2^256 by decide, Nat.mul_mod_left]
    rfl
private theorem encode (v : UInt256) (fits : v >>> W 24 = W 0) :
    FixedBytes_word_3 ⟨v⟩ = pure (v <<< W 232) := by
  unfold FixedBytes_word_3 encode_fixed_bytes_word
  simp only [show ¬ W 3 = W 0 by decide, show ¬ (W 32).toNat < (W 3).toNat by decide,
    show ¬ W 3 = W 32 by decide, decide_false, Bool.false_eq_true, ite_false,
    show W 3 * W 8 = W 24 by decide, fits, decide_true, ite_true,
    show (W 32 - W 3) * W 8 = W 232 by decide]

theorem bytes3_abi_word_is_left_aligned : FeTests.Goal_bytes3_abi_word_is_left_aligned := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨1, ?_⟩
  let value := truncate 32 (inputs 0 &&& W 0xffffffff) &&& W 0xffffff
  obtain ⟨fits, high, low⟩ := shifts value (fits24 _)
  let check (v : UInt256) : FeTest.Run Unit := do
    let word ← FixedBytes_word_3 ⟨v⟩
    let _ ← FeTests.«assert» (decide (word >>> W 232 = v))
    let _ ← FeTests.«assert» (decide (word <<< W 24 = W 0))
    pure ()
  change (check value inputs 1).run = _
  have ew : (liftM (FixedBytes_word_3 ⟨value⟩) : FeTest.Run UInt256) = pure (value <<< W 232) := by
    rw [encode value fits]
    rfl
  simp only [check, ew, pure_bind, high, low, decide_true]
  rfl

end Proofs
