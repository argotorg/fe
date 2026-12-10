import TestModel
import Packing
import LibraryChecks

namespace Proofs
set_option maxRecDepth 8192
open Ethereum Fe Fe.EVM FeTests

private def finish (b : Bool) : FeTest.Run Unit := do
  let _ ← FeTests.«assert» b
  return ()

private def checkWidth (bits : Nat) (cap v : UInt256) : FeTest.Run Unit := do
  let packed ← (pure (truncate bits v) : FeM UInt256)
  let _ ← FeTests.«assert» (decide (packed.toNat ≤ cap.toNat))
  return ()

private theorem checkWidth_ok (bits : Nat) (cap : UInt256) (width : cap.toNat + 1 = 2^bits)
    (v : UInt256) : checkWidth bits cap v = pure () := by
  have bound := Packing.truncate_bound bits v
  have good := decide_eq_true (show (truncate bits v).toNat ≤ cap.toNat by omega)
  unfold checkWidth
  change (do let _ ← FeTests.«assert» (decide ((truncate bits v).toNat ≤ cap.toNat))
             pure () : FeTest.Run Unit) = _
  rw [good]
  rfl

private theorem width_test (bits : Nat) (cap : UInt256) (source : FeTest.Run UInt256)
    (width : cap.toNat + 1 = 2^bits)
    (draws : ∀ inputs, (((source >>= fun _ => pure ()) : FeTest.Run Unit) inputs 0).run =
      pure (.ok ((), 1))) : FeTest.Valid (source >>= checkWidth bits cap) := by
  rw [show checkWidth bits cap = fun _ => pure () from funext (checkWidth_ok bits cap width)]
  apply FeTest.valid_of_success
  exact fun inputs => ⟨1, draws inputs⟩

theorem signed_byte_fits : Goal_signed_byte_fits := by
  change FeTest.Valid (any_i8 >>= checkWidth 8 (UInt256.ofNat 255))
  exact width_test _ _ _ (by decide) (fun _ => rfl)

theorem packed_i16_fits_its_field : Goal_packed_i16_fits_its_field := by
  change FeTest.Valid (any_i16 >>= checkWidth 16 (UInt256.ofNat 0xffff))
  exact width_test _ _ _ (by decide) (fun _ => rfl)

theorem packed_i32_fits_its_field : Goal_packed_i32_fits_its_field := by
  change FeTest.Valid (any_i32 >>= checkWidth 32 (UInt256.ofNat 0xffffffff))
  exact width_test _ _ _ (by decide) (fun _ => rfl)

theorem packed_i64_fits_its_field : Goal_packed_i64_fits_its_field := by
  change FeTest.Valid (any_i64 >>= checkWidth 64 (UInt256.ofNat 0xffffffffffffffff))
  exact width_test _ _ _ (by decide) (fun _ => rfl)

theorem packed_i128_fits_its_field : Goal_packed_i128_fits_its_field := by
  change FeTest.Valid (any_i128 >>= checkWidth 128 (UInt256.ofNat 0xffffffffffffffffffffffffffffffff))
  exact width_test _ _ _ (by decide) (fun _ => rfl)

theorem signed_byte_preserves_neighbors : Goal_signed_byte_preserves_neighbors := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨2, ?_⟩
  let before := inputs 0 &&& UInt256.ofNat (2^256 - 1)
  let value := Packing.signedByte (inputs 1 &&& UInt256.ofNat 255)
  let lane := truncate 8 value <<< (UInt256.ofNat 8)
  let mask := UInt256.ofNat 65280
  change (finish (decide ((((before &&& ~~~mask) ||| (lane &&& mask)) &&& ~~~mask) =
    before &&& ~~~mask)) inputs 2).run = _
  simp only [Packing.outside_byte before lane, mask, decide_true]
  rfl

theorem negative_byte_has_sign_bit : Goal_negative_byte_has_sign_bit := by
  apply FeTest.valid_of_results
  · intro inputs
    let v := Packing.signedByte (inputs 0 &&& UInt256.ofNat 255)
    let body (keep : Bool) : FeTest.Run Unit := do
      let _ ← FeTests.assume keep
      finish (decide ((truncate 8 v &&& UInt256.ofNat 128) = UInt256.ofNat 128))
    change ∃ r, (body (v.sltBool (UInt256.ofNat 0)) inputs 1).run = pure r
    cases h : v.sltBool (UInt256.ofNat 0) with
    | false => exact ⟨.error (), rfl⟩
    | true =>
      refine ⟨.ok ((), 1), ?_⟩
      dsimp only [body]
      rw [Packing.sign_bit (inputs 0) h]
      rfl
  · exact ⟨fun _ => UInt256.ofNat 255, 1, rfl⟩

theorem signed_custom_width_minus_one_packs_to_three_bytes :
    Goal_signed_custom_width_minus_one_packs_to_three_bytes := by
  apply FeTest.valid_of_success
  exact fun _ => ⟨0, rfl⟩

theorem signed_constant_pattern_agrees_with_equality : Goal_signed_constant_pattern_agrees_with_equality := by
  let k := IntTy.wrap (.i 256) (-3)
  have matches_ok (v : UInt256) : matches_negative v = pure (decide (v = k)) := by
    by_cases h : v = k <;> simp [matches_negative, ← show k = IntTy.wrap (.i 256) (-3) from rfl, h]
  let check (v : UInt256) : FeTest.Run Unit := do
    let m ← matches_negative v
    let n ← NEGATIVE
    let _ ← FeTests.«assert» (m == decide (v = n))
    return ()
  have good (v : UInt256) : check v = pure () := by
    have lift_pure {α : Type} (x : α) : (liftM (pure x : FeM α) : FeTest.Run α) = pure x := rfl
    simp only [check, matches_ok, show NEGATIVE = pure k from rfl, lift_pure, pure_bind, beq_self_eq_true]
    rfl
  change FeTest.Valid (any_i8 >>= check)
  rw [show check = fun _ => pure () from funext good]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

theorem signed_set_word_extends_the_packed_byte : Goal_signed_set_word_extends_the_packed_byte := by
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨1, ?_⟩
  let v := Packing.signedByte (inputs 0 &&& UInt256.ofNat 255)
  let low := truncate 8 v
  have eq : v = Packing.signedSetWord low := Packing.signed_set_word (inputs 0)
  have matches_ok : set_word_matches v = pure true := by
    unfold set_word_matches
    simp only [show i8_to_packed v = pure low from rfl, pure_bind,
      show i8_to_set_word v = pure v from rfl]
    by_cases h : low.toNat < 128
    · simp only [Packing.signedSetWord, ite_eq_left h] at eq
      simp [h, eq, show (UInt256.ofNat 128).toNat = 128 from rfl]
    · simp only [Packing.signedSetWord, ite_eq_right h] at eq
      simp [h, eq, show (UInt256.ofNat 128).toNat = 128 from rfl]
  let rest : FeTest.Run Unit := do
    let b ← set_word_matches v
    let _ ← FeTests.«assert» b
    return ()
  change (rest inputs 1).run = _
  simp only [rest, matches_ok]
  rfl

end Proofs
