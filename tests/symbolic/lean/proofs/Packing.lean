import Fe.EVM.Int
import Reasoning.EVMWord

namespace Packing
open Ethereum Fe Fe.EVM

theorem truncate_bound (bits : Nat) (v : UInt256) :
    (truncate bits v).toNat < 2 ^ bits := by
  change (v.toNat % 2 ^ bits) % UInt256.size < 2 ^ bits
  exact lt_of_le_of_lt (Nat.mod_le _ _) (Nat.mod_lt _ (by positivity))

open Reasoning.Theory

theorem outside_byte (word lane : UInt256) :
    let mask := UInt256.ofNat 65280
    (((word &&& ~~~mask) ||| (lane &&& mask)) &&& ~~~mask) = word &&& ~~~mask := by
  dsimp only
  apply u256_inj
  simp only [show ∀ a b : UInt256, (a &&& b).toNat = a.toNat &&& b.toNat from uland_toNat,
    show ∀ a b : UInt256, (a ||| b).toNat = a.toNat ||| b.toNat from u256_lor_toNat_exact,
    Nat.and_or_distrib_right, Nat.and_assoc, Nat.and_self]
  rw [show (UInt256.ofNat 65280).toNat &&& (~~~(UInt256.ofNat 65280)).toNat = 0 by decide]
  simp

def signedByte (bits : UInt256) := IntTy.cast (.u 256) (.i 8) bits

/-- Transfer a property checked on the 256 distinct signed bytes to an arbitrary host draw. -/
theorem signedByte_cases {P : UInt256 → Prop}
    (all : ∀ n : Fin 256, P (signedByte (UInt256.ofNat n.val))) (input : UInt256) :
    P (signedByte (input &&& UInt256.ofNat 255)) := by
  let byte : Fin 256 := ⟨(input &&& UInt256.ofNat 255).toNat, by
    rw [show (input &&& UInt256.ofNat 255).toNat = input.toNat &&& (2^8 - 1) from uland_toNat ..,
      Nat.and_two_pow_sub_one_eq_mod]
    exact Nat.mod_lt _ (by decide)⟩
  have mask : UInt256.ofNat byte.val = input &&& UInt256.ofNat 255 := u256_ofNat_toNat _
  simpa only [mask] using all byte

theorem sign_bit (input : UInt256)
    (h : (signedByte (input &&& UInt256.ofNat 255)).sltBool (UInt256.ofNat 0) = true) :
    truncate 8 (signedByte (input &&& UInt256.ofNat 255)) &&& UInt256.ofNat 128 = UInt256.ofNat 128 := by
  revert h
  apply signedByte_cases (P := fun v =>
    v.sltBool (UInt256.ofNat 0) = true →
    truncate 8 v &&& UInt256.ofNat 128 = UInt256.ofNat 128)
  decide +kernel

def signedSetWord (low : UInt256) :=
  if low.toNat < 128 then low else low ||| ~~~(UInt256.ofNat 255)

theorem signed_set_word (input : UInt256) :
    let value := signedByte (input &&& UInt256.ofNat 255)
    value = signedSetWord (truncate 8 value) := by
  apply signedByte_cases (P := fun v => v = signedSetWord (truncate 8 v))
  decide +kernel

end Packing
