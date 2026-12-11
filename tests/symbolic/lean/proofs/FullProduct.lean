import TestModel
import Reasoning.EVMWord

namespace FullProduct
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory
private abbrev base : Nat := 2^256
private abbrev mask : Nat := 2^256 - 1
private abbrev W := UInt256.ofNat

/-- The emitted Fe implementation returns the two limbs of the natural-number product. -/
theorem exact_limbs (a b : UInt256) :
    full_mul a b = pure (W (a.toNat * b.toNat / base), W (a.toNat * b.toNat % base)) := by
  let p := a.toNat * b.toNat
  let hi := p / base
  let lo := p % base
  let low := a * b
  let mm := UInt256.mulMod a b (W mask)
  have ha : a.toNat ≤ mask := Nat.le_pred_of_lt a.val.isLt
  have hb : b.toNat ≤ mask := Nat.le_pred_of_lt b.val.isLt
  have hp : p ≤ mask * mask := Nat.mul_le_mul ha hb
  have hhi : hi < mask := Nat.div_lt_of_lt_mul (lt_of_le_of_lt hp (by decide))
  have hlo : lo < base := Nat.mod_lt _ (by decide)
  have decomp : lo + base * hi = p := Nat.mod_add_div _ _
  have fold : p % mask = (hi + lo) % mask := by
    have split : p = hi + lo + mask * hi := by
      rw [← decomp]
      have e : base = mask + 1 := by decide
      rw [e, Nat.add_mul, Nat.one_mul]
      omega
    rw [split, Nat.add_mul_mod_self_left]
  have lowNat : low.toNat = lo := rfl
  have mmNat : mm.toNat = (hi + lo) % mask := by
    change (p % mask) % base = _
    rw [Nat.mod_eq_of_lt (lt_trans (Nat.mod_lt _ (by decide : 0 < mask)) (by decide : mask < base)), fold]
  change pure (((mm - low) - Bool.toUInt256 (decide (mm.toNat < low.toNat))), low) =
    (pure (W hi, W lo) : FeM _)
  congr 2
  · apply u256_inj
    rw [ulit_toNat' _ (lt_trans hhi (by decide : mask < UInt256.size))]
    by_cases carry : hi + lo < mask
    · have folded : mm.toNat = hi + lo := mmNat.trans (Nat.mod_eq_of_lt carry)
      have cmp : ¬mm.toNat < low.toNat := by rw [folded, lowNat]; exact Nat.not_lt.mpr (Nat.le_add_left _ _)
      rw [decide_eq_false cmp]
      change (UInt256.sub (UInt256.sub mm low) (W 0)).toNat = _
      rw [usub_toNat (by exact Nat.zero_le _), usub_toNat (Nat.le_of_not_gt cmp)]
      change mm.toNat - low.toNat - 0 = hi
      rw [folded, lowNat, Nat.add_sub_cancel, Nat.sub_zero]
    · have width : base = mask + 1 := by decide
      have below : hi + lo - mask < mask := by omega
      have folded : mm.toNat = hi + lo - mask := mmNat.trans
        ((Nat.mod_eq_sub_mod (by omega : mask ≤ hi + lo)).trans (Nat.mod_eq_of_lt below))
      have cmp : mm.toNat < low.toNat := by rw [folded, lowNat]; omega
      rw [decide_eq_true cmp]
      have wrap := usub_toNat_underflow cmp
      change (UInt256.sub mm low).toNat = base + mm.toNat - low.toNat at wrap
      rw [folded, lowNat] at wrap
      change (UInt256.sub (UInt256.sub mm low) (W 1)).toNat = _
      rw [usub_toNat (by change 1 ≤ _; omega), wrap]
      change base + (hi + lo - mask) - lo - 1 = hi
      omega
  · exact u256_inj (lowNat.trans (ulit_toNat' _ hlo).symm)

end FullProduct
