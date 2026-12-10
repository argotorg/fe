import FullProduct

namespace Proofs
open Fe Fe.EVM Ethereum FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat
private abbrev B := UInt256.size

private theorem draw_word (k : UInt256 → FeM Unit) (h : ∀ v, k v = pure ()) :
    FeTest.Valid (do let x ← any_u256; let _ ← k x; pure ()) := by
  simp only [h]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

private theorem word_eq {x y : UInt256} : x = y ↔ x.toNat = y.toNat :=
  ⟨congrArg UInt256.toNat, u256_inj⟩

private theorem rem_nat (a b : UInt256) (h : b ≠ W 0) : (a % b).toNat = a.toNat % b.toNat := by
  change (if b.val == 0 then (⟨0⟩ : UInt256) else ⟨a.val % b.val⟩).toNat = _
  split
  · rename_i z
    exact False.elim (h (congrArg UInt256.mk (beq_iff_eq.mp z)))
  · rfl

private theorem assert_equal {x y : UInt256} (h : x = y) :
    FeTests.«assert» (decide (x = y)) = pure () := by rw [decide_eq_true h]; rfl

private theorem check_product (x : UInt256) : check_max_product x = pure () := by
  by_cases zero : x = W 0
  · subst x; rfl
  let m := 2^256 - 1
  have xn : 0 < x.toNat := by
    apply Nat.pos_of_ne_zero
    exact fun h => zero (u256_inj h)
  have xb : x.toNat < 2^256 := x.val.isLt
  have mx : (W m).toNat = m := rfl
  have hi : x.toNat * m / 2^256 = x.toNat - 1 := by dsimp [m]; omega
  have lo : x.toNat * m % 2^256 = 2^256 - x.toNat := by dsimp [m]; omega
  have sub : checkedSub x (W 1) = pure (UInt256.sub x (W 1)) :=
    ite_eq_right (by change ¬x.toNat < 1; omega)
  have high : W (x.toNat - 1) = UInt256.sub x (W 1) := by
    apply u256_inj
    rw [ulit_toNat' _ (by change x.toNat - 1 < 2^256; omega), usub_toNat (by exact xn)]
    rfl
  have low : W (2^256 - x.toNat) = W 0 - x := by
    apply u256_inj
    change (W (2^256 - x.toNat)).toNat = (UInt256.sub (W 0) x).toNat
    rw [ulit_toNat' _ (by change 2^256 - x.toNat < 2^256; omega), usub_toNat_underflow (a := W 0) (b := x) xn]
    rfl
  simp only [check_max_product, show u256_max = pure (W m) by rfl, pure_bind,
    FullProduct.exact_limbs, mx, hi, lo, zero, decide_false, Bool.false_eq_true, ite_false,
    sub, u256_wrapping_sub, assert_equal high, assert_equal low]

theorem full_product_max_word : Goal_full_product_max_word := draw_word _ check_product

private theorem check_location (root index : UInt256) : check_uint24_location root index = pure () := by
  let q := index / W 10
  let r := index % W 10
  have cancel : (root + q) - root = q := by
    apply congrArg UInt256.mk
    change root.val + q.val - root.val = q.val
    abel
  have rn : r.toNat = index.toNat % 10 := rem_nat _ _ (by decide)
  have safe : checkedMul r (W 24) = pure (r * W 24) := by
    apply ite_eq_right
    change ¬ B ≤ r.toNat * 24
    rw [rn]
    dsimp [B, UInt256.size]
    omega
  change (do let _ ← FeTests.«assert» (decide ((root + q) - root = q))
             let v ← checkedMul r (W 24)
             let _ ← FeTests.«assert» (decide (r * W 24 = v))
             pure () : FeM Unit) = _
  rw [assert_equal cancel]
  simp only [pure_bind, safe]
  rfl

theorem uint24_array_location : Goal_uint24_array_location := by
  unfold Goal_uint24_array_location FeTests.uint24_array_location
  simp only [check_location]
  apply FeTest.valid_of_success
  exact fun _ => ⟨2, rfl⟩

private theorem take_ok (v : Option_u256) : check_take v = pure () := by
  cases v with
  | None => rfl
  | Some x =>
    change (do let _ ← FeTests.«assert» (decide (x = x)); pure () : FeM Unit) = _
    rw [assert_equal (x := x) rfl]
    rfl

theorem take_moves_the_option_payload_once : Goal_take_moves_the_option_payload_once := by
  unfold Goal_take_moves_the_option_payload_once FeTests.take_moves_the_option_payload_once
  simp only [take_ok]
  apply FeTest.valid_of_success
  intro inputs
  let flag := decide ((inputs 0 &&& W 1) ≠ W 0)
  let choose (b : Bool) : FeTest.Run Option_u256 := if b then do
      let x ← any_u256
      return .Some x
    else pure .None
  change ∃ n, (((do let _ ← choose flag; pure ()) : FeTest.Run Unit) inputs 1).run = pure (.ok ((), n))
  cases flag <;> exact ⟨_, rfl⟩

private theorem word_division (x : UInt256) (n : Nat) (hn : n < B) (nz : W n ≠ ⟨0⟩) :
    checkedDiv x (W n) = pure (W (x.toNat / n)) := by
  unfold checkedDiv
  rw [ite_eq_right nz]
  congr 1
  apply u256_inj
  change (UInt256.div x (W n)).toNat = _
  rw [udiv_toNat, ulit_toNat' _ hn]
  exact (ulit_toNat' _ (lt_of_le_of_lt (Nat.div_le_self x.toNat n) x.val.isLt)).symm

private theorem word_remainder (x : UInt256) (n : Nat) (hn : n < B) (nz : W n ≠ ⟨0⟩) :
    checkedRem x (W n) = pure (W (x.toNat % n)) := by
  have pos : 0 < n := Nat.pos_of_ne_zero (fun hz => nz (by rw [hz]; rfl))
  unfold checkedRem
  rw [ite_eq_right nz]
  congr 1
  apply u256_inj
  rw [rem_nat _ _ nz, ulit_toNat' _ hn, ulit_toNat' _ (lt_trans (Nat.mod_lt _ pos) hn)]

private theorem word_sum (a b : Nat) (h : a + b < B) :
    checkedAdd (W a) (W b) = pure (W (a+b)) := by
  have ha : a < B := by omega
  have hb : b < B := by omega
  unfold checkedAdd
  rw [ulit_toNat' _ ha, ulit_toNat' _ hb, ite_eq_right (Nat.not_le_of_gt h)]
  congr 1
  apply u256_inj
  rw [uadd_toNat, ulit_toNat' _ ha, ulit_toNat' _ hb, Nat.mod_eq_of_lt h, ulit_toNat' _ h]

private theorem zero_iff (n : Nat) (hn : n < B) : W n = W 0 ↔ n = 0 := by
  rw [word_eq, ulit_toNat' _ hn]
  rfl

private theorem check_count (v : UInt256) : check_word_count v = pure () := by
  by_cases hv : v = W 0
  · subst v; rfl
  let n := v.toNat
  have pos : 0 < n := Nat.pos_of_ne_zero (fun h => hv (u256_inj h))
  have bound : n < 2^256 := v.val.isLt
  have sub : checkedSub v (W 1) = pure (UInt256.sub v (W 1)) :=
    ite_eq_right (by change ¬n < 1; omega)
  have sn : (UInt256.sub v (W 1)).toNat = n - 1 := usub_toNat pos
  have rounded : ceil_words v = pure (W ((n-1)/32+1)) := by
    simp only [ceil_words, hv, decide_false, Bool.false_eq_true, ite_false, sub,
      pure_bind, word_division _ 32 (by decide) (by decide), sn]
    exact word_sum _ _ (by change (n-1)/32+1 < 2^256; omega)
  simp only [check_word_count, rounded, word_division _ 32 (by decide) (by decide),
    word_remainder _ 32 (by decide) (by decide), pure_bind]
  change (do let t ← checkedAdd (W (n/32)) (Bool.toUInt256 (decide (W (n%32) ≠ W 0)))
             let _ ← FeTests.«assert» (decide (W ((n-1)/32+1) = t))
             pure () : FeM Unit) = _
  have hr : W (n%32) = W 0 ↔ n%32 = 0 := zero_iff _ (lt_trans (Nat.mod_lt _ (by decide)) (by decide))
  by_cases remzero : n % 32 = 0
  · rw [decide_eq_false (not_not_intro (hr.mpr remzero))]
    change (do let t ← checkedAdd (W (n/32)) (W 0); let _ ← FeTests.«assert» (decide (_ = t)); pure () : FeM Unit) = _
    rw [word_sum _ _ (by change n/32+0 < 2^256; omega)]
    change (do let _ ← FeTests.«assert» (decide (W ((n-1)/32+1) = W (n/32+0))); pure () : FeM Unit) = _
    rw [assert_equal (congrArg W (by omega : (n-1)/32+1 = n/32+0))]
    rfl
  · have hne : W (n%32) ≠ W 0 := fun e => remzero (hr.mp e)
    rw [decide_eq_true hne]
    change (do let t ← checkedAdd (W (n/32)) (W 1); let _ ← FeTests.«assert» (decide (_ = t)); pure () : FeM Unit) = _
    rw [word_sum _ _ (by change n/32+1 < 2^256; omega)]
    change (do let _ ← FeTests.«assert» (decide (W ((n-1)/32+1) = W (n/32+1))); pure () : FeM Unit) = _
    rw [assert_equal (congrArg W (by omega : (n-1)/32+1 = n/32+1))]
    rfl

theorem word_count_rounds_up : Goal_word_count_rounds_up := draw_word _ check_count

private abbrev scale : Nat := 10^77

private theorem check_ceiling (v : UInt256) : check_fixed_ceiling v = pure () := by
  by_cases hv : v = W 0
  · subst v; rfl
  let n := v.toNat
  have bound : n < 2^256 := v.val.isLt
  have pos : 0 < n := Nat.pos_of_ne_zero (fun h => hv (u256_inj h))
  have unit : IntTy.pow (.u 256) (W 10) (W 77) = pure (W scale) := rfl
  have sc : UFixed_SCALE_77 = pure (W scale) := rfl
  have remiff : W (n % scale) = W 0 ↔ n % scale = 0 :=
    zero_iff _ (lt_trans (Nat.mod_lt _ (by decide)) (by decide))
  simp only [check_fixed_ceiling, unit, UFixed_from_raw_77, UFixed_ceil_int_77, sc,
    pure_bind, word_division _ scale (by decide) (by decide),
    word_remainder _ scale (by decide) (by decide), hv, decide_false, Bool.false_eq_true, ite_false, bind_pure]
  change (do let z ← (if decide (W (n % scale) = W 0) then pure (W (n/scale)) else
                    checkedAdd (W (n/scale)) (W 1))
             if decide (n ≤ scale) then do
               let _ ← FeTests.«assert» (decide (z = W 1)); pure ()
             else do
               let _ ← FeTests.«assert» (decide (z = W 2)); pure () : FeM Unit) = _
  by_cases exactUnit : n = scale
  · rw [exactUnit]
    rfl
  have nonzero : n % scale ≠ 0 := by dsimp [scale] at *; omega
  rw [decide_eq_false (fun eq => nonzero (remiff.mp eq))]
  simp only [Bool.false_eq_true, ite_false, word_sum _ _ (by change n/scale+1 < 2^256; dsimp [scale] at *; omega), pure_bind]
  by_cases below : n ≤ scale
  · rw [decide_eq_true below]
    have quotient : n/scale + 1 = 1 := by dsimp [scale] at *; omega
    rw [quotient]
    rfl
  · rw [decide_eq_false below]
    have quotient : n/scale + 1 = 2 := by dsimp [scale] at *; omega
    rw [quotient]
    rfl

theorem fixed_ceiling_at_largest_scale : Goal_fixed_ceiling_at_largest_scale := draw_word _ check_ceiling

/-- A divisor at or below the high limb yields a quotient outside a word, or is zero. -/
theorem checked_div_overflow (a b d : UInt256) (too_small : d.toNat ≤ a.toNat * b.toNat / 2^256) :
    checked_mul_div a b d = pure .None := by
  have prod := Nat.mul_le_mul (Nat.le_pred_of_lt a.val.isLt) (Nat.le_pred_of_lt b.val.isLt)
  have bound : a.toNat * b.toNat / 2^256 < B :=
    Nat.div_lt_of_lt_mul (lt_of_le_of_lt prod (by decide))
  simp only [checked_mul_div, FullProduct.exact_limbs, pure_bind,
    ulit_toNat' _ bound, too_small, decide_true, ite_true]

private theorem check_overflow (x d : UInt256) : check_quotient_overflow x d = pure () := by
  by_cases small : d.toNat < x.toNat
  · let maxWord := W (2^256-1)
    have bound : x.toNat < 2^256 := x.val.isLt
    have limit : d.toNat ≤ maxWord.toNat * x.toNat / 2^256 := by
      change d.toNat ≤ (2^256-1) * x.toNat / 2^256
      omega
    have floor := checked_div_overflow maxWord x d limit
    have ceil : checked_mul_div_ceil maxWord x d = pure .None := by
      unfold checked_mul_div_ceil
      rw [floor]
      rfl
    simp only [check_quotient_overflow, small, decide_true, ite_true,
      show u256_max = pure maxWord by rfl, pure_bind, floor, ceil]
    rfl
  · simp only [check_quotient_overflow, small, decide_false, Bool.false_eq_true, ite_false]

theorem wide_quotient_overflow : Goal_wide_quotient_overflow := by
  unfold Goal_wide_quotient_overflow FeTests.wide_quotient_overflow
  simp only [check_overflow]
  apply FeTest.valid_of_success
  exact fun _ => ⟨2, rfl⟩

theorem frame_observes_implementor_layout : Goal_frame_observes_implementor_layout := by
  have good (x : UInt256) : frame_property x = pure true := by
    change (pure (decide (x.toNat < 65) == decide (x.toNat ≤ 64)) : FeM Bool) = pure true
    by_cases h : x.toNat ≤ 64
    · simp [h, show x.toNat < 65 by omega]
    · simp [h, show ¬ x.toNat < 65 by omega]
  unfold Goal_frame_observes_implementor_layout FeTests.frame_observes_implementor_layout
  simp only [good]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

theorem stride_observes_element_layout : Goal_stride_observes_element_layout := by
  have good (x : UInt256) : stride_property x = pure true := by
    have eq : x * UInt256.ofNat 2 = x + x := by
      apply congrArg UInt256.mk
      apply Fin.ext
      change (x.toNat * 2) % UInt256.size = (x.toNat + x.toNat) % UInt256.size
      rw [Nat.mul_two]
    change (pure (decide (x * UInt256.ofNat 2 = x + x)) : FeM Bool) = pure true
    rw [decide_eq_true eq]
  unfold Goal_stride_observes_element_layout FeTests.stride_observes_element_layout
  simp only [good]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

set_option maxRecDepth 16384 in
theorem wide_ceiling_overflows_after_fitting_floor : Goal_wide_ceiling_overflows_after_fitting_floor := by
  apply FeTest.valid_of_success
  exact fun _ => ⟨0, rfl⟩

set_option maxRecDepth 8192 in
theorem final_virtual_text_byte_is_zero_padded : Goal_final_virtual_text_byte_is_zero_padded := by
  have good (b : UInt256) :
      text_word_at_Repeated ⟨b⟩ (W (2^256-2)) = pure (b <<< W 248) := by
    change text_word_at_Repeated.loop ⟨b⟩ (W (2^256-2)) (W 1) (W 0) (W 0) = _
    rw [text_word_at_Repeated.loop.eq_1]
    change text_word_at_Repeated.loop ⟨b⟩ (W (2^256-2)) (W 1) ((W 0 <<< W 8) ||| b) (W 1) = _
    rw [text_word_at_Repeated.loop.eq_1]
    change (pure (((W 0 ||| b) <<< W 248)) : FeM UInt256) = _
    have zeroOr : W 0 ||| b = b := by
      apply u256_inj
      exact (u256_lor_toNat_exact (W 0) b).trans (Nat.zero_or _)
    rw [zeroOr]
  apply FeTest.valid_of_success
  intro inputs
  refine ⟨1, ?_⟩
  let b := truncate 8 (inputs 0 &&& W 255)
  let finish : FeTest.Run Unit := do
    let word ← text_word_at_Repeated ⟨b⟩ (W (2^256-2))
    let _ ← FeTests.«assert» (decide (word = (b <<< W 248)))
    return ()
  change (finish inputs 1).run = _
  have lift_pure (v : UInt256) : (liftM (pure v : FeM UInt256) : FeTest.Run UInt256) = pure v := rfl
  simp only [finish, good, lift_pure, pure_bind]
  rfl

end Proofs
