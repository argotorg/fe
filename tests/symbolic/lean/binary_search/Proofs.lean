import TestModel
import Reasoning.EVMWord

namespace Proofs
open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

private abbrev W := UInt256.ofNat

/-- Insertion position for a needle strictly above zero and at most two. -/
private def boundary (s : Runs) : UInt256 :=
  if s.cut.toNat < s.length.toNat then s.cut else s.length

private theorem boundary_nat (s : Runs) :
    (boundary s).toNat = min s.cut.toNat s.length.toNat := by
  unfold boundary
  split <;> omega

private theorem index_ok (s : Runs) (i : UInt256) (h : i.toNat < s.length.toNat) :
    Runs_index s i = pure (if i.toNat < s.cut.toNat then W 0 else W 2) := by
  by_cases c : i.toNat < s.cut.toNat <;> simp [Runs_index, FeTests.«assert», h, c]

/-- Binary search keeps the insertion position in [low, high]. The interval
    shrinks on either branch, including when its width is one. -/
private theorem loop_returns_boundary (s : Runs) (needle low high : UInt256)
    (pos : 0 < needle.toNat) (leTwo : needle.toNat ≤ 2)
    (left : low.toNat ≤ (boundary s).toNat) (right : (boundary s).toNat ≤ high.toNat)
    (valid : high.toNat ≤ s.length.toNat) :
    lower_bound_Runs.loop s needle low high = pure (boundary s) := by
  rw [lower_bound_Runs.loop.eq_1]
  by_cases more : low.toNat < high.toNat
  · rw [decide_eq_true more]
    let delta := UInt256.sub high low
    let half := delta / W 2
    let mid := low + half
    have dn : delta.toNat = high.toNat - low.toNat := usub_toNat (by omega)
    have hn : half.toNat = (high.toNat - low.toNat) / 2 := by
      change (UInt256.div delta (W 2)).toNat = _
      rw [udiv_toNat, dn]
      rfl
    have hb : high.toNat < UInt256.size := high.val.isLt
    have addFits : low.toNat + half.toNat < UInt256.size := by omega
    have mn : mid.toNat = low.toNat + half.toNat := by
      change (low + half).toNat = _
      rw [uadd_toNat, Nat.mod_eq_of_lt addFits]
    have inside : mid.toNat < high.toNat := by omega
    have validIndex : mid.toNat < s.length.toNat := by omega
    have sub_ok : checkedSub high low = pure delta := ite_eq_right (by omega)
    have div_ok : checkedDiv delta (W 2) = pure half := ite_eq_right (by decide)
    have add_ok : checkedAdd low half = pure mid := ite_eq_right (by omega)
    simp only [ite_true, sub_ok, div_ok, add_ok, pure_bind, index_ok s mid validIndex]
    have bn := boundary_nat s
    by_cases before : mid.toNat < s.cut.toNat
    · have lt : usize_lt (W 0) needle = pure true := by
        change pure (decide (0 < needle.toNat)) = _; rw [decide_eq_true pos]
      let next := mid + W 1
      have fits : mid.toNat + (W 1).toNat < UInt256.size := by
        change mid.toNat + 1 < UInt256.size; omega
      have next_ok : checkedAdd mid (W 1) = pure next := ite_eq_right (by omega)
      have nn : next.toNat = mid.toNat + 1 := by
        change (mid + W 1).toNat = _
        rw [uadd_toNat, Nat.mod_eq_of_lt fits]
        rfl
      simp only [ite_eq_left before, lt, pure_bind, ite_true, next_ok]
      have shrinks : high.toNat - next.toNat < high.toNat - low.toNat := by omega
      exact loop_returns_boundary s needle next high pos leTwo (by omega) right valid
    · have ge : usize_lt (W 2) needle = pure false := by
        change pure (decide (2 < needle.toNat)) = _; rw [decide_eq_false (by omega)]
      simp only [ite_eq_right before, ge, pure_bind, Bool.false_eq_true, ite_false]
      have shrinks : mid.toNat - low.toNat < high.toNat - low.toNat := by omega
      exact loop_returns_boundary s needle low mid pos leTwo left (by omega) (by omega)
  · rw [decide_eq_false more]
    have eq : low = boundary s := u256_inj (by omega)
    simp [eq]
termination_by high.toNat - low.toNat
decreasing_by all_goals assumption

private theorem insertion (s : Runs) (needle : UInt256)
    (pos : 0 < needle.toNat) (leTwo : needle.toNat ≤ 2) :
    lower_bound_Runs s needle = pure (boundary s) := by
  apply loop_returns_boundary s needle (W 0) s.length pos leTwo (Nat.zero_le _) _ (Nat.le_refl _)
  rw [boundary_nat]
  exact Nat.min_le_right _ _

private theorem lookup (s : Runs) (needle : UInt256)
    (pos : 0 < needle.toNat) (leTwo : needle.toNat ≤ 2) :
    binary_search_Runs s needle = pure
      (if s.cut.toNat < s.length.toNat ∧ W 2 = needle then .Some s.cut else .None) := by
  simp only [binary_search_Runs, insertion s needle pos leTwo, Runs_len, pure_bind]
  by_cases inside : s.cut.toNat < s.length.toNat
  · simp [boundary, inside, index_ok s s.cut inside, usize_eq]
    split <;> rfl
  · simp [boundary, inside]

private theorem check_gap_ok (length cut : UInt256) : check_insertion length cut = pure () := by
  simp only [check_insertion, insertion _ (W 1) (by decide) (by decide), pure_bind]
  by_cases inside : cut.toNat < length.toNat <;> simp [boundary, inside, FeTests.«assert»]

private theorem check_search_ok (length cut : UInt256) : check_search length cut = pure () := by
  simp only [check_search, lookup _ (W 1) (by decide) (by decide),
    lookup _ (W 2) (by decide) (by decide), pure_bind]
  by_cases inside : cut.toNat < length.toNat <;>
    simp [inside, show W 2 ≠ W 1 by decide, Option_eq_usize, Option_is_none_usize,
      Option_is_some_usize, Option_usize.Some_0, usize_eq, FeTests.«assert»]

theorem lower_bound_finds_the_gap : Goal_lower_bound_finds_the_gap := by
  unfold Goal_lower_bound_finds_the_gap FeTests.lower_bound_finds_the_gap
  simp only [check_gap_ok]
  apply FeTest.valid_of_success
  exact fun _ => ⟨2, rfl⟩

theorem binary_search_finds_first_duplicate_and_rejects_gap :
    Goal_binary_search_finds_first_duplicate_and_rejects_gap := by
  unfold Goal_binary_search_finds_first_duplicate_and_rejects_gap
    FeTests.binary_search_finds_first_duplicate_and_rejects_gap
  simp only [check_search_ok]
  apply FeTest.valid_of_success
  exact fun _ => ⟨2, rfl⟩

end Proofs
