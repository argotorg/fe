import TestModel
import Reasoning.EVMWord

open Ethereum Fe Fe.EVM FeTests Reasoning.Theory

namespace Proofs

private def base : Range_Known_4_Known_6 := ⟨(), ()⟩
private def driver (n : UInt256) : Skip_Identity_Range_Known_4_Known_6 := ⟨n, ⟨⟩⟩

theorem start_zero : Skip_start_Identity_Range_Known_4_Known_6 (driver (UInt256.ofNat 0)) base =
    pure (UInt256.ofNat 4) := by
  simp only [Skip_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  rfl

theorem start_one : Skip_start_Identity_Range_Known_4_Known_6 (driver (UInt256.ofNat 1)) base =
    pure (UInt256.ofNat 5) := by
  simp only [Skip_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  change Skip_start_Identity_Range_Known_4_Known_6.loop
      (driver (UInt256.ofNat 1)) base (UInt256.ofNat 5) (UInt256.ofNat 1)
      ⟨⟩ ⟨⟩ ⟨⟩ = pure (UInt256.ofNat 5)
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  rfl

theorem start_large (n : UInt256) (large : 2 ≤ n.toNat) :
    Skip_start_Identity_Range_Known_4_Known_6 (driver n) base =
      pure (UInt256.ofNat 6) := by
  simp only [Skip_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  change Skip_start_Identity_Range_Known_4_Known_6.loop
      ⟨n, ⟨⟩⟩ ⟨(), ()⟩ (UInt256.ofNat 4) (UInt256.ofNat 0) ⟨⟩ ⟨⟩ ⟨⟩ =
      pure (UInt256.ofNat 6)
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  have h0 : decide ((UInt256.ofNat 0).toNat < n.toNat) = true := by
    have z : (UInt256.ofNat 0).toNat = 0 := by decide
    simp [z, show 0 < n.toNat by omega]
  rw [h0]
  change Skip_start_Identity_Range_Known_4_Known_6.loop
      ⟨n, ⟨⟩⟩ ⟨(), ()⟩ (UInt256.ofNat 5) (UInt256.ofNat 1) ⟨⟩ ⟨⟩ ⟨⟩ = pure (UInt256.ofNat 6)
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  have h1 : decide ((UInt256.ofNat 1).toNat < n.toNat) = true := by
    have o : (UInt256.ofNat 1).toNat = 1 := by decide
    simp [o, show 1 < n.toNat by omega]
  rw [h1]
  change Skip_start_Identity_Range_Known_4_Known_6.loop
      ⟨n, ⟨⟩⟩ ⟨(), ()⟩ (UInt256.ofNat 6) (UInt256.ofNat 2) ⟨⟩ ⟨⟩ ⟨⟩ = pure (UInt256.ofNat 6)
  rw [Skip_start_Identity_Range_Known_4_Known_6.loop.eq_1]
  split <;> rfl

theorem check_zero : check_skip (UInt256.ofNat 0) = pure () := by
  simp only [check_skip, skip_Range_Known_4_Known_6,
    skip_Identity_Range_Known_4_Known_6, pure_bind]
  change (do
      let start ← Skip_start_Identity_Range_Known_4_Known_6 (driver (UInt256.ofNat 0)) base
      check_skip.loop (UInt256.ofNat 0) (UInt256.ofNat 0) (UInt256.ofNat 0)
        base (driver (UInt256.ofNat 0)) start) = pure ()
  rw [start_zero]
  simp only [pure_bind]
  rw [check_skip.loop.eq_1]
  change check_skip.loop (UInt256.ofNat 0) (UInt256.ofNat 1) (UInt256.ofNat 4)
      base (driver (UInt256.ofNat 0)) (UInt256.ofNat 5) = pure ()
  rw [check_skip.loop.eq_1]
  change check_skip.loop (UInt256.ofNat 0) (UInt256.ofNat 2) (UInt256.ofNat 9)
      base (driver (UInt256.ofNat 0)) (UInt256.ofNat 6) = pure ()
  rw [check_skip.loop.eq_1]
  rfl

theorem check_one : check_skip (UInt256.ofNat 1) = pure () := by
  simp only [check_skip, skip_Range_Known_4_Known_6,
    skip_Identity_Range_Known_4_Known_6, pure_bind]
  change (do
      let start ← Skip_start_Identity_Range_Known_4_Known_6 (driver (UInt256.ofNat 1)) base
      check_skip.loop (UInt256.ofNat 1) (UInt256.ofNat 0) (UInt256.ofNat 0)
        base (driver (UInt256.ofNat 1)) start) = pure ()
  rw [start_one]
  simp only [pure_bind]
  rw [check_skip.loop.eq_1]
  change check_skip.loop (UInt256.ofNat 1) (UInt256.ofNat 1) (UInt256.ofNat 5)
      base (driver (UInt256.ofNat 1)) (UInt256.ofNat 6) = pure ()
  rw [check_skip.loop.eq_1]
  rfl

theorem check_large (n : UInt256) (large : 2 ≤ n.toNat) : check_skip n = pure () := by
  simp only [check_skip, skip_Range_Known_4_Known_6,
    skip_Identity_Range_Known_4_Known_6, pure_bind]
  change (do
      let start ← Skip_start_Identity_Range_Known_4_Known_6 (driver n) base
      check_skip.loop n (UInt256.ofNat 0) (UInt256.ofNat 0) base (driver n) start) = pure ()
  rw [start_large n large]
  simp only [pure_bind]
  rw [check_skip.loop.eq_1]
  have hzero : n ≠ UInt256.ofNat 0 := by
    intro eq
    have h := congrArg UInt256.toNat eq
    change n.toNat = 0 at h
    omega
  have hone : n ≠ UInt256.ofNat 1 := by
    intro eq
    have h := congrArg UInt256.toNat eq
    change n.toNat = 1 at h
    omega
  simp [Skip_has_Identity_Range_Known_4_Known_6,
    Identity_has_Range_Known_4_Known_6, Range_has_4_6, range_has, hzero, hone]
  rfl

theorem check_all (n : UInt256) : check_skip n = pure () := by
  by_cases hzero : n.toNat = 0
  · have eq : n = UInt256.ofNat 0 := u256_inj hzero
    rw [eq]
    exact check_zero
  by_cases hone : n.toNat = 1
  · have eq : n = UInt256.ofNat 1 := u256_inj hone
    rw [eq]
    exact check_one
  exact check_large n (by omega)

theorem skip_two_items_by_symbolic_offset : Goal_skip_two_items_by_symbolic_offset := by
  unfold Goal_skip_two_items_by_symbolic_offset FeTests.skip_two_items_by_symbolic_offset
  simp only [check_all]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

end Proofs

namespace Proofs

private def takeBase : Range_Known_4_Known_6 := ⟨(), ()⟩
private def takeDriver (n : UInt256) : Take_Identity_Range_Known_4_Known_6 := ⟨n, ⟨⟩⟩

theorem take_has_first (n : UInt256) (h0 : 0 < n.toNat) :
    Take_has_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 0, UInt256.ofNat 4) = pure true := by
  have zero : (UInt256.ofNat 0).toNat = 0 := by decide
  simp [Take_has_Identity_Range_Known_4_Known_6,
    Identity_has_Range_Known_4_Known_6, Range_has_4_6, range_has, zero, h0]
  rfl

theorem take_next_first (n : UInt256) (h1 : 1 < n.toNat) :
    Take_next_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 0, UInt256.ofNat 4) =
      pure (UInt256.ofNat 1, UInt256.ofNat 5) := by
  have add0 : UInt256.ofNat 0 + UInt256.ofNat 1 = UInt256.ofNat 1 := by decide
  have add4 : UInt256.ofNat 4 + UInt256.ofNat 1 = UInt256.ofNat 5 := by decide
  have one : (UInt256.ofNat 1).toNat = 1 := by decide
  simp [Take_next_Identity_Range_Known_4_Known_6,
    Identity_next_Range_Known_4_Known_6, Range_next_4_6, usize_wrapping_add,
    checkedAdd, add0, add4, one]
  have safe' : ¬ UInt256.size ≤ (UInt256.ofNat 0).toNat + 1 := by decide
  simp [safe']
  intro bad
  omega

theorem take_has_second (n : UInt256) (h1 : 1 < n.toNat) :
    Take_has_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 1, UInt256.ofNat 5) = pure true := by
  have one : (UInt256.ofNat 1).toNat = 1 := by decide
  simp [Take_has_Identity_Range_Known_4_Known_6,
    Identity_has_Range_Known_4_Known_6, Range_has_4_6, range_has, one, h1]
  rfl

theorem take_next_second (n : UInt256) (h2 : 2 < n.toNat) :
    Take_next_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 1, UInt256.ofNat 5) =
      pure (UInt256.ofNat 2, UInt256.ofNat 6) := by
  have add1 : UInt256.ofNat 1 + UInt256.ofNat 1 = UInt256.ofNat 2 := by decide
  have add5 : UInt256.ofNat 5 + UInt256.ofNat 1 = UInt256.ofNat 6 := by decide
  have safe : ¬ UInt256.size ≤ (UInt256.ofNat 1).toNat + (UInt256.ofNat 1).toNat := by decide
  simp [Take_next_Identity_Range_Known_4_Known_6,
    Identity_next_Range_Known_4_Known_6, Range_next_4_6, usize_wrapping_add,
    checkedAdd, add1, add5, safe]
  intro bad
  have two : (UInt256.ofNat 2).toNat = 2 := by decide
  omega

theorem take_has_finished (n : UInt256) :
    Take_has_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 2, UInt256.ofNat 6) = pure false := by
  unfold Take_has_Identity_Range_Known_4_Known_6
  split <;> rfl

theorem check_take_zero : check_take (UInt256.ofNat 0) = pure () := by
  simp only [check_take, take_Range_Known_4_Known_6,
    take_Identity_Range_Known_4_Known_6, Take_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  change check_take.loop (UInt256.ofNat 0) (UInt256.ofNat 0) (UInt256.ofNat 0)
      takeBase (takeDriver (UInt256.ofNat 0)) (UInt256.ofNat 0, UInt256.ofNat 4) = pure ()
  rw [check_take.loop.eq_1]
  rfl

theorem check_take_one : check_take (UInt256.ofNat 1) = pure () := by
  simp only [check_take, take_Range_Known_4_Known_6,
    take_Identity_Range_Known_4_Known_6, Take_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  change check_take.loop (UInt256.ofNat 1) (UInt256.ofNat 0) (UInt256.ofNat 0)
      takeBase (takeDriver (UInt256.ofNat 1)) (UInt256.ofNat 0, UInt256.ofNat 4) = pure ()
  rw [check_take.loop.eq_1]
  change check_take.loop (UInt256.ofNat 1) (UInt256.ofNat 1) (UInt256.ofNat 4)
      takeBase (takeDriver (UInt256.ofNat 1)) (UInt256.ofNat 1, UInt256.ofNat 4) = pure ()
  rw [check_take.loop.eq_1]
  rfl

theorem check_take_two : check_take (UInt256.ofNat 2) = pure () := by
  simp only [check_take, take_Range_Known_4_Known_6,
    take_Identity_Range_Known_4_Known_6, Take_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  change check_take.loop (UInt256.ofNat 2) (UInt256.ofNat 0) (UInt256.ofNat 0)
      takeBase (takeDriver (UInt256.ofNat 2)) (UInt256.ofNat 0, UInt256.ofNat 4) = pure ()
  rw [check_take.loop.eq_1]
  change check_take.loop (UInt256.ofNat 2) (UInt256.ofNat 1) (UInt256.ofNat 4)
      takeBase (takeDriver (UInt256.ofNat 2)) (UInt256.ofNat 1, UInt256.ofNat 5) = pure ()
  rw [check_take.loop.eq_1]
  change check_take.loop (UInt256.ofNat 2) (UInt256.ofNat 2) (UInt256.ofNat 9)
      takeBase (takeDriver (UInt256.ofNat 2)) (UInt256.ofNat 2, UInt256.ofNat 5) = pure ()
  rw [check_take.loop.eq_1]
  rfl

theorem check_take_large (n : UInt256) (large : 3 ≤ n.toNat) : check_take n = pure () := by
  simp only [check_take, take_Range_Known_4_Known_6,
    take_Identity_Range_Known_4_Known_6, Take_start_Identity_Range_Known_4_Known_6,
    Identity_start_Range_Known_4_Known_6, Range_start_4_6, pure_bind]
  rw [check_take.loop.eq_1]
  have hn0 : 0 < n.toNat := by omega
  have hn1 : 1 < n.toNat := by omega
  have hn2 : 2 < n.toNat := by omega
  rw [take_has_first n hn0]
  simp only [Take_at_ref_Identity_Range_Known_4_Known_6,
    Identity_at_ref_Range_Known_4_Known_6, Range_at_4_6,
    pure_bind]
  simp only [ite_true]
  change (do
    let v38 ← Take_next_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 0, UInt256.ofNat 4)
    check_take.loop n (UInt256.ofNat 1) (UInt256.ofNat 4)
      ⟨(), ()⟩ ⟨n, ⟨⟩⟩ v38) = pure ()
  rw [take_next_first n hn1]
  simp only [pure_bind]
  rw [check_take.loop.eq_1]
  rw [take_has_second n hn1]
  simp only [Take_at_ref_Identity_Range_Known_4_Known_6,
    Identity_at_ref_Range_Known_4_Known_6, Range_at_4_6, pure_bind, ite_true]
  change (do
    let v38 ← Take_next_Identity_Range_Known_4_Known_6 ⟨n, ⟨⟩⟩ ⟨(), ()⟩
      (UInt256.ofNat 1, UInt256.ofNat 5)
    check_take.loop n (UInt256.ofNat 2) (UInt256.ofNat 9)
      ⟨(), ()⟩ ⟨n, ⟨⟩⟩ v38) = pure ()
  rw [take_next_second n hn2]
  simp only [pure_bind]
  rw [check_take.loop.eq_1]
  rw [take_has_finished n]
  have hzero : n ≠ UInt256.ofNat 0 := by
    intro eq
    have h := congrArg UInt256.toNat eq
    change n.toNat = 0 at h
    omega
  have hone : n ≠ UInt256.ofNat 1 := by
    intro eq
    have h := congrArg UInt256.toNat eq
    change n.toNat = 1 at h
    omega
  simp [hzero, hone]
  rfl

theorem check_take_all (n : UInt256) : check_take n = pure () := by
  by_cases hzero : n.toNat = 0
  · have eq : n = UInt256.ofNat 0 := u256_inj hzero
    rw [eq]
    exact check_take_zero
  by_cases hone : n.toNat = 1
  · have eq : n = UInt256.ofNat 1 := u256_inj hone
    rw [eq]
    exact check_take_one
  by_cases htwo : n.toNat = 2
  · have eq : n = UInt256.ofNat 2 := u256_inj htwo
    rw [eq]
    exact check_take_two
  exact check_take_large n (by omega)

theorem take_two_items_by_symbolic_limit : Goal_take_two_items_by_symbolic_limit := by
  unfold Goal_take_two_items_by_symbolic_limit FeTests.take_two_items_by_symbolic_limit
  simp only [check_take_all]
  apply FeTest.valid_of_success
  exact fun _ => ⟨1, rfl⟩

end Proofs
