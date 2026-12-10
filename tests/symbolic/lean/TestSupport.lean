import Fe.EVM.Storage
import Fe.EVM.Calls

namespace FeTest
open Ethereum Fe Fe.EVM

/-- The test host owns the input stream and cursor. Rejected assumptions exit the
    inner computation. EVM failures and divergence remain in the outer Fe model. -/
abbrev Run := ReaderT (Nat → UInt256) (StateT Nat (ExceptT Unit FeM))

def draw (mask : UInt256) : Run UInt256 := fun inputs cursor =>
  ExceptT.mk (pure (.ok (inputs cursor &&& mask, cursor + 1)))

def assume (condition : Bool) : Run Unit := fun _ cursor =>
  ExceptT.mk (pure (if condition then .ok ((), cursor) else .error ()))

def liftFe (m : FeM α) : Run α := fun _ cursor => ExceptT.mk do
  let result ← m
  return .ok (result, cursor)

instance : Coe (FeM α) (Run α) := ⟨liftFe⟩

/-- Every input stream must return or discard via an assumption. At least one
    stream must actually finish, for each environment and initial world. -/
def ValidAt (test : Run Unit) (env : Env) (world : World) : Prop :=
    (∀ inputs, ∃ result final, ((test inputs 0).run.exec env world) = some (.ok (result, final))) ∧
    (∃ inputs cursor final, ((test inputs 0).run.exec env world) =
      some (.ok (.ok ((), cursor), final)))

def Valid (test : Run Unit) : Prop :=
  ∀ env world, ValidAt test env world

/-- An ordinary call starts with empty memory. The environment and the remaining
    world fields are still universally quantified. -/
def ValidFreshMemory (test : Run Unit) : Prop :=
  ∀ (env : Env) (world : World), ValidAt test env { world with memory := ByteArray.empty }

theorem valid_of_results (t : Run Unit)
    (total : ∀ inputs, ∃ result, (t inputs 0).run = pure result)
    (accepts : ∃ inputs n, (t inputs 0).run = pure (.ok ((), n))) : Valid t := by
  intro env world
  constructor
  · intro inputs
    obtain ⟨result, eq⟩ := total inputs
    exact ⟨result, world, by rw [eq, Fe.M.exec_pure]⟩
  · obtain ⟨inputs, n, eq⟩ := accepts
    exact ⟨inputs, n, world, by rw [eq, Fe.M.exec_pure]⟩

theorem valid_of_success (t : Run Unit)
    (success : ∀ inputs, ∃ n, (t inputs 0).run = pure (.ok ((), n))) : Valid t := by
  apply valid_of_results
  · intro inputs
    obtain ⟨n, h⟩ := success inputs
    exact ⟨_, h⟩
  · exact ⟨fun _ => UInt256.ofNat 0, success _⟩

-- A suite that discards every stream cannot pass. Two draws can disagree.
example (world : World) : ¬ Valid (assume false) := by
  intro h
  obtain ⟨_, _, _, accepted⟩ := (h default world).2
  cases accepted

private def sameDraws : Run Unit := do
  let x ← draw (UInt256.ofNat 255)
  let y ← draw (UInt256.ofNat 255)
  if x = y then return ()
  else
    let v ← FeTest.liftFe trap
    nomatch v

example (world : World) : ¬ Valid sameDraws := by
  intro h
  obtain ⟨_, _, success⟩ := (h default world).1 (fun n => UInt256.ofNat n)
  cases success

end FeTest
