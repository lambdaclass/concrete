import ConcreteSpec.Spec.Work

/-!
# Loops whose total their own code never holds

A loop of the charged front end is written as one step (`WorkLoop.run`): from a state, the step does its
work in `WorkM` and gives either the loop's result or the next state, smaller under a measure. `run`
holds the running total, adds the charge of each step to it, makes the next call itself (a tail call, so the native stack stays constant) and charges the total when a step
gives the result. No code outside this module receives the total, so no step can drop it, shrink it or
leave it out of the result: what a step does in `WorkM` is in the loop's charge.

`WorkLoop.Total` is for a loop that cannot be a `run`: `ElaborationWork.decodeSumTailWork`, one of the
decoder's mutually recursive functions, whose recursion Lean checks on the tree and which therefore makes
its own call. Its total is a `Total`, which code can start at zero, add to, charge, and hand on through
`Total.thread`; nothing else in this module reads it. Lean does not stop other code from reading its
field, which the proofs need; the front end's audit (`scripts/checks/compiler/ssa_metering.lean`) treats a
`Total` as a charge, so code that reads it, takes it apart, holds it as data or leaves it unused on some
path is reported.
-/

namespace Concrete
open ConcreteSpec

namespace WorkLoop
variable {σ α β : Type}

/-- What one step of a loop gives: the loop's result, or the next state, smaller under `measure`. -/
abbrev Next (measure : σ → Nat) (s : σ) (β : Type) : Type := β ⊕ {t : σ // measure t < measure s}

@[specialize] private def go (measure : σ → Nat) (step : (s : σ) → WorkM (Next measure s β))
    (spent : Nat) (s : σ) : WorkM β :=
  let now := step s
  match now.result with
  | .inl result => (WorkM.charge (spent + now.cost)).bind fun _ => pure result
  | .inr next => go measure step (spent + now.cost) next.1
termination_by measure s
decreasing_by exact next.2

/-- Run `step` from `s` until it gives a result. The charge is the sum of the steps' charges. -/
@[inline] def run (measure : σ → Nat) (step : (s : σ) → WorkM (Next measure s β)) (s : σ) : WorkM β :=
  go measure step 0 s

private theorem go_spent (measure : σ → Nat) (step : (s : σ) → WorkM (Next measure s β)) (spent : Nat)
    (s : σ) :
    (go measure step spent s).result = (go measure step 0 s).result ∧
      (go measure step spent s).cost = spent + (go measure step 0 s).cost := by
  rw [go, go]
  split
  · exact ⟨rfl, by simp only [WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]; omega⟩
  · rename_i next _
    have smaller := next.2
    have later := go_spent measure step (step s).cost next.1
    have whole := go_spent measure step (spent + (step s).cost) next.1
    rw [Nat.zero_add]
    exact ⟨whole.1.trans later.1.symm, by omega⟩
termination_by measure s
decreasing_by all_goals assumption

theorem run_stop {measure : σ → Nat} {step : (s : σ) → WorkM (Next measure s β)} {s : σ} {result : β}
    (stops : (step s).result = .inl result) :
    (run measure step s).result = result ∧ (run measure step s).cost = (step s).cost := by
  unfold run
  rw [go]
  split
  · rename_i result' same
    rw [stops] at same
    cases same
    exact ⟨rfl, by simp only [WorkM.bind, WorkM.charge, Pure.pure, WorkM.pure]; omega⟩
  · rename_i next same
    rw [stops] at same
    cases same

theorem run_next {measure : σ → Nat} {step : (s : σ) → WorkM (Next measure s β)} {s : σ}
    {next : {t : σ // measure t < measure s}} (goes : (step s).result = .inr next) :
    (run measure step s).result = (run measure step next.1).result ∧
      (run measure step s).cost = (step s).cost + (run measure step next.1).cost := by
  unfold run
  rw [go]
  split
  · rename_i result same
    rw [goes] at same
    cases same
  · rename_i next' same
    rw [goes] at same
    cases same
    have later := go_spent measure step (step s).cost next.1
    rw [Nat.zero_add]
    exact ⟨later.1, by omega⟩

/-- One step of `run`, for proofs that follow the loop through a step whose outcome is a case analysis. -/
theorem run_step (measure : σ → Nat) (step : (s : σ) → WorkM (Next measure s β)) (s : σ) :
    (run measure step s).result = (match (step s).result with
      | .inl result => result
      | .inr next => (run measure step next.1).result) ∧
    (run measure step s).cost = (step s).cost + (match (step s).result with
      | .inl _ => 0
      | .inr next => (run measure step next.1).cost) := by
  cases stops : (step s).result with
  | inl result => exact ⟨(run_stop stops).1, (run_stop stops).2⟩
  | inr next => exact run_next stops

private theorem work_ext {a b : WorkM β} (same : a.result = b.result) (cost : a.cost = b.cost) : a = b := by
  cases a; cases b; cases same; cases cost; rfl

/-- `run` is the loop that binds each step and goes on from the state it gives: the same result and the same
charge as that recursion through `bind`, which proofs can unfold one step at a time. -/
theorem run_eq (measure : σ → Nat) (step : (s : σ) → WorkM (Next measure s β)) (s : σ) :
    run measure step s = step s >>= Sum.elim pure fun next => run measure step next.1 := by
  obtain ⟨same, cost⟩ := run_step measure step s
  apply work_ext
  · rw [same]
    simp only [Bind.bind, WorkM.bind]
    cases (step s).result <;> rfl
  · rw [cost]
    simp only [Bind.bind, WorkM.bind]
    cases (step s).result <;> rfl

/-- The total of a loop that makes its own call. Code starts it at `zero`, adds to it, charges it and
hands it on (`thread`); `units` is for the proofs. -/
structure Total where
  private mk ::
  units : Nat

namespace Total

def zero : Total := ⟨0⟩

@[inline] def add (total : Total) (work : Nat) : Total := ⟨total.units + work⟩

@[inline] def charge (total : Total) : WorkM Unit := WorkM.charge total.units

/-- Run `first`, then call `next` with its result and the total with its charge added. The call of `next`
is the last thing done, so a loop that hands its total on runs in constant stack. -/
@[inline] def thread (total : Total) (first : WorkM α) (next : α → Total → WorkM β) : WorkM β :=
  next first.result (total.add first.cost)

@[simp] theorem zero_units : zero.units = 0 := rfl
@[simp] theorem add_units (total : Total) (work : Nat) : (total.add work).units = total.units + work := rfl
@[simp] theorem charge_cost (total : Total) : total.charge.cost = total.units := rfl

theorem thread_eq (total : Total) (first : WorkM α) (next : α → Total → WorkM β) :
    total.thread first next = next first.result (total.add first.cost) := rfl

end Total
end WorkLoop
end Concrete
