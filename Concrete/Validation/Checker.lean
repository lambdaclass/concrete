namespace Concrete.Validation

/-- A terminal checker verdict. Rule and site are chosen by the calling pass. -/
inductive Verdict (Rule Site α : Type) where
  | ok (value : α)
  | reject (rule : Rule) (site : Site)
  | outOfBudget
  deriving DecidableEq

/-- A pure checking computation. Put each unit of validation work inside a suspended
`step`; `pure` and `reject` finish the computation without spending another step. -/
inductive Checker (Rule Site α : Type) where
  | pure (value : α)
  | reject (rule : Rule) (site : Site)
  | step (next : Unit → Checker Rule Site α)

namespace Checker

variable {Rule Site α β : Type}

/-- Sequence two checks, retaining the first terminal failure. -/
protected def bind (check : Checker Rule Site α) (next : α → Checker Rule Site β) :
    Checker Rule Site β :=
  match check with
  | .pure value => next value
  | .reject rule site => .reject rule site
  | .step resume => .step fun () => (resume ()).bind next

instance : Monad (Checker Rule Site) where
  pure := .pure
  bind := Checker.bind

private def runRemaining (check : Checker Rule Site α) (fuel : Nat) :
    Verdict Rule Site α × Nat :=
  match check with
  | .pure value => (.ok value, fuel)
  | .reject rule site => (.reject rule site, fuel)
  | .step next =>
    match fuel with
    | 0 => (.outOfBudget, 0)
    | fuel + 1 => runRemaining (next ()) fuel
termination_by structural check

/-- Return the verdict and the number of steps actually performed. A computation that finishes
on the last permitted step still yields its terminal verdict. -/
def run (check : Checker Rule Site α) (budget : Nat) : Verdict Rule Site α × Nat :=
  let result := runRemaining check budget
  (result.1, budget - result.2)

/-- Success can be stated independently of the reported step count. -/
def Accepts (check : Checker Rule Site α) (budget : Nat) (value : α) : Prop :=
  (check.run budget).1 = .ok value

private theorem runRemaining_bind (check : Checker Rule Site α) (next : α → Checker Rule Site β)
    (fuel : Nat) :
    (check.bind next).runRemaining fuel =
      match check.runRemaining fuel with
      | (.ok value, remaining) => (next value).runRemaining remaining
      | (.reject rule site, remaining) => (.reject rule site, remaining)
      | (.outOfBudget, remaining) => (.outOfBudget, remaining) := by
  induction check generalizing fuel with
  | pure value => simp [Checker.bind, runRemaining]
  | reject rule site => simp [Checker.bind, runRemaining]
  | step resume ih =>
    cases fuel with
    | zero => simp [Checker.bind, runRemaining]
    | succ fuel => simpa only [Checker.bind, runRemaining] using ih () fuel

private theorem runRemaining_le (check : Checker Rule Site α) (fuel : Nat) :
    (check.runRemaining fuel).2 ≤ fuel := by
  induction check generalizing fuel with
  | pure value => simp [runRemaining]
  | reject rule site => simp [runRemaining]
  | step resume ih =>
    cases fuel with
    | zero => simp [runRemaining]
    | succ fuel =>
      rw [runRemaining]
      exact Nat.le_trans (ih () fuel) (Nat.le_succ fuel)

/-- A successful sequence has a successful first check and continuation at the remaining budget. -/
theorem accepts_bind {check : Checker Rule Site α} {next : α → Checker Rule Site β}
    {budget : Nat} {result : β} (ok : (check.bind next).Accepts budget result) :
    ∃ value used, check.run budget = (.ok value, used) ∧
      (next value).Accepts (budget - used) result := by
  simp only [Accepts, run, runRemaining_bind] at ok
  cases h : check.runRemaining budget with
  | mk verdict remaining =>
    rw [h] at ok
    cases verdict with
    | ok value =>
      have bounded : remaining ≤ budget := by simpa [h] using check.runRemaining_le budget
      have left : budget - (budget - remaining) = remaining := by omega
      refine ⟨value, budget - remaining, by simp [run, h], ?_⟩
      rw [left]
      exact ok
    | reject rule site => cases ok
    | outOfBudget => cases ok

private theorem runRemaining_add (check : Checker Rule Site α) (budget extra : Nat)
    (finished : (check.runRemaining budget).1 ≠ .outOfBudget) :
    check.runRemaining (budget + extra) =
      ((check.runRemaining budget).1, (check.runRemaining budget).2 + extra) := by
  induction check generalizing budget with
  | pure value => simp [runRemaining]
  | reject rule site => simp [runRemaining]
  | step next ih =>
    cases budget with
    | zero => simp [runRemaining] at finished
    | succ budget =>
      simpa only [Nat.succ_add, runRemaining] using ih () budget (by simpa [runRemaining] using finished)

/-- A completed check has the same verdict and exact step count at any larger budget.
The count is computed entirely from the pure computation and the supplied budget. -/
theorem run_add_of_finished (check : Checker Rule Site α) (budget extra : Nat)
    (finished : (check.run budget).1 ≠ .outOfBudget) :
    check.run (budget + extra) = check.run budget := by
  unfold run at finished ⊢
  rw [runRemaining_add check budget extra finished]
  simp only
  congr 1
  omega

/-- Identical budgets and inputs have identical verdicts and step counts. -/
theorem steps_deterministic (check : Checker Rule Site α) (budget first second : Nat)
    (hFirst : (check.run budget).2 = first) (hSecond : (check.run budget).2 = second) :
    first = second :=
  hFirst.symm.trans hSecond

@[simp] theorem accepts_pure {budget : Nat} {value expected : α} :
    (pure value : Checker Rule Site α).Accepts budget expected ↔ value = expected := by
  simp [Accepts, run, runRemaining]

@[simp] theorem accepts_reject {rule : Rule} {site : Site} {budget : Nat} {value : α} :
    ¬ (reject rule site : Checker Rule Site α).Accepts budget value := by
  simp [Accepts, run, runRemaining]

@[simp] theorem accepts_step_zero {next : Unit → Checker Rule Site α} {value : α} :
    ¬ (step next).Accepts 0 value := by
  simp [Accepts, run, runRemaining]

@[simp] theorem accepts_step_succ {next : Unit → Checker Rule Site α} {budget : Nat} {value : α} :
    (step next).Accepts (budget + 1) value ↔ (next ()).Accepts budget value := by
  simp [Accepts, run, runRemaining]

private theorem remaining_eq_zero_of_outOfBudget (check : Checker Rule Site α) (budget : Nat)
    (stopped : (check.runRemaining budget).1 = .outOfBudget) :
    (check.runRemaining budget).2 = 0 := by
  induction check generalizing budget with
  | pure value => simp [runRemaining] at stopped
  | reject rule site => simp [runRemaining] at stopped
  | step next ih =>
    cases budget with
    | zero => simp [runRemaining]
    | succ budget =>
      simpa only [runRemaining] using ih () budget (by simpa only [runRemaining] using stopped)

/-- The reported count never exceeds the supplied budget. -/
theorem spent_le_budget (check : Checker Rule Site α) (budget : Nat) :
    (check.run budget).2 ≤ budget :=
  Nat.sub_le _ _

/-- An exhausted check spent exactly the configured number of steps. -/
theorem spent_of_outOfBudget {check : Checker Rule Site α} {budget : Nat}
    (stopped : (check.run budget).1 = .outOfBudget) : (check.run budget).2 = budget := by
  simp only [run] at stopped ⊢
  rw [remaining_eq_zero_of_outOfBudget check budget stopped, Nat.sub_zero]

/-- Spend one step before evaluating a Boolean rule. -/
def guard (rule : Rule) (site : Site) (test : Unit → Bool) : Checker Rule Site Unit :=
  .step fun () => if test () then .pure () else .reject rule site

theorem guard_sound {rule : Rule} {site : Site} {test : Unit → Bool} {budget : Nat}
    (ok : (guard rule site test).Accepts budget ()) : test () = true := by
  cases budget with
  | zero => simp [Accepts, run, guard, runRemaining] at ok
  | succ budget =>
    cases h : test () <;> simp_all [Accepts, run, guard, runRemaining]

end Checker
end Concrete.Validation
