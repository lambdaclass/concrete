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

/-- Return the verdict and the attempted step count. Exhaustion counts the first step beyond
the budget without evaluating it. A check that finishes within budget reports its exact cost. -/
def run (check : Checker Rule Site α) (budget : Nat) : Verdict Rule Site α × Nat :=
  let result := runRemaining check budget
  (result.1, match result.1 with
    | .outOfBudget => budget + 1
    | _ => budget - result.2)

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

/-- Sequence two runs with the remaining budget, adding the attempted step counts.
A refusal or exhaustion in the first run propagates its count unchanged. -/
theorem run_bind (check : Checker Rule Site α) (next : α → Checker Rule Site β)
    (budget : Nat) :
    (check.bind next).run budget =
      match check.run budget with
      | (.ok value, used) =>
        let result := (next value).run (budget - used)
        (result.1, used + result.2)
      | (.reject rule site, used) => (.reject rule site, used)
      | (.outOfBudget, used) => (.outOfBudget, used) := by
  simp only [run, runRemaining_bind]
  cases h : check.runRemaining budget with
  | mk verdict remaining =>
    have bounded : remaining ≤ budget := by simpa [h] using check.runRemaining_le budget
    cases verdict with
    | ok value =>
      have left : budget - (budget - remaining) = remaining := by omega
      simp only [left]
      cases hNext : (next value).runRemaining remaining with
      | mk verdict rest =>
        have restBounded : rest ≤ remaining := by
          simpa [hNext] using (next value).runRemaining_le remaining
        cases verdict <;> simp <;> omega
    | reject rule site => rfl
    | outOfBudget => rfl

/-- A successful sequence has a successful first check and continuation at the remaining budget. -/
theorem accepts_bind {check : Checker Rule Site α} {next : α → Checker Rule Site β}
    {budget : Nat} {result : β} (ok : (check.bind next).Accepts budget result) :
    ∃ value used, check.run budget = (.ok value, used) ∧
      (next value).Accepts (budget - used) result := by
  rw [Accepts, run_bind] at ok
  cases h : check.run budget with
  | mk verdict used =>
    rw [h] at ok
    cases verdict with
    | ok value => exact ⟨value, used, rfl, ok⟩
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
  cases h : check.runRemaining budget with
  | mk verdict remaining => cases verdict <;> simp_all <;> omega

/-- At a fixed input and budget, any two reported step counts agree. -/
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

/-- With positive budget, a step runs its continuation and adds one attempted step. -/
theorem run_step_succ (next : Unit → Checker Rule Site α) (budget : Nat) :
    (step next).run (budget + 1) =
      (((next ()).run budget).1, ((next ()).run budget).2 + 1) := by
  have bounded := (next ()).runRemaining_le budget
  simp only [run, runRemaining]
  cases h : (next ()).runRemaining budget with
  | mk verdict remaining =>
    rw [h] at bounded
    cases verdict <;> simp_all <;> omega

/-- A completed check uses at most its supplied budget. -/
theorem spent_le_budget (check : Checker Rule Site α) (budget : Nat)
    (finished : (check.run budget).1 ≠ .outOfBudget) : (check.run budget).2 ≤ budget := by
  unfold run at finished ⊢
  cases h : check.runRemaining budget with
  | mk verdict remaining => cases verdict <;> simp_all

/-- Exhaustion reports the first attempted step beyond the limit. -/
theorem spent_of_outOfBudget {check : Checker Rule Site α} {budget : Nat}
    (stopped : (check.run budget).1 = .outOfBudget) : (check.run budget).2 = budget + 1 := by
  unfold run at stopped ⊢
  cases h : check.runRemaining budget with
  | mk verdict remaining => cases verdict <;> simp_all

/-- Increasing the budget never decreases the attempted step count. -/
theorem spent_mono (check : Checker Rule Site α) {small large : Nat} (le : small ≤ large) :
    (check.run small).2 ≤ (check.run large).2 := by
  induction check generalizing small large with
  | pure value => simp [run, runRemaining]
  | reject rule site => simp [run, runRemaining]
  | step next ih =>
    cases large with
    | zero =>
      have : small = 0 := by omega
      subst small
      exact Nat.le_refl _
    | succ large =>
      rw [run_step_succ]
      cases small with
      | zero =>
        change 1 ≤ ((next ()).run large).2 + 1
        omega
      | succ small =>
        rw [run_step_succ]
        exact Nat.succ_le_succ (ih () (small := small) (large := large) (by omega))

/-- Replaying a completed run at its exact cost gives the same result. -/
theorem run_at_spent (check : Checker Rule Site α) (budget : Nat)
    (finished : (check.run budget).1 ≠ .outOfBudget) :
    check.run (check.run budget).2 = check.run budget := by
  induction check generalizing budget with
  | pure value => simp [run, runRemaining]
  | reject rule site => simp [run, runRemaining]
  | step next ih =>
    cases budget with
    | zero => simp [run, runRemaining] at finished
    | succ budget =>
      rw [run_step_succ] at finished ⊢
      rw [run_step_succ, ih () budget finished]

/-- The verdict a check reaches when its budget does not run out. -/
def outcome : Checker Rule Site α → Verdict Rule Site α
  | .pure value => .ok value
  | .reject rule site => .reject rule site
  | .step next => outcome (next ())
termination_by structural check => check

/-- The steps a check takes before it finishes: its exact cost under any sufficient budget
(`run_of_cost_le`). -/
def cost : Checker Rule Site α → Nat
  | .pure _ | .reject .. => 0
  | .step next => cost (next ()) + 1
termination_by structural check => check

theorem outcome_ne_outOfBudget (check : Checker Rule Site α) : check.outcome ≠ .outOfBudget := by
  induction check with
  | pure value => simp [outcome]
  | reject rule site => simp [outcome]
  | step next ih => simpa [outcome] using ih ()

private theorem runRemaining_of_cost_le (check : Checker Rule Site α) (fuel : Nat)
    (enough : check.cost ≤ fuel) : check.runRemaining fuel = (check.outcome, fuel - check.cost) := by
  induction check generalizing fuel with
  | pure value => simp [runRemaining, outcome, cost]
  | reject rule site => simp [runRemaining, outcome, cost]
  | step next ih =>
    cases fuel with
    | zero => simp [cost] at enough
    | succ fuel =>
      simp only [cost] at enough
      simp only [runRemaining, outcome, cost]
      rw [ih () fuel (by omega)]
      congr 1
      omega

private theorem runRemaining_of_lt_cost (check : Checker Rule Site α) (fuel : Nat)
    (short : fuel < check.cost) : (check.runRemaining fuel).1 = .outOfBudget := by
  induction check generalizing fuel with
  | pure value => simp [cost] at short
  | reject rule site => simp [cost] at short
  | step next ih =>
    cases fuel with
    | zero => simp [runRemaining]
    | succ fuel =>
      simp only [cost] at short
      simp only [runRemaining]
      exact ih () fuel (by omega)

/-- Under a budget that covers its cost, a check reaches its outcome and reports its cost. -/
theorem run_of_cost_le (check : Checker Rule Site α) {budget : Nat} (enough : check.cost ≤ budget) :
    check.run budget = (check.outcome, check.cost) := by
  unfold run
  rw [runRemaining_of_cost_le check budget enough]
  have := check.outcome_ne_outOfBudget
  cases h : check.outcome <;> simp_all <;> omega

/-- Under a budget below its cost, a check runs out. -/
theorem run_of_lt_cost (check : Checker Rule Site α) {budget : Nat} (short : budget < check.cost) :
    (check.run budget).1 = .outOfBudget := by
  unfold run
  simp [runRemaining_of_lt_cost check budget short]

theorem outcome_bind (check : Checker Rule Site α) (next : α → Checker Rule Site β) :
    (check.bind next).outcome =
      match check.outcome with
      | .ok value => (next value).outcome
      | .reject rule site => .reject rule site
      | .outOfBudget => .outOfBudget := by
  induction check with
  | pure value => simp [Checker.bind, outcome]
  | reject rule site => simp [Checker.bind, outcome]
  | step resume ih => simpa only [Checker.bind, outcome] using ih ()

theorem cost_bind (check : Checker Rule Site α) (next : α → Checker Rule Site β) :
    (check.bind next).cost =
      check.cost + match check.outcome with
      | .ok value => (next value).cost
      | _ => 0 := by
  induction check with
  | pure value => simp [Checker.bind, outcome, cost]
  | reject rule site => simp [Checker.bind, outcome, cost]
  | step resume ih =>
    simp only [Checker.bind, outcome, cost, ih ()]
    omega

/-- A bound on a sequence from bounds on its parts: the continuation's bound need only hold at
the values the first check can succeed with. -/
theorem cost_bind_le {check : Checker Rule Site α} {next : α → Checker Rule Site β} {first rest : Nat}
    (hfirst : check.cost ≤ first) (hrest : ∀ value, check.outcome = .ok value → (next value).cost ≤ rest) :
    (check.bind next).cost ≤ first + rest := by
  rw [cost_bind]
  cases h : check.outcome with
  | ok value => have := hrest value h; simp only; omega
  | reject => simp only; omega
  | outOfBudget => simp only; omega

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

namespace Concrete.Validation.Checker

/-- Spend one unit of a remaining-budget state, or refuse before executing the
next check. The caller supplies the failure carrying its rule and site. -/
def tick {Failure : Type} (failure : Failure) : StateT Nat (Except Failure) Unit :=
  fun remaining =>
    let charge : Checker Unit Unit Unit := .step fun () => .pure ()
    match charge.runRemaining remaining with
    | (.ok (), rest) => .ok ((), rest)
    | _ => .error failure

/-- `tick` as a plain counter, with no suspended step to build and run. Compiled code runs this
in place of `tick` (`tick_eq_tickCounter`); theorems keep reasoning about `tick`. -/
@[inline] def tickCounter {Failure : Type} (failure : Failure) : StateT Nat (Except Failure) Unit :=
  fun remaining =>
    match remaining with
    | 0 => .error failure
    | rest + 1 => .ok ((), rest)

@[csimp] theorem tick_eq_tickCounter : @tick = @tickCounter := by
  funext Failure failure remaining
  cases remaining <;> rfl

end Concrete.Validation.Checker
