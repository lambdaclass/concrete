/-! Work accumulated along the executable path, including a refusal. -/

namespace ConcreteSpec

structure WorkM (α : Type) where
  private mk ::
  result : α
  cost : Nat

namespace WorkM

variable {α β : Type}

@[inline] protected def pure (a : α) : WorkM α := ⟨a, 0⟩

@[inline] protected def bind (first : WorkM α) (next : α → WorkM β) : WorkM β :=
  let tail := next first.result
  ⟨tail.result, first.cost + tail.cost⟩

instance : Monad WorkM where
  pure := WorkM.pure
  bind := WorkM.bind

@[inline] def charge (work : Nat) : WorkM Unit := ⟨(), work⟩

/-- Project the result at a registered execution boundary. -/
def finish (measured : WorkM α) : α := measured.result

/-- Carry a producer's result equation through a dependent bind. -/
@[inline] def attach (measured : WorkM α) : WorkM {a : α // measured.result = a} :=
  ⟨⟨measured.result, rfl⟩, measured.cost⟩

def account (measured : α × Nat) : WorkM α := ⟨measured.1, measured.2⟩

/-- Run `first`, then call `next` with its result and the total so far. The call of `next` is the last
thing done, so a loop that hands its total on runs in constant stack; with `bind`, the total is added
after the rest of the loop returns. The loop charges the total where it ends. -/
@[inline] def thread (spent : Nat) (first : WorkM α) (next : α → Nat → WorkM β) : WorkM β :=
  next first.result (spent + first.cost)

private def reverseInto : List α → List α → Nat → WorkM (List α)
  | [], acc, spent => ⟨acc, spent⟩
  | row :: rest, acc, spent => reverseInto rest (row :: acc) (spent + 1)

def reverse (rows : List α) : WorkM (List α) := reverseInto rows [] 0

private theorem reverseInto_result (rows acc : List α) (spent : Nat) :
    (reverseInto rows acc spent).result = rows.reverse ++ acc := by
  induction rows generalizing acc spent with
  | nil => rfl
  | cons head tail ih => simp [reverseInto, ih, List.reverse_cons, List.append_assoc]

@[simp] theorem reverse_result (rows : List α) : (reverse rows).result = rows.reverse := by
  simp [reverse, reverseInto_result]

private theorem reverseInto_cost (rows acc : List α) (spent : Nat) :
    (reverseInto rows acc spent).cost = spent + rows.length := by
  induction rows generalizing acc spent with
  | nil => rfl
  | cons _ rest ih => simp only [reverseInto, ih, List.length_cons]; omega

@[simp] theorem reverse_cost (rows : List α) : (reverse rows).cost = rows.length := by
  simp [reverse, reverseInto_cost]

theorem except_bind {ε : Type} (a : ExceptT ε WorkM α) (f : α → ExceptT ε WorkM β) :
    (ExceptT.run (ExceptT.bind a f)).result =
      (a.run.result >>= fun x => (f x).run.result) := by
  simp only [ExceptT.bind, ExceptT.run, Bind.bind]
  simp only [ExceptT.mk, WorkM.bind, ExceptT.bindCont, Except.bind]
  cases a.result <;> rfl

theorem except_pure {ε : Type} (a : α) :
    (ExceptT.run (ExceptT.pure a : ExceptT ε WorkM α)).result = .ok a := rfl

theorem except_lift {ε : Type} (a : WorkM α) :
    (ExceptT.run (liftM a : ExceptT ε WorkM α)).result = .ok a.result := rfl

theorem except_throw {ε : Type} (e : ε) :
    (ExceptT.run (throw e : ExceptT ε WorkM α)).result = .error e := rfl

theorem account_result (value : α × Nat) : (account value).result = value.1 := rfl

@[simp] theorem charge_cost (n : Nat) : (charge n).cost = n := rfl

theorem thread_eq (spent : Nat) (first : WorkM α) (next : α → Nat → WorkM β) :
    thread spent first next = next first.result (spent + first.cost) := rfl

@[simp] theorem account_cost (value : α × Nat) : (account value).cost = value.2 := rfl

@[simp] theorem except_pure_cost {ε : Type} (a : α) :
    (ExceptT.run (ExceptT.pure a : ExceptT ε WorkM α)).cost = 0 := rfl

@[simp] theorem except_throw_cost {ε : Type} (e : ε) :
    (ExceptT.run (throw e : ExceptT ε WorkM α)).cost = 0 := rfl

theorem except_lift_cost {ε : Type} (a : WorkM α) :
    (ExceptT.run (liftM a : ExceptT ε WorkM α)).cost = a.cost + 0 := rfl

theorem except_bind_cost {ε : Type} (a : ExceptT ε WorkM α) (f : α → ExceptT ε WorkM β) :
    (ExceptT.run (ExceptT.bind a f)).cost =
      a.run.cost + (match a.run.result with
        | .ok x => (f x).run.cost
        | .error _ => 0) := by
  simp only [ExceptT.bind, ExceptT.run, Bind.bind, ExceptT.mk, WorkM.bind, ExceptT.bindCont]
  cases a.result <;> rfl

variable {σ : Type}

private def loopFrom (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) : Nat → σ → List α → WorkM β
  | spent, state, [] => (charge spent).bind fun _ => done state
  | spent, state, row :: rest =>
    let checked := step state row rest
    let spent := spent + checked.cost
    match checked.result with
    | .inl result => (charge spent).bind fun _ => pure result
    | .inr next => loopFrom step done spent next rest

/-- Run the metered step of a list traversal with constant stack space.
A left result terminates before visiting the remaining rows. -/
def loop (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) (state : σ) (rows : List α) : WorkM β :=
  loopFrom step done 0 state rows

private theorem loopFrom_add_cost (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) (spent prior : Nat) (state : σ) (rows : List α) :
    loopFrom step done (prior + spent) state rows =
      (charge prior).bind fun _ => loopFrom step done spent state rows := by
  induction rows generalizing spent state with
  | nil =>
    simp only [loopFrom, WorkM.bind, charge, Nat.add_assoc]
  | cons row rest ih =>
    simp only [loopFrom]
    cases h : (step state row rest).result with
    | inl result =>
      simp only [WorkM.bind, charge, Pure.pure, WorkM.pure, Nat.add_assoc]
    | inr next =>
      rw [Nat.add_assoc]
      exact ih _ _

@[simp] theorem loop_nil (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) (state : σ) :
    loop step done state [] = done state := by
  simp [loop, loopFrom, WorkM.bind, charge]

theorem loop_cons (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) (state : σ) (row : α) (rest : List α) :
    loop step done state (row :: rest) =
      (step state row rest).bind fun
        | .inl result => pure result
        | .inr next => loop step done next rest := by
  simp only [loop, loopFrom, Nat.zero_add, WorkM.bind]
  cases h : (step state row rest).result with
  | inl result => rfl
  | inr next => simpa [WorkM.bind, charge] using
      loopFrom_add_cost step done 0 (step state row rest).cost next rest


theorem loop_resultCost (step : σ → α → List α → WorkM (Sum β σ))
    (done : σ → WorkM β) (size : β → Nat)
    (terminal : ∀ state, size (done state).result ≤ (done state).cost)
    (stop : ∀ state row rest value, (step state row rest).result = .inl value →
      size value ≤ (step state row rest).cost) (state : σ) (rows : List α) :
    size (loop step done state rows).result ≤ (loop step done state rows).cost := by
  induction rows generalizing state with
  | nil => simpa only [loop_nil] using terminal state
  | cons row rest ih =>
    simp only [loop_cons, WorkM.bind]
    cases caseStep : (step state row rest).result with
    | inl value =>
      simp only [Pure.pure, WorkM.pure, Nat.add_zero]
      exact stop state row rest value caseStep
    | inr next =>
      exact Nat.le_trans (ih next) (Nat.le_add_left _ _)

end WorkM
end ConcreteSpec

#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.account.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.attach.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.charge.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.pure.eq_1
