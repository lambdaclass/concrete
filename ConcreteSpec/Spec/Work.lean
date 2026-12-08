/-! Work accumulated along the executable path, including a refusal. -/

namespace ConcreteSpec

structure WorkM (α : Type) where
  private mk ::
  result : α
  cost : Nat

namespace WorkM

variable {α β : Type}

protected def pure (a : α) : WorkM α := ⟨a, 0⟩

protected def bind (first : WorkM α) (next : α → WorkM β) : WorkM β :=
  let tail := next first.result
  ⟨tail.result, first.cost + tail.cost⟩

instance : Monad WorkM where
  pure := WorkM.pure
  bind := WorkM.bind

def charge (work : Nat) : WorkM Unit := ⟨(), work⟩

/-- Project the result at a registered execution boundary. -/
def finish (measured : WorkM α) : α := measured.result

/-- Carry a producer's result equation through a dependent bind. -/
def attach (measured : WorkM α) : WorkM {a : α // measured.result = a} :=
  ⟨⟨measured.result, rfl⟩, measured.cost⟩

def account (measured : α × Nat) : WorkM α := ⟨measured.1, measured.2⟩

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

end WorkM
end ConcreteSpec

#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.account.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.attach.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.charge.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.WorkM.pure.eq_1
