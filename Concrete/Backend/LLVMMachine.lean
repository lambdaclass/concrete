import Concrete.Backend.EmitLLVM

/-!
# A machine that runs the emitted component

`Halts items w`: running the items of an emitted component ends and returns the word `w`. It is a
proof device. The items determine it by definition, and `LLVMDetermines.lean` proves that a safe
BIR's execution is the machine's run of the items emitted for it, so two such BIRs with the same
items have the same behaviors. It is not a semantics of LLVM: it covers the items the registered
emitter writes, has no undefined behavior, poison or memory, and nothing states or assumes that
LLVM agrees with it. The printer contract (`Concrete.Premises.P_registered_print`) does not mention
it: that premise bounds what the opaque `llvmBehaviors` may give the bytes of a safe BIR.
-/

namespace Concrete.Backend.LLVMMachine

open Concrete.Backend.LLVM
open ConcreteSpec.Core (IntTy toBits ofBits wrapping checked)

deriving instance DecidableEq for Local

/-- The bit pattern each local holds. An overflow pair is one number: the wrapped sum, plus the flag
above it. -/
abbrev Env : Type := Local → Nat

def Env.set (env : Env) (dst : Local) (bits : Nat) : Env := fun name => if name = dst then bits else env name

def value (env : Env) : Argument → Nat
  | .local name => env name
  | .global _ => 0
  | .immediate v => v.value

def width : TypeCode → Nat
  | .integer w => w.bits
  | .flag => 1
  | _ => 0

def arithmetic (modulus : Nat) : Arithmetic → Nat → Nat → Nat
  | .add, a, b => (a + b) % modulus
  | .sub, a, b => (a + (modulus - b)) % modulus
  | .mul, a, b => (a * b) % modulus

/-- The pair an overflow-checked addition returns. -/
def overflowAdd (t : IntTy) (a b : Nat) : Nat :=
  toBits t (wrapping t .add (ofBits t a) (ofBits t b)) +
    2 ^ t.bits * (if checked t .add (ofBits t a) (ofBits t b) = .error .overflow then 1 else 0)

/-- The local an instruction defines, and its value. -/
def compute (env : Env) : Instruction → Option (Local × Nat)
  | .bin dst op ty lhs rhs => some (dst, arithmetic (2 ^ width ty) op (value env lhs) (value env rhs))
  | .convert dst _ source target => some (dst, value env source.2 % 2 ^ width target)
  | .call (some dst) _ (.overflow .add t) [a, b] => some (dst, overflowAdd t (value env a.2) (value env b.2))
  | .extract dst (.overflowPair w) pair 0 => some (dst, env pair % 2 ^ w.bits)
  | .extract dst (.overflowPair w) pair 1 => some (dst, env pair / 2 ^ w.bits)
  | .compare dst .eq _ lhs rhs => some (dst, if value env lhs = value env rhs then 1 else 0)
  | _ => none

/-- The items after a label. -/
def after (target : Label) : List Item → Option (List Item)
  | [] => none
  | .label name :: rest => if name = target then some rest else after target rest
  | _ :: rest => after target rest

/-- The values the phi instructions at the start of `items` take on entry from `pred`, all read in
the environment before the entry, and the items after them. -/
def phis (pred : Label) (env : Env) : List Item → List (Local × Nat) × List Item
  | .instruction (.phi dst _ arms) :: rest =>
    let later := phis pred env rest
    ((dst, ((arms.find? (·.2 = pred)).map fun arm => value env arm.1).getD 0) :: later.1, later.2)
  | items => ([], items)

def Env.assign (env : Env) (values : List (Local × Nat)) : Env := fun name =>
  ((values.find? (·.1 = name)).map Prod.snd).getD (env name)

structure State where
  block : Label
  rest : List Item
  env : Env

def enter (code : List Item) (s : State) (target : Label) : Option State :=
  (after target code).map fun body =>
    let entry := phis s.block s.env body
    ⟨target, entry.2, s.env.assign entry.1⟩

/-- One step: the next state, or the returned word. -/
def step (code : List Item) (s : State) : Option (State ⊕ Nat) :=
  match s.rest with
  | .label name :: rest => some (.inl ⟨name, rest, s.env⟩)
  | .instruction inst :: rest =>
    (compute s.env inst).map fun d => .inl ⟨s.block, rest, s.env.set d.1 d.2⟩
  | .terminator (.branch target) :: _ => (enter code s target).map .inl
  | .terminator (.cond flag yes no) :: _ => (enter code s (if s.env flag = 0 then no else yes)).map .inl
  | .terminator (.ret arg) :: _ => some (.inr (value s.env arg.2))
  | _ => none

/-- The word returned within `fuel` steps. -/
def run (code : List Item) : Nat → State → Option Nat
  | 0, _ => none
  | fuel + 1, s =>
    match step code s with
    | some (.inl next) => run code fuel next
    | some (.inr word) => some word
    | none => none

/-- The items of the first function definition and what follows it. -/
def body : List Item → List Item
  | [] => []
  | .define .. :: rest => rest
  | _ :: rest => body rest

def start (code : List Item) : State := ⟨.entry, code, fun _ => 0⟩

/-- Running the component `items` returns `word`. -/
def Halts (items : List Item) (word : Nat) : Prop := ∃ fuel, run (body items) fuel (start (body items)) = some word

/-! ## Runs -/

/-- `count` steps lead from `s` to `next`. -/
def Moves (code : List Item) (count : Nat) (s next : State) : Prop :=
  ∀ fuel, run code (fuel + count) s = run code fuel next

theorem Moves.refl {code : List Item} {s : State} : Moves code 0 s s := fun _ => rfl

theorem Moves.one {code : List Item} {s next : State} (h : step code s = some (.inl next)) : Moves code 1 s next :=
  fun fuel => by simp only [run, h]

theorem Moves.trans {code : List Item} {m n : Nat} {a b c : State} (first : Moves code m a b) (second : Moves code n b c) :
    Moves code (n + m) a c := fun fuel => by rw [← Nat.add_assoc, first, second]

theorem run_succ {code : List Item} {word : Nat} :
    ∀ {fuel : Nat} {s : State}, run code fuel s = some word → run code (fuel + 1) s = some word
  | fuel + 1, s, h => by
    rw [run] at h ⊢
    cases taken : step code s with
    | none => simp [taken] at h
    | some next =>
      cases next with
      | inr => simpa [taken] using h
      | inl next =>
        simp only [taken] at h ⊢
        exact run_succ h

theorem run_mono {code : List Item} {word fuel : Nat} {s : State} (h : run code fuel s = some word) :
    ∀ more, run code (fuel + more) s = some word
  | 0 => h
  | more + 1 => run_succ (run_mono h more)

theorem run_unique {code : List Item} {m n w w' : Nat} {s : State} (h : run code m s = some w)
    (h' : run code n s = some w') : w = w' := by
  have a := run_mono h n
  rw [Nat.add_comm, run_mono h' m] at a
  exact (Option.some.inj a).symm

theorem Halts.unique {items : List Item} {w w' : Nat} (h : Halts items w) (h' : Halts items w') : w = w' := by
  obtain ⟨_, h⟩ := h
  obtain ⟨_, h'⟩ := h'
  exact run_unique h h'

/-- Two steps from a state that halts leave a shorter run. -/
theorem Moves.shorter {code : List Item} {count fuel word : Nat} {s next : State} (moves : Moves code count s next)
    (positive : 0 < count) (h : run code fuel s = some word) : ∃ less, less < fuel ∧ run code less next = some word := by
  rcases Nat.lt_or_ge count fuel with below | above
  · refine ⟨fuel - count, by omega, ?_⟩
    rw [← moves, Nat.sub_add_cancel (by omega)]
    exact h
  · have := run_mono h (count - fuel)
    rw [Nat.add_sub_cancel' above, ← Nat.zero_add count, moves 0] at this
    cases this

/-! ## Labels and phis in a list of items -/

/-- Neither a label nor a phi: an item of a block's body. -/
def Plain : Item → Prop
  | .label _ | .instruction (.phi ..) => False
  | _ => True

def Unlabeled : Item → Prop
  | .label _ => False
  | _ => True

theorem Plain.unlabeled : ∀ {item : Item}, Plain item → Unlabeled item
  | .label _, h => h
  | .declare .., _ | .define .., _ | .constant .., _ | .instruction _, _ | .terminator _, _
  | .endFunction, _ | .blank, _ => trivial

theorem after_unlabeled {target : Label} : ∀ {front items : List Item}, (∀ i ∈ front, Unlabeled i) →
    after target (front ++ items) = after target items
  | [], _, _ => rfl
  | item :: front, items, h => by
    have rest := after_unlabeled (target := target) (items := items) fun i m => h i (List.mem_cons_of_mem item m)
    cases item with
    | label => exact (h _ List.mem_cons_self).elim
    | _ => exact rest

/-- `rows` are labeled blocks, numbered from `first`. -/
def Rows (first : Nat) (rows : List (List Item)) : Prop :=
  ∀ i row, rows[i]? = some row → ∃ body, row = .label (.block (first + i)) :: body ∧ ∀ item ∈ body, Unlabeled item

theorem Rows.tail {first : Nat} {row : List Item} {rows : List (List Item)} (h : Rows first (row :: rows)) :
    Rows (first + 1) rows := fun i found at' => by
  obtain ⟨body, shape, plain⟩ := h (i + 1) found at'
  exact ⟨body, by rw [shape]; simp [Nat.add_comm, Nat.add_left_comm], plain⟩

theorem after_rows : ∀ {rows : List (List Item)} {first i : Nat} {body items : List Item} {name : Label},
    Rows first rows → rows[i]? = some (.label name :: body) →
    ∃ tail, after (.block (first + i)) (rows.flatten ++ items) = some (body ++ tail)
  | row :: rows, first, 0, body, items, name, shaped, found => by
    obtain ⟨_, shape, _⟩ := shaped 0 _ rfl
    cases Option.some.inj found
    cases shape
    exact ⟨rows.flatten ++ items, by simp [after]⟩
  | row :: rows, first, i + 1, body, items, name, shaped, found => by
    obtain ⟨front, shape, plain⟩ := shaped 0 _ rfl
    obtain ⟨tail, reached⟩ := after_rows (items := items) shaped.tail (show rows[i]? = _ from found)
    refine ⟨tail, ?_⟩
    rw [shape, List.flatten_cons, List.append_assoc, List.cons_append, after,
      ite_eq_right (by simp), after_unlabeled plain, ← reached]
    congr 2
    omega

theorem after_past_rows : ∀ {rows : List (List Item)} {first : Nat} {items : List Item} {name : Label},
    Rows first rows → (∀ i, i < rows.length → name ≠ .block (first + i)) →
    after name (rows.flatten ++ items) = after name items
  | [], _, _, _, _, _ => rfl
  | row :: rows, first, items, name, shaped, other => by
    obtain ⟨front, shape, plain⟩ := shaped 0 _ rfl
    rw [shape, List.flatten_cons, List.append_assoc, List.cons_append, after,
      ite_eq_right (fun same => other 0 (by simp) same.symm), after_unlabeled plain]
    refine after_past_rows shaped.tail fun i below same => other (i + 1) (by simpa using below) ?_
    rw [same]
    congr 1
    omega

theorem phis_plain {pred : Label} {env : Env} {item : Item} {items : List Item} (h : Plain item) :
    phis pred env (item :: items) = ([], item :: items) := by
  cases item with
  | instruction inst => cases inst <;> first | rfl | exact h.elim
  | _ => rfl

end Concrete.Backend.LLVMMachine

-- Equation lemmas `Concrete.Backend.LLVMDetermines` uses, realized here, their owner.
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.compute.eq_6
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.compute._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.compute._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.phis._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.Env.set.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.arithmetic.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.arithmetic.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.arithmetic.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.phis._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.phis.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.phis.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.phis.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.step.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.value.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.value.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.value.eq_3
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.width._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.width.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.width.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Backend.LLVMMachine.width.eq_3
