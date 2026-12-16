import Concrete.Memory.CheckedAddGuard
import Concrete.Validation.Checker

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {α β : Type}

structure CheckFailure where
  rule : RuleId
  site : Occurrence

/-- The rule a check stops with when its work budget runs out. -/
abbrev workRule : RuleId := ⟨``Validation.Checker.tick, 1⟩

/-- A rule a check may refuse under: any but the work rule, so a check that reports the work rule ran
out of budget. -/
structure CheckRule where
  name : Lean.Name
  rev : Nat
  notWork : (⟨name, rev⟩ : RuleId) ≠ workRule

/-- The rule identifier it reports. -/
def CheckRule.id (rule : CheckRule) : RuleId := ⟨rule.name, rule.rev⟩

/-- `step` needs `units` of work and then gives `out`, leaving the rest of the budget; on any smaller
budget it stops with the work rule, which `out` itself never reports. -/
def Meters (step : Nat → Except CheckFailure (α × Nat)) (units : Nat) (out : Except CheckFailure α) : Prop :=
  (∀ budget, units ≤ budget → step budget = out.map (·, budget - units)) ∧
  (∀ budget, budget < units → ∃ site, step budget = .error ⟨workRule, site⟩) ∧
  ∀ failure, out = .error failure → failure.rule ≠ workRule

/-- The SSA checker's monad: a computation from the remaining work budget. The constructor and
the state-passing field are private to this module, so the types prevent code elsewhere from
building a `CheckM` from a function (which would refund, refill or forge the budget), from
pattern matching on its constructor and from reading the field. They do not prevent reading or
forking: the generated eliminators `CheckM.casesOn`, `CheckM.rec` and `CheckM.recOn` stay
public and expose the private step, and the runner `CheckM.run` is public. The SSA metering
audit (`scripts/checks/compiler/ssa_metering.lean`) adds the rest: it reports the eliminators,
the constructor, the field and the raw projection anywhere outside this module, and accepts
`CheckM.run` only at the single pinned site of each budget wrapper. The module exposes only
`Monad`, the charges `tick` and `chargeCount`, the refusal `reject`, the runner and `measured`
(a check whose units and value a `Spends` proof pins, also returning the units it spent; it passes
on the budget the check left). There is no
`MonadStateOf`, `MonadExceptOf` (so no `tryCatch`, `orElse` or `tryFinally`), `MonadControl` or
transparent state-passing view. The private field `metered` fixes how a check depends on its budget:
it needs some number of units, stops with the work rule at every smaller budget, and from there on
gives one result whatever the budget, never a refusal under the work rule (`CheckM.needs`). In particular a check that succeeds never
returns more budget than it received (`CheckM.run_le`), so the work a run spends is the difference
of its budgets. -/
structure CheckM (α : Type) where
  private mk ::
  private step : Nat → Except CheckFailure (α × Nat)
  private metered : ∃ units out, Meters step units out

namespace CheckM

/-- Run a check from `budget`: its value and the remaining budget, or its refusal. -/
def run (check : CheckM α) (budget : Nat) : Except CheckFailure (α × Nat) :=
  check.step budget

/-- A successful run returns at most the budget it received. -/
theorem run_le {check : CheckM α} {budget : Nat} {value : α} {remaining : Nat}
    (ran : check.run budget = .ok (value, remaining)) : remaining ≤ budget := by
  obtain ⟨units, out, enough, short, -⟩ := check.metered
  change check.step budget = _ at ran
  by_cases paid : units ≤ budget
  · rw [enough budget paid] at ran
    cases out with
    | error => cases ran
    | ok => cases ran; exact Nat.sub_le _ _
  · obtain ⟨_, stopped⟩ := short budget (Nat.lt_of_not_le paid)
    rw [stopped] at ran; cases ran

/-- Every check needs a definite amount of work, and its result from there on does not depend on the
budget. -/
theorem needs (check : CheckM α) : ∃ units out, Meters check.run units out := check.metered

/-- The work a check needs and the result it then gives are unique. -/
theorem _root_.Concrete.Memory.SSARenamingCheck.Meters.unique {step : Nat → Except CheckFailure (α × Nat)}
    {units units' : Nat} {out out' : Except CheckFailure α}
    (first : Meters step units out) (second : Meters step units' out') : units = units' ∧ out = out' := by
  have least : ∀ {units units' out out'}, Meters step units out → Meters step units' out' → units ≤ units' := by
    intro units units' out out' first second
    refine Nat.le_of_not_lt fun under => ?_
    obtain ⟨site, stopped⟩ := first.2.1 _ under
    have ran := (second.1 units' (Nat.le_refl _)).symm.trans stopped
    cases out' with
    | ok => cases ran
    | error failure => cases ran; exact second.2.2 _ rfl rfl
  obtain rfl := Nat.le_antisymm (least first second) (least second first)
  have same := (first.1 units (Nat.le_refl _)).symm.trans (second.1 units (Nat.le_refl _))
  refine ⟨rfl, ?_⟩
  cases out <;> cases out' <;> cases same <;> rfl

private theorem Meters.sequence {first : Nat → Except CheckFailure (α × Nat)}
    {next : α → Nat → Except CheckFailure (β × Nat)} (head : ∃ units out, Meters first units out)
    (tail : ∀ a, ∃ units out, Meters (next a) units out) :
    ∃ units out, Meters (fun budget => match first budget with
      | .ok (a, rest) => next a rest
      | .error failure => .error failure) units out := by
  obtain ⟨units, out, enough, short, refused⟩ := head
  cases out with
  | error failure =>
    refine ⟨units, .error failure, fun budget paid => ?_, fun budget under => ?_,
      fun _ same => refused _ (by cases same; rfl)⟩
    · dsimp only; rw [enough budget paid]; rfl
    · obtain ⟨site, stopped⟩ := short budget under
      exact ⟨site, by dsimp only; rw [stopped]⟩
  | ok a =>
    obtain ⟨more, out, enough', short', refused'⟩ := tail a
    refine ⟨units + more, out, fun budget paid => ?_, fun budget under => ?_, refused'⟩
    · dsimp only
      rw [enough budget (by omega)]
      exact (enough' _ (by omega)).trans (by rw [Nat.sub_sub])
    · by_cases paid : units ≤ budget
      · dsimp only
        rw [enough budget paid]
        exact short' _ (by omega)
      · obtain ⟨site, stopped⟩ := short budget (Nat.lt_of_not_le paid)
        exact ⟨site, by dsimp only; rw [stopped]⟩

protected def pure (a : α) : CheckM α :=
  ⟨fun remaining => .ok (a, remaining), ⟨0, .ok a, fun _ _ => rfl, nofun, nofun⟩⟩

protected def bind (first : CheckM α) (next : α → CheckM β) : CheckM β :=
  ⟨fun remaining =>
    match first.step remaining with
    | .ok (a, rest) => (next a).step rest
    | .error failure => .error failure, Meters.sequence first.metered fun a => (next a).metered⟩

instance instMonad : Monad CheckM where
  pure := CheckM.pure
  bind := CheckM.bind

@[simp] theorem run_pure (a : α) (budget : Nat) :
    (pure a : CheckM α).run budget = .ok (a, budget) := rfl

theorem run_bind (first : CheckM α) (next : α → CheckM β) (budget : Nat) :
    (first >>= next).run budget =
      match first.run budget with
      | .ok (a, rest) => (next a).run rest
      | .error failure => .error failure := rfl

theorem ext {first second : CheckM α} (same : ∀ budget, first.run budget = second.run budget) :
    first = second := by
  obtain ⟨step, _⟩ := first
  obtain ⟨step', _⟩ := second
  obtain rfl : step = step' := funext same
  rfl

instance : LawfulMonad CheckM := LawfulMonad.mk'
  (id_map := fun x => ext fun budget => by
    change (x >>= fun a => pure (id a)).run budget = x.run budget
    rw [run_bind]
    rcases x.run budget with _ | ⟨_, _⟩ <;> rfl)
  (pure_bind := fun _ _ => rfl)
  (bind_assoc := fun x _ _ => ext fun budget => by
    simp only [run_bind]
    rcases x.run budget with _ | ⟨_, _⟩ <;> rfl)

end CheckM

@[inline] def tick (site : Occurrence) : CheckM Unit :=
  ⟨Validation.Checker.tick ⟨workRule, site⟩,
    1, .ok (), fun budget paid => by cases budget with | zero => cases paid | succ => rfl,
    fun budget under => ⟨site, by cases Nat.lt_one_iff.mp under; rfl⟩, nofun⟩

def reject {α : Type} (rule : CheckRule) (site : Occurrence) : CheckM α :=
  ⟨fun _ => .error ⟨rule.id, site⟩, 0, .error ⟨rule.id, site⟩, fun _ _ => rfl, nofun,
    fun _ same => by cases same; exact rule.notWork⟩

/-- A tick in terms of the shared checker step. It is not `@[simp]`: as a rewrite it would preempt
`run_tick_zero` and `run_tick_succ`, which state the result for a literal budget without the
private helper `Validation.Checker.runRemaining`. -/
theorem CheckM.run_tick (site : Occurrence) (budget : Nat) :
    (tick site).run budget = Validation.Checker.tick ⟨workRule, site⟩ budget :=
  rfl

/-- An empty budget refuses a tick with the tick rule at its site. -/
@[simp] theorem CheckM.run_tick_zero (site : Occurrence) :
    (tick site).run 0 = .error ⟨workRule, site⟩ := rfl

/-- A tick spends exactly one unit of a positive budget. -/
@[simp] theorem CheckM.run_tick_succ (site : Occurrence) (budget : Nat) :
    (tick site).run (budget + 1) = .ok ((), budget) := rfl

@[simp] theorem CheckM.run_reject (rule : CheckRule) (site : Occurrence) (budget : Nat) :
    (reject rule site : CheckM α).run budget = .error ⟨rule.id, site⟩ := rfl

/-- Test a decidable obligation after spending its budget unit. The evidence
is erased at runtime and is available directly to callers' soundness proofs. -/
def require (rule : CheckRule) (site : Occurrence) (p : Prop) [Decidable p] :
    CheckM (PLift p) := do
  tick site
  if h : p then pure ⟨h⟩ else reject rule site

def requireEach {p : α → Prop} (site : Occurrence)
    (check : (a : α) → CheckM (PLift (p a))) :
    (values : List α) → CheckM (PLift (∀ a ∈ values, p a))
  | [] => pure ⟨fun _ member => nomatch member⟩
  | a :: rest => do
    tick site
    let first ← check a
    let tail ← requireEach site check rest
    return ⟨fun value member => by
      rcases List.mem_cons.mp member with rfl | inTail
      · exact first.down
      · exact tail.down value inTail⟩

/-- Reserve one unit per row before an opaque linear traversal. -/
def chargeRows (site : Occurrence) (rows : List α) : CheckM Unit := do
  for _ in rows do tick site

/-- Reserve the work of structural comparison before calling the existing
decision procedure. Instances account for variable-size fields; bounded leaves
need no additional reservation beyond the comparison tick. -/
class EqualityWork (α : Type) where
  charge : Occurrence → α → CheckM Unit

@[inline] def chargeCount (site : Occurrence) (count : Nat) : CheckM Unit :=
  ⟨fun remaining =>
    if count ≤ remaining then .ok ((), remaining - count)
    else .error ⟨workRule, site⟩,
    count, .ok (), fun _ paid => ite_eq_left paid,
    fun _ under => ⟨site, ite_eq_right (Nat.not_le_of_lt under)⟩, nofun⟩

theorem CheckM.run_chargeCount (site : Occurrence) (count budget : Nat) :
    (chargeCount site count).run budget =
      if count ≤ budget then .ok ((), budget - count)
      else .error ⟨workRule, site⟩ := rfl

def meteredNameChars (site : Occurrence) (name : ConcreteSpec.Name) :
    CheckM { chars // chars = name.text.toList } := do
  chargeCount site name.text.utf8ByteSize
  return ⟨name.text.toList, rfl⟩

instance [EqualityWork α] : EqualityWork (List α) where
  charge site rows := do
    for row in rows do
      tick site
      EqualityWork.charge site row

instance [EqualityWork α] : EqualityWork (Option α) where
  charge site row := row.elim (pure ()) (EqualityWork.charge site)

instance [EqualityWork α] [EqualityWork β] : EqualityWork (α × β) where
  charge site row := do
    EqualityWork.charge site row.1
    EqualityWork.charge site row.2

instance {κ : Type} {value : κ → Type} [EqualityWork κ] [∀ k, EqualityWork (value k)] :
    EqualityWork (Sigma value) where
  charge site row := do
    EqualityWork.charge site row.1
    EqualityWork.charge site row.2

/-- Reserve the bit width before running a potentially multiword Nat operation.
The executable Nat.log2 obtains the width of the runtime integer. -/
def chargeNat (site : Occurrence) (n : Nat) : CheckM Unit :=
  chargeCount site (n.log2 + 1)

instance : EqualityWork Nat := ⟨chargeNat⟩
instance : EqualityWork UInt8 := ⟨fun _ _ => pure ()⟩
instance : EqualityWork Bool := ⟨fun _ _ => pure ()⟩
instance : EqualityWork PlaceId := ⟨fun site p => chargeNat site p.id⟩
instance : EqualityWork BlockId := ⟨fun site b => chargeNat site b.id⟩
instance : EqualityWork OperationCheck := ⟨fun site c => chargeNat site c.discriminator⟩

instance : EqualityWork ConcreteSpec.Name :=
  ⟨fun site name => chargeCount site name.text.utf8ByteSize⟩

instance : EqualityWork ModuleId where
  charge site m := do
    EqualityWork.charge site m.package.name
    EqualityWork.charge site m.package.version.token
    EqualityWork.charge site m.path

instance : EqualityWork FnId :=
  ⟨fun site f => EqualityWork.charge site (f.module, f.name)⟩

instance : EqualityWork DeclId :=
  ⟨fun site d => EqualityWork.charge site (d.module, d.name)⟩

instance : EqualityWork FieldId where
  charge site f := do
    EqualityWork.charge site f.name
    match f.owner with
    | .struct d => EqualityWork.charge site d
    | .variant v => EqualityWork.charge site (v.decl, v.name)

instance : EqualityWork KeySegment where
  charge site segment :=
    match segment.name with
    | .named name | .pinned name => EqualityWork.charge site name
    | .ordinal index => chargeNat site index

instance : EqualityWork Origin where
  charge site origin := do
    let span := origin.lexical
    chargeNat site origin.operation.id
    chargeNat site span.file.index
    chargeNat site span.startOffset
    chargeNat site span.endOffset
    chargeNat site span.line
    chargeNat site span.col
    EqualityWork.charge site origin.evidenceKey.relative.path
    match origin.evidenceKey.owner with
    | .function f => EqualityWork.charge site f
    | .declaration d => EqualityWork.charge site d
    | .constant c => EqualityWork.charge site (c.module, c.name)

instance : EqualityWork Occurrence where
  charge site occ := do
    EqualityWork.charge site occ.fn
    EqualityWork.charge site occ.block
    match occ.slot with
    | .instruction index | .boundary index => chargeNat site index
    | .trap => pure ()

instance : EqualityWork Operator where
  charge site
    | .named name => EqualityWork.charge site name
    | .read | .arithmetic _ => pure ()

instance : EqualityWork CFGSite where
  charge site
    | .entryPrologue fn => EqualityWork.charge site fn
    | .branchCond fn source | .returnVal fn source => EqualityWork.charge site (fn, source)
    | .jumpEdge fn source target | .branchYes fn source target | .branchNo fn source target =>
      EqualityWork.charge site (fn, source, target)
    | .jumpArg fn source target index | .branchYesArg fn source target index
    | .branchNoArg fn source target index => EqualityWork.charge site (fn, source, target, index)
    | .instOperand fn source inst operand => EqualityWork.charge site (fn, source, inst, operand)

instance : EqualityWork ConcreteSpec.STy := ⟨fun _ _ => pure ()⟩

instance : EqualityWork EarlyTy where
  charge site
    | .scalar _ => pure ()
    | .nominal d => EqualityWork.charge site d

instance {Ty : Type} {ty : Ty} : EqualityWork (SSAValue Ty ty) :=
  ⟨fun site v => chargeNat site v.id⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (Place Ty ty) :=
  ⟨fun site p => EqualityWork.charge site (p.root, p.path)⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (Literal Ty ty) :=
  ⟨fun site literal => EqualityWork.charge site literal.encoding⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (SSARead Ty (Literal Ty) ty) where
  charge site
    | .value value => EqualityWork.charge site value
    | .literal literal => EqualityWork.charge site literal

def meteredEq [DecidableEq α] [EqualityWork α] (site : Occurrence) (a b : α) :
    CheckM (Decidable (a = b)) := do
  tick site
  EqualityWork.charge site a
  EqualityWork.charge site b
  return inferInstance

/-- Run the metered decision procedure and retain the Boolean equality equation. -/
def meteredBEq [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α]
    (site : Occurrence) (a b : α) : CheckM { result : Bool // result = (a == b) } := do
  match ← meteredEq site a b with
  | .isTrue same => return ⟨true, by simp [same]⟩
  | .isFalse different => return ⟨false, by simp [beq_eq_false_iff_ne, different]⟩

def requireEq [DecidableEq α] [EqualityWork α] (rule : CheckRule) (site : Occurrence)
    (a b : α) : CheckM (PLift (a = b)) := do
  match ← meteredEq site a b with
  | .isTrue same => return ⟨same⟩
  | .isFalse _ => reject rule site

def eachRow (site : Occurrence) (visit : α → CheckM Unit) (rows : List α) : CheckM Unit := do
  for row in rows do
    tick site
    visit row

def requireEmpty (rule : CheckRule) (site : Occurrence) (rows : List α) :
    CheckM (PLift (rows = [])) := do
  let empty ← require rule site rows.isEmpty
  return ⟨List.isEmpty_iff.mp empty.down⟩

def reverseRows (site : Occurrence) (rows : List α) :
    CheckM { result : List α // result = rows.reverse } := do
  chargeRows site rows
  return ⟨rows.reverse, rfl⟩

def prependReversed (site : Occurrence) (rows tail : List α) :
    CheckM { result : List α // result = rows.reverseAux tail } := do
  chargeRows site rows
  return ⟨rows.reverseAux tail, rfl⟩

def chargeDest (site : Occurrence) {Ty : Type} {ty : Ty} : SSADest Ty ty → CheckM Unit
  | .reg value => EqualityWork.charge site value
  | .place place => EqualityWork.charge site place

def decideDisjoint {Ty : Type} {a b : Ty} (left : SSADest Ty a) (right : SSADest Ty b) :
    Decidable (left.Disjoint right) := by
  cases left <;> cases right <;> unfold SSADest.Disjoint <;> infer_instance

def meteredDisjoint (site : Occurrence) {Ty : Type} {a b : Ty}
    (left : SSADest Ty a) (right : SSADest Ty b) : CheckM (Decidable (left.Disjoint right)) := do
  tick site
  chargeDest site left
  chargeDest site right
  return decideDisjoint left right

/-- Search the table once, retaining the specification equation as erased evidence. -/
def meteredLookup {κ : Type} [DecidableEq κ] [EqualityWork κ] (site : Occurrence) (key : κ) :
    (rows : AList κ α) → CheckM { result : Option α // result = AList.lookup rows key }
  | [] => pure ⟨none, rfl⟩
  | (candidate, value) :: rest => do
    match ← meteredEq site candidate key with
    | .isTrue h => return ⟨some value, by simp [AList.lookup, h]⟩
    | .isFalse h =>
      let tail ← meteredLookup site key rest
      return ⟨tail.val, by simp [AList.lookup, h, tail.property]⟩

def meteredErase {κ : Type} [DecidableEq κ] [EqualityWork κ] (site : Occurrence) (key : κ) :
    (rows : AList κ α) → CheckM { result : AList κ α // result = AList.erase rows key }
  | [] => pure ⟨[], rfl⟩
  | (candidate, value) :: rest => do
    let comparison ← meteredEq site candidate key
    let tail ← meteredErase site key rest
    match comparison with
    | .isTrue h => return ⟨tail.val, by simp [AList.erase, h, tail.property]⟩
    | .isFalse h => return ⟨(candidate, value) :: tail.val, by simp [AList.erase, h, tail.property]⟩

def findArrayFrom (site : Occurrence) (accepts : α → Bool)
    (test : (a : α) → CheckM { ok // ok = accepts a }) (rows : Array α) (index : Nat) :
    CheckM { result : Option α // result = (rows.toList.drop index).find? accepts } := do
  if h : index < rows.size then
    tick site
    have split : rows.toList.drop index = rows[index] :: rows.toList.drop (index + 1) :=
      List.drop_eq_getElem_cons h
    let tested ← test rows[index]
    if found : tested.val = true then
      return ⟨some rows[index], by simp [split, ← tested.property, found]⟩
    else
      let tail ← findArrayFrom site accepts test rows (index + 1)
      return ⟨tail.val, by simp [split, ← tested.property, found, tail.property]⟩
  else
    return ⟨none, by rw [List.drop_eq_nil_iff.mpr (Nat.le_of_not_gt h)]; rfl⟩
termination_by rows.size - index

def meteredArrayFind (site : Occurrence) (accepts : α → Bool)
    (test : (a : α) → CheckM { ok // ok = accepts a }) (rows : Array α) :
    CheckM { result : Option α // result = rows.find? accepts } := do
  let result ← findArrayFrom site accepts test rows 0
  return ⟨result.val, by simpa only [List.drop_zero, Array.find?_toList] using result.property⟩

private def arrayRowsFrom (site : Occurrence) (rows : Array α) (index : Nat) :
    CheckM { result : List α // result = rows.toList.drop index } := do
  if h : index < rows.size then
    tick site
    let tail ← arrayRowsFrom site rows (index + 1)
    return ⟨rows[index] :: tail.val, by
      rw [tail.property, List.drop_eq_getElem_cons h]
      rfl⟩
  else
    return ⟨[], (List.drop_eq_nil_iff.mpr (Nat.le_of_not_gt h)).symm⟩
termination_by rows.size - index

def meteredArrayRows (site : Occurrence) (rows : Array α) :
    CheckM { result : List α // result = rows.toList } := do
  let result ← arrayRowsFrom site rows 0
  return ⟨result.val, by simpa only [List.drop_zero] using result.property⟩

def requireSome (rule : CheckRule) (site : Occurrence) {expected : Option α}
    (observed : { result : Option α // result = expected }) :
    CheckM { result : α // expected = some result } := do
  tick site
  match found : observed.val with
  | none => reject rule site
  | some value => return ⟨value, observed.property.symm.trans found⟩

/-- Check each pair of keys at most once. -/
def checkDistinctSmall {α : Type} [DecidableEq α] [EqualityWork α] (rule : CheckRule) (site : Occurrence) :
    (keys : List α) → CheckM (PLift keys.Nodup)
  | [] => pure ⟨List.nodup_nil⟩
  | key :: keys => do
    let different ← requireEach (p := fun other => key ≠ other) site (fun other => do
      match ← meteredEq site key other with
      | .isTrue _ => reject rule site
      | .isFalse different => return ⟨different⟩) keys
    let distinct ← checkDistinctSmall rule site keys
    return ⟨List.nodup_cons.mpr ⟨fun h => different.down key h rfl, distinct.down⟩⟩

/-- The loop behind `requireListEqual`. It charges the same tick and runs the same comparison per
pair as a structural recursion would, in the same order, but its recursive call is a tail call, so
the compiled loop runs in constant stack however long the lists are (audit 2026-12-11 B6). `same`
carries the proof: equal remainders give equal originals. -/
private def listEqualLoop (rule : CheckRule) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) {left right : List α} :
    (as bs : List α) → (as = bs → left = right) → Nat →
      Except CheckFailure (PLift (left = right) × Nat)
  | [], [], same, budget => .ok (⟨same rfl⟩, budget)
  | a :: as, b :: bs, same, budget =>
    match (tick site).step budget with
    | .error failure => .error failure
    | .ok ((), afterTick) =>
      match (compare a b).step afterTick with
      | .error failure => .error failure
      | .ok (head, rest) =>
        listEqualLoop rule site compare as bs (fun tail => same (by rw [head.down, tail])) rest
  | _, _, _, _ => .error ⟨rule.id, site⟩

private theorem listEqualLoop_metered (rule : CheckRule) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) {left right : List α} :
    ∀ (as bs : List α) (same : as = bs → left = right),
      ∃ units out, Meters (listEqualLoop rule site compare as bs same) units out
  | [], [], same => ⟨0, .ok ⟨same rfl⟩, fun _ _ => by simp [listEqualLoop, Except.map], nofun, nofun⟩
  | [], _ :: _, _ | _ :: _, [], _ =>
    ⟨0, .error ⟨rule.id, site⟩, fun _ _ => by simp [listEqualLoop, Except.map], nofun,
      fun _ same => by cases same; exact rule.notWork⟩
  | a :: as, b :: bs, same => by
    have steps := CheckM.Meters.sequence (tick site).metered fun _ =>
      CheckM.Meters.sequence (compare a b).metered fun head =>
        listEqualLoop_metered rule site compare as bs fun tail => same (by rw [head.down, tail])
    obtain ⟨units, out, metered⟩ := steps
    refine ⟨units, out,
      (funext fun budget => ?_ : listEqualLoop rule site compare (a :: as) (b :: bs) same = _).symm ▸ metered⟩
    conv => lhs; unfold listEqualLoop
    cases (tick site).step budget with
    | error => rfl
    | ok ticked =>
      dsimp only
      cases (compare a b).step ticked.2 <;> rfl

/-- Compare two lists pair by pair: one tick per pair, then `compare`; a length mismatch refuses
with `rule`. Constant stack (`listEqualLoop`). -/
def requireListEqual (rule : CheckRule) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) (left right : List α) :
    CheckM (PLift (left = right)) :=
  ⟨listEqualLoop rule site compare left right id,
    listEqualLoop_metered rule site compare left right id⟩

private theorem listEqualLoop_same (rule : CheckRule) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) {left right left' right' : List α} :
    ∀ (as bs : List α) (same : as = bs → left = right) (same' : as = bs → left' = right')
      (imp : left' = right' → left = right) (budget : Nat),
      listEqualLoop rule site compare as bs same budget =
        (listEqualLoop rule site compare as bs same' budget).map fun out => (⟨imp out.1.down⟩, out.2)
  | [], [], _, _, _, _ => by simp [listEqualLoop, Except.map]
  | [], _ :: _, _, _, _, _ | _ :: _, [], _, _, _, _ => by simp [listEqualLoop, Except.map]
  | a :: as, b :: bs, same, same', imp, budget => by
    rw [listEqualLoop, listEqualLoop]
    cases (tick site).step budget with
    | error => rfl
    | ok ticked =>
      dsimp only
      cases (compare a b).step ticked.2 with
      | error => rfl
      | ok head => exact listEqualLoop_same rule site compare as bs _ _ imp _

/-- `requireListEqual` as the structural recursion it runs. -/
theorem requireListEqual_cons (rule : CheckRule) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) (a b : α) (as bs : List α) :
    requireListEqual rule site compare (a :: as) (b :: bs) = (do
      tick site
      let head ← compare a b
      let tail ← requireListEqual rule site compare as bs
      return ⟨by rw [head.down, tail.down]⟩) := by
  refine CheckM.ext fun budget => ?_
  change listEqualLoop rule site compare (a :: as) (b :: bs) id budget = _
  rw [listEqualLoop]
  simp only [CheckM.run_bind]
  simp only [CheckM.run]
  cases (tick site).step budget with
  | error => rfl
  | ok ticked =>
    dsimp only
    cases (compare a b).step ticked.2 with
    | error => rfl
    | ok head =>
      dsimp only
      rw [listEqualLoop_same rule site compare as bs _ id (fun tail => by rw [head.1.down, tail])]
      simp only [requireListEqual]
      cases listEqualLoop rule site compare as bs id head.2 <;> rfl

/-- Check the two columns of a transfer one element at a time. -/
def requireColumnsEqual {α : Type} [DecidableEq α] [EqualityWork α] (elementRule lengthRule : CheckRule) (site : Occurrence) :
    (expected actual : List α) → CheckM (PLift (expected = actual))
  | [], [] => pure ⟨rfl⟩
  | x :: xs, y :: ys => do
    let head ← requireEq elementRule site x y
    let tail ← requireColumnsEqual elementRule lengthRule site xs ys
    return ⟨by rw [head.down, tail.down]⟩
  | _, _ => reject lengthRule site

def requireRowEqual
    (key : (a b : α) → CheckM (PLift (a = b)))
    (value : (a b : β) → CheckM (PLift (a = b))) (left right : α × β) :
    CheckM (PLift (left = right)) := do
  let keys ← key left.1 right.1
  let values ← value left.2 right.2
  return ⟨Prod.ext keys.down values.down⟩

def meteredAny (site : Occurrence) (p : α → Bool)
    (test : (a : α) → CheckM { result : Bool // result = p a }) :
    (rows : List α) → CheckM { result : Bool // result = rows.any p }
  | [] => pure ⟨false, rfl⟩
  | a :: rest => do
    tick site
    let found ← test a
    if h : found.val = true then
      return ⟨true, by simp [← found.property, h]⟩
    else
      let tail ← meteredAny site p test rest
      return ⟨tail.val, by simp [← found.property, Bool.eq_false_iff.mpr h, tail.property]⟩

def meteredAll (site : Occurrence) (p : α → Bool)
    (test : (a : α) → CheckM { result : Bool // result = p a }) :
    (rows : List α) → CheckM { result : Bool // result = rows.all p }
  | [] => pure ⟨true, rfl⟩
  | a :: rest => do
    tick site
    let passes ← test a
    if h : passes.val = false then
      return ⟨false, by simp [← passes.property, h]⟩
    else
      let tail ← meteredAll site p test rest
      return ⟨tail.val, by
        have passed : passes.val = true := by
          rcases Bool.eq_false_or_eq_true passes.val with yes | no
          · exact yes
          · exact False.elim (h no)
        simp only [List.all_cons, ← passes.property, passed, Bool.true_and, tail.property]⟩

def meteredAppend (site : Occurrence) (right : List α) :
    (left : List α) → CheckM { result : List α // result = left ++ right }
  | [] => pure ⟨right, rfl⟩
  | a :: rest => do
    tick site
    let tail ← meteredAppend site right rest
    return ⟨a :: tail.val, by rw [tail.property]; rfl⟩

def meteredContains [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] (site : Occurrence) (rows : List α) (key : α) :
    CheckM { result : Bool // result = rows.contains key } := do
  let result ← meteredAny site (key == ·) (fun row => do
    match ← meteredEq site key row with
    | .isTrue same => return ⟨true, by simp [same]⟩
    | .isFalse different => return ⟨false, by simp [beq_eq_false_iff_ne, different]⟩) rows
  return ⟨result.val, result.property.trans List.contains_eq_any_beq.symm⟩

def meteredFilter (site : Occurrence) (p : α → Bool)
    (test : (a : α) → CheckM { result : Bool // result = p a }) :
    (rows : List α) → CheckM { result : List α // result = rows.filter p }
  | [] => pure ⟨[], rfl⟩
  | a :: rest => do
    tick site
    let keep ← test a
    let tail ← meteredFilter site p test rest
    return ⟨if keep.val then a :: tail.val else tail.val, by
      simp [List.filter_cons, ← keep.property, ← tail.property]⟩

def meteredEraseFirst [DecidableEq α] [EqualityWork α] (site : Occurrence) (key : α) :
    (rows : List α) → CheckM { result : List α // result = rows.erase key }
  | [] => pure ⟨[], rfl⟩
  | row :: rest => do
    match ← meteredEq site row key with
    | .isTrue h => return ⟨rest, by simp [h]⟩
    | .isFalse h =>
      let tail ← meteredEraseFirst site key rest
      return ⟨row :: tail.val, by simp [h, tail.property]⟩

def meteredMap (site : Occurrence) (f : α → β)
    (visit : (a : α) → CheckM { result : β // result = f a }) :
    (rows : List α) → CheckM { result : List β // result = rows.map f }
  | [] => pure ⟨[], rfl⟩
  | a :: rest => do
    tick site
    let head ← visit a
    let tail ← meteredMap site f visit rest
    return ⟨head.val :: tail.val, by simp [head.property, tail.property]⟩

def mapRows (site : Occurrence) (f : α → β) (rows : List α) :
    CheckM { result : List β // result = rows.map f } :=
  meteredMap site f (fun row => pure ⟨f row, rfl⟩) rows

def allocatedParams (types : List EarlyTy) (next : Nat) :
    List (Sigma (SSAValue EarlyTy)) × Nat :=
  match types with
  | [] => ([], next)
  | ty :: rest =>
    let (tail, final) := allocatedParams rest (next + 1)
    (⟨ty, ⟨next⟩⟩ :: tail, final)

/-- Reserve the input width before incrementing an identifier. -/
def meteredSucc (site : Occurrence) (n : Nat) :
    CheckM { result : Nat // result = n + 1 } := do
  chargeNat site n
  return ⟨n + 1, rfl⟩

def meteredParams (site : Occurrence) (types : List EarlyTy) (next : Nat) :
    CheckM { result // result = allocatedParams types next } :=
  match types with
  | [] => pure ⟨([], next), rfl⟩
  | ty :: rest => do
    tick site
    let successor ← meteredSucc site next
    let tail ← meteredParams site rest successor.val
    return ⟨(⟨ty, ⟨next⟩⟩ :: tail.val.1, tail.val.2), by
      rw [tail.property, successor.property]
      rfl⟩

def argsRows {Ty : Type} {F : Ty → Type} :
    {types : List Ty} → Args F types → List (Sigma F)
  | _, .nil => []
  | _, .cons head tail => ⟨_, head⟩ :: argsRows tail

def takeMatchWith {M : Type → Type} [Monad M] {B : Type}
    (eligible : B → Bool) (compare : (row : B) → M { result : Bool // result = eligible row }) :
    (rows : List B) → M (Option { hit : B × List B //
      eligible hit.1 = true ∧ rows.Perm (hit.1 :: hit.2) })
  | [] => pure none
  | row :: rest => do
    let decision ← compare row
    if h : decision.val = true then
      return some ⟨(row, rest), decision.property.symm.trans h, .refl _⟩
    else
      let tail ← takeMatchWith eligible compare rest
      return tail.map fun ⟨(chosen, remaining), valid, perm⟩ =>
        ⟨(chosen, row :: remaining), valid, (perm.cons row).trans (.swap _ _ _)⟩

abbrev Matching {A B : Type} (eligible : A → B → Bool)
    (sources : List A) (targets : List B) :=
  { pairs : List (A × B) // pairs.map Prod.fst = sources ∧
    targets.Perm (pairs.map Prod.snd) ∧ ∀ pair ∈ pairs, eligible pair.1 pair.2 = true }

def matchAllWith {M : Type → Type} [Monad M] {A B : Type}
    (visit : M Unit) (eligible : A → B → Bool)
    (compare : (a : A) → (b : B) → M { result : Bool // result = eligible a b }) :
    (sources : List A) → (targets : List B) → M (Option (Matching eligible sources targets))
  | [], [] => pure (some ⟨[], by simp⟩)
  | [], _ :: _ => pure none
  | src :: sources, targets => do
    visit
    let selected ← takeMatchWith (eligible src) (compare src) targets
    match selected with
    | none => pure none
    | some ⟨(dst, remaining), accepted, perm⟩ =>
      let tail ← matchAllWith visit eligible compare sources remaining
      return tail.map fun ⟨pairs, sourceEq, targetPerm, valid⟩ =>
        ⟨(src, dst) :: pairs, by simp [sourceEq], perm.trans (targetPerm.cons dst), by
          intro pair member
          rcases List.mem_cons.mp member with rfl | later
          · exact accepted
          · exact valid pair later⟩

def meteredArgsRows {Ty : Type} {F : Ty → Type} (site : Occurrence) :
    {types : List Ty} → (args : Args F types) →
    CheckM { result : List (Sigma F) // result = argsRows args }
  | _, .nil => pure ⟨[], rfl⟩
  | _, .cons head tail => do
    tick site
    let rest ← meteredArgsRows site tail
    return ⟨⟨_, head⟩ :: rest.val, congrArg (⟨_, head⟩ :: ·) rest.property⟩

def dropRows (site : Occurrence) (rows : List α) (count : Nat) :
    CheckM { result : List α // result = rows.drop count } := do
  chargeCount site count
  return ⟨rows.drop count, rfl⟩

def stripPrefix [DecidableEq α] [EqualityWork α] (rule : CheckRule) (site : Occurrence) :
    (wanted rows : List α) → CheckM { rest : List α // rows = wanted ++ rest }
  | [], rows => pure ⟨rows, rfl⟩
  | _ :: _, [] => reject rule site
  | expected :: wanted, actual :: rows => do
    let same ← requireEq rule site actual expected
    let rest ← stripPrefix rule site wanted rows
    return ⟨rest.val, by exact (congrArg (· :: rows) same.down).trans (congrArg (expected :: ·) rest.property)⟩

def meteredFilterMapWith (site : Occurrence) (f : α → Option β)
    (visit : (a : α) → CheckM { result : Option β // result = f a }) :
    (rows : List α) → CheckM { result : List β // result = rows.filterMap f }
  | [] => pure ⟨[], rfl⟩
  | row :: rest => do
    tick site
    let head ← visit row
    let tail ← meteredFilterMapWith site f visit rest
    match h : head.val with
    | none => return ⟨tail.val, by simp [← head.property, h, tail.property]⟩
    | some value => return ⟨value :: tail.val, by simp [← head.property, h, tail.property]⟩

def meteredFilterMap (site : Occurrence) (f : α → Option β) (rows : List α) :
    CheckM { result : List β // result = rows.filterMap f } :=
  meteredFilterMapWith site f (fun a => pure ⟨f a, rfl⟩) rows

def meteredFlatMap (site : Occurrence) (f : α → List β)
    (visit : (a : α) → CheckM { result : List β // result = f a }) :
    (rows : List α) → CheckM { result : List β // result = rows.flatMap f }
  | [] => pure ⟨[], rfl⟩
  | a :: rest => do
    tick site
    let head ← visit a
    let tail ← meteredFlatMap site f visit rest
    let joined ← meteredAppend site tail.val head.val
    return ⟨joined.val, by simp [joined.property, head.property, tail.property]⟩

def meteredOpDefs {Ty : Type} {lang : LoweringLanguage Ty} (site : Occurrence) :
    (op : SSAOp lang) → CheckM { result // result = opDefs op }
  | .located _ (.destructure _ rows) =>
    meteredFlatMap site (fun b => destDefs b.2.2) (fun _ => pure ⟨_, rfl⟩) rows
  | .located _ (.addWithOverflow _ dst flag ..) =>
    meteredAppend site (destDefs flag) (destDefs dst)
  | .located _ (.op dst ..) => pure ⟨destDefs dst, rfl⟩
  | .located _ (.call _ (some d) ..) => pure ⟨destDefs d.2, rfl⟩
  | .located _ (.call _ none ..) => pure ⟨[], rfl⟩
  | .located _ (.assign ..) | .located _ (.beginLifetime ..) | .located _ (.endLifetime ..)
  | .synthetic _ (.transfer ..) => pure ⟨[], rfl⟩
  | .synthetic _ (.load _ dst _) => pure ⟨[⟨_, dst⟩], rfl⟩

def meteredLength (site : Occurrence) :
    (rows : List α) → CheckM { result : Nat // result = rows.length }
  | [] => pure ⟨0, rfl⟩
  | _ :: rest => do
    tick site
    let tail ← meteredLength site rest
    return ⟨tail.val + 1, by simp [tail.property]⟩

def meteredGet (site : Occurrence) :
    (rows : List α) → (index : Nat) → CheckM { result : Option α // result = rows[index]? }
  | [], _ => pure ⟨none, by simp⟩
  | row :: _, 0 => do tick site; return ⟨some row, rfl⟩
  | _ :: rest, index + 1 => do
    tick site
    let tail ← meteredGet site rest index
    return ⟨tail.val, by simp [tail.property]⟩

def meteredFindWith (site : Occurrence) (accepts : α → Bool)
    (test : (a : α) → CheckM { result : Bool // result = accepts a }) :
    (rows : List α) → CheckM { result : Option α // result = rows.find? accepts }
  | [] => pure ⟨none, rfl⟩
  | row :: rest => do
    tick site
    let accepted ← test row
    if found : accepted.val = true then
      return ⟨some row, by simp [← accepted.property, found]⟩
    else
      let tail ← meteredFindWith site accepts test rest
      return ⟨tail.val, by simp [← accepted.property, Bool.eq_false_iff.mpr found, tail.property]⟩

def attachRows (site : Occurrence) (rows : List α) :
    CheckM { result // result = rows.attach } := do
  chargeRows site rows
  return ⟨rows.attach, rfl⟩

def meteredListEq [DecidableEq α] [EqualityWork α] (site : Occurrence) :
    (left right : List α) → CheckM { result : Bool // result = decide (left = right) }
  | [], [] => pure ⟨true, rfl⟩
  | [], _ :: _ | _ :: _, [] => pure ⟨false, rfl⟩
  | a :: as, b :: bs => do
    match ← meteredEq site a b with
    | .isTrue same =>
      let tail ← meteredListEq site as bs
      return ⟨tail.val, by simp [tail.property, same]⟩
    | .isFalse same => return ⟨false, by simp [same]⟩

theorem transportAttach {left right : List α} (eq : left = right) :
    (eq ▸ left.attach : List {row // row ∈ right}) = right.attach := by
  cases eq
  rfl

def meteredZipIdx (site : Occurrence) :
    (rows : List α) → (index : Nat) →
      CheckM { result : List (α × Nat) // result = rows.zipIdx index }
  | [], _ => pure ⟨[], rfl⟩
  | row :: rest, index => do
    tick site
    let tail ← meteredZipIdx site rest (index + 1)
    return ⟨(row, index) :: tail.val, by simp [tail.property]⟩

def meteredFilterMapOption (site : Occurrence) (f : α → Option (Option β))
    (visit : (a : α) → CheckM { result : Option (Option β) // result = f a }) :
    (rows : List α) → CheckM { result : Option (List β) // result = rows.filterMapM f }
  | [] => pure ⟨some [], rfl⟩
  | row :: rest => do
    tick site
    let head ← visit row
    match found : head.val with
    | none => return ⟨none, by simp [List.filterMapM_cons, ← head.property, found]⟩
    | some entry =>
      let tail ← meteredFilterMapOption site f visit rest
      return ⟨tail.val.map (fun rows => entry.elim rows (· :: rows)), by
        simp only [List.filterMapM_cons, ← head.property, found, ← tail.property]
        cases entry <;> cases tail.val <;> rfl⟩

def requireAbsent [DecidableEq α] [EqualityWork α] (rule : CheckRule) (site : Occurrence)
    (key : α) (rows : List α) : CheckM (PLift (key ∉ rows)) := do
  let present ← meteredContains site rows key
  let absent ← require rule site (present.val = false)
  return ⟨fun member => Bool.noConfusion (absent.down.symm.trans
    (present.property.trans (List.contains_iff_mem.mpr member)))⟩

def meteredDedupLoop [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] (site : Occurrence) :
    (rows seen : List α) → CheckM { result : List α //
      result = List.eraseDupsBy.loop (· == ·) rows seen }
  | [], seen => do
    chargeRows site seen
    return ⟨seen.reverse, rfl⟩
  | row :: rest, seen => do
    tick site
    let duplicate ← meteredContains site seen row
    let tail ← meteredDedupLoop site rest (if duplicate.val then seen else row :: seen)
    return ⟨tail.val, by
      simp only [tail.property, List.eraseDupsBy.loop, ← List.contains_eq_any_beq, ← duplicate.property]
      cases duplicate.val <;> rfl⟩

def meteredDedup [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] (site : Occurrence) (rows : List α) :
    CheckM { result : List α // result = rows.eraseDups } :=
  meteredDedupLoop site rows []

/-- Use the same polymorphic fact equality as the binding specification. -/
def meteredDedupFacts {Ty : Type} [DecidableEq Ty] [EqualityWork Ty]
    (site : Occurrence) (rows : List (PlaceId × Ty)) :
    CheckM { result : List (PlaceId × Ty) // result = rows.eraseDups } :=
  meteredDedup site rows

/-- Two interpretations of one checker. The specification is delayed, so
running the budgeted interpretation only executes the metered callbacks. -/
structure WorkPlan (α : Type) where
  spec : Unit → α
  run : CheckM { result : α // result = spec () }

namespace WorkPlan

private def purePlan (a : α) : WorkPlan α :=
  ⟨fun () => a, pure ⟨a, rfl⟩⟩

private def bindPlan (first : WorkPlan α) (next : α → WorkPlan β) : WorkPlan β :=
  ⟨fun () => (next (first.spec ())).spec (), do
    let a ← first.run
    let b ← (next a.val).run
    return ⟨b.val, b.property.trans (congrArg (fun v => (next v).spec ()) a.property)⟩⟩

instance : Monad WorkPlan where
  pure := purePlan
  bind := bindPlan

theorem spec_bind (first : WorkPlan α) (next : α → WorkPlan β) :
    ((first >>= next).spec ()) = (next (first.spec ())).spec () := rfl

def observe {expected : Option α}
    (plan : WorkPlan { result : Option α // result = expected }) :
    OptionT WorkPlan { result : α // expected = some result } :=
  OptionT.mk (Functor.map (fun observed =>
    observed.val.attach.map fun hit => ⟨hit.val, observed.property.symm.trans hit.property⟩) plan)

def reserve (cost : CheckM Unit) : WorkPlan Unit :=
  ⟨fun () => (), do
    cost
    return ⟨(), rfl⟩⟩

def equal [d : DecidableEq α] [EqualityWork α] (site : Occurrence) (a b : α) :
    WorkPlan (Decidable (a = b)) :=
  ⟨fun () => d a b, do
    let found ← meteredEq site a b
    return ⟨found, Subsingleton.elim ..⟩⟩

def disjoint (site : Occurrence) {Ty : Type} {a b : Ty}
    (left : SSADest Ty a) (right : SSADest Ty b) : WorkPlan (Decidable (left.Disjoint right)) :=
  ⟨fun () => decideDisjoint left right, do
    let found ← meteredDisjoint site left right
    return ⟨found, Subsingleton.elim ..⟩⟩

theorem spec_disjoint (site : Occurrence) {Ty : Type} {a b : Ty}
    (left : SSADest Ty a) (right : SSADest Ty b) :
    (disjoint site left right).spec () = decideDisjoint left right := rfl

def length (site : Occurrence) (rows : List α) : WorkPlan { result : Nat // result = rows.length } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredLength site rows
    return ⟨found, Subtype.ext found.property⟩⟩

def arrayFind (site : Occurrence) (accepts : α → Bool)
    (test : (a : α) → CheckM { ok // ok = accepts a }) (rows : Array α) :
    WorkPlan { result : Option α // result = rows.find? accepts } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredArrayFind site accepts test rows
    return ⟨found, Subtype.ext found.property⟩⟩

def map (site : Occurrence) (f : α → β) (rows : List α) :
    WorkPlan { result : List β // result = rows.map f } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredMap site f (fun a => pure ⟨f a, rfl⟩) rows
    return ⟨found, Subtype.ext found.property⟩⟩

def any (site : Occurrence) (p : α → Bool) (rows : List α) :
    WorkPlan { result : Bool // result = rows.any p } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredAny site p (fun a => pure ⟨p a, rfl⟩) rows
    return ⟨found, Subtype.ext found.property⟩⟩

def all (site : Occurrence) (p : α → Bool) (rows : List α) :
    WorkPlan { result : Bool // result = rows.all p } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredAll site p (fun a => pure ⟨p a, rfl⟩) rows
    return ⟨found, Subtype.ext found.property⟩⟩

def listEq [DecidableEq α] [EqualityWork α] (site : Occurrence) (left right : List α) :
    WorkPlan { result : Bool // result = decide (left = right) } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredListEq site left right
    return ⟨found, Subtype.ext found.property⟩⟩

def zipIdx (site : Occurrence) (rows : List α) :
    WorkPlan { result : List (α × Nat) // result = rows.zipIdx } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredZipIdx site rows 0
    return ⟨found, Subtype.ext found.property⟩⟩

def findWith (site : Occurrence) (accepts : α → Bool)
    (test : (a : α) → CheckM { result : Bool // result = accepts a }) (rows : List α) :
    WorkPlan { result : Option α // result = rows.find? accepts } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredFindWith site accepts test rows
    return ⟨found, Subtype.ext found.property⟩⟩

def get (site : Occurrence) (rows : List α) (index : Nat) :
    WorkPlan { result : Option α // result = rows[index]? } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredGet site rows index
    return ⟨found, Subtype.ext found.property⟩⟩

end WorkPlan

#guard_msgs (drop info) in #print axioms allocatedParams.eq_1
#guard_msgs (drop info) in #print axioms allocatedParams.eq_2
#guard_msgs (drop info) in #print axioms allocatedParams.eq_def
#guard_msgs (drop info) in #print axioms argsRows.eq_1
#guard_msgs (drop info) in #print axioms argsRows.eq_2
#guard_msgs (drop info) in #print axioms argsRows.eq_def
#guard_msgs (drop info) in #print axioms meteredMap.eq_1
#guard_msgs (drop info) in #print axioms meteredMap.eq_2
#guard_msgs (drop info) in #print axioms meteredMap.eq_def

/-! ## Charges at one site

The metered steps below fail only out of budget, at their one site, so a run of them at one site
spends a single amount, as one `chargeCount` of the sum does; two checks that spend the same
amount with the same value are equal (`Spends.eq`). Compiled checks that precompute such a sum
use these equations to keep the reference's exact budget behaviour. -/

/-- `check` returns `value` after spending exactly `units` at `site`, and fails out of budget at
`site` exactly when fewer than `units` remain. -/
def Spends (site : Occurrence) (check : CheckM α) (units : Nat) (value : α) : Prop :=
  ∀ remaining, check.run remaining =
    if units ≤ remaining then .ok (value, remaining - units)
    else .error ⟨workRule, site⟩

theorem Spends.eq {site : Occurrence} {check other : CheckM α} {units : Nat} {value : α}
    (spends : Spends site check units value) (same : Spends site other units value) :
    check = other :=
  CheckM.ext fun remaining => (spends remaining).trans (same remaining).symm

theorem spends_chargeCount (site : Occurrence) (units : Nat) :
    Spends site (chargeCount site units) units () := fun _ => rfl

theorem spends_pure (site : Occurrence) {value result : α} (same : value = result) :
    Spends site (pure value) 0 result := by
  intro remaining
  subst same
  simp only [Nat.zero_le, ↓reduceIte, Nat.sub_zero]
  rfl

/-- Every value of a subtype fixed by an equation is the same value. -/
theorem spends_pure_eq {β : Type} (site : Occurrence) {spec : β} (value result : { x // x = spec }) :
    Spends site (pure value) 0 result :=
  spends_pure site (Subtype.ext (value.property.trans result.property.symm))

theorem spends_tick (site : Occurrence) : Spends site (tick site) 1 () := by
  intro remaining
  cases remaining <;> rfl

/-- Sequencing adds the units; `total` names the sum in the form the caller states it. -/
theorem spends_bind {site : Occurrence} {check : CheckM α} {next : α → CheckM β}
    {first second total : Nat} {value : α} {result : β}
    (spends : Spends site check first value) (rest : Spends site (next value) second result)
    (sum : first + second = total) :
    Spends site (check >>= next) total result := by
  subst sum
  intro remaining
  rw [CheckM.run_bind, spends remaining]
  by_cases enough : first ≤ remaining
  · simp only [enough, ↓reduceIte, rest (remaining - first)]
    by_cases more : second ≤ remaining - first
    · simp only [more, ↓reduceIte, show first + second ≤ remaining by omega, Nat.sub_add_eq]
    · simp only [more, ↓reduceIte, show ¬first + second ≤ remaining by omega]
  · simp only [enough, ↓reduceIte, show ¬first + second ≤ remaining by omega]

theorem Spends.of_units {site : Occurrence} {check : CheckM α} {units other : Nat} {value : α}
    (spends : Spends site check units value) (same : units = other) :
    Spends site check other value :=
  same ▸ spends

private theorem spends_forIn {site : Occurrence} (f : α → Unit → CheckM (ForInStep Unit))
    (units : α → Nat) (rows : List α)
    (each : ∀ row ∈ rows, Spends site (f row ()) (units row) (.yield ())) :
    Spends site (forIn rows () f) (rows.map units).sum () := by
  induction rows with
  | nil => exact spends_pure site rfl
  | cons row rows ih =>
    rw [List.forIn_cons]
    exact spends_bind (each row List.mem_cons_self)
      (ih fun r member => each r (List.mem_cons_of_mem _ member)) (by simp)

theorem spends_chargeRows (site : Occurrence) (rows : List α) :
    Spends site (chargeRows site rows) rows.length () := by
  unfold chargeRows
  have count : (rows.map fun _ => 1).sum = rows.length := by
    induction rows with
    | nil => rfl
    | cons _ rest ih => rw [List.map_cons, List.sum_cons, ih, List.length_cons, Nat.add_comm]
  refine spends_bind (spends_forIn _ (fun _ => 1) rows fun _ _ => ?_) (spends_pure site rfl)
    (by rw [count, Nat.add_zero])
  exact spends_bind (spends_tick site) (spends_pure site rfl) rfl

theorem spends_eachRow {site : Occurrence} {visit : α → CheckM Unit} (units : α → Nat)
    (rows : List α) (each : ∀ row ∈ rows, Spends site (visit row) (units row) ()) :
    Spends site (eachRow site visit rows) (rows.map fun row => 1 + units row).sum () := by
  unfold eachRow
  refine spends_bind (spends_forIn _ _ rows fun row member => ?_) (spends_pure site rfl)
    (Nat.add_zero _)
  exact spends_bind (spends_tick site)
    (spends_bind (each row member) (spends_pure site rfl) rfl) (Nat.add_zero _ ▸ rfl)

theorem spends_meteredAppend (site : Occurrence) (right : List α) (left : List α) :
    Spends site (meteredAppend site right left) left.length ⟨left ++ right, rfl⟩ := by
  induction left with
  | nil => exact spends_pure site rfl
  | cons a rest ih =>
    unfold meteredAppend
    exact spends_bind (spends_tick site) (spends_bind ih (spends_pure site rfl) rfl)
      (by simp [Nat.add_comm])

theorem spends_meteredFlatMap (site : Occurrence) (f : α → List β) (rows : List α) :
    Spends site (meteredFlatMap site f (fun a => pure ⟨f a, rfl⟩) rows)
      (rows.map fun a => 1 + (f a).length).sum ⟨rows.flatMap f, rfl⟩ := by
  induction rows with
  | nil => exact spends_pure site rfl
  | cons a rest ih =>
    unfold meteredFlatMap
    exact spends_bind (spends_tick site) (spends_bind (spends_pure site rfl)
      (spends_bind ih (spends_bind (spends_meteredAppend site _ _)
        (spends_pure site (by simp)) rfl) rfl) rfl) (by simp; omega)

private theorem spends_arrayRowsFrom (site : Occurrence) (rows : Array α) (index : Nat) :
    Spends site (arrayRowsFrom site rows index) (rows.size - index)
      ⟨rows.toList.drop index, rfl⟩ := by
  induction h : rows.size - index generalizing index with
  | zero =>
    unfold arrayRowsFrom
    simp only [show ¬index < rows.size by omega, ↓reduceDIte]
    exact spends_pure site (Subtype.ext (List.drop_eq_nil_iff.mpr (by simp only [Array.length_toList]; omega)).symm)
  | succ n ih =>
    unfold arrayRowsFrom
    simp only [show index < rows.size by omega, ↓reduceDIte]
    exact spends_bind (spends_tick site)
      (spends_bind (ih (index + 1) (by omega)) (spends_pure site
        (Subtype.ext (List.drop_eq_getElem_cons (by simp only [Array.length_toList]; omega)).symm))
        rfl) (by omega)

theorem spends_meteredArrayRows (site : Occurrence) (rows : Array α) :
    Spends site (meteredArrayRows site rows) rows.size ⟨rows.toList, rfl⟩ := by
  unfold meteredArrayRows
  exact spends_bind (spends_arrayRowsFrom site rows 0) (spends_pure site (Subtype.ext (by simp)))
    (by simp)

/-- `check`, also returning the units it spent: on success, the budget it consumed. `spends`
pins the value and the units, so a caller reads a proved amount without recomputing it. -/
def measured {check : CheckM α} {units : Nat} {value : α} (site : Occurrence)
    (spends : Spends site check units value) : CheckM { result : α × Nat // result = (value, units) } :=
  ⟨fun remaining =>
    match run : check.run remaining with
    | .ok (result, rest) => .ok (⟨(result, remaining - rest), by
        rw [spends remaining] at run
        by_cases enough : units ≤ remaining
        · simp only [enough, ↓reduceIte, Except.ok.injEq, Prod.mk.injEq] at run
          obtain ⟨rfl, rfl⟩ := run
          simp only [Prod.mk.injEq, true_and]
          omega
        · simp only [enough, ↓reduceIte, reduceCtorEq] at run⟩, rest)
    | .error failure => .error failure,
    by
      refine ⟨units, .ok ⟨(value, units), rfl⟩, fun budget paid => ?_, fun budget under => ?_, nofun⟩
      · have ran : check.run budget = .ok (value, budget - units) := by rw [spends budget, ite_eq_left paid]
        dsimp only
        split
        · next result rest run =>
          cases run.symm.trans ran
          simp only [Except.map, Except.ok.injEq, Prod.mk.injEq, Subtype.mk.injEq, true_and, and_true]
          omega
        · next run => cases run.symm.trans ran
      · have stopped := spends budget
        rw [ite_eq_right (Nat.not_le_of_lt under)] at stopped
        dsimp only
        split
        · next run => cases run.symm.trans stopped
        · next run => cases run.symm.trans stopped; exact ⟨site, rfl⟩⟩

theorem spends_measured {check : CheckM α} {units : Nat} {value : α} (site : Occurrence)
    (spends : Spends site check units value) :
    Spends site (measured site spends) units ⟨(value, units), rfl⟩ := by
  intro remaining
  have run := spends remaining
  show (measured site spends).step remaining = _
  unfold measured
  dsimp only
  split
  · next result rest same =>
    rw [run] at same
    by_cases enough : units ≤ remaining
    · simp only [enough, ↓reduceIte, Except.ok.injEq, Prod.mk.injEq] at same ⊢
      obtain ⟨rfl, rfl⟩ := same
      exact ⟨Subtype.ext (by simp only [Prod.mk.injEq, true_and]; omega), rfl⟩
    · simp only [enough, ↓reduceIte, reduceCtorEq] at same
  · next failure same =>
    rw [run] at same
    by_cases enough : units ≤ remaining
    · simp only [enough, ↓reduceIte, reduceCtorEq] at same
    · simp only [enough, ↓reduceIte, Except.error.injEq] at same ⊢
      exact same.symm

/-- `rows.foldr f init`: one unit per row, then `visit` for each row, last row first. -/
def meteredFoldr (site : Occurrence) (f : α → β → β) (init : β)
    (visit : (a : α) → (acc : β) → CheckM { result : β // result = f a acc }) :
    (rows : List α) → CheckM { result : β // result = rows.foldr f init }
  | [] => pure ⟨init, rfl⟩
  | a :: rest => do
    tick site
    let tail ← meteredFoldr site f init visit rest
    let head ← visit a tail.val
    return ⟨head.val, by rw [head.property, tail.property]; rfl⟩

/-- `rows.foldl f init`: one unit per row, then `visit` for each row, first row first. -/
def meteredFoldl (site : Occurrence) (f : β → α → β)
    (visit : (acc : β) → (a : α) → CheckM { result : β // result = f acc a }) :
    (init : β) → (rows : List α) → CheckM { result : β // result = rows.foldl f init }
  | init, [] => pure ⟨init, rfl⟩
  | init, a :: rest => do
    tick site
    let head ← visit init a
    let tail ← meteredFoldl site f visit head.val rest
    return ⟨tail.val, by rw [tail.property, head.property]; rfl⟩

theorem spends_meteredFoldr (site : Occurrence) (f : α → β → β) (init : β)
    {visit : (a : α) → (acc : β) → CheckM { result : β // result = f a acc }} (units : α → Nat)
    (rows : List α) (each : ∀ a ∈ rows, ∀ acc, Spends site (visit a acc) (units a) ⟨f a acc, rfl⟩) :
    Spends site (meteredFoldr site f init visit rows) (rows.map fun a => 1 + units a).sum
      ⟨rows.foldr f init, rfl⟩ := by
  induction rows with
  | nil => exact spends_pure site rfl
  | cons a rest ih =>
    unfold meteredFoldr
    exact spends_bind (spends_tick site) (spends_bind (ih fun b member => each b (List.mem_cons_of_mem _ member))
      (spends_bind (each a List.mem_cons_self _) (spends_pure_eq site _ _) rfl) rfl)
      (by simp only [List.map_cons, List.sum_cons]; omega)

theorem spends_meteredFoldl (site : Occurrence) (f : β → α → β)
    {visit : (acc : β) → (a : α) → CheckM { result : β // result = f acc a }} (units : α → Nat)
    (init : β) (rows : List α) (each : ∀ a ∈ rows, ∀ acc, Spends site (visit acc a) (units a) ⟨f acc a, rfl⟩) :
    Spends site (meteredFoldl site f visit init rows) (rows.map fun a => 1 + units a).sum
      ⟨rows.foldl f init, rfl⟩ := by
  induction rows generalizing init with
  | nil => exact spends_pure site rfl
  | cons a rest ih =>
    unfold meteredFoldl
    exact spends_bind (spends_tick site) (spends_bind (each a List.mem_cons_self init)
      (spends_bind (ih _ fun b member => each b (List.mem_cons_of_mem _ member)) (spends_pure_eq site _ _) rfl)
      rfl) (by simp only [List.map_cons, List.sum_cons]; omega)

-- Equation lemmas realized here, for the modules that use them (ISS-0085).
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.findArrayFrom.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.meteredContains.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.CheckRule.mk.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.meteredBEq.congr_simp

end Concrete.Memory.SSARenamingCheck
