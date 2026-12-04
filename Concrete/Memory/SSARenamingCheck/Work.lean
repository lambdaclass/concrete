import Concrete.Interfaces.Carriers
import Concrete.Validation.Checker

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {α β : Type}

structure CheckFailure where
  rule : RuleId
  site : Occurrence

abbrev CheckM := StateT Nat (Except CheckFailure)

def tick (site : Occurrence) : CheckM Unit :=
  Validation.Checker.tick ⟨⟨``Validation.Checker.tick, 1⟩, site⟩

def reject {α : Type} (rule : RuleId) (site : Occurrence) : CheckM α :=
  throw ⟨rule, site⟩

/-- Test a decidable obligation after spending its budget unit. The evidence
is erased at runtime and is available directly to callers' soundness proofs. -/
def require (rule : RuleId) (site : Occurrence) (p : Prop) [Decidable p] :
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

def requireAll {p : α → Prop} (rule : RuleId) (site : Occurrence)
    [∀ a, Decidable (p a)] (rows : List α) : CheckM (PLift (∀ a ∈ rows, p a)) :=
  requireEach site (fun a => require rule site (p a)) rows

/-- Reserve one unit per row before an opaque linear traversal. -/
def chargeRows (site : Occurrence) (rows : List α) : CheckM Unit := do
  for _ in rows do tick site

/-- Search the table once, retaining the specification equation as erased evidence. -/
def meteredLookup {κ : Type} [DecidableEq κ] (site : Occurrence) (key : κ) :
    (rows : AList κ α) → CheckM { result : Option α // result = AList.lookup rows key }
  | [] => pure ⟨none, rfl⟩
  | (candidate, value) :: rest => do
    tick site
    if h : candidate = key then
      return ⟨some value, by simp [AList.lookup, h]⟩
    else
      let tail ← meteredLookup site key rest
      return ⟨tail.val, by simp [AList.lookup, h, tail.property]⟩

def meteredLookupIn {κ ι γ : Type} [DecidableEq κ] [DecidableEq ι]
    (site : Occurrence) (outer : κ) (inner : ι) (rows : AList κ γ)
    (select : γ → AList ι α) :
    CheckM { result : Option α //
      result = (AList.lookup rows outer).bind fun row => AList.lookup (select row) inner } := do
  let row ← meteredLookup site outer rows
  match found : row.val with
  | none => return ⟨none, by rw [← row.property, found]; rfl⟩
  | some value =>
    let entry ← meteredLookup site inner (select value)
    return ⟨entry.val, by rw [← row.property, found]; exact entry.property⟩

def meteredErase {κ : Type} [DecidableEq κ] (site : Occurrence) (key : κ) :
    (rows : AList κ α) → CheckM { result : AList κ α // result = AList.erase rows key }
  | [] => pure ⟨[], rfl⟩
  | (candidate, value) :: rest => do
    tick site
    let tail ← meteredErase site key rest
    if h : candidate = key then
      return ⟨tail.val, by simp [AList.erase, h, tail.property]⟩
    else
      return ⟨(candidate, value) :: tail.val, by simp [AList.erase, h, tail.property]⟩

private def findArrayFrom (site : Occurrence) (accepts : α → Bool) (rows : Array α)
    (index : Nat) :
    CheckM { result : Option α // result = (rows.toList.drop index).find? accepts } := do
  if h : index < rows.size then
    tick site
    have split : rows.toList.drop index = rows[index] :: rows.toList.drop (index + 1) :=
      List.drop_eq_getElem_cons h
    if found : accepts rows[index] then
      return ⟨some rows[index], by simp [split, found]⟩
    else
      let tail ← findArrayFrom site accepts rows (index + 1)
      return ⟨tail.val, by simp [split, found, tail.property]⟩
  else
    return ⟨none, by rw [List.drop_eq_nil_iff.mpr (Nat.le_of_not_gt h)]; rfl⟩
termination_by rows.size - index

def meteredArrayFind (site : Occurrence) (accepts : α → Bool) (rows : Array α) :
    CheckM { result : Option α // result = rows.find? accepts } := do
  let result ← findArrayFrom site accepts rows 0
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

def requireSome (rule : RuleId) (site : Occurrence) {expected : Option α}
    (observed : { result : Option α // result = expected }) :
    CheckM { result : α // expected = some result } := do
  tick site
  match found : observed.val with
  | none => reject rule site
  | some value => return ⟨value, observed.property.symm.trans found⟩

/-- Check each pair of keys at most once. -/
def checkDistinct {α : Type} [DecidableEq α] (rule : RuleId) (site : Occurrence) :
    (keys : List α) → CheckM (PLift keys.Nodup)
  | [] => pure ⟨List.nodup_nil⟩
  | key :: keys => do
    let different ← requireAll (p := fun other => key ≠ other) rule site keys
    let distinct ← checkDistinct rule site keys
    return ⟨List.nodup_cons.mpr ⟨fun h => different.down key h rfl, distinct.down⟩⟩

def requireListEqual (rule : RuleId) (site : Occurrence)
    (compare : (a b : α) → CheckM (PLift (a = b))) :
    (left right : List α) → CheckM (PLift (left = right))
  | [], [] => pure ⟨rfl⟩
  | a :: as, b :: bs => do
    tick site
    let head ← compare a b
    let tail ← requireListEqual rule site compare as bs
    return ⟨by rw [head.down, tail.down]⟩
  | _, _ => reject rule site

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

def meteredContains [BEq α] (site : Occurrence) (rows : List α) (key : α) :
    CheckM { result : Bool // result = rows.contains key } := do
  let result ← meteredAny site (key == ·) (fun _ => pure ⟨_, rfl⟩) rows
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

def meteredEraseFirst [DecidableEq α] (site : Occurrence) (key : α) :
    (rows : List α) → CheckM { result : List α // result = rows.erase key }
  | [] => pure ⟨[], rfl⟩
  | row :: rest => do
    tick site
    if h : row = key then
      return ⟨rest, by simp [h]⟩
    else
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

def meteredFind (site : Occurrence) (accepts : α → Bool) :
    (rows : List α) → CheckM { result : Option α // result = rows.find? accepts }
  | [] => pure ⟨none, rfl⟩
  | row :: rest => do
    tick site
    if found : accepts row then
      return ⟨some row, by simp [found]⟩
    else
      let tail ← meteredFind site accepts rest
      return ⟨tail.val, by simp [found, tail.property]⟩

def meteredListEq [DecidableEq α] (site : Occurrence) :
    (left right : List α) → CheckM { result : Bool // result = decide (left = right) }
  | [], [] => pure ⟨true, rfl⟩
  | [], _ :: _ | _ :: _, [] => pure ⟨false, rfl⟩
  | a :: as, b :: bs => do
    tick site
    if same : a = b then
      let tail ← meteredListEq site as bs
      return ⟨tail.val, by simp [tail.property, same]⟩
    else return ⟨false, by simp [same]⟩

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

def requireAbsent [DecidableEq α] (rule : RuleId) (site : Occurrence)
    (key : α) (rows : List α) : CheckM (PLift (key ∉ rows)) := do
  let present ← meteredContains site rows key
  let absent ← require rule site (present.val = false)
  return ⟨fun member => Bool.noConfusion (absent.down.symm.trans
    (present.property.trans (List.contains_iff_mem.mpr member)))⟩

private def meteredDedupLoop [BEq α] (site : Occurrence) :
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

def meteredDedup [BEq α] (site : Occurrence) (rows : List α) :
    CheckM { result : List α // result = rows.eraseDups } :=
  meteredDedupLoop site rows []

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

def observe {expected : Option α}
    (plan : WorkPlan { result : Option α // result = expected }) :
    OptionT WorkPlan { result : α // expected = some result } :=
  OptionT.mk (Functor.map (fun observed =>
    observed.val.attach.map fun hit => ⟨hit.val, observed.property.symm.trans hit.property⟩) plan)

def length (site : Occurrence) (rows : List α) : WorkPlan { result : Nat // result = rows.length } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredLength site rows
    return ⟨found, Subtype.ext found.property⟩⟩

def arrayFind (site : Occurrence) (accepts : α → Bool) (rows : Array α) :
    WorkPlan { result : Option α // result = rows.find? accepts } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredArrayFind site accepts rows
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

def listEq [DecidableEq α] (site : Occurrence) (left right : List α) :
    WorkPlan { result : Bool // result = decide (left = right) } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredListEq site left right
    return ⟨found, Subtype.ext found.property⟩⟩

def zipIdx (site : Occurrence) (rows : List α) :
    WorkPlan { result : List (α × Nat) // result = rows.zipIdx } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredZipIdx site rows 0
    return ⟨found, Subtype.ext found.property⟩⟩

def find (site : Occurrence) (accepts : α → Bool) (rows : List α) :
    WorkPlan { result : Option α // result = rows.find? accepts } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredFind site accepts rows
    return ⟨found, Subtype.ext found.property⟩⟩

def get (site : Occurrence) (rows : List α) (index : Nat) :
    WorkPlan { result : Option α // result = rows[index]? } :=
  ⟨fun () => ⟨_, rfl⟩, do
    let found ← meteredGet site rows index
    return ⟨found, Subtype.ext found.property⟩⟩

end WorkPlan

end Concrete.Memory.SSARenamingCheck
