import Concrete.Interfaces.Contracts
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

/-- Reserve one unit per row before an opaque linear traversal. -/
def chargeRows (site : Occurrence) (rows : List α) : CheckM Unit := do
  for _ in rows do tick site

/-- Reserve the work of structural comparison before calling the existing
decision procedure. Instances account for variable-size fields; bounded leaves
need no additional reservation beyond the comparison tick. -/
class EqualityWork (α : Type) where
  charge : Occurrence → α → CheckM Unit

def chargeCount (site : Occurrence) (count : Nat) : CheckM Unit :=
  fun remaining =>
    if count ≤ remaining then .ok ((), remaining - count)
    else .error ⟨⟨``Validation.Checker.tick, 1⟩, site⟩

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

instance : EqualityWork Nat := ⟨fun _ _ => pure ()⟩
instance : EqualityWork UInt8 := ⟨fun _ _ => pure ()⟩
instance : EqualityWork Bool := ⟨fun _ _ => pure ()⟩
instance : EqualityWork PlaceId := ⟨fun _ _ => pure ()⟩
instance : EqualityWork BlockId := ⟨fun _ _ => pure ()⟩
instance : EqualityWork OperationCheck := ⟨fun _ _ => pure ()⟩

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
    | .ordinal _ => pure ()

instance : EqualityWork Origin where
  charge site origin := do
    EqualityWork.charge site origin.evidenceKey.relative.path
    match origin.evidenceKey.owner with
    | .function f => EqualityWork.charge site f
    | .declaration d => EqualityWork.charge site d
    | .constant c => EqualityWork.charge site (c.module, c.name)

instance : EqualityWork Occurrence :=
  ⟨fun site occ => EqualityWork.charge site occ.fn⟩

instance : EqualityWork Operator where
  charge site
    | .named name => EqualityWork.charge site name
    | .read | .arithmetic _ => pure ()

instance : EqualityWork CFGSite where
  charge site
    | .entryPrologue fn | .jumpEdge fn .. | .jumpArg fn .. | .branchCond fn ..
    | .branchYes fn .. | .branchYesArg fn .. | .branchNo fn .. | .branchNoArg fn ..
    | .returnVal fn .. | .instOperand fn .. => EqualityWork.charge site fn

instance : EqualityWork ConcreteSpec.STy := ⟨fun _ _ => pure ()⟩

instance : EqualityWork EarlyTy where
  charge site
    | .scalar _ => pure ()
    | .nominal d => EqualityWork.charge site d

instance {Ty : Type} {ty : Ty} : EqualityWork (SSAValue Ty ty) :=
  ⟨fun _ _ => pure ()⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (Place Ty ty) :=
  ⟨fun site p => EqualityWork.charge site p.path⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (Literal Ty ty) :=
  ⟨fun site literal => EqualityWork.charge site literal.encoding⟩

instance {Ty : Type} {ty : Ty} : EqualityWork (SSARead Ty (Literal Ty) ty) where
  charge site
    | .value _ => pure ()
    | .literal literal => EqualityWork.charge site literal

def meteredEq [DecidableEq α] [EqualityWork α] (site : Occurrence) (a b : α) :
    CheckM (Decidable (a = b)) := do
  tick site
  EqualityWork.charge site a
  EqualityWork.charge site b
  return inferInstance

def requireEq [DecidableEq α] [EqualityWork α] (rule : RuleId) (site : Occurrence)
    (a b : α) : CheckM (PLift (a = b)) := do
  match ← meteredEq site a b with
  | .isTrue same => return ⟨same⟩
  | .isFalse _ => reject rule site

def eachRow (site : Occurrence) (visit : α → CheckM Unit) (rows : List α) : CheckM Unit := do
  for row in rows do
    tick site
    visit row

def requireEmpty (rule : RuleId) (site : Occurrence) (rows : List α) :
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
  | .reg _ => pure ()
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

def meteredLookupIn {κ ι γ : Type} [DecidableEq κ] [EqualityWork κ] [DecidableEq ι] [EqualityWork ι]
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

def meteredErase {κ : Type} [DecidableEq κ] [EqualityWork κ] (site : Occurrence) (key : κ) :
    (rows : AList κ α) → CheckM { result : AList κ α // result = AList.erase rows key }
  | [] => pure ⟨[], rfl⟩
  | (candidate, value) :: rest => do
    let comparison ← meteredEq site candidate key
    let tail ← meteredErase site key rest
    match comparison with
    | .isTrue h => return ⟨tail.val, by simp [AList.erase, h, tail.property]⟩
    | .isFalse h => return ⟨(candidate, value) :: tail.val, by simp [AList.erase, h, tail.property]⟩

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
def checkDistinct {α : Type} [DecidableEq α] [EqualityWork α] (rule : RuleId) (site : Occurrence) :
    (keys : List α) → CheckM (PLift keys.Nodup)
  | [] => pure ⟨List.nodup_nil⟩
  | key :: keys => do
    let different ← requireEach (p := fun other => key ≠ other) site (fun other => do
      match ← meteredEq site key other with
      | .isTrue _ => reject rule site
      | .isFalse different => return ⟨different⟩) keys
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

/-- Check the two columns of a transfer one element at a time. -/
def requireColumnsEqual {α : Type} [DecidableEq α] [EqualityWork α] (elementRule lengthRule : RuleId) (site : Occurrence) :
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

def meteredParams (site : Occurrence) (types : List EarlyTy) (next : Nat) :
    CheckM { result // result = allocatedParams types next } := do
  chargeRows site types
  return ⟨allocatedParams types next, rfl⟩

def argsRows {Ty : Type} {F : Ty → Type} :
    {types : List Ty} → Args F types → List (Sigma F)
  | _, .nil => []
  | _, .cons head tail => ⟨_, head⟩ :: argsRows tail

private def takeMatchWith {M : Type → Type} [Monad M] {B : Type}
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

private abbrev Matching {A B : Type} (eligible : A → B → Bool)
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

def stripPrefix [DecidableEq α] [EqualityWork α] (rule : RuleId) (site : Occurrence) :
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

def requireAbsent [DecidableEq α] [EqualityWork α] (rule : RuleId) (site : Occurrence)
    (key : α) (rows : List α) : CheckM (PLift (key ∉ rows)) := do
  let present ← meteredContains site rows key
  let absent ← require rule site (present.val = false)
  return ⟨fun member => Bool.noConfusion (absent.down.symm.trans
    (present.property.trans (List.contains_iff_mem.mpr member)))⟩

private def meteredDedupLoop [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] (site : Occurrence) :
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

private def argumentEventsSpec {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → List (BindingEvent Ty)
  | _, .nil => []
  | _, .cons read rest => read.bindingEvents ++ argumentEventsSpec rest

private def argumentEvents {Ty : Type} {Lit : Ty → Type}
    (site : Occurrence) : {types : List Ty} → (args : Args (MemoryRead Ty Lit) types) →
    CheckM { events : List (BindingEvent Ty) // events = argumentEventsSpec args }
  | _, .nil => pure ⟨[], rfl⟩
  | _, .cons read rest => do
    tick site
    let tail ← argumentEvents site rest
    return ⟨read.bindingEvents ++ tail.val, by rw [tail.property]; rfl⟩

def instructionEvents {Ty : Type} {lang : LoweringLanguage Ty}
    (site : Occurrence) (isCopy : Ty → Bool) : (inst : MemoryInst lang) →
    CheckM { events : List (BindingEvent Ty) // events = inst.bindingEvents isCopy }
  | .op dst _ args _ _ => do
    let reads ← argumentEvents site args
    let events ← meteredAppend site (MemoryPlace.bindingWrites dst) reads.val
    return ⟨events.val, by
      rw [events.property, reads.property]
      simp only [MemoryInst.bindingEvents]
      congr 1
      rename_i opcode types ty operation checks addresses
      clear events reads operation checks addresses dst
      induction args with
      | nil => rfl
      | cons read rest ih =>
        change read.bindingEvents ++ argumentEventsSpec rest = _
        rw [ih]
        rfl⟩
  | .call _ dst args _ => do
    let reads ← meteredFlatMap site (fun p => p.2.bindingEvents) (fun _ => pure ⟨_, rfl⟩) args
    let events ← meteredAppend site (dst.toList.flatMap fun d => MemoryPlace.bindingWrites d.2) reads.val
    return ⟨events.val, by rw [events.property, reads.property]; rfl⟩
  | .destructure (ty := ty) src bindings => do
    let writes ← meteredFlatMap site (fun binding => MemoryPlace.bindingWrites binding.2.2)
      (fun _ => pure ⟨_, rfl⟩) bindings
    let read : MemoryRead Ty lang.literal ty := if isCopy ty then .copy src else .move src
    return ⟨read.bindingEvents ++ writes.val, by rw [writes.property]; rfl⟩
  | .bind dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .assign dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .addWithOverflow _ dst flag lhs rhs =>
    pure ⟨lhs.bindingEvents ++ rhs.bindingEvents ++
      MemoryPlace.bindingWrites dst ++ MemoryPlace.bindingWrites flag, rfl⟩
  | .beginLifetime _ => pure ⟨[], rfl⟩
  | .endLifetime root => pure ⟨[.forget root], rfl⟩

def terminatorEvents {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List (BindingEvent Ty)
  | .ret arg => arg.toList.flatMap (fun p => p.2.bindingEvents)
  | .branch test _ _ => test.bindingEvents
  | _ => []

-- Recover the components of the sealed specification by definitional equality.
-- The equations pin the decomposition without depending on generated private names.
structure BindingSpec (Ty : Type) (lang : LoweringLanguage Ty) where
  Node : Type
  nodeEq : DecidableEq Node
  block : BlockId → Node
  closure : List BindingRequirement → List Node
  reqs : MemoryGraph lang → (Ty → Bool) → List BlockId → PlaceId → Ty → List BindingRequirement
  facts : MemoryGraph lang → (Ty → Bool) → List (PlaceId × Ty)

def bindingSpec {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { spec : BindingSpec Ty lang // ∀ graph isCopy id,
      graph.incomingBindings isCopy id = (spec.facts graph isCopy).filter fun fact =>
        @List.contains spec.Node (@instBEqOfDecidableEq _ spec.nodeEq)
          (spec.closure (spec.reqs graph isCopy graph.bindingStarts fact.1 fact.2)) (spec.block id) } := by
  refine' ⟨⟨_, _, _, _, _, _⟩, _⟩
  rotate_left 6
  intro graph isCopy id
  dsimp [MemoryGraph.incomingBindings]
  rfl
abbrev BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.Node

instance : DecidableEq BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.nodeEq

instance : EqualityWork BindingNode := ⟨fun _ _ => pure ()⟩

def bindingBlock (id : BlockId) : BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.block id

private def chargeBindingEvent (site : Occurrence) (target : EarlyTy) :
    BindingEvent EarlyTy → CheckM Unit
  | .read _ ty | .write _ ty => do
    EqualityWork.charge site ty
    EqualityWork.charge site target
  | .forget _ => pure ()

private def chargeBlock {lang : LoweringLanguage EarlyTy} (site : Occurrence) (isCopy : EarlyTy → Bool)
    (target : EarlyTy) (block : MemoryBlock lang) : CheckM Unit := do
  eachRow site (fun (p : Sigma (MemoryPlace EarlyTy)) =>
    eachRow site (chargeBindingEvent site target) (MemoryPlace.bindingWrites p.2)) block.params
  eachRow site (fun op => do
    let events ← instructionEvents site isCopy op.instruction
    eachRow site (chargeBindingEvent site target) events.val) block.body
  eachRow site (chargeBindingEvent site target) (terminatorEvents block.ending)
  eachRow site (fun edge => eachRow site (fun (arg : Sigma (MemoryRead EarlyTy lang.literal)) =>
    eachRow site (chargeBindingEvent site target) arg.2.bindingEvents) edge.arguments) block.ending.successors

/-- Each scanned parameter or operand emits a bounded number of events.
Charge the fact and event types at the sites where binding scans compare them. -/
def bindingRequirementsMetered {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  chargeRows site roots
  let blocks ← meteredArrayRows site graph.blocks
  eachRow site (fun block => chargeBlock site isCopy ty block) blocks.val
  return ⟨(bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty, rfl⟩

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

theorem spec_pure (value : α) : ((pure value : WorkPlan α).spec ()) = value := rfl

def observe {expected : Option α}
    (plan : WorkPlan { result : Option α // result = expected }) :
    OptionT WorkPlan { result : α // expected = some result } :=
  OptionT.mk (Functor.map (fun observed =>
    observed.val.attach.map fun hit => ⟨hit.val, observed.property.symm.trans hit.property⟩) plan)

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

end Concrete.Memory.SSARenamingCheck
