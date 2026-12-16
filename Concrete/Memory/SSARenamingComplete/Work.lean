import Concrete.Memory.SSARenamingCheck.Work

/-!
# Success of a metered check

`Passes check post`: given the work it needs (`CheckM.needs`), `check` succeeds with a value
satisfying `post`. The budget does not appear: `Passes` composes through `bind` (`Passes.bind`), and
`Passes.accepts` turns it into the statement about budgets. The lemmas here say when each metered
combinator of `SSARenamingCheck.Work` passes. One that only traverses passes always; one that
requires something passes when it holds.

Most combinators return a value pinned by an equation in its type, so `post` says nothing
(`Passes.total`) and the caller reads the equation.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {α β γ : Type}

/-- `check` needs a definite amount of work and then succeeds with a value satisfying `post`. -/
def Passes (check : CheckM α) (post : α → Prop := fun _ => True) : Prop :=
  ∃ units value, Meters check.run units (.ok value) ∧ post value

/-- A check that passes gives no refusal, whatever work it is measured to need. -/
theorem Passes.accepts {check : CheckM α} {post : α → Prop} (passes : Passes check post)
    {units : Nat} {out : Except CheckFailure α} (needs : Meters check.run units out) :
    ∃ value, out = .ok value ∧ post value := by
  obtain ⟨_, value, needs', holds⟩ := passes
  exact ⟨value, (needs.unique needs').2, holds⟩

theorem Passes.mono {check : CheckM α} {post weaker : α → Prop} (passes : Passes check post)
    (imp : ∀ a, post a → weaker a) : Passes check weaker :=
  let ⟨units, value, needs, holds⟩ := passes
  ⟨units, value, needs, imp _ holds⟩

theorem Passes.total {check : CheckM α} {post : α → Prop} (passes : Passes check post) : Passes check :=
  passes.mono fun _ _ => trivial

theorem Passes.pure {a : α} {post : α → Prop} (holds : post a) : Passes (Pure.pure a : CheckM α) post :=
  ⟨0, a, ⟨fun _ _ => rfl, nofun, nofun⟩, holds⟩

theorem Passes.bind {first : CheckM α} {next : α → CheckM β} {mid : α → Prop} {post : β → Prop}
    (head : Passes first mid) (tail : ∀ a, mid a → Passes (next a) post) : Passes (first >>= next) post := by
  obtain ⟨units, a, ⟨enough, short, -⟩, holds⟩ := head
  obtain ⟨more, b, ⟨enough', short', -⟩, holds'⟩ := tail a holds
  refine ⟨units + more, b, ⟨fun budget paid => ?_, fun budget under => ?_, nofun⟩, holds'⟩
  · rw [CheckM.run_bind, enough budget (by omega)]
    exact (enough' _ (by omega)).trans (by rw [Nat.sub_sub])
  · rw [CheckM.run_bind]
    by_cases paid : units ≤ budget
    · rw [enough budget paid]
      exact short' _ (by omega)
    · obtain ⟨site, stopped⟩ := short budget (Nat.lt_of_not_le paid)
      exact ⟨site, by rw [stopped]⟩

/-- `bind` when the head always passes and its value's type says all there is to know. -/
theorem Passes.seq {first : CheckM α} {next : α → CheckM β} {post : β → Prop}
    (head : Passes first) (tail : ∀ a, Passes (next a) post) : Passes (first >>= next) post :=
  head.bind fun a _ => tail a

theorem Spends.passes {site : Occurrence} {check : CheckM α} {units : Nat} {value : α}
    (spends : Spends site check units value) : Passes check (· = value) :=
  ⟨units, value, ⟨fun budget paid => (spends budget).trans (ite_eq_left paid),
    fun budget under => ⟨site, (spends budget).trans (ite_eq_right (Nat.not_le_of_lt under))⟩, nofun⟩, rfl⟩

section Charges

variable (site : Occurrence)

theorem passes_tick : Passes (tick site) := (spends_tick site).passes.total

theorem passes_chargeCount (count : Nat) : Passes (chargeCount site count) :=
  (spends_chargeCount site count).passes.total

theorem passes_chargeRows (rows : List α) : Passes (chargeRows site rows) :=
  (spends_chargeRows site rows).passes.total

theorem passes_chargeNat (n : Nat) : Passes (chargeNat site n) := passes_chargeCount site _

theorem passes_forIn {step : α → Unit → CheckM (ForInStep Unit)} {rows : List α}
    (each : ∀ row ∈ rows, Passes (step row ()) (.yield () = ·)) : Passes (forIn rows () step) := by
  induction rows with
  | nil => exact .pure trivial
  | cons row rows ih =>
    rw [List.forIn_cons]
    refine (each row (.head _)).bind fun next same => ?_
    subst same
    exact ih fun r member => each r (.tail _ member)

theorem passes_eachRow {visit : α → CheckM Unit} {rows : List α}
    (each : ∀ row ∈ rows, Passes (visit row)) : Passes (eachRow site visit rows) :=
  (passes_forIn fun row member => (passes_tick site).seq fun _ => (each row member).seq fun _ => .pure rfl).seq
    fun _ => .pure trivial

end Charges

/-! ## Equality charges

An `EqualityWork` instance is a check, so its type allows it to refuse. `ChargesOnly` says it does
not. -/

/-- Charging for a comparison never refuses. -/
class ChargesOnly (α : Type) [EqualityWork α] : Prop where
  passes : ∀ site (a : α), Passes (EqualityWork.charge site a)

section Instances

open ChargesOnly (passes)

instance [EqualityWork α] [ChargesOnly α] : ChargesOnly (List α) where
  passes site _ := (passes_forIn fun row _ => (passes_tick site).seq fun _ => (passes site row).seq fun _ => .pure rfl).seq
    fun _ => .pure trivial

instance [EqualityWork α] [ChargesOnly α] : ChargesOnly (Option α) where
  passes site
    | none => .pure trivial
    | some a => passes site a

instance [EqualityWork α] [EqualityWork β] [ChargesOnly α] [ChargesOnly β] : ChargesOnly (α × β) where
  passes site row := (passes site row.1).seq fun _ => passes site row.2

instance {κ : Type} {value : κ → Type} [EqualityWork κ] [∀ k, EqualityWork (value k)] [ChargesOnly κ]
    [∀ k, ChargesOnly (value k)] : ChargesOnly (Sigma value) where
  passes site row := (passes site row.1).seq fun _ => passes site row.2

instance : ChargesOnly Nat := ⟨passes_chargeNat⟩
instance : ChargesOnly UInt8 := ⟨fun _ _ => .pure trivial⟩
instance : ChargesOnly Bool := ⟨fun _ _ => .pure trivial⟩
instance : ChargesOnly PlaceId := ⟨fun site p => passes_chargeNat site p.id⟩
instance : ChargesOnly BlockId := ⟨fun site b => passes_chargeNat site b.id⟩
instance : ChargesOnly OperationCheck := ⟨fun site c => passes_chargeNat site c.discriminator⟩
instance : ChargesOnly ConcreteSpec.Name := ⟨fun site _ => passes_chargeCount site _⟩

instance : ChargesOnly ModuleId where
  passes site m := (passes site m.package.name).seq fun _ =>
    (passes site m.package.version.token).seq fun _ => passes site m.path

instance : ChargesOnly FnId := ⟨fun site f => passes site (f.module, f.name)⟩
instance : ChargesOnly DeclId := ⟨fun site d => passes site (d.module, d.name)⟩

instance : ChargesOnly FieldId where
  passes site
    | ⟨.struct d, name⟩ => (passes site name).seq fun _ => passes site d
    | ⟨.variant v, name⟩ => (passes site name).seq fun _ => passes site (v.decl, v.name)

instance : ChargesOnly KeySegment where
  passes site
    | ⟨_, .named name⟩ | ⟨_, .pinned name⟩ => passes site name
    | ⟨_, .ordinal index⟩ => passes_chargeNat site index

instance : ChargesOnly Origin where
  passes site origin := by
    obtain ⟨op, span, owner, path⟩ := origin
    refine (passes_chargeNat site _).seq fun _ => (passes_chargeNat site _).seq fun _ =>
      (passes_chargeNat site _).seq fun _ => (passes_chargeNat site _).seq fun _ =>
      (passes_chargeNat site _).seq fun _ => (passes_chargeNat site _).seq fun _ =>
      (passes site path.path).seq fun _ => ?_
    cases owner with
    | function f => exact passes site f
    | declaration d => exact passes site d
    | constant c => exact passes site (c.module, c.name)

instance : ChargesOnly Occurrence where
  passes site
    | ⟨fn, block, slot⟩ => (passes site fn).seq fun _ => (passes site block).seq fun _ => by
      cases slot with
      | trap => exact .pure trivial
      | _ index => exact passes_chargeNat site index

instance : ChargesOnly Operator where
  passes site
    | .named name => passes site name
    | .read | .arithmetic _ => .pure trivial

instance : ChargesOnly CFGSite where
  passes site
    | .entryPrologue fn => passes site fn
    | .branchCond fn source | .returnVal fn source => passes site (fn, source)
    | .jumpEdge fn source target | .branchYes fn source target | .branchNo fn source target =>
      passes site (fn, source, target)
    | .jumpArg fn source target index | .branchYesArg fn source target index
    | .branchNoArg fn source target index => passes site (fn, source, target, index)
    | .instOperand fn source inst operand => passes site (fn, source, inst, operand)

instance : ChargesOnly EarlyTy where
  passes site
    | .scalar _ => .pure trivial
    | .nominal d => passes site d

instance {Ty : Type} {ty : Ty} : ChargesOnly (SSAValue Ty ty) := ⟨fun site v => passes_chargeNat site v.id⟩

instance {Ty : Type} {ty : Ty} : ChargesOnly (Place Ty ty) := ⟨fun site p => passes site (p.root, p.path)⟩

instance {Ty : Type} {ty : Ty} : ChargesOnly (Literal Ty ty) := ⟨fun site l => passes site l.encoding⟩

instance {Ty : Type} {ty : Ty} : ChargesOnly (SSARead Ty (Literal Ty) ty) where
  passes site
    | .value v => passes site v
    | .literal l => passes site l

end Instances

/-! ## Requirements -/

section Requirements

variable (site : Occurrence) {rule : CheckRule}

theorem passes_require {p : Prop} [Decidable p] (holds : p) : Passes (require rule site p) := by
  refine (passes_tick site).seq fun _ => ?_
  rw [dite_eq_left holds]
  exact .pure trivial

theorem passes_requireEach {p : α → Prop} {check : (a : α) → CheckM (PLift (p a))} :
    {rows : List α} → (∀ a ∈ rows, Passes (check a)) → Passes (requireEach site check rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (passes_requireEach fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_meteredEq [DecidableEq α] [EqualityWork α] [ChargesOnly α] (a b : α) :
    Passes (meteredEq site a b) :=
  (passes_tick site).seq fun _ => (ChargesOnly.passes site a).seq fun _ =>
    (ChargesOnly.passes site b).seq fun _ => .pure trivial

theorem passes_meteredBEq [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] [ChargesOnly α] (a b : α) :
    Passes (meteredBEq site a b) :=
  (passes_meteredEq site a b).seq fun d => by cases d <;> exact .pure trivial

theorem passes_requireEq [DecidableEq α] [EqualityWork α] [ChargesOnly α] {a b : α} (same : a = b) :
    Passes (requireEq rule site a b) :=
  (passes_meteredEq site a b).seq fun
    | .isTrue _ => .pure trivial
    | .isFalse different => (different same).elim

theorem passes_requireEmpty {rows : List α} (empty : rows = []) : Passes (requireEmpty rule site rows) :=
  (passes_require site (by rw [empty]; rfl)).seq fun _ => .pure trivial

theorem passes_requireSome {expected : Option α} (observed : { result : Option α // result = expected })
    {a : α} (found : expected = some a) : Passes (requireSome rule site observed) (·.val = a) := by
  refine (passes_tick site).seq fun _ => ?_
  split
  · next none => cases none.symm.trans (observed.property.trans found)
  · next value some => exact .pure (Option.some.inj (some.symm.trans (observed.property.trans found)))

theorem passes_checkDistinctSmall [DecidableEq α] [EqualityWork α] [ChargesOnly α] :
    {keys : List α} → keys.Nodup → Passes (checkDistinctSmall rule site keys)
  | [], _ => .pure trivial
  | key :: _, distinct => by
    obtain ⟨absent, rest⟩ := List.nodup_cons.mp distinct
    refine (passes_requireEach site fun other member => (passes_meteredEq site key other).seq fun
      | .isTrue same => (absent (same ▸ member)).elim
      | .isFalse _ => .pure trivial).seq fun _ => ?_
    exact (passes_checkDistinctSmall rest).seq fun _ => .pure trivial

theorem passes_requireColumnsEqual [DecidableEq α] [EqualityWork α] [ChargesOnly α] {element length : CheckRule} :
    (rows : List α) → Passes (requireColumnsEqual element length site rows rows)
  | [] => .pure trivial
  | _ :: rows => (passes_requireEq site rfl).seq fun _ => (passes_requireColumnsEqual rows).seq fun _ =>
      .pure trivial

theorem passes_requireRowEqual {key : (a b : α) → CheckM (PLift (a = b))}
    {value : (a b : β) → CheckM (PLift (a = b))} {row : α × β} (keys : Passes (key row.1 row.1))
    (values : Passes (value row.2 row.2)) : Passes (requireRowEqual key value row row) :=
  keys.seq fun _ => values.seq fun _ => .pure trivial

theorem passes_stripPrefix [DecidableEq α] [EqualityWork α] [ChargesOnly α] :
    (wanted rest : List α) → Passes (stripPrefix rule site wanted (wanted ++ rest)) (·.val = rest)
  | [], _ => .pure rfl
  | _ :: wanted, rest => (passes_requireEq site rfl).seq fun _ =>
      (passes_stripPrefix wanted rest).bind fun _ same => .pure same

theorem passes_requireListEqual {compare : (a b : α) → CheckM (PLift (a = b))} {left right : List α}
    (same : left = right) (each : ∀ a ∈ left, Passes (compare a a)) :
    Passes (requireListEqual rule site compare left right) := by
  subst same
  induction left with
  | nil => exact .pure trivial
  | cons a rows ih =>
    rw [requireListEqual_cons]
    exact (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (ih fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

end Requirements

/-! ## Traversals -/

section Traversals

variable (site : Occurrence)

theorem passes_reverseRows (rows : List α) : Passes (reverseRows site rows) :=
  (passes_chargeRows site rows).seq fun _ => .pure trivial

theorem passes_prependReversed (rows tail : List α) : Passes (prependReversed site rows tail) :=
  (passes_chargeRows site rows).seq fun _ => .pure trivial

theorem passes_meteredDisjoint {Ty : Type} {a b : Ty} (left : SSADest Ty a) (right : SSADest Ty b) :
    Passes (meteredDisjoint site left right) := by
  refine (passes_tick site).seq fun _ => ?_
  cases left <;> cases right <;>
    exact (ChargesOnly.passes site _).seq fun _ => (ChargesOnly.passes site _).seq fun _ => .pure trivial

theorem passes_meteredLookup {κ : Type} [DecidableEq κ] [EqualityWork κ] [ChargesOnly κ] (key : κ) :
    (rows : AList κ α) → Passes (meteredLookup site key rows)
  | [] => .pure trivial
  | (candidate, _) :: rest => (passes_meteredEq site candidate key).seq fun
    | .isTrue _ => .pure trivial
    | .isFalse _ => (passes_meteredLookup key rest).seq fun _ => .pure trivial

theorem passes_meteredErase {κ : Type} [DecidableEq κ] [EqualityWork κ] [ChargesOnly κ] (key : κ) :
    (rows : AList κ α) → Passes (meteredErase site key rows)
  | [] => .pure trivial
  | (candidate, _) :: rest => (passes_meteredEq site candidate key).seq fun d =>
      (passes_meteredErase key rest).seq fun _ => by cases d <;> exact .pure trivial

theorem passes_meteredArrayRows (rows : Array α) : Passes (meteredArrayRows site rows) :=
  (spends_meteredArrayRows site rows).passes.total

theorem passes_meteredAny {p : α → Bool} {test : (a : α) → CheckM { result : Bool // result = p a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (test a)) → Passes (meteredAny site p test rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun found => by
      split
      · exact .pure trivial
      · exact (passes_meteredAny fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_meteredAll {p : α → Bool} {test : (a : α) → CheckM { result : Bool // result = p a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (test a)) → Passes (meteredAll site p test rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun found => by
      split
      · exact .pure trivial
      · exact (passes_meteredAll fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_meteredAppend (left right : List α) : Passes (meteredAppend site right left) :=
  (spends_meteredAppend site right left).passes.total

theorem passes_meteredContains [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] [ChargesOnly α]
    (rows : List α) (key : α) : Passes (meteredContains site rows key) :=
  (passes_meteredAny site fun row _ => (passes_meteredEq site key row).seq fun d => by
    cases d <;> exact .pure trivial).seq fun _ => .pure trivial

theorem passes_meteredFilter {p : α → Bool} {test : (a : α) → CheckM { result : Bool // result = p a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (test a)) → Passes (meteredFilter site p test rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (passes_meteredFilter fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_meteredMap {f : α → β} {visit : (a : α) → CheckM { result : β // result = f a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (visit a)) → Passes (meteredMap site f visit rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (passes_meteredMap fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_mapRows (f : α → β) (rows : List α) : Passes (mapRows site f rows) :=
  passes_meteredMap site fun _ _ => .pure trivial

theorem passes_meteredSucc (n : Nat) : Passes (meteredSucc site n) :=
  (passes_chargeNat site n).seq fun _ => .pure trivial

theorem passes_meteredParams : (types : List EarlyTy) → (next : Nat) → Passes (meteredParams site types next)
  | [], _ => .pure trivial
  | _ :: rest, next => (passes_tick site).seq fun _ => (passes_meteredSucc site next).seq fun _ =>
      (passes_meteredParams rest _).seq fun _ => .pure trivial

theorem passes_meteredArgsRows {Ty : Type} {F : Ty → Type} :
    {types : List Ty} → (args : Args F types) → Passes (meteredArgsRows site args)
  | _, .nil => .pure trivial
  | _, .cons _ tail => (passes_tick site).seq fun _ => (passes_meteredArgsRows tail).seq fun _ => .pure trivial

theorem passes_dropRows (rows : List α) (count : Nat) : Passes (dropRows site rows count) :=
  (passes_chargeCount site count).seq fun _ => .pure trivial

theorem passes_meteredFilterMapWith {f : α → Option β}
    {visit : (a : α) → CheckM { result : Option β // result = f a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (visit a)) → Passes (meteredFilterMapWith site f visit rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (passes_meteredFilterMapWith fun b member => each b (.tail _ member)).seq fun _ => by
        split <;> exact .pure trivial

theorem passes_meteredFilterMap (f : α → Option β) (rows : List α) : Passes (meteredFilterMap site f rows) :=
  passes_meteredFilterMapWith site fun _ _ => .pure trivial

theorem passes_meteredFlatMap {f : α → List β} {visit : (a : α) → CheckM { result : List β // result = f a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (visit a)) → Passes (meteredFlatMap site f visit rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ =>
      (passes_meteredFlatMap fun b member => each b (.tail _ member)).seq fun _ =>
      (passes_meteredAppend site _ _).seq fun _ => .pure trivial

theorem passes_meteredOpDefs {Ty : Type} {lang : LoweringLanguage Ty} (op : SSAOp lang) :
    Passes (meteredOpDefs site op) := by
  cases op with
  | located _ inst =>
    cases inst with
    | destructure => exact passes_meteredFlatMap site fun _ _ => .pure trivial
    | addWithOverflow => exact passes_meteredAppend site _ _
    | call _ dst => cases dst <;> exact .pure trivial
    | _ => exact .pure trivial
  | synthetic _ inst => cases inst <;> exact .pure trivial

theorem passes_meteredLength : (rows : List α) → Passes (meteredLength site rows)
  | [] => .pure trivial
  | _ :: rest => (passes_tick site).seq fun _ => (passes_meteredLength rest).seq fun _ => .pure trivial

theorem passes_meteredGet : (rows : List α) → (index : Nat) → Passes (meteredGet site rows index)
  | [], _ => .pure trivial
  | _ :: _, 0 => (passes_tick site).seq fun _ => .pure trivial
  | _ :: rest, index + 1 => (passes_tick site).seq fun _ => (passes_meteredGet rest index).seq fun _ =>
      .pure trivial

theorem passes_meteredFindWith {accepts : α → Bool}
    {test : (a : α) → CheckM { result : Bool // result = accepts a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (test a)) → Passes (meteredFindWith site accepts test rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ => by
      split
      · exact .pure trivial
      · exact (passes_meteredFindWith fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_attachRows (rows : List α) : Passes (attachRows site rows) :=
  (passes_chargeRows site rows).seq fun _ => .pure trivial

theorem passes_meteredListEq [DecidableEq α] [EqualityWork α] [ChargesOnly α] :
    (left right : List α) → Passes (meteredListEq site left right)
  | [], [] | [], _ :: _ | _ :: _, [] => .pure trivial
  | a :: as, b :: bs => (passes_meteredEq site a b).seq fun
    | .isTrue _ => (passes_meteredListEq as bs).seq fun _ => .pure trivial
    | .isFalse _ => .pure trivial

theorem passes_meteredZipIdx : (rows : List α) → (index : Nat) → Passes (meteredZipIdx site rows index)
  | [], _ => .pure trivial
  | _ :: rest, index => (passes_tick site).seq fun _ => (passes_meteredZipIdx rest (index + 1)).seq fun _ =>
      .pure trivial

theorem passes_meteredFilterMapOption {f : α → Option (Option β)}
    {visit : (a : α) → CheckM { result : Option (Option β) // result = f a }} :
    {rows : List α} → (∀ a ∈ rows, Passes (visit a)) → Passes (meteredFilterMapOption site f visit rows)
  | [], _ => .pure trivial
  | a :: _, each => (passes_tick site).seq fun _ => (each a (.head _)).seq fun _ => by
      split
      · exact .pure trivial
      · exact (passes_meteredFilterMapOption fun b member => each b (.tail _ member)).seq fun _ => .pure trivial

theorem passes_requireAbsent [DecidableEq α] [EqualityWork α] [ChargesOnly α] {rule : CheckRule} {key : α}
    {rows : List α} (absent : key ∉ rows) : Passes (requireAbsent rule site key rows) :=
  (passes_meteredContains site rows key).seq fun present =>
    (passes_require site (present.property.trans (Bool.eq_false_iff.mpr fun h =>
      absent (List.contains_iff_mem.mp h)))).seq fun _ => .pure trivial

private theorem passes_findArrayFrom {accepts : α → Bool} {test : (a : α) → CheckM { ok // ok = accepts a }}
    (each : ∀ a, Passes (test a)) (rows : Array α) (index : Nat) :
    Passes (findArrayFrom site accepts test rows index) := by
  rw [findArrayFrom]
  split
  · refine (passes_tick site).seq fun _ => (each _).seq fun _ => ?_
    split
    · exact .pure trivial
    · exact (passes_findArrayFrom each rows (index + 1)).seq fun _ => .pure trivial
  · exact .pure trivial
termination_by rows.size - index

theorem passes_meteredArrayFind {accepts : α → Bool} {test : (a : α) → CheckM { ok // ok = accepts a }}
    (each : ∀ a, Passes (test a)) (rows : Array α) : Passes (meteredArrayFind site accepts test rows) :=
  (passes_findArrayFrom site each rows 0).seq fun _ => .pure trivial

private theorem passes_meteredDedupLoop [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] [ChargesOnly α] :
    (rows seen : List α) → Passes (meteredDedupLoop site rows seen)
  | [], seen => (passes_chargeRows site seen).seq fun _ => .pure trivial
  | row :: rest, seen => (passes_tick site).seq fun _ => (passes_meteredContains site seen row).seq fun _ =>
      (passes_meteredDedupLoop rest _).seq fun _ => .pure trivial

theorem passes_meteredDedup [BEq α] [LawfulBEq α] [DecidableEq α] [EqualityWork α] [ChargesOnly α]
    (rows : List α) : Passes (meteredDedup site rows) :=
  passes_meteredDedupLoop site rows []

end Traversals

/-! ## Greedy matching

`matchAllWith` gives each source the first eligible target left. When eligibility is equality of a key,
it finds a full matching whenever the sources' keys are the targets' keys in some order. -/

section Matching

variable {A B K : Type} {eligible : A → B → Bool}

private theorem passes_takeMatchWith {accepts : B → Bool} {compare : (b : B) → CheckM { ok : Bool // ok = accepts b }}
    (compares : ∀ b, Passes (compare b)) :
    (rows : List B) → Passes (takeMatchWith accepts compare rows) fun hit => (∃ b ∈ rows, accepts b = true) → hit.isSome
  | [] => .pure fun ⟨_, member, _⟩ => nomatch member
  | row :: rest => (compares row).seq fun decision => by
    split
    · exact .pure fun _ => rfl
    · next refused =>
      refine (passes_takeMatchWith compares rest).bind fun hit found => .pure fun ⟨b, member, ok⟩ => ?_
      rw [Option.isSome_map]
      rcases List.mem_cons.mp member with rfl | member
      · exact (refused (decision.property.trans ok)).elim
      · exact found ⟨b, member, ok⟩

theorem passes_matchAllWith {visit : CheckM Unit} {compare : (a : A) → (b : B) → CheckM { ok : Bool // ok = eligible a b }}
    (visits : Passes visit) (compares : ∀ a b, Passes (compare a b)) (source : A → K) (target : B → K) :
    (sources : List A) → (targets : List B) →
    (∀ a ∈ sources, ∀ b ∈ targets, eligible a b = true ↔ source a = target b) →
    (sources.map source).Perm (targets.map target) →
    Passes (matchAllWith visit eligible compare sources targets) (·.isSome)
  | [], [], _, _ => .pure rfl
  | [], _ :: _, _, keys => nomatch keys.length_eq
  | a :: sources, targets, same, keys => visits.seq fun _ => by
    refine (passes_takeMatchWith (compares a) targets).bind fun hit found => ?_
    obtain ⟨b, member, key⟩ := List.mem_map.mp (keys.mem_iff.mp (.head _))
    obtain ⟨⟨⟨chosen, rest⟩, accepted, perm⟩, rfl⟩ :=
      Option.isSome_iff_exists.mp (found ⟨b, member, (same a (.head _) b member).mpr key.symm⟩)
    have inTargets : ∀ b ∈ chosen :: rest, b ∈ targets := fun _ m => perm.mem_iff.mpr m
    have head : source a = target chosen := (same a (.head _) chosen (inTargets _ (.head _))).mp accepted
    have tail : (sources.map source).Perm (rest.map target) := by
      have all := keys.trans (perm.map target)
      rw [List.map_cons, List.map_cons, head] at all
      exact all.cons_inv
    exact (passes_matchAllWith visits compares source target sources rest
      (fun a m b m' => same a (.tail _ m) b (inTargets b (.tail _ m'))) tail).bind fun out some =>
        .pure (by rw [Option.isSome_map]; exact some)

end Matching

/-! ## Work plans -/

/-- The budgeted run of a plan never refuses. Its value is the plan's `spec`, by its type. -/
def WorkPlan.Runs (plan : WorkPlan α) : Prop := Passes plan.run

namespace WorkPlan

variable (site : Occurrence)

theorem Runs.pure (a : α) : (Pure.pure a : WorkPlan α).Runs := Passes.pure trivial

theorem Runs.bind {first : WorkPlan α} {next : α → WorkPlan β} (head : first.Runs) (tail : ∀ a, (next a).Runs) :
    (first >>= next).Runs :=
  Passes.seq head fun a => Passes.seq (tail a.val) fun _ => .pure trivial

theorem Runs.map {first : WorkPlan α} (f : α → β) (head : first.Runs) : (f <$> first).Runs :=
  Runs.bind head fun _ => Runs.pure _

theorem runs_observe {expected : Option α} {plan : WorkPlan { result : Option α // result = expected }}
    (head : plan.Runs) : (observe plan).run.Runs := Runs.map _ head

theorem runs_reserve {cost : CheckM Unit} (charges : Passes cost) : (reserve cost).Runs :=
  charges.seq fun _ => .pure trivial

theorem runs_equal [DecidableEq α] [EqualityWork α] [ChargesOnly α] (a b : α) : (equal site a b).Runs :=
  (passes_meteredEq site a b).seq fun _ => .pure trivial

theorem runs_disjoint {Ty : Type} {a b : Ty} (left : SSADest Ty a) (right : SSADest Ty b) :
    (disjoint site left right).Runs :=
  (passes_meteredDisjoint site left right).seq fun _ => .pure trivial

theorem runs_length (rows : List α) : (length site rows).Runs :=
  (passes_meteredLength site rows).seq fun _ => .pure trivial

theorem runs_arrayFind {accepts : α → Bool} {test : (a : α) → CheckM { ok // ok = accepts a }}
    (each : ∀ a, Passes (test a)) (rows : Array α) : (arrayFind site accepts test rows).Runs :=
  (passes_meteredArrayFind site each rows).seq fun _ => .pure trivial

theorem runs_map (f : α → β) (rows : List α) : (map site f rows).Runs :=
  (passes_meteredMap site fun _ _ => .pure trivial).seq fun _ => .pure trivial

theorem runs_any (p : α → Bool) (rows : List α) : (any site p rows).Runs :=
  (passes_meteredAny site fun _ _ => .pure trivial).seq fun _ => .pure trivial

theorem runs_all (p : α → Bool) (rows : List α) : (all site p rows).Runs :=
  (passes_meteredAll site fun _ _ => .pure trivial).seq fun _ => .pure trivial

theorem runs_listEq [DecidableEq α] [EqualityWork α] [ChargesOnly α] (left right : List α) :
    (listEq site left right).Runs :=
  (passes_meteredListEq site left right).seq fun _ => .pure trivial

theorem runs_zipIdx (rows : List α) : (zipIdx site rows).Runs :=
  (passes_meteredZipIdx site rows 0).seq fun _ => .pure trivial

theorem runs_findWith {accepts : α → Bool} {test : (a : α) → CheckM { result : Bool // result = accepts a }}
    (each : ∀ a, Passes (test a)) (rows : List α) : (findWith site accepts test rows).Runs :=
  (passes_meteredFindWith site fun a _ => each a).seq fun _ => .pure trivial

theorem runs_get (rows : List α) (index : Nat) : (get site rows index).Runs :=
  (passes_meteredGet site rows index).seq fun _ => .pure trivial

end WorkPlan

end Concrete.Memory.SSARenamingCheck
