import Concrete.Memory.SSARenamingComplete.Incoming
import Concrete.Memory.SSARenamingCheck.Terminator
import Concrete.Memory.Slice0Form

/-!
# Operand and instruction checks on a slice-0 row

Each check of one source instruction passes on the operations the producer emits for it. The
postconditions say what the check leaves for the rest of the block: the remaining body, the
remaining origins and the environment.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Slice0Shape
open Concrete.Core.LowerMIR (byteTy encodeU8Literal)

variable {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile} (site : Occurrence)
  (tables : FunctionTables memory site.fn)

theorem passes_rootType (root : PlaceId) : Passes (rootTypeMetered memory site tables root) :=
  (passes_meteredLookup site root tables.locals).seq fun _ => .pure trivial

theorem passes_classAt (root : PlaceId) : Passes (classAtMetered memory site tables root) := by
  unfold classAtMetered
  split
  · exact .pure trivial
  · exact (passes_meteredLookup site root _).seq fun _ => .pure trivial

theorem passes_checkPlace {ty : EarlyTy} {place : MemoryPlace EarlyTy ty}
    (checked : PlaceChecked memory site.fn place) : Passes (checkPlace memory site tables place) := by
  obtain ⟨rootTy, typed, classed, whole, virtual⟩ := checked
  refine (passes_tick site).seq fun _ => (passes_rootType site tables _).seq fun root => ?_
  split
  · next none => exact nomatch none.symm.trans (root.property.trans typed)
  · next found =>
    obtain rfl := Option.some.inj (found.symm.trans (root.property.trans typed))
    refine (passes_classAt site tables _).seq fun storage =>
      (passes_require site (storage.property.trans classed)).seq fun _ => ?_
    have wholeType (empty : place.logical.path.isEmpty = true) := whole (List.isEmpty_iff.mp empty)
    split
    · next isVirtual =>
      have path := virtual isVirtual
      split
      · next empty =>
        exact (passes_requireEq (α := EarlyTy) site (wholeType empty)).seq fun _ => Passes.seq (.pure trivial) fun _ =>
          (passes_requireEmpty site path).seq fun _ => Passes.seq (.pure trivial) fun _ => .pure trivial
      · exact Passes.seq (.pure trivial) fun _ => (passes_requireEmpty site path).seq fun _ =>
          Passes.seq (.pure trivial) fun _ => .pure trivial
    · split
      · next empty =>
        exact (passes_requireEq (α := EarlyTy) site (wholeType empty)).seq fun _ => Passes.seq (.pure trivial) fun _ =>
          Passes.seq (.pure trivial) fun _ => .pure trivial
      · exact Passes.seq (.pure trivial) fun _ => Passes.seq (.pure trivial) fun _ => .pure trivial

theorem passes_checkPlaces : {places : List (Sigma (MemoryPlace EarlyTy))} →
    (∀ p ∈ places, PlaceChecked memory site.fn p.2) → Passes (checkPlaces memory site tables places)
  | [], _ => .pure trivial
  | _ :: _, checked => (passes_checkPlace site tables (checked _ (.head _))).seq fun _ =>
      (passes_checkPlaces fun p m => checked p (.tail _ m)).seq fun _ => .pure trivial

/-- A virtual local of the rows is a checked place. -/
def Bound (memory : EarlyMem slice profile) (fn : FnId) (all : List Row) : Prop :=
  ∀ x : Var, (⟨x.id⟩ : PlaceId) ∈ names all → PlaceChecked memory fn (place x)

/-- A slice-0 atom is read without a load, and the environment stays. -/
theorem passes_checkRead {all : List Row} (bound : Bound memory site.fn all) (operandSite : CFGSite)
    {env : CheckEnv slice} {a : Slice0.Atom} {read : ByteRead slice} (reads : ReadsAs all env.rho a read)
    (body : Body slice) :
    Passes (checkRead memory site tables operandSite env (memRead a) body) fun out =>
      ∃ consumed static renamed, out = ⟨read, env, [], body, consumed, static, renamed⟩ := by
  cases a with
  | lit =>
    obtain ⟨-, rfl⟩ := reads
    exact .pure ⟨_, _, _, rfl⟩
  | var x =>
    obtain ⟨named, found⟩ := reads
    refine (passes_checkPlace site tables (bound x named)).seq fun _ => (passes_tick site).seq fun _ =>
      (env.passes_lookupTyped site _ _).seq fun value => ?_
    have typed : env.lookupTyped ⟨x.id⟩ byteTy = some read := by
      unfold CheckEnv.lookupTyped ReferenceSSA.Register.lookupTyped
      rw [found]
      rfl
    split
    · next none => exact nomatch none.symm.trans (value.property.trans typed)
    · next some =>
      obtain rfl := Option.some.inj (some.symm.trans (value.property.trans typed))
      exact (env.passes_eraseWhen site _ _).seq fun ⟨_, rfl⟩ =>
         .pure ⟨_, _, _, rfl⟩

/-- A fresh register is the destination of a virtual local, which is renamed to it. -/
theorem passes_checkDest (env : CheckEnv slice) {x : Var} (checked : PlaceChecked memory site.fn (place x)) (nr : Nat) :
    Passes (checkDest memory site tables env (place x) (.reg ⟨nr⟩)) fun out =>
      ∃ static renamed, out = ⟨env.insert ⟨x.id⟩ ⟨byteTy, .value ⟨nr⟩⟩, static, renamed⟩ :=
  (passes_checkPlace site tables checked).seq fun _ => (env.passes_insert site _ _).seq fun ⟨_, rfl⟩ =>
    .pure ⟨_, _, rfl⟩

theorem passes_popOrigin (origin : Origin) (tail : List Origin) :
    Passes (popOrigin site origin (origin :: tail)) fun out => ∃ aligned, out = ⟨tail, aligned⟩ :=
  (passes_tick site).seq fun _ => (passes_requireEq site rfl).seq fun _ => .pure ⟨_, rfl⟩

/-- What an instruction's check leaves: the environment after it, the operations it consumed, and
the body and boundary origins still to check. -/
def Leaves {idx : Nat} {env : CheckEnv slice} {inst : LocatedOp (MemoryInst (EarlyLowering slice))}
    {body : Body slice} {origins : List Origin} (after : CheckEnv slice) (ops remaining : Body slice)
    (rest : List Origin) (out : OrdinaryCheck memory site idx env inst body origins) : Prop :=
  ∃ dropped consumed consumedOrigins static renamed,
    out = ⟨after, ops, remaining, dropped, rest, consumed, consumedOrigins, static, renamed⟩

variable {all : List Row} (bound : Bound memory site.fn all) (idx : Nat) (env : CheckEnv slice) (body : Body slice)
  (origins : List Origin) (o : Origin) {x : Var} (named : (⟨x.id⟩ : PlaceId) ∈ names all)

include bound

/-- A slice-0 addition's operands are read in turn. -/
theorem passes_checkArgs {operandSite : Nat → CFGSite} {l r : Slice0.Atom} {left right : ByteRead slice}
    (readsL : ReadsAs all env.rho l left) (readsR : ReadsAs all env.rho r right) :
    Passes (checkArgs memory site tables operandSite (.cons (memRead l) (.cons (memRead r) .nil)) 0 env body) fun out =>
      ∃ consumed static renamed,
        out = ⟨.cons left (.cons right .nil), env, [], body, consumed, static, renamed⟩ := by
  refine (passes_tick site).seq fun _ => (passes_checkRead site tables bound _ readsL _).bind
      fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  refine Passes.bind (mid := fun out => ∃ consumed static renamed,
    out = ⟨.cons right .nil, env, [], body, consumed, static, renamed⟩) ?_ fun _ ⟨_, _, _, same⟩ => ?_
  · refine (passes_tick site).seq fun _ => (passes_checkRead site tables bound _ readsR _).bind
      fun _ ⟨_, _, _, same⟩ => ?_
    subst same
    refine Passes.bind (mid := fun out => ∃ consumed static renamed,
      out = ⟨.nil, env, [], body, consumed, static, renamed⟩) (.pure ⟨_, _, _, rfl⟩) fun _ ⟨_, _, _, same⟩ => ?_
    subst same
    exact (passes_meteredAppend site _ _).seq fun ⟨_, rfl⟩ => .pure ⟨_, _, _, rfl⟩
  · subst same
    exact (passes_meteredAppend site _ _).seq fun ⟨_, rfl⟩ => .pure ⟨_, _, _, rfl⟩

include named

/-- A local's lifetime start keeps its origin and emits nothing. -/
theorem passes_checkBegin :
    Passes (checkLifetime memory site tables idx o ⟨x.id⟩ true env body (o :: origins))
      (Leaves site env [] body origins) := by
  obtain ⟨ty, typed, classed, -, -⟩ := bound x named
  refine (passes_tick site).seq fun _ => (passes_rootType site tables _).seq fun ⟨rootTy, same⟩ => ?_
  obtain rfl := same.trans typed
  refine Passes.seq (.pure trivial) fun _ => (env.passes_eraseWhen site _ _).seq fun ⟨_, rfl⟩ =>
    (passes_tick site).seq fun _ => (passes_classAt site tables _).seq fun ⟨storage, virtual⟩ => ?_
  obtain rfl := virtual.trans classed
  exact (passes_popOrigin site o origins).bind fun _ ⟨_, same⟩ => by
    subst same; exact .pure ⟨_, _, _, _, _, rfl⟩

/-- Binding an atom keeps its origin, emits nothing and renames the local. -/
theorem passes_checkBind {a : Slice0.Atom} {read : ByteRead slice} (reads : ReadsAs all env.rho a read) :
    Passes (checkTransfer memory site tables idx o true env (place x) (memRead a) body (o :: origins))
      (Leaves site (env.insert ⟨x.id⟩ ⟨byteTy, read⟩) [] body origins) := by
  refine (passes_checkRead site tables bound _ reads body).bind fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  exact (passes_checkPlace site tables (bound x named)).seq fun _ =>
    (passes_popOrigin site o origins).bind fun _ ⟨_, same⟩ =>
      (env.passes_insert site _ _).seq fun ⟨_, rfl⟩ => by
        subst same; exact .pure ⟨_, _, _, _, _, rfl⟩

/-- A discharged addition consumes its one operation. -/
theorem passes_checkPlainAdd {l r : Slice0.Atom} {left right : ByteRead slice} (nr : Nat)
    (readsL : ReadsAs all env.rho l left) (readsR : ReadsAs all env.rho r right) (ordinary) :
    Passes (checkOperation memory site tables idx env o (opcode := .arithmetic (.plain .add)) (ty := byteTy)
        (place x) () (.cons (memRead l) (.cons (memRead r) .nil)) [⟨0, .overflow, .discharged⟩] [] ordinary
        (plainAdd o nr left right :: body) origins)
      (Leaves site (env.insert ⟨x.id⟩ ⟨byteTy, .value ⟨nr⟩⟩) [plainAdd o nr left right] body origins) := by
  refine (passes_checkArgs site tables bound env _ readsL readsR).bind fun _ ⟨_, _, _, same⟩ => ?_
  subst same
  refine (passes_checkPlaces site tables fun _ member => by cases member).seq fun _ => (passes_tick site).seq fun _ =>
    (passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
    (passes_requireEq site rfl).seq fun _ => (passes_requireEq site rfl).seq fun _ =>
    (passes_meteredArgsRows site _).seq fun observed => (passes_meteredArgsRows site _).seq fun expected =>
    (passes_requireEq site (observed.property.trans expected.property.symm)).seq fun _ =>
    (passes_requireEq site rfl).seq fun _ => (passes_mapRows site _ _).seq fun ⟨_, rfl⟩ =>
    (passes_requireEq site rfl).seq fun _ =>
    (passes_checkDest site tables env (bound x named) nr).bind fun _ ⟨_, _, same⟩ => ?_
  subst same
  exact (passes_meteredAppend site _ _).seq fun ⟨_, rfl⟩ => .pure ⟨_, _, _, _, _, rfl⟩

end Concrete.Memory.SSARenamingCheck
