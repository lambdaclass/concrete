import Concrete.Memory.SSARenamingCheck.Interface

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

private abbrev Read (slice : Slice) := SSARead EarlyTy (EarlyLowering slice).literal
private abbrev SourceRead (slice : Slice) := MemoryRead EarlyTy (EarlyLowering slice).literal

def rootTypeMetered (memory : EarlyMem slice profile) (site : Occurrence) (root : PlaceId) :
    CheckM { result // result = memory.rootType site.fn root } :=
  meteredLookupIn site site.fn root memory.functions Prod.fst

def classAtMetered (memory : EarlyMem slice profile) (site : Occurrence) (root : PlaceId) :
    CheckM { result // result = memory.classAt site.fn root } :=
  meteredLookupIn site site.fn root memory.storage id

def checkPlace (memory : EarlyMem slice profile) (site : Occurrence) {ty : EarlyTy}
    (place : MemoryPlace EarlyTy ty) : CheckM (PLift (PlaceChecked memory site.fn place)) := do
  letI : DecidableEq (sliceLanguage slice).operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
  tick site
  let root ← rootTypeMetered memory site place.logical.root
  match typed : root.val with
  | none => reject ⟨``Memory.rootType, 1⟩ site
  | some rootTy =>
    let declared : EarlyTy := rootTy
    let storage ← classAtMetered memory site place.logical.root
    let classified ← require ⟨``Memory.classAt, 1⟩ site (storage.val = some place.storage)
    let whole ← require ⟨``PlaceChecked, 1⟩ site (place.logical.path ≠ [] ∨ declared = ty)
    let virtual ← require ⟨``PlaceChecked, 1⟩ site (place.storage ≠ .virtual ∨ place.logical.path = [])
    return ⟨⟨rootTy, root.property.symm.trans typed, storage.property.symm.trans classified.down, fun h => whole.down.resolve_left (fun ne => ne h),
      fun h => virtual.down.resolve_left (fun ne => ne h)⟩⟩

instance {ty : EarlyTy} : DecidableEq (Place EarlyTy ty) := fun a b =>
  if h : a.root = b.root ∧ a.path = b.path then isTrue (by
    cases a; cases b; obtain ⟨rfl, rfl⟩ := h; rfl)
  else isFalse (fun eq => by cases eq; exact h ⟨rfl, rfl⟩)

def checkLoad (site : Occurrence) (operandSite : CFGSite) (mode : ReadMode) {ty : EarlyTy}
    (place : Place EarlyTy ty) (body : Body slice) :
    CheckM { result : SSAValue EarlyTy ty × Body slice //
      body = .synthetic operandSite (.load mode result.1 place) :: result.2 } := do
  tick site
  match fetched : body with
  | .synthetic actualSite (.load (ty := actualTy) actualMode reg actualPlace) :: tail =>
    if h : actualTy = ty then
      let actualPlace := h ▸ actualPlace
      let reg := h ▸ reg
      let sourced ← require ⟨``ReadRenames, 1⟩ site (actualSite = operandSite)
      let sameMode ← require ⟨``ReadRenames, 1⟩ site (actualMode = mode)
      let samePlace ← require ⟨``ReadRenames, 1⟩ site (actualPlace = place)
      return ⟨(reg, tail), by
        subst actualTy
        have hs := sourced.down
        have hm := sameMode.down
        have hp := samePlace.down
        subst actualSite
        subst actualMode
        exact fetched.trans (congrArg (fun p => .synthetic operandSite (.load mode reg p) :: tail) hp)⟩
    else reject ⟨``ReadRenames, 1⟩ site
  | _ => reject ⟨``ReadRenames, 1⟩ site

structure CheckedRead (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (read : SourceRead slice ty) (body : Body slice) where
  value : Read slice ty
  envAfter : CheckEnv slice
  loads : Body slice
  remaining : Body slice
  consumed : body = loads ++ remaining
  static : ReadChecked memory site.fn read
  renamed : ReadRenames (language := sliceLanguage slice) operandSite env.rho read loads value envAfter.rho

private def checkPlaceRead (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (place : MemoryPlace EarlyTy ty)
    (mode : ReadMode) (body : Body slice) :
    CheckM (CheckedRead memory site operandSite env (mode.toMemoryRead place) body) := do
  let checked ← checkPlace memory site place
  match h : place.storage with
  | .materialized =>
    let load ← checkLoad site operandSite mode place.logical body
    return ⟨.value load.val.1, env, [.synthetic operandSite (.load mode load.val.1 place.logical)],
      load.val.2, load.property, by cases mode <;> exact checked.down, by
        obtain ⟨logical, storage⟩ := place
        cases h
        cases mode
        · exact .materializedCopy
        · exact .materializedMove⟩
  | .virtual =>
    tick site
    let read ← env.lookupTypedMetered site place.logical.root ty
    match found : read.val with
    | none => reject ⟨``ReadRenames, 1⟩ site
    | some value =>
      let after ← env.eraseWhenMetered site place.logical.root (decide (mode ≠ .copy))
      return ⟨value, after.val, [], body, rfl, by cases mode <;> exact checked.down, by
        have binding := CheckEnv.lookupTyped_sound (read.property.symm.trans found)
        obtain ⟨logical, storage⟩ := place
        cases h
        obtain ⟨root, path⟩ := logical
        have empty := checked.down.choose_spec.2.2.2 rfl
        change path = [] at empty
        cases empty
        rw [after.property]
        cases mode
        · exact .virtualCopy binding
        · change ReadRenames (language := sliceLanguage slice) operandSite env.rho
            (.move ⟨⟨root, []⟩, .virtual⟩) [] value (env.erase root).rho
          rw [CheckEnv.rho_erase]
          exact .virtualMove binding⟩

def checkRead (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : CFGSite)
    (env : CheckEnv slice) {ty : EarlyTy} (read : SourceRead slice ty) (body : Body slice) :
    CheckM (CheckedRead memory site operandSite env read body) :=
  match read with
  | .literal lit => pure ⟨.literal lit, env, [], body, rfl, trivial, .literal⟩
  | .copy place => checkPlaceRead memory site operandSite env place .copy body
  | .move place => checkPlaceRead memory site operandSite env place .move body

structure CheckedArgs (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : Nat → CFGSite)
    (index : Nat) (env : CheckEnv slice) {types : List EarlyTy} (args : Args (SourceRead slice) types)
    (body : Body slice) where
  values : Args (Read slice) types
  envAfter : CheckEnv slice
  loads : Body slice
  remaining : Body slice
  consumed : body = loads ++ remaining
  static : ArgsChecked memory site.fn args
  renamed : ArgsRename (language := sliceLanguage slice) operandSite index env.rho args loads values envAfter.rho

def checkArgs (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : Nat → CFGSite)
    {types : List EarlyTy} (args : Args (SourceRead slice) types) (index : Nat)
    (env : CheckEnv slice) (body : Body slice) :
    CheckM (CheckedArgs memory site operandSite index env args body) :=
  match args with
  | .nil => pure ⟨.nil, env, [], body, rfl, (fun _ h => nomatch h), .nil⟩
  | .cons read rest => do
    let first ← checkRead memory site (operandSite index) env read body
    let tail ← checkArgs memory site operandSite rest (index + 1) first.envAfter first.remaining
    return ⟨.cons first.value tail.values, tail.envAfter, first.loads ++ tail.loads, tail.remaining,
      by rw [List.append_assoc, ← tail.consumed, ← first.consumed], by
        intro r h
        change r ∈ ⟨_, read⟩ :: typedArgs rest at h
        rcases List.mem_cons.mp h with rfl | member
        · exact first.static
        · exact tail.static r member,
      .cons first.renamed tail.renamed⟩

structure CheckedOperands (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : Nat → CFGSite)
    (index : Nat) (env : CheckEnv slice) (args : List (Sigma (SourceRead slice))) (body : Body slice) where
  values : List (TypedRead slice)
  envAfter : CheckEnv slice
  loads : Body slice
  remaining : Body slice
  consumed : body = loads ++ remaining
  static : ∀ read ∈ args, ReadChecked memory site.fn read.2
  renamed : OperandsRename (language := sliceLanguage slice) operandSite index env.rho args loads values envAfter.rho

def checkOperands (memory : EarlyMem slice profile) (site : Occurrence) (operandSite : Nat → CFGSite)
    (args : List (Sigma (SourceRead slice))) (index : Nat) (env : CheckEnv slice) (body : Body slice) :
    CheckM (CheckedOperands memory site operandSite index env args body) :=
  match args with
  | [] => pure ⟨[], env, [], body, rfl, (fun _ h => nomatch h), .nil⟩
  | ⟨ty, read⟩ :: rest => do
    let first ← checkRead memory site (operandSite index) env read body
    let tail ← checkOperands memory site operandSite rest (index + 1) first.envAfter first.remaining
    return ⟨⟨ty, first.value⟩ :: tail.values, tail.envAfter, first.loads ++ tail.loads, tail.remaining,
      by rw [List.append_assoc, ← tail.consumed, ← first.consumed], by
        intro r h
        rcases List.mem_cons.mp h with rfl | member
        · exact first.static
        · exact tail.static r member,
      .cons first.renamed tail.renamed⟩

structure CheckedDest (memory : EarlyMem slice profile) (site : Occurrence)
    (env : CheckEnv slice) {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (dest : SSADest EarlyTy ty) where
  envAfter : CheckEnv slice
  static : PlaceChecked memory site.fn dst
  renamed : DestRenames (language := sliceLanguage slice) (lang := EarlyLowering slice) env.rho dst dest envAfter.rho

def checkDest (memory : EarlyMem slice profile) (site : Occurrence) (env : CheckEnv slice)
    {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (dest : SSADest EarlyTy ty) :
    CheckM (CheckedDest memory site env dst dest) :=
  match dst, dest with
  | ⟨logical, .materialized⟩, .place place => do
    let checked ← checkPlace memory site ⟨logical, .materialized⟩
    let same ← require ⟨``DestRenames, 1⟩ site (logical = place)
    return ⟨env, checked.down, by rw [← same.down]; exact .materialized⟩
  | ⟨⟨root, path⟩, .virtual⟩, .reg reg => do
    let checked ← checkPlace memory site (⟨⟨root, path⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let after ← env.insertMetered site root ⟨ty, .value reg⟩
    return ⟨after.val, checked.down, by
      have empty := checked.down.choose_spec.2.2.2 rfl
      change path = [] at empty
      cases empty
      rw [after.property, CheckEnv.rho_insert]
      exact .virtual⟩
  | _, _ => reject ⟨``DestRenames, 1⟩ site

end Concrete.Memory.SSARenamingCheck
