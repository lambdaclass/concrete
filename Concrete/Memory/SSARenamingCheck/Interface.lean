import Concrete.Memory.SSARenaming
import Concrete.Memory.SSARenamingCheck.Work

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

private abbrev Lang (slice : Slice) := EarlyLowering slice

/-- Finite local bindings. Only the first binding of a root is visible. -/
structure CheckEnv (slice : Slice) where
  bindings : AList PlaceId (TypedRead slice)

namespace CheckEnv

def empty : CheckEnv slice := ⟨[]⟩

def lookup (env : CheckEnv slice) (root : PlaceId) : Option (TypedRead slice) :=
  AList.lookup env.bindings root

def rho (env : CheckEnv slice) : Rho EarlyTy (Lang slice).literal := env.lookup

def erase (env : CheckEnv slice) (root : PlaceId) : CheckEnv slice :=
  ⟨AList.erase env.bindings root⟩

def insert (env : CheckEnv slice) (root : PlaceId) (value : TypedRead slice) : CheckEnv slice :=
  ⟨(root, value) :: (env.erase root).bindings⟩

@[simp] theorem rho_empty : (empty : CheckEnv slice).rho = fun _ => none := rfl

@[simp] theorem rho_lookup (env : CheckEnv slice) (root : PlaceId) :
    env.rho root = env.lookup root := rfl

private theorem lookup_erase_eq (bindings : AList PlaceId (TypedRead slice)) (root : PlaceId) :
    AList.lookup (AList.erase bindings root) root = none := by
  induction bindings with
  | nil => rfl
  | cons entry rest ih =>
    obtain ⟨key, value⟩ := entry
    by_cases same : key = root <;> simp [AList.erase, AList.lookup, same, ih]

private theorem lookup_erase_ne (bindings : AList PlaceId (TypedRead slice))
    {root key : PlaceId} (different : root ≠ key) :
    AList.lookup (AList.erase bindings root) key = AList.lookup bindings key := by
  induction bindings with
  | nil => rfl
  | cons entry rest ih =>
    obtain ⟨name, value⟩ := entry
    by_cases same : name = root
    · subst name
      simpa [AList.erase, AList.lookup, different] using ih
    · simp [AList.erase, AList.lookup, same, ih]

@[simp] theorem rho_erase (env : CheckEnv slice) (root : PlaceId) :
    (env.erase root).rho = updateRho env.rho root none := by
  funext key
  by_cases same : key = root
  · subst key
    simpa [rho, lookup, erase, updateRho] using lookup_erase_eq env.bindings root
  · simpa [rho, lookup, erase, updateRho, same] using lookup_erase_ne env.bindings (Ne.symm same)

@[simp] theorem rho_insert (env : CheckEnv slice) (root : PlaceId) (value : TypedRead slice) :
    (env.insert root value).rho = updateRho env.rho root (some value) := by
  funext key
  by_cases same : key = root
  · subst key
    simp [rho, lookup, insert, updateRho, AList.lookup]
  · simpa [rho, lookup, insert, erase, updateRho, same, Ne.symm same, AList.lookup] using
      lookup_erase_ne env.bindings (Ne.symm same)

def lookupTyped (env : CheckEnv slice) (root : PlaceId) (ty : EarlyTy) :
    Option (SSARead EarlyTy (Lang slice).literal ty) :=
  ReferenceSSA.Register.lookupTyped env.rho root ty

def eraseMetered (site : Occurrence) (env : CheckEnv slice) (root : PlaceId) :
    CheckM { result : CheckEnv slice // result = env.erase root } := do
  let rows ← meteredErase site root env.bindings
  return ⟨⟨rows.val⟩, congrArg CheckEnv.mk rows.property⟩

def insertMetered (site : Occurrence) (env : CheckEnv slice) (root : PlaceId)
    (value : TypedRead slice) : CheckM { result : CheckEnv slice // result = env.insert root value } := do
  tick site
  let rows ← meteredErase site root env.bindings
  return ⟨⟨(root, value) :: rows.val⟩, congrArg (fun tail => CheckEnv.mk (slice := slice) ((root, value) :: tail)) rows.property⟩

def eraseWhenMetered (site : Occurrence) (env : CheckEnv slice) (root : PlaceId)
    (erase : Bool) : CheckM { result : CheckEnv slice // result = if erase then env.erase root else env } := do
  if h : erase then
    let result ← env.eraseMetered site root
    return ⟨result.val, by simpa [h] using result.property⟩
  else return ⟨env, by simp [h]⟩

def lookupTypedMetered (site : Occurrence) (env : CheckEnv slice) (root : PlaceId)
    (ty : EarlyTy) : CheckM { result // result = env.lookupTyped root ty } := do
  let row ← meteredLookup site root env.bindings
  let read := fun (value : Option (TypedRead slice)) =>
    match value with
    | some ⟨actual, operand⟩ => if h : actual = ty then some (h ▸ operand) else none
    | none => none
  have observed : read row.val = env.lookupTyped root ty := congrArg read row.property
  match found : row.val with
  | none => return ⟨none, by rw [← observed, found]⟩
  | some ⟨actual, operand⟩ =>
    match ← meteredEq site actual ty with
    | .isTrue same => return ⟨some (same ▸ operand), by
        rw [← observed, found]
        simp [read, same]⟩
    | .isFalse different => return ⟨none, by
        rw [← observed, found]
        simp [read, different]⟩

theorem lookupTyped_sound {env : CheckEnv slice} {root ty value}
    (found : env.lookupTyped root ty = some value) : env.rho root = some ⟨ty, value⟩ := by
  unfold lookupTyped ReferenceSSA.Register.lookupTyped at found
  change (match env.lookup root with
    | some ⟨ty', read⟩ => if h : ty' = ty then some (h ▸ read) else none
    | none => none) = some value at found
  cases eq : env.lookup root with
  | none => simp [eq] at found
  | some entry =>
    obtain ⟨actual, operand⟩ := entry
    simp only [eq] at found
    split at found
    · rename_i same
      subst actual
      cases found
      exact eq
    · contradiction

/-- Only these keys can distinguish two finite environments. -/
def comparisonKeys (left right : CheckEnv slice) : List PlaceId :=
  List.map Prod.fst left.bindings ++ List.map Prod.fst right.bindings

theorem rho_eq_of_comparison {left right : CheckEnv slice}
    (equal : ∀ key ∈ left.comparisonKeys right, left.lookup key = right.lookup key) :
    left.rho = right.rho := by
  funext key
  by_cases member : key ∈ left.comparisonKeys right
  · exact equal key member
  · have missing : ∀ env : CheckEnv slice, key ∉ List.map Prod.fst env.bindings → env.lookup key = none := by
      intro env absent
      cases eq : env.lookup key with
      | none => rfl
      | some value =>
        exact False.elim (absent (List.mem_map_of_mem (f := Prod.fst) (AList.lookup_mem eq)))
    exact (missing left (fun h => member (List.mem_append_left _ h))).trans
      (missing right (fun h => member (List.mem_append_right _ h))).symm

/-- Rebind a list of root slots to the actual stored header registers. -/
def ofSlots : List (PlaceId × EarlyTy) → List (Sigma (SSAValue EarlyTy)) → CheckEnv slice
  | (root, _) :: slots, ⟨ty, reg⟩ :: params => (ofSlots slots params).insert root ⟨ty, .value reg⟩
  | _, _ => empty

def ofSlotsMetered (site : Occurrence) :
    (slots : List (PlaceId × EarlyTy)) → (params : List (Sigma (SSAValue EarlyTy))) →
    CheckM { result : CheckEnv slice // result = ofSlots slots params }
  | (root, _) :: slots, ⟨ty, reg⟩ :: params => do
    let tail ← ofSlotsMetered site slots params
    let inserted ← tail.val.insertMetered site root ⟨ty, .value reg⟩
    return ⟨inserted.val, by rw [inserted.property, tail.property]; rfl⟩
  | [], _ => pure ⟨empty, rfl⟩
  | _ :: _, [] => pure ⟨empty, rfl⟩

theorem rho_ofSlots (slots : List (PlaceId × EarlyTy)) (params : List (Sigma (SSAValue EarlyTy))) :
    (ofSlots (slice := slice) slots params).rho = envFromSlots slots params := by
  induction slots generalizing params with
  | nil => rfl
  | cons slot slots ih =>
    cases params with
    | nil => rfl
    | cons param params =>
      obtain ⟨root, ty⟩ := slot
      obtain ⟨paramTy, reg⟩ := param
      change ((ofSlots (slice := slice) slots params).insert root ⟨paramTy, .value reg⟩).rho =
        (envFromSlots (slice := slice) slots params).set root ⟨paramTy, .value reg⟩
      rw [rho_insert, ih]
      rfl

end CheckEnv

/-- A source block names its retained SSA head and its finite entry bindings.
Fresh split blocks are identified by the stored branch edges. -/
structure CheckWitness (slice : Slice) where
  entries : AList BlockId (BlockId × CheckEnv slice)

def CheckWitness.toRenamingWitness (witness : CheckWitness slice) :
    RenamingWitness EarlyTy (Lang slice).literal where
  blockMap block := (AList.lookup witness.entries block).map Prod.fst
  entryRho block := ((AList.lookup witness.entries block).map Prod.snd |>.getD CheckEnv.empty).rho

/-- Construct entry rows from the producer's allocation plans. The checker
still validates the witness against the stored function. -/
def CheckWitness.ofPlans (plans : List (BlockPlan slice)) : CheckWitness slice :=
  ⟨plans.map fun plan => (plan.blockId, plan.blockId, CheckEnv.ofSlots plan.virtSlots plan.params)⟩

instance {ty : EarlyTy} : DecidableEq (SSARead EarlyTy (Lang slice).literal ty) := fun a b =>
  match a, b with
  | .value r, .value s =>
    if h : r.id = s.id then isTrue (by cases r; cases s; cases h; rfl)
    else isFalse (fun eq => by cases eq; exact h rfl)
  | .literal v, .literal w =>
    if h : v.encoding = w.encoding then isTrue (by cases v; cases w; cases h; rfl)
    else isFalse (fun eq => by cases eq; exact h rfl)
  | .value _, .literal _ | .literal _, .value _ => isFalse (by intro eq; cases eq)

private def CheckEnv.checkBindings (site : Occurrence) (left right : CheckEnv slice) :
    (keys : List PlaceId) → CheckM (PLift (∀ key ∈ keys, left.lookup key = right.lookup key))
  | [] => pure ⟨fun _ member => nomatch member⟩
  | key :: rest => do
    let lhs ← meteredLookup site key left.bindings
    let rhs ← meteredLookup site key right.bindings
    let equal ← requireEq ⟨``CheckEnv.rho_eq_of_comparison, 1⟩ site lhs.val rhs.val
    let tail ← checkBindings site left right rest
    return ⟨fun root member => by
      rcases List.mem_cons.mp member with rfl | inTail
      · exact lhs.property.symm.trans (equal.down.trans rhs.property)
      · exact tail.down root inTail⟩

/-- Compare visible bindings regardless of representation order. Charge both
lookups and the comparison for each key, including missing bindings. -/
def CheckEnv.checkEqual (site : Occurrence) (left right : CheckEnv slice) :
    CheckM (PLift (left.rho = right.rho)) := do
  let lhs ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) left.bindings
  let rhs ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) right.bindings
  let keys ← meteredAppend site rhs.val lhs.val
  let checked ← left.checkBindings site right keys.val
  return ⟨rho_eq_of_comparison (fun key member => checked.down key (by
    rw [keys.property, lhs.property, rhs.property]
    exact member))⟩

/-- The target cursor is local to its stored block. The definition inventory
is carried across splits, while the resume environment is bound to the
continuation's own parameters. -/
structure SegmentExit (slice : Slice) where
  env : CheckEnv slice
  defined : List Nat
  target : EarlySSABlock slice
  offset : Nat
  resume : CheckEnv slice

/-- Static evidence attached to each checked operand or destination. A
projection has its own type, so only whole roots require type equality here. -/
def PlaceChecked (memory : EarlyMem slice profile) (fn : FnId) {ty : EarlyTy}
    (place : MemoryPlace EarlyTy ty) : Prop :=
  ∃ rootTy, memory.rootType fn place.logical.root = some rootTy ∧
    memory.classAt fn place.logical.root = some place.storage ∧
    (place.logical.path = [] → rootTy = ty) ∧
    (place.storage = .virtual → place.logical.path = [])

def ReadChecked (memory : EarlyMem slice profile) (fn : FnId) {ty : EarlyTy} :
    MemoryRead EarlyTy (Lang slice).literal ty → Prop
  | .literal _ => True
  | .copy place | .move place => PlaceChecked memory fn place

def CallResultChecked (memory : EarlyMem slice profile) (callee : FnId) :
    Option (Sigma (MemoryPlace EarlyTy)) → Prop
  | none => True
  | some dst => ∃ signature, AList.lookup memory.signatures callee = some signature ∧
      signature.result = some dst.1

/-- One ordinary source instruction consumes an exact prefix of the remaining
stored body and an exact prefix of the remaining boundary origins. A
residual instruction instead consumes the rest of the current block and
resumes in its checked continuation. -/
inductive SegmentRenames (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : BlockId) :
    Nat → Rho EarlyTy (Lang slice).literal → List (LocatedOp (MemoryInst (Lang slice))) →
    EarlySSABlock slice → Body slice → Body slice → List Origin →
    Rho EarlyTy (Lang slice).literal → EarlySSABlock slice → Body slice → Body slice → Prop where
  | done {idx env stored prelude suffix} : SegmentRenames memory ssa fn source idx env [] stored prelude suffix [] env stored prelude suffix
  | ordinary {idx env inst ops origins nextEnv rest stored prelude suffix remaining endEnv ending
      endPrelude endSuffix} :
      InstRenames (language := sliceLanguage slice) memory fn source idx env inst ops origins nextEnv →
      StoredInstFresh inst.instruction env ops →
      SegmentRenames memory ssa fn source (idx + 1) nextEnv rest stored (List.append prelude ops) suffix
        remaining endEnv ending endPrelude endSuffix →
      SegmentRenames memory ssa fn source idx env (inst :: rest) stored prelude (List.append ops suffix)
        (origins ++ remaining) endEnv ending endPrelude endSuffix
  | residual {stored : EarlySSABlock slice} {prelude loads : Body slice}
      {idx env afterReads inst t dst sum flag lhs rhs edge next param resume leading suffix rest
        endEnv ending endPrelude endSuffix} :
      InstRenames.ResidualAdd memory ssa fn source idx env afterReads inst loads t dst sum flag lhs rhs
        ⟨fn, stored.id, .instruction (prelude.length + loads.length)⟩ edge next param resume →
      leading = (match dst.storage with
        | .materialized => [.located inst.origin (.assign dst.logical (.value param))]
        | .virtual => []) →
      next.body = leading ++ suffix →
      SegmentRenames memory ssa fn source (idx + 1) resume rest next leading suffix next.boundaryOrigins
        endEnv ending endPrelude endSuffix →
      SegmentRenames memory ssa fn source idx env (inst :: rest) stored prelude
        (loads ++ [.located inst.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)])
        [] endEnv ending endPrelude endSuffix

/-- Simultaneous source parameters receive already-read arguments. The
materialized component is executed as one transfer. -/
inductive ParamsRename :
    Env slice → List (Sigma (MemoryPlace EarlyTy)) → List (TypedRead slice) →
    Env slice → List (Sigma (Place EarlyTy)) → List (TypedRead slice) → Prop where
  | nil {env} : ParamsRename env [] [] env [] []
  | virtual {env params args after dests values ty root value} :
      ParamsRename env params args after dests values →
      ParamsRename env (⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩ :: params) (⟨ty, value⟩ :: args)
        (updateRho after root (some ⟨ty, value⟩)) dests values
  | materialized {env params args after dests values ty place value} :
      ParamsRename env params args after dests values →
      ParamsRename env (⟨ty, ⟨place, .materialized⟩⟩ :: params) (⟨ty, value⟩ :: args)
        after (⟨ty, place⟩ :: dests) (⟨ty, value⟩ :: values)

/-- Parallel root slots and arguments used to transport the environment. -/
inductive SlotsRead (env : Env slice) : List (PlaceId × EarlyTy) → List (TypedRead slice) → Prop where
  | nil : SlotsRead env [] []
  | cons {root ty value slots args} : env root = some ⟨ty, value⟩ → SlotsRead env slots args →
      SlotsRead env ((root, ty) :: slots) (⟨ty, value⟩ :: args)

def EdgeCaptureRoots (graph : EarlyMemGraph slice)
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (Lang slice).literal))) : List PlaceId :=
  letI : DecidableEq (sliceLanguage slice).operands.Ty := inferInstanceAs (DecidableEq EarlyTy)
  let reads := edge.arguments.flatMap fun a => a.2.bindingEvents
  let readRoots := reads.filterMap fun e => match e with | .read r _ => some r | _ => none
  let live := graph.incomingBindings (sliceLanguage slice).operands.isCopy edge.target
  (readRoots ++ live.map Prod.fst).eraseDups

structure EdgeRenames (memory : EarlyMem slice profile) (fn : FnId)
    (graph : EarlySSAGraph slice) (witness : RenamingWitness EarlyTy (Lang slice).literal)
    (site : CFGSite) (argSite : Nat → CFGSite) (before : Env slice)
    (source : CFGEdge (Sigma (MemoryRead EarlyTy (Lang slice).literal)))
    (target : CFGEdge (TypedRead slice)) : Prop where
  route : ∃ sourceGraph sourceTarget glue head outgoing carried loads args afterReads updated
      dests values glueSlots headSlots,
    memory.graphAt fn = some sourceGraph ∧
    sourceGraph.blocks.find? (·.id == source.target) = some sourceTarget ∧
    graph.blocks.find? (·.id == target.target) = some glue ∧
    graph.blocks.find? (·.id == outgoing.target) = some head ∧
    witness.blockMap source.target = some outgoing.target ∧
    glue.boundaryOrigins = [] ∧
    glue.ending = .jump outgoing ∧
    (glueSlots.map Prod.snd) = List.map Sigma.fst glue.params ∧
    (headSlots.map Prod.snd) = List.map Sigma.fst head.params ∧
    SlotsRead before glueSlots target.arguments ∧
    carried = envFromSlots glueSlots glue.params ∧
    (∀ read ∈ source.arguments, ReadChecked memory fn read.2) ∧
    OperandsRename (language := sliceLanguage slice) argSite 0 carried source.arguments loads args afterReads ∧
    ParamsRename afterReads sourceTarget.params args updated dests values ∧
    glue.body = List.append loads (transferOps site dests values) ∧
    SlotsRead updated headSlots outgoing.arguments ∧
    (glue.params.map fun p => p.2.id).Nodup ∧
    (head.params.map fun p => p.2.id).Nodup ∧
    witness.entryRho source.target = envFromSlots headSlots head.params ∧
    (∀ slot ∈ glueSlots, slot.1 ∈ EdgeCaptureRoots sourceGraph source) ∧
    headSlots = incomingSlots sourceGraph sourceTarget

def TermRenames (memory : EarlyMem slice profile) (fn : FnId) (source : BlockId)
    (graph : EarlySSAGraph slice) (witness : RenamingWitness EarlyTy (Lang slice).literal)
    (before : Env slice) (suffix : Body slice) (ending : MemoryTerm (Lang slice))
    (target : EarlySSATerm slice) : Prop :=
  match ending, target with
  | .jump src, .jump dst =>
      suffix = [] ∧ EdgeRenames memory fn graph witness (.jumpEdge fn source src.target)
        (fun index => .jumpArg fn source src.target index) before src dst
  | .branch read yes no, .branch test yes' no' =>
      ∃ after,
        Env.AvoidsDefs before suffix ∧
        ReadChecked memory fn read ∧
        ReadRenames (language := sliceLanguage slice) (.branchCond fn source) before read suffix test after ∧
        EdgeRenames memory fn graph witness (.branchYes fn source yes.target)
          (fun index => .branchYesArg fn source yes.target index) after yes yes' ∧
        EdgeRenames memory fn graph witness (.branchNo fn source no.target)
          (fun index => .branchNoArg fn source no.target index) after no no'
  | .ret none, .ret none => suffix = []
  | .ret (some ⟨ty, read⟩), .ret (some ⟨ty', value⟩) =>
      ∃ (same : ty' = ty) (after : Env slice),
        Env.AvoidsDefs before suffix ∧
        ReadChecked memory fn read ∧
        ReadRenames (language := sliceLanguage slice) (.returnVal fn source) before read suffix
          (same ▸ value) after
  | .trap kind origin, .trap kind' origin' => suffix = [] ∧ kind = kind' ∧ origin = origin'
  | _, _ => False

/-- Calls enter the SSA prologue. It performs the physical parameter transfer
and forwards virtual parameters to the retained source entry's head. -/
def EntryRenames (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (witness : RenamingWitness EarlyTy (Lang slice).literal) : Prop :=
  ∃ locals src dst entry prologue head edge updated dests values slots,
    memory.graphAt fn = some src ∧ AList.lookup ssa.functions fn = some (locals, dst) ∧
    src.blocks.find? (·.id == src.entry) = some entry ∧
    dst.blocks.find? (·.id == dst.entry) = some prologue ∧
    dst.blocks.find? (·.id == edge.target) = some head ∧
    witness.blockMap src.entry = some edge.target ∧
    (∀ slot ∈ entry.params, PlaceChecked memory fn slot.2) ∧
    (entry.params.map fun slot => slot.2.logical.root).Nodup ∧
    (prologue.params.map fun slot => slot.2.id).Nodup ∧
    (head.params.map fun slot => slot.2.id).Nodup ∧
    ParamsRename (CheckEnv.empty : CheckEnv slice).rho entry.params
      (paramReads prologue.params) updated dests values ∧
    prologue.body = transferOps (.entryPrologue fn) dests values ∧
    prologue.boundaryOrigins = [] ∧ prologue.ending = .jump edge ∧
    slots.map Prod.snd = List.map Sigma.fst head.params ∧ SlotsRead updated slots edge.arguments ∧
    witness.entryRho src.entry = envFromSlots slots head.params

def ArgsChecked (memory : EarlyMem slice profile) (fn : FnId) {types : List EarlyTy}
    (args : Args (MemoryRead EarlyTy (Lang slice).literal) types) : Prop :=
  ∀ read ∈ typedArgs args, ReadChecked memory fn read.2

def InstructionChecked (memory : EarlyMem slice profile) (fn : FnId) :
    MemoryInst (EarlyLowering slice) → Prop
  | .bind dst read | .assign dst read => PlaceChecked memory fn dst ∧ ReadChecked memory fn read
  | .op dst _ args _ addresses =>
    PlaceChecked memory fn dst ∧ ArgsChecked memory fn args ∧
      (∀ address ∈ addresses, PlaceChecked memory fn address.2)
  | .addWithOverflow _ dst flag lhs rhs =>
    PlaceChecked memory fn dst ∧ PlaceChecked memory fn flag ∧
      ReadChecked memory fn lhs ∧ ReadChecked memory fn rhs
  | .beginLifetime root | .endLifetime root =>
    (∃ ty, memory.rootType fn root = some ty) ∧
      (memory.classAt fn root = some .materialized ∨ memory.classAt fn root = some .virtual)
  | .destructure src bindings =>
    PlaceChecked memory fn src ∧ (∀ binding ∈ bindings, PlaceChecked memory fn binding.2.2)
  | .call callee dst reads _ =>
    (∀ dest ∈ dst, PlaceChecked memory fn dest.2) ∧ CallResultChecked memory callee dst ∧
      (∀ read ∈ reads, ReadChecked memory fn read.2)

/-- The checker retains the target index of a residual add in its renaming
witness and returns the ordered loads fetched immediately before it. -/
inductive CheckedInstructionRenames (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (block : BlockId) (idx : Nat)
    (inst : LocatedOp (MemoryInst (EarlyLowering slice))) : Prop where
  | ordinary : StoredInstRenaming memory ssa fn block idx inst →
      CheckedInstructionRenames memory ssa fn block idx inst
  | residual {before after loads t dst sum flag lhs rhs targetBlock addIdx edge next param resume} :
      InstRenames.ResidualAdd memory ssa fn block idx before after inst loads t dst sum flag lhs rhs
        ⟨fn, targetBlock, .instruction addIdx⟩ edge next param resume →
      StoredLoadPrefix ssa fn targetBlock addIdx loads
        (.located inst.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) →
      CheckedInstructionRenames memory ssa fn block idx inst

/-- Static and stored-image evidence for a fetched source instruction. The
ordinary and residual witnesses both refer to the actual target graph. -/
def InstructionEvidence (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (block : BlockId) (idx : Nat) (inst : LocatedOp (MemoryInst (EarlyLowering slice))) : Prop :=
  InstructionChecked memory fn inst.instruction ∧ CheckedInstructionRenames memory ssa fn block idx inst

def CheckedBlockRenames (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (source : EarlyMemBlock slice)
    (witness : RenamingWitness EarlyTy (Lang slice).literal) : Prop :=
  ∃ locals graph head env target consumed suffix origins,
    (AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (fun b => some b.id == witness.blockMap source.id) = some head) ∧
    head.boundaryOrigins = source.boundaryOrigins ++ origins ∧
    SegmentRenames memory ssa fn source.id 0 (witness.entryRho source.id) source.body
      head [] head.body origins env target consumed suffix ∧
    TermRenames memory fn source.id graph witness env suffix source.ending target.ending ∧
    (∀ idx inst, source.body[idx]? = some inst → InstructionEvidence memory ssa fn source.id idx inst)

abbrev CheckedProgramRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile) :=
  ProgramRenaming (language := sliceLanguage slice) memory ssa (CheckedBlockRenames memory ssa)

end Concrete.Memory.SSARenamingCheck

#guard_msgs (drop info) in
#print axioms Concrete.Memory.SSARenamingCheck.CheckWitness.toRenamingWitness.eq_1
