import Concrete.Memory.SSARenamingCheck.Work

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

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

instance : EqualityWork BindingNode where
  charge site node := by
    change CheckM Unit
    cases node with
    | block id => exact EqualityWork.charge site id
    | start | failure => exact pure ()

def bindingBlock (id : BlockId) : BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := sliceLoweringLanguage slice0)).val.block id

private def chargeBindingEvent (site : Occurrence) (checkedRoot : PlaceId) (target : EarlyTy) :
    BindingEvent EarlyTy → CheckM Unit
  | .read root ty | .write root ty => do
    EqualityWork.charge site checkedRoot
    EqualityWork.charge site root
    EqualityWork.charge site ty
    EqualityWork.charge site target
  | .forget root => EqualityWork.charge site (checkedRoot, root)

private def chargeBlock {lang : LoweringLanguage EarlyTy} (site : Occurrence) (isCopy : EarlyTy → Bool)
    (root : PlaceId) (target : EarlyTy) (block : MemoryBlock lang) : CheckM Unit := do
  eachRow site (fun (p : Sigma (MemoryPlace EarlyTy)) =>
    eachRow site (chargeBindingEvent site root target) (MemoryPlace.bindingWrites p.2)) block.params
  eachRow site (fun op => do
    let events ← instructionEvents site isCopy op.instruction
    eachRow site (chargeBindingEvent site root target) events.val) block.body
  eachRow site (chargeBindingEvent site root target) (terminatorEvents block.ending)
  eachRow site (fun edge => eachRow site (fun (arg : Sigma (MemoryRead EarlyTy lang.literal)) =>
    eachRow site (chargeBindingEvent site root target) arg.2.bindingEvents) edge.arguments) block.ending.successors

-- The sealed requirement specification is evaluated after the event reservation.
-- Keep this dependency distinct from the code which computes that reservation.
private def evaluateBindingRequirements {lang : LoweringLanguage EarlyTy}
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) : List BindingRequirement :=
  (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty

/-- Each scanned parameter or operand emits a bounded number of events.
Charge the fact and event types at the sites where binding scans compare them. -/
def bindingRequirementsMetered {lang : LoweringLanguage EarlyTy} (site : Occurrence)
    (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool) (roots : List BlockId)
    (root : PlaceId) (ty : EarlyTy) :
    CheckM { result : List BindingRequirement //
      result = (bindingSpec (lang := lang)).val.reqs graph isCopy roots root ty } := do
  chargeRows site roots
  let blocks ← meteredArrayRows site graph.blocks
  eachRow site (fun block => chargeBlock site isCopy root ty block) blocks.val
  return ⟨evaluateBindingRequirements graph isCopy roots root ty, rfl⟩

end Concrete.Memory.SSARenamingCheck
