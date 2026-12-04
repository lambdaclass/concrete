import Concrete.Memory.SSARenamingCheck.Terminator
import Concrete.Memory.SSAStaticCheck
import Concrete.Memory.Lowering

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Terminal

variable {slice : Slice} {profile : Profile}

private def checkBlocks (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) {locals graph physical target}
    (sourceAt : AList.lookup memory.functions fn = some (locals, graph))
    (targetAt : AList.lookup ssa.functions fn = some (physical, target))
    (sourceUnique : (graph.blocks.toList.map Block.id).Nodup)
    (targetUnique : (target.blocks.toList.map Block.id).Nodup)
    (analysis : IncomingAnalysis graph) (witness : CheckWitness slice) (supported : PLift (memory.SSAResidualChecksSupported = true)) :
    (blocks : List (EarlyMemBlock slice)) →
    (∀ block ∈ blocks, block ∈ graph.blocks.toList) →
    (seen : { traps : List BlockId // traps.Nodup }) →
    CheckM (PLift (∀ block ∈ blocks, CheckedBlockRenames memory ssa fn block witness.toRenamingWitness))
  | [], _, _ => pure ⟨fun _ member => nomatch member⟩
  | block :: rest, members, seen => do
    let inGraph := members block (List.mem_cons_self ..)
    let found := Concrete.Memory.findBlock_of_mem sourceUnique inGraph
    let segment ← checkStoredSegment memory ssa fn sourceAt targetAt targetUnique
      block inGraph found witness supported seen
    let ending ← checkTerminator memory fn block.id target (congrArg (Option.map Prod.snd) sourceAt) analysis witness segment.exit block.ending
    let tail ← checkBlocks memory ssa fn sourceAt targetAt sourceUnique targetUnique analysis witness supported
      rest (fun b member => members b (List.mem_cons_of_mem _ member)) ⟨segment.traps, segment.trapsNodup⟩
    return ⟨fun b member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact segment.checkedBlock sourceAt targetAt found ending.down
      · exact tail.down b member⟩

private def checkDistinctBlocks {P I T : Type} (site : Occurrence) (blocks : Array (Block P I T)) :
    CheckM (PLift ((blocks.toList.map Block.id).Nodup)) := do
  for _ in blocks do tick site
  checkDistinct ⟨``SegmentRenames, 1⟩ site (blocks.toList.map Block.id)

private structure FunctionRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (witness : CheckWitness slice) : Prop where
  entry : (memory.graphAt fn).isSome → EntryRenames memory ssa fn witness.toRenamingWitness
  blocks : ∀ graph, memory.graphAt fn = some graph →
    ∀ block ∈ graph.blocks.toList, CheckedBlockRenames memory ssa fn block witness.toRenamingWitness

private abbrev WitnessProvider (memory : EarlyMem slice profile) (witness : FnId → CheckWitness slice) :=
  (fn : FnId) → (graph : EarlyMemGraph slice) →
    memory.graphAt fn = some graph → IncomingAnalysis graph →
      CheckM { result : CheckWitness slice // result = witness fn }

private def checkFunction (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness)
    (supported : PLift (memory.SSAResidualChecksSupported = true))
    (fn : FnId) : CheckM (PLift (FunctionRenaming memory ssa fn (witness fn))) := do
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  tick site
  let source ← meteredLookup site fn memory.functions
  match sourceFound : source.val with
  | none => reject ⟨``SegmentRenames, 1⟩ site
  | some (locals, graph) =>
    have sourceAt := source.property.symm.trans sourceFound
    let destination ← meteredLookup site fn ssa.functions
    match targetFound : destination.val with
    | none => reject ⟨``SegmentRenames, 1⟩ site
    | some (physical, target) =>
      have targetAt := destination.property.symm.trans targetFound
      let sourceUnique ← checkDistinctBlocks site graph.blocks
      let targetUnique ← checkDistinctBlocks site target.blocks
      let analysis ← checkIncoming site graph
      let ⟨localWitness, witnessEq⟩ ← provide fn graph (congrArg (Option.map Prod.snd) sourceAt) analysis
      let entry ← checkEntry memory ssa fn (congrArg (Option.map Prod.snd) sourceAt) analysis localWitness
      let blocks ← checkBlocks memory ssa fn sourceAt targetAt sourceUnique.down targetUnique.down
        analysis localWitness supported graph.blocks.toList (fun _ h => h) ⟨[], .nil⟩
      return ⟨⟨fun _ => witnessEq ▸ entry.down, by
        intro actual found
        have known : memory.graphAt fn = some graph := congrArg (Option.map Prod.snd) sourceAt
        have same := Option.some.inj (known.symm.trans found)
        subst actual
        exact witnessEq ▸ blocks.down⟩⟩

private def checkFunctions (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness)
    (supported : PLift (memory.SSAResidualChecksSupported = true)) :
    (fns : List FnId) → CheckM (PLift (∀ fn ∈ fns, FunctionRenaming memory ssa fn (witness fn)))
  | [] => pure ⟨fun _ member => nomatch member⟩
  | fn :: rest => do
    let here ← checkFunction memory ssa witness provide supported fn
    let tail ← checkFunctions memory ssa witness provide supported rest
    return ⟨fun key member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact here.down
      · exact tail.down key member⟩

structure CheckedRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) where
  static : SSAStaticCheck.StaticFacts memory ssa
  program : CheckedProgramRenaming memory ssa
  witnessEq : ∀ fn, program.witnessOf fn = (witness fn).toRenamingWitness
  entry : ∀ fn, (memory.graphAt fn).isSome → EntryRenames memory ssa fn (program.witnessOf fn)

private theorem functionMember {memory : EarlyMem slice profile} {fn : FnId}
    (present : (memory.graphAt fn).isSome) : fn ∈ List.map Prod.fst memory.functions := by
  cases found : AList.lookup memory.functions fn with
  | none =>
    have absent : memory.graphAt fn = none := congrArg (Option.map Prod.snd) found
    rw [absent] at present
    contradiction
  | some row => exact List.mem_map_of_mem (AList.lookup_mem found)

/-- Charge the rows and operations traversed by the static predicates. The
segment, terminator and entry passes charge their own checks. -/
private def chargeStaticRows {P I T : Type}
    (functions : AList FnId (LocalTypes EarlyTy × CFG P I T)) : CheckM Unit := do
  for (fn, locals, graph) in functions do
    let site : Occurrence := ⟨fn, graph.entry, .boundary 0⟩
    tick site
    for _ in locals do tick site
    for block in graph.blocks do
      let site : Occurrence := ⟨fn, block.id, .boundary 0⟩
      tick site
      for _ in block.params do tick site
      for _ in block.body do tick site
      for _ in block.boundaryOrigins do tick site

private def chargeStaticSearches (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (site : Occurrence) : CheckM Unit := do
  let sourceOrigins := memory.origins
  let targetOrigins := ssa.origins
  for origin in targetOrigins do
    tick site
    let _ ← meteredContains site sourceOrigins origin
  for origin in sourceOrigins do
    tick site
    let _ ← meteredContains site targetOrigins origin
  let keys : List FnId := List.map Prod.fst memory.functions ++ List.map Prod.fst ssa.functions
  for fn in keys do
    chargeLookup site fn memory.functions
    chargeLookup site fn ssa.functions
  for (fn, locals, _) in memory.functions do
    -- Frame compatibility constructs the register view and searches its metadata.
    chargeStaticRows ssa.functions
    chargeLookup site fn memory.functions
    chargeLookup site fn memory.storage
    chargeLookup site fn ssa.functions
    chargeLookup site fn memory.mutableLocals
    chargeLookup site fn ssa.mutableLocals
    let storage := (AList.lookup memory.storage fn).getD []
    let target := AList.lookup ssa.functions fn
    let defs := target.map (fun (_, graph) => graphDefs graph) |>.getD []
    for _ in locals do
      tick site
      chargeRows site locals
      chargeRows site storage
      chargeRows site defs
      chargeRows site ((target.map Prod.fst).getD [])
      chargeRows site ((AList.lookup memory.mutableLocals fn).getD [])
      chargeRows site ((AList.lookup ssa.mutableLocals fn).getD [])
  for (fn, roots) in memory.mutableLocals do
    chargeLookup site fn memory.storage
    let classes := (AList.lookup memory.storage fn).getD []
    for root in roots do
      tick site
      chargeLookup site root classes

private def checkProgram (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness) :
    CheckM (CheckedRenaming memory ssa witness) := do
  let site : Occurrence := ⟨memory.entry, ⟨0⟩, .boundary 0⟩
  chargeStaticRows memory.functions
  chargeStaticRows ssa.functions
  let supported ← checkSegmentSupport memory site
  let functions := List.map Prod.fst memory.functions
  let _ ← checkDistinct ⟨``Memory.functions, 1⟩ site functions
  let checked ← checkFunctions memory ssa witness provide supported functions
  chargeStaticSearches memory ssa site
  let header ← SSAStaticCheck.checkHeaderMetered memory ssa site
  let body ← require ⟨``SSAStaticCheck.checkStatic, 1⟩ site (SSAStaticCheck.checkStaticBody memory ssa = true)
  let adds ← SSAStaticCheck.checkAddsMetered memory ssa site
  let facts := SSAStaticCheck.checkStatic_sound (Bool.and_eq_true_iff.mpr ⟨header.down, body.down⟩) adds.down
  return ⟨facts, ⟨fun fn => (witness fn).toRenamingWitness, facts.header, facts.compat, facts.defined,
    fun fn graph found =>
      let member := functionMember (memory := memory) (congrArg Option.isSome found)
      (checked.down fn member).blocks graph found⟩,
    fun _ => rfl, fun fn present => (checked.down fn (functionMember present)).entry present⟩

theorem CheckedRenaming.instruction {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {witness} (checked : CheckedRenaming memory ssa witness) {fn graph block idx inst}
    (graphAt : memory.graphAt fn = some graph) (member : block ∈ graph.blocks.toList)
    (fetched : block.body[idx]? = some inst) :
    InstructionEvidence memory ssa fn block.id idx inst := by
  obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, evidence⟩ :=
    checked.program.renamingOf fn graph graphAt block member
  exact evidence idx inst fetched

def checkRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) : Except CheckFailure (CheckedRenaming memory ssa witness × Nat) :=
  (checkProgram memory ssa witness (fun fn _ _ _ => pure ⟨witness fn, rfl⟩)).run profile.maxSSAWork

/-- Allocation plans determine the initial witness for each source function.
The checker validates every use of the witness against the emitted graph. -/
def producerWitness (memory : EarlyMem slice profile) (fn : FnId) : CheckWitness slice :=
  ((memory.graphAt fn).map buildWitness).getD ⟨[]⟩

private def checkPlans {graph : EarlyMemGraph slice} (site : Occurrence) (analysis : IncomingAnalysis graph) :
    (blocks : List (EarlyMemBlock slice)) → (reg : Nat) →
    CheckM { result : List (BlockPlan slice) × Nat // result = buildBlockPlansAux graph blocks reg }
  | [], reg => pure ⟨([], reg), rfl⟩
  | block :: blocks, reg => do
    tick site
    let incoming ← analysis.atBlock site block.id
    let slots ← checkIncomingSlots site block.params incoming.val
    chargeRows site slots.val
    let here := makePlanFromSlots block incoming.val slots.val reg
    let tail ← checkPlans site analysis blocks here.2
    return ⟨(here.1 :: tail.val.1, tail.val.2), by
      rw [tail.property]
      have eq : here = makePlan graph block reg := by
        dsimp only [here]
        rw [slots.property, incoming.property]
        rfl
      rw [eq]
      rfl⟩

/-- The producer's initial allocation is reconstructed from the already metered
analysis inside the checker. No second analysis runs when obtaining the witness. -/
def checkProducerRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile) :
    Except CheckFailure (CheckedRenaming memory ssa (producerWitness memory) × Nat) :=
  (checkProgram memory ssa (producerWitness memory) (fun fn graph found analysis => do
    let site : Occurrence := ⟨fn, graph.entry, .boundary 0⟩
    let plans ← checkPlans site analysis graph.blocks.toList 0
    -- ofSlots inserts each entry into a finite list, scanning at most the remaining slots.
    for plan in plans.val.1 do
      tick site
      CheckEnv.chargeSlotBindings site plan.virtSlots
    return ⟨CheckWitness.ofPlans plans.val.1, by
      rw [plans.property, producerWitness, found]
      simp [buildWitness, computeBlockPlans_eq]⟩)).run profile.maxSSAWork

def CheckFailure.toStageFailure (failure : CheckFailure) (profile : Profile) : StageFailure :=
  if failure.rule = ⟨``Validation.Checker.tick, 1⟩ then
    .resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩
  else .validationFailed failure.rule .program

theorem CheckFailure.resource_spec {failure : CheckFailure} {profile : Profile} {bound : ResourceRefusal}
    (refused : failure.toStageFailure profile = .resource bound) :
    bound.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧ bound.limit = profile.maxSSAWork ∧ bound.limit < bound.measured := by
  unfold CheckFailure.toStageFailure at refused
  split at refused
  · cases refused
    exact ⟨rfl, rfl, Nat.lt_succ_self _⟩
  · cases refused

theorem checkRenaming_sound {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {witness result} (_checked : checkRenaming memory ssa witness = .ok result) :
    Nonempty (CheckedRenaming memory ssa witness) :=
  ⟨result.1⟩

end Concrete.Memory.SSARenamingCheck
