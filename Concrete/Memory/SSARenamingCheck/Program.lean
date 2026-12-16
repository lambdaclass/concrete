import Concrete.Memory.SSARenamingCheck.Terminator
import Concrete.Memory.SSAStaticCheck
import Concrete.Memory.Lowering

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming Terminal

variable {slice : Slice} {profile : Profile}

private def checkBlocks (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) {locals graph physical target}
    (sourceAt : AList.lookup memory.functions fn = some (locals, graph))
    (targetAt : AList.lookup ssa.functions fn = some (physical, target))
    (sourceUnique : (graph.blocks.toList.map Block.id).Nodup)
    (targetUnique : (target.blocks.toList.map Block.id).Nodup)
    (analysis : IncomingAnalysis graph) (sourceBlocks : BlockIndex graph.blocks)
    (targetBlocks : BlockIndex target.blocks)
    (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries) (supported : PLift (memory.SSAResidualChecksSupported = true)) :
    (blocks : List (EarlyMemBlock slice)) →
    (∀ block ∈ blocks, block ∈ graph.blocks.toList) →
    (seen : { traps : List BlockId // traps.Nodup }) →
    CheckM (PLift (∀ block ∈ blocks, CheckedBlockRenames memory ssa fn block witness.toRenamingWitness))
  | [], _, _ => pure ⟨fun _ member => nomatch member⟩
  | block :: rest, members, seen => do
    let inGraph := members block (List.mem_cons_self ..)
    let found := Concrete.Memory.findBlock_of_mem sourceUnique inGraph
    let segment ← checkStoredSegment memory ssa fn tables sourceAt targetAt targetBlocks targetUnique
      block inGraph found witness witnessIndex supported seen
    let ending ← checkTerminator memory fn tables block.id target (congrArg (Option.map Prod.snd) sourceAt) analysis sourceBlocks targetBlocks witness witnessIndex segment.exit block.ending
    let tail ← checkBlocks memory ssa fn tables sourceAt targetAt sourceUnique targetUnique analysis sourceBlocks targetBlocks witness witnessIndex supported
      rest (fun b member => members b (List.mem_cons_of_mem _ member)) ⟨segment.traps, segment.trapsNodup⟩
    return ⟨fun b member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact segment.checkedBlock sourceAt targetAt found ending.down
      · exact tail.down b member⟩

private def checkDistinctBlocks {P I T : Type} (site : Occurrence) (blocks : Array (Block P I T)) :
    CheckM (PLift ((blocks.toList.map Block.id).Nodup)) := do
  let rows ← meteredArrayRows site blocks
  let ids ← mapRows site Block.id rows.val
  let distinct ← checkDistinctIndexed ⟨``SegmentRenames, 1, by decide⟩ site ids.val
  return ⟨rows.property ▸ ids.property ▸ distinct.down⟩

private structure FunctionRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (witness : CheckWitness slice) : Prop where
  entry : (memory.graphAt fn).isSome → EntryRenames memory ssa fn witness.toRenamingWitness
  blocks : ∀ graph, memory.graphAt fn = some graph →
    ∀ block ∈ graph.blocks.toList, CheckedBlockRenames memory ssa fn block witness.toRenamingWitness

private abbrev WitnessProvider (memory : EarlyMem slice profile) (witness : FnId → CheckWitness slice) :=
  (fn : FnId) → (graph : EarlyMemGraph slice) →
    memory.graphAt fn = some graph → IncomingAnalysis graph →
      CheckM { result : CheckWitness slice // result = witness fn }

private structure ProgramTables (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile) where
  source : KeyIndex memory.functions
  target : KeyIndex ssa.functions
  storage : KeyIndex memory.storage

private def checkFunction (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (indexes : ProgramTables memory ssa)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness)
    (supported : PLift (memory.SSAResidualChecksSupported = true))
    (fn : FnId) : CheckM (PLift (FunctionRenaming memory ssa fn (witness fn))) := do
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  tick site
  let source ← indexes.source.find site fn
  match sourceFound : source.val with
  | none => reject ⟨``SegmentRenames, 1, by decide⟩ site
  | some (locals, graph) =>
    have sourceAt := source.property.symm.trans sourceFound
    let classes ← indexes.storage.find site fn
    let tables : FunctionTables memory fn :=
      ⟨locals, classes.val, congrArg (Option.map Prod.fst) sourceAt, classes.property.symm⟩
    let destination ← indexes.target.find site fn
    match targetFound : destination.val with
    | none => reject ⟨``SegmentRenames, 1, by decide⟩ site
    | some (physical, target) =>
      have targetAt := destination.property.symm.trans targetFound
      let sourceUnique ← checkDistinctBlocks site graph.blocks
      let targetUnique ← checkDistinctBlocks site target.blocks
      let analysis ← checkIncoming site graph
      let ⟨localWitness, witnessEq⟩ ← provide fn graph (congrArg (Option.map Prod.snd) sourceAt) analysis
      let sourceBlocks ← BlockIndex.build site graph.blocks
      let targetBlocks ← BlockIndex.build site target.blocks
      let witnessIndex ← KeyIndex.build site localWitness.entries
      let entry ← checkEntry memory ssa fn tables (congrArg (Option.map Prod.snd) sourceAt)
        analysis targetAt sourceBlocks targetBlocks localWitness witnessIndex
      let sourceRows ← meteredArrayRows site graph.blocks
      let blocks ← checkBlocks memory ssa fn tables sourceAt targetAt sourceUnique.down targetUnique.down
        analysis sourceBlocks targetBlocks localWitness witnessIndex supported sourceRows.val
        (fun _ h => sourceRows.property ▸ h) ⟨[], .nil⟩
      return ⟨⟨fun _ => witnessEq ▸ entry.down, by
        intro actual found
        have known : memory.graphAt fn = some graph := congrArg (Option.map Prod.snd) sourceAt
        have same := Option.some.inj (known.symm.trans found)
        subst actual
        exact witnessEq ▸ sourceRows.property ▸ blocks.down⟩⟩

private def checkFunctions (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (indexes : ProgramTables memory ssa)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness)
    (supported : PLift (memory.SSAResidualChecksSupported = true)) :
    (fns : List FnId) → CheckM (PLift (∀ fn ∈ fns, FunctionRenaming memory ssa fn (witness fn)))
  | [] => pure ⟨fun _ member => nomatch member⟩
  | fn :: rest => do
    let here ← checkFunction memory ssa indexes witness provide supported fn
    let tail ← checkFunctions memory ssa indexes witness provide supported rest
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

/-- The program check. `project` supplies the identity of the two carriers' projects at the
header's site: a metered comparison for two given carriers, the producer's construction for its
own output. -/
private def checkProgram (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (provide : WitnessProvider memory witness)
    (project : Occurrence → CheckM (PLift (ssa.project = memory.project))) :
    CheckM (CheckedRenaming memory ssa witness) := do
  let site : Occurrence := ⟨memory.entry, ⟨0⟩, .boundary 0⟩
  let supported ← checkSegmentSupport memory site
  let functions ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) memory.functions
  let sourceIndex ← KeyIndex.buildUnique site ⟨``Memory.functions, 1, by decide⟩ memory.functions
  let targetIndex ← KeyIndex.buildUnique site ⟨``Memory.functions, 1, by decide⟩ ssa.functions
  let storageIndex ← KeyIndex.build site memory.storage
  let indexes : ProgramTables memory ssa := ⟨sourceIndex.val, targetIndex.val, storageIndex⟩
  let checked ← checkFunctions memory ssa indexes witness provide supported functions.val
  let header ← SSAStaticCheck.checkHeaderMetered memory ssa site (← project site)
  let origins ← SSAStaticCheck.checkOriginsMetered memory ssa site
  let defined ← SSAStaticCheck.checkDefinedMetered memory ssa site indexes.source indexes.target
  let sourceMutable ← KeyIndex.build site memory.mutableLocals
  let targetMutable ← KeyIndex.build site ssa.mutableLocals
  let frames ← requireEach (p := fun row => FrameCompat (language := sliceLanguage slice) memory ssa row.1)
    site (fun (fn, locals, graph) => do
      let frameSite : Occurrence := ⟨fn, graph.entry, .boundary 0⟩
      let found ← requireSome ⟨``Memory.functions, 1, by decide⟩ frameSite (← indexes.source.find frameSite fn)
      -- The per-row evidence is indexed by the visible function at this key.
      SSAStaticCheck.checkFrameMetered memory ssa frameSite found.property header.down
        targetIndex.property indexes.target indexes.storage sourceMutable targetMutable) memory.functions
  let mutable ← SSAStaticCheck.checkMutableMetered memory ssa site indexes.storage
  let adds ← SSAStaticCheck.checkAddsMetered memory ssa site
  have compat : ∀ fn, (memory.graphAt fn).isSome →
      FrameCompat (language := sliceLanguage slice) memory ssa fn := by
    intro fn present
    cases got : AList.lookup memory.functions fn with
    | none =>
      have absent : memory.graphAt fn = none := congrArg (Option.map Prod.snd) got
      simp [absent] at present
    | some row => exact frames.down _ (AList.lookup_mem got)
  let facts : SSAStaticCheck.StaticFacts memory ssa :=
    ⟨(SSAStaticCheck.checkHeader_iff memory ssa).mp header.down, origins.down, defined.down,
      compat, mutable.down, adds.down⟩
  return ⟨facts, ⟨fun fn => (witness fn).toRenamingWitness, facts.header, facts.compat, facts.defined,
    fun fn graph found =>
      let member := functionMember (memory := memory) (congrArg Option.isSome found)
      (checked.down fn (functions.property.symm ▸ member)).blocks graph found⟩,
    fun _ => rfl, fun fn present => (checked.down fn (functions.property.symm ▸ functionMember present)).entry present⟩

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
  (checkProgram memory ssa witness (fun fn _ _ _ => pure ⟨witness fn, rfl⟩)
    (SSAStaticCheck.checkProjectMetered memory ssa)).run profile.maxSSAWork

/-- Allocation plans determine the initial witness for each source function.
The checker validates every use of the witness against the emitted graph. -/
def producerWitness (memory : EarlyMem slice profile) (fn : FnId) : CheckWitness slice :=
  ((memory.graphAt fn).map buildWitness).getD ⟨[]⟩

private def checkPlanRows {graph : EarlyMemGraph slice} (site : Occurrence) (analysis : IncomingAnalysis graph) :
    (blocks : List (EarlyMemBlock slice)) → (reg : Nat) →
    CheckM { result : AList BlockId (BlockId × CheckEnv slice) //
      result = (CheckWitness.ofPlans (buildBlockPlansAux graph blocks reg).1).entries }
  | [], _ => pure ⟨[], rfl⟩
  | block :: blocks, reg => do
    tick site
    let incoming ← analysis.atBlock site block.id
    let slots ← checkIncomingSlots site block.params incoming.val
    let types ← mapRows site Prod.snd slots.val
    let params ← meteredParams site types.val reg
    let env ← CheckEnv.ofSlotsMetered site slots.val params.val.1
    let tail ← checkPlanRows site analysis blocks params.val.2
    return ⟨(block.id, block.id, env.val) :: tail.val, by
      rw [env.property, tail.property, params.property, types.property, slots.property,
        incoming.property, allocatedParams_eq]
      rfl⟩

/-- The producer's initial allocation is reconstructed from the already metered
analysis inside the checker. No second analysis runs when obtaining the witness. This is the check
before it is given a budget, so the work it needs (`CheckM.needs`) depends on `memory` and `ssa` only.

The producer copies the memory carrier's project into its output (`Register.candidate`), so the
caller passes that identity (`shared`, proved by `rfl` at `ReferenceSSA.buildSSAImage`) and the
check neither compares nor charges the project's source text (audit 2026-12-11, N4). -/
def producerCheck (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (shared : ssa.project = memory.project) : CheckM (CheckedRenaming memory ssa (producerWitness memory)) :=
  checkProgram memory ssa (producerWitness memory) (fun fn graph found analysis => do
    let site : Occurrence := ⟨fn, graph.entry, .boundary 0⟩
    let blocks ← meteredArrayRows site graph.blocks
    let rows ← checkPlanRows site analysis blocks.val 0
    return ⟨⟨rows.val⟩, by
      rw [rows.property, blocks.property, producerWitness, found]
      simp only [Option.map_some, Option.getD_some, buildWitness, computeBlockPlans_eq]
      ⟩) (fun _ => pure ⟨shared⟩)

/-- `producerCheck` from the profile's work budget. -/
def checkProducerRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (shared : ssa.project = memory.project) :
    Except CheckFailure (CheckedRenaming memory ssa (producerWitness memory) × Nat) :=
  (producerCheck memory ssa shared).run profile.maxSSAWork

def CheckFailure.toStageFailure (failure : CheckFailure) (profile : Profile) : StageFailure :=
  if failure.rule = workRule then
    .resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩
  else .validationFailed failure.rule .program

end Concrete.Memory.SSARenamingCheck

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the congruence lemma of `checkProducerRenaming` (its `shared` proof
-- argument) and the equation of `CheckFailure.toStageFailure`, once, so every importer shares one
-- realization.
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.checkProducerRenaming.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.SSARenamingCheck.CheckFailure.toStageFailure.eq_1
