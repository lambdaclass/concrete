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
    (witness : CheckWitness slice) (supported : PLift (memory.SSAResidualChecksSupported = true)) :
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
    let ending ← checkTerminator memory fn block.id target witness segment.exit block.ending
    let tail ← checkBlocks memory ssa fn sourceAt targetAt sourceUnique targetUnique witness supported
      rest (fun b member => members b (List.mem_cons_of_mem _ member)) ⟨segment.traps, segment.trapsNodup⟩
    return ⟨fun b member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact segment.checkedBlock sourceAt targetAt found ending.down
      · exact tail.down b member⟩

private def checkDistinctBlocks {P I T : Type} (site : Occurrence) (blocks : Array (Block P I T)) :
    CheckM (PLift ((blocks.toList.map Block.id).Nodup)) := do
  for _ in blocks do tick site
  require ⟨``SegmentRenames, 1⟩ site ((blocks.toList.map Block.id).Nodup)

private structure FunctionRenaming (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (witness : CheckWitness slice) : Prop where
  entry : (memory.graphAt fn).isSome → EntryRenames memory ssa fn witness.toRenamingWitness
  blocks : ∀ graph, memory.graphAt fn = some graph →
    ∀ block ∈ graph.blocks.toList, CheckedBlockRenames memory ssa fn block witness.toRenamingWitness

private def checkFunction (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (supported : PLift (memory.SSAResidualChecksSupported = true))
    (fn : FnId) : CheckM (PLift (FunctionRenaming memory ssa fn (witness fn))) := do
  let site : Occurrence := ⟨fn, ⟨0⟩, .boundary 0⟩
  tick site
  match sourceAt : AList.lookup memory.functions fn with
  | none => reject ⟨``SegmentRenames, 1⟩ site
  | some (locals, graph) =>
    match targetAt : AList.lookup ssa.functions fn with
    | none => reject ⟨``SegmentRenames, 1⟩ site
    | some (physical, target) =>
      let sourceUnique ← checkDistinctBlocks site graph.blocks
      let targetUnique ← checkDistinctBlocks site target.blocks
      let localWitness := witness fn
      let entry ← checkEntry memory ssa fn localWitness
      let blocks ← checkBlocks memory ssa fn sourceAt targetAt sourceUnique.down targetUnique.down
        localWitness supported graph.blocks.toList (fun _ h => h) ⟨[], .nil⟩
      return ⟨⟨fun _ => entry.down, by
        intro actual found
        have known : memory.graphAt fn = some graph := congrArg (Option.map Prod.snd) sourceAt
        have same := Option.some.inj (known.symm.trans found)
        subst actual
        exact blocks.down⟩⟩

private def checkFunctions (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) (supported : PLift (memory.SSAResidualChecksSupported = true)) :
    (fns : List FnId) → CheckM (PLift (∀ fn ∈ fns, FunctionRenaming memory ssa fn (witness fn)))
  | [] => pure ⟨fun _ member => nomatch member⟩
  | fn :: rest => do
    let here ← checkFunction memory ssa witness supported fn
    let tail ← checkFunctions memory ssa witness supported rest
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

private def checkProgram (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (witness : FnId → CheckWitness slice) : CheckM (CheckedRenaming memory ssa witness) := do
  let site : Occurrence := ⟨memory.entry, ⟨0⟩, .boundary 0⟩
  chargeStaticRows memory.functions
  chargeStaticRows ssa.functions
  let static ← require ⟨``SSAStaticCheck.checkStatic, 1⟩ site (SSAStaticCheck.checkStatic memory ssa = true)
  let supported ← checkSegmentSupport memory site
  let adds ← require ⟨``ResidualAddsMatch, 1⟩ site (SSAStaticCheck.checkAdds memory ssa = true)
  let facts := SSAStaticCheck.checkStatic_sound static.down adds.down
  let functions := List.map Prod.fst memory.functions
  let _ ← require ⟨``Memory.functions, 1⟩ site functions.Nodup
  let checked ← checkFunctions memory ssa witness supported functions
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
  (checkProgram memory ssa witness).run profile.maxSSAWork

/-- Allocation plans determine the initial witness for each source function.
The checker validates every use of the witness against the emitted graph. -/
def producerWitness (memory : EarlyMem slice profile) (fn : FnId) : CheckWitness slice :=
  ((memory.graphAt fn).map buildWitness).getD ⟨[]⟩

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
