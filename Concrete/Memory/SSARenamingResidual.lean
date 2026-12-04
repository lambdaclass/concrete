import Concrete.Memory.SSARenamingSteps
import Concrete.Memory.SSARenamingStatic
import Concrete.Memory.Lowering
import ConcreteSpec.Proofs.Scalar

-- Step 6 obligations
-- Use buildSSA_renaming, from checkRenaming_sound, for CheckedProgramRenaming,
-- EntryRenames and StaticFacts. Combine buildSSA_simStatic with the source
-- handoff in the ports of ProgRel.liftStep and ssaRenaming_refines.
-- Retire destructureRefines, residualRefines and edgeRefines once the general
-- refinement theorem discharges their registered fixture obligations.
-- entryPrologueStep establishes the hosted initial InstructionPoint.
-- Establish InstructionPoint at callee entry and preserve it across every
-- instruction, edge, call and return. StoredInstRenaming.virtualLiteralTransfer
-- handles the virtual literal bind and assign cases. Use the checked `EntryRenames memory ssa fn witness`
-- at entry and the checked `TermRenames memory fn source graph witness before suffix ending target`
-- at segment exit. Its `EdgeRenames.route` supplies the stored glue block, both slot
-- transfers, and the retained successor's entry environment for the edge simulation.
-- Use the branch and value-return cases of `TermRenames` for `ReadChecked memory fn read`
-- and `EdgeRenames.route` for `∀ read ∈ source.arguments, ReadChecked memory fn read.2`.
-- For copies and moves, these give PlaceChecked for OperandLoadRun.cons.
-- At a reached, running source point with fetched instruction inst and
-- `source.instructionTrap p inst = none`, instructionOutcome_of_safe derives
-- `∃ next exhausting, source.InstructionStep p next false inst exhausting`.
-- Use transfer_steppable_of_safe where the bind or assign lemmas require
-- `∃ next, source.InstructionStep p next false inst false`. For other instructions
-- that cannot exhaust, rule out the exhausting outcome from the instruction's
-- semantics. Call simulation must also handle the exhausting outcome.
-- When building `OperandLoadRun.cons`, obtain the successful source read
-- `source.readValue (language := sliceLanguage slice) p
--   (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read)`
-- at the operand's source state p by decomposing the instruction's operand
-- evaluation. The segment check supplies the materialized source place fact
-- through ReadChecked and PlaceChecked in InstructionEvidence:
-- `∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
--   source.classAt p.frame place.root = some .materialized`.
-- Use it for OperandLoadRun.cons, transporting the function index along
-- InstructionPoint.frame. InstructionChecked supplies the root declaration
-- and storage class for InstructionPoint.begins and InstructionPoint.ends.
-- It also supplies call destination classification and
-- `∃ signature, AList.lookup source.signatures callee = some signature ∧
--   signature.result = some dst.1` when a result is retained.
-- At return, use the saved caller destination correspondence from the call
-- to relate `Memory.ParamOutcome caller.destination.toList values restored next exhausting`
-- on the two restored caller states and reestablish InstructionPoint there,
-- using the empty destination list only for returns with no operands.
-- Use returnDestinationTypes_of_safe at a reached, running return with a
-- saved caller. Its type equality excludes a nonempty operand list when
-- caller.destination = none before applying the return simulation.
-- Take SegmentRenames and TermRenames from the checked block of
-- ProgramRenaming.renamingOf and use CheckedRenaming.instruction to obtain
-- InstructionEvidence at the fetched source instruction.
-- The ordinary cases carry StoredInstRenaming and its freshness; use
-- transferParts, checkedParts, operationParts and callParts to obtain
-- StoredLoadPrefix at the checked target indices. The split case carries
-- InstRenames.ResidualAdd and StoredLoadPrefix at the checked target index
-- from that evidence. Use the indexed renaming directly with
-- ResidualAddEntry.ofOperandAgreement.
-- Resume at the checked continuation after its leading materialized assignment,
-- when present, and use the segment's ending cursor to start the terminator.
-- Complete BuildsSSA (language := sliceLanguage slice) memory ssa by passing
-- BehaviorRefinement (Memory.Execution (language := sliceLanguage slice))
--   (SSA.Execution (language := sliceLanguage slice))
--   (Memory.Execution (language := sliceLanguage slice)).result
--   (SSA.Execution (language := sliceLanguage slice)).result memory ssa
-- to (buildSSA_static built).buildsSSAWith.
-- Compose these simulations into whole-program refinement and derive the
-- general source-trap observation lemma.

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

section Fetch

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def decodedHeader (base : Nat) (block : SSABlock lang) : MemoryBlock lang :=
  ⟨block.id, block.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
    lowerSSATerm base block.ending, block.boundaryOrigins⟩

private theorem registerGraph {ssa : SSA lang profile} {fn locals graph}
    (function : AList.lookup ssa.functions fn = some (locals, graph)) :
    (ssa.regView (language := language)).metaView.graphAt fn =
      some ⟨graph.entry, graph.blocks.map (decodedHeader (graphBase locals graph))⟩ := by
  unfold SSA.regView registerView Memory.graphAt
  simp only [List.map_map, Function.comp_def]
  let decode (row : LocalTypes language.operands.Ty × SSAGraph lang) :
      LocalTypes language.operands.Ty × MemoryGraph lang :=
    let base := graphBase row.1 row.2
    (row.1 ++ registerDecls base row.2, ⟨row.2.entry, row.2.blocks.map (decodedHeader base)⟩)
  change (AList.lookup (AList.map decode ssa.functions) fn).map Prod.snd = _
  rw [AList.lookup_map, function]
  rfl

private theorem registerBlock {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    {locals graph block}
    (function : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == q.block) = some block) :
    (ssa.regView (language := language)).bodyAt q.frame q.block =
      some (block.body.map (decodeRegOp (graphBase locals graph))) ∧
    (ssa.regView (language := language)).metaView.blockAt q =
      some (decodedHeader (graphBase locals graph) block) := by
  constructor
  · unfold SSA.regView registerView RegView.bodyAt
    simp only [List.map_map, Function.comp_def]
    rw [show (List.map _ ssa.functions) = AList.map
      (fun (pair : LocalTypes _ × SSAGraph lang) => pair.2.blocks.toList.map fun b =>
        (b.id, b.body.map (decodeRegOp (graphBase pair.1 pair.2)))) ssa.functions from rfl,
      AList.lookup_map, function]
    change (AList.lookup (graph.blocks.toList.map fun b =>
      (b.id, b.body.map (decodeRegOp (graphBase locals graph)))) q.block) = _
    rw [show (graph.blocks.toList.map fun b =>
      (b.id, b.body.map (decodeRegOp (graphBase locals graph)))) =
      AList.map (List.map (decodeRegOp (graphBase locals graph)))
        (graph.blocks.toList.map fun b => (b.id, b.body)) from by simp [AList.map, List.map_map, Function.comp_def],
      AList.lookup_map]
    have lookup : AList.lookup (graph.blocks.toList.map fun b => (b.id, b.body)) q.block =
        (graph.blocks.find? (·.id == q.block)).map (·.body) := by
      rw [← Array.find?_toList]
      induction graph.blocks.toList with
      | nil => rfl
      | cons head tail ih =>
        rw [List.map_cons, AList.lookup_cons, List.find?_cons]
        by_cases eq : head.id = q.block
        · simp [eq]
        · have no : (head.id == q.block) = false := beq_eq_false_iff_ne.mpr eq
          simp [eq, no, ih]
    rw [lookup, found]
    rfl
  · unfold Memory.blockAt
    rw [registerGraph function]
    change (graph.blocks.map (decodedHeader (graphBase locals graph))).find?
      (·.id == q.block) = _
    rw [Array.find?_map]
    change (graph.blocks.find? (·.id == q.block)).map _ = _
    rw [found]
    rfl

private theorem registerClass {ssa : SSA lang profile} {fn locals graph}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reg : Sigma (SSAValue language.operands.Ty)) (defined : reg ∈ graphDefs graph) :
    (ssa.regView (language := language)).metaView.classAt fn
      (BIR.register (graphBase locals graph) reg.2).logical.root = some .virtual := by
  unfold SSA.regView registerView Memory.classAt
  simp only [List.map_map, Function.comp_def]
  let base := graphBase locals graph
  let root := (BIR.register (language := language) base reg.2).logical.root
  let classes := fun (p : LocalTypes language.operands.Ty × SSAGraph lang) =>
    List.map (fun (l : PlaceId × language.operands.Ty) => (l.1, StorageClass.materialized)) p.1 ++
      List.map (fun (r : PlaceId × language.operands.Ty) => (r.1, StorageClass.virtual))
        (registerDecls (graphBase p.1 p.2) p.2)
  change (AList.lookup (AList.map classes ssa.functions) fn).bind
    (fun cs => AList.lookup cs root) = _
  rw [AList.lookup_map, lookup]
  change AList.lookup (classes (locals, graph)) root = _
  unfold classes
  rw [AList.lookup_append_none]
  · obtain ⟨cls, found⟩ := AList.lookup_isSome_of_mem (k := root) (a := StorageClass.virtual)
      (l := List.map (fun (r : PlaceId × language.operands.Ty) => (r.1, StorageClass.virtual)) (registerDecls base graph))
      (List.mem_map.mpr ⟨regDecl base reg, List.mem_map_of_mem defined, rfl⟩)
    have ⟨_, _, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
    exact found.trans (congrArg some (congrArg Prod.snd eq).symm)
  · cases found : AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals) root with
    | none => rfl
    | some cls =>
      obtain ⟨localDecl, member, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
      have ids := congrArg PlaceId.id (congrArg Prod.fst eq)
      have bound := local_lt_graphBase (g := graph) member
      change localDecl.1.id = base + reg.2.id at ids
      change localDecl.1.id + 1 ≤ base at bound
      omega

private theorem registerTransfer_normal {ssa : SSA lang profile} {locals graph next}
    {q endState : MemoryRegisters language profile} {edge : CFGEdge (Sigma (SSARead _ lang.literal))}
    {mode : Bool}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == edge.target) = some next)
    (transfer : (ssa.regView (language := language)).metaView.Transfer
      (lowerEdge (graphBase locals graph) edge) q endState mode) : mode = false := by
  cases mode with
  | false => rfl
  | true =>
    obtain ⟨values, after, header, reads, actual, _, writes⟩ := transfer
    obtain ⟨_, expected⟩ := registerBlock (ssa := ssa) (q := {q with block := edge.target}) lookup found
    cases Option.some.inj (actual.symm.trans expected)
    apply False.elim
    refine (paramSpace_of_live_or_virtual (fun p member => .inr ?_)).not_exhausted writes
    obtain ⟨reg, mem, rfl⟩ := List.mem_map.mp member
    rw [show after.frame = q.frame from (Memory.readOperands_frame reads).frame]
    exact registerClass lookup reg (List.mem_flatMap.mpr
      ⟨next, by simpa using Array.mem_of_find?_eq_some found, List.mem_append_left _ mem⟩)

/-- Before the entry prologue, the two initial frames are empty. The checked
entry supplies the stored prologue, in addition to the initial state relation. -/
theorem initialInstructionPoint {slice : Slice}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {witness}
    (static : SSAStaticCheck.StaticFacts memory ssa)
    (entry : SSARenamingCheck.EntryRenames memory ssa memory.entry witness) :
    let view := ssa.regView (language := sliceLanguage slice)
    InstructionPoint memory view.metaView (SSA.baseOf (language := sliceLanguage slice) ssa memory.entry)
      (SSARenamingCheck.CheckEnv.empty : SSARenamingCheck.CheckEnv slice).rho
      memory.entryState view.entryState ∧
    ∃ prologue : SSABlock (sliceLoweringLanguage slice),
      view.bodyAt view.entryState.frame view.entryState.block =
        some (prologue.body.map (decodeRegOp (SSA.baseOf (language := sliceLanguage slice) ssa memory.entry))) ∧
      view.metaView.blockAt view.entryState =
        some (decodedHeader (SSA.baseOf (language := sliceLanguage slice) ssa memory.entry) prologue) := by
  obtain ⟨locals, src, dst, sourceEntry, prologue, _, _, _, _, _, _, _, lookup,
    _, found, _⟩ := entry
  let view := ssa.regView (language := sliceLanguage slice)
  have fn : view.entryState.frame = memory.entry := static.header.2.1
  have graph := registerGraph (language := sliceLanguage slice) lookup
  have block : view.entryState.block = dst.entry := by
    change ((view.metaView.graphAt ssa.entry).map CFG.entry).getD ⟨0⟩ = _
    rw [static.header.2.1, graph]
    rfl
  have fetched := registerBlock (ssa := ssa) (q := view.entryState)
    (fn.symm ▸ lookup) (block.symm ▸ found)
  constructor
  · refine ⟨⟨fn.symm, placementMetadata_of_static static, ?_, ?_, ?_,
        by exact List.nodup_nil, by exact List.nodup_nil, ?_, rfl, rfl,
        by exact List.nodup_nil, by exact List.nodup_nil, fun _ _ => rfl, ⟨rfl, nofun⟩, Own.OwnIdsBounded.empty, nofun⟩, ?_⟩
    · intro root _
      exact ⟨fn.symm, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
    · intro root _
      exact ⟨rfl, rfl, by simp [Memory.entryState]⟩
    · intro root _
      exact ⟨rfl, rfl, by simp [RegView.entryState]⟩
    · exact ⟨rfl, by simp [Memory.entryState]⟩
    · intro _ _ _ impossible
      cases impossible
  · rw [SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup]
    exact ⟨prologue, fetched⟩

private theorem sourceEntryFetch {memory : Memory lang profile} {graph block}
    (lookup : memory.graphAt memory.entry = some graph)
    (found : graph.blocks.find? (·.id == graph.entry) = some block) :
    (memory.entryState (language := language)).block = graph.entry ∧
      memory.blockAt memory.entryState = some block := by
  have entry : (memory.entryState (language := language)).block = graph.entry := by
    change ((memory.graphAt memory.entry).map CFG.entry).getD ⟨0⟩ = _
    rw [lookup]
    rfl
  refine ⟨entry, ?_⟩
  unfold Memory.blockAt
  change (memory.graphAt memory.entry).bind (fun g =>
    g.blocks.find? (·.id == (memory.entryState (language := language)).block)) = _
  rw [lookup, entry]
  exact found

private theorem sourceEntryHasNoParams {memory : Memory lang profile} {graph block}
    (lookup : memory.graphAt memory.entry = some graph)
    (found : graph.blocks.find? (·.id == graph.entry) = some block)
    (safe : ProgramSafe (Memory.Execution (language := language)) memory) :
    block.params = [] := by
  have fetched := (sourceEntryFetch lookup found).2
  have position : (memory.entryState (language := language)).instruction =
      if block.params = [] then 0 else block.body.length + 1 := by
    simp [Memory.entryState, lookup, found]
  by_cases empty : block.params = []
  · exact empty
  · have past : block.body.length < (memory.entryState (language := language)).instruction := by
      simp [position, empty]
    have noOp := List.getElem?_eq_none (Nat.le_of_lt past)
    have pc : (memory.entryState (language := language)).instruction ≠ block.body.length :=
      Nat.ne_of_gt past
    have impossible {next exhausting}
        (step : memory.StepOutcome (memory.entryState (language := language)) next exhausting) :
        False := by
      obtain ⟨actual, actualAt, tick⟩ := step
      cases Option.some.inj (actualAt.symm.trans fetched)
      rw [noOp] at tick
      exact pc tick.1
    apply False.elim
    apply safe (memory.entryState (language := language))
    refine ⟨⟨_, Memory.execution_initial_iff.mpr rfl, .nil _⟩, ?_, ?_⟩
    · intro next step
      have moved := Memory.execution_step_iff.mp step
      unfold Memory.Step at moved
      change (if next.resourceExhausted then _ else _) at moved
      split at moved
      · obtain ⟨_, _, exhausted⟩ := moved
        exact impossible exhausted
      · exact impossible moved
    · intro result observed
      have none : memory.terminalObservation (memory.entryState (language := language)) = none := by
        have running : (memory.entryState (language := language)).resourceExhausted = false := rfl
        simp [Memory.terminalObservation, running, fetched, noOp, pc]
      have hosted := Memory.execution_result_iff.mp observed
      simp [Memory.hostedResult, none] at hosted

private theorem registerEntryPC {ssa : SSA lang profile} {locals graph block}
    (lookup : AList.lookup ssa.functions ssa.entry = some (locals, graph))
    (found : graph.blocks.find? (·.id == graph.entry) = some block)
    (empty : block.params = []) :
    (ssa.regView (language := language)).entryState.instruction = 0 := by
  unfold RegView.entryState
  dsimp only
  rw [show (ssa.regView (language := language)).metaView.entry = ssa.entry from rfl,
    registerGraph lookup]
  simp [Array.find?_map, Function.comp_def, found, decodedHeader, empty]

private theorem paramsRenameEmpty {slice : Slice}
    {env updated : ReferenceSSA.Register.Env slice} {reads dests args}
    (params : SSARenamingCheck.ParamsRename env [] reads updated dests args) :
    reads = [] ∧ updated = env ∧ dests = [] ∧ args = [] := by
  cases params
  exact ⟨rfl, rfl, rfl, rfl⟩

/-- With an empty source entry header, the checked prologue is a single
jump without parameters. It establishes the point at the retained head. -/
theorem entryPrologueStep {slice : Slice}
    {memory : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {witness}
    (static : SSAStaticCheck.StaticFacts memory ssa)
    (entry : SSARenamingCheck.EntryRenames memory ssa memory.entry witness)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) memory) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ q, view.Step view.entryState q ∧
      witness.blockMap memory.entryState.block = some q.block ∧ q.instruction = 0 ∧
      InstructionPoint memory view.metaView
        (SSA.baseOf (language := sliceLanguage slice) ssa memory.entry)
        (witness.entryRho memory.entryState.block) memory.entryState q := by
  have point := (initialInstructionPoint static entry).1
  obtain ⟨locals, src, dst, sourceEntry, prologue, head, edge, updated, dests, args, slots,
    sourceGraph, targetGraph, sourceFound, prologueFound, headFound, retained, _, _, _, _,
    params, prologueBody, _, prologueEnd, slotTypes, slotReads, renamed⟩ := entry
  let view := ssa.regView (language := sliceLanguage slice)
  have sourceBlock := (sourceEntryFetch (language := sliceLanguage slice) sourceGraph sourceFound).1
  have noParams := sourceEntryHasNoParams sourceGraph sourceFound safe
  rw [noParams] at params
  obtain ⟨reads, rfl, rfl, rfl⟩ := paramsRenameEmpty params
  have emptyParams : prologue.params = [] := List.map_eq_nil_iff.mp reads
  have body : prologue.body = [] := prologueBody
  obtain ⟨target, arguments⟩ := edge
  cases slotReads with
  | cons read _ => cases read
  | nil =>
    have headParams : head.params = [] := List.map_eq_nil_iff.mp slotTypes.symm
    have rho : witness.entryRho src.entry = (SSARenamingCheck.CheckEnv.empty :
        SSARenamingCheck.CheckEnv slice).rho := renamed
    have targetFrame : view.entryState.frame = memory.entry := static.header.2.1
    have graph := registerGraph (language := sliceLanguage slice) targetGraph
    have targetBlock : view.entryState.block = dst.entry := by
      change ((view.metaView.graphAt ssa.entry).map CFG.entry).getD ⟨0⟩ = _
      rw [static.header.2.1, graph]
      rfl
    have fetched := registerBlock (ssa := ssa) (q := view.entryState)
      (targetFrame.symm ▸ targetGraph) (targetBlock.symm ▸ prologueFound)
    let q : MemoryRegisters (sliceLanguage slice) profile :=
      {view.entryState with block := target, instruction := 0}
    have emptyHeader : (decodedHeader (language := sliceLanguage slice)
        (lang := sliceLoweringLanguage slice) (graphBase (language := sliceLanguage slice) locals dst)
        head).params = [] := by
      exact congrArg (List.map fun p =>
        (⟨p.1, BIR.register (language := sliceLanguage slice)
          (graphBase (language := sliceLanguage slice) locals dst) p.2⟩ :
          Sigma (MemoryPlace (sliceLanguage slice).operands.Ty))) headParams
    have next := (registerBlock (ssa := ssa) (q := q) (targetFrame.symm ▸ targetGraph) headFound).2
    have zero := registerEntryPC (language := sliceLanguage slice)
      (static.header.2.1.symm ▸ targetGraph) prologueFound emptyParams
    refine ⟨q, ?_, sourceBlock.symm ▸ retained, rfl, ?_⟩
    · change view.StepOutcome view.entryState q false
      refine ⟨[], _, ?_, fetched.2, ?_⟩
      · have foundBody := congrArg (fun ops => some (ops.map
            (decodeRegOp (graphBase (language := sliceLanguage slice) locals dst)))) body
        exact fetched.1.trans foundBody
      · refine ⟨zero, ?_⟩
        change view.metaView.ControlStep view.entryState q
          (lowerSSATerm (graphBase (language := sliceLanguage slice) locals dst) prologue.ending) false
        rw [prologueEnd]
        refine ⟨[], view.entryState, _, ?_, next, ?_, ?_⟩
        · rfl
        · exact (congrArg (List.map Sigma.fst) emptyHeader).symm
        · exact emptyHeader.symm ▸ (show view.metaView.ParamOutcome [] [] q q false from
            Memory.WriteParams.nil q)
    · have same := (congrArg witness.entryRho sourceBlock).trans rho
      apply Eq.mp (congrArg (fun env => InstructionPoint memory view.metaView
        (SSA.baseOf (language := sliceLanguage slice) ssa memory.entry)
        env memory.entryState q) same.symm)
      rcases point with ⟨⟨frame, metadata, backing, sourceDetached, targetDetached,
        sourceUnique, targetUnique, sourceUnaddressed, sharedRanges, sharedBytes, sourceLiveUnique, targetLiveUnique, sourceVirtualUnallocated, targetUnaddressed, targetOwnershipBounded, sourceInitializedLive⟩, virtual⟩
      refine ⟨⟨frame, metadata, ?_, sourceDetached, ?_, sourceUnique, targetUnique,
        sourceUnaddressed, sharedRanges, sharedBytes, sourceLiveUnique, targetLiveUnique, sourceVirtualUnallocated, targetUnaddressed, targetOwnershipBounded, sourceInitializedLive⟩, virtual⟩
      · intro root tracked
        rcases backing root tracked with ⟨frame, live, initialized, moved, materialized,
          zeroValues, bytes, addresses, nextId, ownership⟩
        exact ⟨frame, live, initialized, moved, materialized, zeroValues, bytes, addresses,
          nextId, ownership⟩
      · intro root cls
        obtain ⟨zero, address, fields⟩ := targetDetached root cls
        exact ⟨zero, address, fields⟩

end Fetch

section Support

variable {slice : Slice} {profile : Profile}
variable {memory : Memory (sliceLoweringLanguage slice) profile} {occ : Occurrence}
variable {origin : Origin} {t : IntTy}
variable {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
variable {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
variable {checks : List OperationCheck} {addresses : List (Sigma (MemoryPlace EarlyTy))}

/-- Specialize the registry preflight to a fetched residual plain add. -/
theorem residualSupportAt
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks addresses⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual) :
    addresses = [] ∧ ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow := by
  obtain ⟨locals, graph, block, idx, fnMem, blockMem, _, _, opAt⟩ := fetched
  unfold Memory.SSAResidualChecksSupported at supported
  dsimp only at supported
  have support := List.all_eq_true.mp
    (List.all_eq_true.mp (List.all_eq_true.mp supported _ fnMem) _ blockMem)
    _ (List.mem_of_getElem? opAt)
  dsimp only at support
  obtain ⟨active, member, disp⟩ := residual
  rw [Bool.or_eq_true] at support
  rcases support with discharged | checked
  · have absent := List.all_eq_true.mp discharged active member
    simp [disp] at absent
  · obtain ⟨shape, each⟩ := Bool.and_eq_true_iff.mp checked
    obtain ⟨shape, _⟩ := Bool.and_eq_true_iff.mp shape
    obtain ⟨_, noAddresses⟩ := Bool.and_eq_true_iff.mp shape
    refine ⟨List.isEmpty_iff.mp noAddresses, fun check member disp => ?_⟩
    have thisCheck := List.all_eq_true.mp each check member
    simpa [disp, Bool.and_eq_true, and_comm] using thisCheck

end Support

/-- Each active check on a supported residual addition is the width-specific
overflow test. Discharged checks can carry arbitrary metadata. -/
private theorem residual_firstTrap {slice : Slice} {checks : List OperationCheck}
    (supported : ∀ check ∈ checks, check.disposition = .residual →
      check.discriminator = 0 ∧ check.trap = .overflow)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (t : IntTy) (x y : Int) :
    Memory.firstTrap (language := sliceLanguage slice) (.operator (.arithmetic (.plain .add)))
      [.scalar (.int t x), .scalar (.int t y)] checks =
      if checked t .add x y = .error .overflow then some .overflow else none := by
  unfold Memory.firstTrap
  generalize found : List.find? (fun check =>
    check.disposition == .residual && (sliceLanguage slice).checkTrap
      (.operator (.arithmetic (.plain .add))) check.discriminator
      [.scalar (.int t x), .scalar (.int t y)]) checks = selected
  cases selected with
  | none =>
    obtain ⟨check, member, disp⟩ := residual
    obtain ⟨disc, _⟩ := supported check member disp
    have absent := List.find?_eq_none.mp found check member
    rw [disc] at absent
    change ¬ (check.disposition == .residual &&
      ((t == t) && decide (checked t .add x y = .error .overflow))) = true at absent
    have noOverflow : checked t .add x y ≠ .error .overflow := by
      intro overflow
      simp [disp, overflow] at absent
    simp [noOverflow]
  | some check =>
    have member := List.mem_of_find?_eq_some found
    have active := List.find?_some found
    have disp : check.disposition = .residual :=
      eq_of_beq (Bool.and_eq_true_iff.mp active).1
    obtain ⟨disc, trap⟩ := supported check member disp
    have test := (Bool.and_eq_true_iff.mp active).2
    rw [disc] at test
    change ((t == t) && decide (checked t .add x y = .error .overflow)) = true at test
    have overflow : checked t .add x y = .error .overflow := by
      simpa using test
    simp [trap, overflow]

theorem residual_sum (t : IntTy) (x y : Int)
    (noOverflow : checked t .add x y ≠ .error .overflow) :
    plain t .add x y = .ok (wrapping t .add x y) := by
  have ok : ∃ r, checked t .add x y = .ok r := by
    change ∃ r, inRangeOr t (x + y) = .ok r
    unfold inRangeOr
    split
    · exact ⟨x + y, rfl⟩
    · exact (noOverflow (by simp [checked, inRangeOr, *])).elim
  obtain ⟨r, outcome⟩ := ok
  rw [wrapping_of_checked t .add x y r outcome]
  exact (plain_ok_iff t .add x y r).mpr outcome

section Execute

variable {slice : Slice} {profile : Profile}

/-- The true arm has exactly the source instruction's trap. The result
comparison at program level additionally uses the shared origin and project. -/
theorem residual_trap {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (overflow : checked t .add x y = .error .overflow) :
    memory.instructionTrap p
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) =
      some .overflow := by
  change (memory.readArgs (.cons lhs (.cons rhs .nil)) p).bind
    (fun r => Memory.firstTrap (.operator (.arithmetic (.plain .add))) r.1 checks) = _
  rw [read]
  simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, overflow]

/-- The false arm commits exactly the wrapped sum. The reference continuation
carries it as a register argument and, for a materialized destination, writes
it via its initial assignment. -/
theorem residual_step {memory : Memory (sliceLoweringLanguage slice) profile} {p afterReads stored : MemoryRegisters (sliceLanguage slice) profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {lhs rhs : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)} {checks : List OperationCheck}
    {x y : Int} {occ : Occurrence} {origin : Origin}
    (read : memory.readArgs (.cons lhs (.cons rhs .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], afterReads))
    (supported : memory.SSAResidualChecksSupported = true)
    (fetched : memory.InstructionAt occ
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []⟩)
    (residual : ∃ check ∈ checks, check.disposition = .residual)
    (noOverflow : checked t .add x y ≠ .error .overflow)
    (unaddressed : (Memory.operationStore afterReads false).addressedValues = [])
    (writes : memory.Writes afterReads dst (.scalar (.int t (wrapping t .add x y))) stored) :
    memory.InstructionStep p stored.advance false
      (.op (opcode := .arithmetic (.plain .add)) dst () (.cons lhs (.cons rhs .nil)) checks []) := by
  refine ⟨_, afterReads, [], .scalar (.int t (wrapping t .add x y)), [], _, stored, read, ?_, rfl, ?_, rfl, ?_, ?_⟩
  · simp [residual_firstTrap (residualSupportAt supported fetched residual).2 residual, noOverflow]
  · refine ⟨rfl, ?_, rfl, rfl⟩
    change (if t = t ∧ t = t ∧ t = t ∧ t = t then
      (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = _
    simp [residual_sum t x y noOverflow, Res.map, Res.bind]
  · simpa only [Memory.prepareAddresses_nil, Memory.applyOperation_id unaddressed, Bool.or_self,
      Bool.false_eq_true, ite_false] using writes
  · exact (congrArg (fun effects => { stored.advance with effects }) (List.append_nil stored.effects)).symm

private abbrev SliceState (slice : Slice) (profile : Profile) :=
  MemoryRegisters (sliceLanguage slice) profile

private abbrev SliceRho (slice : Slice) :=
  Rho EarlyTy (sliceLoweringLanguage slice).literal

/-- Both PCs identify the segment boundary described by the guard witness. -/
structure GuardPoints (q guard : SliceState slice profile) (target : Occurrence) : Prop where
  frame : q.frame = target.fn
  block : q.block = target.block
  slot : target.slot = .instruction q.instruction
  guardFrame : guard.frame = q.frame
  guardBlock : guard.block = q.block
  guardPC : guard.instruction = q.instruction + 1

/-- The register-view prefix of a checked add, ending at its actual branch.
The writes are the target machine's ordered parameter batch. -/
theorem ResidualGuard.fetchSteps
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn origin t sum flag lhs rhs target edge next param}
    {q guard endState : SliceState slice profile} {addMode branchMode : Bool}
    (witness : ResidualGuard (language := sliceLanguage slice) ssa fn origin t sum flag lhs rhs target edge next param)
    (points : GuardPoints q guard target)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState branchMode) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    addMode = false ∧ machine.InstructionStepWith q guard false true
      (decodeInst base (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) ∧
    ∃ yes trap graph locals,
      AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (·.id == yes.target) = some trap ∧ yes.arguments = [] ∧
      trap.params = [] ∧ trap.body = [] ∧
      trap.ending = .trap .overflow origin ∧
      graph.blocks.find? (·.id == edge.target) = some next ∧ next.id = edge.target ∧
      (∃ i : Nat, edge.arguments[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ∧
        next.params[i]? = some ⟨(sliceLoweringLanguage slice).intTy t, param⟩) ∧
      machine.ControlStep guard endState (lowerSSATerm base (.branch (.value flag) yes edge)) branchMode := by
  obtain ⟨locals, graph, block, idx, lookup, _, found, _, _, slot, last, op, nextFound, unique, paired⟩ := witness.stored
  have idxEq : q.instruction = idx := OccurrenceSlot.instruction.inj (points.slot.symm.trans slot)
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have fnEq : q.frame = fn := points.frame.trans witness.function
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (fnEq.symm ▸ lookup) (points.block.symm ▸ found)
  obtain ⟨bodyGuard, headerGuard⟩ := registerBlock (ssa := ssa) (q := guard)
    ((points.guardFrame.trans fnEq).symm ▸ lookup) ((points.guardBlock.trans points.block).symm ▸ found)
  obtain ⟨_, _, yes, trap, ending, yesArgs, trapMem, trapId, trapParams, trapBody, trapEnd,
    _, nextId, _, _, i, arg, bound⟩ := paired
  have addStep := (viewOutcome body header).mp add
  rw [List.getElem?_map, idxEq, op] at addStep
  have branchStep := (viewOutcome bodyGuard headerGuard).mp branch
  have guardPC : guard.instruction = block.body.length := (points.guardPC.trans (congrArg (· + 1) idxEq)).trans last
  rw [List.getElem?_map, List.getElem?_eq_none_iff.mpr (Nat.le_of_eq guardPC.symm)] at branchStep
  change _ ∧ _ at branchStep
  dsimp only
  rw [baseEq]
  have opMem := List.mem_of_getElem? op
  have defs : ∀ reg ∈ opDefs (.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)),
      reg ∈ graphDefs graph := fun reg mem =>
    List.mem_flatMap.mpr ⟨block, by simpa using Array.mem_of_find?_eq_some found,
      List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, opMem, mem⟩)⟩
  have normal : addMode = false := by
    cases addMode with
    | false => rfl
    | true =>
      exact (Memory.addWithOverflow_virtual_cannot_exhaust
        (registerClass (fnEq.symm ▸ lookup) ⟨_, sum⟩ (defs _ (by simp [opDefs, destDefs])))
        (registerClass (fnEq.symm ▸ lookup) ⟨_, flag⟩ (defs _ (by simp [opDefs, destDefs])))
        addStep).elim
  subst addMode
  have trapFound := trapId ▸ Concrete.Memory.findBlock_of_mem unique trapMem
  refine ⟨rfl, addStep, yes, trap, graph, locals, lookup, trapFound, yesArgs, trapParams, trapBody, trapEnd,
    nextFound, nextId, ⟨i, arg, bound⟩, ?_⟩
  have lowered := branchStep.2
  change (ssa.regView (language := sliceLanguage slice)).metaView.ControlStep guard endState (lowerSSATerm (graphBase locals graph) block.ending) branchMode at lowered
  rw [ending] at lowered
  exact lowered

open ReferenceSSA.Register (carryBindings continuationPlan)

abbrev residualCarries {memory : Memory (sliceLoweringLanguage slice) profile}
    (fn : FnId) (before : SliceRho slice) {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) :=
  carryBindings ((AList.lookup memory.storage fn).getD []) before
    (if dst.storage = .virtual then some dst.logical.root else none)

/-- At the continuation, the wrapped result and the carried local values
are bound in transfer order. A materialized result is pending in the first
parameter until the continuation executes its leading assignment. -/
def ResidualContinuationValues (source : Memory (sliceLoweringLanguage slice) profile)
    {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (base : Nat) (roots : List PlaceId)
    (next : SSABlock (sliceLoweringLanguage slice)) (p q : SliceState slice profile) : Prop :=
  ∃ value carried,
    source.loadValue (language := sliceLanguage slice) p dst = some value ∧
    roots.mapM (AList.lookup p.virtualValues) = some carried ∧
    next.params.mapM (fun param => AList.lookup q.virtualValues ⟨base + param.2.id⟩) = some (value :: carried)

private theorem skippedCarry {classes : AList PlaceId StorageClass} {before : SliceRho slice}
    {root} {entry : PlaceId × Sigma (SSARead EarlyTy (sliceLoweringLanguage slice).literal)}
    (inCarry : entry ∈ carryBindings classes before (some root)) : entry.1 ≠ root := by
  obtain ⟨⟨key, cls⟩, _, computed⟩ := List.mem_filterMap.mp inCarry
  change (if some root == some key then none else (before key).map (key, ·)) = some entry at computed
  by_cases eq : key = root
  · subst key
    simp at computed
  · cases h : before key with
    | none => simp [h, Ne.symm eq] at computed
    | some value =>
      simp [h, Ne.symm eq] at computed
      exact computed ▸ eq

private theorem nodupRegisterRoots (base : Nat) {ids : List Nat} (nodup : ids.Nodup) :
    (ids.map fun id => (⟨base + id⟩ : PlaceId)).Nodup := by
  induction ids with
  | nil => exact .nil
  | cons id rest ih =>
    obtain ⟨fresh, distinct⟩ := List.nodup_cons.mp nodup
    refine List.nodup_cons.mpr ⟨?_, ih distinct⟩
    rintro member
    obtain ⟨other, inside, eq⟩ := List.mem_map.mp member
    exact fresh (Nat.add_left_cancel (PlaceId.mk.inj eq) ▸ inside)

/-- Safe, reachable source execution at the located instruction. -/
structure ResidualSourcePoint (source : Memory (sliceLoweringLanguage slice) profile)
    (p : SliceState slice profile) (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice))) : Prop where
  safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source
  reached : (Memory.Execution (language := sliceLanguage slice)).finite source p
  running : p.resourceExhausted = false
  fetch : ∃ block, source.blockAt p = some block ∧ block.body[p.instruction]? = some inst

/-- A safe source at a residual add can read its operands on either arm.
A failed operand read permits neither a step nor an overflow observation. -/
theorem ResidualSourcePoint.readArgs
    {source : Memory (sliceLoweringLanguage slice) profile} {p : SliceState slice profile}
    {inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice))} {t dst l r}
    (point : ResidualSourcePoint source p inst)
    (shape : inst.instruction.ResidualPlainAdd t dst l r) :
    ∃ values read, source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some (values, read) := by
  obtain ⟨block, blockAt, pc⟩ := point.fetch
  cases operands : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p with
  | some pair => exact ⟨pair.1, pair.2, rfl⟩
  | none =>
    cases inst with
    | mk origin inst =>
      cases shape with
      | @mk op checks addresses residual =>
        have absent : source.terminalObservation p = none := by
          unfold Memory.terminalObservation
          rw [point.running]
          simp only [Bool.false_eq_true, ite_false, blockAt, bind, Option.bind, pc, Memory.instructionTrap]
          rw [operands]
        refine (point.safe p ⟨point.reached, ?_, ?_⟩).elim
        · intro next step
          obtain ⟨_, _, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
          have tick := outcome.instructionAt blockAt pc
          obtain ⟨_, _, _, _, _, _, _, read, _⟩ := tick
          have impossible := operands.symm.trans read
          cases impossible
        · intro observation result
          have eq := Memory.execution_result_iff.mp result
          simp [Memory.hostedResult, absent] at eq

private theorem residual_write_from_safe
    {source : Memory (sliceLoweringLanguage slice) profile} {p read : SliceState slice profile}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t)}
    {l r : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    {checks : List OperationCheck} {origin : Origin} {x y : Int}
    (point : ResidualSourcePoint source p
      ⟨origin, .op (opcode := .arithmetic (.plain .add)) dst () (.cons l (.cons r .nil)) checks []⟩)
    (reads : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], read))
    (safeCheck : Memory.firstTrap (language := sliceLanguage slice) (.operator (.arithmetic (.plain .add)))
      [.scalar (.int t x), .scalar (.int t y)] checks = none)
    (noOverflow : checked t .add x y ≠ .error .overflow)
    (unaddressed : (Memory.operationStore read false).addressedValues = []) :
    ∃ stored, source.Writes read dst (.scalar (.int t (wrapping t .add x y))) stored := by
  obtain ⟨block, blockAt, pc⟩ := point.fetch
  have noResult : source.hostedResult p = none := by
    have noTrap : source.instructionTrap p
        (.op (opcode := .arithmetic (.plain .add)) dst () (.cons l (.cons r .nil)) checks []) = none := by
      change (source.readArgs (.cons l (.cons r .nil)) p).bind
        (fun args => Memory.firstTrap (.operator (.arithmetic (.plain .add))) args.1 checks) = _
      rw [reads]
      exact safeCheck
    have absent : source.terminalObservation p = none := by
      unfold Memory.terminalObservation
      rw [point.running]
      simp only [Bool.false_eq_true, ite_false, blockAt, bind, Option.bind, pc, noTrap]
    simp [Memory.hostedResult, absent]
  have step : ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next := by
    by_cases existsTick : ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next
    · exact existsTick
    · refine (point.safe p ⟨point.reached, fun next tick => existsTick ⟨next, tick⟩, ?_⟩).elim
      intro o observed
      have result := Memory.execution_result_iff.mp observed
      rw [noResult] at result
      cases result
  obtain ⟨next, ticks⟩ := step
  obtain ⟨_, mode, outcome⟩ := (Memory.execution_step_iff.mp ticks).exists_outcome
  have tick := outcome.instructionAt blockAt pc
  cases mode with
  | true =>
    obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, impossible, _⟩ := tick
    exact impossible.elim
  | false =>
    obtain ⟨values, after, operands, result, effects, changed, stored, eval, _, args, run, _, write, _⟩ := tick
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans eval))
    change some [] = some operands at args
    cases Option.some.inj args
    obtain ⟨_, evaluated, rfl, rfl⟩ := run
    change (if t = t ∧ t = t ∧ t = t ∧ t = t then
      (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = .ok result at evaluated
    simp [residual_sum t x y noOverflow, Res.map, Res.bind] at evaluated
    cases evaluated
    change source.Writes (Memory.applyOperation read false (Memory.operationStore read false))
      dst (.scalar (.int t (wrapping t .add x y))) stored at write
    rw [Memory.applyOperation_id unaddressed] at write
    exact ⟨stored, write⟩

/-- The continuation consumes captures in order. At each read the source
root and the renamed target operand agree on the value. -/
inductive ResidualCarryAgreement
    (target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (values : AList PlaceId EarlyValue) :
    List (PlaceId × ReferenceSSA.Register.TypedRead slice) → SliceState slice profile → Prop where
  | nil {q} : ResidualCarryAgreement target base values [] q
  | cons {root arg tail q} :
      (∀ value read, target.readValue (language := sliceLanguage slice) q (BIR.operand base arg).2 =
        some (value, read) → AList.lookup values root = some value) →
      (∀ value read, target.readValue (language := sliceLanguage slice) q (BIR.operand base arg).2 =
        some (value, read) → ResidualCarryAgreement target base values tail read) →
      ResidualCarryAgreement target base values ((root, arg) :: tail) q

/-- The carry list is interpreted using the instruction-point environment
at the guard. Earlier captures may consume a register, so each induction
step uses only values the remaining operands can still read. -/
theorem ResidualCarryAgreement.ofEnvironment
    {source target : Memory (sliceLoweringLanguage slice) profile} {base rho p q captures}
    (bound : ∀ entry ∈ captures, rho entry.1 = some entry.2)
    (environment : VirtualEnvironment source target base rho p q) :
    ResidualCarryAgreement target base p.virtualValues captures q := by
  have agreeTable : ∀ entry ∈ captures, ∀ value, operandValue target base q entry.2.2 = some value →
      AList.lookup p.virtualValues entry.1 = some value := by
    intro entry member value loaded
    exact virtualLoad_lookup ((environment _ _ _ (bound entry member)).trans loaded)
  clear bound environment
  induction captures generalizing q with
  | nil => exact .nil
  | cons head tail ih =>
    refine .cons ?_ ?_
    · intro value read evaluated
      exact agreeTable head (.head _) value (operandValue_read evaluated)
    · intro value read evaluated
      apply ih
      intro entry member stored loaded
      exact agreeTable entry (.tail _ member) stored (operandValue_beforeRegisterRead evaluated loaded)

theorem ResidualCarryAgreement.values
    {target : Memory (sliceLoweringLanguage slice) profile} {base values captures q}
    (agreement : ResidualCarryAgreement target base values captures q)
    {carried read}
    (evaluated : target.readOperands (language := sliceLanguage slice)
      (captures.map fun entry => BIR.operand base entry.2) q = some (carried, read)) :
    captures.mapM (fun entry => AList.lookup values entry.1) = some carried := by
  induction captures generalizing q carried read with
  | nil =>
    cases evaluated
    rfl
  | cons head tail ih =>
    cases agreement with
    | cons agree remaining =>
      simp only [List.map_cons, Memory.readOperands, bind, Option.bind] at evaluated
      split at evaluated
      · cases evaluated
      · rename_i first hfirst
        obtain ⟨value, afterHead⟩ := first
        have loaded := agree value afterHead hfirst
        have rest := remaining value afterHead hfirst
        dsimp only at evaluated
        cases readTail : target.readOperands (language := sliceLanguage slice)
            (tail.map fun entry => BIR.operand base entry.2) afterHead with
        | none => rw [readTail] at evaluated; cases evaluated
        | some final =>
          obtain ⟨vs, afterTail⟩ := final
          rw [readTail] at evaluated
          cases evaluated
          simp only [List.mapM_cons, loaded, ih rest readTail, bind, Option.bind]
          rfl

/-- Operand agreement at the fetched add uses the same ordered loads as
the operand derivations. Only the successful arm requires destination
readiness. A materialized write uses source safety at the fetched instruction. -/
structure ResidualAddEntry
    (source target : Memory (sliceLoweringLanguage slice) profile) (base : Nat)
    (fn : FnId) (block : BlockId) (idx : Nat) (before afterReads : SliceRho slice)
    (p q guard : SliceState slice profile) (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (loads : List (SSAOp (sliceLoweringLanguage slice)))
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy (sliceLoweringLanguage slice).bool) : Prop where
  inputs : ∀ l r middle leftLoads rightLoads, loads = leftLoads ++ rightLoads →
    inst.instruction.ResidualPlainAdd t dst l r →
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
    OperandState source target base p q l lhs ∧
    ∀ v pt qt, source.readValue (language := sliceLanguage slice) p l = some (v, pt) →
      target.readValue (language := sliceLanguage slice) q (BIR.registerRead base lhs) = some (v, qt) →
      OperandState source target base pt qt r rhs
  ready : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ x y pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pt) →
    checked t .add x y ≠ .error .overflow →
    (Memory.operationStore pt false).addressedValues = [] ∧
    match dst.storage with
    | .virtual => dst.logical.path = [] ∧ ∃ owners, VirtualRootReady (language := sliceLanguage slice)
        source pt (ty := (sliceLoweringLanguage slice).intTy t) dst.logical.root owners
    | .materialized => ResidualSourcePoint source p inst
  carry : ∀ l r, inst.instruction.ResidualPlainAdd t dst l r → ∀ x y pt,
    source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pt) →
    checked t .add x y ≠ .error .overflow →
    ∀ stored, target.WriteParams
      [⟨_, BIR.register base sum⟩, ⟨_, BIR.register base flag⟩]
      [.scalar (.int t (wrapping t .add x y)), .scalar (.bool false)] q stored false →
    stored.advance = guard →
    ResidualCarryAgreement target base pt.virtualValues (residualCarries (memory := source) fn afterReads dst) guard

/-- The endpoint of the selected overflow edge has no instructions or parameters. -/
structure ResidualTrapAt (rv : RegView (sliceLoweringLanguage slice) profile)
    (q : SliceState slice profile) (origin : Origin) : Prop where
  entry : q.instruction = 0
  body : rv.bodyAt q.frame q.block = some []
  header : ∃ block, rv.metaView.blockAt q = some block ∧
    block.params = [] ∧ block.ending = .trap .overflow origin

theorem ResidualTrapAt.terminalObservation {rv : RegView (sliceLoweringLanguage slice) profile}
    {q : SliceState slice profile} {origin : Origin}
    (trap : ResidualTrapAt rv q origin) (running : q.resourceExhausted = false) :
    rv.terminalObservation q =
      (do
        let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped .overflow origin.operation) | none
        return .trapped status kind origin.lexical
          (trapDiagnostic rv.metaView.project kind origin.operation origin.lexical)) := by
  obtain ⟨pc, body, _, found, _, ending⟩ := trap
  simp [RegView.terminalObservation, running, body, found, pc, ending] <;> rfl

/-- The decoded block fetches the ordered operand loads at the stored
positions before the add. -/
theorem InstRenames.ResidualAdd.fetchLoads
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume) :
    ∃ body addIdx,
      occurrence.slot = .instruction addIdx ∧ loads.length ≤ addIdx ∧
      (ssa.regView (language := sliceLanguage slice)).bodyAt fn occurrence.block = some body ∧
      ∀ i < loads.length, body[addIdx - loads.length + i]? =
        loads[i]?.map (decodeRegOp (SSA.baseOf (language := sliceLanguage slice) ssa fn)) := by
  obtain ⟨locals, graph, stored, addIdx, lookup, _, found, _, _, slot, _, _, _, _, _⟩ :=
    rename.guard.stored
  have interval := rename.loadInterval locals graph stored addIdx (rename.guard.function.symm ▸ lookup) found slot
  let point : SliceState slice profile :=
    { (ssa.regView (language := sliceLanguage slice)).entryState with frame := fn, block := occurrence.block }
  have body := (registerBlock (ssa := ssa) (q := point) lookup found).1
  refine ⟨_, addIdx, slot, interval.1, body, ?_⟩
  intro i inside
  rw [List.getElem?_map, interval.fetch inside, SSA.baseOf_of_lookup lookup]

theorem StoredLoadPrefix.atOperation
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads op}
    (stored : StoredLoadPrefix ssa fn block idx loads op)
    {q next : SliceState slice profile} {exhausting}
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx) :
    let view := ssa.regView (language := sliceLanguage slice)
    view.StepOutcome q next exhausting ↔
      view.opStep q next (decodeRegOp (SSA.baseOf ssa fn) op) exhausting := by
  obtain ⟨locals, graph, image, lookup, found, _, fetched⟩ := stored.stored
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (frame.symm ▸ lookup) (atBlock.symm ▸ found)
  apply (viewOutcome body header).trans
  rw [List.getElem?_map, pc, fetched, SSA.baseOf_of_lookup lookup]
  rfl

theorem StoredLoadPrefix.observationAtOperation
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads op}
    (stored : StoredLoadPrefix ssa fn block idx loads op)
    {q : SliceState slice profile}
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx)
    (running : q.resourceExhausted = false) :
    let view := ssa.regView (language := sliceLanguage slice)
    view.terminalObservation q = (do
      let (kind, origin) ← view.opTrap q (decodeRegOp (SSA.baseOf ssa fn) op)
      let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind origin.operation) | none
      return .trapped status kind origin.lexical
        (trapDiagnostic view.metaView.project kind origin.operation origin.lexical)) := by
  obtain ⟨locals, graph, image, lookup, found, _, fetched⟩ := stored.stored
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (frame.symm ▸ lookup) (atBlock.symm ▸ found)
  dsimp only
  unfold RegView.terminalObservation
  rw [running, body, header]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [List.getElem?_map, pc, fetched, SSA.baseOf_of_lookup lookup]
  rfl

private theorem StoredLoadPrefix.loadStep
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block addIdx loads op}
    (prefixLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    {q after : SliceState slice profile} {ty : EarlyTy} {place : Place EarlyTy ty}
    {reg : SSAValue EarlyTy ty} {site mode exhausting} {i : Nat}
    (frame : q.frame = fn) (targetBlock : q.block = block)
    (atLoad : q.instruction = addIdx - loads.length + i)
    (load : loads[i]? = some (.synthetic site (.load mode reg place)))
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q after exhausting) :
    let rv := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    rv.metaView.classAt q.frame (BIR.register (language := sliceLanguage slice) base reg).logical.root = some .virtual ∧
      rv.opStep q after (decodeRegOp base (.synthetic site (.load mode reg place))) exhausting := by
  obtain ⟨locals, graph, stored, lookup, found, interval, _⟩ := prefixLoads.stored
  have inGraph : stored ∈ graph.blocks.toList := by simpa using Array.mem_of_find?_eq_some found
  have inside : i < loads.length := (List.getElem?_eq_some_iff.mp load).choose
  have fetched := (interval.fetch inside).trans load
  have defInGraph : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨stored, inGraph, List.mem_append_right _
      (List.mem_flatMap.mpr ⟨_, List.mem_of_getElem? fetched, .head _⟩)⟩
  have regClass := registerClass_of_def (frame.symm ▸ lookup) defInGraph
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) (frame.symm ▸ lookup) (targetBlock.symm ▸ found)
  have targetTick := (viewOutcome body header).mp tick
  rw [List.getElem?_map, atLoad, fetched] at targetTick
  dsimp only
  rw [SSA.baseOf_of_lookup lookup]
  exact ⟨regClass, targetTick⟩

theorem StoredLoadPrefix.registerClass {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block addIdx loads op} (storedLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    {ty : EarlyTy} {reg : SSAValue EarlyTy ty} (defined : ⟨ty, reg⟩ ∈ opDefs op) :
    (ssa.regView (language := sliceLanguage slice)).metaView.classAt fn
      (BIR.register (language := sliceLanguage slice) (SSA.baseOf (language := sliceLanguage slice) ssa fn) reg).logical.root =
      some .virtual := by
  obtain ⟨locals, graph, image, lookup, found, _, fetched⟩ := storedLoads.stored
  have inGraph : image ∈ graph.blocks.toList := by simpa using Array.mem_of_find?_eq_some found
  have inDefs : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨image, inGraph, List.mem_append_right _
      (List.mem_flatMap.mpr ⟨op, List.mem_of_getElem? fetched, defined⟩)⟩
  rw [SSA.baseOf_of_lookup lookup]
  exact registerClass_of_def lookup inDefs

private abbrev IndexedRead (slice : Slice) :=
  Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) × Option Nat

/-- Ordered operand evaluation. A materialized operand takes the next
stored load step while the other reads advance only the source state. -/
inductive OperandLoadRun
    (source : Memory (sliceLoweringLanguage slice) profile)
    (ssa : SSA (sliceLoweringLanguage slice) profile)
    (fn : FnId) (block : BlockId)
    (loads : List (SSAOp (sliceLoweringLanguage slice))) (addIdx : Nat)
    :
    Nat → List (IndexedRead slice) →
      SliceState slice profile → SliceState slice profile → SliceState slice profile → Prop where
  | nil {p q} (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = addIdx) :
      OperandLoadRun source ssa fn block loads addIdx loads.length [] p q q
  | skip {i p q read endState reads ty operand value site rho after targetOperand}
      (rename : ReadRenames (language := sliceLanguage slice) site rho (ty := ty) operand [] targetOperand after)
      (evaluated : source.readValue (language := sliceLanguage slice) p (ty := ty) operand = some (value, read))
      (tail : OperandLoadRun source ssa fn block loads addIdx i reads read q endState) :
      OperandLoadRun source ssa fn block loads addIdx i ((⟨ty, operand⟩, none) :: reads) p q endState
  | cons {i p q intermediate endState reads exhausting site mode ty place reg}
      (frame : q.frame = fn) (atBlock : q.block = block)
      (pc : q.instruction = addIdx - loads.length + i)
      (load : loads[i]? = some (.synthetic site (.load (ty := ty) mode reg place)))
      (tracked : ∃ rootTy, source.rootType p.frame place.root = some rootTy ∧
        source.classAt p.frame place.root = some .materialized)
      (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q intermediate exhausting)
      (tail : ∀ value read, source.readValue (language := sliceLanguage slice) p
          (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, read) →
        OperandLoadRun source ssa fn block loads addIdx (i + 1) reads read intermediate endState) :
      OperandLoadRun source ssa fn block loads addIdx i
        ((⟨ty, mode.toMemoryRead ⟨place, .materialized⟩⟩, some i) :: reads) p q endState

private theorem StoredLoadPrefix.loadDefinitionsDistinct
    {ssa : SSA (sliceLoweringLanguage slice) profile}
    (wf : ssa.WF (language := sliceLanguage slice))
    {fn block addIdx loads op} (prefixLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    {i j : Nat} (ordered : i < j) {leftTy rightTy : EarlyTy}
    {left : SSAValue _ leftTy} {right : SSAValue _ rightTy}
    {leftSite rightSite leftMode rightMode leftPlace rightPlace}
    (first : loads[i]? = some (.synthetic leftSite (.load leftMode left leftPlace)))
    (second : loads[j]? = some (.synthetic rightSite (.load rightMode right rightPlace))) :
    left.id ≠ right.id := by
  obtain ⟨locals, graph, stored, lookup, found, interval, _⟩ := prefixLoads.stored
  have inGraph : stored ∈ graph.blocks.toList := by simpa using Array.mem_of_find?_eq_some found
  have body : stored.body = stored.body.take (addIdx - loads.length) ++ loads ++ stored.body.drop addIdx := by
    have take : (stored.body.take addIdx).take (addIdx - loads.length) =
        stored.body.take (addIdx - loads.length) := by
      rw [List.take_take, Nat.min_eq_left (Nat.sub_le ..)]
    calc
      stored.body = stored.body.take addIdx ++ stored.body.drop addIdx := (List.take_append_drop ..).symm
      _ = (((stored.body.take addIdx).take (addIdx - loads.length)) ++
          ((stored.body.take addIdx).drop (addIdx - loads.length))) ++ stored.body.drop addIdx :=
        congrArg (· ++ stored.body.drop addIdx) (List.take_append_drop ..).symm
      _ = _ := by rw [take, interval.2]
  have unique := wf.1.formed.defsNodup _ (AList.lookup_mem lookup)
  obtain ⟨prefixBlocks, suffixBlocks, split⟩ := List.append_of_mem inGraph
  simp only [graphDefs, split, List.flatMap_append, List.flatMap_cons, blockDefs, List.map_append,
    List.nodup_append] at unique
  have opsUnique := unique.2.1.1.2.1
  rw [congrArg (List.flatMap opDefs) body] at opsUnique
  simp only [List.flatMap_append, List.map_append, List.nodup_append] at opsUnique
  have loadUnique : ((loads.flatMap opDefs).map fun reg => reg.2.id).Nodup :=
    opsUnique.1.2.1
  have pairwise : List.Pairwise (fun a b : SSAOp (sliceLoweringLanguage slice) =>
      ∀ x ∈ (opDefs a).map (fun reg => reg.2.id),
        ∀ y ∈ (opDefs b).map (fun reg => reg.2.id), x ≠ y) loads := by
    rw [List.map_flatMap] at loadUnique
    exact (List.pairwise_flatMap.mp loadUnique).2
  obtain ⟨hi, leftEq⟩ := List.getElem?_eq_some_iff.mp first
  obtain ⟨hj, rightEq⟩ := List.getElem?_eq_some_iff.mp second
  have disjoint := List.pairwise_iff_getElem.mp pairwise i j hi hj ordered
  rw [leftEq, rightEq] at disjoint
  exact disjoint _ (by simp [opDefs]) _ (by simp [opDefs])

/-- A run preserves earlier temporary definitions and leaves each loaded
operand readable at the add. The logical source reads are evaluated in
their original order, including any reads without a synthetic load. -/
theorem StoredLoadPrefix.simulateLoadPrefix
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile}
    (wf : ssa.WF (language := sliceLanguage slice))
    {fn block addIdx loads op} (prefixLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    {i reads p q final}
    (initial : InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView p q)
    (run : OperandLoadRun source ssa fn block loads addIdx i reads p q final) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    (∀ j < i, ∀ {ty : EarlyTy} (reg : SSAValue _ ty) {site mode place value},
      loads[j]? = some (.synthetic site (.load mode reg place)) →
      machine.loadValue q (BIR.register base reg) = some value →
      machine.loadValue final (BIR.register base reg) = some value) ∧
    ∃ values read,
      source.readOperands (language := sliceLanguage slice) (reads.map Prod.fst) p = some (values, read) ∧
      final.frame = fn ∧ final.block = block ∧ final.instruction = addIdx ∧
      InstructionBacking source machine read final ∧
      ∀ (row : IndexedRead slice) value, (row, value) ∈ reads.zip values →
        ∀ {j : Nat} {ty : EarlyTy} (reg : SSAValue _ ty) {site mode place},
          row.2 = some j → loads[j]? = some (.synthetic site (.load mode reg place)) →
          machine.loadValue final (BIR.register base reg) = some value := by
  dsimp only
  induction run with
  | nil frame block pc =>
    exact ⟨by intros; assumption, [], _, rfl, frame, block, pc, initial, fun _ _ mem => nomatch mem⟩
  | @skip i p q read endState reads ty operand value site rho after targetOperand rename evaluated tail ih =>
    obtain ⟨preserved, values, last, rest, frame, block, pc, finalBacking, loaded⟩ :=
      ih (initial.afterVirtualRead rename evaluated)
    refine ⟨preserved, value :: values, last, ?_, frame, block, pc, finalBacking, ?_⟩
    · change (do
        let (v, after) ← source.readValue p operand
        let (vs, done) ← source.readOperands (reads.map Prod.fst) after
        some (v :: vs, done)) = _
      with_unfolding_all rw [evaluated]
      change (do
        let (vs, done) ← source.readOperands (reads.map Prod.fst) read
        some (value :: vs, done)) = _
      with_unfolding_all rw [rest]
      rfl
    · intro row value member j ty reg site mode place position defined
      rcases List.mem_cons.mp member with eq | later
      · cases eq
        cases position
      · exact loaded _ _ later _ position defined
  | @cons i p q intermediate endState reads exhausting site mode ty place reg frame block pc load tracked tick tail ih =>
    obtain ⟨regClass, step⟩ := StoredLoadPrefix.loadStep prefixLoads frame block pc load tick
    obtain ⟨_, value, pt, evaluated, loaded, preserves⟩ :=
      syntheticLoad_simulates initial.metadata (initial.frame ▸ tracked) (initial.backing _ tracked).symm regClass step
    obtain ⟨_, sourceValue, sourceRead, other, backing⟩ := initial.afterSyntheticLoad tracked regClass step
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans other))
    obtain ⟨preserved, values, finalRead, rest, finalFrame, finalBlock, finalPC, finalBacking, later⟩ :=
      ih value pt evaluated backing
    refine ⟨?_, value :: values, finalRead, ?_, finalFrame, finalBlock, finalPC, finalBacking, ?_⟩
    · intro j earlier oldTy oldReg oldSite oldMode oldPlace old prior had
      exact preserved j (by omega) oldReg prior
        (preserves oldReg (prefixLoads.loadDefinitionsDistinct wf earlier prior load) had)
    · change (do
        let (v, after) ← source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩)
        let (vs, last) ← source.readOperands (reads.map Prod.fst) after
        some (v :: vs, last)) = _
      with_unfolding_all rw [evaluated]
      change (do
        let (vs, last) ← source.readOperands (reads.map Prod.fst) pt
        some (value :: vs, last)) = _
      with_unfolding_all rw [rest]
      rfl
    · intro row v member j regTy dest site' mode' place' position defined
      rcases List.mem_cons.mp member with eq | member
      · cases eq
        simp only [Option.some.injEq] at position
        subst j
        have same := Option.some.inj (load.symm.trans defined)
        cases same
        exact preserved i (by omega) reg load loaded
      · exact later _ _ member _ position defined

/-- A register outside the load definitions has the same value before
and after the entire interval. -/
theorem StoredLoadPrefix.preservesOperand
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block addIdx loads op}
    (prefixLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    {i reads p q final ty} (operand : SSARead EarlyTy (sliceLoweringLanguage slice).literal ty)
    (initial : InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView p q)
    (run : OperandLoadRun source ssa fn block loads addIdx i reads p q final)
    (fresh : ∀ reg, operand = .value reg → ∀ (j : Nat) (loadTy : EarlyTy) (temp : SSAValue _ loadTy)
      (site : CFGSite) (mode : ReadMode) (place : Place _ loadTy),
      loads[j]? = some (.synthetic site (.load mode temp place)) → reg.id ≠ temp.id) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    operandValue machine base final operand = operandValue machine base q operand := by
  dsimp only
  induction run with
  | nil => rfl
  | skip rename evaluated _ ih =>
    exact ih (initial.afterVirtualRead rename evaluated)
  | @cons i p q intermediate endState reads exhausting site mode loadTy place temp frame block pc load tracked tick tail ih =>
    obtain ⟨registerClass, step⟩ := prefixLoads.loadStep frame block pc load tick
    obtain ⟨rfl, value, read, evaluated, backing⟩ :=
      initial.afterSyntheticLoad tracked registerClass step
    rw [ih value read evaluated backing]
    cases operand with
    | literal => rfl
    | value reg =>
      have targetTracked : ∃ rootTy, source.rootType q.frame place.root = some rootTy ∧
          source.classAt q.frame place.root = some .materialized := initial.frame ▸ tracked
      have physical := (initial.metadata.classes _ _ targetTracked).trans targetTracked.choose_spec.2
      exact syntheticLoad_preserves_register physical registerClass
        (fresh reg rfl i loadTy temp site mode place load) step

def operandLoadIndex {α : Type} (start : Nat) (ops : List α) : Option Nat :=
  if ops.isEmpty then none else some start

private theorem operandAgreement
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {source target : Memory lang profile} {site base p q after ty before next ops operand value}
    {read : MemoryRead _ lang.literal ty}
    (rename : ReadRenames (language := language) site before read ops operand next)
    (evaluated : source.readValue p read = some (value, after))
    (virtual : VirtualEnvironment source target base before p q)
    (loaded : ∀ (reg : SSAValue _ ty) (mode : ReadMode) (place : Place _ ty),
      ops = [.synthetic site (.load mode reg place)] →
      target.loadValue q (BIR.register base reg) = some value) :
    operandValue target base q operand = some value := by
  cases rename with
  | literal => exact virtual.operand (site := site) .literal rfl evaluated
  | virtualCopy slot => exact virtual.operand (site := site) (.virtualCopy slot) rfl evaluated
  | virtualMove slot => exact virtual.operand (site := site) (.virtualMove slot) rfl evaluated
  | materializedCopy | materializedMove => exact loaded _ _ _ rfl

open ReferenceSSA.Register in
private theorem loadFresh {slice : Slice} {env : Env slice}
    {loads tail : Body slice} (fresh : env.AvoidsDefs (loads ++ tail))
    {root ty} {reg : SSAValue EarlyTy ty} (slot : env root = some ⟨ty, .value reg⟩)
    {j : Nat} {loadTy : EarlyTy} {temp : SSAValue EarlyTy loadTy}
    {site : CFGSite} {mode : ReadMode} {place : Place EarlyTy loadTy}
    (load : loads[j]? = some (.synthetic site (.load mode temp place))) : reg.id ≠ temp.id :=
  fresh root ty reg slot _ (List.mem_append_left _ (List.mem_iff_getElem?.mpr ⟨j, load⟩)) ⟨loadTy, temp⟩
    (by simp [opDefs])

/-- The physical reads consume one target load each, in source order. -/
def operandReadIndex {Ty : Type} {Literal : Ty → Type} (start : Nat)
    (read : Sigma (MemoryRead Ty Literal)) : Option Nat :=
  match read.2 with
  | .literal _ => none
  | .copy place | .move place => if place.storage = .materialized then some start else none

def indexedOperandReads {slice : Slice} (start : Nat)
    (reads : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal))) : List (IndexedRead slice) :=
  match reads with
  | [] => []
  | read :: tail =>
    let idx := operandReadIndex start read
    (read, idx) :: indexedOperandReads (slice := slice) (if idx.isSome then start + 1 else start) tail

private theorem indexedOperandReads_source {slice : Slice} (start : Nat)
    (reads : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal))) :
    (indexedOperandReads (slice := slice) start reads).map Prod.fst = reads := by
  induction reads generalizing start with
  | nil => rfl
  | cons head tail ih => simp only [indexedOperandReads, List.map_cons, ih]

private theorem ReadRenames.loadIndex {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {site start before after ty loads operand}
    {read : MemoryRead _ lang.literal ty}
    (rename : ReadRenames (language := language) site before read loads operand after) :
    operandReadIndex start ⟨ty, read⟩ = operandLoadIndex start loads ∧
    (if (operandReadIndex start ⟨ty, read⟩).isSome then start + 1 else start) =
      start + loads.length := by
  cases rename <;> exact ⟨rfl, rfl⟩

/-- Evaluate renamed operands against the end of the load prefix. The
environment follows the logical source reads, while every loaded operand
is obtained at its exact position in the prefix. -/
private theorem OperandsRename.prepared
    {source target : Memory (sliceLoweringLanguage slice) profile} {base site index start before after}
    {reads loads operands} {p q read : SliceState slice profile} {values}
    (rename : OperandsRename (language := sliceLanguage slice) site index before reads loads operands after)
    (environment : VirtualEnvironment source target base before p q)
    (evaluated : source.readOperands reads p = some (values, read))
    (loaded : ∀ (row : IndexedRead slice) value, (row, value) ∈ (indexedOperandReads start reads).zip values →
      ∀ (j : Nat) (ty : EarlyTy) (reg : SSAValue EarlyTy ty) (site : CFGSite) (mode : ReadMode)
        (place : Place EarlyTy ty),
        row.2 = some (start + j) → loads[j]? = some (.synthetic site (.load mode reg place)) →
        target.loadValue q (BIR.register base reg) = some value) :
    operands.mapM (fun arg => operandValue target base q arg.2) = some values ∧
      VirtualEnvironment source target base after read q := by
  induction rename generalizing start p values with
  | nil =>
    cases evaluated
    exact ⟨rfl, environment⟩
  | @cons index before middle after headLoads tailLoads reads operands ty src arg head tail ih =>
    obtain ⟨⟨v, pt⟩, first, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨vs, done⟩, restRead, same⟩ := Option.bind_eq_some_iff.mp rest
    change some (v :: vs, done) = some (values, read) at same
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj same)
    obtain ⟨pos, next⟩ := head.loadIndex (start := start)
    have agree := operandAgreement head first environment (by
      intro reg mode place emitted
      have firstLoad : (headLoads ++ tailLoads)[0]? = some (.synthetic (site index) (.load mode reg place)) := by
        rw [emitted]
        rfl
      exact loaded _ v (.head _) 0 ty reg (site index) mode place
        (by
          change operandReadIndex start ⟨ty, src⟩ = some (start + 0)
          rw [pos, emitted]; rfl) firstLoad)
    obtain ⟨tailValues, finalEnvironment⟩ :=
      ih (start := start + headLoads.length) (environment.afterRead head first) restRead (by
        intro row value member j argTy reg loadSite mode place position defined
        have linked : (row, value) ∈
            (indexedOperandReads start (⟨ty, src⟩ :: reads)).zip (v :: vs) := by
          change (row, value) ∈ _ :: (indexedOperandReads (slice := slice)
            (if (operandReadIndex start ⟨ty, src⟩).isSome then start + 1 else start) reads).zip vs
          exact .tail _ (next.symm ▸ member)
        exact loaded row value linked (headLoads.length + j) argTy reg loadSite mode place
          (by simpa only [Nat.add_assoc] using position)
          (by rw [List.getElem?_append_right (by omega), Nat.add_sub_cancel_left]; exact defined))
    exact ⟨by simp [List.mapM_cons, agree, tailValues, bind, Option.bind], finalEnvironment⟩

/-- A successful sequence of target operand reads returns exactly the
values available at its start. Earlier moves can remove entries but cannot
supply values to a later read. -/
theorem registerOperandValues_of_readOperands
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {target : Memory lang profile} {base q read values}
    {operands : List (Sigma (SSARead _ lang.literal))}
    (evaluated : target.readOperands (operands.map (BIR.operand base)) q = some (values, read)) :
    operands.mapM (fun arg => operandValue target base q arg.2) = some values := by
  induction operands generalizing q values with
  | nil =>
    cases evaluated
    rfl
  | cons operand operands ih =>
    obtain ⟨ty, operand⟩ := operand
    obtain ⟨⟨v, next⟩, first, rest⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨vs, done⟩, restRead, same⟩ := Option.bind_eq_some_iff.mp rest
    change some (v :: vs, done) = _ at same
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj same)
    have firstValue := operandValue_read first
    have tailValues := ih restRead
    have lift : ∀ (args : List (Sigma (SSARead _ lang.literal))) vs,
        args.mapM (fun arg => operandValue target base next arg.2) = some vs →
        args.mapM (fun arg => operandValue target base q arg.2) = some vs := by
      intro args
      induction args with
      | nil =>
        intro vs h
        exact h
      | cons arg args ih =>
        intro vs h
        rw [List.mapM_cons] at h
        obtain ⟨v, head, tail⟩ := Option.bind_eq_some_iff.mp h
        obtain ⟨rest, value, eq⟩ := Option.bind_eq_some_iff.mp tail
        have before := operandValue_beforeRegisterRead first head
        rw [List.mapM_cons, before]
        change (do let tail ← args.mapM (fun arg : Sigma (SSARead _ lang.literal) => operandValue target base q arg.2); some (v :: tail)) = _
        rw [ih rest value]
        exact eq
    simp [List.mapM_cons, firstValue, lift _ _ tailValues, bind, Option.bind]

/-- Connect an arbitrary ordered operand batch to the values and backing at
the instruction that follows its synthetic loads. -/
theorem StoredLoadPrefix.prepareOperands
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads op}
    (prefixLoads : StoredLoadPrefix ssa fn block idx loads op)
    (wf : ssa.WF (language := sliceLanguage slice))
    {p q final : SliceState slice profile} {site operandIndex before after reads operands}
    (rename : OperandsRename (language := sliceLanguage slice) site operandIndex before reads loads operands after)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ [op]))
    (run : OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ values read, source.readOperands reads p = some (values, read) ∧
      operands.mapM (fun arg => operandValue machine base final arg.2) = some values ∧
      InstructionPoint source machine base after read final := by
  dsimp only
  obtain ⟨_, values, read, indexedRead, _, _, _, backing, loaded⟩ :=
    prefixLoads.simulateLoadPrefix wf point.toInstructionBacking run
  have evaluated : source.readOperands reads p = some (values, read) :=
    indexedOperandReads_source (slice := slice) 0 reads ▸ indexedRead
  have virtualAtEnd : VirtualEnvironment source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p final := by
    intro root ty operand slot
    refine (point.virtual _ _ _ slot).trans (prefixLoads.preservesOperand operand point.toInstructionBacking run ?_).symm
    intro reg eq j loadTy temp site mode place defined
    exact loadFresh fresh (eq ▸ slot) defined
  obtain ⟨agreement, finalEnvironment⟩ := rename.prepared (start := 0) virtualAtEnd evaluated
    (fun row value member j ty reg site mode place position defined =>
      loaded row value member reg (by simpa only [Nat.zero_add] using position) defined)
  exact ⟨values, read, evaluated, agreement, ⟨backing, finalEnvironment⟩⟩

private theorem readArgs_eq_readOperands {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {memory : Memory lang profile}
    {types : List language.operands.Ty} (args : Args (MemoryRead _ lang.literal) types)
    (q : MemoryRegisters language profile) :
    memory.readArgs args q = memory.readOperands (typedArgs args) q := by
  induction args generalizing q with
  | nil => rfl
  | cons head tail ih =>
    simp only [typedArgs, Memory.readArgs, Memory.readOperands]
    apply congrArg (Option.bind (memory.readValue q head))
    funext pair
    obtain ⟨value, read⟩ := pair
    rw [ih]

private theorem typedArgs_decode {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {types : List language.operands.Ty}
    (base : Nat) (operands : Args (SSARead _ lang.literal) types) :
    typedArgs (decodeArgs base operands) = (typedArgs operands).map (BIR.operand base) := by
  induction operands with
  | nil => rfl
  | cons operand tail ih =>
    simp only [decodeArgs, typedArgs, List.map_cons, ih]
    rfl

private theorem mapM_nil_of_result_nil {α β : Type} {f : α → Option β} {xs : List α}
    (run : xs.mapM f = some []) : xs = [] := by
  cases xs with
  | nil => rfl
  | cons x xs =>
    rw [List.mapM_cons] at run
    obtain ⟨_, _, tail⟩ := Option.bind_eq_some_iff.mp run
    obtain ⟨_, _, impossible⟩ := Option.bind_eq_some_iff.mp tail
    cases impossible

private theorem applyOwnStore_backing {language : CoreLanguage}
    {p q : MemoryRegisters language profile} {root}
    (backing : MaterializedState p q root) (unaddressed : q.addressIds = []) :
    MaterializedState p (Memory.applyOperation q false (Memory.operationStore q false)) root := by
  refine ⟨backing.frame, backing.live, backing.initialized, backing.moved, backing.materialized,
    ?_, backing.bytes, backing.addressIds, backing.nextAddressId, backing.ownership⟩
  change p.zeroValues = List.map (fun (root, value) =>
    (root, ((AList.lookup q.addressIds root).bind
      (AList.lookup (Memory.operationStore q false).addressedValues)).getD value)) q.zeroValues
  rw [unaddressed, backing.zeroValues]
  exact (List.map_id _).symm

private theorem operationDestination
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {source target : Memory lang profile} {p q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {dest : SSADest _ ty}
    {before after : Rho _ lang.literal} {value saved}
    (point : InstructionBacking source target p q)
    (destination : DestRenames (language := language) before dst dest after)
    (written : source.Writes p dst value saved) :
    ExistingDestinationState source target p
      (Memory.applyOperation q false (Memory.operationStore q false)) dst dest := by
  cases destination with
  | virtual => exact VirtualRootReady.ofWrites written
  | materialized =>
    have ready := point.materializedDestination (write_tracked written)
    have backing := ready.2.symm
    exact ⟨ready.1, (applyOwnStore_backing backing
      (backing.addressIds.symm.trans point.sourceUnaddressed.1)).symm⟩

/-- Follow the two operation ticks through argument reads, address resolution
and operation evaluation to the state where each result is written. Early
operations resolve no addresses and return their input store. -/
theorem StoredLoadPrefix.prepareOperation
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads origin opcode checks addresses}
    {types : List EarlyTy} {ty : EarlyTy}
    {operation : (sliceLoweringLanguage slice).operation opcode types ty}
    {dst : MemoryPlace EarlyTy ty} {dest : SSADest EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {operands : Args (SSARead EarlyTy (sliceLoweringLanguage slice).literal) types}
    (prefixLoads : StoredLoadPrefix ssa fn block idx loads
      (.located origin (.op dest operation operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))))
    (wf : ssa.WF (language := sliceLanguage slice))
    {p q final targetNext : SliceState slice profile} {site operandIndex before afterReads after exhausting}
    (rename : ArgsRename (language := sliceLanguage slice) site operandIndex before args loads operands afterReads)
    (destination : DestRenames (language := sliceLanguage slice) afterReads dst dest after)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before
      (loads ++ [.located origin (.op dest operation operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))]))
    (run : OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 (typedArgs args)) p q final)
    (progress : ∃ next, source.InstructionStep p next false (.op dst operation args checks addresses) false)
    (tick : (ssa.regView (language := sliceLanguage slice)).metaView.InstructionStepWith final targetNext false true
      (decodeInst (SSA.baseOf (language := sliceLanguage slice) ssa fn)
        (.op dest operation operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))) exhausting) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ values read endRead result stored,
      source.readArgs args p = some (values, read) ∧
      machine.readArgs (decodeArgs base operands) final = some (values, endRead) ∧
      addresses = [] ∧
      (sliceLanguage slice).operation source.declarations opcode types ty values profile.memoryTarget []
        (Memory.operationStore read false) result [] (Memory.operationStore read false) ∧
      ExistingDestinationState source machine read
        (Memory.applyOperation endRead false (Memory.operationStore endRead false)) dst dest ∧
      machine.ParamOutcome [⟨ty, decodeDest base dest⟩] [result]
        (Memory.applyOperation endRead false (Memory.operationStore endRead false)) stored exhausting ∧
      targetNext = stored.advance := by
  dsimp only
  obtain ⟨_, vs, read, resolved, result, effects, changed, _, sourceRead, _, resolution,
    operationRun, _, written, _⟩ := progress
  obtain ⟨rfl, computed, rfl, rfl⟩ := operationRun
  have noAddresses := mapM_nil_of_result_nil resolution
  subst addresses
  change source.Writes (Memory.applyOperation read false (Memory.operationStore read false)) dst result _ at written
  rw [Memory.applyOperation_id (point.toInstructionBacking.noAddressesAfterArgs sourceRead)] at written
  obtain ⟨values, endRead, _, targetResult, targetEffects, targetChanged, stored, evaluated, _, _,
    targetRun, _, targetWrite, next⟩ := tick
  obtain ⟨_, targetComputed, rfl, rfl⟩ := targetRun
  have targetRead := typedArgs_decode (language := sliceLanguage slice) (SSA.baseOf ssa fn) operands ▸
    (readArgs_eq_readOperands _ _).symm.trans evaluated
  obtain ⟨sourceValues, after, afterRead, agreement, afterPoint⟩ :=
    prefixLoads.prepareOperands wf rename.operands point fresh run
  have sameValues := Option.some.inj (agreement.symm.trans (registerOperandValues_of_readOperands targetRead))
  subst sourceValues
  have sameRead := Prod.mk.inj (Option.some.inj (((readArgs_eq_readOperands args p).trans afterRead).symm.trans sourceRead))
  obtain ⟨eqValues, eqRead⟩ := sameRead
  subst vs
  subst after
  rw [point.metadata.declarations] at targetComputed
  cases Res.ok.inj (computed.symm.trans targetComputed)
  have caller := afterPoint.toInstructionBacking.afterTargetOperands targetRead
  have ready := operationDestination caller destination written
  refine ⟨values, read, endRead, result, stored, sourceRead, evaluated, rfl, ⟨rfl, computed, rfl, rfl⟩,
    ready, targetWrite, ?_⟩
  change targetNext = {stored.advance with effects := stored.effects ++ []} at next
  rw [List.append_nil] at next
  exact next

/-- The target call supplies the actual saved caller checkpoint. The source
checkpoint carries the corresponding return destination for later restoration. -/
theorem StoredLoadPrefix.prepareCall
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads origin callee checks dst dest}
    {reads operands}
    (prefixLoads : StoredLoadPrefix ssa fn block idx loads (.located origin (.call callee dest operands checks)))
    (wf : ssa.WF (language := sliceLanguage slice))
    {p q final next : SliceState slice profile} {site operandIndex before afterReads after exhausting}
    (rename : OperandsRename (language := sliceLanguage slice) site operandIndex before reads loads operands afterReads)
    (destination : CallDestRenames (language := sliceLanguage slice) afterReads dst dest after)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before
      (loads ++ [.located origin (.call callee dest operands checks)]))
    (run : OperandLoadRun source ssa fn block loads idx 0 (indexedOperandReads 0 reads) p q final)
    (progress : ∃ sourceNext, source.InstructionStep p sourceNext false (.call callee dst reads checks) false)
    (tick : (ssa.regView (language := sliceLanguage slice)).metaView.InstructionStepWith final next false true
      (decodeInst (SSA.baseOf (language := sliceLanguage slice) ssa fn) (.call callee dest operands checks)) exhausting) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ values read endRead sourceGraph sourceEntry graph entry sourceNext,
      ∃ (sourceCaller targetCaller : MemoryContinuation EarlyTy EarlyValue),
      source.readOperands reads p = some (values, read) ∧
      machine.readOperands (operands.map (BIR.operand base)) final = some (values, endRead) ∧
      InstructionBacking source machine read endRead ∧
      sourceCaller.caller = read.advance.toMemoryFrame ∧
      targetCaller.caller = endRead.advance.toMemoryFrame ∧
      CallDestRenames (language := sliceLanguage slice) afterReads sourceCaller.destination dest after ∧
      targetCaller.destination = dest.map (fun d => ⟨d.1, decodeDest base d.2⟩) ∧
      source.graphAt callee = some sourceGraph ∧
      sourceGraph.blocks.find? (·.id == sourceGraph.entry) = some sourceEntry ∧
      source.ParamOutcome sourceEntry.params values
        { toMemoryFrame := ⟨callee, sourceGraph.entry, 0, [], [], [], [], [], [], []⟩
          bytes := read.bytes
          ownership := read.ownership
          nextAddressId := read.nextAddressId
          effects := read.effects
          callers := sourceCaller :: read.callers } sourceNext false ∧
      machine.graphAt callee = some graph ∧
      graph.blocks.find? (·.id == graph.entry) = some entry ∧
      machine.ParamOutcome entry.params values
        { toMemoryFrame := ⟨callee, graph.entry, 0, [], [], [], [], [], [], []⟩
          bytes := endRead.bytes
          ownership := endRead.ownership
          nextAddressId := endRead.nextAddressId
          effects := endRead.effects
          callers := targetCaller :: endRead.callers } next exhausting := by
  dsimp only
  obtain ⟨_, values, endRead, graph, entry, evaluated, graphAt, entryAt, _, entered⟩ := tick
  obtain ⟨sourceValues, read, sourceRead, agreement, afterPoint⟩ :=
    prefixLoads.prepareOperands wf rename point fresh run
  cases Option.some.inj (agreement.symm.trans (registerOperandValues_of_readOperands evaluated))
  obtain ⟨sourceNext, _, actualValues, actualRead, sourceGraph, sourceEntry, actual, sourceGraphAt, sourceEntryAt, _, sourceEntered⟩ :=
    progress
  obtain ⟨sameValues, sameRead⟩ := Prod.mk.inj (Option.some.inj (actual.symm.trans sourceRead))
  subst actualValues
  subst actualRead
  exact ⟨values, read, endRead, sourceGraph, sourceEntry, graph, entry, sourceNext,
    ⟨read.advance.toMemoryFrame, dst⟩,
    ⟨endRead.advance.toMemoryFrame, _⟩, sourceRead, evaluated,
    afterPoint.toInstructionBacking.afterTargetOperands evaluated, rfl, rfl, destination, rfl,
    sourceGraphAt, sourceEntryAt, sourceEntered, graphAt, entryAt, entered⟩

/-- Reconcile the two actual scalar operands and recover shared backing
after the logical source reads and target load prefix. -/
theorem StoredLoadPrefix.twoOperands
    {source : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block addIdx loads op}
    (prefixLoads : StoredLoadPrefix ssa fn block addIdx loads op)
    (wf : ssa.WF (language := sliceLanguage slice))
    {p q loadStart : SliceState slice profile} {t : IntTy}
    {l r : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    {leftSite rightSite before middle after leftLoads rightLoads lhs rhs}
    (left : ReadRenames (language := sliceLanguage slice) leftSite before l leftLoads lhs middle)
    (right : ReadRenames (language := sliceLanguage slice) rightSite middle r rightLoads rhs after)
    (split : loads = leftLoads ++ rightLoads)
    (initial : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p loadStart)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ [op]))
    (run : OperandLoadRun source ssa fn block loads addIdx
      0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p loadStart q) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ lv pt rv ps, source.readValue p l = some (lv, pt) ∧
    source.readValue pt r = some (rv, ps) ∧
    operandValue machine base q lhs = some lv ∧ operandValue machine base q rhs = some rv ∧
    InstructionPoint source machine base after ps q ∧ q.frame = fn := by
  dsimp only
  obtain ⟨_, values, last, sourceReads, finalFrame, _, _, backing, loaded⟩ := prefixLoads.simulateLoadPrefix wf initial.toInstructionBacking run
  change source.readOperands [⟨_, l⟩, ⟨_, r⟩] p = some (values, last) at sourceReads
  obtain ⟨⟨lv, pt⟩, readLeft, tail⟩ := Option.bind_eq_some_iff.mp sourceReads
  obtain ⟨⟨rightValues, ps⟩, rightReads, complete⟩ := Option.bind_eq_some_iff.mp tail
  obtain ⟨⟨rv, done⟩, readRight, rest⟩ := Option.bind_eq_some_iff.mp rightReads
  change some ([rv], done) = some (rightValues, ps) at rest
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj rest)
  change some ([lv, rv], done) = some (values, last) at complete
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj complete)
  have preserve (root ty operand) (slot : before root = some ⟨ty, operand⟩) :=
    prefixLoads.preservesOperand operand initial.toInstructionBacking run fun reg eq =>
      fun _ _ _ _ _ _ load => loadFresh fresh (eq ▸ slot) load
  have virtualLeft : VirtualEnvironment source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q := by
    intro root ty operand slot
    exact (initial.virtual root ty operand slot).trans (preserve root ty operand slot).symm
  have virtualRight : VirtualEnvironment source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) middle pt q := by
    intro root ty operand slot
    exact (initial.virtual.afterRead left readLeft root ty operand slot).trans
      (preserve root ty operand (left.lookupBefore slot)).symm
  refine ⟨lv, pt, rv, done, readLeft, readRight, operandAgreement left readLeft virtualLeft ?_, operandAgreement right readRight virtualRight ?_, ⟨backing, virtualRight.afterRead right readRight⟩, finalFrame⟩
  · intro reg mode place emitted
    have pos : operandLoadIndex 0 leftLoads = some 0 := by simp [operandLoadIndex, emitted]
    exact loaded _ _ (.head _) reg pos (by rw [split, emitted]; rfl)
  · intro reg mode place emitted
    have pos : operandLoadIndex leftLoads.length rightLoads = some leftLoads.length := by
      simp [operandLoadIndex, emitted]
    exact loaded _ _ (.tail _ (.head _)) reg pos (by
      rw [split, List.getElem?_append_right (Nat.le_refl _), Nat.sub_self, emitted]
      rfl)

theorem StoredLoadPrefix.ofBody {slice : Slice}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn locals graph image prelude loads op tail}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (found : graph.blocks.find? (·.id == image.id) = some image)
    (body : image.body = prelude ++ (loads ++ [op]) ++ tail) :
    StoredLoadPrefix ssa fn image.id (prelude.length + loads.length) loads op := by
  have allOps : image.body = (prelude ++ loads) ++ (op :: tail) := by
    rw [body, List.append_assoc prelude, List.append_assoc loads, ← List.append_assoc prelude]
    rfl
  refine ⟨⟨locals, graph, image, lookup, found, ?_, ?_⟩⟩
  · exact allOps.symm ▸ residualLoadInterval_split prelude loads (op :: tail)
  · rw [← List.length_append, allOps, List.getElem?_append_right (Nat.le_refl _), Nat.sub_self]
    rfl

/-- Replay a materialized lifetime start at the instruction stored by the
checker, and maintain the point relation after both instruction counters advance. -/
theorem StoredInstRenaming.materializedBeginStep {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin root}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .beginLifetime root⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.beginLifetime root))
    (physical : source.classAt (language := sliceLanguage slice) fn root = some .materialized) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before targetBlock start,
      ∀ p q : SliceState slice profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base before p q →
        (∀ next, source.InstructionStep p next false (.beginLifetime root) false →
          ∃ qNext, view.StepOutcome q qNext false ∧
            InstructionPoint source view.metaView base before next qNext) ∧
        (∀ next, source.InstructionStep p next false (.beginLifetime root) true →
          view.StepOutcome q q true) := by
  obtain ⟨locals, graph, image, prelude, ops, tail, origins, before, after,
    lookup, found, body, rename, _⟩ := stored
  cases rename with
  | beginVirtual classified => cases physical.symm.trans classified
  | beginMaterialized =>
    refine ⟨before, image.id, prelude.length, ?_⟩
    intro p q frame targetBlock pc point
    have sourceFrame := point.frame.trans frame
    have tracked : ∃ ty, source.rootType (language := sliceLanguage slice) p.frame root = some ty ∧
        source.classAt (language := sliceLanguage slice) p.frame root = some .materialized := by
      rw [sourceFrame]
      exact ⟨checked.1.choose, checked.1.choose_spec, physical⟩
    obtain ⟨fetched, metadata⟩ := registerBlock (ssa := ssa) (q := q)
      (frame.symm ▸ lookup) (targetBlock.symm ▸ found)
    let op : SSAOp (ReferenceSSA.EarlyLowering slice) := .located origin (.beginLifetime root)
    have wholeBody : image.body = List.append prelude (op :: tail) :=
      body.trans (List.append_assoc prelude [op] tail)
    have suffix : (prelude ++ (op :: tail))[prelude.length]? = some op :=
      (List.getElem?_append_right (l₁ := prelude) (l₂ := op :: tail) (Nat.le_refl _)).trans
        (by rw [Nat.sub_self]; rfl)
    have operation : image.body[prelude.length]? = some op :=
      (congrArg (fun ops : ReferenceSSA.Register.Body slice => ops[prelude.length]?) wholeBody).trans suffix
    have fetchedPC : image.body[q.instruction]? = some op :=
      (congrArg (fun position => image.body[position]?) pc).trans operation
    let decode := decodeRegOp (language := sliceLanguage slice)
      (lang := sliceLoweringLanguage slice) (graphBase (language := sliceLanguage slice) locals graph)
    have decoded : (image.body.map decode)[q.instruction]? = some (decode op) :=
      List.getElem?_map.trans (congrArg (Option.map decode) fetchedPC)
    let view := ssa.regView (language := sliceLanguage slice)
    have tick {qNext : SliceState slice profile} {exhausting}
        (ran : view.opStep q qNext (decode op) exhausting) :
        view.StepOutcome q qNext exhausting :=
      (viewOutcome fetched metadata).mpr (decoded.symm ▸ ran)
    constructor
    · intro next sourceStep
      obtain ⟨started, begin, rfl⟩ := sourceStep
      obtain ⟨targetStarted, targetBegin, related⟩ := point.afterMaterializedBegin tracked begin
      exact ⟨targetStarted.advance, tick ⟨targetStarted, targetBegin, rfl⟩,
        related.advanceSource.advanceTarget⟩
    · intro _ sourceStep
      exact tick (point.materializedBeginExhausted
        ⟨tracked.choose, tracked.choose_spec.1⟩ sourceStep)

/-- A transfer emits at most one operand load and at most one assignment.
A virtual transfer can end a block without emitting a located instruction,
so its load has its own stored fetch witness. -/
theorem StoredInstRenaming.transferParts {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty} {read}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst read⟩) :
    ∃ before afterRead after loads operand ops origins targetBlock start,
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0)
        before read loads operand afterRead ∧
      TransferDestRenames (language := sliceLanguage slice) afterRead origin dst operand ops origins after ∧
      (∀ load, loads = [load] → StoredLoadPrefix ssa fn targetBlock start [] load) ∧
      (∀ op, ops = [op] → StoredLoadPrefix ssa fn targetBlock (start + loads.length) loads op) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ ops) := by
  obtain ⟨_, _, image, prelude, _, tail, origins, before, after, lookup, found, body, rename, fresh⟩ := stored
  cases bind <;> cases rename
  all_goals
    rename_i middle loads ops operand readRename destRename
    refine ⟨before, middle, after, loads, operand, ops, origins, image.id, prelude.length,
      readRename, destRename, ?_, ?_, fresh⟩
    · intro load singleton
      subst loads
      exact StoredLoadPrefix.ofBody (slice := slice) (loads := []) (tail := List.append ops tail) lookup found
        (body.trans (by
          change List.append (List.append prelude (load :: ops)) tail =
            List.append (List.append prelude [load]) (List.append ops tail)
          exact (List.append_assoc prelude (load :: ops) tail).trans
            (List.append_assoc prelude [load] (List.append ops tail)).symm))
    · intro op singleton
      subst ops
      exact StoredLoadPrefix.ofBody lookup found body

/-- A stored virtual literal transfer has an empty target interval.
The source step updates the checked environment at that same target cursor. -/
theorem StoredInstRenaming.virtualLiteralTransfer {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty root} {literal : (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
        (.literal literal)⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      (∃ body, view.bodyAt fn targetBlock = some body ∧ start ≤ body.length) ∧
      ∀ p q next : SliceState slice profile,
        InstructionPoint source view.metaView base before p q →
        source.InstructionStep p next false
          (transferInstruction bind (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) (.literal literal)) false →
        next.instruction = p.instruction + 1 ∧ InstructionPoint source view.metaView base after next q := by
  obtain ⟨locals, graph, image, prelude, ops, tail, origins, before, after,
    lookup, found, body, rename, _⟩ := stored
  cases bind <;> cases rename
  all_goals
    rename_i afterRead loads produced operand readRename _ destinationRename
    cases readRename
    cases destinationRename
    let view := ssa.regView (language := sliceLanguage slice)
    let q : SliceState slice profile := {view.entryState with frame := fn, block := image.id}
    have fetched := (registerBlock (ssa := ssa) (q := q) lookup found).1
    refine ⟨before, updateRho before root (some ⟨ty, .literal literal⟩),
      image.id, prelude.length, ⟨_, fetched, ?_⟩, ?_⟩
    · have bare : image.body = prelude ++ tail :=
        body.trans (congrArg (· ++ tail) (List.append_nil prelude))
      rw [List.length_map]
      calc
        prelude.length ≤ prelude.length + tail.length := Nat.le_add_right _ _
        _ = image.body.length := List.length_append.symm.trans (congrArg List.length bare.symm)
    · intro p q next point step
      exact (point.virtualTransferWithoutLoad (site := .instOperand fn block idx 0)
        (origin := origin) .literal .virtual step).2

private theorem StoredLoadPrefix.atLoad
    {ssa : ReferenceSSA.Register.EarlySSA slice profile} {fn block idx loads op} {i : Nat}
    (stored : StoredLoadPrefix ssa fn block idx loads op)
    {load : SSAOp (sliceLoweringLanguage slice)} (position : loads[i]? = some load) :
    StoredLoadPrefix ssa fn block (idx - loads.length + i) [] load := by
  obtain ⟨locals, graph, image, lookup, found, interval, _⟩ := stored.stored
  have inside := (List.getElem?_eq_some_iff.mp position).1
  refine ⟨⟨locals, graph, image, lookup, found, ⟨Nat.zero_le _, ?_⟩,
    (interval.fetch inside).trans position⟩⟩
  apply List.drop_eq_nil_iff.mpr
  simp only [List.length_take]
  exact Nat.min_le_left _ _

/-- A physical load prepares the saved operand and preserves the backing
of the validated materialized destination. -/
theorem InstructionPoint.transferWithLoad
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx p q loaded ty site mode exhausting origin bind}
    {rho : ReferenceSSA.Register.Env slice}
    {src dst : Place EarlyTy ty} {temp : SSAValue EarlyTy ty}
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) rho p q)
    (stored : StoredLoadPrefix ssa fn block idx [.synthetic site (.load mode temp src)]
      (.located origin (.assign dst (.value temp))))
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs rho
      ([.synthetic site (.load mode temp src)] ++ [.located origin (.assign dst (.value temp))]))
    (frame : q.frame = fn)
    (progress : ∃ next, source.InstructionStep p next false
      (transferInstruction bind ⟨dst, .materialized⟩
        (mode.toMemoryRead ⟨src, .materialized⟩)) false)
    (tick : (ssa.regView (language := sliceLanguage slice)).opStep q loaded
      (decodeRegOp (SSA.baseOf (language := sliceLanguage slice) ssa fn)
        (.synthetic site (.load mode temp src))) exhausting) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ value read, exhausting = false ∧
      source.readValue p (mode.toMemoryRead ⟨src, .materialized⟩) = some (value, read) ∧
      OperandState source machine base p loaded (mode.toMemoryRead ⟨src, .materialized⟩) (.value temp) ∧
      ExistingDestinationState source machine read loaded ⟨dst, .materialized⟩ (.place dst) := by
  obtain ⟨next, step⟩ := progress
  obtain ⟨actualValue, actualRead, _, actual, written, _⟩ := transfer_read_write step
  have tracked := read_tracked actual
  have registerClass : (ssa.regView (language := sliceLanguage slice)).metaView.classAt q.frame
      (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) temp).logical.root = some .virtual := by
    rw [frame]
    exact (stored.atLoad (i := 0) rfl).registerClass (by simp [opDefs])
  obtain ⟨normal, value, read, evaluated, agreement, _⟩ := syntheticLoad_simulates
    point.metadata (point.frame ▸ tracked) (point.backing _ tracked).symm registerClass tick
  have after := point.afterSyntheticLoad tracked registerClass tick evaluated
    (fun _ _ _ slot => loadFresh fresh slot (j := 0) rfl)
  obtain ⟨_, sameRead⟩ := Prod.mk.inj (Option.some.inj (actual.symm.trans evaluated))
  subst actualRead
  exact ⟨value, read, normal, evaluated, OperandState.of_readValue evaluated agreement,
    after.toInstructionBacking.materializedDestination (write_tracked written)⟩

/-- A virtual transfer uses the binding defined by its source step and
the register defined by the emitted load. -/
theorem InstructionPoint.virtualTransferWithLoad
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx p q next loaded ty site mode exhausting root bind}
    {rho : ReferenceSSA.Register.Env slice}
    {src : Place EarlyTy ty} {temp : SSAValue EarlyTy ty}
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) rho p q)
    (storedLoad : StoredLoadPrefix ssa fn block idx [] (.synthetic site (.load mode temp src)))
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs rho [.synthetic site (.load mode temp src)])
    (frame : q.frame = fn)
    (tick : (ssa.regView (language := sliceLanguage slice)).opStep q loaded
      (decodeRegOp (SSA.baseOf (language := sliceLanguage slice) ssa fn)
        (.synthetic site (.load mode temp src))) exhausting)
    (sourceStep : source.InstructionStep p next false
      (transferInstruction bind ⟨⟨root, []⟩, .virtual⟩
        (mode.toMemoryRead ⟨src, .materialized⟩)) false) :
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    exhausting = false ∧
      OperandState source machine base p loaded (mode.toMemoryRead ⟨src, .materialized⟩) (.value temp) ∧
      InstructionPoint source machine base (updateRho rho root (some ⟨ty, .value temp⟩)) next loaded := by
  obtain ⟨actualValue, actualRead, saved, actual, written, advanced⟩ := transfer_read_write sourceStep
  have tracked := read_tracked actual
  have registerClass : (ssa.regView (language := sliceLanguage slice)).metaView.classAt q.frame
      (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) temp).logical.root = some .virtual := by
    rw [frame]
    exact storedLoad.registerClass (by simp [opDefs])
  obtain ⟨normal, value, read, evaluated, agreement, _⟩ := syntheticLoad_simulates
    point.metadata (point.frame ▸ tracked) (point.backing _ tracked).symm registerClass tick
  have agrees : operandValue (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) loaded (.value temp) = some value := agreement
  have after := point.afterSyntheticLoad tracked registerClass tick evaluated
    (fun root ty reg slot => fresh root ty reg slot _ (.head _) ⟨_, temp⟩ (by simp [opDefs]))
  refine ⟨normal, OperandState.of_readValue evaluated agreement, ?_⟩
  obtain ⟨equalValue, equalRead⟩ := Prod.mk.inj (Option.some.inj (actual.symm.trans evaluated))
  subst actualRead
  subst actualValue
  subst next
  have savedPoint : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn)
      (updateRho rho root (some ⟨ty, .value temp⟩)) saved loaded :=
    ⟨after.toInstructionBacking.afterVirtualWrite written,
      after.virtual.afterTransfer agrees written⟩
  exact savedPoint.advanceSource

/-- An ordinary checked-add derivation supplies its exact load interval
and the destination definitions of the instruction fetched after it. -/
theorem StoredInstRenaming.checkedPartsAt {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin t dst flag lhs rhs}
    {before : ReferenceSSA.Register.Env slice}
    (stored : ∃ locals graph image prelude ops tail origins after,
      AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (·.id == image.id) = some image ∧
      image.body = prelude ++ ops ++ tail ∧
      InstRenames (language := sliceLanguage slice) source fn block idx before
        ⟨origin, .addWithOverflow t dst flag lhs rhs⟩ ops origins after ∧
      ReferenceSSA.Register.Env.AvoidsDefs before ops) :
    ∃ (middle afterReads afterSum after : ReferenceSSA.Register.Env slice)
      (leftLoads rightLoads : ReferenceSSA.Register.Body slice)
      (lhs' rhs' : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
      (dst' : SSADest EarlyTy ((sliceLoweringLanguage slice).intTy t))
      (flag' : SSADest EarlyTy (sliceLoweringLanguage slice).bool)
      (targetBlock : BlockId) (targetIdx : Nat),
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before lhs leftLoads lhs' middle ∧
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle rhs rightLoads rhs' afterReads ∧
      DestRenames (language := sliceLanguage slice) afterReads dst dst' afterSum ∧
      DestRenames (language := sliceLanguage slice) afterSum flag flag' after ∧
      StoredLoadPrefix ssa fn targetBlock targetIdx (leftLoads ++ rightLoads)
        (.located origin (.addWithOverflow t dst' flag' lhs' rhs')) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before
        ((leftLoads ++ rightLoads) ++ [.located origin (.addWithOverflow t dst' flag' lhs' rhs')]) := by
  obtain ⟨locals, graph, image, prelude, ops, tail, origins, after, lookup, found, body, rename, fresh⟩ := stored
  cases rename with
  | @addWithOverflow _ _ _ _ _ _ dst' flag' lhs' rhs' _ _ _ _ leftLoads rightLoads left right sum overflow _ =>
    exact ⟨_, _, _, _, _, _, _, _, _, _, image.id, prelude.length + (leftLoads ++ rightLoads).length,
      left, right, sum, overflow, StoredLoadPrefix.ofBody lookup found body, fresh⟩

/-- An ordinary checked-add derivation supplies its exact load interval
and the destination definitions of the instruction fetched after it. -/
theorem StoredInstRenaming.checkedParts {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin t dst flag lhs rhs}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .addWithOverflow t dst flag lhs rhs⟩) :
    ∃ (before middle afterReads afterSum after : ReferenceSSA.Register.Env slice)
      (leftLoads rightLoads : ReferenceSSA.Register.Body slice)
      (lhs' rhs' : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
      (dst' : SSADest EarlyTy ((sliceLoweringLanguage slice).intTy t))
      (flag' : SSADest EarlyTy (sliceLoweringLanguage slice).bool)
      (targetBlock : BlockId) (targetIdx : Nat),
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before lhs leftLoads lhs' middle ∧
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle rhs rightLoads rhs' afterReads ∧
      DestRenames (language := sliceLanguage slice) afterReads dst dst' afterSum ∧
      DestRenames (language := sliceLanguage slice) afterSum flag flag' after ∧
      StoredLoadPrefix ssa fn targetBlock targetIdx (leftLoads ++ rightLoads)
        (.located origin (.addWithOverflow t dst' flag' lhs' rhs')) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before
        ((leftLoads ++ rightLoads) ++ [.located origin (.addWithOverflow t dst' flag' lhs' rhs')]) := by
  obtain ⟨locals, graph, image, prelude, ops, tail, origins, before, after, lookup, found, body, rename, fresh⟩ := stored
  exact ⟨before, StoredInstRenaming.checkedPartsAt
    ⟨locals, graph, image, prelude, ops, tail, origins, after, lookup, found, body, rename, fresh⟩⟩

/-- The ordinary operation witness exposes its exact stored operand prefix
and destination for local simulation. -/
theorem StoredInstRenaming.operationParts {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses args dst}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .op dst op args checks addresses⟩) :
    ∃ before afterReads after loads operands dest targetBlock targetIdx,
      ArgsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before args loads operands afterReads ∧
      DestRenames (language := sliceLanguage slice) afterReads dst dest after ∧
      StoredLoadPrefix ssa fn targetBlock targetIdx loads
        (.located origin (.op dest op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before
        (loads ++ [.located origin (.op dest op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))]) := by
  obtain ⟨_, _, image, prelude, _, _, _, _, _, lookup, found, body, rename, fresh⟩ := stored
  cases rename with
  | operation _ args dest =>
    exact ⟨_, _, _, _, _, _, image.id, _, args, dest, StoredLoadPrefix.ofBody lookup found body, fresh⟩

/-- A stored call supplies the same prefix evidence whether it has a
return destination or discards the result. -/
theorem StoredInstRenaming.callParts {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin callee dst args checks}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .call callee dst args checks⟩) :
    ∃ before afterReads after loads operands dest targetBlock targetIdx,
      OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before args loads operands afterReads ∧
      CallDestRenames (language := sliceLanguage slice) afterReads dst dest after ∧
      StoredLoadPrefix ssa fn targetBlock targetIdx loads (.located origin (.call callee dest operands checks)) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ [.located origin (.call callee dest operands checks)]) := by
  obtain ⟨_, _, image, prelude, _, _, _, _, _, lookup, found, body, rename, fresh⟩ := stored
  cases rename with
  | call args dest =>
    exact ⟨_, _, _, _, _, _, image.id, _, args, dest, StoredLoadPrefix.ofBody lookup found body, fresh⟩

/-- Derive the local simulation premises of an ordinary checked add from
its decoded operand prefix and the source-authorized pair of writes. -/
theorem OverflowState.ofLoadPrefix {slice : Slice}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block addIdx origin t dst flag lhs rhs dst' flag' lhs' rhs' related lhsSite rhsSite}
    {p q loadStart next : SliceState slice profile}
    {before middle afterReads afterSum after : ReferenceSSA.Register.Env slice}
    {leftLoads rightLoads : ReferenceSSA.Register.Body slice}
    (built : ReferenceSSA.buildSSA source = .ok ssa)
    (prefixLoads : StoredLoadPrefix ssa fn block addIdx (leftLoads ++ rightLoads)
      (.located origin (.addWithOverflow t dst' flag' lhs' rhs')))
    (initial : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p loadStart)
    (left : ReadRenames (language := sliceLanguage slice) lhsSite before lhs leftLoads lhs' middle)
    (right : ReadRenames (language := sliceLanguage slice) rhsSite middle rhs rightLoads rhs' afterReads)
    (sumRename : DestRenames (language := sliceLanguage slice) afterReads dst dst' afterSum)
    (flagRename : DestRenames (language := sliceLanguage slice) afterSum flag flag' after)
    (run : OperandLoadRun source ssa fn block (leftLoads ++ rightLoads) addIdx
      0 [(⟨_, lhs⟩, operandLoadIndex 0 leftLoads), (⟨_, rhs⟩, operandLoadIndex leftLoads.length rightLoads)]
      p loadStart q)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before
      ((leftLoads ++ rightLoads) ++ [.located origin (.addWithOverflow t dst' flag' lhs' rhs')]))
    (sourceStep : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs))
    (finish : let target := (ssa.regView (language := sliceLanguage slice)).metaView
      let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
      ∀ ps sum mid overflow stored qs qm qf qn,
        source.Writes ps dst sum mid → source.Writes mid flag overflow stored →
        target.Writes qs (decodeDest base dst') sum qm →
        target.Writes qf (decodeDest base flag') overflow qn → related stored.advance qn.advance) :
    OverflowState source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) p q t dst flag lhs rhs dst' flag' lhs' rhs' related := by
  obtain ⟨lv, pt, rv, ps, first, second, agreeLeft, agreeRight, backing, qFrame⟩ :=
    prefixLoads.twoOperands (ReferenceSSA.buildSSA_wf built) left right rfl initial fresh run
  refine OverflowState.ofPreparedOperands ?_ sumRename flagRename ?_ ?_ sourceStep finish
  · intro l a r b hl hr
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (first.symm.trans hl))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (second.symm.trans hr))
    exact ⟨agreeLeft, agreeRight, backing.toInstructionBacking⟩
  · intro reg eq
    subst dst'
    rw [qFrame]
    exact prefixLoads.registerClass (by simp [opDefs, destDefs])
  · intro reg eq
    subst flag'
    rw [qFrame]
    exact prefixLoads.registerClass (by simp [opDefs, destDefs])

private theorem scalarRegisterRead_state {slice : Slice} {target : Memory (sliceLoweringLanguage slice) profile}
    {base q next value t}
    {operand : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)}
    (evaluated : target.readValue (language := sliceLanguage slice) q
      (BIR.registerRead base operand) = some (value, next)) : next = q := by
  cases operand with
  | literal lit =>
    change target.readValue q (.literal lit) = some (value, next) at evaluated
    rw [Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2.symm
  | value reg => exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2

/-- Relate the source reads to the operands at the end of the load prefix.
Readiness is then obtained from source safety, and write readiness is obtained
only when the checked computation can succeed. -/
theorem ResidualAddEntry.ofOperandAgreement
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs targetBlock addIdx edge next param resume}
    {p q guard : SliceState slice profile}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, targetBlock, .instruction addIdx⟩ edge next param resume)
    (point : ResidualSourcePoint source p inst)
    (built : ReferenceSSA.buildSSA source = .ok ssa)
    {loadStart : SliceState slice profile}
    (initial : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p loadStart)
    (run : ∀ l r middle leftLoads rightLoads,
      inst.instruction.ResidualPlainAdd t dst l r →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
      loads = leftLoads ++ rightLoads →
      OperandLoadRun source ssa fn targetBlock loads addIdx
        0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p loadStart q) :
    ResidualAddEntry source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) fn block idx before afterReads p q guard inst
      loads t dst lhs rhs sum flag := by
  refine ⟨?_, ?_, ?_⟩
  · intro l r middle leftLoads rightLoads split shape left right
    have trace := run l r middle leftLoads rightLoads shape left right split
    obtain ⟨lv, pt, rv, ps, firstRead, secondRead, leftAgreement, rightAgreement, _⟩ :=
      rename.storedLoadPrefix.twoOperands (ReferenceSSA.buildSSA_wf built) left right split
        initial rename.fresh trace
    refine ⟨OperandState.of_readValue firstRead leftAgreement, ?_⟩
    intro value read targetRead eq sameTarget
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (firstRead.symm.trans eq))
    cases scalarRegisterRead_state sameTarget
    exact OperandState.of_readValue secondRead rightAgreement
  · intro l r shape x y ps reads succeeds
    have noAddr := initial.toInstructionBacking.noAddressesAfterArgs reads
    refine ⟨noAddr, ?_⟩
    split
    · rename_i virtual
      have destination := rename.destination
      simp only [ResidualDestination, virtual] at destination
      refine ⟨destination.1, ?_⟩
      cases inst with
      | mk origin inst =>
        cases shape with
        | @mk op checks addresses residual =>
          obtain ⟨check, member, disposition, _⟩ := residual
          have active : ∃ check ∈ checks, check.disposition = .residual := ⟨check, member, disposition⟩
          have supported := residualSupportAt rename.checks rename.sourceAt active
          cases supported.1
          have safeCheck := (residual_firstTrap (slice := slice) supported.2 active t x y).trans (ite_eq_right succeeds)
          obtain ⟨_, write⟩ := residual_write_from_safe point reads safeCheck succeeds noAddr
          obtain ⟨⟨root, path⟩, storage⟩ := dst
          cases virtual
          cases destination.1
          exact VirtualRootReady.ofWrites write
    · exact point

  · intro l r shape x y ps reads succeeds stored writes guardEq
    obtain ⟨l', r', middle, leftLoads, rightLoads, shape', left, right, split⟩ := rename.operands
    have sameOperands : l' = l ∧ r' = r := by
      cases inst with
      | mk origin instruction =>
        cases shape
        cases shape'
        exact ⟨rfl, rfl⟩
    obtain ⟨leftEq, rightEq⟩ := sameOperands
    subst l'
    subst r'
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let loadPrefix := rename.storedLoadPrefix
    obtain ⟨lv, pt, rv, done, first, second, _, _, readPoint, frame⟩ :=
      loadPrefix.twoOperands (ReferenceSSA.buildSSA_wf built) left right split
        initial rename.fresh (run l r middle leftLoads rightLoads shape left right split)
    have evaluated : source.readArgs (.cons l (.cons r .nil)) p = some ([lv, rv], done) := by
      simp only [Memory.readArgs, bind, Option.bind]
      with_unfolding_all rw [first]
      dsimp only
      with_unfolding_all rw [second]
      rfl
    obtain ⟨_, sameState⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans reads))
    subst done
    have atGuard : VirtualEnvironment source machine base afterReads ps guard := by
      intro root ty arg bound
      rw [readPoint.virtual _ _ _ bound, ← guardEq]
      cases arg with
      | literal => rfl
      | value reg =>
        have incoming := left.lookupBefore (right.lookupBefore bound)
        have sumFresh := rename.fresh root ty reg incoming _
          (List.mem_append_right _ (.head _)) ⟨_, sum⟩ (by simp [opDefs, destDefs])
        have flagFresh := rename.fresh root ty reg incoming _
          (List.mem_append_right _ (.head _)) ⟨_, flag⟩ (by simp [opDefs, destDefs])
        have preserved := virtualLoad_afterVirtualParams (ty := ty)
          (root := (BIR.register (language := sliceLanguage slice) base reg).logical.root) writes
          (by
            intro dest member
            rcases List.mem_cons.mp member with rfl | member
            · exact ⟨rfl, frame.symm ▸ loadPrefix.registerClass (by simp [opDefs, destDefs])⟩
            · cases List.mem_singleton.mp member
              exact ⟨rfl, frame.symm ▸ loadPrefix.registerClass (by simp [opDefs, destDefs])⟩)
          (by
            intro dest member eq
            rcases List.mem_cons.mp member with rfl | member
            · exact sumFresh (Nat.add_left_cancel (congrArg PlaceId.id eq))
            · cases List.mem_singleton.mp member
              exact flagFresh (Nat.add_left_cancel (congrArg PlaceId.id eq)))
        exact ((loadValue_advance (m := machine) stored (BIR.register base reg)).trans preserved).symm
    exact ResidualCarryAgreement.ofEnvironment
      (fun entry member => ReferenceSSA.Register.carryBindings_lookup member) atGuard

/-- Simulate the fetched overflow operation and its stored guard. The true
edge witnesses the matching source trap. The false edge exposes the actual
continuation transfer, including the full argument and parameter batch. -/
theorem InstRenames.ResidualAdd.step
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs occurrence edge next param resume}
    {p q guard endState : SliceState slice profile} {addMode branchMode : Bool}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs occurrence edge next param resume)
    (state : ResidualAddEntry source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) fn block idx before afterReads p q guard inst loads t dst lhs rhs sum flag)
    (points : GuardPoints q guard occurrence)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome q guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard endState branchMode) :
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let machine := (ssa.regView (language := sliceLanguage slice)).metaView
    addMode = false ∧ branchMode = false ∧
    ((source.instructionTrap (language := sliceLanguage slice) p inst.instruction = some .overflow ∧
      ∃ yes, machine.Transfer (lowerEdge base yes) guard endState ∧
        ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) endState inst.origin) ∨
    (∃ p', source.InstructionStep p p' false inst.instruction ∧
      ResidualDestination (language := sliceLanguage slice) inst.origin dst next param resume ∧
      machine.Transfer (lowerEdge base edge) guard endState ∧
      ResidualContinuationValues source dst base
        ((residualCarries (memory := source) fn afterReads dst).map Prod.fst) next p' endState)) := by
  dsimp only
  obtain ⟨addNormal, addStep, yes, trap, graph, locals, lookup, trapFound, yesArgs, trapParams, trapBody, trapEnd, nextFound, _, _, branchStep⟩ :=
    rename.guard.fetchSteps points add branch
  obtain ⟨_, _, _, lv, qt, rv, qu, x, y, stored, hl, hr, hx, hy, writes, advance⟩ := addStep
  change lv = .scalar (.int t x) at hx
  change rv = .scalar (.int t y) at hy
  subst lv
  subst rv
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, loadList⟩ := rename.operands
  obtain ⟨leftState, rightState⟩ := state.inputs l r middle leftLoads rightLoads loadList shape left right
  obtain ⟨pt, leftRead⟩ := left.eval leftState hl
  obtain ⟨pu, rightRead⟩ := right.eval (rightState _ _ _ leftRead hl) hr
  have reads : source.readArgs (language := sliceLanguage slice) (.cons l (.cons r .nil)) p =
      some ([.scalar (.int t x), .scalar (.int t y)], pu) := by
    simp [Memory.readArgs, leftRead, rightRead, Option.bind]
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let machine := (ssa.regView (language := sliceLanguage slice)).metaView
  let sumPlace := BIR.register (language := sliceLanguage slice) base sum
  let flagPlace := BIR.register (language := sliceLanguage slice) base flag
  let wrapped : EarlyValue := .scalar (.int t (wrapping t .add x y))
  let overflow := decide (checked t .add x y = .error .overflow)
  change machine.WriteParams [⟨_, sumPlace⟩, ⟨_, flagPlace⟩]
    [wrapped, .scalar (.bool overflow)] qu stored false at writes
  have flagStored : machine.loadValue stored flagPlace = some (.scalar (.bool overflow)) := by
    cases writes with
    | cons _ _ tail =>
      cases tail with
      | cons _ write done =>
        cases done
        exact write.2.2.2.1
  have loadAtGuard : machine.loadValue guard flagPlace = some (.scalar (.bool overflow)) := by
    rw [advance]
    exact (loadValue_advance (m := machine) stored flagPlace).trans flagStored
  obtain ⟨value, readGuard, selected, testRead, test, transfer⟩ := branchStep
  change machine.readValue guard (.copy flagPlace) = some (value, readGuard) at testRead
  obtain ⟨_, _, loaded, sameRead⟩ := (Memory.copyRead_iff ..).mp testRead
  subst readGuard
  cases Option.some.inj (loadAtGuard.symm.trans loaded)
  change some overflow = some selected at test
  cases Option.some.inj test
  have guardFrame := points.guardFrame.trans (points.frame.trans rename.guard.function)
  have baseEq : graphBase locals graph = base :=
    (SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm
  have writeReady := state.ready l r shape x y pu reads
  refine ⟨addNormal, ?_⟩
  cases inst with
  | mk origin inst =>
    cases shape with
    | @mk op checks addresses residual =>
      obtain ⟨check, member, disp, trapKind⟩ := residual
      have hasResidual : ∃ c ∈ checks, c.disposition = .residual := ⟨check, member, disp⟩
      have supported := residualSupportAt rename.checks rename.sourceAt hasResidual
      cases supported.1
      by_cases fails : checked t .add x y = .error .overflow
      · have trueTransfer : machine.Transfer (lowerEdge base yes) guard endState branchMode :=
          by simpa [overflow, fails] using transfer
        have normal := registerTransfer_normal (guardFrame.symm ▸ lookup) trapFound
          (baseEq.symm ▸ trueTransfer)
        subst branchMode
        refine ⟨rfl, .inl ⟨residual_trap reads rename.checks rename.sourceAt hasResidual fails,
          yes, trueTransfer, ?_⟩⟩
        obtain ⟨values, after, header, eval, found, _, bound⟩ := trueTransfer
        have emptyRead : machine.readOperands (lowerEdge base yes).arguments guard = some ([], guard) := by
          simp [lowerEdge, yesArgs, Memory.readOperands]
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (emptyRead.symm.trans eval))
        obtain ⟨body, metadata⟩ := registerBlock (ssa := ssa) (q := atPoint guard yes.target 0)
          (guardFrame.symm ▸ lookup) trapFound
        cases Option.some.inj (found.symm.trans metadata)
        change machine.WriteParams (decodedHeader (graphBase locals graph) trap).params [] _ endState false at bound
        have emptyParams : (decodedHeader (graphBase locals graph) trap).params = [] := by
          simp [decodedHeader, trapParams]
        rw [emptyParams] at bound
        cases bound
        exact ⟨rfl, by simpa [trapBody, atPoint, lowerEdge] using body,
          _, metadata, emptyParams, by simp [decodedHeader, trapEnd, lowerSSATerm]⟩
      · obtain ⟨noAddresses, ready⟩ := writeReady fails
        have firstSame := scalarRegisterRead_state hl
        have secondSame := scalarRegisterRead_state hr
        have writesAtAdd : machine.WriteParams [⟨_, sumPlace⟩, ⟨_, flagPlace⟩]
            [wrapped, .scalar (.bool false)] q stored false := by
          simpa [secondSame, firstSame, overflow, fails] using writes
        have carried := state.carry l r (.mk ⟨check, member, disp, trapKind⟩)
          x y pu reads fails stored writesAtAdd advance.symm
        have transferNo : machine.Transfer (lowerEdge base edge) guard endState branchMode :=
          by simpa [overflow, fails] using transfer
        have normal := registerTransfer_normal (guardFrame.symm ▸ lookup) nextFound
          (baseEq.symm ▸ transferNo)
        subst branchMode
        refine ⟨rfl, ?_⟩
        have noAlias : sumPlace.logical.root ≠ flagPlace.logical.root := by
          obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, distinct, _⟩ := rename.guard.stored
          exact fun eq => distinct (Nat.add_left_cancel (PlaceId.mk.inj eq))
        have resultAtGuard : AList.lookup guard.virtualValues sumPlace.logical.root = some wrapped := by
          rw [advance, show stored.advance.virtualValues = stored.virtualValues from rfl]
          rw [virtualParamLookup writes (by
            intro p member
            simp only [List.mem_cons, List.not_mem_nil, or_false] at member
            rcases member with rfl | rfl <;> exact ⟨rfl, rfl⟩) (by simpa using noAlias)]
          change (AList.lookup ((sumPlace.logical.root, wrapped) :: _) sumPlace.logical.root).or _ = _
          change (if sumPlace.logical.root = sumPlace.logical.root then some wrapped else _).or _ = _
          rw [ite_eq_left rfl]
          rfl
        have returnedValues := transferNo
        obtain ⟨values, after, header, eval, found, _, bound⟩ := returnedValues
        have frame : (atPoint guard edge.target 0).frame = fn :=
          points.guardFrame.trans (points.frame.trans rename.guard.function)
        obtain ⟨_, headerFound⟩ := registerBlock (ssa := ssa) (q := atPoint guard edge.target 0)
          (frame.symm ▸ lookup) nextFound
        have headerEq := Option.some.inj (found.symm.trans headerFound)
        subst header
        rw [baseEq] at bound
        obtain ⟨args, _, _, distinct⟩ := rename.continuation
        let captures := residualCarries (memory := source) fn afterReads dst
        have expected : edge.arguments =
            ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ :: captures.map Prod.snd := by
          exact args
        change machine.readOperands (edge.arguments.map (BIR.operand base)) guard = some (values, after) at eval
        rw [expected] at eval
        let decode := BIR.operand (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) base
        change machine.readOperands
          (decode ⟨(sliceLoweringLanguage slice).intTy t, .value sum⟩ ::
            (captures.map Prod.snd).map decode) guard = some (values, after) at eval
        have decodedTail : (captures.map Prod.snd).map decode =
            captures.map fun c => decode c.2 := List.map_map
        rw [decodedTail] at eval
        change (do
          let (value, afterSum) ← machine.readValue guard (BIR.registerRead base (.value sum))
          let (vs, q) ← machine.readOperands (captures.map fun c => BIR.operand base c.2) afterSum
          some (value :: vs, q)) = some (values, after) at eval
        have resultRead : machine.readValue guard (BIR.registerRead base (.value sum)) = some (wrapped, guard) := by
          cases fetched : machine.readValue guard (BIR.registerRead base (.value sum)) with
          | none => rw [fetched] at eval; cases eval
          | some pair =>
            obtain ⟨value, read⟩ := pair
            have copy : BIR.registerRead (lang := sliceLoweringLanguage slice) base (.value sum) =
                .copy sumPlace := by cases t <;> rfl
            rw [copy] at fetched
            obtain ⟨_, _, loaded, sameRead⟩ := (Memory.copyRead_iff ..).mp fetched
            subst read
            have available := virtualLoad_lookup loaded
            cases Option.some.inj (resultAtGuard.symm.trans available)
            rfl
        rw [resultRead] at eval
        change (do
          let (vs, q) ← machine.readOperands (captures.map fun c => BIR.operand base c.2) guard
          some (wrapped :: vs, q)) = some (values, after) at eval
        cases ce : machine.readOperands (captures.map fun c => BIR.operand base c.2) guard with
        | none =>
          rw [ce] at eval
          cases eval
        | some pair =>
          obtain ⟨carriedValues, lastRead⟩ := pair
          rw [ce] at eval
          have eq : (wrapped :: carriedValues, lastRead) = (values, after) := Option.some.inj eval
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
          have carriedEq : some carriedValues = captures.mapM (fun c => AList.lookup pu.virtualValues c.1) :=
            (carried.values ce).symm
          let params : List (Sigma (MemoryPlace EarlyTy)) :=
            next.params.map fun p => ⟨p.1, BIR.register (language := sliceLanguage slice) base p.2⟩
          change machine.WriteParams params (wrapped :: carriedValues) _ endState false at bound
          let regRoot := fun p : Sigma (SSAValue EarlyTy) => (⟨base + p.2.id⟩ : PlaceId)
          have decodedRoots : (params.map fun p => p.2.logical.root) = next.params.map regRoot :=
            List.map_map
          have numberedRoots : (next.params.map fun p => p.2.id).map (fun id => (⟨base + id⟩ : PlaceId)) =
              next.params.map regRoot := List.map_map
          have distinctRoots : (params.map fun p => p.2.logical.root).Nodup :=
            (numberedRoots.trans decodedRoots.symm) ▸ nodupRegisterRoots base distinct
          have targetValues := virtualParamValues bound (by
            intro p member
            obtain ⟨reg, _, rfl⟩ := List.mem_map.mp member
            exact ⟨rfl, rfl⟩) distinctRoots
          have actualValues : next.params.mapM (AList.lookup endState.virtualValues ∘ regRoot) =
              some (wrapped :: carriedValues) :=
            List.mapM_map.symm.trans
              ((congrArg (List.mapM (AList.lookup endState.virtualValues)) decodedRoots.symm).trans targetValues)
          have sourceWrite : ∃ ps, source.Writes pu dst wrapped ps ∧
              captures.mapM (fun entry => AList.lookup ps.virtualValues entry.1) = some carriedValues := by
            cases storage : dst.storage with
            | virtual =>
              rw [storage] at ready
              obtain ⟨path, owners, rootReady⟩ := ready
              have placeEq : dst = ⟨⟨dst.logical.root, []⟩, .virtual⟩ := by
                cases dst with
                | mk logical cls =>
                  cases logical with
                  | mk root fields =>
                    cases path
                    cases storage
                    rfl
              have write := rootReady.writes wrapped
              rw [← placeEq] at write
              refine ⟨_, write, ?_⟩
              change captures.mapM (fun entry => AList.lookup
                ((dst.logical.root, wrapped) :: AList.erase pu.virtualValues dst.logical.root) entry.1) = _
              exact (mapVirtualLookup captures Prod.fst pu.virtualValues dst.logical.root wrapped
                (fun entry member => by
                  change entry ∈ carryBindings ((AList.lookup source.storage fn).getD []) afterReads
                    (if dst.storage = .virtual then some dst.logical.root else none) at member
                  rw [storage, ite_eq_left rfl] at member
                  exact skippedCarry member)).trans carriedEq.symm
            | materialized =>
              rw [storage] at ready
              obtain ⟨ps, write⟩ := residual_write_from_safe ready reads
                (by simp [residual_firstTrap supported.2 hasResidual, fails]) fails noAddresses
              refine ⟨ps, write, ?_⟩
              have same := materializedWriteTable (show source.Writes pu ⟨dst.logical, .materialized⟩ wrapped ps from by
                cases dst with
                | mk place cls => cases storage; exact write)
              rw [same]
              exact carriedEq.symm
          obtain ⟨ps, write, sourceValues⟩ := sourceWrite
          have loaded := (loadValue_advance (m := source) ps dst).trans write.2.2.2.1
          have capturesAtSource : ((captures.map Prod.fst).mapM (AList.lookup ps.advance.virtualValues)) =
              some carriedValues := List.mapM_map.trans sourceValues
          exact .inr ⟨ps.advance, residual_step reads rename.checks rename.sourceAt hasResidual fails noAddresses write,
            rename.destination, transferNo, ⟨_, _, loaded, capturesAtSource, actualValues⟩⟩

end Execute

end Concrete.Memory.SSARenaming
