import Concrete.Memory.SSARenamingCheck.Incoming
import Concrete.Memory.SSARenamingCheck.Segment
import Concrete.Memory.SSARenamingCheck.Operands

namespace Concrete.Memory.SSARenamingCheck.Terminal

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA ReferenceSSA.Register SSARenaming

variable {slice : Slice} {profile : Profile}

private abbrev SourceRead (slice : Slice) := MemoryRead EarlyTy (EarlyLowering slice).literal

private abbrev Slots := List (PlaceId × EarlyTy)
private abbrev Params := List (Sigma (SSAValue EarlyTy))
private abbrev Destinations := List (Sigma (Place EarlyTy))

private structure CheckedParams (env : CheckEnv slice) (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (TypedRead slice)) where
  after : CheckEnv slice
  dests : Destinations
  values : List (TypedRead slice)
  renamed : ParamsRename env.rho params args after.rho dests values

private def checkParams (site : Occurrence) (env : CheckEnv slice) :
    (params : List (Sigma (MemoryPlace EarlyTy))) → (args : List (TypedRead slice)) →
    CheckM (CheckedParams env params args)
  | [], [] => pure ⟨env, [], [], .nil⟩
  | ⟨ty, place, storage⟩ :: params, ⟨actual, read⟩ :: args => do
    let same ← requireEq ⟨``ParamsRename, 1⟩ site actual ty
    let value := same.down ▸ read
    let tail ← checkParams site env params args
    match storageEq : storage with
    | .virtual =>
      let whole ← requireEmpty ⟨``ParamsRename, 2⟩ site place.path
      let after ← tail.after.insertMetered site place.root ⟨ty, value⟩
      return ⟨after.val, tail.dests, tail.values, by
        have ht := same.down
        subst actual
        cases storageEq
        obtain ⟨root, path⟩ := place
        have hp : path = [] := whole.down
        subst path
        change ParamsRename env.rho _ _ after.val.rho _ _
        rw [after.property, CheckEnv.rho_insert]
        exact .virtual tail.renamed⟩
    | .materialized =>
      return ⟨tail.after, ⟨ty, place⟩ :: tail.dests, ⟨ty, value⟩ :: tail.values, by
        have ht := same.down
        subst actual
        cases storageEq
        exact .materialized tail.renamed⟩
  | _, _ => reject ⟨``ParamsRename, 1⟩ site

private def checkTransfer (site : Occurrence) (edgeSite : CFGSite) (dests : Destinations)
    (values : List (TypedRead slice)) (body : Body slice) :
    CheckM (PLift (body = transferOps edgeSite dests values)) := do
  tick site
  match hd : dests, hb : body with
  | [], [] => pure ⟨by rw [hd, hb]; rfl⟩
  | _ :: _, [.synthetic actualSite (.transfer actualDests actualValues)] => do
    let location ← requireEq ⟨``transferOps, 1⟩ site actualSite edgeSite
    let places ← requireColumnsEqual ⟨``transferOps, 2⟩ ⟨``transferOps, 4⟩ site dests actualDests
    let reads ← requireColumnsEqual ⟨``transferOps, 3⟩ ⟨``transferOps, 5⟩ site values actualValues
    return ⟨by rw [hb, location.down, ← reads.down, ← places.down, hd]; rfl⟩
  | _, _ => reject ⟨``transferOps, 1⟩ site

private def checkSlots (site : Occurrence) (env : CheckEnv slice) :
    (slots : Slots) → (args : List (TypedRead slice)) → CheckM (PLift (SlotsRead env.rho slots args))
  | [], [] => pure ⟨.nil⟩
  | (root, ty) :: slots, arg :: args => do
    let binding ← meteredLookup site root env.bindings
    let found ← requireEq ⟨``SlotsRead, 1⟩ site binding.val (some arg)
    let typed ← requireEq ⟨``SlotsRead, 2⟩ site arg.1 ty
    let rest ← checkSlots site env slots args
    return ⟨by
      obtain ⟨actual, read⟩ := arg
      have same : actual = ty := typed.down
      subst actual
      exact .cons (binding.property.symm.trans found.down) rest.down⟩
  | _, _ => reject ⟨``SlotsRead, 3⟩ site

private def captureSlots (site : Occurrence) (env : CheckEnv slice) (roots : List PlaceId) :
    CheckM { slots : Slots // ∀ slot ∈ slots, slot.1 ∈ roots } := do
  let slots ← meteredFilterMapWith site
    (fun root => (AList.lookup env.bindings root).map fun value => (root, value.1))
    (fun root => do
      let binding ← meteredLookup site root env.bindings
      return ⟨binding.val.map (fun value => (root, value.1)), by rw [binding.property]⟩) roots
  return ⟨slots.val, by
    intro slot member
    rw [slots.property] at member
    obtain ⟨root, inRoots, found⟩ := List.mem_filterMap.mp member
    cases binding : AList.lookup env.bindings root with
    | none => simp [binding] at found
    | some value =>
      have eq : (root, value.1) = slot := by simpa [binding] using found
      exact eq ▸ inRoots⟩

private structure CheckedHead (graph : EarlySSAGraph slice) (witness : CheckWitness slice)
    (source : BlockId) (edge : CFGEdge (TypedRead slice)) (slots : Slots) (env : CheckEnv slice) where
  block : EarlySSABlock slice
  found : graph.blocks.find? (·.id == edge.target) = some block
  mapped : witness.toRenamingWitness.blockMap source = some edge.target
  types : slots.map Prod.snd = block.params.map Sigma.fst
  supplied : SlotsRead env.rho slots edge.arguments
  entry : witness.toRenamingWitness.entryRho source = envFromSlots slots block.params

private def checkHead (site : Occurrence) (graph : EarlySSAGraph slice)
    (blocks : BlockIndex graph.blocks) (witness : CheckWitness slice)
    (witnessIndex : KeyIndex witness.entries) (source : BlockId) (edge : CFGEdge (TypedRead slice))
    (slots : Slots) (env : CheckEnv slice) : CheckM (CheckedHead graph witness source edge slots env) := do
  let rule : RuleId := ⟨``Array.find?, 1⟩
  let head ← requireSome rule site (← blocks.find site edge.target)
  let row ← requireSome rule site (← witnessIndex.find site source)
  let mapped ← requireEq ⟨``CheckWitness.toRenamingWitness, 1⟩ site row.val.1 edge.target
  let expected ← mapRows site Prod.snd slots
  let actual ← mapRows site Sigma.fst head.val.params
  let types ← requireColumnsEqual ⟨``SlotsRead, 4⟩ ⟨``SlotsRead, 5⟩ site expected.val actual.val
  let supplied ← checkSlots site env slots edge.arguments
  let bindings ← CheckEnv.ofSlotsMetered site slots head.val.params
  let equal ← row.val.2.checkEqual site bindings.val
  return ⟨head.val, head.property, by
    simp [CheckWitness.toRenamingWitness, row.property, mapped.down],
    expected.property.symm.trans (types.down.trans actual.property), supplied.down, by
      simpa [CheckWitness.toRenamingWitness, row.property, bindings.property, CheckEnv.rho_ofSlots] using equal.down⟩

private abbrev SourceEdge (slice : Slice) := CFGEdge (Sigma (SourceRead slice))

private def captureRoots (site : Occurrence) {graph : EarlyMemGraph slice} (edge : SourceEdge slice)
    (live : { facts : Slots // facts = graph.incomingBindings (sliceLanguage slice).operands.isCopy edge.target }) :
    CheckM { roots : List PlaceId // roots = EdgeCaptureRoots graph edge } := do
  let reads ← meteredFlatMap site (fun (a : Sigma (SourceRead slice)) => a.2.bindingEvents)
    (fun _ => pure ⟨_, rfl⟩) edge.arguments
  let readRoots ← meteredFilterMap site (fun e => match e with | .read r _ => some r | _ => none) reads.val
  let liveRoots ← mapRows site Prod.fst live.val
  let combined ← meteredAppend site liveRoots.val readRoots.val
  let roots ← meteredDedup site combined.val
  return ⟨roots.val, by
    rw [roots.property, combined.property, liveRoots.property, live.property,
      readRoots.property, reads.property]
    rfl⟩

private def checkEdge (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (graph : EarlySSAGraph slice)
    {sourceGraph : EarlyMemGraph slice} (sourceAt : memory.graphAt site.fn = some sourceGraph)
    (analysis : IncomingAnalysis sourceGraph) (sourceBlocks : BlockIndex sourceGraph.blocks)
    (targetBlocks : BlockIndex graph.blocks)
    (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries) (edgeSite : CFGSite) (argSite : Nat → CFGSite) (env : CheckEnv slice)
    (source : SourceEdge slice) (target : CFGEdge (TypedRead slice)) :
    CheckM (PLift (EdgeRenames memory site.fn graph witness.toRenamingWitness
      edgeSite argSite env.rho source target)) := do
  let rule : RuleId := ⟨``Array.find?, 1⟩
  let sourceTarget ← requireSome rule site (← sourceBlocks.find site source.target)
  let glue ← requireSome rule site (← targetBlocks.find site target.target)
  let boundary ← requireEmpty ⟨``EdgeRenames, 1⟩ site glue.val.boundaryOrigins
  tick site
  match ending : glue.val.ending with
  | .jump outgoing => do
    let live ← analysis.atBlock site source.target
    let headSlots ← checkIncomingSlots site sourceTarget.val.params live.val
    let roots ← captureRoots site source live
    let captured ← captureSlots site env roots.val
    let glueSlots := captured.val
    let expected ← mapRows site Prod.snd glueSlots
    let actual ← mapRows site Sigma.fst glue.val.params
    let types ← requireColumnsEqual ⟨``SlotsRead, 4⟩ ⟨``SlotsRead, 5⟩ site expected.val actual.val
    let incoming ← checkSlots site env glueSlots target.arguments
    let bindings ← CheckEnv.ofSlotsMetered site glueSlots glue.val.params
    let carried := bindings.val
    let args ← checkOperands memory site tables argSite source.arguments 0 carried glue.val.body
    let bound ← checkParams site args.envAfter sourceTarget.val.params args.values
    let transfer ← checkTransfer site edgeSite bound.dests bound.values args.remaining
    let head ← checkHead site graph targetBlocks witness witnessIndex source.target outgoing headSlots.val bound.after
    let uniqueGlueIds ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) glue.val.params
    let uniqueGlue ← checkDistinctIndexed ⟨``EdgeRenames, 2⟩ site uniqueGlueIds.val
    let uniqueHeadIds ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) head.block.params
    let uniqueHead ← checkDistinctIndexed ⟨``EdgeRenames, 3⟩ site uniqueHeadIds.val
    return ⟨⟨⟨sourceGraph, sourceTarget.val, glue.val, head.block, outgoing, carried.rho,
      args.loads, args.values, args.envAfter.rho, bound.after.rho, bound.dests, bound.values,
      glueSlots, headSlots.val, sourceAt, sourceTarget.property, glue.property,
      head.found, head.mapped, boundary.down, ending, expected.property.symm.trans (types.down.trans actual.property), head.types, incoming.down,
      (congrArg CheckEnv.rho bindings.property).trans (CheckEnv.rho_ofSlots ..), args.static, args.renamed, bound.renamed,
      args.consumed.trans (congrArg (List.append args.loads) transfer.down), head.supplied,
      uniqueGlueIds.property ▸ uniqueGlue.down, uniqueHeadIds.property ▸ uniqueHead.down, head.entry,
      fun slot member => roots.property ▸ captured.property slot member, by
        have targetId : sourceTarget.val.id = source.target := eq_of_beq
          (Array.find?_some (p := fun b : EarlyMemBlock slice => b.id == source.target) sourceTarget.property)
        simp only [headSlots.property, live.property, incomingSlots, targetId]⟩⟩⟩
  | _ => reject ⟨``EdgeRenames, 1⟩ site

private def checkTermFresh (site : Occurrence) (env : CheckEnv slice) :
    (suffix : Body slice) → CheckM (PLift (Env.AvoidsDefs env.rho suffix))
  | [] => pure ⟨by intro _ _ _ _ _ impossible; cases impossible⟩
  | op :: rest => do
    let checked ← checkFresh site env [] (op :: rest)
    return ⟨checked.property.2⟩

private def checkEnding (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) (source : BlockId)
    (graph : EarlySSAGraph slice) (witness : CheckWitness slice) (env : CheckEnv slice)
    {sourceGraph : EarlyMemGraph slice} (sourceAt : memory.graphAt site.fn = some sourceGraph)
    (analysis : IncomingAnalysis sourceGraph) (sourceBlocks : BlockIndex sourceGraph.blocks)
    (targetBlocks : BlockIndex graph.blocks) (witnessIndex : KeyIndex witness.entries)
    (suffix : Body slice) :
    (ending : MemoryTerm (EarlyLowering slice)) → (target : EarlySSATerm slice) →
    CheckM (PLift (TermRenames memory site.fn source graph witness.toRenamingWitness
      env.rho suffix ending target))
  | .jump src, .jump dst => do
    let empty ← requireEmpty ⟨``TermRenames, 1⟩ site suffix
    let edge ← checkEdge memory site tables graph sourceAt analysis sourceBlocks targetBlocks witness witnessIndex (.jumpEdge site.fn source src.target)
      (fun i => .jumpArg site.fn source src.target i) env src dst
    return ⟨⟨empty.down, edge.down⟩⟩
  | .branch read yes no, .branch test yes' no' => do
    let fresh ← checkTermFresh site env suffix
    let cond ← checkRead memory site tables (.branchCond site.fn source) env read suffix
    let empty ← requireEmpty ⟨``TermRenames, 1⟩ site cond.remaining
    let same ← requireEq ⟨``TermRenames, 2⟩ site cond.value test
    let onTrue ← checkEdge memory site tables graph sourceAt analysis sourceBlocks targetBlocks witness witnessIndex (.branchYes site.fn source yes.target)
      (fun i => .branchYesArg site.fn source yes.target i) cond.envAfter yes yes'
    let onFalse ← checkEdge memory site tables graph sourceAt analysis sourceBlocks targetBlocks witness witnessIndex (.branchNo site.fn source no.target)
      (fun i => .branchNoArg site.fn source no.target i) cond.envAfter no no'
    return ⟨⟨cond.envAfter.rho, fresh.down, cond.static, by
      have body := cond.consumed
      rw [empty.down, List.append_nil] at body
      simpa only [← body, same.down] using cond.renamed, onTrue.down, onFalse.down⟩⟩
  | .ret none, .ret none => requireEmpty ⟨``TermRenames, 1⟩ site suffix
  | .ret (some ⟨ty, read⟩), .ret (some ⟨actual, value⟩) => do
    let fresh ← checkTermFresh site env suffix
    let checked ← checkRead memory site tables (.returnVal site.fn source) env read suffix
    let empty ← requireEmpty ⟨``TermRenames, 1⟩ site checked.remaining
    let type ← requireEq ⟨``TermRenames, 2⟩ site actual ty
    let same ← requireEq ⟨``TermRenames, 2⟩ site checked.value (type.down ▸ value)
    return ⟨⟨type.down, checked.envAfter.rho, fresh.down, checked.static, by
      have ht := type.down
      subst actual
      have body := checked.consumed
      rw [empty.down, List.append_nil] at body
      simpa only [← body, same.down] using checked.renamed⟩⟩
  | .trap kind origin, .trap kind' origin' => do
    let empty ← requireEmpty ⟨``TermRenames, 1⟩ site suffix
    let sameKind ← require ⟨``TermRenames, 3⟩ site (kind = kind')
    let sameOrigin ← requireEq ⟨``TermRenames, 3⟩ site origin origin'
    return ⟨⟨empty.down, sameKind.down, sameOrigin.down⟩⟩
  | _, _ => reject ⟨``TermRenames, 4⟩ site

/-- Consume precisely the body suffix reserved by the segment checker, in the
stored block where the segment ended. A split changes that block and cursor. -/
def checkTerminator (memory : EarlyMem slice profile) (fn : FnId) (tables : FunctionTables memory fn) (source : BlockId)
    (graph : EarlySSAGraph slice) {sourceGraph : EarlyMemGraph slice}
    (sourceAt : memory.graphAt fn = some sourceGraph) (analysis : IncomingAnalysis sourceGraph)
    (sourceBlocks : BlockIndex sourceGraph.blocks) (targetBlocks : BlockIndex graph.blocks)
    (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries) (exit : SegmentExit slice)
    (ending : MemoryTerm (EarlyLowering slice)) :
    CheckM (PLift (TermRenames memory fn source graph witness.toRenamingWitness
      exit.env.rho (exit.target.body.drop exit.offset) ending exit.target.ending)) := do
  let site : Occurrence := ⟨fn, exit.target.id, .instruction exit.offset⟩
  tick site
  let suffix ← dropRows site exit.target.body exit.offset
  let checked ← checkEnding memory site tables source graph witness exit.env sourceAt analysis sourceBlocks targetBlocks witnessIndex suffix.val
    ending exit.target.ending
  return ⟨suffix.property ▸ checked.down⟩

private theorem segmentEndBody
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn source index}
    {env insts stored prelude suffix origins after target consumed remaining}
    (segment : SegmentRenames memory ssa fn source index env insts stored prelude suffix origins
      after target consumed remaining) (body : stored.body = prelude ++ suffix) :
    target.body = consumed ++ remaining := by
  induction segment with
  | done => exact body
  | ordinary _ _ _ ih => exact ih (body.trans (List.append_assoc ..).symm)
  | residual _ _ whole _ ih => exact ih whole

/-- The segment evidence determines the exact body suffix checked by the
terminator pass, even when the segment ends in a residual continuation. -/
theorem checkedBlock_of_segment_and_term
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn : FnId}
    {source : EarlyMemBlock slice} {witness : CheckWitness slice}
    {locals graph head consumed suffix origins} {exit : SegmentExit slice}
    (stored : AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.find? (fun b => some b.id == witness.toRenamingWitness.blockMap source.id) = some head)
    (boundary : head.boundaryOrigins = source.boundaryOrigins ++ origins)
    (segment : SegmentRenames memory ssa fn source.id 0 (witness.toRenamingWitness.entryRho source.id)
      source.body head [] head.body origins exit.env.rho exit.target consumed suffix)
    (offset : consumed.length = exit.offset)
    (instructions : ∀ idx inst, source.body[idx]? = some inst → InstructionEvidence memory ssa fn source.id idx inst)
    (ending : TermRenames memory fn source.id graph witness.toRenamingWitness
      exit.env.rho (exit.target.body.drop exit.offset) source.ending exit.target.ending) :
    CheckedBlockRenames memory ssa fn source witness.toRenamingWitness := by
  have body := segmentEndBody segment (by simp)
  simp only [body, ← offset, List.drop_left] at ending
  exact ⟨locals, graph, head, exit.env.rho, exit.target, consumed, suffix, origins, stored, boundary, segment, ending, instructions⟩

theorem _root_.Concrete.Memory.SSARenamingCheck.CheckedSegment.checkedBlock
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile} {fn : FnId}
    {source : EarlyMemBlock slice} {witness : CheckWitness slice} {sourceLocals sourceGraph locals graph}
    (segment : CheckedSegment memory ssa fn source.id witness)
    (sourceAt : AList.lookup memory.functions fn = some (sourceLocals, sourceGraph))
    (targetAt : AList.lookup ssa.functions fn = some (locals, graph))
    (found : sourceGraph.blocks.find? (·.id == source.id) = some source)
    (ending : TermRenames memory fn source.id graph witness.toRenamingWitness segment.exit.env.rho
      (segment.exit.target.body.drop segment.exit.offset) source.ending segment.exit.target.ending) :
    CheckedBlockRenames memory ssa fn source witness.toRenamingWitness := by
  obtain ⟨src, block, _, dst, head, _, _, srcAt, blockAt, dstAt, headAt, _, _, offset, boundary, renamed, evidence⟩ :=
    segment.stored
  have known : memory.graphAt fn = some sourceGraph := congrArg (Option.map Prod.snd) sourceAt
  have sameSrc := Option.some.inj (known.symm.trans srcAt)
  subst src
  cases Option.some.inj (found.symm.trans blockAt)
  cases Option.some.inj (targetAt.symm.trans dstAt)
  exact checkedBlock_of_segment_and_term ⟨targetAt, headAt⟩ boundary renamed offset evidence ending

private def checkPlaces (memory : EarlyMem slice profile) (site : Occurrence)
    (tables : FunctionTables memory site.fn) :
    (params : List (Sigma (MemoryPlace EarlyTy))) →
    CheckM (PLift (∀ slot ∈ params, PlaceChecked memory site.fn slot.2))
  | [] => pure ⟨fun _ h => nomatch h⟩
  | p :: ps => do
    let here ← checkPlace memory site tables p.2
    let rest ← checkPlaces memory site tables ps
    return ⟨fun slot member => by
      rcases List.mem_cons.mp member with rfl | member
      · exact here.down
      · exact rest.down slot member⟩

/-- Check the stored function entry and the simultaneous parameter transfer
before following the prologue's jump to the source entry's retained head. -/
def checkEntry (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (tables : FunctionTables memory fn) {sourceGraph : EarlyMemGraph slice}
    (sourceAt : memory.graphAt fn = some sourceGraph) (analysis : IncomingAnalysis sourceGraph)
    {physical target} (targetAt : AList.lookup ssa.functions fn = some (physical, target))
    (sourceBlocks : BlockIndex sourceGraph.blocks) (targetBlocks : BlockIndex target.blocks)
    (witness : CheckWitness slice) (witnessIndex : KeyIndex witness.entries) :
    CheckM (PLift (EntryRenames memory ssa fn witness.toRenamingWitness)) := do
  let rule : RuleId := ⟨``Array.find?, 1⟩
  let site : Occurrence := ⟨fn, target.entry, .boundary 0⟩
  let entry ← requireSome rule site (← sourceBlocks.find site sourceGraph.entry)
  let prologue ← requireSome rule site (← targetBlocks.find site target.entry)
  let places ← checkPlaces memory site tables entry.val.params
  let roots ← mapRows site (fun slot : Sigma (MemoryPlace EarlyTy) => slot.2.logical.root) entry.val.params
  let distinct ← checkDistinctIndexed ⟨``EntryRenames, 1⟩ site roots.val
  let uniqueIds ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) prologue.val.params
  let unique ← checkDistinctIndexed ⟨``EntryRenames, 3⟩ site uniqueIds.val
  let boundary ← requireEmpty ⟨``EntryRenames, 2⟩ site prologue.val.boundaryOrigins
  let reads ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => (⟨p.1, .value p.2⟩ : TypedRead slice))
    prologue.val.params
  let bound ← checkParams site CheckEnv.empty entry.val.params reads.val
  let transfer ← checkTransfer site (.entryPrologue fn) bound.dests bound.values prologue.val.body
  tick site
  match ending : prologue.val.ending with
  | .jump edge =>
    let incoming ← analysis.atBlock site sourceGraph.entry
    let slots ← checkIncomingSlots site entry.val.params incoming.val
    let head ← checkHead site target targetBlocks witness witnessIndex sourceGraph.entry edge slots.val bound.after
    let uniqueHeadIds ← mapRows site (fun p : Sigma (SSAValue EarlyTy) => p.2.id) head.block.params
    let uniqueHead ← checkDistinctIndexed ⟨``EntryRenames, 4⟩ site uniqueHeadIds.val
    return ⟨⟨physical, sourceGraph, target, entry.val, prologue.val, head.block, edge,
      bound.after.rho, bound.dests, bound.values, slots.val, sourceAt, targetAt,
      entry.property, prologue.property, head.found, head.mapped, places.down, roots.property ▸ distinct.down,
      uniqueIds.property ▸ unique.down, uniqueHeadIds.property ▸ uniqueHead.down, (show reads.val = paramReads prologue.val.params from reads.property) ▸ bound.renamed, transfer.down, boundary.down, ending,
      head.types, head.supplied, head.entry⟩⟩
  | _ => reject ⟨``EntryRenames, 2⟩ site

/-- Entry witness rows are built from the same plans the registered producer
uses to allocate retained block parameters. -/
def buildWitness (graph : EarlyMemGraph slice) : CheckWitness slice :=
  CheckWitness.ofPlans (computeBlockPlans graph).1

#guard_msgs (drop info) in #print axioms buildWitness.eq_1

end Concrete.Memory.SSARenamingCheck.Terminal
