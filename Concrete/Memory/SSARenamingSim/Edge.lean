import Concrete.Memory.SSARenamingSim.BindingCoverage
import Concrete.Memory.DefinitelyBound
import Concrete.Memory.RunLemmas
import Concrete.Memory.SSARenamingSim.OperandSchedule
import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.SSARenamingSim.Parameters

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open _root_.Concrete.Memory.SSARenamingCheck ReferenceSSA ReferenceSSA.Register

section Transport

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Relocating the two instruction cursors preserves the frame data
that the local relation describes. -/
theorem InstructionPoint.relocate {source target : Memory lang profile}
    {base rho p q} (point : InstructionPoint source target base rho p q)
    (src dst : BlockId) (leftPC rightPC : Nat) :
    InstructionPoint source target base rho (atPoint p src leftPC) (atPoint q dst rightPC) := by
  refine ⟨⟨point.frame, point.metadata, ?_, ?_, ?_, point.sourceUnique, point.targetUnique,
    point.sourceUnaddressed, point.sharedRanges, point.sharedBytes, point.sourceLiveUnique,
    point.targetLiveUnique, point.sourceVirtualUnallocated, point.targetUnaddressed,
    point.targetOwnershipBounded, point.sourceInitializedLive, point.sharedIdentity, point.sharedLiveOrder, point.targetLiveDeclared⟩, ?_⟩
  · intro root tracked
    rcases point.backing root tracked with ⟨frame, live, initialized, moved, ranges,
      zero, bytes, addresses, next, own⟩
    exact ⟨frame, live, initialized, moved, ranges, zero, bytes, addresses, next, own⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.sourceDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root cls
    obtain ⟨zero, addresses, fields⟩ := point.targetDetached root cls
    exact ⟨zero, addresses, fields⟩
  · intro root ty operand lookup
    exact point.virtual root ty operand lookup

end Transport

private theorem declaredParameters {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn graph header}
    (handoff : memory.HandoffWF (language := sliceLanguage slice))
    (found : memory.graphAt fn = some graph)
    (headerMem : header ∈ graph.blocks.toList) :
    ∀ row ∈ header.params, PlaceChecked memory fn row.2 := by
  obtain ⟨⟨locals, actual⟩, lookup, equal⟩ := Option.map_eq_some_iff.mp found
  change actual = graph at equal
  subst actual
  have function := AList.lookup_mem lookup
  intro row member
  have placeMem : row ∈ MemoryBlock.promotionPlaces header := List.mem_append_left _ (List.mem_append_left _ member)
  have whole := handoff.promotion.2.2.2.1.1 _ function header headerMem row placeMem
  have storage := (handoff.promotion.2.2.2.1.2.2 _ function header headerMem row placeMem).1
  have valid := (handoff.promotion.1 _ function header headerMem).1 row member
  simp only [placeValid] at valid
  cases declaration : AList.lookup locals row.2.logical.root with
  | none => simp [declaration] at valid
  | some rootTy =>
    refine ⟨rootTy, ?_, ?_, ?_, whole⟩
    · unfold Memory.rootType
      rw [lookup]
      exact declaration
    · unfold Memory.classAt
      cases storageTable : AList.lookup memory.storage fn with
      | none => simp [storageTable, AList.lookup] at storage
      | some classes => simpa [storageTable] using storage
    · intro flat
      simpa [declaration, flat] using valid

theorem EdgeRenames.declared {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {fn graph witness site argSite before src dst}
    (edge : EdgeRenames memory fn graph witness site argSite before src dst)
    (handoff : memory.HandoffWF (language := sliceLanguage slice))
    (prior : RhoDeclared memory fn before) :
    RhoDeclared memory fn (witness.entryRho src.target) := by
  obtain ⟨srcGraph, header, glue, head, _, carried, _, _, afterReads, _, _, _, glueSlots, headSlots,
    srcFound, headerFound, _, _, _, _, _, glueTypes, headTypes, intoGlue, glueEnv, _, reads, params,
    _, intoHead, _, _, headEnv, _, _⟩ := edge.route
  have inGlue : RhoDeclared memory fn carried :=
    glueEnv.symm ▸ SlotsRead.declared intoGlue prior glue.params glueTypes
  have after : RhoDeclared memory fn afterReads := by
    intro root ty operand bound
    exact inGlue root ty operand (reads.lookupBefore bound)
  have headerMem : header ∈ srcGraph.blocks.toList := by
    simpa using Array.mem_of_find?_eq_some headerFound
  rw [headEnv]
  exact SlotsRead.declared intoHead
    (ParamsRename.declared params after (declaredParameters handoff srcFound headerMem))
    head.params headTypes

private theorem ParamsRename.noncopyArgument {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {fn before after params args dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (checked : ∀ row ∈ params, PlaceChecked source fn row.2)
    {arg} (member : arg ∈ args) (linear : (sliceLanguage slice).operands.isCopy arg.1 = false) :
    arg ∈ values := by
  induction rename with
  | nil => cases member
  | virtual tail ih =>
    rcases List.mem_cons.mp member with rfl | later
    · obtain ⟨_, declared, cls, typed, _⟩ := checked _ (.head _)
      have copy := Concrete.Memory.virtualRootType_copy handoff cls declared
      rw [typed rfl] at copy
      cases linear.symm.trans copy
    · exact ih (fun row present => checked row (.tail _ present)) later
  | materialized tail ih =>
    rcases List.mem_cons.mp member with rfl | later
    · exact .head _
    · exact .tail _ (ih (fun row present => checked row (.tail _ present)) later)

/-- A non-Copy parameter register supplies a materialized destination. The
decoded transfer consumes that whole register before writing its destination. -/
theorem ParamsRename.noncopyRegisterVacant {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {fn before after params args dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (checked : ∀ row ∈ params, PlaceChecked source fn row.2)
    {ty} {reg : SSAValue EarlyTy ty} (member : ⟨ty, .value reg⟩ ∈ args)
    (linear : (sliceLanguage slice).operands.isCopy ty = false)
    {base p next runtimeValues} (unique : p.initialized.Nodup)
    (read : target.readOperands (language := sliceLanguage slice)
      (values.map (BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base)) p = some (runtimeValues, next)) :
    (BIR.register (language := sliceLanguage slice) base reg).logical.root ∉ next.initialized := by
  have used := ParamsRename.noncopyArgument rename handoff checked member linear
  have decoded := List.mem_map_of_mem (f := BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base) used
  have decodedMove :
      BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base ⟨ty, .value reg⟩ =
        ⟨ty, .move (BIR.register (language := sliceLanguage slice) base (ty := ty) reg)⟩ := by
    simp only [BIR.operand, BIR.registerRead, linear, Bool.false_eq_true, ↓reduceIte]
  have moved := Eq.mp (congrArg (fun operand =>
    operand ∈ values.map (BIR.operand (language := sliceLanguage slice) (lang := EarlyLowering slice) base))
    decodedMove) decoded
  exact readOperands_move_vacant rfl unique moved read


variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem InstructionBacking.writeRegisterParams
    {source target : Memory lang profile} {base p q}
    {params : List (Sigma (SSAValue language.operands.Ty))}
    {values : List language.operands.Val}
    (point : InstructionBacking source target p q)
    (types : params.length = values.length)
    (unique : (params.map (·.2.id)).Nodup)
    (declarations : ∀ row ∈ params,
      let root := (BIR.register (language := language) base row.2).logical.root
      target.rootType q.frame root = some row.1 ∧ target.classAt q.frame root = some .virtual ∧
        ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true)
    (available : ∀ row ∈ params,
      q.initialized.contains (BIR.register (language := language) base row.2).logical.root = true →
      language.operands.isCopy row.1 = true) :
    ∃ done, target.WriteParams (params.map fun row => ⟨row.1, BIR.register base row.2⟩)
      values q done false ∧ InstructionBacking source target p done := by
  induction params generalizing q values with
  | nil =>
    cases values with
    | nil => exact ⟨q, .nil _, point⟩
    | cons _ _ => cases types
  | cons row rest ih =>
    cases values with
    | nil => cases types
    | cons value values =>
      obtain ⟨ty, reg⟩ := row
      obtain ⟨declared, virtual, mutable⟩ := declarations _ (.head _)
      obtain ⟨saved, write⟩ := registerParam_of_available declared virtual mutable
        (point.targetDetached _ virtual) point.targetOwnershipBounded (available _ (.head _))
      have backing := point.afterTargetDefinition virtual write
      have frame := backing.frame.symm.trans point.frame
      have remaining : ∀ row ∈ rest,
          saved.initialized.contains (BIR.register (language := language) base row.2).logical.root = true →
          language.operands.isCopy row.1 = true := by
        intro next member initialized
        rcases writeParams_initialized_origins write _
          (List.contains_iff_mem.mp initialized) with old | ⟨row, only, new⟩
        · exact available next (.tail _ member) (List.contains_iff_mem.mpr old)
        · cases List.mem_singleton.mp only
          have ids := Nat.add_left_cancel (congrArg PlaceId.id new)
          have inTail : next.2.id ∈ rest.map (·.2.id) := List.mem_map_of_mem member
          rw [ids] at inTail
          exact ((List.nodup_cons.mp unique).1 inTail).elim
      obtain ⟨done, tail, related⟩ := ih backing (Nat.succ.inj types)
        (List.nodup_cons.mp unique).2
        (fun item mem => frame.symm ▸ declarations item (.tail _ mem)) remaining
      cases write with
      | cons begin wrote endWrite =>
        cases endWrite
        exact ⟨done, .cons begin wrote tail, related⟩

/-- A stored header accepts matching values whenever its non-Copy registers are
vacant. Its written registers, classes and types come from SSA formation. -/
theorem registerParams_of_coverage
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph header}
    {p q : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    (headerMem : header ∈ graph.blocks.toList)
    (frame : q.frame = fn)
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p q)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
      (graphBase locals graph) q)
    (size : header.params.length = values.length) :
    ∃ done, (ssa.regView (language := language)).metaView.WriteParams
      (header.params.map (fun row => ⟨row.1, BIR.register (graphBase locals graph) row.2⟩))
      values q done false ∧ InstructionBacking source (ssa.regView (language := language)).metaView p done ∧
      ((∀ row ∈ header.params, language.operands.isCopy row.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) done) := by
  have definitions : ∀ row ∈ header.params, row ∈ graphDefs graph :=
    fun row mem => List.mem_flatMap.mpr ⟨header, headerMem, List.mem_append_left _ mem⟩
  have unique := formed.1.formed.defsNodup _ (AList.lookup_mem found)
  have distinct : (header.params.map (·.2.id)).Nodup := by
    obtain ⟨pre, post, split⟩ := List.append_of_mem headerMem
    simp only [graphDefs, split, List.flatMap_append, List.flatMap_cons, blockDefs,
      List.map_append, List.nodup_append] at unique
    exact unique.2.1.1.1
  have ready : ∀ row ∈ header.params,
      let target := (ssa.regView (language := language)).metaView
      let root := (BIR.register (language := language) (graphBase locals graph) row.2).logical.root
      target.rootType q.frame root = some row.1 ∧ target.classAt q.frame root = some .virtual ∧
        ((AList.lookup target.mutableLocals q.frame).getD []).contains root = true := by
    intro row member
    have defn := definitions row member
    obtain ⟨ty, reg⟩ := row
    exact ⟨frame.symm ▸ registerType_of_def found unique defn,
      frame.symm ▸ registerClass_of_def found defn,
      frame.symm ▸ registerMutable_of_def found defn⟩
  obtain ⟨done, writes, related⟩ := point.writeRegisterParams size distinct ready
    (fun row member initialized => coverage.available (ready row member).1 initialized)
  refine ⟨done, writes, related, fun allCopy => coverage.afterWrites writes ?_⟩
  intro dst member
  obtain ⟨row, inHeader, rfl⟩ := List.mem_map.mp member
  exact .inr ⟨(ready row inHeader).1, allCopy row inHeader⟩

theorem readOperands_resultLength
    {target : Memory lang profile} {q read : MemoryRegisters language profile} {operands values}
    (evaluated : target.readOperands operands q = some (values, read)) :
    operands.length = values.length := by
  induction operands generalizing q values with
  | nil =>
    cases evaluated
    rfl
  | cons arg rest ih =>
    obtain ⟨⟨_, middle⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, done⟩, tail, equal⟩ := Option.bind_eq_some_iff.mp pending
    cases Option.some.inj equal
    exact congrArg Nat.succ (ih tail)

/-- Execute the receiving half of a stored edge after the decoded operands
have run. Formation supplies its target and argument types, and all
destination writes are to the declared registers of the destination block. -/
theorem registerTransfer_of_reads
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph parent edge}
    {p q read : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (parentMem : parent ∈ graph.blocks.toList)
    (edgeMem : edge ∈ Terminator.successors parent.ending)
    (evaluated : (ssa.regView (language := language)).metaView.readOperands
      (edge.arguments.map (BIR.operand (graphBase locals graph))) q = some (values, read))
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p read)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) read) :
    ∃ done, (ssa.regView (language := language)).metaView.Transfer (lowerEdge (graphBase locals graph) edge) q done false ∧
      InstructionBacking source (ssa.regView (language := language)).metaView p done ∧
      ((∀ operand ∈ edge.arguments, language.operands.isCopy operand.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) done) := by
  let program := (RegisterIR.ssa ssa).normalize
  have function : (fn, locals, normalizeSSAGraph graph) ∈ program.functions := by
    exact List.mem_map_of_mem (AList.lookup_mem lookup)
  obtain ⟨_, _, _, _, _, _, _, _, _, _, graphFormed⟩ := formed.1
  obtain ⟨_, _, nodes, _, _, _, _, _, blockFormed⟩ := graphFormed _ function
  have normalizedParent :
      ⟨parent.id, parent.params, parent.body, RegTerminator.ofSSA parent.ending, parent.boundaryOrigins⟩
        ∈ (normalizeSSAGraph graph).blocks :=
    List.mem_map_of_mem parentMem
  have normalizedEdge : edge ∈ (RegTerminator.ofSSA parent.ending).successors := by
    cases ending : parent.ending <;> simp_all [RegTerminator.ofSSA,
      RegTerminator.successors, Terminator.successors]
  obtain ⟨normalizedNext, nextMem, nextId, nextTypes⟩ :=
    (blockFormed _ normalizedParent).1 edge normalizedEdge
  obtain ⟨next, nextMember, sameNext⟩ := List.mem_map.mp nextMem
  subst normalizedNext
  have unique : (graph.blocks.toList.map Block.id).Nodup := by
    simpa [normalizeSSAGraph, List.map_map, Function.comp_def] using nodes
  have found : graph.blocks.find? (·.id == edge.target) = some next :=
    nextId ▸ Concrete.Memory.findBlock_of_mem unique nextMember
  have received := (registerBlock (ssa := ssa) (q := atPoint q edge.target 0) (frame.symm ▸ lookup) found).2
  let arrived := atPoint read edge.target 0
  have arrivedFrame : arrived.frame = fn := (Memory.readOperands_frame evaluated).frame.trans frame
  have empty : InstructionPoint source (ssa.regView (language := language)).metaView
      (graphBase locals graph) (fun _ => none) p read := ⟨point, nofun⟩
  have arrivedPoint := (empty.relocate p.block edge.target p.instruction 0).toInstructionBacking
  rw [atPoint_self] at arrivedPoint
  have arrivedCoverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView
      (graphBase locals graph) arrived := coverage
  have size : next.params.length = values.length := by
    have argsLength := congrArg List.length nextTypes
    simp only [List.length_map] at argsLength
    have valuesLength := readOperands_resultLength evaluated
    rw [List.length_map] at valuesLength
    exact argsLength.symm.trans valuesLength
  obtain ⟨done, writes, related, vacant⟩ := registerParams_of_coverage formed lookup nextMember arrivedFrame
    arrivedPoint arrivedCoverage size
  refine ⟨done, ⟨values, read, decodedHeader (graphBase locals graph) next,
    evaluated, received, ?_, writes⟩, related, ?_⟩
  · change (edge.arguments.map (BIR.operand (graphBase locals graph))).map Sigma.fst =
    (next.params.map fun row => ⟨row.1, BIR.register (language := language) (graphBase locals graph) row.2⟩).map Sigma.fst
    simpa [List.map_map, Function.comp_def, BIR.operand] using nextTypes
  · intro allCopy
    apply vacant
    intro row member
    have tyMember : row.1 ∈ next.params.map Sigma.fst := List.mem_map_of_mem member
    rw [← nextTypes] at tyMember
    obtain ⟨operand, found, same⟩ := List.mem_map.mp tyMember
    exact same ▸ allCopy operand found

/-- A CFG transfer in the register view only writes the decoded header
registers. Operand evaluation and those virtual writes fix its result. -/
theorem registerTransfer_unique {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {ssa : SSA lang profile} {locals graph}
    {q planned actual : MemoryRegisters language profile}
    {edge : CFGEdge (Sigma (MemoryRead language.operands.Ty lang.literal))} {mode}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (plannedTick : (ssa.regView (language := language)).metaView.Transfer edge q planned false)
    (actualTick : (ssa.regView (language := language)).metaView.Transfer edge q actual mode) :
    mode = false ∧ actual = planned := by
  obtain ⟨values, read, header, evaluated, atBlock, _, wrote⟩ := plannedTick
  obtain ⟨actualValues, actualRead, actualHeader, actualEval, actualBlock, _, actualWrite⟩ := actualTick
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans actualEval))
  cases Option.some.inj (atBlock.symm.trans actualBlock)
  have decoded := atBlock
  change ((ssa.regView (language := language)).metaView.graphAt q.frame).bind
    (fun graph => graph.blocks.find? (·.id == edge.target)) = some header at decoded
  rw [registerGraph lookup] at decoded
  change (graph.blocks.map (decodedHeader (graphBase (language := language) locals graph))).find?
    (·.id == edge.target) = some header at decoded
  rw [Array.find?_map] at decoded
  obtain ⟨block, found, rfl⟩ := Option.map_eq_some_iff.mp decoded
  have members : block ∈ graph.blocks.toList :=
    Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some found)
  have readFrame := (Memory.readOperands_frame evaluated).frame
  have virtual : ∀ row ∈ (decodedHeader (graphBase (language := language) locals graph) block).params,
      (ssa.regView (language := language)).metaView.classAt read.frame row.2.logical.root = some .virtual := by
    intro row member
    obtain ⟨param, inParams, rfl⟩ := List.mem_map.mp member
    exact readFrame.symm ▸ registerClass_of_def (language := language) lookup
      (List.mem_flatMap.mpr ⟨block, members, List.mem_append_left _ inParams⟩)
  obtain ⟨normal, same⟩ := virtualParamOutcome_unique
    (q := {read with block := edge.target, instruction := 0}) virtual wrote actualWrite
  exact ⟨normal, same.symm⟩

/-- Jump and branch ticks are unique once their stored terminator is
fetched. The selected edge receives only virtual header registers. -/
theorem registerControl_unique {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {ssa : SSA lang profile} {locals graph block}
    {q planned actual : MemoryRegisters language profile} {mode}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == q.block) = some block)
    (atEnd : q.instruction = block.body.length)
    (control : (∃ edge, block.ending = .jump edge) ∨ (∃ test yes no, block.ending = .branch test yes no))
    (plannedTick : (ssa.regView (language := language)).StepOutcome q planned false)
    (actualTick : (ssa.regView (language := language)).StepOutcome q actual mode) :
    mode = false ∧ actual = planned := by
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) lookup found
  have absent : (block.body.map (decodeRegOp (graphBase (language := language) locals graph)))[q.instruction]? =
      none := List.getElem?_eq_none (by rw [List.length_map, atEnd]; exact Nat.le_refl _)
  have planned' := (viewOutcome body header).mp plannedTick
  have actual' := (viewOutcome body header).mp actualTick
  rw [absent] at planned' actual'
  rcases control with ⟨edge, ending⟩ | ⟨test, yes, no, ending⟩
  · have plannedTransfer := planned'.2
    have actualTransfer := actual'.2
    change (ssa.regView (language := language)).metaView.ControlStep q planned
      (lowerSSATerm (graphBase (language := language) locals graph) block.ending) false at plannedTransfer
    change (ssa.regView (language := language)).metaView.ControlStep q actual
      (lowerSSATerm (graphBase (language := language) locals graph) block.ending) mode at actualTransfer
    rw [ending] at plannedTransfer actualTransfer
    exact registerTransfer_unique lookup plannedTransfer actualTransfer
  · have plannedBranch := planned'.2
    have actualBranch := actual'.2
    change (ssa.regView (language := language)).metaView.ControlStep q planned
      (lowerSSATerm (graphBase (language := language) locals graph) block.ending) false at plannedBranch
    change (ssa.regView (language := language)).metaView.ControlStep q actual
      (lowerSSATerm (graphBase (language := language) locals graph) block.ending) mode at actualBranch
    rw [ending] at plannedBranch actualBranch
    obtain ⟨value, read, flag, eval, choose, jump⟩ := plannedBranch
    obtain ⟨value', read', flag', eval', choose', jump'⟩ := actualBranch
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (eval.symm.trans eval'))
    cases Option.some.inj (choose.symm.trans choose')
    exact registerTransfer_unique ((Memory.readValue_frame eval).frame.symm ▸ lookup) jump jump'

/-- Advance from a fetched SSA jump after evaluating its decoded arguments. -/
theorem registerJump_of_reads
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph parent edge}
    {p q read : MemoryRegisters language profile} {values}
    (formed : ssa.WF (language := language))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (fetched : graph.blocks.find? (·.id == q.block) = some parent)
    (pc : q.instruction = parent.body.length)
    (jump : parent.ending = .jump edge)
    (evaluated : (ssa.regView (language := language)).metaView.readOperands
      (edge.arguments.map (BIR.operand (graphBase locals graph))) q = some (values, read))
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p read)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) read) :
    ∃ next, (ssa.regView (language := language)).StepOutcome q next false ∧
      (ssa.regView (language := language)).metaView.Transfer (lowerEdge (graphBase locals graph) edge) q next false ∧
      InstructionBacking source (ssa.regView (language := language)).metaView p next ∧
      ((∀ operand ∈ edge.arguments, language.operands.isCopy operand.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) next) := by
  have parentMem : parent ∈ graph.blocks.toList := by
    simpa using Array.mem_of_find?_eq_some fetched
  have taken : edge ∈ Terminator.successors parent.ending := by
    rw [jump]
    exact .head _
  obtain ⟨next, transfer, related, vacant⟩ := registerTransfer_of_reads formed lookup frame
    parentMem taken evaluated point coverage
  obtain ⟨bodyAt, blockAt⟩ := registerBlock (ssa := ssa) (frame.symm ▸ lookup) fetched
  refine ⟨next, (viewOutcome bodyAt blockAt).mpr ?_, transfer, related, vacant⟩
  have absent : (parent.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
    rw [pc]
    apply List.getElem?_eq_none_iff.mpr
    simp
  rw [absent]
  refine ⟨by simpa using pc, ?_⟩
  change (ssa.regView (language := language)).metaView.ControlStep q next
    (lowerSSATerm (graphBase locals graph) parent.ending) false
  rw [jump]
  exact transfer

/-- The stored branch takes the same arm selected by its decoded test.
Its receiving transfer begins after the test read, so it retains any
operand consumption performed by the condition. -/
theorem registerBranch_of_reads
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph parent test yes no}
    {p q tested read : MemoryRegisters language profile} {flag value values}
    (formed : ssa.WF (language := language))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (fetched : graph.blocks.find? (·.id == q.block) = some parent)
    (pc : q.instruction = parent.body.length)
    (branch : parent.ending = .branch test yes no)
    (condition : (ssa.regView (language := language)).metaView.readValue q
      (BIR.registerRead (graphBase locals graph) test) = some (value, tested))
    (choice : language.operands.test value = some flag)
    (evaluated : (ssa.regView (language := language)).metaView.readOperands
      ((if flag then yes else no).arguments.map (BIR.operand (graphBase locals graph))) tested = some (values, read))
    (point : InstructionBacking source (ssa.regView (language := language)).metaView p read)
    (coverage : LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) read) :
    ∃ next, (ssa.regView (language := language)).StepOutcome q next false ∧
      (ssa.regView (language := language)).metaView.Transfer
        (lowerEdge (graphBase locals graph) (if flag then yes else no)) tested next false ∧
      InstructionBacking source (ssa.regView (language := language)).metaView p next ∧
      ((∀ operand ∈ (if flag then yes else no).arguments, language.operands.isCopy operand.1 = true) →
        LinearRegisterCoverage (ssa.regView (language := language)).metaView (graphBase locals graph) next) := by
  have parentMem : parent ∈ graph.blocks.toList :=
    Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some fetched)
  have taken : (if flag then yes else no) ∈ Terminator.successors parent.ending := by
    rw [branch]
    cases flag <;> simp [Terminator.successors]
  have testFrame := (Memory.readValue_frame condition).frame.trans frame
  obtain ⟨next, transfer, related, vacant⟩ := registerTransfer_of_reads formed lookup testFrame parentMem
    taken evaluated point coverage
  obtain ⟨bodyAt, headerAt⟩ := registerBlock (ssa := ssa) (frame.symm ▸ lookup) fetched
  have finished : (parent.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
    rw [pc]
    exact List.getElem?_eq_none (by simp)
  refine ⟨next, (viewOutcome bodyAt headerAt).mpr ?_, transfer, related, vacant⟩
  rw [finished]
  refine ⟨by simpa using pc, ?_⟩
  change (ssa.regView (language := language)).metaView.ControlStep q next
    (lowerSSATerm (graphBase locals graph) parent.ending) false
  rw [branch]
  refine ⟨value, tested, flag, condition, choice, ?_⟩
  cases flag <;> exact transfer

private theorem edgeCapture_typed {slice : Slice} {sourceGraph : EarlyMemGraph slice}
    {src root} (member : root ∈ EdgeCaptureRoots sourceGraph src) :
    ∃ ty, (root, ty) ∈ sourceGraph.incomingBindings (sliceLanguage slice).operands.isCopy src.target ∨
      BindingEvent.read root ty ∈ src.arguments.flatMap (fun a => a.2.bindingEvents) := by
  unfold EdgeCaptureRoots at member
  dsimp only at member
  rcases List.mem_append.mp (List.mem_eraseDups.mp member) with argument | incoming
  · obtain ⟨event, found, eq⟩ := List.mem_filterMap.mp argument
    cases event with
    | read key ty =>
      cases Option.some.inj eq
      exact ⟨ty, .inr found⟩
    | write | forget => cases eq
  · obtain ⟨⟨key, ty⟩, found, eq⟩ := List.mem_map.mp incoming
    cases eq
    exact ⟨ty, .inl found⟩

theorem SlotsRead.runCopies
    {slice : Slice} {profile : Profile} {source target : EarlyMem slice profile}
    {base p q before slots args}
    (reads : SlotsRead (slice := slice) before slots args)
    (point : InstructionPoint (language := sliceLanguage slice) source target base before p q)
    (copy : ∀ root ty operand, before root = some ⟨ty, operand⟩ →
      (sliceLanguage slice).operands.isCopy ty = true)
    (available : ∀ slot ∈ slots, ∃ value, source.loadValue (language := sliceLanguage slice)
      p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some value) :
    ∃ values, target.readOperands (language := sliceLanguage slice) (args.map (BIR.operand base)) q =
      some (values, q) ∧
      slots.mapM (fun slot => source.loadValue (language := sliceLanguage slice)
        p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩) = some values := by
  induction reads with
  | nil => exact ⟨[], rfl, rfl⟩
  | @cons root ty operand slots args lookup tail ih =>
    obtain ⟨value, loaded⟩ := available _ (.head _)
    have valueAt := (point.virtual _ _ _ lookup).symm.trans loaded
    obtain ⟨read, evaluated⟩ := registerRead_of_value point.targetUnaddressed.1
      point.targetOwnershipBounded valueAt
    have same : read = q := by
      cases operand with
      | literal literal =>
        change target.readValue (language := sliceLanguage slice) q (.literal literal) = _ at evaluated
        have mapped := (Memory.readLiteral_eq (language := sliceLanguage slice)
          target q literal).symm.trans evaluated
        obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp mapped
        exact (Prod.mk.inj eq).2.symm
      | value reg =>
        have copied := copy root ty (.value reg) lookup
        change target.readValue (language := sliceLanguage slice) q
          (if (sliceLanguage slice).operands.isCopy ty then .copy (BIR.register base reg)
            else .move (BIR.register base reg)) = _ at evaluated
        rw [ite_eq_left copied] at evaluated
        exact ((Memory.copyRead_iff ..).mp evaluated).2.2.2
    subst read
    obtain ⟨values, readTail, loadedTail⟩ := ih (fun slot member => available slot (.tail _ member))
    refine ⟨value :: values, ?_, ?_⟩
    · change (do
        let (v, read) ← target.readValue (language := sliceLanguage slice) q (BIR.registerRead base operand)
        let (vs, done) ← target.readOperands (language := sliceLanguage slice) (args.map (BIR.operand base)) read
        pure (v :: vs, done)) = _
      with_unfolding_all rw [evaluated]
      change (do
        let (vs, done) ← target.readOperands (language := sliceLanguage slice) (args.map (BIR.operand base)) q
        pure (value :: vs, done)) = _
      with_unfolding_all rw [readTail]
      rfl
    · simp [List.mapM_cons, loaded, loadedTail]

theorem slotsRead_lookup {slice : Slice} {before : Env slice} {slots args}
    (reads : SlotsRead before slots args) :
    ∀ slot ∈ slots, ∃ operand, before slot.1 = some ⟨slot.2, operand⟩ := by
  induction reads with
  | nil => intro _ member; cases member
  | cons lookup tail ih =>
    intro slot member
    rcases List.mem_cons.mp member with rfl | later
    · exact ⟨_, lookup⟩
    · exact ih _ later

/-- Select the checked arm using the source branch's actual test read.
Every captured root has a concrete load at the post-test checkpoint. -/
theorem EdgeRenames.branchCaptureLoads
    {slice : Slice} {profile : Profile} {source : EarlyMem slice profile}
    {fn graph witness before yesSite noSite yesArg noArg yes no yesTarget noTarget test mode}
    {block : EarlyMemBlock slice} {p next : MemoryRegisters (sliceLanguage slice) profile}
    (left : EdgeRenames source fn graph witness yesSite yesArg before yes yesTarget)
    (_right : EdgeRenames source fn graph witness noSite noArg before no noTarget)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : p.frame = fn)
    (fetched : source.blockAt (language := sliceLanguage slice) p = some block)
    (pc : p.instruction = block.body.length)
    (ending : block.ending = .branch test yes no)
    (declared : RhoDeclared source fn before)
    (step : source.ControlStep (language := sliceLanguage slice) p next block.ending mode) :
    ∃ value read flag,
      source.readValue (language := sliceLanguage slice) p test = some (value, read) ∧
      (sliceLanguage slice).operands.test value = some flag ∧
      source.Transfer (language := sliceLanguage slice) (if flag then yes else no) read next mode ∧
      ∀ graph slots, source.graphAt fn = some graph →
        SlotsRead before slots (if flag then yesTarget else noTarget).arguments →
        (∀ slot ∈ slots, slot.1 ∈ EdgeCaptureRoots graph (if flag then yes else no)) →
        ∀ slot ∈ slots, ∃ val, source.loadValue (language := sliceLanguage slice)
          read (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some val := by
  obtain ⟨sourceGraph, _, _, _, _, _, _, _, _, _, _, _, _, _, sourceFound, _⟩ := left.route
  have fnFound : source.graphAt p.frame = some sourceGraph := frame.symm ▸ sourceFound
  have found : sourceGraph.blocks.find? (fun b : EarlyMemBlock slice => b.id == p.block) = some block :=
    (congrArg (fun (g : Option (EarlyMemGraph slice)) =>
      g.bind (fun blocks => blocks.blocks.find? (fun b : EarlyMemBlock slice => b.id == p.block))) fnFound).symm.trans fetched
  obtain ⟨value, read, flag, evaluated, tested, transfer, available⟩ :=
    Memory.definitelyBound_branch handoff.promotion reached fnFound found pc ending step
  have afterFrame : read.frame = fn := (Memory.readValue_frame evaluated).frame.trans frame
  refine ⟨value, read, flag, evaluated, tested, transfer, ?_⟩
  intro actualGraph slots actualFound incoming captured slot member
  cases Option.some.inj (actualFound.symm.trans sourceFound)
  obtain ⟨ty, need⟩ := edgeCapture_typed (captured slot member)
  obtain ⟨typed, _, backed⟩ := available slot.1 ty need
  obtain ⟨operand, binding⟩ := slotsRead_lookup incoming slot member
  have static := (declared _ _ _ binding).1
  have typedAt : source.rootType (language := sliceLanguage slice) fn slot.1 = some ty := afterFrame ▸ typed
  cases Option.some.inj (static.symm.trans typedAt)
  exact backed

/-- Evaluate the checked incoming SSA jump arguments using the concrete
bindings proved at the reached Memory jump. Copy captures leave the target
state intact for the subsequent receiving transfer. -/
private theorem jumpCaptureLoads
    {slice : Slice} {profile : Profile} {source : EarlyMem slice profile}
    {p before fn sourceGraph src slots args}
    {block : EarlyMemBlock slice}
    (incoming : SlotsRead before slots args)
    (captured : ∀ slot ∈ slots, slot.1 ∈ EdgeCaptureRoots sourceGraph src)
    (sourceFound : source.graphAt fn = some sourceGraph)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : p.frame = fn)
    (fetched : source.blockAt (language := sliceLanguage slice) p = some block)
    (pc : p.instruction = block.body.length)
    (jump : block.ending = .jump src)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before) :
    ∀ slot ∈ slots, ∃ value, source.loadValue (language := sliceLanguage slice)
      p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some value := by
  have fn : source.graphAt p.frame = some sourceGraph := frame.symm ▸ sourceFound
  have found : sourceGraph.blocks.find? (·.id == p.block) = some block := by
    exact (congrArg (fun (g : Option (EarlyMemGraph slice)) =>
      g.bind (fun blocks => blocks.blocks.find? (fun b : EarlyMemBlock slice => b.id == p.block))) fn).symm.trans fetched
  intro slot member
  obtain ⟨ty, needed⟩ := edgeCapture_typed (captured slot member)
  obtain ⟨rootTy, _, load⟩ := Memory.definitelyBound_jump handoff.promotion reached fn found pc jump needed
  obtain ⟨operand, bound⟩ := slotsRead_lookup incoming slot member
  have rhoTy := (declared _ _ _ bound).1
  rw [frame, rhoTy] at rootTy
  cases Option.some.inj rootTy
  exact load

theorem slotsRead_copy {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {fn before slots args}
    (reads : SlotsRead (slice := slice) before slots args)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before) :
    ∀ arg ∈ args, (sliceLanguage slice).operands.isCopy arg.1 = true := by
  induction reads with
  | nil => intro _ member; cases member
  | cons bound rest ih =>
    intro arg member
    rcases List.mem_cons.mp member with rfl | later
    · exact declared.copy handoff bound
    · exact ih _ later

theorem receivedSlots {slice : Slice} {profile : Profile}
    {source target : EarlyMem slice profile} {p q next base}
    {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))} {values}
    (types : slots.map Prod.snd = params.map Sigma.fst)
    (distinct : (params.map (·.2.id)).Nodup)
    (classes : ∀ param ∈ params, target.classAt (language := sliceLanguage slice)
      q.frame (BIR.register (language := sliceLanguage slice) base param.2).logical.root = some .virtual)
    (writes : target.WriteParams (language := sliceLanguage slice)
      (params.map (fun row => ⟨row.1, BIR.register base row.2⟩)) values q next false)
    (loaded : slots.mapM (fun slot => source.loadValue (language := sliceLanguage slice)
      p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩) = some values) :
    VirtualEnvironment (language := sliceLanguage slice) source target base
      (ReferenceSSA.Register.envFromSlots slots params) p next := by
  induction slots generalizing params values q with
  | nil => intro _ _ _ impossible; cases impossible
  | cons slot rest ih =>
    obtain ⟨root, ty⟩ := slot
    cases params with
    | nil => cases types
    | cons param params =>
      obtain ⟨paramTy, reg⟩ := param
      obtain ⟨rfl, tailTypes⟩ := List.cons.inj types
      rw [List.mapM_cons] at loaded
      obtain ⟨value, head, pending⟩ := Option.bind_eq_some_iff.mp loaded
      obtain ⟨vals, tail, eq⟩ := Option.bind_eq_some_iff.mp pending
      cases Option.some.inj eq
      cases writes with
      | cons began wrote later =>
        rename_i started stored
        have frame : started.frame = q.frame := by
          split at began
          · exact congrArg (fun state : MemoryRegisters (sliceLanguage slice) profile => state.frame) began
          · exact (beginsPoint began).2.2.1
        have sameFrame := (writesPoint wrote).2.2.1.trans frame
        have tailClasses := fun row member => sameFrame.symm ▸ classes row (.tail _ member)
        have tailDistinct := List.nodup_cons.mp distinct
        have tailEnv := ih tailTypes tailDistinct.2 tailClasses later tail
        intro other t operand bound
        change (if other = root then some ⟨ty, SSARead.value reg⟩
          else ReferenceSSA.Register.envFromSlots rest params other) = _ at bound
        split at bound
        · rename_i eqRoot
          subst other
          cases Option.some.inj bound
          have preserved := virtualLoad_afterVirtualParams (language := sliceLanguage slice)
            (ty := ty) (root := (BIR.register (language := sliceLanguage slice) base reg).logical.root)
            later (fun dst member => by
              obtain ⟨row, found, rfl⟩ := List.mem_map.mp member
              exact ⟨rfl, tailClasses row found⟩)
            (fun dst member eq => by
              obtain ⟨row, found, rfl⟩ := List.mem_map.mp member
              exact tailDistinct.1 (List.mem_map.mpr ⟨row, found,
                (Nat.add_left_cancel (congrArg PlaceId.id eq)).symm⟩))
          exact head.trans (preserved.trans wrote.2.2.2.1).symm
        · exact tailEnv other t operand bound

private theorem receiveSlots
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph p q tested dst slots values} {glue : EarlySSABlock slice}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : tested.frame = fn)
    (receive : ∃ arrived, (ssa.regView (language := sliceLanguage slice)).StepOutcome q arrived false ∧
      ssa.regView.metaView.Transfer (lowerEdge (graphBase (language := sliceLanguage slice) locals graph) dst) tested arrived false ∧
      InstructionBacking source ssa.regView.metaView p arrived ∧
      LinearRegisterCoverage ssa.regView.metaView (graphBase (language := sliceLanguage slice) locals graph) arrived)
    (glueFound : graph.blocks.find? (·.id == dst.target) = some glue)
    (glueTypes : slots.map Prod.snd = glue.params.map Sigma.fst)
    (distinct : (glue.params.map (·.2.id)).Nodup)
    (evaluated : ssa.regView.metaView.readOperands (language := sliceLanguage slice)
      (dst.arguments.map (BIR.operand (graphBase (language := sliceLanguage slice) locals graph))) tested =
        some (values, tested))
    (loaded : slots.mapM (fun slot => source.loadValue (language := sliceLanguage slice)
      p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩) = some values) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := graphBase (language := sliceLanguage slice) locals graph
    ∃ arrived,
      view.StepOutcome q arrived false ∧ arrived.block = dst.target ∧ arrived.instruction = 0 ∧
      arrived.callers = tested.callers ∧
      InstructionPoint (language := sliceLanguage slice) source view.metaView base
        (ReferenceSSA.Register.envFromSlots slots glue.params) p arrived ∧
      LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base arrived := by
  dsimp only
  let view := ssa.regView (language := sliceLanguage slice)
  let base := graphBase (language := sliceLanguage slice) locals graph
  obtain ⟨arrived, entered, transfer, backing, vacant⟩ := receive
  obtain ⟨actual, read, header, eval, found, _, writes⟩ := transfer
  have same : (values, tested) = (actual, read) := Option.some.inj (evaluated.symm.trans eval)
  cases same
  have glueHeader := (registerBlock (ssa := ssa) (q := atPoint tested dst.target 0)
    (language := sliceLanguage slice) (frame.symm ▸ lookup) glueFound).2
  have headerEq : header = decodedHeader (language := sliceLanguage slice) base glue :=
    Option.some.inj (found.symm.trans glueHeader)
  subst header
  let opened := atPoint tested dst.target 0
  have params : view.metaView.WriteParams
      (glue.params.map (fun row => ⟨row.1, BIR.register (language := sliceLanguage slice) base row.2⟩))
      values opened arrived false := writes
  have position := writeParamsPoint params
  have classes : ∀ row ∈ glue.params, view.metaView.classAt (language := sliceLanguage slice)
      opened.frame (BIR.register (language := sliceLanguage slice) base row.2).logical.root =
          some .virtual := by
    intro row member
    have defn : row ∈ graphDefs graph := List.mem_flatMap.mpr ⟨glue,
      by simpa using Array.mem_of_find?_eq_some glueFound, List.mem_append_left _ member⟩
    exact frame.symm ▸ registerClass_of_def (language := sliceLanguage slice) lookup defn
  have virtual := receivedSlots glueTypes distinct classes params loaded
  exact ⟨arrived, entered, position.1, position.2.1, position.2.2.2.1, ⟨backing, virtual⟩, vacant⟩

theorem receiveJumpSlots
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph p q dst slots values} {parent glue : EarlySSABlock slice}
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : q.frame = fn)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (glueFound : graph.blocks.find? (·.id == dst.target) = some glue)
    (glueTypes : slots.map Prod.snd = glue.params.map Sigma.fst)
    (distinct : (glue.params.map (·.2.id)).Nodup)
    (copies : ∀ arg ∈ dst.arguments, (sliceLanguage slice).operands.isCopy arg.1 = true)
    (point : InstructionBacking (language := sliceLanguage slice) source ssa.regView.metaView p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (graphBase (language := sliceLanguage slice) locals graph) q)
    (evaluated : ssa.regView.metaView.readOperands (language := sliceLanguage slice)
      (dst.arguments.map (BIR.operand (graphBase (language := sliceLanguage slice) locals graph))) q =
        some (values, q))
    (loaded : slots.mapM (fun slot => source.loadValue (language := sliceLanguage slice)
      p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩) = some values) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := graphBase (language := sliceLanguage slice) locals graph
    ∃ arrived,
      view.StepOutcome q arrived false ∧ arrived.block = dst.target ∧ arrived.instruction = 0 ∧
      arrived.callers = q.callers ∧
      InstructionPoint (language := sliceLanguage slice) source view.metaView base
        (ReferenceSSA.Register.envFromSlots slots glue.params) p arrived ∧
      LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base arrived := by
  obtain ⟨arrived, entered, transfer, backing, vacant⟩ := registerJump_of_reads
    (language := sliceLanguage slice) formed lookup frame targetFetch targetPC targetJump
    evaluated point coverage
  exact receiveSlots lookup frame ⟨arrived, entered, transfer, backing, vacant copies⟩
    glueFound glueTypes distinct evaluated loaded

private theorem slotRegister_mem {slice : Slice} {slots : List (PlaceId × EarlyTy)}
    {params : List (Sigma (SSAValue EarlyTy))} {root ty} {reg : SSAValue EarlyTy ty}
    (bound : ReferenceSSA.Register.envFromSlots (slice := slice) slots params root = some ⟨ty, .value reg⟩) :
    ⟨ty, reg⟩ ∈ params := by
  induction slots generalizing params with
  | nil => cases bound
  | cons slot rest ih =>
    cases params with
    | nil => cases bound
    | cons row rows =>
      obtain ⟨rowTy, rowReg⟩ := row
      change (if root = slot.1 then some ⟨rowTy, SSARead.value rowReg⟩
        else ReferenceSSA.Register.envFromSlots rest rows root) = _ at bound
      split at bound
      · cases Option.some.inj bound
        exact .head _
      · exact .tail _ (ih bound)

private theorem slotEnv_fresh {slice : Slice} {profile : Profile}
    {ssa : EarlySSA slice profile} {fn locals} {graph : EarlySSAGraph slice}
    {block : EarlySSABlock slice} {slots}
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (member : block ∈ graph.blocks.toList) :
    ReferenceSSA.Register.Env.AvoidsDefs (ReferenceSSA.Register.envFromSlots slots block.params) block.body := by
  intro root ty reg bound op inBody dst defined same
  have regParam := slotRegister_mem bound
  have unique : ((graphDefs graph).map (·.2.id)).Nodup :=
    formed.1.formed.defsNodup _ (AList.lookup_mem lookup)
  obtain ⟨prefixBlocks, suffixBlocks, split⟩ := List.append_of_mem member
  simp only [graphDefs, split, List.flatMap_append, List.flatMap_cons, blockDefs, List.map_append,
    List.nodup_append] at unique
  have inDefs : dst.2.id ∈ (block.body.flatMap opDefs).map (·.2.id) :=
    List.mem_map_of_mem (List.mem_flatMap.mpr ⟨op, inBody, defined⟩)
  exact unique.2.1.1.2.2 reg.id (List.mem_map_of_mem regParam) dst.2.id inDefs same

/-- The endpoint of the checked edge is a retained head with the same
suspended callers and an environment declared for that head. -/
structure EdgeDestination {slice : Slice} {profile : Profile}
    (source : EarlyMem slice profile) (fn : FnId)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal)
    (p q next targetNext : MemoryRegisters (sliceLanguage slice) profile) : Prop where
  sourceFrame : next.frame = p.frame
  sourceHead : ∃ block, source.blockAt next = some block
  sourcePC : next.instruction = 0
  image : witness.blockMap next.block = some targetNext.block
  targetPC : targetNext.instruction = 0
  sourceCallers : next.callers = p.callers
  targetCallers : targetNext.callers = q.callers
  declared : RhoDeclared source fn (witness.entryRho next.block)
  bindings : ∀ block, source.blockAt next = some block → BindingRoute source next block (witness.entryRho next.block)

private def GlueReplay
    {slice : Slice} {profile : Profile}
    (source : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (graph : EarlySSAGraph slice)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal) (site : CFGSite)
    (p q next : MemoryRegisters (sliceLanguage slice) profile)
    (src : CFGEdge (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)))
    (dst : CFGEdge (TypedRead slice))
    (mode : Bool) : Prop :=
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ (arrived loaded targetRead sourceRead : MemoryRegisters (sliceLanguage slice) profile) (glue : EarlySSABlock slice) (header : EarlyMemBlock slice)
        (head : EarlySSABlock slice),
    ∃ sourceGraph outgoing loads args afterReads updated dests values headSlots runtimeValues,
      view.StepOutcome q arrived false ∧
      Steps (fun a b => view.StepOutcome a b false) arrived loaded ∧
      Nonempty (OperandSchedule view arrived loaded loads.length) ∧
      graph.blocks.find? (·.id == dst.target) = some glue ∧
      graph.blocks.find? (·.id == outgoing.target) = some head ∧
      glue.body = List.append loads (transferOps (slice := slice) site dests values) ∧ glue.ending = .jump outgoing ∧
      loaded.frame = fn ∧ loaded.block = dst.target ∧ loaded.instruction = loads.length ∧
      source.readOperands src.arguments p = some (runtimeValues, sourceRead) ∧
      view.metaView.readOperands (args.map (BIR.operand base)) loaded = some (runtimeValues, targetRead) ∧
      InstructionPoint source view.metaView base afterReads sourceRead targetRead ∧
      LinearRegisterCoverage view.metaView base targetRead ∧
      RhoDeclared source fn afterReads ∧ ParamsRename afterReads header.params args updated dests values ∧
      source.ParamOutcome header.params runtimeValues
        {sourceRead with block := src.target, instruction := 0} next mode ∧
      SlotsRead updated headSlots outgoing.arguments ∧
      headSlots.map Prod.snd = head.params.map Sigma.fst ∧
      witness.entryRho src.target = ReferenceSSA.Register.envFromSlots headSlots head.params ∧
      source.graphAt fn = some sourceGraph ∧
      sourceGraph.blocks.find? (·.id == src.target) = some header ∧
      headSlots = incomingSlots sourceGraph header ∧ (head.params.map (·.2.id)).Nodup ∧
      loaded.callers = q.callers ∧ witness.blockMap src.target = some outgoing.target

/-- Replay a checked edge from the post-test or jump checkpoint. -/
private theorem EdgeRenames.runGlueOperands
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q tested next src dst mode}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : tested.frame = fn)
    (callers : tested.callers = q.callers)
    (captureLoads : ∀ srcGraph slots, source.graphAt fn = some srcGraph →
      SlotsRead before slots dst.arguments →
      (∀ slot ∈ slots, slot.1 ∈ EdgeCaptureRoots srcGraph src) →
      ∀ slot ∈ slots, ∃ value, source.loadValue (language := sliceLanguage slice)
        p (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some value)
    (receive : (∀ arg ∈ dst.arguments, (sliceLanguage slice).operands.isCopy arg.1 = true) →
      ∀ vals, ssa.regView.metaView.readOperands
      (dst.arguments.map (BIR.operand (graphBase (language := sliceLanguage slice) locals graph))) tested = some (vals, tested) →
      ∃ arrived, (ssa.regView (language := sliceLanguage slice)).StepOutcome q arrived false ∧
        ssa.regView.metaView.Transfer (lowerEdge (graphBase (language := sliceLanguage slice) locals graph) dst) tested arrived false ∧
        InstructionBacking source ssa.regView.metaView p arrived ∧
        LinearRegisterCoverage ssa.regView.metaView (graphBase (language := sliceLanguage slice) locals graph) arrived)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p tested)
    (step : source.Transfer (language := sliceLanguage slice) src p next mode) :
    GlueReplay source ssa fn graph witness site p q next src dst mode := by
  unfold GlueReplay
  dsimp only
  obtain ⟨sourceGraph, header, glue, head, outgoing, carried, loads, args, afterReads, updated,
    dests, values, glueSlots, headSlots, sourceFound, sourceHeader, glueFound, headFound, mapped, _,
    glueEnding, glueTypes, headTypes, incoming, carriedEnv, checked, renamed, params, glueBody,
    onward, distinct, headDistinct, entry, captured, needed⟩ := edge.route
  let view := ssa.regView (language := sliceLanguage slice)
  let base := graphBase (language := sliceLanguage slice) locals graph
  have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa fn = base :=
    SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have incomingPoint : InstructionPoint source view.metaView base before p tested := baseEq ▸ point
  obtain ⟨captures, capturedValues, sourceLoads⟩ := SlotsRead.runCopies incoming incomingPoint
    (fun _ _ _ bound => declared.copy handoff bound) (captureLoads sourceGraph glueSlots sourceFound incoming captured)
  obtain ⟨arrived, entered, label, index, arrivedCallers, related, vacant⟩ := receiveSlots lookup frame
    (receive (slotsRead_copy incoming handoff declared) captures capturedValues) glueFound glueTypes distinct capturedValues sourceLoads
  have glueFrame := related.frame.symm.trans (point.frame.trans frame)
  have arrivedPoint : InstructionPoint source view.metaView (SSA.baseOf ssa fn) carried p arrived :=
    baseEq.symm ▸ carriedEnv.symm ▸ related
  have arrivedCoverage : LinearRegisterCoverage view.metaView (SSA.baseOf ssa fn) arrived :=
    baseEq.symm ▸ vacant
  have stored : StoredLoadInterval ssa fn dst.target loads.length loads := by
    refine ⟨locals, graph, glue, lookup, glueFound, ?_⟩
    have interval := residualLoadInterval_split (slice := slice) [] loads (transferOps site dests values)
    simp only [List.nil_append, List.length_nil, Nat.zero_add] at interval
    exact glueBody.symm ▸ interval
  have glueMem : glue ∈ graph.blocks.toList := by
    simpa using Array.mem_of_find?_eq_some glueFound
  have fresh : ReferenceSSA.Register.Env.AvoidsDefs carried (List.append loads (transferOps (slice := slice) site dests values)) :=
    glueBody ▸ carriedEnv.symm ▸ slotEnv_fresh formed lookup glueMem
  have declaredGlue : RhoDeclared source fn carried :=
    carriedEnv.symm ▸ SlotsRead.declared incoming declared glue.params glueTypes
  obtain ⟨runtime, sourceRead, actual, evaluated, found, _, writes⟩ := step
  have srcGraph : source.graphAt p.frame = some sourceGraph := (point.frame.trans frame).symm ▸ sourceFound
  have actualHeader : actual = header := by
    have found' : source.blockAt (language := sliceLanguage slice) {p with block := src.target} = some header :=
      (congrArg (fun (g : Option (EarlyMemGraph slice)) => g.bind
        (fun g => g.blocks.find? (fun b : EarlyMemBlock slice => b.id == src.target))) srcGraph).trans sourceHeader
    exact Option.some.inj (found.symm.trans found')
  subst actual
  obtain ⟨loaded, steps, _, run, initializes⟩ := stored.runOperands formed renamed glueFrame label
    (by simpa using index) arrivedPoint fresh checked arrivedCoverage evaluated
  obtain ⟨actualValues, actualRead, targetRead, evaluated', replay, consumed⟩ :=
    stored.consumeOperands formed renamed arrivedPoint handoff declaredGlue fresh run
  cases Option.some.inj (evaluated'.symm.trans evaluated)
  obtain ⟨_, _, _, _, finalFrame, finalLabel, finalPC, prepared, _⟩ :=
    stored.simulateLoadPrefix formed arrivedPoint.toInstructionBacking run
  have afterCoverage := stored.coverageAfterOperands formed renamed glueFrame finalFrame
    prepared.targetUnique arrivedCoverage initializes replay
  have sourceIndexed := Eq.mp (congrArg (fun arguments => source.readOperands (language := sliceLanguage slice)
    arguments p = some (runtime, sourceRead)) (indexedOperandReads_source (slice := slice) 0 src.arguments).symm) evaluated
  have scheduled : Nonempty (OperandSchedule view arrived loaded loads.length) := by
    simpa only [Nat.sub_zero] using run.schedule stored formed arrivedPoint.toInstructionBacking
  exact ⟨arrived, loaded, targetRead, sourceRead, glue, header, head, sourceGraph, outgoing, loads, args, afterReads,
    updated, dests, values, headSlots, runtime, entered, steps, scheduled, glueFound, headFound, glueBody,
    glueEnding, finalFrame, finalLabel, finalPC, evaluated, replay, consumed, afterCoverage,
    (fun root ty operand bound => declaredGlue root ty operand (renamed.lookupBefore bound)),
    params, writes, onward, headTypes, entry, sourceFound, sourceHeader, needed, headDistinct,
    ((OperandLoadRun.callers stored run sourceIndexed).trans arrivedCallers).trans callers, mapped⟩

/-- Run the checked receiving jump and the stored glue loads, and relate
operand evaluation to the actual Memory transfer checkpoint. -/
theorem EdgeRenames.runJumpGlueOperands
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q next src dst mode}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : q.frame = fn)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceJump : sourceBlock.ending = .jump src)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) q)
    (step : source.Transfer (language := sliceLanguage slice) src p next mode) :
    GlueReplay source ssa fn graph witness site p q next src dst mode := by
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  apply EdgeRenames.runGlueOperands edge handoff formed lookup frame rfl ?_ ?_ declared point step
  · exact fun srcGraph slots sourceFound incoming captured =>
      jumpCaptureLoads incoming captured sourceFound handoff reached (point.frame.trans frame)
        sourceFetch sourcePC sourceJump declared
  · intro copies vals evaluated
    obtain ⟨arrived, entered, transfer, backing, vacant⟩ := registerJump_of_reads
      formed lookup frame targetFetch targetPC targetJump evaluated point.toInstructionBacking (baseEq ▸ coverage)
    exact ⟨arrived, entered, transfer, backing, vacant copies⟩

private theorem virtualParamsOf_mem {params : List (Sigma (MemoryPlace EarlyTy))} {r t}
    (member : (r, t) ∈ virtualParamsOf params) :
    ∃ p ∈ params, p.1 = t ∧ p.2.logical.root = r ∧ p.2.storage = .virtual := by
  obtain ⟨⟨ty, ⟨logical, cls⟩⟩, found, eq⟩ := List.mem_filterMap.mp member
  cases cls
  · cases Option.some.inj eq
    exact ⟨_, found, rfl, rfl, rfl⟩
  · cases eq

private theorem incomingSlot_bound {slice : Slice} {graph : EarlyMemGraph slice} {block : EarlyMemBlock slice}
    (unique : VirtualParamDestinations block.params)
    {slot} (member : slot ∈ incomingSlots graph block) :
    Memory.pointBindings (language := sliceLanguage slice) graph block 0 slot.1 slot.2 := by
  change slot ∈ virtualParamsOf block.params ++
    (graph.incomingBindings (sliceLanguage slice).operands.isCopy block.id).filter
      (fun fact => !(virtualParamsOf block.params).any (·.1 == fact.1)) at member
  rcases List.mem_append.mp member with virtual | inherited
  · obtain ⟨p, inParams, ty, root, cls⟩ := virtualParamsOf_mem virtual
    exact ty ▸ root ▸ Memory.pointBindings_param (language := sliceLanguage slice) unique inParams cls
  · obtain ⟨needed, unshadowed⟩ := List.mem_filter.mp inherited
    refine Memory.pointBindings_incoming (language := sliceLanguage slice) needed ?_
    intro p inParams cls same
    have projected : (p.2.logical.root, p.1) ∈ virtualParamsOf block.params := by
      apply List.mem_filterMap.mpr
      refine ⟨p, inParams, ?_⟩
      obtain ⟨_, ⟨_, storage⟩⟩ := p
      cases cls
      rfl
    have shadow : (virtualParamsOf block.params).any (·.1 == slot.1) = true :=
      List.any_eq_true.mpr ⟨_, projected, by simp [same]⟩
    simp only [shadow, Bool.not_true, Bool.false_eq_true] at unshadowed

private theorem retainedEdgeBindings {slice : Slice} {profile : Profile} {source : EarlyMem slice profile} {next : MemoryRegisters (sliceLanguage slice) profile}
    {sourceGraph header headSlots headParams label}
    {witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal}
    (graphAt : source.graphAt next.frame = some sourceGraph)
    (found : source.blockAt next = some header) (pc : next.instruction = 0) (block : next.block = label)
    (entry : witness.entryRho label = Register.envFromSlots headSlots headParams)
    (types : headSlots.map Prod.snd = headParams.map Sigma.fst)
    (needed : headSlots = incomingSlots sourceGraph header)
    (unique : VirtualParamDestinations header.params) :
    ∀ other, source.blockAt next = some other → BindingRoute source next other (witness.entryRho next.block) := by
  intro other actual
  cases Option.some.inj (found.symm.trans actual)
  have within : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      (Register.envFromSlots headSlots headParams)
        (Memory.pointBindings (language := sliceLanguage slice) sourceGraph header 0) :=
    slotsWithin types (fun slot member => incomingSlot_bound unique (needed ▸ member))
  exact BindingRoute.atHead graphAt pc (block.symm ▸ entry.symm ▸ within)

theorem ParamsRename.transferTypes {slice : Slice} {before params args after dests values}
    (rename : ParamsRename (slice := slice) before params args after dests values) :
    values.map Sigma.fst = dests.map Sigma.fst := by
  induction rename with
  | nil => rfl
  | virtual _ ih => exact ih
  | materialized _ ih => exact congrArg (_ :: ·) ih

/-- A stored physical transfer, whether in edge glue or an entry prologue,
uses the actual target write outcome at its checked instruction. -/
theorem StoredLoadPrefix.reflectParameterTransfer {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn block start loads site before after params args dests operands values physical}
    {p q read template done : MemoryRegisters (sliceLanguage slice) profile} {mode actualMode}
    (stored : StoredLoadPrefix ssa fn block start loads (.synthetic site (.transfer dests operands)))
    (frame : q.frame = fn) (label : q.block = block) (pc : q.instruction = start)
    (rename : ParamsRename (slice := slice) before params args after dests operands)
    (unique : VirtualParamDestinations params)
    (checked : ∀ row ∈ params, PlaceChecked source p.frame row.2)
    (layouts : source.LayoutsWF)
    (point : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p read)
    (projected : ParameterValues (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) read params args values physical)
    (evaluated : (ssa.regView (language := sliceLanguage slice)).metaView.readOperands
      (operands.map (BIR.operand (SSA.baseOf (language := sliceLanguage slice) ssa fn))) q =
        some (physical, read))
    (progress : source.ParamOutcome params values p template mode)
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q done actualMode) :
    ∃ next, source.ParamOutcome params values p next actualMode ∧
      (actualMode = false → InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
        (SSA.baseOf (language := sliceLanguage slice) ssa fn) after next done) := by
  obtain ⟨actualValues, actualRead, saved, actualEval, _, outcome, rfl⟩ :=
    (stored.atOperation frame label pc).mp tick
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans actualEval))
  obtain ⟨next, reflected, preserved⟩ :=
    ParamsRename.reflectOutcome rename unique checked point projected layouts progress outcome
  exact ⟨next, reflected, fun normal => (preserved normal).advanceTarget⟩

theorem writtenParamClass {memory : Memory lang profile}
    {p next : MemoryRegisters language profile} {params values ceiling mode}
    (writes : memory.WriteParams params values p next mode ceiling) (normal : mode = false) :
    ∀ row ∈ params, memory.classAt p.frame row.2.logical.root = some row.2.storage := by
  induction writes with
  | nil => intro _ member; cases member
  | @cons ty place params value values state started stored next exhausting ceiling opens write tail ih =>
    have startedFrame : started.frame = state.frame := by
      split at opens
      · cases opens; rfl
      · exact (beginsPoint opens).2.2.1
    intro row member
    rcases List.mem_cons.mp member with rfl | later
    · exact startedFrame ▸ (write_tracked write).choose_spec.2
    · have frame := (writesPoint write).2.2.1.trans startedFrame
      exact frame ▸ ih normal row later
  | exhausted => cases normal

theorem fetchedViewOp {rv : RegView lang profile}
    {q next : MemoryRegisters language profile} {body block op mode}
    (fetched : rv.bodyAt q.frame q.block = some body)
    (metadata : rv.metaView.blockAt q = some block)
    (pc : body[q.instruction]? = some op)
    (tick : rv.opStep q next op mode) :
    rv.StepOutcome q next mode := by
  apply (viewOutcome fetched metadata).mpr
  rw [pc]
  exact tick

/-- After the physical edge batch, the checked receiving jump has a
unique outcome and reestablishes the retained entry environment. -/
def EdgeArrival {slice : Slice} {profile : Profile}
    (source : EarlyMem slice profile) (ssa : EarlySSA slice profile) (fn : FnId)
    (witness : RenamingWitness EarlyTy (sliceLoweringLanguage slice).literal)
    (p q next finished : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  let view := ssa.regView (language := sliceLanguage slice)
  ∃ arrived, view.StepOutcome finished arrived false ∧
    (∀ actual mode, view.StepOutcome finished actual mode → mode = false ∧ actual = arrived) ∧
    InstructionPoint source view.metaView (SSA.baseOf (language := sliceLanguage slice) ssa fn)
      (witness.entryRho next.block) next arrived ∧
    LinearRegisterCoverage view.metaView (SSA.baseOf (language := sliceLanguage slice) ssa fn) arrived ∧
    EdgeDestination source fn witness p q next arrived

/-- Invert the physical write at the end of a replayed edge prefix.
The original whole transfer supplies the evaluation and authorization
evidence. The actual target transfer supplies every allocation. -/
theorem GlueReplay.reflectTransfer
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site p q template src dst mode}
    (replay : GlueReplay source ssa fn graph witness site p q template src dst mode)
    (frame : p.frame = fn)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (formed : ssa.WF (language := sliceLanguage slice))
    (reachedNext : ∀ next, source.Transfer src p next false →
      (Memory.Execution (language := sliceLanguage slice)).finite source next)
    (progress : source.Transfer src p template mode) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ arrived loaded count, view.StepOutcome q arrived false ∧
      Nonempty (OperandSchedule view arrived loaded count) ∧
      ((∃ next, source.Transfer src p next false ∧ EdgeArrival source ssa fn witness p q next loaded) ∨
       ((∃ done mode, view.StepOutcome loaded done mode) ∧
        ∀ done actualMode, view.StepOutcome loaded done actualMode →
          ∃ next, source.Transfer src p next actualMode ∧
            (actualMode = false → EdgeArrival source ssa fn witness p q next done))) := by
  dsimp only
  obtain ⟨arrived, loaded, targetRead, sourceRead, glue, header, head, srcGraph, outgoing, loads, args, _,
    updated, dests, values, headSlots, runtime, entered, _, schedule, glueFound, headFound, glueBody, glueEnding, loadFrame,
    loadBlock, loadPC, evaluated, decoded, consumed, vacant, afterDeclared, params, sourceWrites, onward, headTypes, entry,
    sourceFound, sourceHeader, needed, headDistinct, loadedCallers, mapped⟩ := replay
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let graphBase' := graphBase (language := sliceLanguage slice) locals graph
  have baseEq : base = graphBase' := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have headerMem : header ∈ srcGraph.blocks.toList :=
    Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some sourceHeader)
  have checked := declaredParameters handoff sourceFound headerMem
  obtain ⟨⟨srcLocals, _⟩, srcLookup, eq⟩ := Option.map_eq_some_iff.mp sourceFound
  cases eq
  have unique := handoff.promotion.2.1 _ (AList.lookup_mem srcLookup) _ headerMem
  have readFrame := (Memory.readOperands_frame evaluated).frame.trans frame
  obtain ⟨physical, physicalReads, paramValues⟩ := ParamsRename.projectReads params handoff checked decoded
  have aligned := consumed.relocate src.target targetRead.block 0 targetRead.instruction
  rw [atPoint_self] at aligned
  have found : source.blockAt {p with block := src.target} = some header := by
    unfold Memory.blockAt
    rw [frame]
    change (source.graphAt fn).bind (fun graph => graph.blocks.find? (·.id == src.target)) = some header
    rw [sourceFound]
    exact sourceHeader
  obtain ⟨_, _, originalHeader, _, originalFound, typed, _⟩ := progress
  cases Option.some.inj (found.symm.trans originalFound)
  have depart {next exit : MemoryRegisters (sliceLanguage slice) profile}
      (sourceTransfer : source.Transfer src p next false)
      (sourceBatch : source.WriteParams header.params runtime (atPoint sourceRead src.target 0) next false)
      (exitFrame : exit.frame = fn) (exitBlock : exit.block = dst.target)
      (exitPC : exit.instruction = glue.body.length) (exitCallers : exit.callers = q.callers)
      (related : InstructionPoint source view.metaView base updated next exit)
      (exitCoverage : LinearRegisterCoverage view.metaView graphBase' exit) :
      EdgeArrival source ssa fn witness p q next exit := by
    have sourcePos := writeParamsPoint sourceBatch
    have sourceFrame := sourcePos.2.2.1.trans readFrame
    have reached := reachedNext next sourceTransfer
    have available : ∀ slot ∈ headSlots, ∃ val, source.loadValue (language := sliceLanguage slice)
        next (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some val := by
      intro slot member
      have bound := incomingSlot_bound unique (needed ▸ member)
      have atZero : next.instruction = 0 := sourcePos.2.1
      exact Memory.definitelyBound_reached handoff.promotion reached (sourceFrame.symm ▸ sourceFound)
        (sourcePos.1.symm ▸ sourceHeader) (atZero.symm ▸ Nat.zero_le _) (atZero.symm ▸ bound)
    have declared : RhoDeclared source fn updated := ParamsRename.declared params afterDeclared checked
    obtain ⟨headValues, headEval, headLoaded⟩ := SlotsRead.runCopies onward related
      (fun _ _ _ bound => declared.copy handoff bound) available
    have headEval' : view.metaView.readOperands (outgoing.arguments.map (BIR.operand graphBase')) exit =
        some (headValues, exit) := baseEq ▸ headEval
    have exitCoverage : LinearRegisterCoverage view.metaView graphBase' exit := baseEq ▸ exitCoverage
    obtain ⟨targetNext, forwarded, targetBlock, targetPC, targetCallers, targetFinal, targetCoverage⟩ :=
      receiveJumpSlots (q := exit) formed lookup exitFrame (exitBlock.symm ▸ glueFound) exitPC glueEnding
        headFound headTypes headDistinct (slotsRead_copy onward handoff declared)
        related.toInstructionBacking exitCoverage headEval' headLoaded
    have only : ∀ actual mode, view.StepOutcome exit actual mode → mode = false ∧ actual = targetNext :=
      fun _ _ tick => registerControl_unique (q := exit) (exitFrame.symm ▸ lookup)
        (exitBlock.symm ▸ glueFound) exitPC (.inl ⟨outgoing, glueEnding⟩) forwarded tick
    have sourceFetch : source.blockAt next = some header := by
      unfold Memory.blockAt
      rw [sourceFrame, sourcePos.1, sourceFound]
      exact sourceHeader
    have frameEq := sourcePos.2.2.1.trans (Memory.readOperands_frame evaluated).frame
    have savedStack := sourcePos.2.2.2.1.trans (Memory.readOperands_frame evaluated).callers
    have targetDeclared := SlotsRead.declared onward declared head.params headTypes
    have retainedPoint : InstructionPoint source view.metaView base (witness.entryRho src.target)
        next targetNext := baseEq.symm ▸ entry.symm ▸ targetFinal
    have retainedCoverage : LinearRegisterCoverage view.metaView base targetNext := baseEq.symm ▸ targetCoverage
    exact ⟨targetNext, forwarded, only, sourcePos.1.symm ▸ retainedPoint, retainedCoverage,
      ⟨frameEq, ⟨header, sourceFetch⟩, sourcePos.2.1,
        sourcePos.1.symm ▸ (mapped.trans (congrArg some targetBlock.symm)), targetPC, savedStack,
        targetCallers.trans exitCallers, sourcePos.1.symm ▸ entry.symm ▸ targetDeclared,
        retainedEdgeBindings (sourceFrame.symm ▸ sourceFound) sourceFetch sourcePos.2.1 sourcePos.1
          entry headTypes needed unique⟩⟩

  refine ⟨arrived, loaded, loads.length, entered, schedule, ?_⟩
  cases dests with
  | nil =>
    apply Or.inl
    have modeNormal : mode = false := by
      cases mode with
      | false => rfl
      | true =>
        have failure := ParamsRename.writeExhausted params unique (readFrame.symm ▸ checked)
          aligned paramValues sourceWrites
        exact (failure.2.2 trivial).elim
    subst mode
    have sourceTransfer : source.Transfer src p template false :=
      ⟨runtime, sourceRead, header, evaluated, found, typed, sourceWrites⟩
    have noArgs := List.map_eq_nil_iff.mp (ParamsRename.transferTypes params)
    subst values
    have evalNil : some ([], loaded) = some (physical, targetRead) := physicalReads
    cases Option.some.inj evalNil
    obtain ⟨done, writes, related⟩ := ParamsRename.writeNormal params unique aligned paramValues sourceWrites
    cases normalParameterNil writes
    have body : glue.body = List.append loads [] := glueBody
    have atEnd : loaded.instruction = glue.body.length := loadPC.trans
      (congrArg List.length (body.trans (List.append_nil loads))).symm
    have covered : LinearRegisterCoverage view.metaView graphBase' loaded := baseEq ▸ vacant
    exact ⟨template, sourceTransfer, depart sourceTransfer sourceWrites loadFrame loadBlock atEnd loadedCallers
      related covered⟩
  | cons dest rest =>
    apply Or.inr
    let scope : SSAOp (EarlyLowering slice) := .synthetic site (.transfer (dest :: rest) values)
    have body : glue.body = [] ++ (loads ++ [scope]) ++ [] := by
      have h : glue.body = List.append loads [scope] := glueBody
      exact (List.append_nil (loads ++ [scope])).symm ▸ h
    have glueId : glue.id = dst.target := eq_of_beq (Array.find?_some
      (p := fun block : EarlySSABlock slice => block.id == dst.target) glueFound)
    have fetched : StoredLoadPrefix ssa fn glue.id loads.length loads scope :=
      (Nat.zero_add loads.length) ▸
        StoredLoadPrefix.ofBody (prelude := []) (tail := []) lookup (glueId.symm ▸ glueFound) body
    have transferTick {saved : MemoryRegisters (sliceLanguage slice) profile} {mode : Bool}
        (outcome : view.metaView.ParamOutcome
          ((dest :: rest).map fun (d : Sigma (Place EarlyTy)) =>
            (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace EarlyTy))) physical targetRead saved mode) :
        view.StepOutcome loaded saved.advance mode :=
      (fetched.atOperation loadFrame (loadBlock.trans glueId.symm) loadPC).mpr
        ⟨physical, targetRead, saved, physicalReads, List.map_map.trans (ParamsRename.transferTypes params),
          outcome, rfl⟩
    refine ⟨?_, ?_⟩
    · cases mode with
      | false =>
        obtain ⟨saved, writes, _⟩ := ParamsRename.writeNormal params unique aligned paramValues sourceWrites
        exact ⟨saved.advance, false, transferTick writes⟩
      | true =>
        have fails := ParamsRename.writeExhausted params unique (readFrame.symm ▸ checked)
          aligned paramValues sourceWrites
        exact ⟨targetRead.advance, true, transferTick fails⟩
    intro done actualMode tick
    obtain ⟨next, outcome, committed⟩ := fetched.reflectParameterTransfer
      loadFrame (loadBlock.trans glueId.symm) (by simpa using loadPC)
      params unique (readFrame.symm ▸ checked) handoff.layoutsWF aligned paramValues physicalReads sourceWrites tick
    have sourceTransfer : source.Transfer src p next actualMode :=
      ⟨runtime, sourceRead, header, evaluated, found, typed, outcome⟩
    refine ⟨next, sourceTransfer, ?_⟩
    intro normal
    subst actualMode
    obtain ⟨_, _, saved, evaluated', _, actualWrite, rfl⟩ :=
      (fetched.atOperation loadFrame (loadBlock.trans glueId.symm) loadPC).mp tick
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (physicalReads.symm.trans evaluated'))
    have related := committed rfl
    have targetPos := writeParamsPoint actualWrite
    have readPos := Memory.readOperands_frame physicalReads
    have exitFrame : saved.advance.frame = fn := targetPos.2.2.1.trans (readPos.frame.trans loadFrame)
    have exitBlock : saved.advance.block = dst.target := targetPos.1.trans (readPos.block.trans loadBlock)
    have exitPC : saved.advance.instruction = glue.body.length := by
      rw [show glue.body = List.append loads [scope] from glueBody]
      exact (congrArg (· + 1) (targetPos.2.1.trans (readPos.instruction.trans loadPC))).trans
        (List.length_append (as := loads) (bs := [scope])).symm
    have exitCallers := targetPos.2.2.2.1.trans (readPos.callers.trans loadedCallers)
    have exitCoverage : LinearRegisterCoverage view.metaView base saved := by
      apply vacant.afterWrites actualWrite
      intro row member
      apply Or.inl
      have cls := writtenParamClass actualWrite rfl row member
      obtain ⟨d, _, rfl⟩ := List.mem_map.mp member
      rw [readPos.frame, loadFrame] at cls
      change d.2.root.id < base
      exact baseEq.symm ▸ materialized_lt_graphBase (language := sliceLanguage slice) lookup cls
    have exitCovered : LinearRegisterCoverage view.metaView graphBase' saved.advance := baseEq ▸ exitCoverage
    exact depart sourceTransfer outcome exitFrame exitBlock exitPC exitCallers related exitCovered

private theorem GlueReplay.normal
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site p q next src dst}
    (replay : GlueReplay source ssa fn graph witness site p q next src dst false)
    (sourceFrame : p.frame = fn)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reachedNext : (Memory.Execution (language := sliceLanguage slice)).finite source next) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
      InstructionPoint source view.metaView base (witness.entryRho src.target) next targetNext ∧
      LinearRegisterCoverage view.metaView base targetNext ∧
      EdgeDestination source fn witness p q next targetNext := by
  dsimp only
  obtain ⟨arrived, loaded, targetRead, sourceRead, glue, header, head, srcGraph, outgoing, loads,
    args, afterReads, updated, dests, values, headSlots, runtime, entered, loadSteps, schedule, glueFound, headFound,
    glueBody, glueEnding, loadFrame, loadBlock, loadPC, evaluated, replay, consumed, vacant, afterDeclared, params,
    sourceWrites, onward, headTypes, entry, sourceFound, sourceHeader, needed, headDistinct, loadedCallers, mapped⟩ := replay
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let graphBase' := graphBase (language := sliceLanguage slice) locals graph
  have baseEq : base = graphBase' := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have headerMem : header ∈ srcGraph.blocks.toList := by
    exact Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some sourceHeader)
  obtain ⟨⟨srcLocals, _⟩, srcLookup, srcEq⟩ := Option.map_eq_some_iff.mp sourceFound
  cases srcEq
  have unique := handoff.promotion.2.1 _ (AList.lookup_mem srcLookup) _ headerMem
  have checked := declaredParameters handoff sourceFound headerMem
  obtain ⟨physical, physicalReads, paramValues⟩ := ParamsRename.projectReads params handoff checked replay
  have aligned := consumed.relocate src.target targetRead.block 0 targetRead.instruction
  rw [atPoint_self] at aligned
  have sourceBatch : source.WriteParams (language := sliceLanguage slice) header.params runtime
      (atPoint sourceRead src.target 0) next false := sourceWrites
  obtain ⟨done, targetWrites, final⟩ := ParamsRename.writeNormal params unique aligned paramValues sourceBatch
  have writePos := writeParamsPoint targetWrites
  have readPos := Memory.readOperands_frame (language := sliceLanguage slice) physicalReads
  have doneFrame := writePos.2.2.1.trans (readPos.frame.trans loadFrame)
  have doneBlock := writePos.1.trans (readPos.block.trans loadBlock)
  have donePC := writePos.2.1.trans (readPos.instruction.trans loadPC)
  have doneCoverage : LinearRegisterCoverage view.metaView base done := by
    apply vacant.afterWrites targetWrites
    intro row member
    apply Or.inl
    have cls := writtenParamClass targetWrites rfl row member
    obtain ⟨d, _, rfl⟩ := List.mem_map.mp member
    rw [readPos.frame, loadFrame] at cls
    change d.2.root.id < base
    exact baseEq.symm ▸ materialized_lt_graphBase (language := sliceLanguage slice) lookup cls
  have doneCallers := writePos.2.2.2.1.trans (readPos.callers.trans loadedCallers)
  have finishGlue : ∃ exit, Steps (fun a b => view.StepOutcome a b false) loaded exit ∧
      exit.frame = fn ∧ exit.block = dst.target ∧ exit.instruction = glue.body.length ∧ exit.callers = q.callers ∧
      InstructionPoint source view.metaView base updated next exit ∧
      LinearRegisterCoverage view.metaView base exit := by
    cases dests with
    | nil =>
      have noArgs := List.map_eq_nil_iff.mp (ParamsRename.transferTypes params)
      subst values
      have evalNil : some ([], loaded) = some (physical, targetRead) := physicalReads
      cases Option.some.inj evalNil
      cases targetWrites
      have emptyTransfer : glue.body = List.append loads [] := glueBody
      have last : loaded.instruction = glue.body.length :=
        loadPC.trans (congrArg List.length (emptyTransfer.trans (List.append_nil loads))).symm
      exact ⟨loaded, .nil _, loadFrame, loadBlock, last, loadedCallers, final, doneCoverage⟩
    | cons dest rest =>
      let transferOp : SSAOp (EarlyLowering slice) := .synthetic site (.transfer (dest :: rest) values)
      have body : glue.body = List.append loads [transferOp] := glueBody
      have found : glue.body[loaded.instruction]? = some transferOp := by
        rw [loadPC, body]
        exact (List.getElem?_append_right (l₁ := loads) (l₂ := [transferOp]) (Nat.le_refl _)).trans
          (congrArg (fun index => [transferOp][index]?) (Nat.sub_self _))
      obtain ⟨atBody, atBlock⟩ := registerBlock (ssa := ssa) (language := sliceLanguage slice)
        (loadFrame.symm ▸ lookup) (loadBlock.symm ▸ glueFound)
      have fetch : (glue.body.map (decodeRegOp (language := sliceLanguage slice) graphBase'))[loaded.instruction]? =
          some (decodeRegOp graphBase' transferOp) :=
        (List.getElem?_map).trans (congrArg (Option.map _) found)
      have opTick : view.opStep loaded done.advance
          (decodeRegOp (language := sliceLanguage slice) graphBase' transferOp) false := by
        change view.opStep loaded done.advance (decodeRegOp (language := sliceLanguage slice) graphBase' transferOp) false
        rw [← baseEq]
        refine ⟨physical, targetRead, done, physicalReads, ?_, targetWrites, rfl⟩
        exact List.map_map.trans (ParamsRename.transferTypes params)
      have tick := fetchedViewOp atBody atBlock fetch opTick
      have last : done.advance.instruction = glue.body.length := by
        rw [body]
        exact (congrArg (· + 1) donePC).trans (List.length_append (as := loads) (bs := [transferOp])).symm
      exact ⟨done.advance, .cons tick (.nil _), doneFrame, doneBlock, last, doneCallers, final.advanceTarget, doneCoverage⟩
  obtain ⟨exit, finish, exitFrame, exitBlock, exitPC, exitCallers, related, exitCoverage⟩ := finishGlue
  have sourcePos := writeParamsPoint sourceBatch
  have sourceFrame := sourcePos.2.2.1.trans ((Memory.readOperands_frame evaluated).frame.trans sourceFrame)
  have available : ∀ slot ∈ headSlots, ∃ val, source.loadValue (language := sliceLanguage slice)
      next (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩ = some val := by
    intro slot member
    have bound := incomingSlot_bound unique (needed ▸ member)
    have atZero : next.instruction = 0 := sourcePos.2.1
    exact Memory.definitelyBound_reached handoff.promotion reachedNext (sourceFrame.symm ▸ sourceFound)
      (sourcePos.1.symm ▸ sourceHeader) (atZero.symm ▸ Nat.zero_le _) (atZero.symm ▸ bound)
  have finalDeclarations : RhoDeclared source fn updated :=
    ParamsRename.declared params afterDeclared checked
  obtain ⟨headValues, headEval, headLoaded⟩ := SlotsRead.runCopies onward related
    (fun _ _ _ bound => finalDeclarations.copy handoff bound) available
  have targetPoint : InstructionBacking source view.metaView next exit := related.toInstructionBacking
  have exitCover : LinearRegisterCoverage view.metaView graphBase' exit := baseEq ▸ exitCoverage
  have headEval' := (baseEq ▸ headEval :
    view.metaView.readOperands (outgoing.arguments.map (BIR.operand graphBase')) exit = some (headValues, exit))
  obtain ⟨targetNext, forwarded, targetBlock, targetPC, targetCallers, targetFinal, targetCoverage⟩ :=
    receiveJumpSlots formed lookup exitFrame (exitBlock.symm ▸ glueFound) exitPC glueEnding
      headFound headTypes headDistinct (slotsRead_copy onward handoff finalDeclarations)
      targetPoint exitCover headEval' headLoaded
  refine ⟨targetNext, .cons entered (loadSteps.append (finish.append (.cons forwarded (.nil _)))), ?_, ?_, ?_⟩
  · change InstructionPoint source view.metaView base (witness.entryRho src.target) next targetNext
    exact baseEq.symm ▸ entry.symm ▸ targetFinal
  · change LinearRegisterCoverage view.metaView base targetNext
    exact baseEq.symm ▸ targetCoverage

  · have sourceFetch : source.blockAt next = some header := by
      unfold Memory.blockAt
      rw [sourceFrame, sourcePos.1, sourceFound]
      exact sourceHeader
    have frameEq := sourcePos.2.2.1.trans (Memory.readOperands_frame evaluated).frame
    have saved := sourcePos.2.2.2.1.trans (Memory.readOperands_frame evaluated).callers
    have declared := SlotsRead.declared onward finalDeclarations head.params headTypes
    exact ⟨frameEq, ⟨header, sourceFetch⟩, sourcePos.2.1,
      sourcePos.1.symm ▸ (mapped.trans (congrArg some targetBlock.symm)), targetPC, saved,
      targetCallers.trans exitCallers, sourcePos.1.symm ▸ entry.symm ▸ declared,
      retainedEdgeBindings (sourceFrame.symm ▸ sourceFound) sourceFetch sourcePos.2.1 sourcePos.1
        entry headTypes needed unique⟩

private theorem GlueReplay.exhausted
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site p q next src dst}
    (replay : GlueReplay source ssa fn graph witness site p q next src dst true)
    (sourceFrame : p.frame = fn)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph)) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ loaded failed, Steps (fun a b => view.StepOutcome a b false) q loaded ∧
      view.StepOutcome loaded failed true := by
  dsimp only
  obtain ⟨arrived, loaded, targetRead, sourceRead, glue, header, _, srcGraph, _, loads, args, afterReads,
    updated, dests, values, _, runtime, entered, loadSteps, schedule, glueFound, _, glueBody, _, loadFrame, loadBlock,
    loadPC, evaluated, replay, consumed, _, _, params, sourceWrites, _, _, _, sourceFound, sourceHeader, _, _, _, _⟩ := replay
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let graphBase' := graphBase (language := sliceLanguage slice) locals graph
  have baseEq : base = graphBase' := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have headerMem : header ∈ srcGraph.blocks.toList :=
    Array.mem_toList_iff.mpr (Array.mem_of_find?_eq_some sourceHeader)
  have checked := declaredParameters handoff sourceFound headerMem
  obtain ⟨⟨srcLocals, _⟩, srcLookup, eq⟩ := Option.map_eq_some_iff.mp sourceFound
  cases eq
  have unique := handoff.promotion.2.1 _ (AList.lookup_mem srcLookup) _ headerMem
  have aligned := consumed.relocate src.target targetRead.block 0 targetRead.instruction
  rw [atPoint_self] at aligned
  have srcFrame := (Memory.readOperands_frame evaluated).frame.trans sourceFrame
  obtain ⟨physical, evaluatedPhysical, valuesPhysical⟩ := ParamsRename.projectReads params handoff checked replay
  have refusal := ParamsRename.writeExhausted params unique (srcFrame.symm ▸ checked)
    aligned valuesPhysical sourceWrites
  cases dests with
  | nil => exact (refusal.2.2 trivial).elim
  | cons dest rest =>
    let transferOp : SSAOp (EarlyLowering slice) := .synthetic site (.transfer (dest :: rest) values)
    have body : glue.body = List.append loads [transferOp] := glueBody
    have found : glue.body[loaded.instruction]? = some transferOp := by
      rw [loadPC, body]
      exact (List.getElem?_append_right (l₁ := loads) (l₂ := [transferOp]) (Nat.le_refl _)).trans
        (congrArg (fun index => [transferOp][index]?) (Nat.sub_self _))
    obtain ⟨atBody, atBlock⟩ := registerBlock (ssa := ssa) (language := sliceLanguage slice)
      (loadFrame.symm ▸ lookup) (loadBlock.symm ▸ glueFound)
    have fetch : (glue.body.map (decodeRegOp (language := sliceLanguage slice) graphBase'))[loaded.instruction]? =
        some (decodeRegOp graphBase' transferOp) :=
      List.getElem?_map.trans (congrArg (Option.map _) found)
    have opTick : view.opStep loaded targetRead.advance
        (decodeRegOp (language := sliceLanguage slice) graphBase' transferOp) true := by
      rw [← baseEq]
      exact ⟨physical, targetRead, targetRead, evaluatedPhysical,
        List.map_map.trans (ParamsRename.transferTypes params), refusal, rfl⟩
    exact ⟨loaded, targetRead.advance, .cons entered loadSteps, fetchedViewOp atBody atBlock fetch opTick⟩

/-- A committed Memory jump is simulated through the checked glue block and
the retained successor, with the successor's environment and linear vacancy. -/
theorem EdgeRenames.jumpNormalPositioned
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q next src dst}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : q.frame = fn)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceJump : sourceBlock.ending = .jump src)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) q)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next)
    (committed : next.resourceExhausted = false) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
      InstructionPoint source view.metaView base (witness.entryRho src.target) next targetNext ∧
      LinearRegisterCoverage view.metaView base targetNext ∧
      EdgeDestination source fn witness p q next targetNext ∧ next.block = src.target := by
  dsimp only
  have raw := Memory.execution_step_iff.mp step
  unfold Memory.Step at raw
  split at raw
  · contradiction
  rw [committed] at raw
  have transfer : source.Transfer (language := sliceLanguage slice) src p next false := by
    have noOp : sourceBlock.body[p.instruction]? = none := by
      rw [sourcePC]
      exact List.getElem?_eq_none (Nat.le_refl _)
    have control := Memory.StepOutcome.terminatorAt (language := sliceLanguage slice) raw sourceFetch noOp
    rw [sourceJump] at control
    exact control
  obtain ⟨targetNext, path, related, vacant, destination⟩ := (EdgeRenames.runJumpGlueOperands edge handoff formed lookup reached frame sourceFetch sourcePC sourceJump
    targetFetch targetPC targetJump declared point coverage transfer).normal
      (point.frame.trans frame) handoff formed lookup (Concrete.Memory.finite_next reached step)
  obtain ⟨_, _, _, _, _, _, wrote⟩ := transfer
  exact ⟨targetNext, path, related, vacant, destination, (paramOutcomePoint wrote).1⟩

theorem EdgeRenames.jumpNormal
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q next src dst}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : q.frame = fn)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceJump : sourceBlock.ending = .jump src)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) q)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next)
    (committed : next.resourceExhausted = false) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
      InstructionPoint source view.metaView base (witness.entryRho src.target) next targetNext ∧
      LinearRegisterCoverage view.metaView base targetNext := by
  obtain ⟨targetNext, ticks, related, vacant, _, _⟩ :=
    EdgeRenames.jumpNormalPositioned edge handoff formed lookup reached frame sourceFetch sourcePC
      sourceJump targetFetch targetPC targetJump declared point coverage step committed
  exact ⟨targetNext, ticks, related, vacant⟩

/-- A failed Memory jump reaches the corresponding physical reservation
failure after consuming the checked glue operands. -/
theorem EdgeRenames.jumpExhausted
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q next src dst}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : q.frame = fn)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceJump : sourceBlock.ending = .jump src)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) q)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next)
    (exhausted : next.resourceExhausted = true) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ loaded failed, Steps (fun a b => view.StepOutcome a b false) q loaded ∧
      view.StepOutcome loaded failed true := by
  dsimp only
  have raw := Memory.execution_step_iff.mp step
  unfold Memory.Step at raw
  split at raw
  · contradiction
  obtain ⟨_, failed, tick⟩ := raw
  have transfer : source.Transfer (language := sliceLanguage slice) src p failed true := by
    have noOp : sourceBlock.body[p.instruction]? = none := by
      rw [sourcePC]
      exact List.getElem?_eq_none (Nat.le_refl _)
    have control := Memory.StepOutcome.terminatorAt (language := sliceLanguage slice) tick sourceFetch noOp
    rw [sourceJump] at control
    exact control
  exact (EdgeRenames.runJumpGlueOperands edge handoff formed lookup reached frame sourceFetch sourcePC sourceJump
    targetFetch targetPC targetJump declared point coverage transfer).exhausted (point.frame.trans frame) handoff lookup

/-- Match a hosted jump through its complete checked target interval.
The retained head has its checked environment, and a failed reservation
reproduces the source's hosted resource observation. -/
theorem EdgeRenames.jumpHosted
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness site argSite before p q next src dst}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (edge : EdgeRenames source fn graph witness site argSite before src dst)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (frame : q.frame = fn)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceJump : sourceBlock.ending = .jump src)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetPC : q.instruction = parent.body.length)
    (targetJump : parent.ending = .jump dst)
    (declared : RhoDeclared (language := sliceLanguage slice) source fn before)
    (point : InstructionPoint (language := sliceLanguage slice) source ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q)
    (coverage : LinearRegisterCoverage (language := sliceLanguage slice) ssa.regView.metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa fn) q)
    (running : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let semantics := SSA.Execution (language := sliceLanguage slice)
    ∃ targetNext, Steps (semantics.step ssa) q targetNext ∧
      targetNext.resourceExhausted = next.resourceExhausted ∧
      (next.resourceExhausted = false →
        InstructionPoint source target base (witness.entryRho src.target) next targetNext ∧
        LinearRegisterCoverage target base targetNext) ∧
      (next.resourceExhausted = true →
        (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
        semantics.result ssa targetNext .resourceExhausted) := by
  dsimp only
  cases mode : next.resourceExhausted with
  | false =>
    obtain ⟨targetNext, raw, related, vacant⟩ := EdgeRenames.jumpNormal edge handoff formed lookup reached frame
      sourceFetch sourcePC sourceJump targetFetch targetPC targetJump declared point coverage step mode
    obtain ⟨hosted, ready⟩ := normalOutcomes_hosted running raw
    exact ⟨targetNext, hosted, ready, fun _ => ⟨related, vacant⟩,
      fun impossible => Bool.noConfusion impossible⟩
  | true =>
    obtain ⟨checkpoint, failed, prefixSteps, refusal⟩ := EdgeRenames.jumpExhausted edge handoff formed lookup
      reached frame sourceFetch sourcePC sourceJump targetFetch targetPC targetJump declared point coverage step mode
    obtain ⟨hosted, observation⟩ := exhaustedInterval_hosted running prefixSteps refusal
    exact ⟨{checkpoint with resourceExhausted := true}, hosted, rfl,
      fun impossible => Bool.noConfusion impossible,
      fun _ => ⟨source.exhausted_result mode, observation⟩⟩

/-- Execute the checked test before entering the selected edge's glue. The
same glue replay serves committed parameter writes and reservation failures. -/
theorem TermRenames.branchReplay
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness before suffix p q next read test yes no yes' no' mode}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      sourceBlock.ending parent.ending)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceBranch : sourceBlock.ending = .branch read yes no)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetBranch : parent.ending = .branch test yes' no')
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (declared : RhoDeclared source fn before)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)

    (control : source.ControlStep p next (.branch read yes no) mode) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final ps, ∃ flag : Bool, ∃ site, ∃ value,
      Steps (fun a b => view.StepOutcome a b false) q final ∧
      Nonempty (OperandSchedule view q final suffix.length) ∧
      final.frame = fn ∧ final.block = q.block ∧ final.instruction = parent.body.length ∧
      source.readValue p read = some (value, ps) ∧ (sliceLanguage slice).operands.test value = some flag ∧
      ps.frame = fn ∧ ps.frame = p.frame ∧ ps.callers = p.callers ∧ final.callers = q.callers ∧
      source.Transfer (if flag then yes else no) ps next mode ∧
      GlueReplay source ssa fn graph witness site ps final next
        (if flag then yes else no) (if flag then yes' else no') mode := by
  dsimp only
  rw [sourceBranch, targetBranch] at rename
  obtain ⟨after, fresh, checked, testRename, left, right⟩ := rename
  have afterDeclared : RhoDeclared source fn after :=
    fun root ty operand bound => declared root ty operand (testRename.lookupBefore bound)
  have pFrame := point.frame.trans frame
  let view := ssa.regView (language := sliceLanguage slice)
  let graphBase' := graphBase (language := sliceLanguage slice) locals graph
  have baseEq : SSA.baseOf (language := sliceLanguage slice) ssa fn = graphBase (language := sliceLanguage slice) locals graph :=
    SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  obtain ⟨value, ps, flag, evaluated, choice, transfer, captures⟩ :=
    EdgeRenames.branchCaptureLoads left right handoff reached pFrame sourceFetch sourcePC
      sourceBranch afterDeclared (sourceBranch.symm ▸ control)
  obtain ⟨final, tested, ticks, finalFrame, finalBlock, finalPC, targetRead, related, vacant, _, finalCallers, run⟩ :=
    interval.readTermOperand formed handoff testRename checked declared fresh frame rfl pc point coverage evaluated
  have readFrame := (Memory.readValue_frame targetRead).frame.trans finalFrame
  have sourceFrame := (Memory.readValue_frame evaluated).frame.trans pFrame
  have receive : (∀ arg ∈ (if flag then yes' else no').arguments,
      (sliceLanguage slice).operands.isCopy arg.1 = true) →
      ∀ vals, view.metaView.readOperands
      ((if flag then yes' else no').arguments.map (BIR.operand graphBase')) tested = some (vals, tested) →
      ∃ arrived, view.StepOutcome final arrived false ∧
        view.metaView.Transfer (lowerEdge graphBase' (if flag then yes' else no')) tested arrived false ∧
        InstructionBacking source view.metaView ps arrived ∧
        LinearRegisterCoverage view.metaView graphBase' arrived := by
    intro copies vals reads
    obtain ⟨arrived, entered, moved, backing, coverage⟩ := registerBranch_of_reads formed lookup finalFrame
      (finalBlock.symm ▸ targetFetch) finalPC targetBranch (baseEq ▸ targetRead) choice reads
      related.toInstructionBacking (baseEq ▸ vacant)
    exact ⟨arrived, entered, moved, backing, coverage copies⟩
  have schedule : Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q final suffix.length) :=
    run.schedule interval formed point.toInstructionBacking
  refine ⟨final, ps, flag, ?_⟩
  cases flag
  · exact ⟨_, value, ticks, schedule, finalFrame, finalBlock, finalPC, evaluated, choice,
      sourceFrame, (Memory.readValue_frame evaluated).frame,
      (Memory.readValue_frame evaluated).callers, finalCallers, transfer,
      EdgeRenames.runGlueOperands right handoff formed lookup readFrame (Memory.readValue_frame targetRead).callers
        captures receive afterDeclared related transfer⟩
  · exact ⟨_, value, ticks, schedule, finalFrame, finalBlock, finalPC, evaluated, choice,
      sourceFrame, (Memory.readValue_frame evaluated).frame,
      (Memory.readValue_frame evaluated).callers, finalCallers, transfer,
      EdgeRenames.runGlueOperands left handoff formed lookup readFrame (Memory.readValue_frame targetRead).callers
        captures receive afterDeclared related transfer⟩

theorem TermRenames.branchHostedPositioned
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness before suffix p q next read test yes no yes' no'}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      sourceBlock.ending parent.ending)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceBranch : sourceBlock.ending = .branch read yes no)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetBranch : parent.ending = .branch test yes' no')
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (declared : RhoDeclared source fn before)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (running : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let semantics := SSA.Execution (language := sliceLanguage slice)
    ∃ targetNext, Steps (semantics.step ssa) q targetNext ∧
      targetNext.resourceExhausted = next.resourceExhausted ∧
      (next.resourceExhausted = false →
        InstructionPoint source target base (witness.entryRho next.block) next targetNext ∧
        LinearRegisterCoverage target base targetNext ∧ EdgeDestination source fn witness p q next targetNext) ∧
      (next.resourceExhausted = true →
        (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
        semantics.result ssa targetNext .resourceExhausted) := by
  dsimp only
  have noOp : sourceBlock.body[p.instruction]? = none := by
    rw [sourcePC]
    exact List.getElem?_eq_none (Nat.le_refl _)
  let view := ssa.regView (language := sliceLanguage slice)
  have replay {done mode} (raw : source.StepOutcome p done mode) :
      ∃ final ps, ∃ flag : Bool, ∃ site, Steps (fun a b => view.StepOutcome a b false) q final ∧
        ps.frame = fn ∧ ps.frame = p.frame ∧ ps.callers = p.callers ∧ final.callers = q.callers ∧
        (mode = false → done.block = (if flag then yes else no).target) ∧
        GlueReplay source ssa fn graph witness site ps final done
          (if flag then yes else no) (if flag then yes' else no') mode := by
    have control := Memory.StepOutcome.terminatorAt (language := sliceLanguage slice) raw sourceFetch noOp
    rw [sourceBranch] at control
    obtain ⟨final, ps, flag, site, _, ticks, _, _, _, _, _, _, psFrame, srcFrame, srcCallers,
      targetCallers, transferred, glue⟩ :=
      TermRenames.branchReplay rename handoff formed lookup reached sourceFetch sourcePC sourceBranch
        targetFetch targetBranch interval pc frame declared point coverage control
    refine ⟨final, ps, flag, site, ticks, psFrame, srcFrame, srcCallers, targetCallers, ?_, glue⟩
    intro normal
    subst mode
    obtain ⟨_, _, _, _, _, _, writes⟩ := transferred
    exact (writeParamsPoint writes).1
  have raw := Memory.execution_step_iff.mp step
  unfold Memory.Step at raw
  split at raw
  · contradiction
  cases mode : next.resourceExhausted with
  | false =>
    rw [mode] at raw
    obtain ⟨final, ps, flag, site, ticks, psFrame, srcFrame, srcCallers, targetCallers, position, glue⟩ := replay raw
    obtain ⟨targetNext, more, related, vacant, destination⟩ :=
      GlueReplay.normal glue psFrame handoff formed lookup (Concrete.Memory.finite_next reached step)
    obtain ⟨hosted, ready⟩ := normalOutcomes_hosted running (ticks.append more)
    refine ⟨targetNext, hosted, ready, fun _ => ⟨(position rfl).symm ▸ related, vacant, ?_⟩,
      fun impossible => Bool.noConfusion impossible⟩
    exact ⟨destination.sourceFrame.trans srcFrame, destination.sourceHead, destination.sourcePC,
      destination.image, destination.targetPC, destination.sourceCallers.trans srcCallers,
      destination.targetCallers.trans targetCallers, destination.declared, destination.bindings⟩
  | true =>
    rw [mode] at raw
    obtain ⟨_, failed, outcome⟩ := raw
    obtain ⟨final, ps, flag, site, ticks, psFrame, _, _, _, _, glue⟩ := replay outcome
    obtain ⟨checkpoint, _, more, refusal⟩ := GlueReplay.exhausted glue psFrame handoff lookup
    obtain ⟨hosted, observation⟩ := exhaustedInterval_hosted running (ticks.append more) refusal
    exact ⟨{checkpoint with resourceExhausted := true}, hosted, rfl,
      fun impossible => Bool.noConfusion impossible,
      fun _ => ⟨source.exhausted_result mode, observation⟩⟩

theorem TermRenames.branchHosted
    {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    {fn locals graph witness before suffix p q next read test yes no yes' no'}
    {sourceBlock : EarlyMemBlock slice} {parent : EarlySSABlock slice}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      sourceBlock.ending parent.ending)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (formed : ssa.WF (language := sliceLanguage slice))
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (sourceFetch : source.blockAt (language := sliceLanguage slice) p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceBranch : sourceBlock.ending = .branch read yes no)
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (targetBranch : parent.ending = .branch test yes' no')
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (declared : RhoDeclared source fn before)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (running : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    let semantics := SSA.Execution (language := sliceLanguage slice)
    ∃ targetNext, Steps (semantics.step ssa) q targetNext ∧
      targetNext.resourceExhausted = next.resourceExhausted ∧
      (next.resourceExhausted = false →
        InstructionPoint source target base (witness.entryRho next.block) next targetNext ∧
        LinearRegisterCoverage target base targetNext) ∧
      (next.resourceExhausted = true →
        (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
        semantics.result ssa targetNext .resourceExhausted) := by
  obtain ⟨targetNext, ticks, flags, normal, exhausted⟩ :=
    TermRenames.branchHostedPositioned rename handoff formed lookup reached sourceFetch sourcePC sourceBranch
      targetFetch targetBranch interval pc frame declared point coverage running step
  exact ⟨targetNext, ticks, flags, fun running => ⟨(normal running).1, (normal running).2.1⟩, exhausted⟩

end Concrete.Memory.SSARenaming
