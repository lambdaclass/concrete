import Concrete.Memory.SSARenamingSim.BindingCoverage
import Concrete.Memory.SSARenamingSim.Lifetime
import Concrete.Memory.SSARenamingSim.Rank
import Concrete.Memory.SSARenamingSim.Result

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open SSARenamingCheck
open ReferenceSSA

/-- The number of source instructions before the checked terminator. The
only erased source operations advance inside the same block. -/
def sourceSegmentRank {slice : Slice} {profile : Profile}
    (source : ReferenceSSA.EarlyMem slice profile) (p : MemoryRegisters (sliceLanguage slice) profile) : Nat :=
  ((source.blockAt p).map fun block => block.body.length - p.instruction).getD 0

theorem sourceSegmentRank_decreases {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile}
    {p next : MemoryRegisters (sliceLanguage slice) profile} {block inst}
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst)
    (sameBlock : source.blockAt next = some block) (advance : next.instruction = p.instruction + 1) :
    sourceSegmentRank source next < sourceSegmentRank source p := by
  have taken := (List.getElem?_eq_some_iff.mp fetched).1
  unfold sourceSegmentRank
  rw [found, sameBlock, advance]
  change block.body.length - (p.instruction + 1) < block.body.length - p.instruction
  omega

theorem instructionStep_hosted {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile}
    {p next : MemoryRegisters (sliceLanguage slice) profile} {block inst}
    (running : p.resourceExhausted = false) (nextRunning : next.resourceExhausted = false)
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst)
    (step : source.InstructionStep p next false inst.instruction false) :
    (Memory.Execution (language := sliceLanguage slice)).step source p next := by
  apply Memory.execution_step_iff.mpr
  unfold Memory.Step
  rw [running, nextRunning]
  refine ⟨block, found, ?_⟩
  split
  · rename_i op actual
    cases Option.some.inj (actual.symm.trans fetched)
    exact step
  · rename_i actual
    cases actual.symm.trans fetched

/-- Erasing a virtual begin consumes a real source instruction at a strictly
smaller segment rank while leaving the target checkpoint in place. -/
theorem StackedInstructionPoint.skipVirtualBegin {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {rho root block origin}
    (point : StackedInstructionPoint source ssa (continuation := continuation) rho p q)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      next.frame = p.frame ∧ source.blockAt next = some block ∧ next.block = p.block ∧
      next.instruction = p.instruction + 1 ∧ next.resourceExhausted = false ∧
      StackedInstructionPoint source ssa (continuation := continuation) rho next q ∧ sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨next, mode, step⟩ := instructionOutcome_of_safe safe reached running found fetched rfl
  cases mode with
  | true =>
    have unavailable : source.BeginExhausted p root := step
    cases virtual.symm.trans unavailable.materialized
  | false =>
    obtain ⟨opened, began, rfl⟩ := step
    have position := beginsPoint began
    have sourceNext : source.InstructionStep p opened.advance false (.beginLifetime root) false :=
      ⟨opened, began, rfl⟩
    have foundNext : source.blockAt opened.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, position.1, position.2.2.1]
      exact found
    have related := (point.active.afterVirtualBegin virtual began).advanceSource
    exact ⟨opened.advance, instructionStep_hosted running (position.2.2.2.2.2.trans running) found fetched sourceNext,
      position.2.2.1, foundNext, position.1, congrArg (· + 1) position.2.1, position.2.2.2.2.2.trans running,
      ⟨position.2.2.1.symm ▸ related, position.2.2.1.symm ▸ point.coverage,
        position.2.2.1.symm ▸ point.declared, point.handoff,
        position.2.2.2.1.symm ▸ point.callers⟩,
      sourceSegmentRank_decreases found fetched foundNext (congrArg (· + 1) position.2.1)⟩

/-- Erasing a virtual end removes its source binding at a smaller segment
rank. Target register lifetimes remain available for frame cleanup. -/
theorem StackedInstructionPoint.skipVirtualEnd {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {rho root block origin}
    (point : StackedInstructionPoint source ssa (continuation := continuation) rho p q)
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      next.frame = p.frame ∧ source.blockAt next = some block ∧ next.block = p.block ∧
      next.instruction = p.instruction + 1 ∧ next.resourceExhausted = false ∧
      StackedInstructionPoint source ssa (continuation := continuation) (updateRho rho root none) next q ∧
      sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨next, mode, step⟩ := instructionOutcome_of_safe safe reached running found fetched rfl
  cases mode with
  | true => cases step
  | false =>
    obtain ⟨ended, release, rfl⟩ := step
    have related := (point.active.afterVirtualEnd virtual release).advanceSource
    refine ⟨ended.advance, ?_⟩
    rcases release.2 with ⟨_, rfl⟩ | ⟨physical, _⟩
    · have good : RhoDeclared source p.frame (updateRho rho root none) := by
        intro name ty operand member
        unfold updateRho at member
        split at member
        · cases member
        · exact point.declared name ty operand member
      refine ⟨?_, rfl, found, rfl, rfl, running, ⟨related, point.coverage, good, point.handoff, point.callers⟩, ?_⟩
      · exact instructionStep_hosted running running found fetched ⟨_, release, rfl⟩
      · exact sourceSegmentRank_decreases found fetched found rfl
    · cases virtual.symm.trans physical

variable {slice : Slice} {profile : Profile}
variable {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}

/-- A checked boundary between source instructions. The target prefix is
the portion already executed in the current stored block. The checked
segment leads to its own terminator, possibly through residual splits. -/
structure SegmentPoint (source : ReferenceSSA.EarlyMem slice profile)
    (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa)
    (p q : MemoryRegisters (sliceLanguage slice) profile)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice) := fun _ _ _ _ _ _ => True) : Prop where
  route : ∃ sourceBlock locals graph stored rho prelude suffix origins finalRho finalBlock consumed tail,
    source.blockAt p = some sourceBlock ∧ sourceBlock.id = p.block ∧
    AList.lookup ssa.functions p.frame = some (locals, graph) ∧
    graph.blocks.find? (·.id == q.block) = some stored ∧
    stored.body = prelude ++ suffix ∧ q.instruction = prelude.length ∧
    SegmentRenames source ssa p.frame sourceBlock.id p.instruction rho (sourceBlock.body.drop p.instruction)
      stored prelude suffix origins finalRho finalBlock consumed tail ∧
    TermRenames source p.frame sourceBlock.id graph (program.witnessOf p.frame)
      finalRho tail sourceBlock.ending finalBlock.ending ∧
    (∀ idx inst, sourceBlock.body[idx]? = some inst → InstructionEvidence source ssa p.frame sourceBlock.id idx inst) ∧
    BindingRoute source p sourceBlock rho ∧
    StackedInstructionPoint source ssa (continuation := continuation) rho p q

/-- The checked suffix at a saved caller position, independent of the
callee's final heap and the value written into the caller. -/
def CheckedContinuation (source : ReferenceSSA.EarlyMem slice profile)
    (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) :
    SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice) :=
  fun fn sourceBlock sourcePC targetBlock targetPC rho =>
    ∀ {saved : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
      (p q : MemoryRegisters (sliceLanguage slice) profile),
      p.frame = fn → p.block = sourceBlock → p.instruction = sourcePC →
      q.block = targetBlock → q.instruction = targetPC →
      StackedInstructionPoint source ssa (continuation := saved) rho p q →
      SegmentPoint source ssa program (continuation := saved) p q

theorem SegmentRenames.skipVirtualBegin
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx rho origin root rest stored prelude suffix origins finalRho last consumed tail}
    (segment : SegmentRenames source ssa fn block idx rho (⟨origin, .beginLifetime root⟩ :: rest)
      stored prelude suffix origins finalRho last consumed tail)
    (virtual : source.classAt fn root = some .virtual) :
    ∃ remaining, SegmentRenames source ssa fn block (idx + 1) rho rest
      stored prelude suffix remaining finalRho last consumed tail := by
  cases segment with
  | ordinary instr _ rest =>
    cases instr with
    | beginMaterialized physical => cases virtual.symm.trans physical
    | beginVirtual _ =>
      rename_i suffix remaining _ _
      refine ⟨remaining, Eq.mp (congrArg (fun preceding =>
        SegmentRenames source ssa fn block (idx + 1) rho _ stored preceding suffix
          remaining finalRho last consumed tail) (List.append_nil prelude)) rest⟩
  | residual instr =>
    obtain ⟨_, _, _, _, _, plain, _⟩ := instr.operands
    cases plain

theorem SegmentRenames.skipVirtualEnd
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx rho origin root rest stored prelude suffix origins finalRho last consumed tail}
    (segment : SegmentRenames source ssa fn block idx rho (⟨origin, .endLifetime root⟩ :: rest)
      stored prelude suffix origins finalRho last consumed tail)
    (virtual : source.classAt fn root = some .virtual) :
    ∃ remaining, SegmentRenames source ssa fn block (idx + 1) (updateRho rho root none) rest
      stored prelude suffix remaining finalRho last consumed tail := by
  cases segment with
  | ordinary instr _ rest =>
    cases instr with
    | endMaterialized physical => cases virtual.symm.trans physical
    | endVirtual _ =>
      rename_i suffix remaining _ _
      refine ⟨remaining, Eq.mp (congrArg (fun preceding =>
        SegmentRenames source ssa fn block (idx + 1) (updateRho rho root none) _ stored preceding suffix
          remaining finalRho last consumed tail) (List.append_nil prelude)) rest⟩
  | residual instr =>
    obtain ⟨_, _, _, _, _, plain, _⟩ := instr.operands
    cases plain

private theorem dropAt {A : Type} {ops : List A} {idx : Nat} {op : A}
    (fetched : ops[idx]? = some op) : ops.drop idx = op :: ops.drop (idx + 1) := by
  obtain ⟨inside, rfl⟩ := List.getElem?_eq_some_iff.mp fetched
  exact List.drop_eq_getElem_cons inside

theorem SegmentPoint.skipVirtualBegin
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile} {origin root}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (fetched : ∀ block, source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      SegmentPoint source ssa program (continuation := continuation) next q ∧ next.resourceExhausted = false ∧ sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨block, locals, graph, stored, rho, prelude, suffix, _, finalRho, last, consumed, tail,
    found, blockId, graphAt, storedAt, pieces, cursor, segment, ending, evidence, binding, stacked⟩ := point.route
  have atPC := fetched block found
  have split := dropAt atPC
  have expose := Eq.mp (congrArg (fun ops => SegmentRenames source ssa p.frame block.id p.instruction rho ops
    stored prelude suffix _ finalRho last consumed tail) split) segment
  obtain ⟨origins, remainder⟩ := SegmentRenames.skipVirtualBegin expose virtual
  obtain ⟨next, tick, sameFrame, foundNext, sameBlock, pc, nextRunning, aligned, rank⟩ :=
    stacked.skipVirtualBegin running found atPC virtual safe reached
  refine ⟨next, tick, ⟨block, locals, graph, stored, rho, prelude, suffix, origins, finalRho, last, consumed, tail,
    foundNext, blockId.trans sameBlock.symm, sameFrame.symm ▸ graphAt, storedAt, pieces, cursor,
    ?_, sameFrame.symm ▸ ending, sameFrame.symm ▸ evidence, binding.advance atPC sameFrame pc (InstRenames.beginVirtual virtual), aligned⟩, nextRunning, rank⟩
  exact sameFrame.symm ▸ pc.symm ▸ remainder

theorem SegmentPoint.skipVirtualEnd
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile} {origin root}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (fetched : ∀ block, source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      SegmentPoint source ssa program (continuation := continuation) next q ∧ next.resourceExhausted = false ∧ sourceSegmentRank source next < sourceSegmentRank source p := by
  obtain ⟨block, locals, graph, stored, rho, prelude, suffix, _, finalRho, last, consumed, tail,
    found, blockId, graphAt, storedAt, pieces, cursor, segment, ending, evidence, binding, stacked⟩ := point.route
  have atPC := fetched block found
  have split := dropAt atPC
  have expose := Eq.mp (congrArg (fun ops => SegmentRenames source ssa p.frame block.id p.instruction rho ops
    stored prelude suffix _ finalRho last consumed tail) split) segment
  obtain ⟨origins, remainder⟩ := SegmentRenames.skipVirtualEnd expose virtual
  obtain ⟨next, tick, sameFrame, foundNext, sameBlock, pc, nextRunning, aligned, rank⟩ :=
    stacked.skipVirtualEnd running found atPC virtual safe reached
  refine ⟨next, tick, ⟨block, locals, graph, stored, updateRho rho root none, prelude, suffix, origins,
    finalRho, last, consumed, tail, foundNext, blockId.trans sameBlock.symm, sameFrame.symm ▸ graphAt,
    storedAt, pieces, cursor, ?_, sameFrame.symm ▸ ending, sameFrame.symm ▸ evidence, binding.advance atPC sameFrame pc (InstRenames.endVirtual virtual), aligned⟩, nextRunning, rank⟩
  exact sameFrame.symm ▸ pc.symm ▸ remainder

/-- Enter the segment of a retained head whose function, source block and
target image agree with the checked program. -/
theorem SegmentPoint.atHead
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (found : source.blockAt p = some block) (sourcePC : p.instruction = 0)
    (targetPC : q.instruction = 0)
    (image : (program.witnessOf p.frame).blockMap p.block = some q.block)
    (binding : BindingRoute source p block ((program.witnessOf p.frame).entryRho p.block))
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) ((program.witnessOf p.frame).entryRho p.block) p q) :
    SegmentPoint source ssa program (continuation := continuation) p q := by
  obtain ⟨_, src, lookup, member, blockId⟩ := sourceBlockStored (language := sliceLanguage slice) found
  have srcAt : source.graphAt p.frame = some src := congrArg (Option.map Prod.snd) lookup
  obtain ⟨locals, graph, head, finalRho, last, consumed, tail, origins, ⟨functions, headAt⟩,
    _, segment, ending, evidence⟩ := program.renamingOf p.frame src srcAt block member
  let witness := program.witnessOf p.frame
  have retained := (congrArg witness.blockMap blockId).trans image
  have headAtPC : graph.blocks.find? (·.id == q.block) = some head := by
    have predicate : (fun b : ReferenceSSA.Register.EarlySSABlock slice =>
        some b.id == witness.blockMap block.id) = (·.id == q.block) := by
      funext b
      rw [retained]
      rfl
    exact (congrArg (fun test => graph.blocks.find? test) predicate) ▸ headAt
  let rho := witness.entryRho p.block
  refine ⟨block, locals, graph, head, rho, [], head.body, origins, finalRho, last, consumed, tail,
    found, blockId, functions, headAtPC, rfl, targetPC, ?_, ending, evidence, binding, stacked⟩
  have atHead := Eq.mp (congrArg (fun env => SegmentRenames source ssa p.frame block.id 0 env block.body
    head [] head.body origins finalRho last consumed tail) (congrArg witness.entryRho blockId)) segment
  exact Eq.mp (congrArg (fun idx => SegmentRenames source ssa p.frame block.id idx rho
    (block.body.drop idx) head [] head.body origins finalRho last consumed tail) sourcePC.symm) atHead

/-- The retained entry head comes from the same checked program witness as
the prologue. Its initial cursor has consumed no target instructions. -/
theorem SegmentPoint.atEntry
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {q : MemoryRegisters (sliceLanguage slice) profile}
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (entry : EntryRenames source ssa source.entry (program.witnessOf source.entry))
    (retained : (program.witnessOf source.entry).blockMap source.entryState.block = some q.block)
    (position : q = atPoint (ssa.regView (language := sliceLanguage slice)).entryState q.block 0)
    (started : (source.entryState (language := sliceLanguage slice)).instruction = 0)
    (empty : (program.witnessOf source.entry).entryRho source.entryState.block =
      (CheckEnv.empty (slice := slice)).rho)
    (active : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa source.entry)
      ((program.witnessOf source.entry).entryRho source.entryState.block) source.entryState q) :
    SegmentPoint source ssa program (continuation := continuation) source.entryState q := by
  let p := source.entryState (language := sliceLanguage slice)
  let view := ssa.regView (language := sliceLanguage slice)
  obtain ⟨_, src, _, block, _, _, _, _, _, _, _, graphAt, _, blockAt, _⟩ := entry
  have entryBlock : p.block = src.entry := by
    change ((source.graphAt source.entry).map CFG.entry).getD ⟨0⟩ = _
    rw [graphAt]
    rfl
  have found : source.blockAt p = some block := by
    change (source.graphAt source.entry).bind (fun g => g.blocks.find? (·.id == p.block)) = _
    rw [graphAt, entryBlock]
    exact blockAt
  let rho := (program.witnessOf source.entry).entryRho p.block
  have pc : q.instruction = 0 := congrArg (fun state => state.instruction) position
  have coverage : LinearRegisterCoverage view.metaView (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) q := by
    rw [position]
    unfold LinearRegisterCoverage
    intros
    rfl
  have declared : RhoDeclared (language := sliceLanguage slice) source p.frame rho := by
    intro root ty operand bound
    have impossible := (congrFun empty root).symm.trans bound
    cases impossible
  have stack : CheckedCallStack source ssa (continuation := continuation) p.callers q.callers := by
    rw [position]
    exact .nil
  have binding : BindingRoute source p block rho := by
    refine ⟨src, graphAt, ?_⟩
    intro root ty arg bound
    have impossible := (congrFun empty root).symm.trans bound
    cases impossible
  exact SegmentPoint.atHead found started pc retained binding ⟨active, coverage, declared, handoff, stack⟩

/-- The actual hosted prologue establishes the checked cursor at the retained head. -/
theorem SegmentPoint.initial
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa}
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (entry : EntryRenames source ssa source.entry (program.witnessOf source.entry))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ q, view.Step view.entryState q ∧ SegmentPoint source ssa program (continuation := continuation) source.entryState q ∧
      ∀ actual, view.Step view.entryState actual → actual = q := by
  obtain ⟨q, tick, only, retained, _, position, started, empty, active⟩ := entryProloguePositioned static entry safe
  exact ⟨q, tick, SegmentPoint.atEntry handoff entry retained position started empty active, only⟩

/-- A successful producer contributes the actual entry witness and the
first target tick. Formation supplies the entry function lookup. -/
theorem SegmentPoint.producerInitial {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (built : buildSSA source = .ok ssa)
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source) :
    ∃ program : CheckedProgramRenaming source ssa, ∃ q,
      (SSA.Execution (language := sliceLanguage slice)).step ssa
        (ssa.regView (language := sliceLanguage slice)).entryState q ∧
      SegmentPoint source ssa program (continuation := continuation) source.entryState q ∧
      ∀ actual, (SSA.Execution (language := sliceLanguage slice)).step ssa
        (ssa.regView (language := sliceLanguage slice)).entryState actual → actual = q := by
  obtain ⟨checked⟩ := buildSSA_renaming built
  obtain ⟨⟨fn, locals, graph⟩, member, key⟩ := List.mem_map.mp handoff.entry_mem
  dsimp only at key
  subst fn
  obtain ⟨row, accessed⟩ := AList.lookup_isSome_of_mem member
  have graphPresent : (source.graphAt source.entry).isSome := by
    exact congrArg (fun result => (result.map Prod.snd).isSome) accessed
  obtain ⟨q, tick, point, only⟩ := SegmentPoint.initial handoff checked.static
    (checked.entry source.entry graphPresent) safe
  exact ⟨checked.program, q, SSA.execution_step_iff.mpr tick, point, fun actual step => only actual (SSA.execution_step_iff.mp step)⟩

/-- With the source body consumed, the stored segment ends in the
terminator certified for this same stored block and suffix. -/
theorem SegmentPoint.terminator
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length) :
    ∃ locals graph stored rho suffix,
      AList.lookup ssa.functions p.frame = some (locals, graph) ∧
      graph.blocks.find? (·.id == q.block) = some stored ∧
      StoredLoadInterval ssa p.frame q.block stored.body.length suffix ∧
      q.instruction = stored.body.length - suffix.length ∧
      TermRenames source p.frame block.id graph (program.witnessOf p.frame)
        rho suffix block.ending stored.ending ∧
      StackedInstructionPoint source ssa (continuation := continuation) rho p q := by
  obtain ⟨sourceBlock, locals, graph, stored, rho, prelude, suffix, origins, lastRho, ending,
    consumed, tail, foundSource, _, functions, image, pieces, pc, segment, term, _, _, stacked⟩ := point.route
  cases Option.some.inj (found.symm.trans foundSource)
  have empty : block.body.drop p.instruction = [] := List.drop_eq_nil_iff.mpr (Nat.le_of_eq endPC.symm)
  have done := Eq.mp (congrArg (fun body => SegmentRenames source ssa p.frame block.id p.instruction rho body
    stored prelude suffix origins lastRho ending consumed tail) empty) segment
  cases done with
  | done =>
    have length := (congrArg List.length pieces).trans (List.length_append (as := prelude) (bs := suffix))
    refine ⟨locals, graph, stored, rho, suffix, functions, image,
      ⟨locals, graph, stored, functions, image, ?_⟩, pc.trans ((congrArg (fun n => n - suffix.length) length).trans (Nat.add_sub_cancel _ _)).symm, term, stacked⟩
    have interval := residualLoadInterval_split (slice := slice) prelude suffix []
    rw [List.append_nil] at interval
    have atLength := Eq.mp (congrArg (fun stop => ResidualLoadInterval (slice := slice) (prelude ++ suffix) suffix stop)
      length.symm) interval
    exact Eq.mp (congrArg (fun body => ResidualLoadInterval (slice := slice) body suffix stored.body.length)
      pieces.symm) atLength

/-- A terminal observation at a checked value return is already the source
observation at the associated source terminator. -/
theorem SegmentPoint.reflectReturn
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice} {ty}
    {operand : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty} {observation}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (returns : block.ending = .ret (some ⟨ty, operand⟩))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (observed : (ssa.regView (language := sliceLanguage slice)).terminalObservation q = some observation) :
    source.terminalObservation p = some observation := by
  obtain ⟨_, graph, stored, _, _, lookup, fetch, interval, pc, rename, stacked⟩ := point.terminator found endPC
  rw [returns] at rename
  cases ending : stored.ending with
  | ret value =>
    cases value with
    | none =>
      rw [ending] at rename
      exact False.elim rename
    | some value =>
      obtain ⟨outTy, read⟩ := value
      rw [ending] at rename
      have types := rename
      obtain ⟨same, _⟩ := types
      cases same
      exact TermRenames.reflectEntryReturn rename formed static lookup found endPC returns fetch ending
        interval pc stacked.active.frame.symm stacked sourceRunning targetRunning safe reached observed
  | jump _ | branch _ _ _ | trap _ _ | invalid =>
    rw [ending] at rename
    exact False.elim rename

/-- A source trap terminator and its stored image report the same hosted
status and diagnostic at the checked cursor. -/
theorem SegmentPoint.reflectTrap
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice} {kind origin}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (traps : block.ending = .trap kind origin)
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false) :
    source.hostedResult p = (ssa.regView (language := sliceLanguage slice)).hostedResult q := by
  obtain ⟨_, _, stored, _, suffix, lookup, fetch, _, pc, rename, stacked⟩ := point.terminator found endPC
  have noLoads : suffix = [] := by
    have rule := rename
    rw [traps] at rule
    cases ending : stored.ending with
    | trap other site =>
      rw [ending] at rule
      exact rule.1
    | jump _ | branch _ _ _ | ret _ | invalid =>
      rw [ending] at rule
      exact False.elim rule
  have atTarget : q.instruction = stored.body.length := by
    rw [noLoads] at pc
    exact pc
  exact TermRenames.trapHosted rename traps found endPC (stacked.active.frame ▸ lookup)
    fetch atTarget sourceRunning targetRunning static

/-- The next ordinary instruction and its continuation come from one
constructor of the checked segment. At the continuation the target has
consumed exactly this instruction's stored operations. -/
theorem SegmentPoint.ordinaryOrResidual
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice} {inst}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst) :
    (∃ before after ops emitted,
      InstructionChecked source p.frame inst.instruction ∧
      StackedInstructionPoint source ssa (continuation := continuation) before p q ∧
      InstRenames (language := sliceLanguage slice) source p.frame block.id p.instruction
        before inst ops emitted after ∧ StoredInstFresh inst.instruction before ops ∧
      (∃ (locals : LocalTypes EarlyTy) (graph : ReferenceSSA.Register.EarlySSAGraph slice)
        (stored : ReferenceSSA.Register.EarlySSABlock slice) (prelude tail : ReferenceSSA.Register.Body slice),
        AList.lookup ssa.functions p.frame = some (locals, graph) ∧
        graph.blocks.find? (·.id == q.block) = some stored ∧ q.instruction = prelude.length ∧
        stored.body = List.append (List.append prelude ops) tail) ∧
      (∀ {saved : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
        (p' q' : MemoryRegisters (sliceLanguage slice) profile),
        p'.frame = p.frame → source.blockAt p' = some block → p'.block = p.block →
        p'.instruction = p.instruction + 1 → q'.block = q.block →
        q'.instruction = q.instruction + ops.length →
        StackedInstructionPoint source ssa (continuation := saved) after p' q' →
        SegmentPoint source ssa program (continuation := saved) p' q')) ∨
    (∃ t dst read₁ read₂, inst.instruction.ResidualPlainAdd t dst read₁ read₂) := by
  obtain ⟨sourceBlock, locals, graph, stored, rho, prelude, suffix, origins, finalRho, last, consumed, tail,
    foundSource, blockId, graphAt, storedAt, pieces, cursor, segment, ending, evidence, binding, stacked⟩ := point.route
  cases Option.some.inj (found.symm.trans foundSource)
  have expose := Eq.mp (congrArg (fun ops => SegmentRenames source ssa p.frame block.id p.instruction rho ops
    stored prelude suffix origins finalRho last consumed tail) (dropAt fetched)) segment
  cases expose with
  | ordinary instr fresh remainder =>
    rename_i ops emitted nextEnv rest remaining
    apply Or.inl
    refine ⟨rho, nextEnv, ops, emitted, (evidence _ _ fetched).1, stacked, instr, fresh,
      ⟨locals, graph, stored, prelude, rest, graphAt, storedAt, cursor, ?_⟩, ?_⟩
    · exact pieces.trans (List.append_assoc _ _ _).symm
    · intro saved p' q' frame foundNext sameBlock sourcePC targetBlock targetPC aligned
      refine ⟨block, locals, graph, stored, nextEnv, List.append prelude ops, rest, remaining, finalRho, last, consumed, tail, foundNext,
        blockId.trans sameBlock.symm, frame.symm ▸ graphAt, targetBlock.symm ▸ storedAt,
        pieces.trans (List.append_assoc _ _ _).symm, ?_, ?_, frame.symm ▸ ending, frame.symm ▸ evidence, binding.advance fetched frame sourcePC instr, aligned⟩
      · exact targetPC.trans ((congrArg (· + _) cursor).trans List.length_append.symm)
      · exact frame.symm ▸ sourcePC.symm ▸ remainder
  | residual instr =>
    obtain ⟨_, _, _, _, _, plain, _⟩ := instr.operands
    exact .inr ⟨_, _, _, _, plain⟩

/-- Capture the checker-provided continuation of an ordinary instruction
at its advanced source and target counters. -/
theorem CheckedContinuation.ofOrdinary
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {after count}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {block : ReferenceSSA.EarlyMemBlock slice}
    (found : source.blockAt p = some block)
    (resume : ∀ {saved : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
      (p' q' : MemoryRegisters (sliceLanguage slice) profile),
      p'.frame = p.frame → source.blockAt p' = some block → p'.block = p.block →
      p'.instruction = p.instruction + 1 → q'.block = q.block → q'.instruction = q.instruction + count →
      StackedInstructionPoint source ssa (continuation := saved) after p' q' →
      SegmentPoint source ssa program (continuation := saved) p' q') :
    CheckedContinuation source ssa program p.frame p.block (p.instruction + 1)
      q.block (q.instruction + count) after := by
  intro saved p' q' frame sourceBlock sourcePC targetBlock targetPC point
  have foundNext : source.blockAt p' = some block := by
    unfold Memory.blockAt
    rw [frame, sourceBlock]
    exact found
  exact resume p' q' frame foundNext sourceBlock sourcePC targetBlock targetPC point

private theorem beginInitialized {source : ReferenceSSA.EarlyMem slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {root ceiling}
    (beginning : source.Begins p root q ceiling) : q.initialized = p.initialized := by
  rcases beginning.2 with ⟨_, rfl⟩ | ⟨_, _, _, ⟨_, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;> rfl

/-- A materialized begin reflects the target allocation that actually ran,
then commits both checked instruction cursors. -/
theorem SegmentPoint.reflectMaterializedBegin
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin root}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (physical : source.classAt p.frame root = some .materialized)
    (sourceRunning : p.resourceExhausted = false)
    (targetTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false) :
    ∃ p', (Memory.Execution (language := sliceLanguage slice)).step source p p' ∧ p'.resourceExhausted = false ∧
      SegmentPoint source ssa program (continuation := continuation) p' next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, emitted, checked, stacked, rename, fresh, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · cases rename with
    | beginVirtual erased => cases physical.symm.trans erased
    | beginMaterialized _ =>
      obtain ⟨_, _, stored, prelude, tail, lookup, targetAt, pc, allOps⟩ := image
      have storedId := eq_of_beq (Array.find?_some (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
      have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
          (.located origin (.beginLifetime root)) :=
        StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
      have step := (atOp.atOperation stacked.active.frame.symm storedId.symm pc).mp targetTick
      obtain ⟨opened, began, rfl⟩ := step
      have tracked : ∃ ty, source.rootType (language := sliceLanguage slice) p.frame root = some ty ∧
          source.classAt p.frame root = some .materialized := ⟨checked.1.choose, checked.1.choose_spec, physical⟩
      obtain ⟨prior, begun, aligned⟩ := stacked.active.reflectMaterializedBegin tracked began
      have pFields := beginsPoint begun
      have qFields := beginsPoint began
      have sourceNext : source.InstructionStep p prior.advance false (.beginLifetime root) false :=
        ⟨prior, begun, rfl⟩
      have afterFetch : source.blockAt prior.advance = some block := by
        unfold Memory.blockAt at found ⊢
        rw [MemoryRegisters.advance_toMemoryFrame, pFields.1, pFields.2.2.1]
        exact found
      have sourceMove := instructionStep_hosted (next := prior.advance) sourceRunning (pFields.2.2.2.2.2.trans sourceRunning)
        found fetched sourceNext
      have available : LinearRegisterCoverage (ssa.regView (language := sliceLanguage slice)).metaView
          (SSA.baseOf (language := sliceLanguage slice) ssa prior.advance.frame) opened.advance := by
        have initial := stacked.coverage
        change LinearRegisterCoverage _ (SSA.baseOf (language := sliceLanguage slice) ssa prior.frame) opened
        rw [pFields.2.2.1]
        intro ty reg typ linear
        have sameInit := beginInitialized began
        exact congrArg (fun (names : List PlaceId) => names.contains
          (BIR.register (language := sliceLanguage slice) (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) reg).logical.root) sameInit |>.trans
          (initial ty reg (qFields.2.2.1 ▸ typ) linear)
      refine ⟨prior.advance, sourceMove, pFields.2.2.2.2.2.trans sourceRunning, resume prior.advance opened.advance pFields.2.2.1 afterFetch
        pFields.1 (congrArg (· + 1) pFields.2.1) qFields.1 (congrArg (· + 1) qFields.2.1) ?_⟩
      exact ⟨pFields.2.2.1.symm ▸ aligned.advanceSource.advanceTarget, available,
        pFields.2.2.1.symm ▸ stacked.declared, stacked.handoff,
        pFields.2.2.2.1.symm ▸ qFields.2.2.2.1.symm ▸ stacked.callers⟩
  · cases plain

/-- At an erased lifetime the pending target tick stays in place. The
source executes the checked lifetime instruction and shortens its segment. -/
theorem SegmentPoint.rankedErasure {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin root}
    {targetRank : MemoryRegisters (sliceLanguage slice) profile → MemoryRegisters (sliceLanguage slice) profile → Nat}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩ ∨
      block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (virtual : source.classAt p.frame root = some .virtual)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    SimStep ((Memory.Execution (language := sliceLanguage slice)).step source)
      (SegmentPoint source ssa program (continuation := continuation)) (fun p _ => sourceSegmentRank source p) targetRank p q next := by
  rcases fetched with begin | ending
  · have atInstruction : ∀ body, source.blockAt p = some body →
        body.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩ :=
      fun _ lookup => Option.some.inj (found.symm.trans lookup) ▸ begin
    obtain ⟨after, step, cursor, _, rank⟩ := point.skipVirtualBegin atInstruction virtual running safe reached
    exact .sourceOnly after step cursor rank
  · have atInstruction : ∀ body, source.blockAt p = some body →
        body.body[p.instruction]? = some ⟨origin, .endLifetime root⟩ :=
      fun _ lookup => Option.some.inj (found.symm.trans lookup) ▸ ending
    obtain ⟨after, step, cursor, _, rank⟩ := point.skipVirtualEnd atInstruction virtual running safe reached
    exact .sourceOnly after step cursor rank

private theorem endFields {source : ReferenceSSA.EarlyMem slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {root}
    (endLife : source.Ends p root q) :
    q.block = p.block ∧ q.instruction = p.instruction ∧ q.frame = p.frame ∧ q.callers = p.callers ∧
    q.resourceExhausted = p.resourceExhausted ∧ q.initialized = p.initialized.erase root := by
  rcases endLife.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩ <;>
    exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩

/-- Reflect the release selected by the target and advance to the checked
suffix with the source binding removed. -/
theorem SegmentPoint.reflectMaterializedEnd
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin root}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (physical : source.classAt p.frame root = some .materialized)
    (sourceRunning : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (targetTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false) :
    ∃ p', (Memory.Execution (language := sliceLanguage slice)).step source p p' ∧ p'.resourceExhausted = false ∧
      SegmentPoint source ssa program (continuation := continuation) p' next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, emitted, checked, stacked, rename, fresh, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · cases rename with
    | endVirtual erased => cases physical.symm.trans erased
    | endMaterialized _ =>
      obtain ⟨_, _, stored, prelude, tail, lookup, targetAt, pc, allOps⟩ := image
      have storedId := eq_of_beq (Array.find?_some
        (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
      have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
          (.located origin (.endLifetime root)) :=
        StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
      have tick := (atOp.atOperation stacked.active.frame.symm storedId.symm pc).mp targetTick
      obtain ⟨ended, released, rfl⟩ := tick
      have tracked : ∃ ty, source.rootType (language := sliceLanguage slice) p.frame root = some ty ∧
          source.classAt p.frame root = some .materialized := ⟨checked.1.choose, checked.1.choose_spec, physical⟩
      have resident := stacked.callers.residentHandles stacked.active.toInstructionBacking stacked.handoff
        (reachable_residentHandles reached)
      obtain ⟨prior, release, aligned⟩ := stacked.active.reflectMaterializedEnd tracked resident.active released
      have pFields := endFields release
      have qFields := endFields released
      have sourceNext : source.InstructionStep p prior.advance false (.endLifetime root) false :=
        ⟨prior, release, rfl⟩
      have afterFetch : source.blockAt prior.advance = some block := by
        unfold Memory.blockAt at found ⊢
        rw [MemoryRegisters.advance_toMemoryFrame, pFields.1, pFields.2.2.1]
        exact found
      have sourceMove := instructionStep_hosted (next := prior.advance) sourceRunning
        (pFields.2.2.2.2.1.trans sourceRunning) found fetched sourceNext
      have available : LinearRegisterCoverage (ssa.regView (language := sliceLanguage slice)).metaView
          (SSA.baseOf (language := sliceLanguage slice) ssa prior.advance.frame) ended.advance := by
        change LinearRegisterCoverage _ (SSA.baseOf (language := sliceLanguage slice) ssa prior.frame) ended
        rw [pFields.2.2.1]
        intro ty reg typ linear
        refine Bool.eq_false_iff.mpr fun occupied => ?_
        have member := List.mem_of_mem_erase (List.contains_iff_mem.mp (qFields.2.2.2.2.2 ▸ occupied))
        exact Bool.noConfusion ((stacked.coverage ty reg (qFields.2.2.1 ▸ typ) linear).symm.trans
          (List.contains_iff_mem.mpr member))
      have declared : RhoDeclared (language := sliceLanguage slice) source p.frame (updateRho before root none) := by
        intro place ty value member
        unfold updateRho at member
        split at member
        · cases member
        · exact stacked.declared place ty value member
      refine ⟨prior.advance, sourceMove, pFields.2.2.2.2.1.trans sourceRunning, resume prior.advance ended.advance pFields.2.2.1 afterFetch
        pFields.1 (congrArg (· + 1) pFields.2.1) qFields.1 (congrArg (· + 1) qFields.2.1) ?_⟩
      exact ⟨pFields.2.2.1.symm ▸ aligned.advanceSource.advanceTarget, available,
        pFields.2.2.1.symm ▸ declared, stacked.handoff,
        pFields.2.2.2.1.symm ▸ qFields.2.2.2.1.symm ▸ stacked.callers⟩
  · cases plain

end Concrete.Memory.SSARenaming
