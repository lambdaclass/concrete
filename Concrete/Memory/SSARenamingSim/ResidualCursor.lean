import Concrete.Memory.SSARenamingSim.Residual
import Concrete.Memory.SSARenamingSim.ControlCursor
import Concrete.Memory.SSARenamingSim.OperandSchedule

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA
open SSARenamingCheck

variable {slice : Slice} {profile : Profile}

/-- The checker fixes both the guard interval and the continuation of a
residual add. The continuation consumes its own leading assignment. -/
structure ResidualCursor
    (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) (p q : MemoryRegisters (sliceLanguage slice) profile)
    (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (before afterReads : Register.Env slice) (loads : Register.Body slice)
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy ((sliceLoweringLanguage slice).bool))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (label : BlockId) (pc : Nat) (edge : CFGEdge (Register.TypedRead slice))
    (next : Register.EarlySSABlock slice) (param : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (resume : Register.Env slice) : Prop where
  rename : InstRenames.ResidualAdd source ssa p.frame p.block p.instruction before afterReads inst loads
    t dst sum flag lhs rhs ⟨p.frame, label, .instruction pc⟩ edge next param resume
  fetched : ∃ block, source.blockAt p = some block ∧ block.body[p.instruction]? = some inst
  checked : InstructionChecked source p.frame inst.instruction
  stacked : StackedInstructionPoint source ssa before p q
  block : q.block = label
  pc : q.instruction = pc - loads.length
  continueAt : ∀ successor targetNext, SplitPosition p successor targetNext next dst.storage →
    StackedInstructionPoint source ssa resume successor targetNext →
    SegmentPoint source ssa program successor targetNext

/-- The residual constructor of the checked segment supplies the actual
stored add and the suffix at its unique checked continuation. -/
theorem SegmentPoint.residual
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {inst}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (fetch : block.body[p.instruction]? = some inst)
    (residual : inst.instruction.HasResidualAdd) :
    ∃ before afterReads loads t dst sum flag lhs rhs label pc edge next param resume,
      ResidualCursor source ssa program p q inst before afterReads loads t dst sum flag lhs rhs
        label pc edge next param resume := by
  obtain ⟨sourceBlock, locals, graph, stored, before, prelude, suffix, origins, finalRho, finalBlock,
    consumed, last, foundSource, blockId, graphAt, storedAt, pieces, cursor, segment, ending, evidence,
    stacked⟩ := point.route
  cases Option.some.inj (found.symm.trans foundSource)
  have head := (List.getElem?_eq_some_iff.mp fetch).1
  have prefixEq : block.body.drop p.instruction = inst :: block.body.drop (p.instruction + 1) := by
    exact (List.drop_eq_getElem_cons head).trans
      (congrArg (· :: block.body.drop (p.instruction + 1)) (List.getElem?_eq_some_iff.mp fetch).2)
  have expose := Eq.mp (congrArg (fun body => SegmentRenames source ssa p.frame block.id p.instruction before body
    stored prelude suffix origins finalRho finalBlock consumed last) prefixEq) segment
  cases expose with
  | ordinary rename _ _ =>
    cases rename
    case operation => exact False.elim ((by assumption : ¬ _) residual)
    all_goals cases residual
  | residual rename leading body rest =>
    rename_i loads afterReads t dst sum flag lhs rhs edge next param resume leadingOps suffix
    have storedId := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == q.block) storedAt)
    have lifted := Eq.mp (congrArg (fun blockId => InstRenames.ResidualAdd source ssa p.frame blockId
      p.instruction before afterReads inst loads t dst sum flag lhs rhs
        ⟨p.frame, stored.id, .instruction (prelude.length + loads.length)⟩ edge next param resume) blockId) rename
    refine ⟨before, afterReads, loads, t, dst, sum, flag, lhs, rhs, stored.id, prelude.length + loads.length,
      edge, next, param, resume, ⟨lifted, ⟨block, found, fetch⟩, (evidence _ _ fetch).1, stacked,
        storedId.symm, cursor.trans (Nat.add_sub_cancel _ _).symm, ?_⟩⟩
    intro successor targetNext position aligned
    obtain ⟨_, _, _, _, lookup, _, _, _, _, _, _, _, nextAt, _, _⟩ := rename.guard.stored
    cases Option.some.inj (graphAt.symm.trans lookup)
    have nextId := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == edge.target) nextAt)
    have fetchNext : source.blockAt successor = some block := by
      unfold Memory.blockAt at found ⊢
      rw [position.sourceFrame, position.sourceBlock]
      exact found
    have leadingLength : leadingOps.length = if dst.storage = .materialized then 1 else 0 := by
      cases storage : dst.storage <;>
        exact (congrArg List.length leading).trans (by simp [storage])
    exact ⟨block, locals, graph, next, resume, leadingOps, suffix, next.boundaryOrigins,
      finalRho, finalBlock, consumed, last, fetchNext, blockId.trans position.sourceBlock.symm,
      position.sourceFrame.symm ▸ graphAt, (nextId.symm.trans position.targetBlock.symm) ▸ nextAt,
      body, position.targetPC.trans leadingLength.symm,
      position.sourceFrame.symm ▸ position.sourcePC.symm ▸ rest, position.sourceFrame.symm ▸ ending,
      position.sourceFrame.symm ▸ evidence, aligned⟩

private theorem residualArguments_unique {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {inst : MemoryInst lang} {t dst l r l' r'}
    (first : inst.ResidualPlainAdd t dst l r) (second : inst.ResidualPlainAdd t dst l' r') :
    l = l' ∧ r = r' := by
  cases first
  cases second
  exact ⟨rfl, rfl⟩

private theorem residualOperandIndices {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {siteLeft siteRight before after start middle ty l r
      leftLoads rightLoads lhs rhs}
    (left : ReadRenames (language := language) (lang := lang) siteLeft before (ty := ty) l leftLoads lhs middle)
    (right : ReadRenames (language := language) (lang := lang) siteRight middle (ty := ty) r rightLoads rhs after) :
    operandLoadIndex start leftLoads = operandReadIndex start ⟨ty, l⟩ ∧
    operandLoadIndex (start + leftLoads.length) rightLoads =
      operandReadIndex (if (operandReadIndex start ⟨ty, l⟩).isSome then start + 1 else start) ⟨ty, r⟩ := by
  have leftIndex := left.loadIndex (start := start)
  have rightIndex := right.loadIndex (start := start + leftLoads.length)
  exact ⟨leftIndex.1.symm, rightIndex.1.symm.trans
    (congrArg (fun n => operandReadIndex n ⟨ty, r⟩) leftIndex.2.symm)⟩

/-- The guard cursor retains the operand run that led to the actual
checked add position. Its source state is still before the instruction. -/
structure ResidualLoaded
    (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) (p start loaded : MemoryRegisters (sliceLanguage slice) profile)
    (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (before afterReads : Register.Env slice) (loads : Register.Body slice)
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy ((sliceLoweringLanguage slice).bool))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (label : BlockId) (pc : Nat) (edge : CFGEdge (Register.TypedRead slice))
    (next : Register.EarlySSABlock slice) (param : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (resume : Register.Env slice) : Prop where
  startPoint : ResidualCursor source ssa program p start inst before afterReads loads t dst sum flag lhs rhs
    label pc edge next param resume
  frame : loaded.frame = p.frame
  block : loaded.block = label
  atGuard : loaded.instruction = pc
  run : ∀ l r middle leftLoads rightLoads,
    inst.instruction.ResidualPlainAdd t dst l r →
    ReadRenames (language := sliceLanguage slice) (.instOperand p.frame p.block p.instruction 0)
      before l leftLoads lhs middle →
    ReadRenames (language := sliceLanguage slice) (.instOperand p.frame p.block p.instruction 1)
      middle r rightLoads rhs afterReads →
    loads = leftLoads ++ rightLoads →
    OperandLoadRun source ssa p.frame label loads pc
      0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p start loaded

/-- Establish the loaded residual cursor and its ranked interval from the
whole source run. Every actual target load tick follows the schedule. -/
theorem ResidualCursor.load
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (point : ResidualCursor source ssa program p q inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ loaded, ResidualLoaded source ssa program p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume ∧
      Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q loaded loads.length) := by
  obtain ⟨block, found, fetched⟩ := point.fetched
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, pieces⟩ := point.rename.operands
  let stored := point.rename.storedLoadPrefix.interval
  obtain ⟨loaded, _, run⟩ := point.rename.prepareLoads point.checked formed point.stacked found fetched running
    safe reached point.stacked.active.frame.symm point.block point.pc shape left right pieces
  have backing := point.stacked.active.toInstructionBacking
  obtain ⟨_, _, _, frame, block, atPC, _⟩ := (stored.simulateLoadPrefix formed backing run).2
  refine ⟨loaded, ⟨point, frame, block, atPC, ?_⟩, ?_⟩
  · intro l' r' middle' first second shape' left' right' pieces'
    obtain ⟨hLeft, hRight⟩ := residualArguments_unique shape shape'
    subst l' r'
    obtain ⟨firstIndex, secondIndex⟩ := residualOperandIndices (start := 0) left right
    obtain ⟨firstAgain, secondAgain⟩ := residualOperandIndices (start := 0) left' right'
    have same : ([(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] :
        List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) × Option Nat)) =
        [(⟨_, l⟩, operandLoadIndex 0 first), (⟨_, r⟩, operandLoadIndex first.length second)] := by
      have rightEq : operandLoadIndex leftLoads.length rightLoads = operandLoadIndex first.length second :=
        (congrArg (fun n => operandLoadIndex n rightLoads) (Nat.zero_add _).symm).trans
          ((secondIndex.trans secondAgain.symm).trans (congrArg (fun n => operandLoadIndex n second) (Nat.zero_add _)))
      let leftArg : Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) := ⟨_, l⟩
      let rightArg : Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) := ⟨_, r⟩
      exact (congrArg (fun i => [(leftArg, i), (rightArg, operandLoadIndex leftLoads.length rightLoads)])
        (firstIndex.trans firstAgain.symm)).trans
        (congrArg (fun i => [(leftArg, operandLoadIndex 0 first), (rightArg, i)]) rightEq)
    exact Eq.mp (congrArg (fun indexed =>
      OperandLoadRun source ssa p.frame label loads pc 0 indexed p q loaded) same) run
  · exact Eq.mp (congrArg (fun count => Nonempty (OperandSchedule
      (ssa.regView (language := sliceLanguage slice)) q loaded count)) (Nat.sub_zero _))
      (OperandLoadRun.schedule stored formed run backing)

/-- The two actual residual guard ticks either expose the checked trap
or resume the stored source continuation after its optional assignment. -/
theorem ResidualLoaded.commit
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume addMode branchMode}
    (point : ResidualLoaded source ssa program p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    addMode = false ∧ branchMode = false ∧
    ((source.instructionTrap p inst.instruction = some .overflow ∧
        ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) finish inst.origin) ∨
      ∃ successor targetNext, (Memory.Execution (language := sliceLanguage slice)).step source p successor ∧
        (match dst.storage with
          | .virtual => targetNext = finish
          | .materialized => (ssa.regView (language := sliceLanguage slice)).StepOutcome finish targetNext false ∧
              ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome finish actual mode →
                mode = false ∧ actual = targetNext) ∧
        SegmentPoint source ssa program successor targetNext) := by
  obtain ⟨block, found, fetched⟩ := point.startPoint.fetched
  have progress (noTrap : source.instructionTrap p inst.instruction = none) :
      ∃ next, source.InstructionStep p next false inst.instruction false := by
    obtain ⟨_, _, _, _, _, shape, _⟩ := point.startPoint.rename.operands
    obtain ⟨origin, instruction⟩ := inst
    cases shape
    exact operation_steppable_of_safe safe reached running found fetched noTrap
  obtain ⟨normalAdd, normalBranch, outcome⟩ := point.startPoint.rename.commitSplit formed point.startPoint.stacked
    progress point.run point.frame point.block point.atGuard add branch
  refine ⟨normalAdd, normalBranch, ?_⟩
  rcases outcome with trap | ⟨successor, targetNext, step, assignment, aligned, position⟩
  · exact .inl trap
  · exact .inr ⟨successor, targetNext,
      instructionStep_hosted running (position.sourceRunning.trans running) found fetched step,
      assignment, point.startPoint.continueAt successor targetNext position aligned⟩

/-- At the actual residual branch, the overflow arm agrees on the hosted
result. The non-overflow arm returns to the checked segment cursor. -/
theorem ResidualLoaded.commitHosted
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume addMode branchMode}
    (point : ResidualLoaded source ssa program p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (loadedRunning : loaded.resourceExhausted = false)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    addMode = false ∧ branchMode = false ∧
    ((ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) finish inst.origin ∧
        source.hostedResult p = (ssa.regView (language := sliceLanguage slice)).hostedResult finish) ∨
      ∃ successor targetNext, (Memory.Execution (language := sliceLanguage slice)).step source p successor ∧
        (match dst.storage with
          | .virtual => targetNext = finish
          | .materialized => (ssa.regView (language := sliceLanguage slice)).StepOutcome finish targetNext false ∧
              ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome finish actual mode →
                mode = false ∧ actual = targetNext) ∧
        SegmentPoint source ssa program successor targetNext) := by
  obtain ⟨normalAdd, normalBranch, outcome⟩ := point.commit formed safe running reached add branch
  refine ⟨normalAdd, normalBranch, ?_⟩
  rcases outcome with ⟨traps, atTrap⟩ | continues
  · have guardRunning := normalOutcome_running loadedRunning (normalAdd ▸ add)
    have finishRunning := normalOutcome_running guardRunning (normalBranch ▸ branch)
    obtain ⟨_, found, fetched⟩ := point.startPoint.fetched
    exact .inl ⟨atTrap, atTrap.reflectHosted static found fetched traps running finishRunning⟩
  · exact .inr continues

/-- Consumed by `ProgRel.step` at the add and `ProgRel.progress` at its
guard. With the loaded cursor, the guard relation retains the actual add
outcome for `ResidualLoaded.commitHosted`. The rank counts ticks through the branch. -/
def ResidualLoaded.guardObligation
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p start loaded : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (_point : ResidualLoaded source ssa program p start loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume) : Prop :=
  let view := ssa.regView (language := sliceLanguage slice)
  let target := SSA.Execution (language := sliceLanguage slice)
  let relatedGuard := fun guard =>
    GuardPoints loaded guard ⟨p.frame, label, .instruction pc⟩ ∧
      target.step ssa loaded guard ∧ view.StepOutcome loaded guard false ∧
      guard.resourceExhausted = false
  ssa.WF (language := sliceLanguage slice) →
  (∀ guard, target.step ssa loaded guard →
    relatedGuard guard ∧ pc + 2 - guard.instruction < pc + 2 - loaded.instruction) ∧
  (ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source →
    (Memory.Execution (language := sliceLanguage slice)).finite source p →
    p.resourceExhausted = false →
    ∀ guard, relatedGuard guard →
      (∃ finish, target.step ssa guard finish ∧ view.StepOutcome guard finish false) ∨
      (∃ observation, target.result ssa guard observation))

end Concrete.Memory.SSARenaming
