import Concrete.Memory.SSARenamingSim.TransferCursor

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA
open SSARenamingCheck
open Concrete.Contracts (Steps)

variable {slice : Slice} {profile : Profile}

private theorem EdgeDestination.segmentPoint
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa}
    {p q next targetNext : MemoryRegisters (sliceLanguage slice) profile} {rho}
    (before : StackedInstructionPoint source ssa rho p q)
    (destination : EdgeDestination source p.frame (program.witnessOf p.frame) p q next targetNext)
    (active : InstructionPoint source (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa p.frame)
      ((program.witnessOf p.frame).entryRho next.block) next targetNext)
    (coverage : LinearRegisterCoverage (ssa.regView (language := sliceLanguage slice)).metaView
      (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) targetNext) :
    SegmentPoint source ssa program next targetNext := by
  obtain ⟨header, found⟩ := destination.sourceHead
  have frame := destination.sourceFrame
  have declarations := destination.declared
  have shape : StackedInstructionPoint source ssa ((program.witnessOf next.frame).entryRho next.block)
      next targetNext := by
    have correct : (program.witnessOf p.frame).entryRho next.block =
        (program.witnessOf next.frame).entryRho next.block :=
      congrArg (fun fn => (program.witnessOf fn).entryRho next.block) frame.symm
    refine ⟨?_, frame.symm ▸ coverage, ?_, before.handoff,
      destination.sourceCallers.symm ▸ destination.targetCallers.symm ▸ before.callers⟩
    · exact Eq.mp (congrArg (fun base => InstructionPoint source
          (ssa.regView (language := sliceLanguage slice)).metaView base
          ((program.witnessOf next.frame).entryRho next.block) next targetNext)
          (congrArg (SSA.baseOf (language := sliceLanguage slice) ssa) frame.symm))
        (Eq.mp (congrArg (fun env => InstructionPoint source
          (ssa.regView (language := sliceLanguage slice)).metaView
          (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) env next targetNext) correct) active)
    · exact Eq.mp (congrArg (RhoDeclared (language := sliceLanguage slice) source next.frame) correct)
        (frame.symm ▸ declarations)
  have mapped : (program.witnessOf next.frame).blockMap next.block = some targetNext.block :=
    (congrArg (fun fn => (program.witnessOf fn).blockMap next.block) frame).trans destination.image
  exact SegmentPoint.atHead found destination.sourcePC destination.targetPC mapped shape

/-- A whole source control step matches a checked target interval. A
successful edge resumes at the retained head; failed physical reservation
ends with the same hosted resource observation. -/
def ControlOutcome (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa)
    (q next targetNext : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  Steps ((SSA.Execution (language := sliceLanguage slice)).step ssa) q targetNext ∧
  targetNext.resourceExhausted = next.resourceExhausted ∧
  (next.resourceExhausted = false → SegmentPoint source ssa program next targetNext) ∧
  (next.resourceExhausted = true →
    (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
    (SSA.Execution (language := sliceLanguage slice)).result ssa targetNext .resourceExhausted)

theorem SegmentPoint.jumpForward
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {edge}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .jump edge)
    (formed : ssa.WF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (targetRunning : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    ∃ targetNext, ControlOutcome source ssa program q next targetNext := by
  obtain ⟨_, _, stored, _, suffix, lookup, fetched, _, pc, rename, stacked⟩ := point.terminator found endPC
  rw [ending] at rename
  cases matchEnd : stored.ending with
  | jump target =>
    rw [matchEnd] at rename
    obtain ⟨rfl, checked⟩ := rename
    have targetPC : q.instruction = stored.body.length := pc
    have frame := stacked.active.frame.symm
    cases mode : next.resourceExhausted with
    | false =>
      obtain ⟨targetNext, path, active, coverage, destination, atHead⟩ :=
        EdgeRenames.jumpNormalPositioned checked stacked.handoff formed lookup reached frame found endPC
          ending fetched targetPC matchEnd stacked.declared stacked.active stacked.coverage step mode
      obtain ⟨ticks, live⟩ := normalOutcomes_hosted targetRunning path
      exact ⟨targetNext, ticks, live.trans mode.symm,
        fun _ => destination.segmentPoint stacked (atHead.symm ▸ active) coverage,
        fun impossible => Bool.noConfusion (mode.symm.trans impossible)⟩
    | true =>
      obtain ⟨loaded, failed, path, exhaustion⟩ := EdgeRenames.jumpExhausted checked stacked.handoff formed
        lookup reached frame found endPC ending fetched targetPC matchEnd
        stacked.declared stacked.active stacked.coverage step mode
      obtain ⟨hosted, observation⟩ := exhaustedInterval_hosted targetRunning path exhaustion
      exact ⟨{loaded with resourceExhausted := true}, hosted, mode.symm,
        fun impossible => Bool.noConfusion (mode.symm.trans impossible),
        fun _ => ⟨source.exhausted_result mode, observation⟩⟩
  | branch _ _ _ | ret _ | trap _ _ | invalid =>
    rw [matchEnd] at rename
    exact False.elim rename

theorem SegmentPoint.branchForward
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {read yes no}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .branch read yes no)
    (formed : ssa.WF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (targetRunning : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    ∃ targetNext, ControlOutcome source ssa program q next targetNext := by
  obtain ⟨_, _, stored, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
  have actual := rename
  rw [ending] at rename
  cases matchEnd : stored.ending with
  | branch test yes' no' =>
    obtain ⟨targetNext, ticks, flags, normal, exhausted⟩ :=
      TermRenames.branchHostedPositioned actual stacked.handoff formed lookup reached found endPC ending
        fetched matchEnd interval pc stacked.active.frame.symm stacked.declared stacked.active stacked.coverage
        targetRunning step
    refine ⟨targetNext, ticks, flags, ?_, exhausted⟩
    intro committed
    obtain ⟨active, coverage, destination⟩ := normal committed
    exact destination.segmentPoint stacked active coverage
  | jump _ | ret _ | trap _ _ | invalid =>
    rw [matchEnd] at rename
    exact False.elim rename

private theorem sourceControlNoResult {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {source : Memory lang profile} {p : MemoryRegisters language profile}
    {block : MemoryBlock lang}
    (found : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (running : p.resourceExhausted = false)
    (branches : (∃ edge, block.ending = .jump edge) ∨ (∃ test yes no, block.ending = .branch test yes no)) :
    source.hostedResult p = none := by
  have absent : block.body[p.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  have raw : source.terminalObservation p = none := by
    unfold Memory.terminalObservation
    rw [running, found]
    simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    rw [absent, pc]
    simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
    rcases branches with ⟨_, h⟩ | ⟨_, _, _, h⟩ <;> rw [h]
  unfold Memory.hostedResult
  rw [raw]
  rfl

/-- Program safety supplies the whole source control step at the checked
terminator. Its branch choice and all argument reads come from that step. -/
theorem sourceControlProgress {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {source : Memory lang profile} {p : MemoryRegisters language profile}
    {block : MemoryBlock lang}
    (found : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (running : p.resourceExhausted = false)
    (branches : (∃ edge, block.ending = .jump edge) ∨ (∃ test yes no, block.ending = .branch test yes no))
    (safe : ProgramSafe (Memory.Execution (language := language)) source)
    (reached : (Memory.Execution (language := language)).finite source p) :
    ∃ after, (Memory.Execution (language := language)).step source p after := by
  classical
  by_cases existsStep : ∃ next, (Memory.Execution (language := language)).step source p next
  · exact existsStep
  · exfalso
    apply safe p
    refine ⟨reached, fun next tick => existsStep ⟨next, tick⟩, ?_⟩
    intro result observed
    have inconsistent := (sourceControlNoResult found pc running branches).symm.trans
      (Memory.execution_result_iff.mp observed)
    cases inconsistent

/-- Execute the complete checked edge interval from a reached running
source and preserve the retained continuation or the resource result. -/
theorem SegmentPoint.safeControl
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile} {block : EarlyMemBlock slice}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (branches : (∃ edge, block.ending = .jump edge) ∨ (∃ test yes no, block.ending = .branch test yes no))
    (formed : ssa.WF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false) :
    ∃ next targetNext, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      ControlOutcome source ssa program q next targetNext := by
  obtain ⟨next, tick⟩ := sourceControlProgress found endPC sourceRunning branches safe reached
  have outcome : ∃ targetNext, ControlOutcome source ssa program q next targetNext := by
    rcases branches with ⟨_, jump⟩ | ⟨_, _, _, branch⟩
    · exact point.jumpForward found endPC jump formed reached targetRunning tick
    · exact point.branchForward found endPC branch formed reached targetRunning tick
  exact ⟨next, outcome.choose, tick, outcome.choose_spec⟩

private def QuietEnd {Param Test : Type} (term : Terminator Param Test) : Prop :=
  match term with | .ret (some _) | .trap _ _ => False | _ => True

private theorem registerNoObservationAtExit {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body block}
    (running : q.resourceExhausted = false)
    (bodyAt : view.bodyAt q.frame q.block = some body)
    (headerAt : view.metaView.blockAt q = some block)
    (pc : q.instruction = body.length)
    (quiet : QuietEnd block.ending) :
    view.terminalObservation q = none := by
  have absent : body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold RegView.terminalObservation
  rw [running, bodyAt, headerAt]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [absent, pc]
  simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
  cases ending : block.ending with
  | jump _ | branch _ _ _ | invalid => rfl
  | trap _ _ => rw [ending] at quiet; exact False.elim quiet
  | ret result =>
    cases result
    · rfl
    · rw [ending] at quiet; exact False.elim quiet

private theorem decodedHeaderQuiet {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {base : Nat} {parent : SSABlock lang}
    (quiet : QuietEnd parent.ending) :
    QuietEnd (decodedHeader (language := language) base parent).ending := by
  change QuietEnd (lowerSSATerm (language := language) base parent.ending)
  cases ending : parent.ending with
  | jump _ | branch _ _ _ | invalid => trivial
  | trap _ _ => rw [ending] at quiet; exact False.elim quiet
  | ret value =>
    cases value with
    | none => trivial
    | some _ => rw [ending] at quiet; exact False.elim quiet

private theorem storedExitQuiet
    {ssa : Register.EarlySSA slice profile} {locals graph parent}
    {q : MemoryRegisters (sliceLanguage slice) profile} {suffix}
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (found : graph.blocks.find? (·.id == q.block) = some parent)
    (pc : q.instruction = parent.body.length - suffix.length)
    (interval : StoredLoadInterval ssa q.frame q.block parent.body.length suffix)
    (quiet : QuietEnd parent.ending)
    (loads : suffix = [] ∨ ∃ load, suffix = [load] ∧
      ∀ (view : RegView (sliceLoweringLanguage slice) profile) state base,
        view.opTrap state (decodeRegOp (language := sliceLanguage slice) base load) = none)
    (running : q.resourceExhausted = false) :
    (ssa.regView (language := sliceLanguage slice)).hostedResult q = none := by
  have empty : (ssa.regView (language := sliceLanguage slice)).terminalObservation q = none := by
    rcases loads with rfl | ⟨load, rfl, noTrap⟩
    · obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) lookup found
      have length : (parent.body.map (decodeRegOp (language := sliceLanguage slice)
          (graphBase (language := sliceLanguage slice) locals graph))).length = parent.body.length :=
        List.length_map _
      have atTerm : q.instruction = parent.body.length := pc
      exact registerNoObservationAtExit running body header (atTerm.trans length.symm) (decodedHeaderQuiet quiet)
    · have loadAt := interval.atLoad (i := 0) (rfl : [load][0]? = some load)
      have atPC : q.instruction = parent.body.length - [load].length + 0 := pc
      have noObservation := loadAt.observationAtOperation rfl rfl atPC running
      let render (result : Option (TrapKind × Origin)) : Option Observation := do
        let (kind, origin) ← result
        let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind origin.operation) | none
        return .trapped status kind origin.lexical (trapDiagnostic
          (ssa.regView (language := sliceLanguage slice)).metaView.project kind origin.operation origin.lexical)
      exact noObservation.trans (congrArg render (noTrap _ q _))
  exact congrArg (fun result => hostedOf (ssa.regView (language := sliceLanguage slice)).metaView.project result
    ((ssa.regView (language := sliceLanguage slice)).trapOrigin q)) empty

/-- At a checked source terminator, a target result is the same hosted
source result. Control transfers and void returns have no hosted result
at their instruction cursors. -/
theorem SegmentPoint.finishTerminator
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {observation}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (running : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (observed : (SSA.Execution (language := sliceLanguage slice)).result ssa q observation) :
    (Memory.Execution (language := sliceLanguage slice)).result source p observation := by
  have hosted := SSA.execution_result_iff.mp observed
  have unavailable {locals graph parent suffix} (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
      (fetched : graph.blocks.find? (·.id == q.block) = some parent)
      (atPC : q.instruction = parent.body.length - suffix.length)
      (interval : StoredLoadInterval ssa q.frame q.block parent.body.length suffix)
      (quiet : QuietEnd parent.ending)
      (loads : suffix = [] ∨ ∃ load, suffix = [load] ∧
        ∀ (view : RegView (sliceLoweringLanguage slice) profile) state base,
          view.opTrap state (decodeRegOp (language := sliceLanguage slice) base load) = none) : False := by
    have impossible := (storedExitQuiet lookup fetched atPC interval quiet loads targetRunning).symm.trans hosted
    cases impossible
  cases ending : block.ending with
  | trap kind origin =>
    exact Memory.execution_result_iff.mpr ((point.reflectTrap found endPC ending static running targetRunning).trans hosted)
  | ret value =>
    cases value with
    | some operand =>
      obtain ⟨ty, read⟩ := operand
      cases raw : (ssa.regView (language := sliceLanguage slice)).terminalObservation q with
      | none =>
        have noResult := congrArg (fun result => hostedOf
          (ssa.regView (language := sliceLanguage slice)).metaView.project result
          ((ssa.regView (language := sliceLanguage slice)).trapOrigin q)) raw
        have impossible := noResult.symm.trans hosted
        cases impossible
      | some result =>
        have reflected := point.reflectReturn found endPC ending formed static safe reached running targetRunning raw
        exact Memory.execution_result_iff.mpr (hosted_of_returnObservation found endPC ending running
          (reflected.trans raw.symm) hosted)
    | none =>
      obtain ⟨_, _, parent, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
      rw [ending] at rename
      cases image : parent.ending with
      | ret value =>
        cases value with
        | none =>
          rw [image] at rename
          exact False.elim (unavailable (stacked.active.frame ▸ lookup) fetched pc
            (stacked.active.frame ▸ interval) (image ▸ trivial) (.inl rename))
        | some _ => rw [image] at rename; exact False.elim rename
      | jump _ | branch _ _ _ | trap _ _ | invalid =>
        rw [image] at rename
        exact False.elim rename
  | jump edge =>
    obtain ⟨_, _, parent, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
    rw [ending] at rename
    cases image : parent.ending with
    | jump target =>
      rw [image] at rename
      exact False.elim (unavailable (stacked.active.frame ▸ lookup) fetched pc
        (stacked.active.frame ▸ interval) (image ▸ trivial) (.inl rename.1))
    | branch _ _ _ | ret _ | trap _ _ | invalid =>
      rw [image] at rename
      exact False.elim rename
  | branch read yes no =>
    obtain ⟨_, _, parent, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
    rw [ending] at rename
    cases image : parent.ending with
    | branch test yes' no' =>
      rw [image] at rename
      obtain ⟨_, _, _, cond, _, _⟩ := rename
      exact False.elim (unavailable (stacked.active.frame ▸ lookup) fetched pc
        (stacked.active.frame ▸ interval) (image ▸ trivial)
        (ReadRenames.loadShape (profile := profile) cond))
    | jump _ | ret _ | trap _ _ | invalid =>
      rw [image] at rename
      exact False.elim rename
  | invalid =>
    obtain ⟨_, _, parent, _, _, _, _, _, _, rename, _⟩ := point.terminator found endPC
    rw [ending] at rename
    cases image : parent.ending <;> rw [image] at rename <;> exact False.elim rename

/-- A source return step and its checked target operand interval reach the
restored caller, or the same resource result after the return write fails. -/
theorem SegmentPoint.returnForward
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {operand}
    (point : SegmentPoint source ssa program p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .ret operand)
    (formed : ssa.WF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (targetRunning : q.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    ∃ targetNext, Steps ((SSA.Execution (language := sliceLanguage slice)).step ssa) q targetNext ∧
      targetNext.resourceExhausted = next.resourceExhausted ∧
      (next.resourceExhausted = false → ∃ after, StackedInstructionPoint source ssa after next targetNext) ∧
      (next.resourceExhausted = true →
        (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
        (SSA.Execution (language := sliceLanguage slice)).result ssa targetNext .resourceExhausted) := by
  let view := ssa.regView (language := sliceLanguage slice)
  obtain ⟨_, _, parent, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
  have noOp : block.body[p.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq endPC.symm)
  have simulate {prepared mode} (raw : source.StepOutcome p prepared mode) :
      ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
        view.StepOutcome final targetNext mode ∧
        (mode = false → ∃ after, StackedInstructionPoint source ssa after prepared targetNext) := by
    have control := Memory.StepOutcome.terminatorAt (language := sliceLanguage slice) raw found noOp
    rw [ending] at control rename
    cases operand with
    | none =>
      obtain ⟨normal, targetNext, tick, point⟩ := TermRenames.voidReturn rename lookup fetched
        pc stacked.active.frame.symm stacked reached control
      exact ⟨q, targetNext, .nil _, normal.symm ▸ tick, fun _ => point⟩
    | some operand =>
      obtain ⟨ty, read⟩ := operand
      cases targetEnding : parent.ending with
      | ret operand =>
        cases operand with
        | none =>
          rw [targetEnding] at rename
          exact False.elim rename
        | some value =>
          obtain ⟨targetTy, targetRead⟩ := value
          rw [targetEnding] at rename
          have types := rename
          obtain ⟨same, _⟩ := types
          cases same
          exact TermRenames.valueReturn rename formed lookup fetched targetEnding interval pc
            stacked.active.frame.symm stacked reached control
      | jump _ | branch _ _ _ | trap _ _ | invalid =>
        rw [targetEnding] at rename
        exact False.elim rename
  have raw := Memory.execution_step_iff.mp step
  unfold Memory.Step at raw
  split at raw
  · contradiction
  cases mode : next.resourceExhausted with
  | false =>
    rw [mode] at raw
    obtain ⟨final, targetNext, lead, last, normal⟩ := simulate raw
    obtain ⟨ticks, live⟩ := normalOutcomes_hosted targetRunning (lead.append (.cons last (.nil _)))
    exact ⟨targetNext, ticks, live, fun _ => normal rfl,
      fun impossible => Bool.noConfusion impossible⟩
  | true =>
    rw [mode] at raw
    obtain ⟨_, failed, tick⟩ := raw
    obtain ⟨final, targetNext, lead, last, _⟩ := simulate tick
    obtain ⟨hosted, observed⟩ := exhaustedInterval_hosted targetRunning lead last
    exact ⟨{final with resourceExhausted := true}, hosted, rfl,
      fun impossible => Bool.noConfusion impossible,
      fun _ => ⟨source.exhausted_result mode, observed⟩⟩

/-- The call prologue's checked endpoint establishes the callee cursor;
the active frame carries the pushed caller stack. -/
theorem CallHead.segmentPoint
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {callee}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (head : CallHead source callee (program.witnessOf callee) p q)
    (stacked : StackedInstructionPoint source ssa ((program.witnessOf callee).entryRho p.block) p q) :
    SegmentPoint source ssa program p q := by
  obtain ⟨block, found⟩ := head.sourceBlock
  have image := (congrArg (fun fn => (program.witnessOf fn).blockMap p.block) head.sourceFrame).trans head.targetImage
  have rho := congrArg (fun fn => (program.witnessOf fn).entryRho p.block) head.sourceFrame
  exact SegmentPoint.atHead found head.sourcePC head.targetPC image
    (Eq.mp (congrArg (fun env => StackedInstructionPoint source ssa env p q) rho.symm) stacked)

/-- The three checked intervals whose physical writes must reflect the
allocation chosen by the target. -/
inductive PhysicalTransferPhase where
  | edge
  | callPrologue
  | returnWrite

def PhysicalTransferPhase.LocalSteps (ssa : Register.EarlySSA slice profile)
    (start finish : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  Steps (fun a b => (SSA.Execution (language := sliceLanguage slice)).step ssa a b ∧
    b.resourceExhausted = false ∧ b.frame = a.frame ∧ b.block = a.block ∧
    b.instruction = a.instruction + 1) start finish

def PhysicalTransferPhase.TransferFetch (ssa : Register.EarlySSA slice profile)
    (q : MemoryRegisters (sliceLanguage slice) profile) (site : CFGSite) : Prop :=
  ∃ locals graph block dests args,
    AList.lookup ssa.functions q.frame = some (locals, graph) ∧
    graph.blocks.find? (·.id == q.block) = some block ∧
    block.body[q.instruction]? = some (.synthetic site (.transfer dests args))

/-- A phase reaches its physical write through the actual target prefix.
Local ticks advance within the stored block. Only the edge dispatch or the
call can cross into the glue block or prologue. -/
def PhysicalTransferReady (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (phase : PhysicalTransferPhase) (p start write : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  ∃ block, source.blockAt p = some block ∧
    match phase with
    | .edge =>
        p.instruction = block.body.length ∧
        ∃ site dispatch glue body,
          (match block.ending with
            | .jump edge => site = .jumpEdge p.frame block.id edge.target
            | .branch _ yes no =>
                site = .branchYes p.frame block.id yes.target ∨ site = .branchNo p.frame block.id no.target
            | _ => False) ∧
          PhysicalTransferPhase.LocalSteps ssa start dispatch ∧
          (ssa.regView (language := sliceLanguage slice)).bodyAt dispatch.frame dispatch.block = some body ∧
          dispatch.instruction = body.length ∧
          (SSA.Execution (language := sliceLanguage slice)).step ssa dispatch glue ∧
          glue.resourceExhausted = false ∧
          PhysicalTransferPhase.LocalSteps ssa glue write ∧ PhysicalTransferPhase.TransferFetch ssa write site
    | .callPrologue =>
        ∃ origin callee dst args checks call locals graph image targetDst targetArgs,
          block.body[p.instruction]? = some ⟨origin, .call callee dst args checks⟩ ∧
          PhysicalTransferPhase.LocalSteps ssa start call ∧
          AList.lookup ssa.functions call.frame = some (locals, graph) ∧
          graph.blocks.find? (·.id == call.block) = some image ∧
          image.body[call.instruction]? = some (.located origin (.call callee targetDst targetArgs checks)) ∧
          (SSA.Execution (language := sliceLanguage slice)).step ssa call write ∧
          write.resourceExhausted = false ∧ PhysicalTransferPhase.TransferFetch ssa write (.entryPrologue callee)
    | .returnWrite =>
        p.instruction = block.body.length ∧
        ∃ operand body header targetOperand,
          block.ending = .ret (some operand) ∧ PhysicalTransferPhase.LocalSteps ssa start write ∧
          (ssa.regView (language := sliceLanguage slice)).bodyAt write.frame write.block = some body ∧
          (ssa.regView (language := sliceLanguage slice)).metaView.blockAt write = some header ∧
          write.instruction = body.length ∧ header.ending = .ret (some targetOperand)

/-- The post-write jump uses one pending tick in the glue or prologue block. -/
def physicalPostWriteRank (write q : MemoryRegisters (sliceLanguage slice) profile) : Nat :=
  if q.frame = write.frame ∧ q.block = write.block then 1 else 0

/-- Each suspended caller retains the checked segment at the saved PCs,
using the environment that the return write establishes. -/
abbrev ReturnSegments (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa)
    (p q : MemoryRegisters (sliceLanguage slice) profile) : Prop :=
  CheckedCallStack source ssa
    (fun savedP savedQ after => SegmentRoute source ssa program savedP savedQ (· = after))
    p.callers q.callers

/-- Consumed by `ProgRel.step`. Reflect every actual physical write tick,
including the choice of allocation in a successful target outcome. The glue
and prologue have one remaining jump to their retained head after the write. -/
def physicalTransferReflectionObligation
    (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) : Prop :=
  ∀ (phase : PhysicalTransferPhase) p start write actual,
    ssa.WF (language := sliceLanguage slice) →
    ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source →
    (Memory.Execution (language := sliceLanguage slice)).finite source p →
    (SSA.Execution (language := sliceLanguage slice)).finite ssa start →
    p.resourceExhausted = false →
    SegmentPoint source ssa program p start →
    (match phase with
      | .returnWrite => ReturnSegments source ssa program p start
      | _ => True) →
    PhysicalTransferReady source ssa phase p start write →
    (SSA.Execution (language := sliceLanguage slice)).step ssa write actual →
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      next.resourceExhausted = actual.resourceExhausted ∧
      (if actual.resourceExhausted then
        (Memory.Execution (language := sliceLanguage slice)).result source next .resourceExhausted ∧
        (SSA.Execution (language := sliceLanguage slice)).result ssa actual .resourceExhausted
      else
        InstructionBacking source (ssa.regView (language := sliceLanguage slice)).metaView next actual ∧
        actual.effects = next.effects ∧
        (∀ next' actual', (Memory.Execution (language := sliceLanguage slice)).step source next next' →
          (SSA.Execution (language := sliceLanguage slice)).step ssa actual actual' →
          (Memory.Execution (language := sliceLanguage slice)).trace source next =
            (SSA.Execution (language := sliceLanguage slice)).trace ssa actual) ∧
        match phase with
        | .edge | .callPrologue =>
            ∃ head, (SSA.Execution (language := sliceLanguage slice)).step ssa actual head ∧
              (∀ other, (SSA.Execution (language := sliceLanguage slice)).step ssa actual other →
                other = head) ∧ physicalPostWriteRank actual head < physicalPostWriteRank actual actual ∧
              SegmentPoint source ssa program next head
        | .returnWrite => SegmentPoint source ssa program next actual)

end Concrete.Memory.SSARenaming
