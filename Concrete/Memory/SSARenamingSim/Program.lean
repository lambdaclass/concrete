import Concrete.Memory.SSARenamingStatic
import Concrete.Memory.SSARenamingSim.CheckedAddCursor
import Concrete.Memory.SSARenamingSim.ResidualCursor
import Concrete.Memory.SSARenamingSim.Destructure

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA
open ConcreteSpec.Transition (Steps)
open SSARenamingCheck

variable {slice : Slice} {profile : Profile}

private abbrev Runtime (slice : Slice) (profile : Profile) :=
  MemoryRegisters (sliceLanguage slice) profile

/-- The next source instruction is either at a checked boundary or follows
one checked receiving jump or residual destination write. -/
inductive ProgramBoundary (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) :
    Runtime slice profile → Runtime slice profile → Prop where
  | entry : ProgramBoundary source ssa program source.entryState
      (ssa.regView (language := sliceLanguage slice)).entryState
  | segment {p q}
      (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
      (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false) :
      ProgramBoundary source ssa program p q
  | receiving {p q arrived}
      (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p arrived)
      (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
      (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q arrived false)
      (only : ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome q actual mode →
        mode = false ∧ actual = arrived) :
      ProgramBoundary source ssa program p q
  | exhausted {p q} (sourceExhausted : p.resourceExhausted = true) (targetExhausted : q.resourceExhausted = true) :
      ProgramBoundary source ssa program p q

abbrev ProgramPlan (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) :=
  PhasePlan (Memory.Execution (language := sliceLanguage slice)) (SSA.Execution (language := sliceLanguage slice))
    source ssa (ProgramBoundary source ssa program) (fun p _ => sourceSegmentRank source p)

private theorem plannedResult {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program p q observation}
    (sourceResult : (Memory.Execution (language := sliceLanguage slice)).result source p observation)
    (targetResult : (SSA.Execution (language := sliceLanguage slice)).result ssa q observation) :
    ProgramPlan source ssa program 0 p q :=
  .result sourceResult targetResult (fun rp rq => resultTrace_agree rp rq sourceResult targetResult)

private theorem hostedOfNormal {ssa : Register.EarlySSA slice profile} {p q : Runtime slice profile}
    (running : p.resourceExhausted = false)
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome p q false) :
    (SSA.Execution (language := sliceLanguage slice)).step ssa p q := by
  apply SSA.execution_step_iff.mpr
  unfold RegView.Step
  rw [running, normalOutcome_running running tick]
  exact tick

private theorem hostedCases {ssa : Register.EarlySSA slice profile} {p q : Runtime slice profile}
    (running : p.resourceExhausted = false)
    (tick : (SSA.Execution (language := sliceLanguage slice)).step ssa p q) :
    let view := ssa.regView (language := sliceLanguage slice)
    (q.resourceExhausted = false ∧ view.StepOutcome p q false) ∨
    (q = {p with resourceExhausted := true} ∧ ∃ intermediate, view.StepOutcome p intermediate true) := by
  dsimp only
  have raw := SSA.execution_step_iff.mp tick
  unfold RegView.Step at raw
  rw [running] at raw
  cases mode : q.resourceExhausted with
  | false =>
    rw [mode] at raw
    exact .inl ⟨rfl, raw⟩
  | true =>
    rw [mode] at raw
    exact .inr raw

private theorem hostedUnique {ssa : Register.EarlySSA slice profile} {p q : Runtime slice profile}
    (running : p.resourceExhausted = false)
    (only : ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome p actual mode →
      mode = false ∧ actual = q)
    {actual} (tick : (SSA.Execution (language := sliceLanguage slice)).step ssa p actual) :
    actual = q := by
  rcases hostedCases running tick with ⟨_, ran⟩ | ⟨_, failed, refusal⟩
  · exact (only actual false ran).2
  · exact Bool.noConfusion (only failed true refusal).1

private theorem OperandSchedule.prependPlan
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p start finish : Runtime slice profile} {count n}
    (schedule : OperandSchedule (ssa.regView (language := sliceLanguage slice)) start finish count)
    (running : start.resourceExhausted = false)
    (tail : ProgramPlan source ssa program n p finish) :
    ∃ ticks, ProgramPlan source ssa program ticks p start := by
  have interval {index : Nat} (le : index ≤ count)
      (live : (schedule.checkpoint index).resourceExhausted = false) :
      ∃ ticks, ProgramPlan source ssa program ticks p (schedule.checkpoint index) := by
    generalize eq : count - index = remaining
    induction remaining using Nat.strongRecOn generalizing index with
    | ind remaining ih =>
      rcases Nat.eq_or_lt_of_le le with equal | inside
      · subst index
        exact ⟨n, schedule.last.symm ▸ tail⟩
      · have tick := schedule.tick index inside
        have shorter : count - (index + 1) < remaining := by omega
        obtain ⟨_, rest⟩ := ih _ shorter (Nat.succ_le_of_lt inside)
          (normalOutcome_running live tick) rfl
        exact ⟨_, .targetOnly (hostedOfNormal live tick)
          (fun _ actual => hostedUnique live (schedule.unique index inside) actual) rest⟩
  have live : (schedule.checkpoint 0).resourceExhausted = false :=
    schedule.first.symm ▸ running
  obtain ⟨ticks, withPrefix⟩ := interval (Nat.zero_le count) live
  exact ⟨ticks, schedule.first ▸ withPrefix⟩

private theorem exhaustedInstruction
    {source : EarlyMem slice profile} {p intermediate : Runtime slice profile} {block inst}
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some inst)
    (step : source.InstructionStep p intermediate false inst.instruction true) :
    (Memory.Execution (language := sliceLanguage slice)).step source p {p with resourceExhausted := true} := by
  apply Memory.execution_step_iff.mpr
  unfold Memory.Step
  rw [running]
  refine ⟨rfl, intermediate, block, found, ?_⟩
  split
  · rename_i op actual
    cases Option.some.inj (actual.symm.trans fetched)
    exact step
  · rename_i actual
    cases actual.symm.trans fetched

private theorem callRunning {source : EarlyMem slice profile} {p next : Runtime slice profile}
    {callee dst args checks}
    (step : source.InstructionStep p next false (.call callee dst args checks) false) :
    next.resourceExhausted = false := by
  obtain ⟨_, _, _, _, _, _, _, _, _, written⟩ := step
  exact (paramOutcomePoint written).2.2.2.2.2

/-- Schedule the call loads, actual located call, and actual prologue
placements. The paired step carries the new stack into the retained head. -/
theorem SegmentPoint.planCall {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin callee dst args checks}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .call callee dst args checks⟩)
    (entry : ∀ graph, source.graphAt callee = some graph → EntryRenames source ssa callee (program.witnessOf callee))
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (trapFree : source.instructionTrap p (.call callee dst args checks) = none) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨template, mode, step⟩ := instructionOutcome_of_safe safe reached sourceRunning found fetched trapFree
  have graph : ∃ graph, source.graphAt callee = some graph := by
    obtain ⟨_, _, _, graph, _, _, graphAt, _, _, _⟩ := step
    exact ⟨graph, graphAt⟩
  obtain ⟨calleeGraph, lookup⟩ := graph
  obtain ⟨entered, _, ⟨loaded, count, ⟨schedule⟩, callTick, uniqueCall⟩, _, _, prologue⟩ :=
    point.enterCall found fetched (entry calleeGraph lookup) formed step
  have arrivalRunning {state : Runtime slice profile} (le : ∃ n ≤ count, schedule.checkpoint n = state) :
      state.resourceExhausted = false := by
    obtain ⟨index, le, rfl⟩ := le
    induction index with
    | zero => exact schedule.first.symm ▸ targetRunning
    | succ index ih =>
      exact normalOutcome_running (ih (Nat.le_of_succ_le le)) (schedule.tick index (Nat.lt_of_succ_le le))
  have loadedRunning := arrivalRunning ⟨count, Nat.le_refl _, schedule.last⟩
  have enteredRunning := normalOutcome_running loadedRunning callTick
  have segment {next q' : Runtime slice profile} (live : next.resourceExhausted = false)
      (atHead : CallArrival source ssa callee (program.witnessOf callee)
        (CheckedContinuation source ssa program) next q') (running : q'.resourceExhausted = false) :
      ProgramBoundary source ssa program next q' := by
    obtain ⟨arrived, jump, only, aligned, head⟩ := atHead
    exact .receiving (head.segmentPoint aligned) live running jump only
  have tail : ProgramPlan source ssa program 0 p entered := by
    rcases prologue with ⟨next, actualSource, head⟩ | ⟨progress, reflect⟩
    · have live := callRunning actualSource
      obtain ⟨arrived, jump, only, aligned, arrivedHead⟩ := head
      refine .paired ⟨arrived, hostedOfNormal enteredRunning jump⟩ (fun actual tick => ?_)
      cases hostedUnique enteredRunning only tick
      exact ⟨next, instructionStep_hosted sourceRunning live found fetched actualSource,
        .segment (arrivedHead.segmentPoint aligned) live (normalOutcome_running enteredRunning jump)⟩
    · refine .paired ?_ ?_
      · obtain ⟨after, mode, batch⟩ := progress
        cases mode with
        | false => exact ⟨after, hostedOfNormal enteredRunning batch⟩
        | true =>
          exact ⟨_, (exhaustedOutcome_hosted enteredRunning batch).1⟩
      · intro actual tick
        rcases hostedCases enteredRunning tick with ⟨running, batch⟩ | ⟨rfl, failed, batch⟩
        · obtain ⟨next, actualSource, arrival⟩ := reflect actual false batch
          have live := callRunning actualSource
          exact ⟨next, instructionStep_hosted sourceRunning live found fetched actualSource,
            segment live (arrival rfl) running⟩
        · obtain ⟨next, actualSource, _⟩ := reflect failed true batch
          exact ⟨_, exhaustedInstruction sourceRunning found fetched actualSource, .exhausted rfl rfl⟩
  have atCall : ProgramPlan source ssa program 1 p loaded :=
    .targetOnly (hostedOfNormal loadedRunning callTick)
      (fun _ tick => hostedUnique loadedRunning uniqueCall tick) tail
  exact schedule.prependPlan targetRunning atCall

private theorem controlOutcome {source : EarlyMem slice profile}
    {p next : Runtime slice profile} {block mode}
    (found : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (control : source.ControlStep p next block.ending mode) : source.StepOutcome p next mode := by
  refine ⟨block, found, ?_⟩
  split
  · rename_i fetched fetchedAt
    have inside := (List.getElem?_eq_some_iff.mp fetchedAt).1
    exact (Nat.lt_irrefl _ (pc ▸ inside)).elim
  · exact ⟨pc, control⟩

private theorem hostedControl {source : EarlyMem slice profile}
    {p next : Runtime slice profile} {block}
    (running : p.resourceExhausted = false) (live : next.resourceExhausted = false)
    (found : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (control : source.ControlStep p next block.ending false) :
    (Memory.Execution (language := sliceLanguage slice)).step source p next := by
  apply Memory.execution_step_iff.mpr
  unfold Memory.Step
  rw [running, live]
  exact controlOutcome found pc control

private theorem exhaustedControl {source : EarlyMem slice profile}
    {p next : Runtime slice profile} {block}
    (running : p.resourceExhausted = false)
    (found : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (control : source.ControlStep p next block.ending true) :
    (Memory.Execution (language := sliceLanguage slice)).step source p {p with resourceExhausted := true} := by
  apply Memory.execution_step_iff.mpr
  unfold Memory.Step
  rw [running]
  exact ⟨rfl, next, controlOutcome found pc control⟩

private theorem transferRunning {source : EarlyMem slice profile}
    {p next : Runtime slice profile} {edge}
    (running : p.resourceExhausted = false) (transfer : source.Transfer edge p next false) :
    next.resourceExhausted = false := by
  obtain ⟨_, _, _, evaluated, _, _, wrote⟩ := transfer
  exact (paramOutcomePoint wrote).2.2.2.2.2.trans
    ((Memory.readOperands_frame evaluated).resourceExhausted.trans running)

private theorem planEdgeBatch {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {p q ps tested loaded : Runtime slice profile} {edge rho}
    (stacked : StackedInstructionPoint source ssa (continuation := CheckedContinuation source ssa program) rho p q)
    (sourceFrame : ps.frame = p.frame) (sourceCallers : ps.callers = p.callers) (targetCallers : tested.callers = q.callers)
    (loadedRunning : loaded.resourceExhausted = false)
    (normalStep : ∀ next, source.Transfer edge ps next false →
      (Memory.Execution (language := sliceLanguage slice)).step source p next ∧ next.resourceExhausted = false)
    (failedStep : ∀ next, source.Transfer edge ps next true →
      (Memory.Execution (language := sliceLanguage slice)).step source p {p with resourceExhausted := true})
    (batch : (∃ next, source.Transfer edge ps next false ∧
      EdgeArrival source ssa p.frame (program.witnessOf p.frame) ps tested next loaded) ∨
      ((∃ done mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded done mode) ∧
        ∀ done actualMode, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded done actualMode →
          ∃ next, source.Transfer edge ps next actualMode ∧
            (actualMode = false → EdgeArrival source ssa p.frame (program.witnessOf p.frame) ps tested next done))) :
    ProgramPlan source ssa program 0 p loaded := by
  have rebase {next arrived}
      (position : EdgeDestination source p.frame (program.witnessOf p.frame) ps tested next arrived) :
      EdgeDestination source p.frame (program.witnessOf p.frame) p q next arrived :=
    ⟨position.sourceFrame.trans sourceFrame, position.sourceHead, position.sourcePC, position.image,
      position.targetPC, position.sourceCallers.trans sourceCallers, position.targetCallers.trans targetCallers,
      position.declared, position.bindings⟩
  rcases batch with ⟨next, jumped, head⟩ | ⟨progress, reflect⟩
  · obtain ⟨targetNext, forwarded, unique, active, coverage, destination⟩ := head
    refine .paired ⟨targetNext, hostedOfNormal loadedRunning forwarded⟩ (fun actual step => ?_)
    cases hostedUnique loadedRunning unique step
    exact ⟨next, (normalStep _ jumped).1, .segment ((rebase destination).segmentPoint stacked active coverage)
      (normalStep _ jumped).2 (normalOutcome_running loadedRunning forwarded)⟩
  · refine .paired ?_ ?_
    · obtain ⟨after, mode, step⟩ := progress
      cases mode with
      | false => exact ⟨after, hostedOfNormal loadedRunning step⟩
      | true => exact ⟨_, (exhaustedOutcome_hosted loadedRunning step).1⟩
    · intro actual step
      rcases hostedCases loadedRunning step with ⟨live, batch⟩ | ⟨rfl, failed, batch⟩
      · obtain ⟨next, moved, onward⟩ := reflect actual false batch
        obtain ⟨arrived, forwarded, only, active, coverage, position⟩ := onward rfl
        exact ⟨next, (normalStep _ moved).1, .receiving ((rebase position).segmentPoint stacked active coverage)
          (normalStep _ moved).2 live forwarded only⟩
      · obtain ⟨next, failedSource, _⟩ := reflect failed true batch
        exact ⟨_, failedStep next failedSource, .exhausted rfl rfl⟩

/-- The checked jump first captures its slots and loads, then pairs at the
actual physical batch or, for an empty batch, the receiving jump. -/
theorem SegmentPoint.planJump {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {edge}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .jump edge)
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨_, _, stored, _, suffix, lookup, fetched, _, pc, rename, stacked⟩ := point.terminator found endPC
  obtain ⟨_, tick⟩ := sourceControlProgress found endPC sourceRunning (.inl ⟨edge, ending⟩) safe reached
  obtain ⟨template, mode, raw⟩ := (Memory.execution_step_iff.mp tick).exists_outcome
  have control := raw.terminatorAt found (List.getElem?_eq_none (Nat.le_of_eq endPC.symm))
  rw [ending] at control rename
  cases matchEnd : stored.ending with
  | jump target =>
    rw [matchEnd] at rename
    obtain ⟨rfl, checked⟩ := rename
    have targetPC : q.instruction = stored.body.length := pc
    have frame := stacked.active.frame.symm
    have transfer : source.Transfer edge p template mode := control
    have replay := SSARenaming.EdgeRenames.runJumpGlueOperands checked stacked.handoff formed lookup reached frame
      found endPC ending fetched targetPC matchEnd stacked.declared stacked.active stacked.coverage transfer
    have normalStep {next} (moving : source.Transfer edge p next false) :
        (Memory.Execution (language := sliceLanguage slice)).step source p next := by
      apply hostedControl sourceRunning (transferRunning sourceRunning moving) found endPC
      rw [ending]
      exact moving
    obtain ⟨arrived, loaded, count, entry, ⟨schedule⟩, batch⟩ :=
      GlueReplay.reflectTransfer replay rfl stacked.handoff lookup formed
        (fun _ moving => Concrete.Memory.finite_next reached (normalStep moving)) transfer
    have arrivedRunning := normalOutcome_running targetRunning entry
    have liveAt (j : Nat) (within : j ≤ count) : (schedule.checkpoint j).resourceExhausted = false := by
      induction j with
      | zero => exact schedule.first.symm ▸ arrivedRunning
      | succ j ih =>
        exact normalOutcome_running (ih (Nat.le_of_succ_le within)) (schedule.tick j (Nat.lt_of_succ_le within))
    have loadedRunning := schedule.last ▸ liveAt count (Nat.le_refl _)
    have tail : ProgramPlan source ssa program 0 p loaded :=
      planEdgeBatch stacked rfl rfl rfl loadedRunning
        (fun _ moving => ⟨normalStep moving, transferRunning sourceRunning moving⟩)
        (fun next moving => by
          apply exhaustedControl (next := next) sourceRunning found endPC
          rw [ending]
          exact moving) batch
    obtain ⟨ticks, interval⟩ := schedule.prependPlan arrivedRunning tail
    have unique : ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome q actual mode →
        mode = false ∧ actual = arrived :=
      fun _ _ step => registerControl_unique (frame.symm ▸ lookup) fetched targetPC
        (.inl ⟨target, matchEnd⟩) entry step
    exact ⟨ticks + 1, .targetOnly (hostedOfNormal targetRunning entry)
      (fun _ step => hostedUnique targetRunning unique step) interval⟩
  | branch _ _ _ | ret _ | trap _ _ | invalid =>
    rw [matchEnd] at rename
    exact False.elim rename

private theorem returnRunning {source : EarlyMem slice profile}
    {p next : Runtime slice profile} {operand}
    (ret : source.Return operand p next false) : next.resourceExhausted = false := by
  obtain ⟨_, _, _, _, _, _, _, _, _, wrote⟩ := ret
  exact (paramOutcomePoint wrote).2.2.2.2.2

private theorem resultOfNoStep {source : EarlyMem slice profile} {p : Runtime slice profile}
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (noStep : ∀ next, ¬ (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    ∃ o, (Memory.Execution (language := sliceLanguage slice)).result source p o := by
  classical
  apply Classical.byContradiction
  intro absent
  exact safe p ⟨reached, noStep, fun o done => absent ⟨o, done⟩⟩

private theorem callerReturnProgress {source : EarlyMem slice profile} {p : Runtime slice profile}
    {block : EarlyMemBlock slice} {operand}
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .ret operand) (running : p.resourceExhausted = false)
    (callers : p.callers ≠ [])
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ next mode, source.Return operand p next mode := by
  classical
  by_cases hasStep : ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next
  · obtain ⟨_, step⟩ := hasStep
    obtain ⟨next, mode, raw⟩ := (Memory.execution_step_iff.mp step).exists_outcome
    have outcome := raw.terminatorAt found (List.getElem?_eq_none (Nat.le_of_eq endPC.symm))
    rw [ending] at outcome
    exact ⟨next, mode, outcome⟩
  · obtain ⟨o, done⟩ := resultOfNoStep safe reached (fun next step => hasStep ⟨next, step⟩)
    obtain ⟨_, observation, _⟩ := Option.bind_eq_some_iff.mp (Memory.execution_result_iff.mp done)
    cases stack : p.callers with
    | nil => exact (callers stack).elim
    | cons caller rest =>
      have impossible :=
        (Memory.terminalObservation_of_nonEntry_ret running found endPC ending stack).symm.trans observation
      cases impossible

/-- A return to a suspended caller pairs at the actual destination
outcome, then restores the checked caller suffix. -/
theorem SegmentPoint.planCallerReturn {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {operand}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .ret operand) (callers : p.callers ≠ [])
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨next, mode, ret⟩ := callerReturnProgress found endPC ending sourceRunning callers safe reached
  obtain ⟨_, _, stored, _, suffix, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
  rw [ending] at rename
  have hosted {after} (returned : source.Return operand p after false) :
      (Memory.Execution (language := sliceLanguage slice)).step source p after := by
    apply hostedControl sourceRunning (returnRunning returned) found endPC
    rw [ending]
    exact returned
  have rollback {after} (returned : source.Return operand p after true) :
      (Memory.Execution (language := sliceLanguage slice)).step source p {p with resourceExhausted := true} := by
    apply exhaustedControl (next := after) sourceRunning found endPC
    rw [ending]
    exact returned
  cases operand with
  | none =>
    obtain ⟨rfl, targetNext, tick, ⟨after, aligned, restored⟩, only⟩ :=
      TermRenames.voidReturn rename lookup fetched pc stacked.active.frame.symm stacked reached ret
    refine ⟨0, .paired ⟨targetNext, hostedOfNormal targetRunning tick⟩ ?_⟩
    intro actual tick'
    cases hostedUnique targetRunning only tick'
    exact ⟨next, hosted ret, .segment (restored next targetNext rfl rfl rfl rfl rfl aligned)
      (returnRunning ret) (normalOutcome_running targetRunning tick)⟩
  | some operand =>
    obtain ⟨ty, read⟩ := operand
    cases targetEnding : stored.ending with
    | ret value =>
      cases value with
      | none => rw [targetEnding] at rename; cases rename
      | some value =>
        obtain ⟨targetTy, register⟩ := value
        rw [targetEnding] at rename
        have same : targetTy = ty := by obtain ⟨same, _⟩ := rename; exact same
        subst targetTy
        obtain ⟨final, targetNext, _, raw, _, ⟨schedule⟩, reflect⟩ :=
          TermRenames.valueReturn rename formed lookup fetched targetEnding interval pc
            stacked.active.frame.symm stacked reached ret
        have liveAt {j} (within : j ≤ suffix.length) : (schedule.checkpoint j).resourceExhausted = false := by
          induction j with
          | zero => exact schedule.first.symm ▸ targetRunning
          | succ j ih =>
            exact normalOutcome_running (ih (Nat.le_of_succ_le within)) (schedule.tick j (Nat.lt_of_succ_le within))
        have live := schedule.last ▸ liveAt (Nat.le_refl _)
        have last : ProgramPlan source ssa program 0 p final := by
          refine .paired ?_ ?_
          · cases mode with
            | false => exact ⟨targetNext, hostedOfNormal live raw⟩
            | true => exact ⟨_, (exhaustedOutcome_hosted live raw).1⟩
          · intro actual tick
            rcases hostedCases live tick with ⟨normal, returned⟩ | ⟨rfl, failed, returned⟩
            · obtain ⟨sourceNext, moved, resume⟩ := reflect actual false returned
              obtain ⟨after, active, checked⟩ := resume rfl
              exact ⟨sourceNext, hosted moved, .segment (checked sourceNext actual rfl rfl rfl rfl rfl active)
                (returnRunning moved) normal⟩
            · obtain ⟨sourceNext, moved, _⟩ := reflect failed true returned
              exact ⟨_, rollback moved, .exhausted rfl rfl⟩
        exact schedule.prependPlan targetRunning last
    | jump _ | branch _ _ _ | trap _ _ | invalid =>
      rw [targetEnding] at rename
      cases rename

/-- A checked two-destination addition pairs after its operand loads. -/
theorem SegmentPoint.planCheckedAdd {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin t dst flag lhs rhs}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .addWithOverflow t dst flag lhs rhs⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨scheduled⟩ := point.prepareCheckedAdd found fetched formed sourceRunning safe reached
  have liveAt {j} (within : j ≤ scheduled.count) :
      (scheduled.plan.checkpoint j).resourceExhausted = false := by
    induction j with
    | zero => exact scheduled.plan.first.symm ▸ targetRunning
    | succ j ih =>
      exact normalOutcome_running (ih (Nat.le_of_succ_le within))
        (scheduled.plan.tick j (Nat.lt_of_succ_le within))
  have live : scheduled.loaded.resourceExhausted = false := scheduled.plan.last ▸ liveAt (Nat.le_refl _)
  have tail : ProgramPlan source ssa program 0 p scheduled.loaded := by
    refine .paired ⟨scheduled.targetNext, hostedOfNormal live scheduled.operation⟩ ?_
    intro actual tick
    cases hostedUnique live scheduled.unique tick
    exact ⟨scheduled.sourceNext, scheduled.sourceStep, .segment scheduled.resumed scheduled.sourceRunning
      (normalOutcome_running live scheduled.operation)⟩
  exact scheduled.plan.prependPlan targetRunning tail

/-- Reflect the actual branch test, then run the selected edge's ranked
capture and physical parameter phases. -/
theorem SegmentPoint.planBranch {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {read yes no}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .branch read yes no)
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨_, _, stored, _, suffix, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
  obtain ⟨_, tick⟩ := sourceControlProgress found endPC sourceRunning (.inr ⟨read, yes, no, ending⟩) safe reached
  obtain ⟨template, mode, raw⟩ := (Memory.execution_step_iff.mp tick).exists_outcome
  have control := raw.terminatorAt found (List.getElem?_eq_none (Nat.le_of_eq endPC.symm))
  rw [ending] at control
  have exactRename := rename
  rw [ending] at rename
  cases matchEnd : stored.ending with
  | branch test yes' no' =>
    obtain ⟨final, tested, flag, _, value, _, ⟨tests⟩, frame, label, atEnd, evaluated, choice,
      checkedFrame, testedFrame, sourceCallers, targetCallers, transfer, glue⟩ :=
      TermRenames.branchReplay exactRename stacked.handoff formed lookup reached found endPC ending
        fetched matchEnd interval pc stacked.active.frame.symm stacked.declared stacked.active stacked.coverage control
    have afterTest := (Memory.readValue_frame evaluated).resourceExhausted.trans sourceRunning
    have normalStep {next} (moving : source.Transfer (if flag then yes else no) tested next false) :
        (Memory.Execution (language := sliceLanguage slice)).step source p next :=
      hostedControl sourceRunning (transferRunning afterTest moving) found endPC
        (ending.symm ▸ ⟨value, tested, flag, evaluated, choice, moving⟩)
    obtain ⟨arrived, loaded, count, branch, ⟨schedule⟩, batch⟩ :=
      GlueReplay.reflectTransfer glue checkedFrame stacked.handoff lookup formed
        (fun _ moving => Concrete.Memory.finite_next reached (normalStep moving)) transfer
    have testLiveAt {j} (within : j ≤ suffix.length) : (tests.checkpoint j).resourceExhausted = false := by
      induction j with
      | zero => exact tests.first.symm ▸ targetRunning
      | succ j ih => exact normalOutcome_running (ih (Nat.le_of_succ_le within)) (tests.tick j (Nat.lt_of_succ_le within))
    have finalRunning := tests.last ▸ testLiveAt (Nat.le_refl _)
    have arrivedRunning := normalOutcome_running finalRunning branch
    have loadLiveAt {j} (within : j ≤ count) : (schedule.checkpoint j).resourceExhausted = false := by
      induction j with
      | zero => exact schedule.first.symm ▸ arrivedRunning
      | succ j ih => exact normalOutcome_running (ih (Nat.le_of_succ_le within)) (schedule.tick j (Nat.lt_of_succ_le within))
    have loadedRunning := schedule.last ▸ loadLiveAt (Nat.le_refl _)
    have tail : ProgramPlan source ssa program 0 p loaded :=
      planEdgeBatch stacked testedFrame sourceCallers targetCallers loadedRunning
        (fun _ moving => ⟨normalStep moving, transferRunning afterTest moving⟩)
        (fun next moving => by
          apply exhaustedControl (next := next) sourceRunning found endPC
          rw [ending]
          exact ⟨value, tested, flag, evaluated, choice, moving⟩) batch
    obtain ⟨ticks, interval⟩ := schedule.prependPlan arrivedRunning tail
    have branchOnly : ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome final actual mode →
        mode = false ∧ actual = arrived :=
      fun _ _ step => registerControl_unique (frame.symm ▸ lookup) (label.symm ▸ fetched) atEnd
        (.inr ⟨test, yes', no', matchEnd⟩) branch step
    exact tests.prependPlan targetRunning (n := ticks + 1)
      (.targetOnly (hostedOfNormal finalRunning branch) (fun _ step => hostedUnique finalRunning branchOnly step) interval)
  | jump _ | ret _ | trap _ _ | invalid =>
    rw [matchEnd] at rename
    exact False.elim rename

/-- A checked trap terminator has the same hosted diagnostic in both
executions. Source safety ensures the terminal observation is defined. -/
theorem SegmentPoint.planTrap {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {kind origin}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .trap kind origin)
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  have noStep : ∀ next, ¬ (Memory.Execution (language := sliceLanguage slice)).step source p next := by
    intro next tick
    obtain ⟨_, _, outcome⟩ := (Memory.execution_step_iff.mp tick).exists_outcome
    have raw := outcome.terminatorAt found (List.getElem?_eq_none (Nat.le_of_eq endPC.symm))
    rw [ending] at raw
    exact raw
  obtain ⟨o, done⟩ := resultOfNoStep safe reached noStep
  have same := point.reflectTrap found endPC ending static sourceRunning targetRunning
  exact ⟨0, plannedResult done (SSA.execution_result_iff.mpr (same.symm.trans (Memory.execution_result_iff.mp done)))⟩

private theorem SegmentPoint.noInvalid {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .invalid) : False := by
  obtain ⟨_, _, stored, _, _, _, _, _, _, rename, _⟩ := point.terminator found endPC
  rw [ending] at rename
  cases image : stored.ending <;> rw [image] at rename <;> exact rename

/-- Reflect an actual physical start, including the reservation that
refuses without committing a new lifetime. -/
theorem SegmentPoint.planBegin {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin root}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (kept : ¬ ErasedInstruction source p)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    (∃ actual, (SSA.Execution (language := sliceLanguage slice)).step ssa q actual) ∧
    (∀ actual, (SSA.Execution (language := sliceLanguage slice)).step ssa q actual →
      ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
        ProgramBoundary source ssa program next actual) := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨_, _, _, _, checked, stacked, rename, _, image, _⟩ | ⟨_, _, _, _, impossible⟩
  · cases rename with
    | beginVirtual virtual => exact (kept (.begin found fetched virtual)).elim
    | beginMaterialized cls =>
      obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, body⟩ := image
      have id := eq_of_beq (Array.find?_some
        (p := fun b : Register.EarlySSABlock slice => b.id == q.block) targetAt)
      have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
          (.located origin (.beginLifetime root)) :=
        StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
      have tracked := show ∃ ty, source.rootType p.frame root = some ty ∧
        source.classAt p.frame root = some .materialized from ⟨checked.1.choose, checked.1.choose_spec, cls⟩
      have atTick := fun {next mode} => atOp.atOperation (next := next) (exhausting := mode)
        stacked.active.frame.symm id.symm pc
      refine ⟨?_, ?_⟩
      · obtain ⟨_, mode, raw⟩ :=
          instructionOutcome_of_safe safe reached sourceRunning found fetched rfl
        cases mode with
        | false =>
          obtain ⟨opened, began, _⟩ := raw
          obtain ⟨next, actual, _⟩ := stacked.active.afterMaterializedBegin tracked began
          exact ⟨next.advance, hostedOfNormal targetRunning (atTick.mpr ⟨next, actual, rfl⟩)⟩
        | true =>
          have refused := (stacked.active.materializedBeginExhausted_iff tracked).mp raw
          exact ⟨_, (exhaustedOutcome_hosted targetRunning ((atTick (next := q)).mpr refused)).1⟩
      · intro actual tick
        rcases hostedCases targetRunning tick with ⟨live, raw⟩ | ⟨rfl, intermediate, raw⟩
        · obtain ⟨next, moved, running, advanced⟩ :=
            point.reflectMaterializedBegin found fetched cls sourceRunning raw
          exact ⟨next, moved, .segment advanced running live⟩
        · have refusal := (stacked.active.materializedBeginExhausted_iff tracked).mpr (atTick.mp raw)
          exact ⟨_, exhaustedInstruction (intermediate := p) sourceRunning found fetched refusal,
            .exhausted rfl rfl⟩
  · cases impossible

/-- Ending a materialized lifetime is deterministic in the target and
releases the same physical backing in the source. -/
theorem SegmentPoint.planEnd {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin root}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (kept : ¬ ErasedInstruction source p)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    (∃ actual, (SSA.Execution (language := sliceLanguage slice)).step ssa q actual) ∧
    (∀ actual, (SSA.Execution (language := sliceLanguage slice)).step ssa q actual →
      ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
        ProgramBoundary source ssa program next actual) := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨_, _, _, _, checked, stacked, rename, _, image, _⟩ | ⟨_, _, _, _, impossible⟩
  · cases rename with
    | endVirtual virtual => exact (kept (.release found fetched virtual)).elim
    | endMaterialized cls =>
      obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, body⟩ := image
      have id := eq_of_beq (Array.find?_some
        (p := fun b : Register.EarlySSABlock slice => b.id == q.block) targetAt)
      have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
          (.located origin (.endLifetime root)) :=
        StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
      have atTick := fun {next mode} => atOp.atOperation (next := next) (exhausting := mode)
        stacked.active.frame.symm id.symm pc
      have tracked := show ∃ ty, source.rootType p.frame root = some ty ∧
        source.classAt p.frame root = some .materialized from ⟨checked.1.choose, checked.1.choose_spec, cls⟩
      refine ⟨?_, ?_⟩
      · obtain ⟨_, mode, raw⟩ :=
          instructionOutcome_of_safe safe reached sourceRunning found fetched rfl
        cases mode with
        | false =>
          obtain ⟨ended, released, _⟩ := raw
          obtain ⟨next, actual, _⟩ := stacked.active.afterMaterializedEnd tracked released
          exact ⟨next.advance, hostedOfNormal targetRunning (atTick.mpr ⟨next, actual, rfl⟩)⟩
        | true => exact raw.elim
      · intro actual tick
        rcases hostedCases targetRunning tick with ⟨live, raw⟩ | ⟨_, intermediate, raw⟩
        · obtain ⟨next, moved, running, advanced⟩ :=
            point.reflectMaterializedEnd found fetched cls sourceRunning reached raw
          exact ⟨next, moved, .segment advanced running live⟩
        · exact (atTick.mp raw).elim
  · cases impossible

/-- The entry return performs the checked operand loads and exposes the
same hosted result without stepping the source past its return. -/
theorem SegmentPoint.planEntryReturn {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {operand}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (endPC : p.instruction = block.body.length)
    (ending : block.ending = .ret operand) (empty : p.callers = [])
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨observation, observed⟩ := sourceObservation_of_returnProgress safe reached
    (sourceReturnDoesNotStep sourceRunning empty found endPC ending)
  cases operand with
  | none =>
    change source.terminalObservation p = some observation at observed
    have absent : block.body[p.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq endPC.symm)
    unfold Memory.terminalObservation at observed
    rw [sourceRunning, found] at observed
    simp only [Bool.false_eq_true, ite_false, bind, Option.bind] at observed
    split at observed
    · rename_i op actual
      cases actual.symm.trans absent
    · rw [endPC] at observed
      rw [ending] at observed
      split at observed <;> cases observed
  | some operand =>
    obtain ⟨ty, read⟩ := operand
    obtain ⟨_, _, stored, _, _, lookup, fetched, interval, pc, rename, stacked⟩ := point.terminator found endPC
    rw [ending] at rename
    cases targetEnding : stored.ending with
    | ret value =>
      cases value with
      | none => rw [targetEnding] at rename; cases rename
      | some value =>
        obtain ⟨targetTy, register⟩ := value
        rw [targetEnding] at rename
        have same : targetTy = ty := by obtain ⟨same, _⟩ := rename; exact same
        subst targetTy
        obtain ⟨final, _, observedTarget, ⟨schedule⟩, status, rfl⟩ :=
          TermRenames.entryReturnObservation rename formed static lookup found endPC ending fetched
            targetEnding interval pc stacked.active.frame.symm stacked sourceRunning targetRunning observed
        let view := ssa.regView (language := sliceLanguage slice)
        have targetHosted : view.hostedResult final = some (.returned status ByteArray.empty) :=
          congrArg (fun raw => hostedOf view.metaView.project raw (view.trapOrigin final)) observedTarget
        have sourceDone := Memory.execution_result_iff.mpr
          (hosted_of_returnObservation found endPC ending sourceRunning
            (observed.trans observedTarget.symm) targetHosted)
        have targetDone := SSA.execution_result_iff.mpr targetHosted
        exact schedule.prependPlan targetRunning (n := 0) (plannedResult sourceDone targetDone)
    | jump _ | branch _ _ _ | trap _ _ | invalid =>
      rw [targetEnding] at rename
      cases rename

/-- A safe slice destructure has no fields to project. Both executions
consume its checked aggregate read and advance with an empty write batch. -/
theorem SegmentPoint.planDestructure {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin ty bindings}
    {src : MemoryPlace EarlyTy ty}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .destructure src bindings⟩)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨next, mode, raw⟩ := instructionOutcome_of_safe safe reached sourceRunning found fetched rfl
  have empty : bindings = [] := Classical.byContradiction fun nonempty => slice_destructure_no_step nonempty raw
  subst bindings
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, _, _, stacked, renamed, _, image, resume⟩ | ⟨_, _, _, _, impossible⟩
  · obtain ⟨aggregate, dests, middle, rfl, aggregateRename, destinations⟩ := renamed.destructureParts
    obtain ⟨rfl, rfl⟩ := destinations.noDestinations
    obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, body⟩ := image
    have id := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
        (.located origin (.destructure aggregate [])) := StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
    have atTick := fun {next mode} => atOp.atOperation (next := next) (exhausting := mode)
      stacked.active.frame.symm id.symm pc
    obtain ⟨value, ps, values, written, evaluated, valid, projected, batch, rfl⟩ := raw
    change some [] = some values at projected
    cases Option.some.inj projected
    have emptyBatch := Memory.ParamOutcome.empty batch
    have sameState := emptyBatch.1
    have normalMode := emptyBatch.2
    subst mode written
    have sameEnv := aggregateRename.environment (stacked.declared.copy stacked.handoff)
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
    obtain ⟨read, ran, active⟩ := stacked.active.replayAggregate aggregateRename
      (stacked.declared.copy stacked.handoff) (.instOperand p.frame block.id p.instruction 0) evaluated
    have normal : view.StepOutcome q read.advance false :=
      atTick.mpr ⟨value, read, [], read, ran, stacked.active.metadata.declarations ▸ valid, rfl, .nil _, rfl⟩
    have pFields := Memory.readValue_frame evaluated
    have qFields := Memory.readValue_frame ran
    have available := stacked.coverage.afterRead ran
    have sourceTick := instructionStep_hosted (next := ps.advance) sourceRunning
      (pFields.resourceExhausted.trans sourceRunning) found fetched
      (show source.InstructionStep p ps.advance false (.destructure src []) false from
        ⟨value, ps, [], ps, evaluated, valid, rfl, .nil _, rfl⟩)
    have afterFetch := Memory.blockAt_congr (memory := source) (a := ps.advance) (b := p) pFields.frame pFields.block
    have aligned : StackedInstructionPoint source ssa (continuation := CheckedContinuation source ssa program)
        after ps.advance read.advance :=
      ⟨pFields.frame.symm ▸ active.advanceSource.advanceTarget, pFields.frame.symm ▸ available,
        pFields.frame.symm ▸ sameEnv.symm ▸ stacked.declared, stacked.handoff,
        pFields.callers.symm ▸ qFields.callers.symm ▸ stacked.callers⟩
    have resumed := resume ps.advance read.advance pFields.frame (afterFetch.trans found)
      pFields.block (congrArg (· + 1) pFields.instruction) qFields.block (congrArg (· + 1) qFields.instruction) aligned
    have unique : ∀ actual mode, view.StepOutcome q actual mode → mode = false ∧ actual = read.advance := by
      intro actual mode tick
      obtain ⟨_, _, physical, saved, eval, _, extract, outcome, rfl⟩ := atTick.mp tick
      change some [] = some physical at extract
      cases Option.some.inj extract
      obtain ⟨rfl, rfl⟩ := Memory.ParamOutcome.empty outcome
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (ran.symm.trans eval))
      exact ⟨rfl, rfl⟩
    refine ⟨0, .paired ⟨read.advance, hostedOfNormal targetRunning normal⟩ ?_⟩
    intro actual tick
    cases hostedUnique targetRunning unique tick
    exact ⟨ps.advance, sourceTick, .segment resumed (pFields.resourceExhausted.trans sourceRunning)
      (normalOutcome_running targetRunning normal)⟩
  · cases impossible

private theorem transferStepRunning {source : EarlyMem slice profile} {p next : Runtime slice profile}
    {block : EarlyMemBlock slice} {origin ty bind} {dst : MemoryPlace EarlyTy ty} {read}
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind dst read⟩)
    (running : p.resourceExhausted = false)
    (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    next.resourceExhausted = false := by
  cases failed : next.resourceExhausted with
  | false => rfl
  | true =>
    have outcome := Memory.execution_step_iff.mp step
    unfold Memory.Step at outcome
    simp only [running, failed, Bool.false_eq_true, ite_false, ite_true] at outcome
    obtain ⟨_, _, raw⟩ := outcome
    have impossible := raw.instructionAt found fetched
    cases bind
    · exact impossible.elim
    · obtain ⟨_, _, _, _, impossible, _⟩ := impossible
      exact impossible.elim

theorem SegmentPoint.planTransfer {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin ty bind}
    {dst : MemoryPlace EarlyTy ty} {read}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind dst read⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (nonerased : ¬ ErasedInstruction source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨first, tick, unique⟩ := point.transferProgress found fetched sourceRunning safe reached formed nonerased
  have started := hostedOfNormal targetRunning tick
  have firstRunning := normalOutcome_running targetRunning tick
  rcases point.decideTransfer found fetched sourceRunning safe reached formed nonerased tick with
    ⟨next, sourceStep, aligned⟩ | ⟨_, _, _, _, _, _, _, located, load⟩
  · refine ⟨0, .paired ⟨first, started⟩ ?_⟩
    intro actual actualTick
    cases hostedUnique targetRunning unique actualTick
    exact ⟨next, sourceStep, .segment aligned (transferStepRunning found fetched sourceRunning sourceStep) firstRunning⟩
  · obtain ⟨next, finish, sourceStep, assignment, aligned, _, finalOnly⟩ :=
      point.loadedAssignmentReady located load sourceRunning safe reached formed tick
    refine ⟨1, .targetOnly started (fun _ actual => hostedUnique targetRunning unique actual)
      (.paired ⟨finish, hostedOfNormal firstRunning assignment⟩ ?_)⟩
    intro actual actualTick
    cases hostedUnique firstRunning finalOnly actualTick
    exact ⟨next, sourceStep, .segment aligned (transferStepRunning located load sourceRunning sourceStep)
      (normalOutcome_running firstRunning assignment)⟩

private theorem OperandSchedule.finishRunning
    {view : RegView (sliceLoweringLanguage slice) profile} {start finish : Runtime slice profile} {count}
    (schedule : OperandSchedule view start finish count) (running : start.resourceExhausted = false) :
    finish.resourceExhausted = false := by
  have live {j} (within : j ≤ count) : (schedule.checkpoint j).resourceExhausted = false := by
    induction j with
    | zero => exact schedule.first.symm ▸ running
    | succ j ih =>
      exact normalOutcome_running (ih (Nat.le_of_succ_le within)) (schedule.tick j (Nat.lt_of_succ_le within))
  exact schedule.last ▸ live (Nat.le_refl _)

private theorem operationTrap_noStep {source : EarlyMem slice profile} {p : Runtime slice profile}
    {block : EarlyMemBlock slice} {origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty} {kind}
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩)
    (trap : source.instructionTrap p (.op dst op args checks addresses) = some kind)
    (next : Runtime slice profile) (step : (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    False := by
  obtain ⟨_, _, raw⟩ := (Memory.execution_step_iff.mp step).exists_outcome
  obtain ⟨_, _, _, _, _, _, _, read, normal, _⟩ := raw.instructionAt found fetched
  have absent := (congrArg (fun result => result.bind
    (fun out => Memory.firstTrap (language := sliceLanguage slice) (.operator opcode) out.1 checks)) read).trans normal
  have impossible := absent.symm.trans trap
  cases impossible

theorem SegmentPoint.planOrdinaryOperation {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {origin opcode types ty checks addresses}
    {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩)
    (ordinary : ¬ (MemoryInst.op dst op args checks addresses).HasResidualAdd)
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, _, checked, stacked, rename, fresh, image, resume⟩ | ⟨t, dst, lhs, rhs, residual⟩
  · obtain ⟨afterReads, loads, operands, dest, argRename, destRename, shape⟩ :
        ∃ (afterReads : Register.Env slice) (loads : Register.Body slice) (operands : Args (SSARead EarlyTy (sliceLoweringLanguage slice).literal) types)
          (dest : SSADest EarlyTy ty),
          ArgsRename (language := sliceLanguage slice) (.instOperand p.frame block.id p.instruction) 0
            before args loads operands afterReads ∧ DestRenames (language := sliceLanguage slice) afterReads dst dest after ∧
          ops = loads ++ [.located origin (.op dest op operands checks (addresses.map fun arg => ⟨arg.1, arg.2.logical⟩))] := by
      cases rename with
      | operation _ args dest => exact ⟨_, _, _, _, args, dest, rfl⟩
    subst ops
    obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, body⟩ := image
    have id := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have atOp := StoredLoadPrefix.ofBody lookup (id ▸ targetAt) body
    have startPC : q.instruction = prelude.length + loads.length - loads.length := by omega
    cases trapped : source.instructionTrap p (.op dst op args checks addresses) with
    | none =>
      obtain ⟨next, step⟩ := operation_steppable_of_safe safe reached sourceRunning found fetched trapped
      obtain ⟨final, targetNext, _, ⟨schedule⟩, tick, aligned, position, unique⟩ :=
        atOp.operation argRename destRename fresh checked formed stacked.active.frame.symm id.symm startPC stacked step
      have live := schedule.finishRunning targetRunning
      have running := position.sourceRunning.trans sourceRunning
      have afterFetch := Memory.blockAt_congr (memory := source) position.sourceFrame position.sourceBlock
      have count : (List.append loads [(.located origin (.op dest op operands checks
          (addresses.map fun (arg : Sigma (MemoryPlace EarlyTy)) => ⟨arg.1, arg.2.logical⟩)) :
          SSAOp (sliceLoweringLanguage slice))]).length = loads.length + 1 :=
        List.length_append
      have resumed := resume next targetNext position.sourceFrame (afterFetch.trans found) position.sourceBlock
        position.sourcePC position.targetBlock (position.targetPC.trans (congrArg (q.instruction + ·) count.symm)) aligned
      have tail : ProgramPlan source ssa program 0 p final := by
        refine .paired ⟨targetNext, hostedOfNormal live tick⟩ ?_
        intro actual actualTick
        cases hostedUnique live unique actualTick
        exact ⟨next, instructionStep_hosted sourceRunning running found fetched step,
          .segment resumed running (normalOutcome_running live tick)⟩
      exact schedule.prependPlan targetRunning tail
    | some kind =>
      obtain ⟨final, _, ⟨schedule⟩, result, targetOrigin⟩ :=
        atOp.operationTrap argRename fresh checked formed static found fetched stacked.active.frame.symm
          id.symm startPC sourceRunning targetRunning stacked trapped
      have same := hostedAgreement static.header.1.symm result
        ((sourceTrapOrigin_atOperation found fetched).trans targetOrigin.symm)
      obtain ⟨o, done⟩ := resultOfNoStep safe reached (operationTrap_noStep found fetched trapped)
      exact schedule.prependPlan targetRunning (n := 0) (plannedResult done
        (SSA.execution_result_iff.mpr (same.symm.trans (Memory.execution_result_iff.mp done))))
  · exact (ordinary residual.hasResidualAdd).elim

/-- The remaining cases are dispatched at a reached, non-erased
instruction boundary. Entry and receiving jumps use the same dispatcher
after their certified target-only tick. -/
def SegmentPlans (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) : Prop :=
  ∀ p q, (Memory.Execution (language := sliceLanguage slice)).finite source p →
    (SSA.Execution (language := sliceLanguage slice)).finite ssa q →
    SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q →
    p.resourceExhausted = false → q.resourceExhausted = false → ¬ ErasedInstruction source p →
    ∃ ticks, ProgramPlan source ssa program ticks p q

private theorem SegmentPlans.prepare {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} (segments : SegmentPlans source ssa program)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    {p q : Runtime slice profile}
    (rp : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (rq : (SSA.Execution (language := sliceLanguage slice)).finite ssa q)
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  classical
  generalize rankEq : sourceSegmentRank source p = rank
  induction rank using Nat.strongRecOn generalizing p with
  | ind rank ih =>
    by_cases erased : ErasedInstruction source p
    · obtain ⟨next, step, advanced, live, less⟩ := point.eraseOnce sourceRunning safe rp erased
      obtain ⟨ticks, tail⟩ :=
        ih _ (rankEq ▸ less) (Concrete.Memory.finite_next rp step) advanced live rfl
      exact ⟨ticks, .sourceOnly step less tail⟩
    · exact segments p q rp rq point sourceRunning targetRunning erased

private theorem residualTrap_noStep {source : EarlyMem slice profile} {p : Runtime slice profile}
    {block : EarlyMemBlock slice} {inst t dst l r kind}
    (shape : inst.instruction.ResidualPlainAdd t dst l r)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some inst)
    (trap : source.instructionTrap p inst.instruction = some kind)
    (next : Runtime slice profile) :
    ¬ (Memory.Execution (language := sliceLanguage slice)).step source p next := by
  obtain ⟨origin, instruction⟩ := inst
  cases shape
  exact operationTrap_noStep found fetched trap next

private theorem SegmentPoint.planResidual {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : Runtime slice profile} {block : EarlyMemBlock slice} {inst}
    (point : SegmentPoint source ssa program (continuation := CheckedContinuation source ssa program) p q)
    (found : source.blockAt p = some block) (fetched : block.body[p.instruction]? = some inst)
    (residual : inst.instruction.HasResidualAdd)
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ ticks, ProgramPlan source ssa program ticks p q := by
  obtain ⟨_, _, _, t, dst, _, _, _, _, _, _, _, _, _, _, cursor⟩ := point.residual found fetched residual
  obtain ⟨loaded, ready, ⟨schedule⟩⟩ := cursor.load formed safe sourceRunning reached
  have loadedRunning := schedule.finishRunning targetRunning
  obtain ⟨guard, add, onlyAdd⟩ := ready.addProgress formed reached
  have guardRunning := normalOutcome_running loadedRunning add
  obtain ⟨finish, branch, onlyBranch⟩ := ready.branchProgress formed add reached
  have finishRunning := normalOutcome_running guardRunning branch
  obtain ⟨_, _, matchBranch⟩ := ready.commit formed safe sourceRunning reached add branch
  rcases matchBranch with ⟨trapped, atTrap⟩ | ⟨successor, targetNext, sourceStep, sourceLive, assignment, resumed⟩
  · obtain ⟨_, _, _, _, _, shape, _⟩ := cursor.rename.operands
    obtain ⟨o, done⟩ := resultOfNoStep safe reached (residualTrap_noStep shape found fetched trapped)
    have same := atTrap.reflectHosted static found fetched trapped sourceRunning finishRunning
    exact schedule.prependPlan targetRunning (n := 2)
      (.targetOnly (hostedOfNormal loadedRunning add) (fun _ tick => hostedUnique loadedRunning onlyAdd tick)
        (.targetOnly (hostedOfNormal guardRunning branch) (fun _ tick => hostedUnique guardRunning onlyBranch tick)
          (plannedResult done (SSA.execution_result_iff.mpr (same.symm.trans (Memory.execution_result_iff.mp done))))))
  · have after : ProgramBoundary source ssa program successor finish := by
      cases storage : dst.storage
      · rw [storage] at assignment
        subst targetNext
        exact .segment resumed sourceLive finishRunning
      · rw [storage] at assignment
        exact .receiving resumed sourceLive finishRunning assignment.1 assignment.2
    have last : ProgramPlan source ssa program 0 p guard := by
      refine .paired ⟨finish, hostedOfNormal guardRunning branch⟩ ?_
      intro actual tick
      cases hostedUnique guardRunning onlyBranch tick
      exact ⟨successor, sourceStep, after⟩
    exact schedule.prependPlan targetRunning (n := 1)
      (.targetOnly (hostedOfNormal loadedRunning add) (fun _ tick => hostedUnique loadedRunning onlyAdd tick) last)

private theorem sourceTerminatorCounter {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {source : Memory lang profile} {p : MemoryRegisters language profile}
    {block : MemoryBlock lang}
    (found : source.blockAt p = some block) (absent : block.body[p.instruction]? = none)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := language)) source)
    (reached : (Memory.Execution (language := language)).finite source p) :
    p.instruction = block.body.length := by
  classical
  by_cases equal : p.instruction = block.body.length
  · exact equal
  exfalso
  have noStep : ∀ next, ¬ (Memory.Execution (language := language)).step source p next := by
    intro next tick
    obtain ⟨_, _, raw⟩ := (Memory.execution_step_iff.mp tick).exists_outcome
    obtain ⟨_, lookup, executable⟩ := raw
    cases Option.some.inj (lookup.symm.trans found)
    rw [absent] at executable
    exact equal executable.1
  have result : ∃ o, (Memory.Execution (language := language)).result source p o := by
    apply Classical.byContradiction
    intro absent
    exact safe p ⟨reached, noStep, fun o done => absent ⟨o, done⟩⟩
  obtain ⟨_, done⟩ := result
  obtain ⟨_, observed, _⟩ := Option.bind_eq_some_iff.mp (Memory.execution_result_iff.mp done)
  have none : source.terminalObservation p = none := by
    unfold Memory.terminalObservation
    have past : (p.instruction != block.body.length) = true := by simpa using equal
    rw [running, found]
    simp only [Bool.false_eq_true, ite_false, bind, Option.bind]
    rw [absent, past]
    rfl
  cases none.symm.trans observed

private theorem callDoesNotTrap {source : EarlyMem slice profile} {p : Runtime slice profile} {callee dst args checks} :
    source.instructionTrap p (.call callee dst args checks) = none := by
  change (source.readOperands args p >>= fun result =>
    Memory.firstTrap (language := sliceLanguage slice) (.call callee) result.1 checks) = none
  cases source.readOperands args p with
  | none => rfl
  | some result =>
    change ((checks.find? fun check => check.disposition == .residual && false).map _) = none
    simp

private theorem CheckedRenaming.dispatch
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {witness}
    (checked : CheckedRenaming source ssa witness)
    (static : SimStatic (language := sliceLanguage slice) source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source) :
    SegmentPlans source ssa checked.program := by
  intro p q reached _ point sourceRunning targetRunning nonerased
  obtain ⟨block, _, _, _, _, _, _, _, _, _, _, _, found, _⟩ := point.route
  cases fetched : block.body[p.instruction]? with
  | none =>
    have pc := sourceTerminatorCounter found fetched sourceRunning safe reached
    cases ending : block.ending with
    | invalid => exact (point.noInvalid found pc ending).elim
    | jump edge => exact point.planJump found pc ending static.wf sourceRunning targetRunning safe reached
    | branch test yes no => exact point.planBranch found pc ending static.wf sourceRunning targetRunning safe reached
    | trap kind origin => exact point.planTrap found pc ending checked.static sourceRunning targetRunning safe reached
    | ret operand =>
      by_cases entry : p.callers = []
      · exact point.planEntryReturn found pc ending entry static.wf checked.static sourceRunning targetRunning safe reached
      · exact point.planCallerReturn found pc ending entry static.wf sourceRunning targetRunning safe reached
  | some inst =>
    obtain ⟨origin, instruction⟩ := inst
    cases instruction with
    | beginLifetime root =>
      obtain ⟨progress, reflect⟩ := point.planBegin found fetched sourceRunning targetRunning nonerased safe reached
      exact ⟨0, .paired progress reflect⟩
    | endLifetime root =>
      obtain ⟨progress, reflect⟩ := point.planEnd found fetched sourceRunning targetRunning nonerased safe reached
      exact ⟨0, .paired progress reflect⟩
    | destructure src bindings => exact point.planDestructure found fetched sourceRunning targetRunning safe reached
    | bind dst read => exact point.planTransfer (bind := true) found fetched static.wf sourceRunning targetRunning safe reached nonerased
    | assign dst read => exact point.planTransfer (bind := false) found fetched static.wf sourceRunning targetRunning safe reached nonerased
    | call callee dst args checks =>
      exact point.planCall found fetched (fun _ lookup => checked.entry callee (congrArg Option.isSome lookup))
        static.wf sourceRunning targetRunning safe reached callDoesNotTrap
    | addWithOverflow width dst flag lhs rhs =>
      exact point.planCheckedAdd found fetched static.wf sourceRunning targetRunning safe reached
    | op dst op args checks addresses =>
      by_cases splits : (MemoryInst.op dst op args checks addresses).HasResidualAdd
      · exact point.planResidual found fetched splits static.wf checked.static sourceRunning targetRunning safe reached
      · exact point.planOrdinaryOperation found fetched splits static.wf checked.static sourceRunning targetRunning safe reached

/-- Assemble the program ports from the checked producer witness and the
instruction dispatcher. The same plans decide actual steps, hosted results
and target progress. -/
noncomputable def CheckedRenaming.programRel
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {witness}
    (checked : CheckedRenaming source ssa witness)
    (static : SimStatic (language := sliceLanguage slice) source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source) :
    ProgRel (Memory.Execution (language := sliceLanguage slice)) (SSA.Execution (language := sliceLanguage slice))
      source ssa := by
  have segments := CheckedRenaming.dispatch checked static safe
  refine ProgRel.ofPlans (ProgramBoundary source ssa checked.program) (fun p _ => sourceSegmentRank source p)
    ?_ ?_ ?_ ?_
    (fun _ _ _ _ _ rp rq _ ps qs => runningTrace_agree rp rq ps qs)
  · intro q initial
    change q = (ssa.regView (language := sliceLanguage slice)).entryState at initial
    cases initial
    exact ⟨source.entryState, rfl, .entry⟩
  · intro p q rp rq boundary
    cases boundary with
    | entry =>
      obtain ⟨⟨fn, locals, graph⟩, member, key⟩ := List.mem_map.mp static.handoff.entry_mem
      dsimp only at key
      subst fn
      obtain ⟨_, lookup⟩ := AList.lookup_isSome_of_mem member
      have present : (source.graphAt source.entry).isSome :=
        congrArg (fun result => (result.map Prod.snd).isSome) lookup
      have entry := checked.entry source.entry present
      obtain ⟨arrived, tick, only, retained, _, position, started, empty, active⟩ :=
        entryProloguePositioned checked.static entry safe
      have point := SegmentPoint.atEntry (continuation := CheckedContinuation source ssa checked.program)
        static.handoff entry retained position started empty active
      have step := SSA.execution_step_iff.mpr tick
      have running : arrived.resourceExhausted = false := position.symm ▸ rfl
      obtain ⟨ticks, tail⟩ := segments.prepare safe rp (Concrete.Memory.finite_next rq step) point rfl running
      exact ⟨ticks + 1, .targetOnly step (fun actual tick => only actual (SSA.execution_step_iff.mp tick)) tail⟩
    | segment point sourceRunning targetRunning =>
      exact segments.prepare safe rp rq point sourceRunning targetRunning
    | receiving point sourceRunning targetRunning raw only =>
      have step := hostedOfNormal targetRunning raw
      obtain ⟨ticks, tail⟩ := segments.prepare safe rp (Concrete.Memory.finite_next rq step) point
        sourceRunning (normalOutcome_running targetRunning raw)
      exact ⟨ticks + 1, .targetOnly step (fun _ actual => hostedUnique targetRunning only actual) tail⟩
    | exhausted sourceExhausted targetExhausted =>
      refine ⟨0, plannedResult (source.exhausted_result sourceExhausted) (SSA.execution_result_iff.mpr ?_)⟩
      unfold RegView.hostedResult RegView.terminalObservation
      rw [targetExhausted]
      rfl
  · intro q _ o step result
    have absent := RegView.hostedResult_none_of_step (SSA.execution_step_iff.mp step)
    cases absent.symm.trans (SSA.execution_result_iff.mp result)
  · intro q a b first second
    exact Option.some.inj ((SSA.execution_result_iff.mp first).symm.trans (SSA.execution_result_iff.mp second))

/-- The checked output of the SSA producer backward-refines the source
Memory program, including its hosted results, divergence and safety. -/
theorem ssaRenaming_refines {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (built : buildSSA source = .ok ssa) :
    BehaviorRefinement (Memory.Execution (language := sliceLanguage slice)) (SSA.Execution (language := sliceLanguage slice))
      (Memory.Execution (language := sliceLanguage slice)).result
      (SSA.Execution (language := sliceLanguage slice)).result source ssa := by
  intro safe
  obtain ⟨checked⟩ := buildSSA_renaming built
  exact (CheckedRenaming.programRel checked (buildSSA_simStatic handoff built) safe).refines safe

end Concrete.Memory.SSARenaming
