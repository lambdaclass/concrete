import Concrete.Memory.SSARenamingSim.CheckedAddCursor
import Concrete.Memory.SSARenamingSim.ResidualCursor

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA
open Concrete.Contracts (Steps)
open SSARenamingCheck

variable {slice : Slice} {profile : Profile}

private abbrev Runtime (slice : Slice) (profile : Profile) :=
  MemoryRegisters (sliceLanguage slice) profile

/-- The next source instruction is either at a checked boundary or follows
one register-only jump into the retained target block. -/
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

private theorem EdgeArrival.boundary {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program : CheckedProgramRenaming source ssa} {p q next finished : Runtime slice profile} {rho}
    (stacked : StackedInstructionPoint source ssa (continuation := CheckedContinuation source ssa program) rho p q)
    (arrival : EdgeArrival source ssa p.frame (program.witnessOf p.frame) p q next finished)
    (sourceRunning : next.resourceExhausted = false) (targetRunning : finished.resourceExhausted = false) :
    ProgramBoundary source ssa program next finished := by
  obtain ⟨arrived, tick, only, active, coverage, destination⟩ := arrival
  exact .receiving (destination.segmentPoint stacked active coverage) sourceRunning targetRunning tick only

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
    have tail : ProgramPlan source ssa program 0 p loaded := by
      rcases batch with ⟨next, jumped, head⟩ | ⟨progress, reflect⟩
      · obtain ⟨targetNext, forwarded, unique, active, coverage, destination⟩ := head
        refine .paired ⟨targetNext, hostedOfNormal loadedRunning forwarded⟩ (fun actual step => ?_)
        cases hostedUnique loadedRunning unique step
        exact ⟨next, normalStep jumped, .segment (destination.segmentPoint stacked active coverage)
          (transferRunning sourceRunning jumped) (normalOutcome_running loadedRunning forwarded)⟩
      · refine .paired ?_ ?_
        · obtain ⟨after, mode, step⟩ := progress
          cases mode with
          | false => exact ⟨after, hostedOfNormal loadedRunning step⟩
          | true => exact ⟨_, (exhaustedOutcome_hosted loadedRunning step).1⟩
        · intro actual step
          rcases hostedCases loadedRunning step with ⟨live, batch⟩ | ⟨rfl, failed, batch⟩
          · obtain ⟨next, moved, onward⟩ := reflect actual false batch
            exact ⟨next, normalStep moved, (onward rfl).boundary stacked (transferRunning sourceRunning moved) live⟩
          · obtain ⟨next, failedSource, _⟩ := reflect failed true batch
            have sourceStep := exhaustedControl sourceRunning found endPC
              (show source.ControlStep p next block.ending true from ending.symm ▸ failedSource)
            exact ⟨_, sourceStep, .exhausted rfl rfl⟩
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

/-- Assemble the program ports from the checked producer witness and the
instruction dispatcher. The same plans decide actual steps, hosted results
and target progress. -/
noncomputable def CheckedRenaming.programRel
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {witness}
    (checked : CheckedRenaming source ssa witness)
    (static : SimStatic (language := sliceLanguage slice) source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (segments : SegmentPlans source ssa checked.program) :
    ProgRel (Memory.Execution (language := sliceLanguage slice)) (SSA.Execution (language := sliceLanguage slice))
      source ssa := by
  refine ProgRel.ofPlans (ProgramBoundary source ssa checked.program) (fun p _ => sourceSegmentRank source p)
    ?_ ?_ ?_ ?_
    (fun _ _ _ rp rq ps qs => resultTrace_agree rp rq ps qs)
    (fun _ _ _ _ rp rq ps qs => runningTrace_agree rp rq ps qs)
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
      refine ⟨0, .result (source.exhausted_result sourceExhausted) (SSA.execution_result_iff.mpr ?_)⟩
      unfold RegView.hostedResult RegView.terminalObservation
      rw [targetExhausted]
      rfl
  · intro q _ o step result
    have absent := RegView.hostedResult_none_of_step (SSA.execution_step_iff.mp step)
    cases absent.symm.trans (SSA.execution_result_iff.mp result)
  · intro q a b first second
    exact Option.some.inj ((SSA.execution_result_iff.mp first).symm.trans (SSA.execution_result_iff.mp second))

end Concrete.Memory.SSARenaming
