import ConcreteChecks.KernelRefl
import ConcreteChecks.SSARenaming.Execution
import Concrete.Memory.SSARenamingSim.CheckedAddCursor

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open Concrete.Memory.SSARenamingCheck (CheckedProgramRenaming checkProducerRenaming)
open StageInterfaceControls.EntryReentry (profile low L origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private abbrev flag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨⟨10⟩, []⟩, .virtual⟩
private abbrev sourceAdd : MemoryInst low :=
  .addWithOverflow .u8 (bytePlace 0) flag (literalByte 1) (literalByte 2)

private def input : Mem :=
  { edgeInput with
    functions := [(mainFn, [(⟨0⟩, u8), (⟨10⟩, .scalar .bool)], ⟨⟨0⟩, #[
      ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, .beginLifetime ⟨10⟩⟩,
        ⟨origin, sourceAdd⟩], .ret (some ⟨u8, .copy (bytePlace 0)⟩), []⟩]⟩)]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1)])]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨10⟩, .virtual)])]
    mutableLocals := [] }

private def output : Output :=
  Register.candidate input [(mainFn, [(⟨0⟩, u8)], ⟨⟨1⟩, #[
    ⟨⟨1⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩,
    ⟨⟨0⟩, [], [.located origin (.beginLifetime ⟨0⟩),
      .located origin (.addWithOverflow .u8 (.place (bytePlace 0).logical) (.reg ⟨0⟩)
        (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)),
      .synthetic (.returnVal mainFn ⟨0⟩) (.load .copy (⟨1⟩ : SSAValue EarlyTy u8) (bytePlace 0).logical)],
      .ret (some ⟨u8, .value ⟨1⟩⟩), [origin]⟩]⟩)]

private abbrev target := (output.regView (language := L)).metaView

theorem mixedOverflowAdmitted : edge.inputInvariant input := by
  letI := L.typeDecidableEq
  with_unfolding_all exact (Concrete.Memory.checkHandoff_iff input).mp rfl

theorem mixedOverflowBuilt : buildSSA input = .ok output := by
  have lowered : Register.lowerFunctions input.storage input.functions = .ok output.functions := by
    kernel_rfl
  have accepted : (buildSSA input).isOk = true := by decide +kernel
  exact buildSSA_eq_candidate (memory := input) (functions := output.functions) lowered accepted

/-- The reference producer preserves the materialized sum root and renumbers
the virtual flag. Whole-frame metadata equality fails independently of the states. -/
theorem mixedOverflowNoWholeFrameMetadata :
    ¬ PlacementMetadata target input (fun _ _ => True) := by
  intro metadata
  have same := metadata.types mainFn ⟨10⟩ trivial
  change (none : Option EarlyTy) = some (.scalar .bool) at same
  cases same

private abbrev view := output.regView (language := L)

private def reserveSum (q : State) : State :=
  let ptr : ConcreteSpec.Core.Mem.Ptr := ⟨⟨0⟩, 1, some ⟨0⟩⟩
  {q with
    live := [⟨0⟩]
    materialized := [(⟨0⟩, ⟨ptr, 1, 1⟩)]
    bytes := ⟨[(⟨0⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ 1 1 1)], 1⟩}

private abbrev start := input.entryState (language := L)
private def head : State := {view.entryState with block := ⟨0⟩}
private abbrev sourceSum := (reserveSum start).advance
private def flagOpen : State := {sourceSum with live := ⟨10⟩ :: sourceSum.live}
private abbrev p := flagOpen.advance
private abbrev q := (reserveSum head).advance

private theorem mixedReached : memSem.finite input p ∧ ssaSem.finite output q := by
  have beginSource : input.Begins start ⟨0⟩ (reserveSum start) := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have beginFlag : input.Begins sourceSum ⟨10⟩ {sourceSum with live := ⟨10⟩ :: sourceSum.live} := by
    with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
  have beginTarget : target.Begins head ⟨0⟩ (reserveSum head) := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  with_unfolding_all refine ⟨⟨start, Memory.execution_initial_iff.mpr rfl, ?_⟩,
    ⟨view.entryState, SSA.execution_initial_iff.mpr rfl, ?_⟩⟩
  · refine .cons (b := sourceSum) (Memory.execution_step_iff.mpr ?_)
      (.cons (Memory.execution_step_iff.mpr ?_) (.nil _))
    · with_unfolding_all exact ⟨_, rfl, _, beginSource, rfl⟩
    · with_unfolding_all exact ⟨_, rfl, _, beginFlag, rfl⟩
  · refine .cons (b := head) (SSA.execution_step_iff.mpr ?_)
      (.cons (SSA.execution_step_iff.mpr ?_) (.nil _))
    · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
    · with_unfolding_all exact ⟨_, _, rfl, rfl, _, beginTarget, rfl⟩

/-- Both executions reach the checked instruction with the same live sum
allocation. The source also begins the virtual flag's lifetime. -/
theorem mixedOverflowReachable :
    ∃ p q : State,
      memSem.finite input p ∧ ssaSem.finite output q ∧
      p.instruction = 2 ∧ q.instruction = 1 ∧
      p.materialized = q.materialized ∧ p.bytes = q.bytes ∧ (⟨0⟩ : PlaceId) ∈ q.live := by
  with_unfolding_all exact ⟨p, q, mixedReached.1, mixedReached.2, rfl, rfl, rfl, rfl, .head _⟩

private abbrev targetAdd : SSAInst low :=
  .addWithOverflow .u8 (.place (bytePlace 0).logical) (.reg ⟨0⟩)
    (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)

private def sumSource : State := (input.writeValue p (bytePlace 0) (byte 3)).getD p
private def sourceStored : State := (input.writeValue sumSource flag (.scalar (.bool false))).getD sumSource

private theorem mixedSourceStep : input.InstructionStep p sourceStored.advance false sourceAdd false := by
  have sumWrite : input.Writes p (bytePlace 0) (byte 3) sumSource := by
    refine ⟨⟨rfl, fun _ => rfl⟩, fun _ => ⟨.scalar 1 1, rfl, by decide⟩, rfl, rfl, ?_⟩
    intro _
    refine .inr ⟨_, [(0, [.init 3 none])], rfl, rfl, ?_, ?_⟩
    · intro _
      exact ⟨0, [.init 3 none], .head _, by decide⟩
    · intro offset bytes member
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp member)
      with_unfolding_all exact ⟨by decide, by decide, rfl⟩
  have flagWrite : input.Writes sumSource flag (.scalar (.bool false)) sourceStored :=
    ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩
  exact ⟨rfl, rfl, .inl (by decide), byte 1, p, byte 2, p, 1, 2, sourceStored,
    rfl, rfl, rfl, rfl, ⟨sumSource, sumWrite, flagWrite⟩, rfl⟩

private abbrev inputBlock : MemoryBlock low := (input.functions[0]'(by decide)).2.2.blocks[0]

private theorem mixedPoint :
    ∃ program : CheckedProgramRenaming input output,
      SegmentPoint input output program (continuation := CheckedContinuation input output program) p q := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := input) (ssa := output) mixedOverflowBuilt
  have entry := checked.entry input.entry (by decide)
  have emptyEntry : ∀ block, input.blockAt start = some block → block.params = [] := by
    intro block found
    cases Option.some.inj ((show input.blockAt start = some inputBlock by with_unfolding_all rfl).symm.trans found)
    rfl
  obtain ⟨arrived, _, _, retained, _, position, started, empty, active⟩ :=
    entryProloguePositioned_of_empty checked.static entry emptyEntry
  have headEq : arrived = head := by
    have map : (checked.program.witnessOf input.entry).blockMap start.block = some ⟨0⟩ := by
      rw [checked.witnessEq]
      with_unfolding_all rfl
    have blockEq := Option.some.inj (retained.symm.trans map)
    exact position.trans (by rw [blockEq]; with_unfolding_all rfl)
  subst arrived
  have initial := SegmentPoint.atEntry (continuation := CheckedContinuation input output checked.program)
    mixedOverflowAdmitted entry retained position started empty active
  have found : input.blockAt start = some inputBlock := by with_unfolding_all rfl
  have first : inputBlock.body[start.instruction]? = some ⟨origin, .beginLifetime ⟨0⟩⟩ := by
    with_unfolding_all rfl
  have targetBegin : target.Begins head ⟨0⟩ (reserveSum head) := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have sumPoint : SegmentPoint input output checked.program
      (continuation := CheckedContinuation input output checked.program) sourceSum q := by
    rcases initial.ordinaryOrResidual found first with
      ⟨_, _, _, _, _, stacked, renamed, _, _, resume⟩ | ⟨_, _, _, _, impossible⟩
    · cases renamed with
      | beginVirtual wrong => cases wrong
      | beginMaterialized _ =>
        obtain ⟨opened, began, aligned⟩ :=
          stacked.active.reflectMaterializedBegin (root := ⟨0⟩) ⟨u8, rfl, rfl⟩ targetBegin
        have same : opened = reserveSum start := by
          rw [begins_shape began, aligned.sharedBytes, aligned.sharedRanges]
          with_unfolding_all rfl
        subst opened
        exact resume sourceSum q rfl found rfl rfl rfl rfl
          ⟨aligned.advanceSource.advanceTarget, stacked.coverage, stacked.declared, stacked.handoff, stacked.callers⟩
    · cases impossible
  have second : inputBlock.body[sourceSum.instruction]? = some ⟨origin, .beginLifetime ⟨10⟩⟩ := by
    with_unfolding_all rfl
  rcases sumPoint.ordinaryOrResidual found second with
    ⟨_, _, _, _, _, stacked, renamed, _, _, resume⟩ | ⟨_, _, _, _, impossible⟩
  · cases renamed with
    | beginMaterialized wrong => cases wrong
    | beginVirtual virtual =>
      have began : input.Begins sourceSum ⟨10⟩ flagOpen := by
        with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
      exact ⟨_, resume p q rfl found rfl rfl rfl rfl
        ⟨(stacked.active.afterVirtualBegin virtual began).advanceSource, stacked.coverage,
          stacked.declared, stacked.handoff, stacked.callers⟩⟩
  · cases impossible

private abbrev targetFlag := BIR.register (language := L) (SSA.baseOf (language := L) output mainFn)
  (⟨0⟩ : SSAValue EarlyTy (.scalar .bool))
private def sumStored : State := (target.writeValue q (bytePlace 0) (byte 3)).getD q
private def targetFlagOpen : State := {sumStored with live := targetFlag.logical.root :: sumStored.live}
private def targetStored : State :=
  (target.writeValue targetFlagOpen targetFlag (.scalar (.bool false))).getD targetFlagOpen

private theorem mixedTargetStep : view.StepOutcome q targetStored.advance false := by
  have sumWrite : target.Writes q (bytePlace 0) (byte 3) sumStored := by
    refine ⟨⟨rfl, fun _ => rfl⟩, fun _ => ⟨.scalar 1 1, rfl, by decide⟩, rfl, rfl, ?_⟩
    intro _
    refine .inr ⟨_, [(0, [.init 3 none])], rfl, rfl, ?_, ?_⟩
    · intro _
      exact ⟨0, [.init 3 none], .head _, by decide⟩
    · intro offset bytes member
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp member)
      with_unfolding_all exact ⟨by decide, by decide, rfl⟩
  with_unfolding_all refine ⟨_, _, rfl, rfl, ?_⟩
  with_unfolding_all change target.InstructionStepWith q targetStored.advance false true (decodeInst 1 targetAdd) false
  refine ⟨rfl, rfl, .inl (by decide), byte 1, q, byte 2, q, 1, 2, targetStored,
    rfl, rfl, rfl, rfl, ?_, rfl⟩
  refine .cons rfl sumWrite (.cons (started := targetFlagOpen) ?_ ?_ (.nil _))
  · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
  · exact ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩

/-- The checked route reaches the concrete pair. Its zero-load add resumes
at the concrete successor with both destination writes performed. -/
theorem mixedOverflowSchedule :
    ∃ (program : CheckedProgramRenaming input output)
      (schedule : CheckedAddSchedule input output program
        (continuation := CheckedContinuation input output program) p q),
      SegmentPoint input output program (continuation := CheckedContinuation input output program) p q ∧
      schedule.count = 0 ∧ schedule.sourceNext = sourceStored.advance ∧
      schedule.targetNext = targetStored.advance ∧
      target.loadValue schedule.targetNext (bytePlace 0) = some (byte 3) ∧
      target.loadValue schedule.targetNext targetFlag = some (.scalar (.bool false)) ∧
      input.loadValue schedule.sourceNext flag = target.loadValue schedule.targetNext targetFlag ∧
      (∃ next, ssaSem.step output (schedule.plan.checkpoint 0) next) ∧
      ∀ next, view.Step (schedule.plan.checkpoint 0) next →
        SimStep (memSem.step input) schedule.related (fun p _ => sourceSegmentRank input p)
          (fun _ q => schedule.loaded.instruction - q.instruction) p (schedule.plan.checkpoint 0) next := by
  obtain ⟨program, point⟩ := mixedPoint
  have found : input.blockAt p = some inputBlock := by with_unfolding_all rfl
  have fetched : inputBlock.body[p.instruction]? = some ⟨origin, sourceAdd⟩ := by with_unfolding_all rfl
  obtain ⟨schedule, sourceEq⟩ := point.prepareCheckedAddOfStep found fetched
    (buildSSA_wf (memory := input) mixedOverflowBuilt) rfl mixedSourceStep
  have frame := schedule.plan.frame _ (Nat.le_refl _)
  have pc := schedule.plan.position _ (Nat.le_refl _)
  rw [schedule.plan.last] at frame pc
  obtain ⟨body, site, t, dst, flag, lhs, rhs, lookup, fetch⟩ := schedule.located
  rw [frame.1, frame.2] at lookup
  let stored := (output.functions[0]'(by decide)).2.2.blocks[1]
  have exactBody : view.bodyAt q.frame q.block = some (stored.body.map (decodeRegOp 1)) := by
    with_unfolding_all rfl
  cases Option.some.inj (lookup.symm.trans exactBody)
  rw [pc] at fetch
  have bounded := (List.getElem?_eq_some_iff.mp fetch).1
  with_unfolding_all change 1 + schedule.count < 3 at bounded
  have count : schedule.count = 0 := by
    rcases (show schedule.count = 0 ∨ schedule.count = 1 by omega) with zero | one
    · exact zero
    · rw [one] at fetch
      with_unfolding_all cases fetch
  have loaded : schedule.loaded = q :=
    schedule.plan.last.symm.trans ((congrArg schedule.plan.checkpoint count).trans schedule.plan.first)
  have targetEq := (schedule.unique _ false (loaded.symm ▸ mixedTargetStep)).2.symm
  have live : (schedule.plan.checkpoint 0).resourceExhausted = false :=
    congrArg (fun state => state.resourceExhausted) schedule.plan.first
  refine ⟨program, schedule, point, count, sourceEq, targetEq, ?_, ?_, ?_,
    schedule.progress (Nat.zero_le _) live, fun _ tick => schedule.decide (Nat.zero_le _) live tick⟩
  · rw [targetEq]
    with_unfolding_all rfl
  · rw [targetEq]
    with_unfolding_all rfl
  · rw [sourceEq, targetEq]
    with_unfolding_all rfl

/-- A planted producer drops the materialized lifetime marker from the
stored checked-add block. Its first operation cannot rename the source marker. -/
private def missingSumLifetime : Output :=
  Register.candidate input [(mainFn, [(⟨0⟩, u8)], ⟨⟨1⟩, #[
    ⟨⟨1⟩, [], [], .jump ⟨⟨0⟩, []⟩, []⟩,
    ⟨⟨0⟩, [], [.located origin targetAdd,
      .synthetic (.returnVal mainFn ⟨0⟩) (.load .copy (⟨1⟩ : SSAValue EarlyTy u8) (bytePlace 0).logical)],
      .ret (some ⟨u8, .value ⟨1⟩⟩), [origin]⟩]⟩)]

/-- The planted output cannot derive the stored instruction correspondence:
the materialized begin case requires a marker in the stored image. -/
theorem missingSumLifetime_breaksRenaming :
    ¬ StoredInstRenaming input missingSumLifetime mainFn ⟨0⟩ 0
      ⟨origin, .beginLifetime ⟨0⟩⟩ := by
  rintro ⟨locals, graph, stored, prelude, ops, tail, origins, before, after, lookup, found, body, rename, _⟩
  let concreteGraph := (missingSumLifetime.functions[0]'(by decide)).2.2
  have targetExact : AList.lookup missingSumLifetime.functions mainFn =
      some ([(⟨0⟩, u8)], concreteGraph) := rfl
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (lookup.symm.trans targetExact))
  cases rename with
  | beginVirtual cls => cases (show some StorageClass.materialized = some StorageClass.virtual from cls)
  | beginMaterialized _ =>
    have member : stored ∈ concreteGraph.blocks.toList := by
      simpa using Array.mem_of_find?_eq_some found
    have marker : (show SSAOp low from .located origin (.beginLifetime ⟨0⟩)) ∈ stored.body := by
      rw [body]
      exact List.mem_append_left _ (List.mem_append_right _ (.head _))
    have absent : ∀ b ∈ concreteGraph.blocks.toList,
        (show SSAOp low from .located origin (.beginLifetime ⟨0⟩)) ∉ b.body := by
      intro b hb
      change b ∈ [concreteGraph.blocks[0], concreteGraph.blocks[1]] at hb
      simp only [List.mem_cons, List.not_mem_nil, or_false] at hb
      rcases hb with rfl | rfl
      · exact List.not_mem_nil
      · change _ ∉ ([.located origin targetAdd, .synthetic (.returnVal mainFn ⟨0⟩) (.load (ty := u8) .copy ⟨1⟩ ⟨⟨0⟩, []⟩)] : List (SSAOp low))
        simp [targetAdd]
    exact absent stored member marker

private def buildWithoutSumLifetime (memory : Mem) : Except StageFailure Output := do
  let built ← buildSSA memory
  return {built with functions := List.map (fun (fn, locals, graph) =>
    (fn, locals, {graph with blocks := graph.blocks.map fun block =>
      {block with body := block.body.filter fun
        | .located _ (.beginLifetime root) => root != ⟨0⟩
        | _ => true}})) built.functions}

/-- The faulty producer succeeds on the same program and emits the
concrete output ruled out by the stored begin-lifetime derivation. -/
theorem plantedProducer_breaksRenaming :
    buildWithoutSumLifetime input = .ok missingSumLifetime ∧
    (checkProducerRenaming input missingSumLifetime rfl).map (fun _ => ()) =
      .error ⟨⟨``InstRenames, 1⟩, ⟨mainFn, ⟨0⟩, .instruction 0⟩⟩ ∧
    ¬ StoredInstRenaming input missingSumLifetime mainFn ⟨0⟩ 0
      ⟨origin, .beginLifetime ⟨0⟩⟩ :=
  ⟨by
    unfold buildWithoutSumLifetime
    rw [mixedOverflowBuilt]
    kernel_rfl, by kernel_rfl, missingSumLifetime_breaksRenaming⟩

#guard_msgs (drop info) in #print axioms mixedOverflowAdmitted
#guard_msgs (drop info) in #print axioms mixedOverflowBuilt
#guard_msgs (drop info) in #print axioms mixedOverflowNoWholeFrameMetadata
#guard_msgs (drop info) in #print axioms mixedOverflowReachable
#guard_msgs (drop info) in #print axioms mixedOverflowSchedule
#guard_msgs (drop info) in #print axioms missingSumLifetime_breaksRenaming
#guard_msgs (drop info) in #print axioms plantedProducer_breaksRenaming

end ConcreteChecks.SSARenaming
