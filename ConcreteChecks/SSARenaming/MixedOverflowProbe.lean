import ConcreteChecks.KernelRefl
import ConcreteChecks.SSARenaming.Execution
import Concrete.Memory.SSARenamingSim.CheckedAddCursor

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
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

theorem mixedOverflowBuilt : edge.run input = .ok output := by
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

private theorem mixedSourceStep : ∃ final, input.InstructionStep p final false sourceAdd false := by
  let sumSource := (input.writeValue p (bytePlace 0) (byte 3)).getD p
  have sumWrite : input.Writes p (bytePlace 0) (byte 3) sumSource := by
    refine ⟨⟨rfl, fun _ => rfl⟩, fun _ => ⟨.scalar 1 1, rfl, by decide⟩, rfl, rfl, ?_⟩
    intro _
    refine .inr ⟨_, [(0, [.init 3 none])], rfl, rfl, ?_, ?_⟩
    · intro _
      exact ⟨0, [.init 3 none], .head _, by decide⟩
    · intro offset bytes member
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp member)
      with_unfolding_all exact ⟨by decide, by decide, rfl⟩
  let final := (input.writeValue sumSource flag (.scalar (.bool false))).getD sumSource
  have flagWrite : input.Writes sumSource flag (.scalar (.bool false)) final :=
    ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩
  exact ⟨final.advance, rfl, rfl, .inl (by decide), byte 1, p, byte 2, p, 1, 2, final,
    rfl, rfl, rfl, rfl, ⟨sumSource, sumWrite, flagWrite⟩, rfl⟩

/-- At the end of the checked mixed-storage schedule, the located add
pairs with the whole source step and resumes at the checked suffix. -/
theorem mixedOverflowSchedule :
    ∃ program : Concrete.Memory.SSARenamingCheck.CheckedProgramRenaming input output,
      SegmentPoint input output program (continuation := CheckedContinuation input output program) p q →
      ∃ schedule : CheckedAddSchedule input output program
          (continuation := CheckedContinuation input output program) p q,
        (∃ next, ssaSem.step output (schedule.plan.checkpoint schedule.count) next) ∧
        ∀ next, view.Step (schedule.plan.checkpoint schedule.count) next →
          SimStep (memSem.step input) schedule.related (fun p _ => sourceSegmentRank input p)
            (fun _ q => schedule.loaded.instruction - q.instruction) p
            (schedule.plan.checkpoint schedule.count) next := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := input) (ssa := output) mixedOverflowBuilt
  refine ⟨checked.program, ?_⟩
  intro point
  obtain ⟨_, sourceStep⟩ := mixedSourceStep
  let block := (input.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have found : input.blockAt (language := L) p = some block := by with_unfolding_all rfl
  have fetched : block.body[p.instruction]? = some ⟨origin, sourceAdd⟩ := by with_unfolding_all rfl
  obtain ⟨schedule⟩ := point.prepareCheckedAddOfStep found fetched (buildSSA_wf (memory := input) mixedOverflowBuilt)
    rfl sourceStep
  have running (i : Nat) (bound : i ≤ schedule.count) :
      (schedule.plan.checkpoint i).resourceExhausted = false := by
    induction i with
    | zero => exact congrArg (fun state => state.resourceExhausted) schedule.plan.first
    | succ i ih =>
      exact normalOutcome_running (ih (Nat.le_of_succ_le bound))
        (schedule.plan.tick i (Nat.lt_of_succ_le bound))
  have live := running schedule.count (Nat.le_refl _)
  exact ⟨schedule, schedule.progress (Nat.le_refl _) live,
    fun _ tick => schedule.decide (Nat.le_refl _) live tick⟩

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
  let built ← edge.run memory
  return {built with functions := List.map (fun (fn, locals, graph) =>
    (fn, locals, {graph with blocks := graph.blocks.map fun block =>
      {block with body := block.body.filter fun
        | .located _ (.beginLifetime root) => root != ⟨0⟩
        | _ => true}})) built.functions}

/-- The faulty producer succeeds on the same program and emits the
concrete output ruled out by the stored begin-lifetime derivation. -/
theorem plantedProducer_breaksRenaming :
    buildWithoutSumLifetime input = .ok missingSumLifetime ∧
    ¬ StoredInstRenaming input missingSumLifetime mainFn ⟨0⟩ 0
      ⟨origin, .beginLifetime ⟨0⟩⟩ :=
  ⟨by
    unfold buildWithoutSumLifetime
    rw [mixedOverflowBuilt]
    kernel_rfl, missingSumLifetime_breaksRenaming⟩

#guard_msgs (drop info) in #print axioms mixedOverflowAdmitted
#guard_msgs (drop info) in #print axioms mixedOverflowBuilt
#guard_msgs (drop info) in #print axioms mixedOverflowNoWholeFrameMetadata
#guard_msgs (drop info) in #print axioms mixedOverflowReachable
#guard_msgs (drop info) in #print axioms mixedOverflowSchedule
#guard_msgs (drop info) in #print axioms missingSumLifetime_breaksRenaming
#guard_msgs (drop info) in #print axioms plantedProducer_breaksRenaming

end ConcreteChecks.SSARenaming
