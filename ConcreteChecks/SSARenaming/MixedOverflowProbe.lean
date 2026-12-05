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

private theorem mixedBacking : MaterializedState p q ⟨0⟩ :=
  ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

private abbrev sumDest : SSADest EarlyTy u8 := .place (bytePlace 0).logical
private abbrev flagDest : SSADest EarlyTy (.scalar .bool) := .reg ⟨0⟩
private abbrev targetAdd : SSAInst low :=
  .addWithOverflow .u8 sumDest flagDest (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)

private def mixedRelated (p q : State) : Prop :=
  input.loadValue p flag = target.loadValue q (decodeDest 1 flagDest)

private def sumStored : State := (target.writeValue q (bytePlace 0) (byte 3)).getD q
private abbrev targetFlag := decodeDest (language := L) 1 flagDest
private def targetFlagOpen : State := {sumStored with live := ⟨1⟩ :: sumStored.live}
private def targetStored : State :=
  (target.writeValue targetFlagOpen targetFlag (.scalar (.bool false))).getD targetFlagOpen

private theorem sumWrite : target.Writes q (bytePlace 0) (byte 3) sumStored := by
  refine ⟨⟨rfl, fun _ => rfl⟩, fun _ => ⟨.scalar 1 1, rfl, by decide⟩, rfl, rfl, ?_⟩
  intro _
  refine .inr ⟨_, [(0, [.init 3 none])], rfl, rfl, ?_, ?_⟩
  · intro _
    exact ⟨0, [.init 3 none], .head _, by decide⟩
  · intro offset bytes member
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (List.mem_singleton.mp member)
    with_unfolding_all exact ⟨by decide, by decide, rfl⟩

private theorem mixedPoint : InstructionPoint input target 1 emptyRho p q := by
  refine ⟨⟨rfl, buildSSA_placementMetadata mixedOverflowBuilt, ?_, ?_, ?_, .nil, .nil, ⟨rfl, nofun⟩, rfl, rfl, by decide, by decide, ?_, ⟨rfl, nofun⟩, Own.OwnIdsBounded.empty, nofun, ⟨rfl, rfl⟩, by with_unfolding_all rfl, ?_⟩, ?_⟩
  · rintro root ⟨_, _, classified⟩
    by_cases eq : root = ⟨0⟩
    · subst root
      exact mixedBacking
    · by_cases flag : root = ⟨10⟩
      · subst root
        change some StorageClass.virtual = some StorageClass.materialized at classified
        cases classified
      · change AList.lookup [(⟨0⟩, StorageClass.materialized), (⟨10⟩, StorageClass.virtual)] root = some .materialized at classified
        simp [AList.lookup, Ne.symm eq, Ne.symm flag] at classified
  · intro root _
    exact ⟨rfl, rfl, nofun⟩
  · intro root _
    exact ⟨rfl, rfl, nofun⟩
  · intro root classified
    by_cases same : root = ⟨0⟩
    · subst root
      cases (show some StorageClass.materialized = some StorageClass.virtual from classified)
    · simp [show p.materialized = [(⟨0⟩, _)] from rfl, AList.lookup_cons, AList.lookup, Ne.symm same]
  · intro root member
    cases List.mem_singleton.mp member
    exact .inr ⟨u8, rfl, rfl⟩
  · intro _ _ _ impossible
    cases impossible

private theorem mixedSourceStep : ∃ final, input.InstructionStep p final false sourceAdd := by
  obtain ⟨saved, sumWrite, _⟩ := mixedBacking.symm.writes mixedPoint.metadata
    (show ∃ ty, input.rootType q.frame ⟨0⟩ = some ty ∧ input.classAt q.frame ⟨0⟩ = some .materialized
      from ⟨u8, rfl, rfl⟩) sumWrite
  let sumSource := (input.writeValue p (bytePlace 0) (byte 3)).getD p
  have same : saved = sumSource := by
    with_unfolding_all exact (congrArg (fun result => result.getD p) sumWrite.2.2.1).symm
  subst saved
  let final := (input.writeValue sumSource flag (.scalar (.bool false))).getD sumSource
  have written : input.Writes sumSource flag (.scalar (.bool false)) final := by
    exact ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩
  exact ⟨final.advance, rfl, rfl, .inl (by decide), byte 1, p, byte 2, p, 1, 2, final,
    rfl, rfl, rfl, rfl, ⟨sumSource, sumWrite, written⟩, rfl⟩

private abbrev inputGraph : MemoryGraph low := (input.functions[0]'(by decide)).2.2
private abbrev inputBlock : MemoryBlock low := inputGraph.blocks[0]
private abbrev outputGraph : SSAGraph low := (output.functions[0]'(by decide)).2.2
private abbrev outputBlock : SSABlock low := outputGraph.blocks[1]

private theorem mixedRenaming : ∃ after,
    InstRenames (language := L) input mainFn ⟨0⟩ 2 emptyRho
      ⟨origin, sourceAdd⟩ [.located origin targetAdd] [] after ∧
    Register.Env.AvoidsDefs (slice := slice0) emptyRho [.located origin targetAdd] := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := input) (ssa := output) mixedOverflowBuilt
  have renamed := checked.program.renamingOf mainFn inputGraph rfl inputBlock (.head _)
  rw [checked.witnessEq] at renamed
  obtain ⟨locals, graph, head, _, _, _, _, _, found, _, segment, _, _⟩ := renamed
  have sameGraph : (locals, graph) = ([(⟨0⟩, u8)], outputGraph) :=
    Option.some.inj (found.1.symm.trans rfl)
  cases sameGraph
  have sameHead : head = outputBlock := Option.some.inj (found.2.symm.trans (by with_unfolding_all rfl))
  subst head
  have initial : (Concrete.Memory.SSARenamingCheck.producerWitness input mainFn).toRenamingWitness.entryRho
      inputBlock.id = emptyRho := by with_unfolding_all rfl
  rw [initial] at segment
  generalize bodyEq : outputBlock.body = body at segment
  cases segment with
  | residual impossible _ _ _ =>
    obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
    cases incompatible
  | ordinary start _ tail =>
    cases start with
    | beginVirtual wrong => cases wrong
    | beginMaterialized _ =>
      cases tail with
      | residual impossible _ _ _ =>
        obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
        cases incompatible
      | ordinary startFlag _ tail =>
        cases startFlag with
        | beginMaterialized wrong => cases wrong
        | beginVirtual _ =>
          cases tail with
          | residual impossible _ _ _ =>
            obtain ⟨_, _, _, _, _, incompatible, _, _, _⟩ := impossible.operands
            cases incompatible
          | ordinary add fresh _ =>
            cases add with
            | addWithOverflow left right sum overflow disjoint =>
              cases left.literalEnvironment
              cases right.literalEnvironment
              cases left.literalOperand
              cases right.literalOperand
              cases left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
              cases right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
              rename_i actualFlag afterSum actualSum _ _
              have emitted := congrArg (fun ops : Register.Body slice0 => ops[1]?) bodyEq
              change (some (.located origin targetAdd) : Option (SSAOp low)) =
                some (.located origin (.addWithOverflow .u8 actualSum actualFlag
                  (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))) at emitted
              cases emitted
              exact ⟨_, .addWithOverflow left right sum overflow disjoint, fresh⟩

/-- The registered mixed-storage output reaches the checked add, and the
local simulation matches its materialized sum and virtual overflow flag. -/
theorem mixedOverflowTick :
    ∃ next, input.InstructionStep p next false sourceAdd ∧ mixedRelated next targetStored.advance := by
  have step : target.InstructionStepWith q targetStored.advance false true (decodeInst 1 targetAdd) false := by
    refine ⟨rfl, rfl, .inl (by decide), byte 1, q, byte 2, q, 1, 2, targetStored,
      rfl, rfl, rfl, rfl, ?_, rfl⟩
    refine .cons rfl sumWrite (.cons (started := targetFlagOpen) ?_ ?_ (.nil _))
    · exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
    · exact ⟨⟨rfl, fun _ => rfl⟩, nofun, rfl, rfl, nofun⟩
  obtain ⟨after, rename, fresh⟩ := mixedRenaming
  obtain ⟨middle, afterReads, afterSum, finalEnv, leftLoads, rightLoads, lhs, rhs, dst, flag',
      targetBlock, targetIdx, left, right, sum, overflow, _, prefixLoads, fresh⟩ :=
    StoredInstRenaming.checkedPartsAt (source := input) (ssa := output) (fn := mainFn)
      (block := ⟨0⟩) (idx := 2) (origin := origin) (t := .u8) (dst := bytePlace 0)
      (flag := flag) (lhs := literalByte 1) (rhs := literalByte 2) (before := emptyRho)
      ⟨_, outputGraph, outputBlock, [.located origin (.beginLifetime ⟨0⟩)], _, _, [], after,
        rfl, rfl, rfl, rename, fresh⟩
  have leftOps := left.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
  have rightOps := right.loads_eq_nil (by intro _; exact ⟨nofun, nofun⟩)
  have leftValue := left.literalOperand
  have rightValue := right.literalOperand
  have leftEnv := left.literalEnvironment
  have rightEnv := right.literalEnvironment
  subst leftLoads
  subst rightLoads
  subst lhs
  subst rhs
  subst middle
  subst afterReads
  obtain ⟨locals, graph, image, lookup, found, _, fetched⟩ := prefixLoads.stored
  have expected : AList.lookup output.functions mainFn = some ([(⟨0⟩, u8)], outputGraph) := rfl
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (lookup.symm.trans expected))
  have member := Array.mem_of_find?_eq_some found
  have alternatives : image ∈ [outputGraph.blocks[0], outputBlock] := by
    have listed := Array.mem_toList_iff.mpr member
    with_unfolding_all exact listed
  have imageEq : image = outputBlock := by
    rcases List.mem_cons.mp alternatives with h | h
    · have inside := (List.getElem?_eq_some_iff.mp fetched).1
      rw [h] at inside
      change targetIdx < 0 at inside
      omega
    · exact List.mem_singleton.mp h
  subst image
  have sameBlock : (⟨0⟩ : BlockId) = targetBlock := eq_of_beq (Array.find?_some (p := fun block : SSABlock low => block.id == targetBlock) found)
  subst targetBlock
  have inside := (List.getElem?_eq_some_iff.mp fetched).1
  change targetIdx < 3 at inside
  have idxEq : targetIdx = 1 := by
    have alternatives : targetIdx = 0 ∨ targetIdx = 1 ∨ targetIdx = 2 := by omega
    rcases alternatives with rfl | h | rfl
    · cases fetched
    · exact h
    · cases fetched
  subst targetIdx
  have opEq : (RegOp.located origin targetAdd : SSAOp low) = .located origin
      (.addWithOverflow .u8 dst flag' (.literal ⟨[1]⟩) (.literal ⟨[2]⟩)) := by
    exact Option.some.inj fetched
  cases opEq
  obtain ⟨_, sourceStep⟩ := mixedSourceStep
  have run : OperandLoadRun input output mainFn ⟨0⟩ [] 1
      0 [(⟨u8, literalByte 1⟩, none), (⟨u8, literalByte 2⟩, none)] p q q :=
    .skip left rfl
      (.skip right rfl
        (.nil rfl rfl (by with_unfolding_all rfl)))
  have premises : OverflowState input target 1 p q .u8 (bytePlace 0) flag (literalByte 1) (literalByte 2)
      sumDest flagDest (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) mixedRelated := by
    have point : InstructionPoint input target (SSA.baseOf (language := L) output mainFn) emptyRho p q :=
      by with_unfolding_all exact mixedPoint
    with_unfolding_all
      refine OverflowState.ofLoadPrefix (fn := mainFn) (leftLoads := []) (rightLoads := [])
        mixedOverflowBuilt prefixLoads point
        left right sum overflow run fresh sourceStep ?_
    dsimp only
    intro ps sumValue mid overflowValue saved qs qm qf qn _ flagWrite _ flagTarget
    exact (loadValue_advance (m := input) saved flag).trans
      (flagWrite.2.2.2.1.trans (flagTarget.2.2.2.1.symm.trans
        (loadValue_advance (m := target) qn (decodeDest 1 flagDest)).symm))
  exact (addWithOverflow_step rename rfl premises step).2

/-- The registered mixed-destination checked add admits a ranked
schedule whose located operation is enabled and whose actual execution
matches the whole source add. -/
theorem mixedOverflowSchedule :
    ∃ program : Concrete.Memory.SSARenamingCheck.CheckedProgramRenaming input output,
      SegmentPoint input output program p q →
      ∃ schedule : CheckedAddSchedule input output program p q,
        (∃ next, ssaSem.step output (schedule.plan.checkpoint 0) next) ∧
        ∀ next, view.Step (schedule.plan.checkpoint 0) next →
          SimStep (memSem.step input) schedule.related (fun p _ => sourceSegmentRank input p)
            (fun _ q => schedule.loaded.instruction - q.instruction) p (schedule.plan.checkpoint 0) next := by
  obtain ⟨checked⟩ := buildSSA_renaming (memory := input) (ssa := output) mixedOverflowBuilt
  refine ⟨checked.program, ?_⟩
  intro point
  obtain ⟨_, sourceTick⟩ := mixedSourceStep
  let block := (input.functions[0]'(by decide)).2.2.blocks[0]'(by decide)
  have found : input.blockAt (language := L) p = some block := by with_unfolding_all rfl
  have fetched : block.body[p.instruction]? = some ⟨origin, sourceAdd⟩ := by with_unfolding_all rfl
  obtain ⟨schedule⟩ := point.prepareCheckedAddOfStep found fetched (buildSSA_wf (memory := input) (ssa := output) mixedOverflowBuilt) rfl sourceTick
  have live : (schedule.plan.checkpoint 0).resourceExhausted = false :=
    (congrArg (fun state => state.resourceExhausted) schedule.plan.first).trans (by rfl)
  exact ⟨schedule, schedule.progress (Nat.zero_le _) live, fun _ tick => schedule.decide (Nat.zero_le _) live tick⟩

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
#guard_msgs (drop info) in #print axioms mixedOverflowTick
#guard_msgs (drop info) in #print axioms missingSumLifetime_breaksRenaming
#guard_msgs (drop info) in #print axioms plantedProducer_breaksRenaming

end ConcreteChecks.SSARenaming
