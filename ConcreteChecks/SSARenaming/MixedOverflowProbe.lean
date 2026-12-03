import ConcreteChecks.SSARenaming.Execution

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
  with_unfolding_all rfl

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

private theorem mixedPremises :
    OverflowState input target 1 p q .u8 (bytePlace 0) flag (literalByte 1) (literalByte 2)
      sumDest flagDest (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) mixedRelated := by
  refine ⟨.inl (by decide), trivial, fun _ _ _ _ _ => trivial, ?_, ?_, ?_, ?_⟩
  · intro lv pt qt rv ps qs _ left _ right
    change some (byte 1, q) = some (lv, qt) at left
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj left)
    change some (byte 2, q) = some (rv, qs) at right
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj right)
    have capacity := OverflowDestinationCapacity.ofMaterialized (target := target)
      (place := (bytePlace 0).logical)
      (buildSSA_checkedLifetime mixedOverflowBuilt) mixedReached.1 (by with_unfolding_all rfl)
      (by with_unfolding_all rfl)
      (by with_unfolding_all exact List.mem_cons_self)
      mixedBacking
    exact ⟨capacity, ⟨.inr rfl⟩⟩
  · intro lv pt qt rv ps qs opened leftP leftQ rightP rightQ begun
    change some (byte 1, p) = some (lv, pt) at leftP
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj leftP)
    change some (byte 1, q) = some (byte 1, qt) at leftQ
    cases (Prod.mk.inj (Option.some.inj leftQ)).2
    change some (byte 2, p) = some (rv, ps) at rightP
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj rightP)
    change some (byte 2, q) = some (byte 2, qs) at rightQ
    cases (Prod.mk.inj (Option.some.inj rightQ)).2
    change opened = q at begun
    subst opened
    refine ⟨(buildSSA_placementMetadata mixedOverflowBuilt).restrict ?_,
      ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩⟩
    rintro _ _ ⟨rfl, rfl⟩
    with_unfolding_all exact ⟨u8, rfl, rfl⟩
  · intro lv pt qt rv ps qs sum mid opened saved flagOpen _ _ left _ right _ _ _ _ written _ _ _
    change some (byte 1, p) = some (lv, pt) at left
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj left)
    change some (byte 2, p) = some (rv, ps) at right
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj right)
    have preserved : ∃ bytes, mid = {p with bytes, initialized := [⟨0⟩]} := by
      have write := written.2.2.1
      let range : Hybrid.Range := ⟨⟨⟨0⟩, 1, some ⟨0⟩⟩, 1, 1⟩
      with_unfolding_all change (do
        let runs ← Memory.byteRuns (language := L) profile.memoryTarget u8 sum
        let bytes ← Memory.storeRuns profile.memoryTarget profile.memoryTarget.addressCeiling range runs p.bytes
        some { p with bytes, initialized := [⟨0⟩] }) = some mid at write
      cases encoding : Memory.byteRuns (language := L) profile.memoryTarget u8 sum with
      | none => simp [encoding, bind, Option.bind] at write
      | some runs =>
        cases heap : Memory.storeRuns profile.memoryTarget profile.memoryTarget.addressCeiling range runs p.bytes with
        | none => simp [encoding, heap, bind, Option.bind] at write
        | some bytes =>
          simp only [encoding, heap, bind, Option.bind, Option.some.injEq] at write
          subst mid
          exact ⟨bytes, rfl⟩
    obtain ⟨bytes, rfl⟩ := preserved
    with_unfolding_all exact ⟨_, rfl, rfl, rfl, rfl, fun _ => rfl⟩
  · intro ps sum mid overflow stored qs qm qf qn _ flagWrite _ flagTarget
    exact (loadValue_advance (m := input) stored flag).trans
      (flagWrite.2.2.2.1.trans (flagTarget.2.2.2.1.symm.trans
        (loadValue_advance (m := target) qn (decodeDest 1 flagDest)).symm))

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
  have rename : InstRenames (language := L) input mainFn ⟨0⟩ 2 emptyRho
      ⟨origin, sourceAdd⟩ [.located origin targetAdd] []
      (updateRho emptyRho ⟨10⟩ (some ⟨.scalar .bool, .value ⟨0⟩⟩)) :=
    .addWithOverflow
      (lowerRead_renames (fresh := 0) (read := literalByte 1) (env := emptyRho) rfl)
      (lowerRead_renames (fresh := 0) (read := literalByte 2) (env := emptyRho) rfl)
      (lowerDest_renames (fresh := 0) (dst := bytePlace 0) (env := emptyRho) (value := sumDest) rfl)
      (lowerDest_renames (fresh := 0) (dst := flag) (env := emptyRho) (value := flagDest) rfl) trivial
  exact (addWithOverflow_step rename rfl mixedPremises step).2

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
  rintro ⟨locals, graph, stored, prelude, ops, tail, origins, before, after, lookup, found, body, rename⟩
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
  ⟨by with_unfolding_all rfl, missingSumLifetime_breaksRenaming⟩

#guard_msgs (drop info) in #print axioms mixedOverflowAdmitted
#guard_msgs (drop info) in #print axioms mixedOverflowBuilt
#guard_msgs (drop info) in #print axioms mixedOverflowNoWholeFrameMetadata
#guard_msgs (drop info) in #print axioms mixedOverflowReachable
#guard_msgs (drop info) in #print axioms mixedOverflowTick
#guard_msgs (drop info) in #print axioms missingSumLifetime_breaksRenaming
#guard_msgs (drop info) in #print axioms plantedProducer_breaksRenaming

end ConcreteChecks.SSARenaming
