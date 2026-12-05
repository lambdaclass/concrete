import ConcreteChecks.SSARenaming.Execution

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

private abbrev dView := destructureOutput.regView (language := L)
private def dHead : State := fixturePoint dView.entryState 0 0
private def dOpen : State := {dHead with live := [⟨0⟩], instruction := 1}
private def dValue : EarlyValue := .other emptyId
private def dStored : State := {dOpen with zeroValues := [(⟨0⟩, dValue)], initialized := [⟨0⟩]}
private def dBuilt : State := dStored.advance
private def dMoved : State := {dBuilt with zeroValues := [], initialized := []}
private def dSplit : State := dMoved.advance
private def dEnd : State := {dSplit with live := [], instruction := 4}

private theorem dPrologue : ∀ n mode, dView.StepOutcome dView.entryState n mode ↔ mode = false ∧ n = dHead := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
  have pc : dView.entryState.instruction = ([] : List (MemoryViewOp low)).length := by with_unfolding_all rfl
  with_unfolding_all
    exact (and_iff_right pc).trans (emptyJump (m := dView.metaView) (q := dView.entryState) rfl rfl)

private theorem dBegins {n : State} :
    dView.metaView.Begins dHead ⟨0⟩ n ↔ n = {dHead with live := [⟨0⟩]} := by
  constructor
  · rintro ⟨_, ⟨bad, _⟩ | ⟨_, layout, found, alloc⟩⟩
    · cases bad
    have known : (.scalar 0 1 : Layout) = layout := Option.some.inj found
    subst layout
    rcases alloc with ⟨_, eq⟩ | ⟨positive, _⟩
    · exact eq
    · exact (Nat.not_lt_zero _ positive).elim
  · rintro rfl
    exact ⟨by decide, .inr ⟨rfl, .scalar 0 1, rfl, .inl ⟨rfl, rfl⟩⟩⟩

private theorem dStart : ∀ n mode, dView.StepOutcome dHead n mode ↔ mode = false ∧ n = dOpen := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dHead) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dHead n false true (.beginLifetime ⟨0⟩) mode ↔ _
  cases mode
  · change (∃ s, dView.metaView.Begins dHead ⟨0⟩ s ∧ n = s.advance) ↔ _
    simp only [dBegins, exists_eq_left, true_and]
    rfl
  · constructor
    · intro h
      exact (h.unavailable ⟨_, dBegins.mpr rfl⟩).elim
    · intro h
      cases h.1

private theorem dWrite : dView.metaView.Writes dOpen emptyPlace dValue dStored := by
  refine ⟨⟨rfl, nofun⟩, ?_, rfl, rfl, fun _ => .inl rfl⟩
  exact fun _ => ⟨.scalar 0 1, rfl, fun _ => rfl, fun _ => rfl⟩

private theorem dWriteOutcome (n : State) (mode : Bool) :
    dView.metaView.ParamOutcome [⟨emptyTy, emptyPlace⟩] [dValue] dOpen n mode ↔
      mode = false ∧ n = dStored := by
  cases mode
  · constructor
    · intro h
      change dView.metaView.WriteParams [_] [_] _ _ false at h
      cases h with
      | cons start write rest =>
        change _ = dOpen at start
        subst_vars
        have eq := Option.some.inj (write.2.2.1.symm.trans dWrite.2.2.1)
        cases eq
        cases rest
        exact ⟨rfl, rfl⟩
    · rintro ⟨_, rfl⟩
      exact .cons rfl dWrite (.nil _)
  · constructor
    · intro h
      exact (h.2.2 trivial).elim
    · intro h
      cases h.1

private theorem dConstruct : ∀ n mode, dView.StepOutcome dOpen n mode ↔ mode = false ∧ n = dBuilt := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dOpen) (n := n) (mode := mode) rfl rfl).trans ?_
  let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
    (types := []) emptyPlace () .nil [] []
  change dView.metaView.InstructionStepWith dOpen n false true inst mode ↔ _
  constructor
  · rintro ⟨values, read, addresses, result, effects, changed, stored,
      hread, _, haddr, hop, _, hwrite, rfl⟩
    change some ([], dOpen) = some (values, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    change some [] = some addresses at haddr
    cases Option.some.inj haddr
    obtain ⟨_, evaluated, rfl, rfl⟩ := hop
    have eq : dValue = result := by
      change Res.ok dValue = Res.ok result at evaluated
      injection evaluated
    subst result
    have ⟨hm, hs⟩ := (dWriteOutcome stored mode).mp hwrite
    subst stored
    exact ⟨hm, rfl⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨[], dOpen, [], dValue, [], Memory.operationStore dOpen false, dStored,
      rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, (dWriteOutcome _ _).mpr ⟨rfl, rfl⟩, rfl⟩

private theorem dDestructure : ∀ n mode, dView.StepOutcome dBuilt n mode ↔ mode = false ∧ n = dSplit := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dBuilt) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dBuilt n false true (.destructure emptyPlace []) mode ↔ _
  constructor
  · rintro ⟨value, read, fields, stored, hread, _, hfields, hwrite, rfl⟩
    change some (dValue, dMoved) = some (value, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    change some [] = some fields at hfields
    cases Option.some.inj hfields
    have h := Memory.ParamOutcome.empty hwrite
    exact ⟨h.2, congrArg MemoryRegisters.advance h.1⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨dValue, dMoved, [], dMoved, rfl, ⟨.nil, [], rfl, nofun, nofun⟩, rfl, .nil _, rfl⟩

private theorem dFinishLifetime : ∀ n mode, dView.StepOutcome dSplit n mode ↔ mode = false ∧ n = dEnd := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dSplit) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dSplit n false true (.endLifetime ⟨0⟩) mode ↔ _
  cases mode
  · constructor
    · rintro ⟨ended, stop, rfl⟩
      rcases stop.2 with ⟨bad, _⟩ | ⟨_, ⟨layout, found, _, eq⟩ | ⟨_, _, _, bad, _⟩⟩
      · cases bad
      · cases eq
        exact ⟨rfl, rfl⟩
      · cases bad
    · rintro ⟨_, rfl⟩
      exact ⟨{dSplit with live := []}, ⟨⟨.head _, rfl⟩,
        .inr ⟨rfl, .inl ⟨.scalar 0 1, rfl, rfl, rfl⟩⟩⟩, rfl⟩
  · exact ⟨False.elim, fun h => nomatch h.1⟩

private theorem destructureRun : ClosedRun ssaSem destructureOutput dView.entryState dEnd (returned 42) := by
  have step₀ := closedTick (s := destructureOutput) rfl rfl dPrologue
  have step₁ := closedTick (s := destructureOutput) rfl rfl dStart
  have step₂ := closedTick (s := destructureOutput) rfl rfl dConstruct
  have step₃ := closedTick (s := destructureOutput) rfl rfl dDestructure
  have step₄ := closedTick (s := destructureOutput) rfl rfl dFinishLifetime
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr (by with_unfolding_all rfl)))))))

private theorem destructureSource (safe : ProgramSafe memSem destructureInput) : Steps (memSem.step destructureInput)
    (destructureInput.entryState (language := L)) dEnd := by
  have start : memSem.step destructureInput dHead dOpen := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, _, dBegins.mpr rfl, rfl⟩
  have construct : memSem.step destructureInput dOpen dBuilt := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, [], dOpen, [], dValue, [], Memory.operationStore dOpen false,
      dStored, rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, dWrite, rfl⟩
  have splitAggregate : memSem.step destructureInput dBuilt dSplit := by
    have tick : dView.metaView.InstructionStepWith dBuilt dSplit false true
        (decodeInst 1 (.destructure (.materialized emptyPlace.logical) [])) false := by
      with_unfolding_all exact (viewOutcome (rv := dView) (q := dBuilt) (n := dSplit)
        (mode := false) rfl rfl).mp ((dDestructure _ _).mpr ⟨rfl, rfl⟩)
    have point : InstructionPoint destructureInput dView.metaView 1 emptyRho dBuilt dBuilt := by
      refine ⟨⟨rfl, buildSSA_placementMetadata destructureBuilt.1, ?_, ?_, ?_,
        by decide, by decide, ⟨rfl, nofun⟩, rfl, rfl, by decide, by decide, ?_, ⟨rfl, nofun⟩, Own.OwnIdsBounded.empty, (fun _ member => member), ⟨rfl, rfl⟩, by with_unfolding_all rfl, ?_⟩, nofun⟩
      · exact fun _ _ => ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      · intro root classified
        by_cases same : root = ⟨0⟩
        · subst root
          cases (show some StorageClass.materialized = some StorageClass.virtual from classified)
        · change AList.lookup [(⟨0⟩, StorageClass.materialized)] root = some StorageClass.virtual at classified
          simp [AList.lookup, Ne.symm same] at classified
      · intro root classified
        by_cases same : root = ⟨0⟩
        · subst root
          cases (show some StorageClass.materialized = some StorageClass.virtual from classified)
        · refine ⟨?_, rfl, nofun⟩
          change AList.lookup [(⟨0⟩, dValue)] root = none
          simp [AList.lookup, Ne.symm same]
      · intro _ _
        rfl
      · intro root member
        cases List.mem_singleton.mp member
        exact .inr ⟨_, rfl, rfl⟩
    let graph := (destructureInput.functions[0]'(by decide)).2.2
    let block := graph.blocks[0]'(by change 0 < 1; decide)
    have stored : StoredInstRenaming destructureInput destructureOutput mainFn ⟨0⟩ 2
        ⟨origin, .destructure emptyPlace []⟩ :=
      buildSSA_destructureRenaming destructureBuilt.1 (fn := mainFn) (graph := graph) (block := block)
        rfl (.head _) rfl
    obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, derivation, _⟩ := stored
    have structural : InstRenames (language := L) destructureInput mainFn ⟨0⟩ 2 emptyRho
        ⟨origin, .destructure emptyPlace []⟩
        [.located origin (.destructure (.materialized emptyPlace.logical) [])] [] emptyRho :=
      derivation.emptyMaterializedDestructure
    have reached : memSem.finite destructureInput dBuilt := by
      exact ⟨_, Memory.execution_initial_iff.mpr rfl, .cons start (.cons construct (.nil _))⟩
    have progresses : ∃ next, memSem.step destructureInput dBuilt next := by
      by_cases advances : ∃ next, memSem.step destructureInput dBuilt next
      · exact advances
      · refine (safe dBuilt ⟨reached, fun next step => advances ⟨next, step⟩, ?_⟩).elim
        intro obs result
        have absent : destructureInput.hostedResult (language := L) dBuilt = none := by
          with_unfolding_all rfl
        have observed := Memory.execution_result_iff.mp result
        rw [absent] at observed
        cases observed
    obtain ⟨next, step⟩ := progresses
    obtain ⟨_, mode, outcome⟩ := (Memory.execution_step_iff.mp step).exists_outcome
    have executed : destructureInput.InstructionStep dBuilt _ false (.destructure emptyPlace []) mode :=
      outcome.instructionAt (block := block) rfl rfl
    have progress : ∃ next, destructureInput.InstructionStep dBuilt next false (.destructure emptyPlace []) false := by
      cases mode
      · exact ⟨_, executed⟩
      · obtain ⟨_, _, fields, _, _, _, extracted, writes, _⟩ := executed
        change some [] = some fields at extracted
        cases Option.some.inj extracted
        have impossible : true = false := (Memory.ParamOutcome.empty writes).2
        cases impossible
    obtain ⟨p, simulated, _⟩ := point.destructureEmpty progress structural tick
    have same : p = dSplit := by
      obtain ⟨value, read, fields, stored, readEq, _, extracted, writes, rfl⟩ := simulated
      change some (dValue, dMoved) = some (value, read) at readEq
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj readEq)
      change some [] = some fields at extracted
      cases Option.some.inj extracted
      exact congrArg MemoryRegisters.advance (Memory.ParamOutcome.empty writes).1
    subst p
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, simulated⟩
  have finishLifetime : memSem.step destructureInput dSplit dEnd := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, {dSplit with live := []},
      ⟨⟨.head _, rfl⟩, .inr ⟨rfl, .inl ⟨.scalar 0 1, rfl, rfl, rfl⟩⟩⟩, rfl⟩
  exact .cons start (.cons construct (.cons splitAggregate (.cons finishLifetime (.nil _))))

theorem destructureRefines : Refinement destructureInput destructureOutput := by
  intro safe
  exact closedFixture (destructureSource safe) (by with_unfolding_all rfl)
    destructureRun (by with_unfolding_all rfl) rfl safe


end ConcreteChecks.SSARenaming
