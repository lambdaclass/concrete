import ConcreteChecks.SSARenaming.Execution

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ConcreteSpec.Transition (Steps)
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

/-- The registered destructure output has a closed run returning 42. -/
theorem destructureRun :
    ∃ output last, edge.run destructureInput = .ok output ∧
      ClosedRun ssaSem output (output.regView (language := L)).entryState last (returned 42) := by
  refine ⟨destructureOutput, dEnd, destructureBuilt.1, ?_⟩
  have step₀ := closedTick (s := destructureOutput) rfl rfl dPrologue
  have step₁ := closedTick (s := destructureOutput) rfl rfl dStart
  have step₂ := closedTick (s := destructureOutput) rfl rfl dConstruct
  have step₃ := closedTick (s := destructureOutput) rfl rfl dDestructure
  have step₄ := closedTick (s := destructureOutput) rfl rfl dFinishLifetime
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr (by with_unfolding_all rfl)))))))

private theorem sourceSplit : ∀ n mode, destructureInput.StepOutcome (language := L) dBuilt n mode ↔ mode = false ∧ n = dSplit := by
  intro n mode
  refine (memoryInstructionOutcome (memory := destructureInput) (p := dBuilt) (n := n) (mode := mode)
    (inst := ⟨origin, .destructure emptyPlace []⟩) rfl rfl).trans ?_
  change destructureInput.InstructionStep dBuilt n false (.destructure emptyPlace []) mode ↔ _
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

private theorem dSourceRun : ClosedRun memSem destructureInput
    (destructureInput.entryState (language := L)) dEnd (returned 42) := by
  have initial : destructureInput.entryState (language := L) = dHead := by with_unfolding_all rfl
  rw [initial]
  have begun : destructureInput.InstructionStep (language := L) dHead dOpen false (.beginLifetime ⟨0⟩) false :=
    ⟨{dHead with live := [⟨0⟩]}, ⟨by decide, .inr ⟨rfl, .scalar 0 1, rfl, .inl ⟨rfl, rfl⟩⟩⟩, rfl⟩
  have constructed : destructureInput.InstructionStep (language := L) dOpen dBuilt false
      (.op (opcode := .named ⟨"constructEmpty"⟩) (types := []) emptyPlace () .nil [] []) false :=
    ⟨[], dOpen, [], dValue, [], Memory.operationStore dOpen false, dStored,
      rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, dWrite, rfl⟩
  have ended : destructureInput.InstructionStep (language := L) dSplit dEnd false (.endLifetime ⟨0⟩) false := by
    have atTarget := by with_unfolding_all exact viewOutcome (rv := dView) (q := dSplit) (n := dEnd) (mode := false) rfl rfl
    exact atTarget.mp ((dFinishLifetime dEnd false).mpr ⟨rfl, rfl⟩)
  obtain ⟨s₀, u₀⟩ := closedZeroOrVirtualBegin (memory := destructureInput) (q := dHead) (root := ⟨0⟩) (origin := origin)
    rfl rfl rfl rfl (fun layout lookup => by
      have eq : some (.scalar 0 1 : Layout) = some layout := lookup
      cases Option.some.inj eq
      rfl) begun
  obtain ⟨s₁, u₁⟩ := closedOrdinaryOperation (memory := destructureInput) (origin := origin)
    rfl rfl rfl rfl constructed
  obtain ⟨s₂, u₂⟩ := closedMemoryTick rfl rfl sourceSplit
  obtain ⟨s₃, u₃⟩ := closedLifetimeEnd (memory := destructureInput) (origin := origin)
    rfl rfl rfl rfl (fun _ _ _ _ => rfl) ended
  exact .next s₀ u₀ (.next s₁ u₁ (.next s₂ u₂ (.next s₃ u₃
    (.finish (Memory.execution_result_iff.mpr (by with_unfolding_all rfl))))))

theorem destructureSourceRun :
    ProgramSafe memSem destructureInput ∧ memSem.observes destructureInput (returned 42) := by
  obtain ⟨path, result⟩ := dSourceRun.steps
  exact ⟨dSourceRun.safe (fun _ => Memory.execution_initial_iff.mp),
    ⟨dEnd, ⟨_, Memory.execution_initial_iff.mpr rfl, path⟩, result⟩⟩

end ConcreteChecks.SSARenaming
