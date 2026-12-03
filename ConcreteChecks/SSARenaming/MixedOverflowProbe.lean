import ConcreteChecks.SSARenaming.Execution

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (low L origin u8)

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
theorem mixedOverflowNoExistingDestinationState (p q : State) :
    ¬ ExistingDestinationState input target p q (bytePlace 0) (.place (bytePlace 0).logical) := by
  intro ready
  have same := ready.1.types mainFn ⟨10⟩
  change (none : Option EarlyTy) = some (.scalar .bool) at same
  cases same

/-- Once the preserved sum root is live, the sum-readiness field would force
the impossible whole-frame metadata equality. Both operands are literals. -/
theorem mixedOverflowNoStepPremises (p q : State) (live : (⟨0⟩ : PlaceId) ∈ q.live)
    (related : State → State → Prop) :
    ¬ OverflowState input target 1 p q .u8 (bytePlace 0) flag (literalByte 1) (literalByte 2)
      (.place (bytePlace 0).logical) (.reg ⟨0⟩) (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) related := by
  intro premises
  apply mixedOverflowNoExistingDestinationState p q
  refine premises.sumReady (byte 1) p (byte 2) p q q ?_ ?_ ?_
  · with_unfolding_all rfl
  · with_unfolding_all rfl
  · change (if q.live.contains ⟨0⟩ then q = q else target.Begins q ⟨0⟩ q)
    simp only [List.contains_iff_mem.mpr live, ite_true]

private abbrev view := output.regView (language := L)

private def reserveSum (q : State) : State :=
  let ptr : ConcreteSpec.Core.Mem.Ptr := ⟨⟨0⟩, 1, some ⟨0⟩⟩
  {q with
    live := [⟨0⟩]
    materialized := [(⟨0⟩, ⟨ptr, 1, 1⟩)]
    bytes := ⟨[(⟨0⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ 1 1 1)], 1⟩}

/-- Both executions reach the checked instruction with the same live sum
allocation. The source also begins the virtual flag's lifetime. -/
theorem mixedOverflowReachable :
    ∃ p q : State,
      memSem.finite input p ∧ ssaSem.finite output q ∧
      p.instruction = 2 ∧ q.instruction = 1 ∧
      p.materialized = q.materialized ∧ p.bytes = q.bytes ∧ (⟨0⟩ : PlaceId) ∈ q.live := by
  let start := input.entryState (language := L)
  let head : State := {view.entryState with block := ⟨0⟩}
  let sourceSum := (reserveSum start).advance
  let flagOpen : State := {sourceSum with live := ⟨10⟩ :: sourceSum.live}
  let p := MemoryRegisters.advance (language := L) flagOpen
  let q := (reserveSum head).advance
  have beginSource : input.Begins start ⟨0⟩ (reserveSum start) := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have beginFlag : input.Begins sourceSum ⟨10⟩ {sourceSum with live := ⟨10⟩ :: sourceSum.live} := by
    with_unfolding_all exact ⟨by decide, .inl ⟨rfl, rfl⟩⟩
  have beginTarget : target.Begins head ⟨0⟩ (reserveSum head) := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  with_unfolding_all refine ⟨p, q, ⟨start, Memory.execution_initial_iff.mpr rfl, ?_⟩,
    ⟨view.entryState, SSA.execution_initial_iff.mpr rfl, ?_⟩, rfl, rfl, rfl, rfl, .head _⟩
  · refine .cons (b := sourceSum) (Memory.execution_step_iff.mpr ?_)
      (.cons (Memory.execution_step_iff.mpr ?_) (.nil _))
    · with_unfolding_all exact ⟨_, rfl, _, beginSource, rfl⟩
    · with_unfolding_all exact ⟨_, rfl, _, beginFlag, rfl⟩
  · refine .cons (b := head) (SSA.execution_step_iff.mpr ?_)
      (.cons (SSA.execution_step_iff.mpr ?_) (.nil _))
    · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
    · with_unfolding_all exact ⟨_, _, rfl, rfl, _, beginTarget, rfl⟩

#guard_msgs (drop info) in #print axioms mixedOverflowAdmitted
#guard_msgs (drop info) in #print axioms mixedOverflowBuilt
#guard_msgs (drop info) in #print axioms mixedOverflowNoStepPremises
#guard_msgs (drop info) in #print axioms mixedOverflowReachable

end ConcreteChecks.SSARenaming
