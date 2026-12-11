import ConcreteChecks.KernelRefl
import ConcreteChecks.StageInterfaces.Memory.EntryReentry

namespace StageInterfaceControls.DeadVirtualWrite
open Concrete Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
open StageInterfaceControls.EntryReentry

private abbrev P : Profile := profile
private def p : MemoryPlace EarlyTy u8 := ⟨⟨⟨0⟩, []⟩, .virtual⟩
private def op : MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8]) p ()
    (.cons (.literal ⟨[20]⟩) (.cons (.literal ⟨[22]⟩) .nil)) [] []
private def blk : EarlyMemBlock slice0 :=
  ⟨⟨0⟩, [], [⟨origin, op⟩], .ret (some ⟨u8, .literal ⟨[42]⟩⟩), []⟩
private def input : EarlyMem slice0 P :=
  { project := base.project, entry := base.entry
    signatures := [(base.entry, ⟨[], some u8⟩)]
    functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[blk]⟩)]
    storage := [(base.entry, [(⟨0⟩, .virtual)])]
    layouts := [] }

theorem admitted : input.HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

private abbrev St := MemoryRegisters L P
private abbrev source := Interfaces.Memory.Execution (language := L) (lang := low) (profile := P)
private def init : St := input.entryState (language := L)
theorem source_no_result : input.hostedResult (language := L) init = none :=
  by with_unfolding_all rfl

theorem source_no_step (next : St) : ¬ source.step input init next := by
  intro step
  have hstep : input.Step init next := by
    with_unfolding_all exact Memory.execution_step_iff.mp step
  unfold Memory.Step at hstep
  simp only [show init.resourceExhausted = false from rfl, Bool.false_eq_true, ↓reduceIte] at hstep
  split at hstep
  · obtain ⟨_, state, outcome⟩ := hstep
    have bad := outcome.instructionAt (block := blk) (op := ⟨origin, op⟩) rfl rfl
    obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, forbidden, _⟩ := bad
    exact forbidden
  · have bad := hstep.instructionAt (block := blk) (op := ⟨origin, op⟩) rfl rfl
    obtain ⟨_, after, _, produced, _, changed, _, hread, _, _, hop, _, hwrite, _⟩ := bad
    have read : after = init := by
      with_unfolding_all exact (Prod.mk.inj (Option.some.inj hread)).2.symm
    subst after
    have same : changed = Memory.operationStore init false := hop.2.2.2.symm
    rw [same] at hwrite
    have id : Memory.applyOperation init false (Memory.operationStore init false) = init :=
      Memory.applyOperation_id rfl
    change input.Writes (Memory.applyOperation init false (Memory.operationStore init false)) p _ _ at hwrite
    rw [id] at hwrite
    have noWrite : input.writeValue (language := L) init p produced = none := by with_unfolding_all rfl
    have impossible := noWrite.symm.trans hwrite.2.2.1
    cases impossible

/-- Formation admits this input. The registered producer refuses because the
ordinary write would otherwise be replaced by a register definition. -/
theorem registered_refuses_dead_write :
    (registry referencePasses).buildSSA.run input = .error lifetimeRefusal ∧
      (registry referencePasses).buildSSA.refusal input lifetimeRefusal := by
  exact ⟨by with_unfolding_all rfl, .inr (.inl ⟨_, _, rfl⟩)⟩

private def flag : MemoryPlace EarlyTy low.bool := ⟨⟨⟨1⟩, []⟩, .virtual⟩

private def paired (starts : List PlaceId) : EarlyMem slice0 P :=
  let add : MemoryInst low := .addWithOverflow .u8 p flag (.literal ⟨[20]⟩) (.literal ⟨[22]⟩)
  let body := starts.map (fun root => ⟨origin, MemoryInst.beginLifetime root⟩) ++ [⟨origin, add⟩]
  let block := {blk with body}
  { input with
    functions := [(base.entry, [(⟨0⟩, u8), (⟨1⟩, low.bool)], ⟨⟨0⟩, #[block]⟩)]
    storage := [(base.entry, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] }

/-- Both checked-add destinations are ordinary writes in source Memory. -/
theorem registered_requires_both_paired_destinations :
    let edge := (registry referencePasses).buildSSA
    edge.run (paired [⟨0⟩]) = .error lifetimeRefusal ∧
      edge.run (paired [⟨1⟩]) = .error lifetimeRefusal ∧
      (edge.run (paired [⟨0⟩, ⟨1⟩])).isOk = true := by
  exact ⟨by kernel_rfl, by kernel_rfl, by kernel_rfl⟩

end StageInterfaceControls.DeadVirtualWrite
