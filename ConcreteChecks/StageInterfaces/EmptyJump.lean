import Concrete.Memory.Execution
import ConcreteChecks.StageInterfaces.DetChain

namespace StageInterfaceControls
open Concrete Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Evaluate a fixture whose decoded body consists of the listed located operations. -/
theorem locatedOutcomeAt {rv : RegView lang profile} {s q : MemoryRegisters language profile}
    {ex : Bool} (block : MemoryBlock lang)
    (body : rv.bodyAt s.frame s.block =
      some (block.body.map fun op => RegOp.located op.origin op.instruction))
    (lookup : rv.metaView.blockAt s = some {block with body := []}) :
    rv.StepOutcome s q ex ↔
      match block.body[s.instruction]? with
      | some op => rv.metaView.InstructionStepWith s q false true op.instruction ex
      | none => s.instruction = block.body.length ∧ rv.metaView.ControlStep s q block.ending ex := by
  constructor
  · rintro ⟨ops, found, gotBody, gotBlock, step⟩
    cases Option.some.inj (body.symm.trans gotBody)
    cases Option.some.inj (lookup.symm.trans gotBlock)
    simp only [List.getElem?_map, List.length_map] at step
    cases fetched : block.body[s.instruction]? <;> simpa [fetched, RegView.opStep] using step
  · intro step
    refine ⟨_, _, body, lookup, ?_⟩
    simp only [List.getElem?_map, List.length_map]
    cases fetched : block.body[s.instruction]? <;> simpa [fetched, RegView.opStep] using step

/-- A jump with no arguments to a parameterless block has exactly one successor. -/
theorem emptyJump {ssa : SSA lang profile} {s : MemoryRegisters language profile}
    {src dst : MemoryBlock lang} {id : BlockId}
    (running : s.resourceExhausted = false)
    (ready : ∀ o, ¬ (SSA.Execution (language := language)).result ssa s o)
    (here : (ssa.regView (language := language)).metaView.blockAt s = some src)
    {ops : List (MemoryViewOp lang)}
    (body : (ssa.regView (language := language)).bodyAt s.frame s.block = some ops)
    (pc : s.instruction = ops.length) (jump : src.ending = .jump ⟨id,[]⟩)
    (there : (ssa.regView (language := language)).metaView.blockAt {s with block := id} = some dst)
    (empty : dst.params = [])
    (trace : (SSA.Execution (language := language)).trace ssa s =
      (SSA.Execution (language := language)).trace ssa {s with block := id, instruction := 0}) :
    let sem := SSA.Execution (language := language)
    let next : MemoryRegisters language profile := {s with block := id,instruction := 0}
    sem.step ssa s next ∧ ∀ q, sem.step ssa s q → q = next := by
  let view := ssa.regView (language := language)
  let next : MemoryRegisters language profile := {s with block := id, instruction := 0}
  have endAt : ops[s.instruction]? = none := List.getElem?_eq_none (by omega)
  have normal : view.StepOutcome s next false := by
    refine ⟨ops, src, body, here, ?_⟩
    rw [endAt]
    refine ⟨pc, ?_⟩
    rw [jump]
    exact ⟨[], s, dst, rfl, there, by simp [empty], by rw [empty]; exact Memory.WriteParams.nil _⟩
  have invert {q ex} (out : view.StepOutcome s q ex) : q = next ∧ ex = false := by
    obtain ⟨ops', src', foundBody, foundBlock, run⟩ := out
    cases Option.some.inj (body.symm.trans foundBody)
    cases Option.some.inj (here.symm.trans foundBlock)
    rw [endAt] at run
    have ctl := run.2
    rw [jump] at ctl
    obtain ⟨vs, st, b, rd, hb, _, write⟩ := ctl
    cases Option.some.inj (show some ([], s) = some (vs, st) from rd)
    cases Option.some.inj (there.symm.trans hb)
    rw [empty] at write
    cases ex with
    | false => cases write; exact ⟨rfl, rfl⟩
    | true => exact (write.2.2 trivial).elim
  have tick : view.Step s next := by
    simpa only [RegView.Step, running, show next.resourceExhausted = false from running,
      Bool.false_eq_true, ↓reduceIte] using normal
  refine ⟨⟨Option.eq_none_iff_forall_ne_some.mpr (by with_unfolding_all exact ready), tick, [], by rw [List.append_nil]; with_unfolding_all exact trace⟩, ?_⟩
  intro q step
  have raw := SSA.execution_step_iff.mp step
  unfold RegView.Step at raw
  simp only [running, Bool.false_eq_true, ↓reduceIte] at raw
  split at raw
  · obtain ⟨_, _, impossible⟩ := raw
    exact (Bool.noConfusion (invert impossible).2)
  · exact (invert raw).1

end StageInterfaceControls
