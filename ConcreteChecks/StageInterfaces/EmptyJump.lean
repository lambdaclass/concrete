import Concrete.Memory.Execution
import ConcreteChecks.StageInterfaces.DetChain

namespace StageInterfaceControls
open Concrete Concrete.Interfaces Concrete.Contracts ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A jump with no arguments to a parameterless block has exactly one successor. -/
theorem emptyJump {ssa : LegacySSA lang profile} {s : MemoryRegisters language profile}
    {src dst : MemoryBlock lang} {id : BlockId}
    (running : s.resourceExhausted = false)
    (ready : ∀ o, ¬ (LegacySSA.Execution (language := language)).result ssa s o)
    (here : (ssa.memoryView (language := language)).blockAt s = some src)
    (pc : s.instruction = src.body.length) (jump : src.ending = .jump ⟨id,[]⟩)
    (there : (ssa.memoryView (language := language)).blockAt {s with block := id} = some dst)
    (empty : dst.params = [])
    (trace : (LegacySSA.Execution (language := language)).trace ssa s =
      (LegacySSA.Execution (language := language)).trace ssa {s with block := id, instruction := 0}) :
    let sem := LegacySSA.Execution (language := language)
    let next : MemoryRegisters language profile := {s with block := id,instruction := 0}
    sem.step ssa s next ∧ ∀ q, sem.step ssa s q → q = next := by
  let m := ssa.memoryView (language := language)
  let next : MemoryRegisters language profile := {s with block := id,instruction := 0}
  have endAt : src.body[s.instruction]? = none := List.getElem?_eq_none (by omega)
  have normal : m.StepOutcome s next false true := by
    refine ⟨src,here,?_⟩
    rw [endAt]
    refine ⟨pc,?_⟩
    rw [jump]
    exact ⟨[],s,dst,rfl,there,by simp [empty],by rw [empty]; exact Memory.WriteParams.nil _⟩
  have invert {q ex} (out : m.StepOutcome s q ex true) : q = next ∧ ex = false := by
    have ctl := out.terminatorAt here endAt
    rw [jump] at ctl
    obtain ⟨vs,st,b,rd,hb,_,write⟩ := ctl
    have eq : some ([],s) = some (vs,st) := rd
    cases Option.some.inj eq
    cases Option.some.inj (there.symm.trans hb)
    rw [empty] at write
    cases ex with
    | false => cases write; exact ⟨rfl,rfl⟩
    | true => exact (write.2.2 trivial).elim
  constructor
  · refine ⟨Option.eq_none_iff_forall_ne_some.mpr ready,?_,[],by rw [List.append_nil]; with_unfolding_all exact trace⟩
    change m.Step s next true
    simpa only [Memory.Step,running,show next.resourceExhausted = false from running,Bool.false_eq_true,↓reduceIte] using normal
  · intro q step
    have raw : m.Step s q true := step.2.1
    exact (invert (raw.normal fun _ bad => Bool.noConfusion (invert bad).2)).1

end StageInterfaceControls
