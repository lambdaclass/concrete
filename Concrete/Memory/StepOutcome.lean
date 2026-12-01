import Concrete.Interfaces.Contracts

/-! # Projections of one step's raw outcome

`StepOutcome` (Concrete/Interfaces/Contracts.lean) fetches the instruction or terminator at the
current PC. These lemmas project it and never mention `Step`, the committed step built on it: the
memory-exhaustion control (Concrete/Memory/TransferRollbackControl.lean) imports this module and is
rebuilt against mutants of `Step`, which must leave every module of its closure other than the
control itself type-correct (scripts/checks/compiler/memory_exhaustion_mutation.py checks that this
file names no `Step`). Reseal item: these lemmas move into Contracts.lean. -/

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

theorem StepOutcome.instructionAtWith {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {startDefinitions exhausting block op} (tick : memory.StepOutcome q next exhausting startDefinitions)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = some op) :
    memory.InstructionStepWith q next false startDefinitions op.instruction exhausting := by
  obtain ⟨_, lookup, body⟩ := tick
  cases Option.some.inj (lookup.symm.trans found)
  rw [pc] at body
  exact body

theorem StepOutcome.instructionAt {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {exhausting block op} (tick : memory.StepOutcome q next exhausting)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = some op) :
    memory.InstructionStep q next false op.instruction exhausting :=
  tick.instructionAtWith found pc

theorem StepOutcome.terminatorAt {memory : Memory lang profile} {q next : MemoryRegisters language profile}
    {startDefinitions exhausting block} (tick : memory.StepOutcome q next exhausting startDefinitions)
    (found : memory.blockAt q = some block) (pc : block.body[q.instruction]? = none) :
    memory.ControlStep q next block.ending exhausting := by
  obtain ⟨_, lookup, body⟩ := tick
  cases Option.some.inj (lookup.symm.trans found)
  rw [pc] at body
  exact body.2

end Concrete.Interfaces.Memory
