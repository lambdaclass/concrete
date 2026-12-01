import Concrete.Interfaces.Contracts

/-! # Equation-lemma owner for sealed interface definitions (ISS-0085)

The unfolding equations below belong next to their definitions in the sealed
`Concrete/Interfaces/Contracts.lean` and `Concrete/Interfaces/Formation.lean`. Until a reseal moves
them there, this module realizes them once, and every module that unfolds these definitions imports
it, so all importers share one realization (rule in `scripts/checks/compiler/f31_census.sh`).
A module that unfolds them without importing this one realizes its own copy, with private match
support, and the import-fidelity census rejects it. The local attributes end with the section. -/

namespace Concrete.Interfaces

section
attribute [local simp] Memory.readArgs.eq_def Memory.readArgs.eq_1
attribute [local simp] Memory.readOperands.eq_def Memory.readOperands.eq_1
attribute [local simp] Memory.instructionTrap.eq_def Memory.instructionTrap.eq_1
attribute [local simp] Terminator.origins.eq_def Terminator.origins.eq_1
attribute [local simp] opcodeSignatureOk.eq_def opcodeSignatureOk.eq_1
end

end Concrete.Interfaces
