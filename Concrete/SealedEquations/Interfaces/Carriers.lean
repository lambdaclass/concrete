import Concrete.Interfaces.Carriers
import Concrete.SealedEquations.Backend.LLVMIR
import ConcreteSpec.SealedEquations.StageInterface

/-! # Equation-lemma owner for the sealed `Concrete/Interfaces/Carriers.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `Concrete/Interfaces/Carriers.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `Concrete.Interfaces.Carriers`. It also imports the owners of its definer's sealed imports,
so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `Concrete.Interfaces.Carriers`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Account.sourcesOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.AtLang.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.occurrences._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.body.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.boundaryOrigins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.ending.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.id.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Block.params.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.WF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.blocks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.entry.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFGEdge.arguments.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFGEdge.target.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LCBInput.body.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LLVMInput.component.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LLVMInput.moduleAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LLVMModule.items.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LocatedOp.instruction.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LocatedOp.origin.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.declarations.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.entry.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.functions.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.mutableLocals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.project.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.signatures.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryPlace.logical.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Place.root.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Profile.backendTarget.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Profile.llvmDataLayout.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Profile.llvmTriple.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.occurrences.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.successors.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.successors.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.trapOrigin.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.trapOrigin._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.TrapEntry.diagnosticLine.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.sliceLoweringLanguage.eq_1
