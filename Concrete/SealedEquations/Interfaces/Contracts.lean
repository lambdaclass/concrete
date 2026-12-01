import Concrete.Interfaces.Contracts
import Concrete.SealedEquations.Backend.LCBJob
import Concrete.SealedEquations.Interfaces.Formation

/-! # Equation-lemma owner for the sealed `Concrete/Interfaces/Contracts.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `Concrete/Interfaces/Contracts.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `Concrete.Interfaces.Contracts`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `Concrete.Interfaces.Contracts`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.entryState.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.operand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.origins._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIR.registerRead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BindingEvent.Ready.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BindingEvent.after.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.CFG.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LayoutsMatch.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.LexRefuses.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.operations.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.operations._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIR.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ControlStep.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.InstructionStep.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.InstructionStepWith.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.LayoutsWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.MatchingResult.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.OpSignaturesWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ParamSpaceFits.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ReservationsFit.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.SignatureMatches._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.Step.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.TablesWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.TransferCheckpoint.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.applyOperation.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.atOffset.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.blockAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.byteRuns.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.classAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.endOwnerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.fieldRange.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.firstTrap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.freshLayouts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.graphAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.initializedAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.instructionTrap.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.instructionTrap.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.instructionTrap._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.layoutAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadBacking.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadMaterialized.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.loadValue.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.markWritten.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.materializedMutableLocals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.mayInitialize.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ownerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.rangeAt.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readArgs.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readOperands.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.readOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.replaceLocal.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.resident.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.rootType.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.storeRuns.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.terminalObservation._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.transferCeiling.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.validPlace.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.writeOwnerView.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.zeroRoot.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryFrame.backingRanges.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.HasResidualAdd.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.HasResidualAdd._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.HasResidualAdd._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.HasResidualAdd._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.PreservesOrigins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.ReadImage.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.viewTerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAEnv.bindParams.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAEnv.bindParams.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAEnv.empty.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAEnv.set.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.IsPlainAdd.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSAInst.IsPlainAdd._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.WriteDest.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.cfgBindingStarts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.isLLVMBodyHeader.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.launcherItems.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.llvmModuleDefines.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.llvmModuleGlobals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.trapDiagnostic.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyArg.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyArgs.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyInst.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyLocals.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyParam.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyPlace.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.classifyTerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.storageClass.eq_1
