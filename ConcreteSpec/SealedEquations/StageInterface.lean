import ConcreteSpec.StageInterface
import ConcreteSpec.SealedEquations.Spec.Slice0Syntax

/-! # Equation-lemma owner for the sealed `ConcreteSpec/StageInterface.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `ConcreteSpec/StageInterface.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `ConcreteSpec.StageInterface`. It also imports the owners of its definer's sealed imports,
so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `ConcreteSpec.StageInterface`, once, so every importer shares one
-- realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionInput.CheckerRefuses.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.execution.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.failure.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.render.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.AdmissionView.slice.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreInput.checkStatic.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreInput.machineProgram.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.emptyStore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.hostedResult.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.hostedResult._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.CoreLanguage.hostedResult._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Declarations.emptyLinear.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Declarations.emptyLinear._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.activeOperation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.initial.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.MachineProgram.initial?.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.ParseRefusal.registeredRule.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Payload.execution.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Slice.val.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.bound.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.destination.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.destination._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.destination._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.expression.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.expression._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.rhs.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.target.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightBinding.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightEnd.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightExpr.integrated.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightExpr.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.decls.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.endingOrigin.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.machineBody.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.machineBody.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.owners.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightProgram.owners.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.StraightType.toCore.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Terminal.HasPayload.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.Terminal.HasPayload._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenStream.parserView.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenValue.fixed.congr_simp
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.TokenValue.kind.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEntry.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEval.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEval.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEval._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEval._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyEvaluate.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyExpression.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyOperand.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyPermit.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyPermit.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyPermitRead.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.earlyRead.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.slice0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage._sparseCasesOn_16.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceLanguage._sparseCasesOn_17.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.sliceOne.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.stmtOperations.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.stmtOperations.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.stmtOperations._sparseCasesOn_1.else_eq
