import Concrete.Interfaces.Formation
import Concrete.SealedEquations.Interfaces.Carriers

/-! # Equation-lemma owner for the sealed `Concrete/Interfaces/Formation.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `Concrete/Interfaces/Formation.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `Concrete.Interfaces.Formation`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `Concrete.Interfaces.Formation`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.promotionPlaces.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.AtLang.originOf.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIRTerm.regReads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.BIRTerm.successors.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefPoint.strictlyBefore.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DefSite.DominatesUse.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryBlock.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryInst.formationFacts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.formationOperand.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryRead.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.formationOperands.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MemoryTerm.promotionPlaces.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Reachable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofBIR.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.ofSSA.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RegTerminator.reads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.expandGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.functionDefTable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.isIntType.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opcodeSignatureOk.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opcodeSignatureOk.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.opcodeSignatureOk._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.placeValid.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.reachGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.typeValid.eq_1
