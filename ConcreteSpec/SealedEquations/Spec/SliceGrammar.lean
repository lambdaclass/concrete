import ConcreteSpec.Spec.SliceGrammar
import ConcreteSpec.SealedEquations.Spec.EarlyProposal
import ConcreteSpec.SealedEquations.Spec.GrammarData
import ConcreteSpec.SealedEquations.Spec.GrammarVocab
import ConcreteSpec.SealedEquations.StageGrammarCore
import ConcreteSpec.SealedEquations.StageInterface

/-! # Equation-lemma owner for the sealed `ConcreteSpec/Spec/SliceGrammar.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `ConcreteSpec/Spec/SliceGrammar.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `ConcreteSpec.Spec.SliceGrammar`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `ConcreteSpec.Spec.SliceGrammar`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_10.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_11.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_12.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_8.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0._sparseCasesOn_9.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom1.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom1._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom1._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom1._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody0.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody0._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody0._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody1.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeDecls1.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeDecls1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeDecls1._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr0.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr0._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr1.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeProduct0.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeProduct0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeProduct0._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeProduct0._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_2.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement0._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement1._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement1._sparseCasesOn_6.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement1._sparseCasesOn_7.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeStatement1._sparseCasesOn_8.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail0.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail0._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail0._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail1.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSurface0.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSurface0._sparseCasesOn_3.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSurface0._sparseCasesOn_4.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSurface0._sparseCasesOn_5.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSurface1.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.earlyMalformedRule.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.earlyProductionFirstSlice.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.earlyProductionFirstSlice._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.earlyUnsupportedLiteralRule.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.earlyUnsupportedProductionRule.eq_1
