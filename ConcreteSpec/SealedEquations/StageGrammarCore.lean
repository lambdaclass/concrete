import ConcreteSpec.StageGrammarCore
import ConcreteSpec.SealedEquations.Spec.GrammarData
import ConcreteSpec.SealedEquations.Spec.TableVerifier
import ConcreteSpec.SealedEquations.Spec.VerifyMachine
import ConcreteSpec.SealedEquations.StageInterface

/-! # Equation-lemma owner for the sealed `ConcreteSpec/StageGrammarCore.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `ConcreteSpec/StageGrammarCore.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `ConcreteSpec.StageGrammarCore`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `ConcreteSpec.StageGrammarCore`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.CheckedTable.mk.congr_simp
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.ParseCursor.require.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.SharedGrammar.grammar.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.SharedGrammar.rawGrammar.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.acceptedRank.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.zeroTokenStepBound.eq_def
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.zeroTokenStepBound.eq_1
