import ConcreteSpec.Spec.GrammarVocab

/-! # Equation-lemma owner for the sealed `ConcreteSpec/Spec/GrammarVocab.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `ConcreteSpec/Spec/GrammarVocab.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `ConcreteSpec.Spec.GrammarVocab`. It also imports the owners of its definer's sealed
imports, so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `ConcreteSpec.Spec.GrammarVocab`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface0.Radix.basePrefix.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.Surface0.terminalFirstSlice.eq_1
