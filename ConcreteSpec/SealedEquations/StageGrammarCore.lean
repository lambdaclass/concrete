import ConcreteSpec.StageGrammarCore

/-!
Equation-lemma owner of the sealed `ConcreteSpec.StageGrammarCore` (ISS-0085; rule and gate in
`scripts/checks/compiler/import_fidelity.sh`): it realizes, once, the equation lemmas the sealed
module does not, until a reseal moves these lines into it.
-/

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.ParserEngine.run.eq_1
