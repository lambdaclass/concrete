import ConcreteSpec.StageInterface

/-!
Equation-lemma owner of the sealed `ConcreteSpec.StageInterface` (ISS-0085; rule and gate in
`scripts/checks/compiler/import_fidelity.sh`): it realizes, once, the equation lemmas the sealed
module does not, until a reseal moves these lines into it.
-/

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.ParserView.invalidLocation.eq_1
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageInterface.eofFileSpan.eq_1
