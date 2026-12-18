import Concrete.Interfaces.Pipeline

/-!
Equation-lemma owner of the sealed `Concrete.Interfaces.Pipeline` (ISS-0085; rule and gate in
`scripts/checks/compiler/import_fidelity.sh`): it realizes, once, the equation lemmas the sealed
module does not, until a reseal moves these lines into it.
-/

#guard_msgs (drop info) in #print axioms Concrete.Interfaces.parserEntry.congr_simp
