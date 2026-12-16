import Concrete.Interfaces.Contracts

/-!
Equation-lemma owner of the sealed `Concrete.Interfaces.Contracts` (ISS-0085; rule and gate in
`scripts/checks/compiler/import_fidelity.sh`): it realizes, once, the equation lemmas the sealed
module does not, until a reseal moves these lines into it.
-/

#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.identities.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.identities.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Args.identities.eq_def
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins.match_1.congr_eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Terminator.origins.match_1.congr_eq_2
