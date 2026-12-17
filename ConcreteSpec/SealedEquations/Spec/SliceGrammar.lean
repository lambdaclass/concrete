import ConcreteSpec.Spec.SliceGrammar

/-!
Equation-lemma owner of the sealed `ConcreteSpec.Spec.SliceGrammar` (ISS-0085; rule and gate in
`scripts/checks/compiler/import_fidelity.sh`): it realizes, once, the equation lemmas the sealed
module does not, until a reseal moves these lines into it.
-/

#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0.induct
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeAtom0.mutual_induct
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeBody0.induct
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeExpr0.induct
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeProduct0.induct
#guard_msgs (drop info) in #print axioms ConcreteSpec.StageGrammar.decodeSumTail0.induct
