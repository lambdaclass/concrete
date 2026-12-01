import Concrete.Interfaces.Pipeline
import Concrete.SealedEquations.Interfaces.Contracts
import Concrete.SealedEquations.Interfaces.Formation

/-! # Equation-lemma owner for the sealed `Concrete/Interfaces/Pipeline.lean` (ISS-0085)

A sealed module cannot realize the equation lemmas of its own definitions. Until a reseal moves the
lines below into `Concrete/Interfaces/Pipeline.lean`, this module realizes the ones other modules
use, and every module that uses them imports it, so all importers share one realization. The
owner-completeness gate in `scripts/checks/compiler/import_fidelity.sh` names this module as the
owner of `Concrete.Interfaces.Pipeline`. It also imports the owners of its definer's sealed imports,
so the lemmas it generates find theirs already realized. -/

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- realizes the equation lemmas of `Concrete.Interfaces.Pipeline`, once, so every importer shares
-- one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.AtLang.entry.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.DeclarationsWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.HandoffWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.PromotionWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.Memory.ViewWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MutableLocalsWF.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SSA.WF.eq_1
