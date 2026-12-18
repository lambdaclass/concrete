import ConcreteSpec.Proofs.GrammarPrediction
import ConcreteSpec.Proofs.EarlyProposal
import ConcreteSpec.Proofs.GrammarData
import ConcreteSpec.Proofs.Hybrid
import ConcreteSpec.Proofs.Memory
-- The specification of the new compiler. Start with ConcreteSpec/README.md.
-- The rules and their examples: ConcreteSpec/Spec.lean. The proofs: ConcreteSpec/Proofs/.
import ConcreteSpec.Spec
import ConcreteSpec.Spec.Slice0Observation
import ConcreteSpec.Tactics
import ConcreteSpec.Proofs.Examples
import ConcreteSpec.Proofs.Authority
import ConcreteSpec.Proofs.Observe
import ConcreteSpec.Proofs.Slice0
import ConcreteSpec.Proofs.Surface0
import ConcreteSpec.Proofs.LL1
import ConcreteSpec.Surface1
import ConcreteSpec.Proofs.Surface1
import ConcreteSpec.Proofs.Rep
import ConcreteSpec.Proofs.Borrow

import ConcreteSpec.Diagnostics
import ConcreteSpec.Proofs.LocalIdentity
import ConcreteSpec.Proofs.Scalar
import ConcreteSpec.Proofs.Ident
import ConcreteSpec.Proofs.Exec
import ConcreteSpec.Proofs.Const
import ConcreteSpec.Proofs.Own
import ConcreteSpec.Proofs.Accounting
import ConcreteSpec.Proofs.OwnErasure

import ConcreteSpec.StageInterface
import ConcreteSpec.StageGrammar
import ConcreteSpec.Proofs.StageParser
import ConcreteSpec.Surface1Elaboration
import ConcreteSpec.Proofs.Surface1Preparation
import ConcreteSpec.Proofs.Surface1Execution
import ConcreteSpec.Proofs.CoreRefusal
import ConcreteSpec.Admission
import ConcreteSpec.Admission.Controls
import ConcreteSpec.IntegratedCore
import ConcreteSpec.CoreEquations
import ConcreteSpec.SealedEquations.StageGrammarCore
import ConcreteSpec.SealedEquations.StageInterface
import ConcreteSpec.SealedEquations.Spec.SliceGrammar
import ConcreteSpec.Conformance
import ConcreteSpec.Conformance.Slice1
