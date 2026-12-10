import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Kernel replay controls: the unchecked build's publication (R-0743 step 7d.4)

The producer's publication of the unchecked build, replayed for the unchecked and the checked
route. The fixtures and the producer route are `ConcreteChecks.Evidence.Replay`'s (header); the
checked receipt replayed for the unchecked route is `ConcreteChecks.Evidence.Replay.Target`.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

-- The downgrade in the other direction: the producer's publication of the unchecked build (its body
-- and receipt, `Produce.lcbPublish`) passes for the unchecked route and is refused for the checked
-- route, the key a verifier of the checked guarantee names. Every other input is the same.
example : ((publicationFor .unchecked).map fun p => replay (build .unchecked .aarch64Macos p.1) p.2) = some true ∧
    ((publicationFor .unchecked).map fun p => replay (build .checked .aarch64Macos p.1) p.2) = some false := by
  decide +kernel

end ConcreteChecks.Evidence.Replay
