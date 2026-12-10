import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Kernel replay controls: the verifier's target and route (R-0743 step 7d.4)

The target and route the verifier checks are its inputs, not the record's. The fixtures and the
producer route are `ConcreteChecks.Evidence.Replay`'s (header); the unchecked build's publication
replayed for both routes is `ConcreteChecks.Evidence.Replay.Route`.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-! ## The verifier's target

The target whose build the verifier checks is its input, not the record's: a recorded target
choosing the lowering path would let a receipt recording the compatibility path skip the body check
on a verified target (round 6, agy finding 2). -/

/-- The receipt recorded, without the producer's guards, for the run at the production profile of
`x86_64-linux` (the compatibility path, on which replay assembles no body) with the other body
published. -/
private def downgraded : Option Receipt :=
  withRun .x86_64Linux none fun c =>
    Produce.lcbRecord (build .checked .x86_64Linux otherBody) claim (profile .x86_64Linux) [] c.bir c.output

-- Replayed for the target it records it passes; replayed for `aarch64-macos`, with every other input
-- the same, it is refused: the recorded target is not the verifier's, which the term checks before it
-- selects, runs or assembles anything (the kernel does not evaluate the compatibility emitter that
-- assembling the recorded run's output for the verified path would reach).
example : (downgraded.map (replay (build .checked .x86_64Linux otherBody))) = some true ∧
    (downgraded.map (replay (build .checked .aarch64Macos otherBody))) = some false := by
  decide +kernel

/-! ## The verifier's route -/

-- The checked receipt's file, replayed for the unchecked route, is refused: the term selects the
-- verifier's key, and the receipt's claim is the checked key's (`Driver.selectClaim`). Every other
-- input is the positive control's.
example : replay (build .unchecked .aarch64Macos bodyFile) receipt = false := by decide +kernel

end ConcreteChecks.Evidence.Replay
