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
published (`recordFor`). -/
private def downgraded : Option Receipt := recordFor .checked .x86_64Linux otherBody

/-- The kernel evaluates the run on `x86_64-linux`, the record and the limits: the record is within
the limits. -/
private theorem downgraded_within :
    withRun .x86_64Linux false (fun _ => true) = true ∧
      (downgraded.map fun r => Records.within (Records.receiptFile.encode r)) = some true := by
  decide +kernel

-- Replayed for the target it records it passes: on a recorded receipt within the limits the checked
-- term is exactly `kernelBody` (`recordFor_check`), which assembles nothing on the compatibility path.
-- Replayed for `aarch64-macos`, with every other input the same, it is refused, and by the target
-- check: the recorded target (`recordFor_certificate`) is not the verifier's, which the term checks
-- before it selects, runs or assembles anything (the kernel does not evaluate the compatibility
-- emitter that assembling the recorded run's output for the verified path would reach).
example : (downgraded.map (replay (build .checked .x86_64Linux otherBody))) = some true ∧
    (downgraded.map (replay (build .checked .aarch64Macos otherBody))) = some false := by
  obtain ⟨ran, within⟩ := downgraded_within
  cases recorded : downgraded with
  | none => rw [recorded] at within; cases within
  | some r =>
    rw [recorded] at within
    simp only [Option.map_some, Option.some.injEq] at within ⊢
    refine ⟨(recordFor_check ran claimFor_format.1 recorded within).trans ran, ?_⟩
    have target := (recordFor_certificate ran recorded).2
    exact Replay.check_refused fun _ _ checks => nomatch target ▸ checks.2.2.2.2.2.1

/-! ## The verifier's route -/

/-- The registration selects no claim of the checked key at the unchecked key. -/
private theorem checked_unselected :
    (Driver.selectClaim registry (key .unchecked) ⟨Premises.RegistryLCBProfile (profile .aarch64Macos), rfl⟩
      claim matches .error _) = true := by
  decide +kernel

-- The checked receipt's file, replayed for the unchecked route, is refused by selection: the term
-- selects the verifier's key, and the receipt's claim is the checked key's
-- (`Produce.lcbPublish_certificate`, `Driver.selectClaim`). Every other input is the positive control's.
example : replay (build .unchecked .aarch64Macos bodyFile) receipt = false := by
  obtain ⟨claimed, profiled⟩ := Produce.lcbPublish_certificate publication_eq
  exact Replay.check_unselected profiled claimed checked_unselected

end ConcreteChecks.Evidence.Replay
