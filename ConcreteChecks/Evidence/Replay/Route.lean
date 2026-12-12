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

/-- The kernel evaluates the producer on the unchecked run: it publishes. -/
private theorem publishedUnchecked : (publicationFor .unchecked).isSome = true := by decide +kernel

/-- The registration selects no claim of the unchecked key at the checked key. -/
private theorem unchecked_unselected :
    (Driver.selectClaim registry (key .checked) ⟨Premises.RegistryLCBProfile (profile .aarch64Macos), rfl⟩
      (claimFor .unchecked) matches .error _) = true := by
  decide +kernel

-- The downgrade in the other direction: the producer's publication of the unchecked build (its body
-- and receipt, `Produce.lcbPublish`) passes for the unchecked route (`Produce.lcbPublish_check`) and is
-- refused for the checked route, the key a verifier of the checked guarantee names, by selection: its
-- claim is the unchecked key's (`Produce.lcbPublish_certificate`). Every other input is the same.
example : ((publicationFor .unchecked).map fun p => replay (build .unchecked .aarch64Macos p.1) p.2) = some true ∧
    ((publicationFor .unchecked).map fun p => replay (build .checked .aarch64Macos p.1) p.2) = some false := by
  obtain ⟨⟨body, r⟩, published⟩ := Option.isSome_iff_exists.mp publishedUnchecked
  rw [published]
  simp only [Option.map_some, Option.some.injEq]
  obtain ⟨claimed, profiled⟩ := Produce.lcbPublish_certificate published
  have accepted := Produce.lcbPublish_check published
  exact ⟨accepted, Replay.check_unselected profiled claimed unchecked_unselected⟩

end ConcreteChecks.Evidence.Replay
