import ConcreteChecks.Evidence.SSAPass.Fixtures
import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# SSA-pass replay control: another slice's run (R-0743 step 7d.4, obligation 2)

A Slice 0 run has no SSA-pass fields (`Certificate.ssaFieldsOf_other`), so an SSA-pass node is
refused at it, in either graph. The control starts from the producer's publication of the Slice 0
answer build (`ConcreteChecks.Evidence.Replay.Fixtures`) and records, through the producer
(`Produce.receipt`, which recomputes the certificate digest), its certificate with the SSA-pass node
of the producer's Slice 1 receipt (`ConcreteChecks.Evidence.SSAPass.Fixtures`). The receipt regraphs
the publication's, so what the checked term decides of it is the conjunction `outcome` lists at no
fields (`Produce.lcbPublish_check_fields`); every conjunct holds but admission in the certificate's
graph.
-/

namespace ConcreteChecks.Evidence.SSAPass.OtherSlice

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The producer's receipt of the Slice 0 publication's certificate with the Slice 1 receipt's
SSA-pass node. -/
def carried : Option Receipt :=
  Produce.receipt ConcreteChecks.Evidence.Replay.env ConcreteChecks.Evidence.Replay.native.executable
    { ConcreteChecks.Evidence.Replay.receipt.certificate with
      evidenceGraph := SSAPass.receipt.certificate.evidenceGraph }

set_option maxRecDepth 100000

/-- Every conjunct holds but admission in the certificate's graph, against no fields. -/
theorem carried_outcome :
    carried.map (outcome ConcreteChecks.Evidence.Replay.env ConcreteChecks.Evidence.Replay.native.executable none) =
      some [true, true, true, true, true, true, true, false, true] := by
  decide +kernel

/-- **The checked term at the Slice 0 run refuses it**, by admission in the certificate's graph
alone. -/
example : carried.map (ConcreteChecks.Evidence.Replay.replay
      (ConcreteChecks.Evidence.Replay.build .checked .aarch64Macos ConcreteChecks.Evidence.Replay.bodyFile)) =
    some false := by
  obtain ⟨fields, other, -, -, decided⟩ := Produce.lcbPublish_check_fields ConcreteChecks.Evidence.Replay.publication_eq
  obtain rfl := other (by decide)
  have evaluated := carried_outcome
  cases recorded : carried with
  | none => rw [recorded] at evaluated; cases evaluated
  | some r =>
    rw [recorded, Option.map_some, Option.some.injEq] at evaluated
    rw [Option.map_some, Option.some.injEq]
    unfold ConcreteChecks.Evidence.Replay.replay ConcreteChecks.Evidence.Replay.build
    rw [decided (Produce.receipt_regraphs (r := ConcreteChecks.Evidence.Replay.receipt)
      (graph := SSAPass.receipt.certificate.evidenceGraph) recorded)]
    exact (outcome_all ConcreteChecks.Evidence.Replay.env ConcreteChecks.Evidence.Replay.native.executable none
      r).trans (by rw [evaluated]; rfl)

end ConcreteChecks.Evidence.SSAPass.OtherSlice
