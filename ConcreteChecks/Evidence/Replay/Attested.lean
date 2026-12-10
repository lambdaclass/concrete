import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Kernel replay controls: attested evidence, record format, replay environment (R-0743 step 7d.4)

Controls of the evidence the record format does not carry (`Replay.Attested`), of the record format,
and of the replay environment. The fixtures and the producer route are
`ConcreteChecks.Evidence.Replay`'s (header).
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-! ## Evidence the record format does not carry (`Replay.Attested`) -/

/-- The produced receipt with an image-validation binding (the proved-stack claim, with any
evidence digest), its smaller set of open premises, and the graph and facts of that binding, built
as the producer builds a driver-attested one (`Produce.graphOf`). Its certificate and certificate
digest are the produced ones. -/
private def forgedBinding : Receipt :=
  let path := receipt.certificate.loweringPath
  let forged : ImageBinding := .imageValidated .provedStack (fixture .evidence 8)
  let premises := forged.openPremises path
  let nodes := Produce.graphOf premises forged.finalEvidence
  { receipt with
    binding := forged
    evidenceGraph := nodes
    facts := factsFromEvidence ([] ++ nodes)
    openPremises := premises }

-- The kernel refuses it. Its graph passes the general graph checks and it drops open premises
-- (`P_lcb_native` among them), so only the attestation check (`Replay.Attested`, a driver-attested
-- binding) refuses it; every other field the checks read is the produced receipt's.
example : ReceiptGraphChecks forgedBinding ∧
    forgedBinding.openPremises.length < receipt.openPremises.length ∧
    replay (build .checked .aarch64Macos bodyFile) forgedBinding = false := by
  decide +kernel

/-- The produced certificate with one node of its own: a kernel-checked BIR correspondence with any
evidence digest, which the facts then record as established. The receipt is the producer's receipt
of that certificate (`Produce.receipt`: its digest, graph and facts). -/
private def forgedCertificate : PreLinkCertificate :=
  { receipt.certificate with evidenceGraph := [⟨100, .bir, .kernelChecked (fixture .evidence 9), []⟩] }

private def forgedGraph : Option Receipt := Produce.receipt env native.executable forgedCertificate

-- The kernel refuses it. The receipt passes the general graph checks and records the forged
-- established fact, so only the attestation check (an empty certificate graph) refuses it.
example : (forgedGraph.map fun r => decide (ReceiptGraphChecks r)) = some true ∧
    (forgedGraph.map fun r => decide (⟨.birCorrespondence, .established, [100]⟩ ∈ r.facts)) = some true ∧
    (forgedGraph.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  decide +kernel

/-! ## The record format -/

/-- The produced receipt in the previous record format: its claim records format `1` (the format of
round 6's encoding), and its certificate digest is that certificate's (`Produce.receipt`). -/
private def oldFormat : Option Receipt :=
  Produce.receipt env native.executable
    { receipt.certificate with claim := { receipt.certificate.claim with format := 1 } }

-- The library's format is `2`, and the kernel refuses the old-format receipt: claim selection admits
-- only the registered claim, which is in the library's format. Every other field is the produced
-- receipt's.
example : Records.format = 2 ∧ receipt.certificate.claim.format = 2 ∧
    (oldFormat.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  decide +kernel

/-! ## The replay environment -/

/-- A replay environment whose replay commands are not the ones a receipt records refuses that
receipt's file, for every registry, receipt and other input. -/
example (registry : ClaimRegistry) (i : Replay.BuildInputs) (r : Receipt)
    (commands : List ReplayCommand) (other : commands ≠ r.replay) :
    Replay.check registry ⟨{ i with env := { i.env with commands } }, Records.receiptFile.encode r⟩ =
      false := by
  cases passed : Replay.check registry ⟨{ i with env := { i.env with commands } }, Records.receiptFile.encode r⟩ with
  | false => rfl
  | true =>
    obtain ⟨r', decoded, _, _, _, _, _, _, checks⟩ := Replay.check_sound passed
    cases Produce.decode_receipt decoded
    exact absurd checks.1.2.2.2.1.symm other

end ConcreteChecks.Evidence.Replay
