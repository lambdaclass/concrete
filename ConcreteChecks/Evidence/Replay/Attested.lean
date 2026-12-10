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

/-- A receipt with an image-validation binding (the proved-stack claim, with any evidence digest),
its smaller set of open premises, and the graph and facts of that binding, built as the producer
builds a driver-attested one (`Produce.graphOf`). Its certificate and certificate digest are `r`'s. -/
private def withBinding (r : Receipt) : Receipt :=
  let path := r.certificate.loweringPath
  let forged : ImageBinding := .imageValidated .provedStack (fixture .evidence 8)
  let premises := forged.openPremises path
  let nodes := Produce.graphOf premises forged.finalEvidence
  { r with
    binding := forged
    evidenceGraph := nodes
    facts := factsFromEvidence ([] ++ nodes)
    openPremises := premises }

private theorem withBinding_certificate (r : Receipt) :
    (withBinding r).certificate = r.certificate ∧ (withBinding r).certificateDigest = r.certificateDigest :=
  ⟨rfl, rfl⟩

/-- The produced receipt with the image-validation binding. -/
private abbrev forgedBinding : Receipt := withBinding receipt

/-- The kernel decides its own fields: the executable digest, replay commands, execution-trust list,
receipt graph and note pass, it drops open premises (`P_lcb_native` among them), and it is not
attested. -/
private theorem forgedBinding_fields :
    forgedBinding.executable = native.executable ∧ forgedBinding.replay = env.commands ∧
      forgedBinding.executionTrust = env.executionTrust ∧ ReceiptGraphChecks forgedBinding ∧
      Replay.NoteDigestChecks forgedBinding .lcb ∧
      forgedBinding.openPremises.length < receipt.openPremises.length ∧ ¬ Replay.Attested forgedBinding := by
  decide +kernel

-- The checked term refuses it, and by the attestation check alone: it has the produced receipt's certificate
-- and certificate digest, so the checked term on it is exactly the record limits and its own fields
-- (`replay_fields`, from `Produce.lcbPublish_check_fields`), and of those only the attestation (`Replay.Attested`, a
-- driver-attested binding) fails.
example : replay (build .checked .aarch64Macos bodyFile) forgedBinding = false := by
  obtain ⟨-, -, -, -, -, -, unattested⟩ := forgedBinding_fields
  rw [replay_fields (withBinding_certificate receipt).1 (withBinding_certificate receipt).2,
    decide_eq_false (fun fields => unattested fields.2.2.2.1), Bool.and_false]

/-- A certificate with one node of its own: a kernel-checked BIR correspondence with any evidence
digest, which the facts then record as established. -/
private def withNode (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with evidenceGraph := [⟨100, .bir, .kernelChecked (fixture .evidence 9), []⟩] }

/-- The producer's receipt (`Produce.receipt`: its digest, graph and facts) of the produced certificate
with the node. -/
private def forgedGraph : Option Receipt := Produce.receipt env native.executable (withNode receipt.certificate)

/-- The kernel decides the receipt passes the general graph checks and records the forged established
fact. -/
private theorem forgedGraph_graph :
    (forgedGraph.map fun r => decide (ReceiptGraphChecks r)) = some true ∧
      (forgedGraph.map fun r => decide (⟨.birCorrespondence, .established, [100]⟩ ∈ r.facts)) = some true := by
  decide +kernel

-- The checked term refuses it, by the attestation check (an empty certificate graph): the receipt's
-- certificate is the forged one (`Produce.receipt_spec`), whose graph has a node.
example : (forgedGraph.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  cases recorded : forgedGraph with
  | none => have := forgedGraph_graph.1; rw [recorded] at this; cases this
  | some r =>
    obtain ⟨cd, -, rfl⟩ := Produce.receipt_spec recorded
    simp only [Option.map_some, Option.some.injEq]
    exact Replay.check_refused fun _ _ checks => nomatch checks.2.1.2

/-! ## The record format -/

/-- A certificate whose claim records format `1` (the format of round 6's encoding). -/
private def withFormatOne (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with claim := { c.claim with format := 1 } }

private theorem withFormatOne_claim (c : PreLinkCertificate) :
    (withFormatOne c).claim = { c.claim with format := 1 } ∧ (withFormatOne c).profile = c.profile :=
  ⟨rfl, rfl⟩

/-- The producer's receipt of the produced certificate in the previous record format: its certificate
digest is that certificate's (`Produce.receipt`). -/
private def oldFormat : Option Receipt := Produce.receipt env native.executable (withFormatOne receipt.certificate)

/-- The library's format is `2`, the produced claim's is too, and the old-format receipt is recorded. -/
private theorem oldFormat_recorded : Records.format = 2 ∧ claim.format = 2 ∧ oldFormat.isSome = true := by
  decide +kernel

/-- The registration selects no claim in format `1` at the checked key. -/
private theorem oldFormat_unselected :
    (Driver.selectClaim registry (key .checked) ⟨Premises.RegistryLCBProfile (profile .aarch64Macos), rfl⟩
      { claim with format := 1 } matches .error _) = true := by
  decide +kernel

/-- The old-format receipt: the producer's receipt of the produced certificate with only its claim's
format changed, to `1`. -/
private theorem oldFormat_spec : ∃ r, oldFormat = some r ∧
    r.certificate.claim = { claim with format := 1 } ∧ r.certificate.profile = profile .aarch64Macos := by
  obtain ⟨claimed, profiled⟩ := Produce.lcbPublish_certificate publication_eq
  obtain ⟨r, recorded⟩ := Option.isSome_iff_exists.mp oldFormat_recorded.2.2
  obtain ⟨cd, -, rfl⟩ := Produce.receipt_spec recorded
  exact ⟨_, recorded, (withFormatOne_claim receipt.certificate).1.trans (by rw [claimed]; rfl),
    (withFormatOne_claim receipt.certificate).2.trans profiled⟩

-- The old format has two boundaries, each refusing it on its own; one control each, so removing one
-- check leaves the other control passing and fails only its own.

-- **Claim selection.** The checked term refuses the old-format receipt at selection: the registration
-- admits only the registered claim, which is in the library's format (`Replay.check_unselected`).
-- The proof reads no other check.
example : receipt.certificate.claim.format = 2 ∧
    (oldFormat.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  obtain ⟨r, recorded, claimed, profiled⟩ := oldFormat_spec
  refine ⟨(Produce.lcbPublish_certificate publication_eq).1 ▸ oldFormat_recorded.2.1, ?_⟩
  rw [recorded]
  simp only [Option.map_some, Option.some.injEq]
  exact Replay.check_unselected profiled claimed oldFormat_unselected

-- **Receipt envelope.** The checked term refuses the old-format receipt at the envelope's format check
-- (`Replay.EnvelopeChecks`: the claim's format is the library's), at every run's carriers
-- (`Replay.check_refused`). The proof reads no selection.
example : (oldFormat.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  obtain ⟨library, -⟩ := oldFormat_recorded
  obtain ⟨r, recorded, claimed, -⟩ := oldFormat_spec
  rw [recorded]
  simp only [Option.map_some, Option.some.injEq]
  refine Replay.check_refused fun _ _ checks => ?_
  have format : r.certificate.claim.format = Records.format := checks.1.1
  rw [claimed, library] at format
  cases format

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
