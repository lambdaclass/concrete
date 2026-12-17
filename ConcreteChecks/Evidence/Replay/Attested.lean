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
  let nodes := Produce.graphOf r.certificate.evidenceGraph.length premises forged.finalEvidence
  { r with
    binding := forged
    evidenceGraph := nodes
    facts := factsFromEvidence (r.certificate.evidenceGraph ++ nodes)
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
    decide_eq_false (fun fields => unattested fields.2.2.2.1), Bool.false_and, Bool.and_false]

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

-- The checked term refuses it, by the attestation check (every certificate node an SSA-pass node): the
-- receipt's certificate is the forged one (`Produce.receipt_spec`), whose graph has a BIR node.
example : (forgedGraph.map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  cases recorded : forgedGraph with
  | none => have := forgedGraph_graph.1; rw [recorded] at this; cases this
  | some r =>
    obtain ⟨cd, -, rfl⟩ := Produce.receipt_spec recorded
    simp only [Option.map_some, Option.some.injEq]
    exact Replay.check_refused fun _ _ checks => nomatch checks.2.1.2 _ (List.mem_singleton.mpr rfl)

/-! ## The record format -/

/-- The claim the registration records for the checked key, in format `n`. -/
private def claimAt (n : Nat) : Driver.ClaimId := { claim with format := n }

/-- The earlier formats controlled here (`Records.format`): `2`, before a positional admission refusal
recorded its locus, `8`, without compiler-checked evidence, and `9`, the one before this library's,
whose receipts have this library's encoding, so that only the number refuses them. -/
private def earlier : List Nat := [2, 8, 9]

/-- The producer's receipt (`Produce.lcbRecord`) of the registered checked run, with the published
body, recorded for the claim in format `n`: the producer computes from that claim and that run every
digest the checks recompute, the claim's evidence digests (`Replay.claimEvidence`) and the
certificate digest among them, and copies the native object and link-input digests from the
verifier's native inputs. -/
private def oldFormat (n : Nat) : Option Receipt :=
  withRun .aarch64Macos none fun c =>
    Produce.lcbRecord (build .checked .aarch64Macos bodyFile) (claimAt n) (profile .aarch64Macos) (lcbPins .aarch64Macos) c.bir c.output
      none

/-- The checks (`Replay.Checks`) of that receipt, decided at the run it was recorded from. -/
private def oldFormatChecks (n : Nat) : Option Bool :=
  withRun .aarch64Macos none fun c =>
    (Produce.lcbRecord (build .checked .aarch64Macos bodyFile) (claimAt n) (profile .aarch64Macos) (lcbPins .aarch64Macos) c.bir
      c.output none).map fun r =>
        @decide _ (Replay.Checks.decidable (build .checked .aarch64Macos bodyFile) r c.bir c.output)

/-- The library's format is `10`, the registered claim's is too, and the old-format receipts are
recorded. -/
private theorem oldFormat_recorded : Records.format = 10 ∧ claim.format = 10 ∧
    ∀ n ∈ earlier, (oldFormat n).isSome = true := by
  decide +kernel

/-- Whether the registration refuses to select claim `c` at the checked key and the LCB profile
`p` selects. -/
private def unselected (p : ImageTheorem.Profile) (c : Driver.ClaimId) : Bool :=
  Driver.selectClaim registry (key .checked) ⟨Premises.RegistryLCBProfile p, rfl⟩ c matches .error _

/-- The registration selects no claim in an earlier format at the checked key. -/
private theorem oldFormat_unselected : ∀ n ∈ earlier, unselected (profile .aarch64Macos) (claimAt n) = true := by
  decide +kernel

-- An earlier number has two boundaries, each refusing it on its own; one assertion each, each stating its
-- own boundary's decision on the producer's old-format receipt, so removing one check falsifies its own
-- assertion and leaves the other true.

-- **Claim selection.** The registration refuses to select the old-format receipt's recorded claim at
-- the checked key and its recorded profile (it admits only the registered claim, which is in the
-- library's format), so the checked term refuses the receipt (`Replay.check_unselected`). The
-- assertion reads no check of `Replay.Checks`.
example : ∀ n ∈ earlier,
    ((oldFormat n).map fun r => unselected r.certificate.profile r.certificate.claim) = some true ∧
      ((oldFormat n).map (replay (build .checked .aarch64Macos bodyFile))) = some false := by
  intro n old
  obtain ⟨r, recorded⟩ := Option.isSome_iff_exists.mp (oldFormat_recorded.2.2 n old)
  obtain ⟨_, _, c, _, eval⟩ := withRun_eval (withRun_some recorded)
  have produced := recorded
  unfold oldFormat at produced
  rw [eval] at produced
  obtain ⟨claimed, profiled⟩ := Produce.lcbRecord_certificate produced
  rw [recorded]
  simp only [Option.map_some, Option.some.injEq]
  rw [profiled, claimed]
  have refused := oldFormat_unselected n old
  refine ⟨refused, ?_⟩
  -- Each number in turn: the two statements of the selection agree by evaluation at a numeral.
  rcases List.mem_cons.mp old with rfl | old
  · exact Replay.check_unselected profiled claimed refused
  rcases List.mem_cons.mp old with rfl | old
  · exact Replay.check_unselected profiled claimed refused
  · cases List.mem_singleton.mp old
    exact Replay.check_unselected profiled claimed refused

-- **Receipt envelope.** At the run the receipt was recorded from, the checks (`Replay.Checks`) decide
-- it exactly as its envelope's do (`Produce.lcbRecord_checks`: every other check holds of it, its
-- claim-dependent evidence digests and its production profile included), and the envelope refuses it at its format check
-- (`Replay.EnvelopeChecks`: the claim's format is the library's). The assertion reads no selection.
example : ∀ n ∈ earlier,
    oldFormatChecks n = ((oldFormat n).map fun r => decide (Replay.EnvelopeChecks env native.executable r)) ∧
      ((oldFormat n).map fun r => decide (Replay.EnvelopeChecks env native.executable r)) = some false := by
  intro n old
  obtain ⟨r, recorded⟩ := Option.isSome_iff_exists.mp (oldFormat_recorded.2.2 n old)
  obtain ⟨_, _, c, _, eval⟩ := withRun_eval (withRun_some recorded)
  have produced := recorded
  unfold oldFormat at produced
  rw [eval] at produced
  have checks : Replay.Checks (build .checked .aarch64Macos bodyFile) r c.bir c.output ↔
      Replay.EnvelopeChecks env native.executable r ∧ ProductionProfile lcbRoles (profile .aarch64Macos) (lcbPins .aarch64Macos) :=
    Produce.lcbRecord_checks (i := build .checked .aarch64Macos bodyFile) (profile := profile .aarch64Macos) rfl
      claimFor_format.2.2 produced
  have refused : ¬ Replay.EnvelopeChecks env native.executable r := fun envelope => by
    have format : r.certificate.claim.format = Records.format := envelope.1
    rw [(Produce.lcbRecord_certificate produced).1, oldFormat_recorded.1] at format
    change n = 10 at format
    subst format
    exact absurd old (by decide)
  unfold oldFormatChecks
  rw [eval, produced, recorded, Option.map_some, Option.map_some]
  exact ⟨congrArg some (decide_eq_decide.mpr (checks.trans (and_iff_left ⟨rfl, rfl, rfl, rfl⟩))),
    congrArg some (decide_eq_false refused)⟩

/-- Format `8`'s layout of edge evidence: no compiler-checked kind (`Records.format`). -/
private abbrev FormatEightEvidence :=
  Digest .evidence ⊕ Unit ⊕ String ⊕ Driver.Slice1.SSAPassPayload (Digest .ssa)

/-- The produced receipt's tree with each driver-attested node of its own graph in format `8`'s shape, and
nothing else changed. -/
private def formatEightTree : Wire.Tree :=
  receipt.evidenceGraph.foldl (init := Wire.Canonical.toTree receipt) fun t n =>
    if n.evidence = .driverAttested then
      swap (Wire.Canonical.toTree n)
        (Wire.Canonical.toTree (n.id, n.obligation, (.inr (.inl ()) : FormatEightEvidence), n.dependencies)) t
    else t

/-- Its record file. -/
private def formatEightFile : List UInt8 := (Records.file Wire.Tree.codec).encode formatEightTree

-- **The decoder.** The produced receipt at the current number, with its driver attestation in format
-- `8`'s shape, differs from the produced file, is within the record limits and does not decode, so the
-- checked term refuses it whatever its number. The assertion reads no check of `Replay.Checks`.
example : formatEightFile ≠ Records.receiptFile.encode receipt ∧ Records.within formatEightFile = true ∧
    (Records.receiptFile.read formatEightFile).isNone = true ∧
    Replay.check registry ⟨build .checked .aarch64Macos bodyFile, formatEightFile⟩ = false := by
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
    obtain ⟨r', decoded, _, _, _, _, _, _, checks, _⟩ := Replay.check_sound passed
    cases Produce.decode_receipt decoded
    exact absurd checks.1.2.2.2.1.symm other

end ConcreteChecks.Evidence.Replay
