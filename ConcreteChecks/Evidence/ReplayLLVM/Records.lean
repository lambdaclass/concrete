import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Kernel replay controls: LLVM receipt records (R-0743 step 7d.4)

Controls that change one field of the produced LLVM receipt the checked term recomputes: a forged
certificate graph, and the note digest, present with the expected note's digest (accepted) and with
the other backend's expected note's digest (refused unless SHA-256 collides). The fixtures and the producer route are
`ConcreteChecks.Evidence.ReplayLLVM`'s (header).
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-- A certificate with one node of its own (a kernel-checked print correspondence). -/
private def withNode (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with evidenceGraph := [⟨100, .llvmPrint, .kernelChecked (fixture .evidence 9), []⟩] }

/-- The producer's receipt (`Produce.receipt`) of the produced certificate with the node. -/
private def forgedGraph : Option Receipt := Produce.receipt env native.executable (withNode receipt.certificate)

/-- The kernel decides the receipt passes the general graph checks. -/
private theorem forgedGraph_graph : (forgedGraph.map fun r => decide (ReceiptGraphChecks r)) = some true := by
  decide +kernel

-- It is refused (`Replay.checkLLVM_refused`), by the attestation check (every certificate node an SSA-pass node,
-- `Replay.Attested`): the receipt's certificate is the forged one (`Produce.receipt_spec`), whose graph has a print node.
example : (forgedGraph.map (replay (build .checked))) = some false := by
  cases recorded : forgedGraph with
  | none => have := forgedGraph_graph; rw [recorded] at this; cases this
  | some r =>
    obtain ⟨cd, -, rfl⟩ := Produce.receipt_spec recorded
    simp only [Option.map_some, Option.some.injEq]
    exact Replay.checkLLVM_refused fun _ _ checks => nomatch checks.2.1.2 _ (List.mem_singleton.mpr rfl)

/-- A receipt with the note digest `d`. -/
private def withNote (r : Receipt) (d : Digest .executableNote) : Receipt := { r with note := some d }

private theorem withNote_certificate (r : Receipt) (d : Digest .executableNote) :
    (withNote r d).certificate = r.certificate ∧ (withNote r d).certificateDigest = r.certificateDigest :=
  ⟨rfl, rfl⟩

/-- A receipt's note is in neither graph, so recording one keeps the graphs' admission. -/
private theorem withNote_admits {fields : SSAFields} {r : Receipt} (d : Digest .executableNote)
    (admits : Replay.Admits fields r) : Replay.Admits fields (withNote r d) :=
  admits

/-- A receipt that passes its own field checks without a note passes them with its expected note's
digest (`ExpectedNote.digest`). -/
private theorem withNote_fields {env : Replay.Environment} {executable : Digest .executable} {r : Receipt}
    {backend : Interfaces.BackendKind} (fields : Replay.ReceiptFieldChecks env executable r backend) :
    Replay.ReceiptFieldChecks env executable
      (withNote r (ExpectedNote.digest r.certificate r.certificateDigest backend)) backend := by
  obtain ⟨exe, commands, trust, attested, graph, -⟩ := fields
  refine ⟨exe, commands, trust, attested, graph, ?_⟩
  show (Digest.shaList .executableNote (Wire.Canonical.encode (ExpectedNote r.certificate r.certificateDigest backend)) ==
    some (ExpectedNote.digest r.certificate r.certificateDigest backend)) = true
  rw [ExpectedNote.shaList_digest]
  exact beq_self_eq_true _

/-- A receipt with the note digest `d` that passes its field checks records the digest of its expected
note (`Replay.NoteDigestChecks.digest`). -/
private theorem fields_note {env : Replay.Environment} {executable : Digest .executable} {r : Receipt}
    {d : Digest .executableNote} {backend : Interfaces.BackendKind} {limits admits : Bool}
    (accepted : (limits && (decide (Replay.ReceiptFieldChecks env executable (withNote r d) backend) && admits)) =
      true) :
    Digest.sha .executableNote (Wire.Canonical.payload (ExpectedNote r.certificate r.certificateDigest backend)) =
      some d :=
  (of_decide_eq_true (Bool.and_eq_true _ _ |>.mp (Bool.and_eq_true _ _ |>.mp accepted).2).1).2.2.2.2.2.digest

/-- The expected LLVM note's digest is the expected LCB note's only if SHA-256 collides: the two notes
differ in their backend. -/
private theorem other_note {c : PreLinkCertificate} {cd : Digest .preLinkCertificate}
    (same : Digest.sha .executableNote (Wire.Canonical.payload (ExpectedNote c cd .llvm)) =
      some (ExpectedNote.digest c cd .lcb)) : Evidence.Sha256Collision :=
  Digest.sha_ne (Wire.Canonical.payload_ne_of (·.backend) backends) same (ExpectedNote.noteDigest c cd .lcb)
where
  backends : Wire.Canonical.payload Interfaces.BackendKind.llvm ≠ Wire.Canonical.payload Interfaces.BackendKind.lcb := by
    decide

/-- The produced receipt recording its expected note's digest, as a build that inserts the note
records it; the producer records no note. -/
private abbrev noted : Receipt :=
  withNote receipt (ExpectedNote.digest receipt.certificate receipt.certificateDigest .llvm)

/-- The produced receipt recording the digest of the note its build would carry on the other backend
(`.lcb`): the digest of another expected note. -/
private abbrev forgedNote : Receipt :=
  withNote receipt (ExpectedNote.digest receipt.certificate receipt.certificateDigest .lcb)

/-- The kernel evaluates the record limits on the noted file. -/
private theorem noted_within : Records.within (Records.receiptFile.encode noted) = true := by
  decide +kernel

-- **Positive note control.** The checked term accepts the produced receipt recording its expected note's
-- digest: it has the produced certificate and certificate digest, so the term is exactly the record
-- limits and its own fields (`replay_fields`), and the recorded note digest is the one the checked
-- term recomputes (`Replay.NoteDigestChecks`, `ExpectedNote.shaList_digest`).
example : replay (build .checked) noted = true := by
  rw [replay_fields (withNote_certificate _ _).1 (withNote_certificate _ _).2, noted_within,
    decide_eq_true (withNote_fields receipt_fields), decide_eq_true (withNote_admits _ receipt_admits)]
  rfl

-- The checked term refuses the receipt recording the other backend's note digest unless SHA-256
-- collides: the note digest is the one field it changes, and the term accepts it only if the digest of
-- the expected LLVM note's encoding is the digest of the expected LCB note's, which differ in their
-- backend. With the positive control above, which differs from it only in the digest, a term that
-- refused every present note fails that control and one that accepted every note fails this one.
example : replay (build .checked) forgedNote = true → Evidence.Sha256Collision := by
  intro accepted
  rw [replay_fields (withNote_certificate _ _).1 (withNote_certificate _ _).2] at accepted
  exact other_note (fields_note accepted)

end ConcreteChecks.Evidence.ReplayLLVM
