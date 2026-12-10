import ConcreteChecks.Evidence.ReplayLLVM.Fixtures

/-!
# Kernel replay controls: LLVM receipt records (R-0743 step 7d.4)

Controls that change one field of the produced LLVM receipt the checked term recomputes: a forged
certificate graph, and the note digest, present with the expected note's digest (accepted) and with
another digest (refused). The fixtures and the producer route are
`ConcreteChecks.Evidence.ReplayLLVM`'s (header).
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

/-- The produced certificate with one node of its own (a kernel-checked print correspondence),
recorded as the producer records a certificate (`Produce.receipt`). -/
private def forgedGraph : Option Receipt :=
  Produce.receipt env native.executable
    { receipt.certificate with evidenceGraph := [⟨100, .llvmPrint, .kernelChecked (fixture .evidence 9), []⟩] }

-- The kernel refuses it: the receipt passes the general graph checks, so only the attestation check
-- (an empty certificate graph, `Replay.Attested`) refuses it.
example : (forgedGraph.map fun r => decide (ReceiptGraphChecks r)) = some true ∧
    (forgedGraph.map (replay (build .checked))) = some false := by
  decide +kernel

/-- The produced receipt with a note digest that is not its expected note's (`Certificate.NoteDigest`). -/
private def forgedNote : Receipt := { receipt with note := some (fixture .executableNote 10) }

-- The kernel refuses it: the note digest is the one recomputable field it changes.
example : replay (build .checked) forgedNote = false := by decide +kernel

/-- The produced receipt recording its expected note's digest (`ExpectedNote.digest`), as a build
that inserts the note records it; the producer records no note. -/
private def noted : Receipt :=
  { receipt with note := some (ExpectedNote.digest receipt.certificate receipt.certificateDigest .llvm) }

-- **Positive note control.** The kernel accepts it: the recorded note digest is the one the checked
-- term recomputes (`Replay.NoteDigestChecks`). With the forged-note control above, which differs
-- from it only in the digest, a term that refused every present note fails this control and one
-- that accepted every note fails that one.
example : replay (build .checked) noted = true := by decide +kernel

end ConcreteChecks.Evidence.ReplayLLVM
