import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Kernel replay controls: LLVM receipts (R-0743 step 7d.4)

The kernel evaluates the LLVM producer (`Produce.llvmReceipt`) and the checked term
`Replay.checkLLVM` on the answer program (`fn main() -> u8 { return 20 + 22; }`) in single-file
mode, for the CLI's registered checked LLVM claim on `x86_64-linux`: the run through the sparse
parse and the two modules as written (`LLVMInput.bytesAt`), each hashed by the list-form SHA-256.
The replay environment and the native digests are 32-byte fixtures, as in
`ConcreteChecks.Evidence.Replay`. `Produce.llvmReceipt_check` covers every input.

Each negative control changes one input or one field of the produced receipt and is refused by
the kernel's evaluation of `Replay.checkLLVM`; the note controls record the expected note's digest,
which is accepted, and another digest, which is refused.
-/

namespace ConcreteChecks.Evidence.ReplayLLVM

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing. -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .llvm, route⟩

/-- The claim the registration records for the checked LLVM key. -/
private def claim : Driver.ClaimId :=
  ((registry.claims (key .checked)).map (·.claim)).getD ⟨key .checked, .anonymous, 0, 0⟩

/-- The production native profile on `x86_64-linux`, with no tool pins. -/
private def profile : ImageTheorem.Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

private def native : Replay.LLVMNativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The verifier's inputs with route `route` and target `target` (`x86_64-linux` unless given), in
single-file mode. -/
private def build (route : Interfaces.Route) (target : Backend.LCB.Target := .x86_64Linux) :
    Replay.LLVMBuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, target, Sanity.answerInput, none, env, native⟩

set_option maxRecDepth 100000

/-- The kernel evaluates the LLVM producer on the run: it records a receipt. -/
private theorem produced : (Produce.llvmReceipt registry claim profile [] (build .checked)).isSome = true := by
  decide +kernel

/-- The produced receipt. -/
private def receipt : Receipt := (Produce.llvmReceipt registry claim profile [] (build .checked)).get produced

private def replay (i : Replay.LLVMBuildInputs) (r : Receipt) : Bool :=
  Replay.checkLLVM registry ⟨i, Records.receiptFile.encode r⟩

/-- **Positive LLVM replay, evaluated by the kernel.** The checked term accepts the produced
receipt's file: decoding, selection, the run, the kernel's rendering of both modules and every
digest. -/
example : replay (build .checked) receipt = true := by decide +kernel

-- The checked receipt's file, replayed for the unchecked route, is refused at claim selection;
-- every other input is the positive control's.
example : replay (build .unchecked) receipt = false := by decide +kernel

-- The receipt replayed for an `aarch64-macos` build is refused: the target is the verifier's input,
-- and `Replay.LLVMChecks` compares the recorded target with it, the one check that reads the
-- verifier's target. Every other input is the positive control's.
example : replay (build .checked .aarch64Macos) receipt = false := by decide +kernel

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
