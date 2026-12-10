import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Kernel replay controls (R-0743 step 7d.4)

The kernel evaluates the producer and the checked term `Replay.check` on the answer program
(`tests/slice0/answer.con`, `fn main() -> u8 { return 20 + 22; }`), for the CLI's registered
checked LCB claim on the verified path (`aarch64-macos`), where the kernel re-derives the body
assembly itself.

Every value the kernel can derive comes from the producer route: the claim from the registration,
the run from the registered instance (through the certified sparse parse), the published body from
the in-process assembler on that run, and the receipts from `Produce.lcbReceipt` (or, for the
control that publishes another body, `Produce.lcbRecord`, the producer without its guards, on the
same run). The values the kernel cannot derive are the replay environment's and are fixed here as
32-byte fixtures: the compiler and specification digests (`P_replay_identity`), the native object,
link-input and executable digests (compiled hashing). The published `lcb_rt.s` is the pinned
backend's runtime lowering, which the kernel does not evaluate (`Concrete.Evidence.Replay`,
header); it is held at the empty file, which replay binds only through its recorded digest.
`Produce.lcbReceipt_check` and `Produce.lcbReceipt_registry` cover every value of each.

Each negative control changes one input or one field of a produced receipt and is refused by the
kernel's evaluation of `Replay.check`; the header of each says why only its target check can
refuse it. Kernel cost on the answer program (round 6, `LEAN_NUM_THREADS=4`): the producer with
the positive check about 50 s and 9 GB.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing (replay of a
driver-attested receipt reads no evidence). -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .lcb, route⟩

/-- The claim the registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((registry.claims (key .checked)).map (·.claim)).getD ⟨key .checked, .anonymous, 0, 0⟩

/-- The production LCB profile on `aarch64-macos`, with no tool pins (replay does not read them). -/
private def profile : ImageTheorem.Profile :=
  ⟨.aarch64Macos, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- A fixture digest of the replay environment: 32 copies of `b`. -/
private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

private def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The registered run on the answer program, through the sparse parse, handed to `f`. -/
private def withRun {β : Type} (fallback : β)
    (f : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile profile) → β) : β :=
  match Driver.selectClaim registry (key .checked) ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) .checked
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) => f c
    | _ => fallback
  | .error _ => fallback

/-- The body `concrete build` publishes for the run: the in-process assembly of its output. -/
private def bodyFile : ByteArray :=
  withRun .empty fun c => match Backend.EmitLCB.assemble c.output with
    | .ok assembly => assembly.toUTF8
    | .error _ => .empty

/-- The verifier's inputs with route `route` and published body `body`. -/
private def build (route : Interfaces.Route) (body : ByteArray) : Replay.BuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, Sanity.answerInput, none, body, .empty, env, native⟩

set_option maxRecDepth 100000

-- The registration records a claim for the key, and the run assembles.
example : ((registry.claims (key .checked)).map (·.claim)).isSome = true ∧ bodyFile.size ≠ 0 := by
  decide +kernel

/-- The kernel evaluates the producer on the run: it records a receipt. -/
private theorem produced :
    (Produce.lcbReceipt registry claim profile [] (build .checked bodyFile)).isSome = true := by
  decide +kernel

/-- The produced receipt. -/
private def receipt : Receipt := (Produce.lcbReceipt registry claim profile [] (build .checked bodyFile)).get produced

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
private def replay (i : Replay.BuildInputs) (r : Receipt) : Bool :=
  Replay.check registry ⟨i, Records.receiptFile.encode r⟩

/-- **Positive replay, evaluated by the kernel.** The checked term accepts the produced receipt's
file: decoding, selection, the run through the sparse parse, the kernel's assembly of the body, and
every digest by the list-form SHA-256 (`Digest.shaList`). -/
example : replay (build .checked bodyFile) receipt = true := by decide +kernel

/-! ## `KernelBody` -/

/-- Another published body: the kernel's assembly with one more byte. -/
private def otherBody : ByteArray := bodyFile.push 0x0a

/-- The receipt recorded, without the producer's guards, for the same run with the other body
published: its body digest is the other body's, so every check but `KernelBody` passes
(`Produce.lcbRecord_check`: on a recorded receipt the checked term is exactly `kernelBody`). -/
private def otherReceipt : Option Receipt :=
  withRun none fun c => Produce.lcbRecord (build .checked otherBody) claim profile [] c.bir c.output

-- The kernel refuses it: the published body is not its assembly of the run. The record is within the
-- record limits, and the kernel's body check alone is `false` on it.
example : (otherReceipt.map fun r => Records.within (Records.receiptFile.encode r)) = some true ∧
    withRun false (fun c => Replay.kernelBody .lcbVerified c.output otherBody) = false ∧
    (otherReceipt.map (replay (build .checked otherBody))) = some false := by
  decide +kernel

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
    replay (build .checked bodyFile) forgedBinding = false := by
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
    (forgedGraph.map (replay (build .checked bodyFile))) = some false := by
  decide +kernel

/-! ## The verifier's route -/

-- The checked receipt's file, replayed for the unchecked route, is refused: the term selects the
-- verifier's key, and the receipt's claim is the checked key's (`Driver.selectClaim`). Every other
-- input is the positive control's.
example : replay (build .unchecked bodyFile) receipt = false := by decide +kernel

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
