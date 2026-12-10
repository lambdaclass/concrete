import Concrete.Evidence.Produce
import Concrete.Driver.Slice0Registration

/-!
# Kernel replay controls: LCB receipts (R-0743 step 7d.4)

The kernel evaluates the producer and the checked term `Replay.check` on the answer program
(`tests/slice0/answer.con`, `fn main() -> u8 { return 20 + 22; }`) in a project whose root manifest
pins the language-rules version (`language-rules-version = "0.1"`), for the CLI's registered checked
LCB claim on the verified path (`aarch64-macos`), where the kernel re-derives the body assembly
itself. The kernel resolves the manifest itself (`Certificate.manifestSelection`, through the
structural recognizer `ConcreteSpec.Project.Manifest.parse`).

Every value the kernel can derive comes from the producer route: the claim from the registration,
the run from the registered instance (through the certified sparse parse), the published body from
the in-process assembler on that run, and the receipts from `Produce.lcbReceipt` (or, for a control
that publishes another body or records another target, `Produce.lcbRecord`, the producer without
its guards, on the registered run). The values the kernel cannot derive are the replay
environment's and are fixed here as 32-byte fixtures: the compiler and specification digests
(`P_replay_identity`), the native object, link-input and executable digests (compiled hashing). The
published `lcb_rt.s` is the pinned backend's runtime lowering, which the kernel does not evaluate
(`Concrete.Evidence.Replay`, header); it is held at the empty file, which replay binds only through
its recorded digest. `Produce.lcbReceipt_check` and `Produce.lcbReceipt_registry` cover every value
of each.

Each negative control changes one input or one field of a produced receipt and is refused by the
kernel's evaluation of `Replay.check`; the header of each says why only its target check can
refuse it. The LLVM and refusal terms' controls are `ConcreteChecks.Evidence.ReplayLLVM` and
`ConcreteChecks.Evidence.ReplayRefusal`; the record limits' are
`ConcreteChecks.Evidence.ReplayLimits`.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

/-- The CLI's registration of Slice 0, with an evidence reader that accepts nothing (replay of a
driver-attested receipt reads no evidence). -/
private def registry : ClaimRegistry := slice0Claims ⟨fun _ _ => False⟩

private def key (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, .lcb, route⟩

/-- The claim the registration records for the LCB key of `route`. -/
private def claimFor (route : Interfaces.Route) : Driver.ClaimId :=
  ((registry.claims (key route)).map (·.claim)).getD ⟨key route, .anonymous, 0, 0⟩

/-- The claim the registration records for the checked LCB key. -/
private def claim : Driver.ClaimId := claimFor .checked

/-- The production LCB profile on `target`, with no tool pins (replay does not read them). -/
private def profile (target : Backend.LCB.Target) : ImageTheorem.Profile :=
  ⟨target, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- A fixture digest of the replay environment: 32 copies of `b`. -/
private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

private def native : Replay.NativeDigests :=
  ⟨fixture .objectFile 3, fixture .objectFile 4, [fixture .linkInput 5, fixture .linkInput 6],
    fixture .executable 7⟩

/-- The project's root manifest: the language-rules pin alone, so the effective SSA work limit is the
compiler's default. -/
private def manifest : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

/-- The registered run of `route` (checked unless given) on the answer program at the production
profile of `target`, through the sparse parse, handed to `f`. -/
private def withRun {β : Type} (target : Backend.LCB.Target) (fallback : β)
    (f : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile (profile target)) → β)
    (route : Interfaces.Route := .checked) : β :=
  match Driver.selectClaim registry (key route) ⟨Premises.RegistryLCBProfile (profile target), rfl⟩
      (claimFor route) with
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) route
        (Sanity.answerInput.stageSourceFor ConcreteSpec.StageInterface.slice0) with
    | some (.ok c) => f c
    | _ => fallback
  | .error _ => fallback

/-- The body `concrete build` publishes on `aarch64-macos` for `route`: the in-process assembly of
the run's output. -/
private def bodyFor (route : Interfaces.Route) : ByteArray :=
  withRun .aarch64Macos .empty (route := route) fun c => match Backend.EmitLCB.assemble c.output with
    | .ok assembly => assembly.toUTF8
    | .error _ => .empty

/-- The checked build's body. -/
private def bodyFile : ByteArray := bodyFor .checked

/-- The verifier's inputs with route `route`, target `target` and published body `body`. -/
private def build (route : Interfaces.Route) (target : Backend.LCB.Target) (body : ByteArray) :
    Replay.BuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, route, target, Sanity.answerInput, some manifest, body, .empty, env,
    native⟩

set_option maxRecDepth 100000

-- The registration records a claim for the key, the manifest resolves to the default SSA work
-- limit, and the run assembles.
example : ((registry.claims (key .checked)).map (·.claim)).isSome = true ∧
    (manifestSelection (some manifest)).map (·.2.2) = some Driver.productionSSAWork ∧
    bodyFile.size ≠ 0 := by
  decide +kernel

/-- The kernel evaluates the producer on the run: it records a receipt. -/
private theorem produced :
    (Produce.lcbReceipt registry claim (profile .aarch64Macos) [] (build .checked .aarch64Macos bodyFile)).isSome =
      true := by
  decide +kernel

/-- The produced receipt. -/
private def receipt : Receipt :=
  (Produce.lcbReceipt registry claim (profile .aarch64Macos) [] (build .checked .aarch64Macos bodyFile)).get produced

/-- The checked term on the file of receipt `r`, with the verifier's inputs `i`. -/
private def replay (i : Replay.BuildInputs) (r : Receipt) : Bool :=
  Replay.check registry ⟨i, Records.receiptFile.encode r⟩

/-- **Positive replay, evaluated by the kernel.** The checked term accepts the produced receipt's
file: decoding, the manifest's resolution, selection, the run through the sparse parse, the
kernel's assembly of the body, and every digest by the list-form SHA-256 (`Digest.shaList`). -/
example : replay (build .checked .aarch64Macos bodyFile) receipt = true := by decide +kernel

/-! ## `KernelBody` -/

/-- Another published body: the kernel's assembly with one more byte. -/
private def otherBody : ByteArray := bodyFile.push 0x0a

/-- The receipt recorded, without the producer's guards, for the same run with the other body
published: its body digest is the other body's, so every check but `KernelBody` passes
(`Produce.lcbRecord_check`: on a recorded receipt the checked term is exactly `kernelBody`). -/
private def otherReceipt : Option Receipt :=
  withRun .aarch64Macos none fun c =>
    Produce.lcbRecord (build .checked .aarch64Macos otherBody) claim (profile .aarch64Macos) [] c.bir c.output

-- The kernel refuses it: the published body is not its assembly of the run. The record is within the
-- record limits, and the kernel's body check alone is `false` on it.
example : (otherReceipt.map fun r => Records.within (Records.receiptFile.encode r)) = some true ∧
    withRun .aarch64Macos false (fun c => Replay.kernelBody .lcbVerified c.output otherBody) = false ∧
    (otherReceipt.map (replay (build .checked .aarch64Macos otherBody))) = some false := by
  decide +kernel

/-! ## The verifier's target

The target whose build the verifier checks is its input, not the record's: a recorded target
choosing the lowering path would let a receipt recording the compatibility path skip the body check
on a verified target (round 6, agy finding 2). -/

/-- The receipt recorded, without the producer's guards, for the run at the production profile of
`x86_64-linux` (the compatibility path, on which replay assembles no body) with the other body
published. -/
private def downgraded : Option Receipt :=
  withRun .x86_64Linux none fun c =>
    Produce.lcbRecord (build .checked .x86_64Linux otherBody) claim (profile .x86_64Linux) [] c.bir c.output

-- Replayed for the target it records it passes; replayed for `aarch64-macos`, with every other input
-- the same, it is refused: the recorded target is not the verifier's, which the term checks before it
-- selects, runs or assembles anything (the kernel does not evaluate the compatibility emitter that
-- assembling the recorded run's output for the verified path would reach).
example : (downgraded.map (replay (build .checked .x86_64Linux otherBody))) = some true ∧
    (downgraded.map (replay (build .checked .aarch64Macos otherBody))) = some false := by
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

/-! ## The verifier's route -/

-- The checked receipt's file, replayed for the unchecked route, is refused: the term selects the
-- verifier's key, and the receipt's claim is the checked key's (`Driver.selectClaim`). Every other
-- input is the positive control's.
example : replay (build .unchecked .aarch64Macos bodyFile) receipt = false := by decide +kernel

/-- The producer's receipt of the unchecked build, with the body that build publishes. -/
private def uncheckedReceipt : Option Receipt :=
  Produce.lcbReceipt registry (claimFor .unchecked) (profile .aarch64Macos) []
    (build .unchecked .aarch64Macos (bodyFor .unchecked))

-- The downgrade in the other direction: the unchecked build's receipt passes for the unchecked route
-- and is refused for the checked route, the key a verifier of the checked guarantee names. Every
-- other input is the same.
example : (uncheckedReceipt.map (replay (build .unchecked .aarch64Macos (bodyFor .unchecked)))) = some true ∧
    (uncheckedReceipt.map (replay (build .checked .aarch64Macos (bodyFor .unchecked)))) = some false := by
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
