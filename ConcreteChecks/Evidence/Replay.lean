import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Kernel replay controls: LCB receipts (R-0743 step 7d.4)

The kernel evaluates the producer and the checked term `Replay.check` on the answer program
(`tests/slice0/answer.con`, `fn main() -> u8 { return 20 + 22; }`) in a project whose root manifest
pins the language-rules version (`language-rules-version = "0.1"`), for the CLI's registered checked
LCB claim on the verified path (`aarch64-macos`), where the kernel re-derives the body assembly
itself. The kernel resolves the manifest itself (`Certificate.manifestSelection`, through the
structural recognizer `ConcreteSpec.Project.Manifest.parse`).

Every value the kernel can derive comes from the producer route
(`ConcreteChecks.Evidence.Replay.Fixtures`): the claim from the registration, and the published body
and the receipt from one publication (`Produce.lcbPublish`: the registered run through the certified
sparse parse, the in-process assembly of its output, and the receipt recorded for the inputs with
that body); a control that publishes another body or records another target takes its receipt from
`Produce.lcbRecord`, the producer without its guards, on the registered run. The values the kernel
cannot derive are the replay environment's and are fixed as 32-byte fixtures: the compiler and
specification digests (`P_replay_identity`), the native object, link-input and executable digests
(compiled hashing). The published `lcb_rt.s` is the pinned backend's runtime lowering, which the
kernel does not evaluate (`Concrete.Evidence.Replay`, header); it is held at the empty file, which
replay binds only through its recorded digest. `Produce.lcbPublish_check`, `Produce.lcbReceipt_check`
and `Produce.lcbReceipt_registry` cover every value of each.

Each negative control changes one input or one field of a produced receipt and is refused by the
kernel's evaluation of `Replay.check`; the header of each says why only its target check can
refuse it. This module holds the positive control and the body control; the target and route
controls are `ConcreteChecks.Evidence.Replay.Target` and `ConcreteChecks.Evidence.Replay.Route`, the
controls of evidence the record format does not carry, of the record format and of the replay
environment `ConcreteChecks.Evidence.Replay.Attested`, and the name-component controls on the record
path `ConcreteChecks.Evidence.Replay.Names`.
The LLVM and refusal terms' controls are `ConcreteChecks.Evidence.ReplayLLVM` and
`ConcreteChecks.Evidence.ReplayRefusal`; the record limits' are
`ConcreteChecks.Evidence.ReplayLimits`.
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem

set_option maxRecDepth 100000

-- The registration records a claim for the key, the manifest resolves to the default SSA work
-- limit, and the run assembles.
example : ((registry.claims (key .checked)).map (·.claim)).isSome = true ∧
    (manifestSelection (some manifest)).map (·.2.2) = some Driver.productionSSAWork ∧
    bodyFile.size ≠ 0 := by
  decide +kernel

/-- **Positive replay, evaluated by the kernel.** The checked term accepts the produced receipt's
file: decoding, the manifest's resolution, selection, the run through the sparse parse, the
kernel's assembly of the body, and every digest by the list-form SHA-256 (`Digest.shaList`). -/
example : replay (build .checked .aarch64Macos bodyFile) receipt = true := by decide +kernel

/-! ## `KernelBody` -/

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

end ConcreteChecks.Evidence.Replay
