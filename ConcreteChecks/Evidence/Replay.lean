import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Kernel replay controls: LCB receipts (R-0743 step 7d.4)

The kernel evaluates the producer (`Produce.lcbPublish`) on the answer program
(`tests/slice0/answer.con`, `fn main() -> u8 { return 20 + 22; }`) in a project whose root manifest
pins the language-rules version (`language-rules-version = "0.1"`), for the CLI's registered checked
LCB claim on the verified path (`aarch64-macos`), where the producer's publication is the
in-process assembly of the run's output; the producer resolves the manifest itself
(`Certificate.manifestSelection`, through the structural recognizer
`ConcreteSpec.Project.Manifest.parse`). The kernel does not evaluate the checked term
`Replay.check` on a whole receipt file: the positive control is the producer's completeness theorem
(`Produce.lcbPublish_check`) applied to the publication the kernel evaluates (`published`).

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

Each negative control changes one input or one field of a produced receipt. The kernel evaluates
only small facts of it (the record limits on its file, the receipt's own field checks, a failed claim
selection), and the refusal follows from the structural lemmas of the checked term
(`Replay.Checks.iff_fields`, `Replay.check_refused`, `Replay.check_unselected`) and the producer's
specifications (`Produce.lcbPublish_spec`, `Produce.lcbRecord_spec`); evaluating the whole term on
a receipt forces every recorded digest, about 5 GB each. The header of each says why only its target
check can refuse it. This module holds the positive control and the body control; the target and route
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
    (manifestSelection (some manifest)).map (·.2.2.1) = some Driver.productionSSAWork ∧
    bodyFile.size ≠ 0 := by
  decide +kernel

/-- **Positive replay.** The checked term accepts the publication's receipt file with the body
published. This is `Produce.lcbPublish_check` (every publication passes decoding, the manifest's
resolution, selection, the run through the sparse parse, the kernel's assembly of the body, and every
digest) applied to the publication the kernel evaluates (`published`); the kernel does not evaluate
the checked term here. -/
theorem accepted : replay (build .checked .aarch64Macos bodyFile) receipt = true := by
  have accepted := Produce.lcbPublish_check publication_eq
  exact accepted

/-! ## `KernelBody` -/

/-- The receipt recorded, without the producer's guards, for the same run with the other body
published: its body digest is the other body's (`recordFor`). -/
private def otherReceipt : Option Receipt := recordFor .checked .aarch64Macos otherBody

/-- The kernel evaluates the record and the limits: the record is within the limits. -/
private theorem otherReceipt_within :
    (otherReceipt.map fun r => Records.within (Records.receiptFile.encode r)) = some true := by
  decide +kernel

/-- The kernel's body check alone is `false` on it: the other body is not its assembly of the run. -/
private theorem otherBody_refused :
    withRun .aarch64Macos false (fun c => Replay.kernelBody .lcbVerified c.output otherBody) = false := by
  decide +kernel

-- The checked term refuses it, and by the body check alone: on a recorded receipt within the limits the
-- checked term is exactly `kernelBody` (`recordFor_check`, from `Produce.lcbRecord_check`), and every
-- other check passes.
example : (otherReceipt.map (replay (build .checked .aarch64Macos otherBody))) = some false := by
  have within := otherReceipt_within
  cases recorded : otherReceipt with
  | none => rw [recorded] at within; cases within
  | some r =>
    rw [recorded] at within
    simp only [Option.map_some, Option.some.injEq] at within ⊢
    rw [recordFor_check recorded within]
    exact otherBody_refused

end ConcreteChecks.Evidence.Replay
