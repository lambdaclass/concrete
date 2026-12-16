import Concrete.Evidence.Produce
import ConcreteChecks.Evidence.Fixture
import ConcreteChecks.NativeImage.ImageClaims

/-!
# Stack-policy refusals and their replay

`Produce.refusal` and `Replay.checkRefusal` on the answer program (`fn main() -> u8 { return 20 + 22; }`)
in a project that sets `[policy] max-stack-bytes`, with the committed aarch64-linux images of both
backends (`answerLcbFile`, demand 64; `answerLlvmFile`, demand 32):

* a limit equal to the demand is not refused, and one byte below it is refused with the demand, and the
  refusal replays;
* an image the final-image checker does not accept (the LCB image with the first byte of its ELF magic
  zeroed) is refused at
  the largest limit, and the refusal replays;
* a certificate is refused when only its recorded budget, only its refusal's limit, only its
  refusal's number, only its image digest, only the verifier's image, only the verifier's manifest or only its format
  number differs from what the producer records. The first two take the certificate of the producer's recorder
  (`Produce.refusalRecord`), so its evidence is recorded for the change, and evaluate each part of the
  term: only the part that binds what changed refuses it;
* on x86_64-linux, which has no final-image checker, every limit is refused without an image.

The last is evaluated by the kernel. The others hash and check image files of several kilobytes, which
compiled code evaluates here (`#guard`).
-/

namespace ConcreteChecks.Evidence.ReplayStackPolicy

open Concrete Concrete.Evidence Concrete.Certificate Concrete.ImageTheorem
open ConcreteChecks.NativeImage.ImageClaims

private def env : Replay.Environment :=
  ⟨fixture .compiler 1, fixture .spec 2, [], ["fixture execution trust"]⟩

private def manifest (limit : Nat) : ByteArray :=
  s!"language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = {limit}\n".toUTF8

private def build (backend : Interfaces.BackendKind) (image : ByteArray) (limit : Nat) :
    Replay.RefusalBuildInputs :=
  ⟨backend, .aarch64Linux, Sanity.answerInput, some (manifest limit), env, some image⟩

private def replay (i : Replay.RefusalBuildInputs) (c : RefusalCertificate) : Bool :=
  Replay.checkRefusal ⟨i, Records.refusalFile.encode c⟩

/-- The producer's certificate, if it records exactly `refusal`. -/
private def refused (i : Replay.RefusalBuildInputs) (refusal : Refusal) : Option RefusalCertificate :=
  (Produce.refusal i).filter (·.refusal == refusal)

private def lcb63 := build .lcb answerLcbFile 63
private def llvm31 := build .llvm answerLlvmFile 31
private def lcbRefusal : Refusal := .stackBudget "LCB" (.exceeds 64) 63 ⟨40, 55⟩
private def llvmRefusal : Refusal := .stackBudget "LLVM" (.exceeds 32) 31 ⟨40, 55⟩

-- Equal to the demand: no refusal. One byte below: refused with the demand, and replayed.
#guard (Produce.refusal (build .lcb answerLcbFile 64)).isNone
#guard (Produce.refusal (build .llvm answerLlvmFile 32)).isNone
#guard (refused lcb63 lcbRefusal).any (replay lcb63)
#guard (refused llvm31 llvmRefusal).any (replay llvm31)

/-- The LCB image with the first byte of its ELF magic zeroed: the reader refuses it. -/
private def damaged : ByteArray := answerLcbFile.set! 0 0

#guard
  let i := build .lcb damaged 9223372036854775807
  (refused i (.stackBudget "LCB" .notAccepted 9223372036854775807 ⟨40, 55⟩)).any (replay i)

/-- The certificate with its recorded stage changed by `stage` and its refusal by `refusal`, through the
producer's recorder: its evidence is that change's. -/
private def changed (stage : RefusalStage → RefusalStage := id) (refusal : Refusal := lcbRefusal) :
    Option RefusalCertificate := do
  Produce.refusalRecord lcb63 (stage (← refused lcb63 lcbRefusal).stage) refusal

-- The recorder gives back the produced certificate when nothing changes.
#guard changed.any (replay lcb63)

-- Only the recorded budget: the project binding alone refuses it.
#guard
  let c := changed (stage := fun | .stack p i _ => .stack p i 64 | s => s)
  c.any fun c => Replay.replayRefusal lcb63.input lcb63.manifest lcb63.image c.stage c.refusal &&
    decide (Replay.StageSelected lcb63 c.stage) && decide (Replay.IdentityChecks env lcb63.input c.identity) &&
    !decide (c.stage.ProjectMatches lcb63.manifest c.identity.manifest c.identity.languageRules) &&
    !replay lcb63 c

-- Only the limit or the number the refusal states: the replay alone refuses it.
#guard [Refusal.stackBudget "LCB" (.exceeds 64) 62 ⟨40, 55⟩, .stackBudget "LCB" (.exceeds 65) 63 ⟨40, 55⟩].all
  fun refusal => (changed (refusal := refusal)).any fun c =>
    @decide _ (Replay.RefusalChecks.decidable lcb63 c) && !replay lcb63 c

-- Only the image digest, only the verifier's image (the LLVM image, another demand; the damaged image), only
-- the verifier's manifest (another limit that refuses the image too), and only the format number.
#guard (changed (stage := fun | .stack p _ b => .stack p (some (fixture .executable 3)) b | s => s)).any
  fun c => !replay lcb63 c
#guard (refused lcb63 lcbRefusal).any fun c =>
  !replay { lcb63 with image := some answerLlvmFile } c && !replay { lcb63 with image := some damaged } c &&
  !replay { lcb63 with image := none } c &&
  !replay { lcb63 with manifest := some (manifest 62) } c &&
  !replay lcb63 { c with schemaVersion := 9 }

/-! ## A target without a final-image checker -/

private def unchecked : Replay.RefusalBuildInputs :=
  ⟨.lcb, .x86_64Linux, Sanity.answerInput,
    some "language-rules-version = \"0.1\"\n[policy]\nmax-stack-bytes = 8388608\n".toUTF8, env, none⟩

set_option maxRecDepth 100000

example : (Produce.refusal unchecked).map (fun c => (c.refusal, replay unchecked c)) =
    some (.stackBudget "LCB" (.noChecker .x86_64Linux) 8388608 ⟨40, 55⟩, true) := by
  decide +kernel

end ConcreteChecks.Evidence.ReplayStackPolicy
