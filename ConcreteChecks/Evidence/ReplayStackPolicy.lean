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
* a certificate is refused when only its profile's budget, only its refusal's limit, only its
  refusal's number, only its image digest, only the verifier's image, only the verifier's manifest, only its
  evidence tag or only its format number differs from what the producer records. The manifest changes by one
  newline at its end, which changes its identity and neither the limit, the key's span nor the refusal. Where the change is in the record, the certificate is the
  producer's recorder's (`Produce.refusalRecord`), so its evidence is recorded for the change, and each part
  of the term is evaluated: only the part that binds what changed refuses it;
* another image with the same demand, which the policy refuses with the same refusal, is refused, so the
  recorded digest alone names the image;
* on a target without a final-image checker every limit is refused without an image;
* an earlier refusal of `concrete build` wins (`Concrete.Driver.BuildRefusal`): for a program over the nesting
  limit, and for a source without the `.con` extension, the producer records that refusal and the stack
  policy's certificate, which the recorder makes, does not replay.

The refusals without an image are evaluated by the kernel, except LCB's on x86_64-linux, whose assembly the
kernel does not reduce (`Concrete.Evidence.Codecs`). That one, and the controls on an image, whose stack
demand the kernel does not reduce either, are evaluated by compiled code (`#guard`). The evidence each certificate records
says which (`RefusalStage.evidence`): `tagged` requires the tag, and that the certificate with only the other
tag does not replay.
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

-- Only the recorded profile's budget: the project binding alone refuses it.
#guard
  let c := changed (stage := fun | .stack p i => .stack { p with maxImageStackBytes := 64 } i | s => s)
  c.any fun c => Replay.replayRefusal lcb63.input lcb63.manifest lcb63.image c.stage c.refusal &&
    decide (Replay.StageSelected lcb63 c.stage) && decide (Replay.IdentityChecks env lcb63.input c.identity) &&
    !decide (c.stage.ProjectMatches lcb63.manifest c.identity.manifest c.identity.languageRules) &&
    !replay lcb63 c

-- Only the limit or the number the refusal states: the replay alone refuses it.
#guard [Refusal.stackBudget "LCB" (.exceeds 64) 62 ⟨40, 55⟩, .stackBudget "LCB" (.exceeds 65) 63 ⟨40, 55⟩].all
  fun refusal => (changed (refusal := refusal)).any fun c =>
    @decide _ (Replay.RefusalChecks.decidable lcb63 c) && !replay lcb63 c

-- Only the image digest, only the verifier's image (the LLVM image, another demand; the damaged image), and
-- only the format number.
#guard (changed (stage := fun | .stack p _ => .stack p (some (fixture .executable 3)) | s => s)).any
  fun c => !replay lcb63 c
#guard (refused lcb63 lcbRefusal).any fun c =>
  !replay { lcb63 with image := some answerLlvmFile } c && !replay { lcb63 with image := some damaged } c &&
  !replay { lcb63 with image := none } c &&
  !replay lcb63 { c with schemaVersion := 9 }

/-- The LCB image with one more byte at the end of the file, which no segment or section holds. -/
private def longer : ByteArray := answerLcbFile.push 0

-- Another image the policy refuses with the same refusal: every check passes but the digest's.
#guard (refused lcb63 lcbRefusal).any fun c =>
  let i := { lcb63 with image := some longer }
  Driver.imageStackDemand .aarch64Linux longer == some 64 &&
    Driver.stackPolicyRefusal i.manifest i.target i.backend i.image == some c.refusal &&
    @decide _ (Replay.RefusalChecks.decidable i c) && !replay i c

-- Only the verifier's manifest, by a newline at its end: the stage is still the one the inputs select, and the
-- replay recomputes the recorded refusal, so only the recorded manifest identity refuses it.
#guard (refused lcb63 lcbRefusal).any fun c =>
  let i := { lcb63 with manifest := some ((manifest 63).push 10) }
  Replay.replayRefusal i.input i.manifest i.image c.stage c.refusal &&
    decide (Replay.StageSelected i c.stage) && decide (Replay.IdentityChecks env i.input c.identity) &&
    !decide (c.stage.ProjectMatches i.manifest c.identity.manifest c.identity.languageRules) && !replay i c

/-- The certificate with its refusal evidence under the other tag, `kernelChecked` for `compilerChecked` and
the reverse, with the same digest, and nothing else changed. -/
private def retagged (c : RefusalCertificate) : RefusalCertificate :=
  { c with evidenceGraph := c.evidenceGraph.map fun n =>
      { n with evidence := match n.evidence with
        | .kernelChecked d => .compilerChecked d | .compilerChecked d => .kernelChecked d | e => e } }

/-- The producer's certificate for `i` records `kernelChecked` evidence if `kernel`, else `compilerChecked`,
and replays; with only the other tag it does not, while its refusal does. -/
private def tagged (i : Replay.RefusalBuildInputs) (kernel : Bool) : Bool :=
  (Produce.refusal i).any fun c =>
    (if kernel then c.evidenceGraph matches [⟨0, .refusal, .kernelChecked _, []⟩]
      else c.evidenceGraph matches [⟨0, .refusal, .compilerChecked _, []⟩]) &&
    replay i c && !replay i (retagged c) &&
    Replay.replayRefusal i.input i.manifest i.image (retagged c).stage (retagged c).refusal &&
    (Replay.refusalEvidence (retagged c) == Replay.refusalEvidence c)

-- A refusal of a linked image: only compiled code computes the image's demand.
#guard tagged lcb63 false
#guard tagged llvm31 false

/-! ## A target without a final-image checker -/

private def unchecked (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (input : Stages.Input := Sanity.answerInput) : Replay.RefusalBuildInputs :=
  ⟨backend, target, input, some (manifest 8388608), env, none⟩

private def outcome (i : Replay.RefusalBuildInputs) : Option (Refusal × Bool) :=
  (Produce.refusal i).map fun c => (c.refusal, replay i c)

set_option maxRecDepth 100000

example : outcome (unchecked .llvm .x86_64Linux) =
    some (.stackBudget "LLVM" (.noChecker .x86_64Linux) 8388608 ⟨40, 55⟩, true) := by
  decide +kernel
example : outcome (unchecked .lcb .aarch64Macos) =
    some (.stackBudget "LCB" (.noChecker .aarch64Macos) 8388608 ⟨40, 55⟩, true) := by
  decide +kernel
#guard outcome (unchecked .lcb .x86_64Linux) ==
  some (.stackBudget "LCB" (.noChecker .x86_64Linux) 8388608 ⟨40, 55⟩, true)

-- The evidence tag of each: the kernel evaluates the first two, and only compiled code the third.
example : tagged (unchecked .llvm .x86_64Linux) true = true := by decide +kernel
example : tagged (unchecked .lcb .aarch64Macos) true = true := by decide +kernel
#guard tagged (unchecked .lcb .x86_64Linux) false

/-! ## Earlier refusals win -/

/-- `42` in 256 pairs of parentheses, which the nesting limit refuses. -/
private def nested : Stages.Input :=
  (Stages.Input.load "tests/slice0/nested.con" (r"fn main() -> u8 { return " ++ "".pushn '(' 256 ++ "42" ++
    "".pushn ')' 256 ++ "; }").toUTF8).toOption.get (by decide +kernel)

/-- The answer program in a file without the `.con` extension. -/
private def unnamed : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.txt" "fn main() -> u8 { return 20 + 22; }".toUTF8).toOption.get
    (by decide +kernel)

/-- The producer records exactly `earlier`, at the source stage, and the certificate replays; the stack
policy refuses the inputs too (its recorder makes a certificate for them), every check of that certificate
but the replay passes, and it does not replay. -/
private def earlierWins (i : Replay.RefusalBuildInputs) (earlier : Refusal) : Bool :=
  ((Produce.refusal i).any fun c => (c.stage matches .shared) && c.refusal == earlier && replay i c) &&
  (Produce.stackRefusalAt i (Driver.productionProfile i.backend i.target Driver.productionSSAWork
      ((manifestSelection i.manifest).elim 0 (·.2.2.2)))).any fun c =>
    @decide _ (Replay.RefusalChecks.decidable i c) && !replay i c

private def nesting : Refusal := (Driver.earlyRefusal nested).getD (.internal "no early refusal")

#guard nesting.code == "RESOURCE" && nesting.exitCode == 2 && nesting.message.contains "byte 280"
#guard earlierWins (unchecked .llvm .x86_64Linux nested) nesting
#guard earlierWins (unchecked .lcb .x86_64Linux nested) nesting
#guard earlierWins { llvm31 with input := nested } nesting
#guard earlierWins { lcb63 with input := nested } nesting
#guard earlierWins { llvm31 with input := unnamed } Driver.notConFile

end ConcreteChecks.Evidence.ReplayStackPolicy
