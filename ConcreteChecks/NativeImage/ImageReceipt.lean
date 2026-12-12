import ConcreteChecks.NativeImage.ImageClaims
import Concrete.NativeImage.Receipt

/-!
# The production receipt checker on aarch64-linux builds (R-0754, milestone 2)

The production receipt of a checked Slice 0 LCB build on aarch64-linux is `Receipt.receiptOf`, and
its checker `Receipt.checkReceipt` (sound: `Receipt.checkReceipt_sound`, which gives the selected
receipt checks `Certificate.SelectedReceiptChecks`). It refuses at the first of four steps that
fails: the registered checked run of the input at the production profile, the native plan of its
output, the plan's check of the trace (`Native.check`), and the replay of the binding over the image
the trace records (`ImageReplay.replayCheck`).

**The end-to-end control is the census.** `scripts/checks/compiler/native_image_census.lean`
(`receiptControls`) runs the native runner's real builds of `tests/slice0/answer.con`,
`tests/slice0/trap.con` and `tests/slice0/zero.con` under the pinned aarch64-linux policy,
requires each accepted LCB trace to record the image its build wrote, requires the `answer` image
to be byte-identical to the committed `tests/golden/native_image/aarch64-linux/answer-lcb.exe`
(`ImageClaims.answerLcbFile`), and runs `checkReceipt` on the accepted traces: it accepts the
`answer` and `zero` builds, and refuses exactly at the replay the `zero` build with its
linked image replaced by the `answer` image and the `answer` build with the `trap` LCB image. The
plan's trace check accepts those replacements, since the linker is an opaque tool
(`P_build_orchestration`).

**What the kernel proves of the same checker**, for every policy, stage directory, plan and trace
(no trace is in the kernel; the census supplies the real one):

- `answer_accepted`: the registered run of `answerInput` succeeds (`answerRun`, kernel-evaluated),
  and `checkReceipt` accepts every trace its native plan accepts whose image is the committed
  `answer` LCB image: the replay check of that image is kernel-evaluated (`answer_replayCheck`).
  `answerReceipt_selected` is `checkReceipt_sound` on it.
- `otherSource_refused`: `zeroInput` (`tests/slice0/zero.con`, which returns 0) has a
  successful registered run too (`zeroRun`); with the `answer` image linked, `checkReceipt`
  refuses at the replay, every conjunct of the receipt checks other than the replay holds
  (`Receipt.checks_iff_replay`), and the checks fail: the image's claim over the `zero`
  program would make the two programs' observations one (`exclusive`).
- `trapImage_refused`: the `answer` source's build with the `trap` LCB image linked, likewise.
- `undemanded_refused`, `unregistered_refused`, `refusedEvidence_refused`: the receipt checks fail
  for an image whose bytes determine no stack demand, a registry without an aarch64-linux reference,
  and an evidence reader that accepts nothing.

**What is not the production route.** The canonical codec (its encoders, digests and evidence
format) does not exist yet (ISS-0160); `Receipt.receiptCodec`'s hash is the identity and its
encoders are `Repr` renderings and constants, and the checker's evidence reader accepts exactly what
holds (`Receipt.soundEvidence`), so the evidence digest binds nothing yet. The replay context's
compiler and spec bytes and the certificate's checked frontend, BIR, adapter and profile evidence
are placeholders (ISS-0157).
-/

namespace ConcreteChecks.NativeImage.ImageReceipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Receipt
open Concrete.NativeImage.ImageReplay (replayCheck replayCheck_eq claimChecks referenceLaunch)
open Concrete.NativeImage.Arm64Process (Reads)
open ConcreteChecks.NativeImage.ImageClaims
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_answer_lcb aarch64Linux_trap_lcb)
open ConcreteChecks.NativeImage.CheckWitnesses (answerObs trapObs answerLcbCert trapLcbCert)
open ConcreteSpec.StageInterface

/-! ## The runs -/

/-- The registered checked LCB run of `answerInput` at the production profile, as the kernel
evaluates it (at the profile's fields, which are `lcbProfile`'s). -/
theorem answerRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked answerInput.stageSource (fun _ => true) = true := by
    unfold answerInput; decide +kernel
  have ⟨c, ran, _⟩ := Driver.KernelEval.carriers_of_test evaluated
  ⟨c, ran⟩

/-- `tests/slice0/zero.con`, byte for byte: a second program, which returns 0. -/
def zeroText : String := "fn main() -> u8 { return 0; }\n"

@[irreducible] def zeroInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/zero.con" zeroText.toUTF8).toOption.get (by decide +kernel)

@[irreducible] def zeroProgram : ConcreteSpec.Surface0.Program :=
  (Certificate.frontend zeroInput).get (by decide +kernel)

@[irreducible] def zeroObservation : ConcreteSpec.Transition.Observation :=
  (Certificate.sourceObservation zeroInput.project zeroProgram).get (by decide +kernel)

theorem zero_read : Certificate.frontend zeroInput = some zeroProgram := by
  unfold zeroProgram; exact (Option.some_get _).symm

theorem zero_source : SourceProgram zeroInput zeroProgram :=
  sourceProgram_of_frontend zero_read

theorem zero_observation :
    sourceObservation zeroInput.project zeroProgram = some zeroObservation := by
  unfold zeroObservation; exact (Option.some_get _).symm

theorem zero_observes :
    ConcreteSpec.Slice0Source.Execution.observes (zeroInput.project, zeroProgram)
      zeroObservation := by
  unfold zeroObservation; exact Certificate.observes_of _

/-- **The registered checked LCB run of `zeroInput` succeeds** at the production profile, as
the kernel evaluates it. -/
theorem zeroRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked zeroInput.stageSource (fun _ => true) = true := by
    unfold zeroInput; decide +kernel
  have ⟨c, ran, _⟩ := Driver.KernelEval.carriers_of_test evaluated
  ⟨c, ran⟩

/-- The `answer` certificate's expected observation does not read as the `zero` source's. -/
theorem answer_not_zero : ¬ Reads answerObs.status answerObs.stderr zeroObservation := by
  decide +kernel

/-- The `trap` certificate's expected observation does not read as the `answer` source's. -/
theorem trap_not_answer : ¬ Reads trapObs.status trapObs.stderr answerObservation := by
  decide +kernel

theorem answer_read : Certificate.frontend answerInput = some answerProgram := by
  unfold answerProgram; exact (Option.some_get _).symm

theorem answer_observation :
    sourceObservation answerInput.project answerProgram = some answerObservation := by
  unfold answerObservation; exact (Option.some_get _).symm

/-! ## The replay check on the committed images -/

/-- The replay check reads only the profile's target and image stack bound, which every plan's
receipt profile takes from the production profile. -/
theorem replayCheck_receiptProfile (plan : Native.Plan) :
    replayCheck (receiptProfile plan) = replayCheck productionProfile := rfl

/-- The claim checks of an accepted image within the bound, whose reference launch is provisioned,
are whether the certificate's observation reads as the source's. -/
theorem claimChecks_eq {budget : Nat} {input : Stages.Input} {bytes : Elf64.LEBytes}
    {cert : Arm64Check.Certificate} {program : ConcreteSpec.Surface0.Program}
    {o : ConcreteSpec.Transition.Observation} (ok : Arm64Check.check bytes cert = true)
    (window : cert.window ≤ budget) (observed : sourceObservation input.project program = some o)
    (provisioned : LaunchWitness.provisioned Elf64.aarch64Linux bytes cert referenceLaunch = true) :
    claimChecks budget input bytes cert program =
      decide (Reads cert.observation.status cert.observation.stderr o) := by
  simp [claimChecks, ok, window, observed, provisioned]

theorem answerLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_answer_lcb answerLcbCert referenceLaunch =
      true := by decide +kernel

theorem trapLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_trap_lcb trapLcbCert referenceLaunch =
      true := by decide +kernel

/-- **The replay check accepts the committed `answer` LCB image for `answerInput`**, at every plan's
receipt profile. -/
theorem answer_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput answerLcbFile = true := by
  rw [replayCheck_receiptProfile, answerLcbFile,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.answerLcb_derived answer_read,
    claimChecks_eq CheckWitnesses.answerLcb_checked (by decide) answer_observation
      answerLcb_provisioned]
  exact decide_eq_true answer_reads

/-- The replay check refuses the `answer` LCB image for `zeroInput`: the image's expected
observation does not read as the `zero` source's. -/
theorem zero_answerImage_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) zeroInput answerLcbFile = false := by
  rw [replayCheck_receiptProfile, answerLcbFile,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.answerLcb_derived zero_read,
    claimChecks_eq CheckWitnesses.answerLcb_checked (by decide) zero_observation
      answerLcb_provisioned]
  exact decide_eq_false answer_not_zero

/-- The replay check refuses the `trap` LCB image for `answerInput`. -/
theorem answer_trapImage_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput trapLcbFile = false := by
  rw [replayCheck_receiptProfile, trapLcbFile,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.trapLcb_derived answer_read,
    claimChecks_eq CheckWitnesses.trapLcb_checked (by decide) answer_observation
      trapLcb_provisioned]
  exact decide_eq_false trap_not_answer

/-- The checker on an input whose registered run is `c`, a plan of its output and a trace the plan
accepts is the replay check of the trace's image. -/
theorem checkReceipt_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ()) :
    checkReceipt policy cwd input trace =
      if replayCheck (receiptProfile plan) input trace.lcbBuild.image then .ok () else .error .replay := by
  simp only [checkReceipt, ran, planned, accepted]

/-! ## The positive receipt -/

/-- **The checker accepts the `answer` build.** The registered checked LCB run of `answerInput`
succeeds, and for every policy, stage directory, plan of its output and trace the plan accepts
whose image is the committed `answer` LCB image, `checkReceipt` accepts the trace. -/
theorem answer_accepted :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile → checkReceipt policy cwd answerInput trace = .ok () := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun planned accepted linked => ?_⟩
  rw [checkReceipt_eq ran planned accepted, linked, answer_replayCheck]
  rfl

/-- **The receipt of the `answer` build passes the selected checks**, through the checker
(`checkReceipt_sound`): for every trace `answer_accepted` accepts, the claim and codec the
certificate selects are the checked Slice 0 LCB instance's and the binding replays the image's
conditional-stack claim over the program the registered frontend reads, under the verifier's
reference registry and the sound evidence reader. -/
theorem answerReceipt_selected :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        SelectedReceiptChecks (slice := slice0) (receiptClaims soundEvidence) .checked
          (receiptContext trace (receiptProfile plan).tools) nativeReference trace.tools noNote
          answerInput none (receiptOf soundEvidence (receiptProfile plan) trace answerInput c.bir c.output)
          c.bir c.output trace.lcbBuild trace.lcbBuild.image := by
  obtain ⟨c, ran, accepts⟩ := answer_accepted
  refine ⟨c, ran, fun planned accepted linked => ?_⟩
  obtain ⟨c', ran', plan', planned', -, checks⟩ := checkReceipt_sound (accepts planned accepted linked)
  cases Except.ok.inj (ran.symm.trans ran')
  cases Except.ok.inj (planned.symm.trans planned')
  exact checks

/-! ## Single-change controls

Each control changes one thing in the positive receipt and is refused by the replay conjunct alone:
the source, the linked image, the registry or the evidence reader. The source and image controls
also show where the checker refuses (`.replay`) and that every other conjunct holds
(`Receipt.checks_iff_replay`). -/

/-- A semantics that never steps and observes nothing. -/
def inert (A : Type) : ConcreteSpec.Transition.Semantics A where
  State := Unit
  initial _ _ := True
  initialized _ := ⟨(), trivial⟩
  step _ _ _ := False
  result _ _ _ := False
  terminal _ _ _ h := h.elim
  safe _ _ := True
  trace _ _ := []
  permitted _ _ := True
  resultTrace _ _ _ h := h.elim
  traceGrows _ _ _ h := h.elim

/-- Models of the aarch64-linux reference on `profile` with inert intermediate views. A replayed
claim holds under the registered policy with every views (`ImageClaim.Replays`), these among them;
its proposition reads only the reference and the policy's judgments. -/
def anyViews (profile : ImageTheorem.Profile) (aarch64 : profile.target = .aarch64Linux) :
    Models profile aarch64 where
  llvmModule := inert _
  llvmWellFormed _ := True
  lcbBodyAssembly := inert _
  lcbAssembly := inert _
  objectOperands := inert _
  objects := inert _
  linked := inert _
  loaded := inert _
  runtime := inert _
  stackAdequate _ _ _ := True
  launchAdmitted _ _ := True
  osLive _ _ := True
  stderrAndExitAvailable _ _ := True

/-- **Two claims on one image share an observation.** Claims over two source programs for the same
image have a common run-ready launch at the image's demand; there the first program's terminating
source makes the process observe something, which both claims' maximal refinements make an
observation of each source. -/
theorem shared_observation {profile : ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux}
    {n : Models profile aarch64} {exe : ByteArray} {a b : ConcreteSpec.Core.SourcePathSpan.Project ×
      ConcreteSpec.Surface0.Program}
    (ha : ImageClaim.conditionalStack.proposition n a.1 a.2 exe)
    (hb : ImageClaim.conditionalStack.proposition n b.1 b.2 exe) :
    ∃ o, ConcreteSpec.Slice0Source.Execution.observes a o ∧
      ConcreteSpec.Slice0Source.Execution.observes b o := by
  obtain ⟨oa, observed⟩ := ImageClaim.sourceObserves ha
  obtain ⟨-, stack, demand, -, ⟨env, ready⟩, correct, -⟩ := ha
  obtain ⟨-, stack', demand', -, -, correct', -⟩ := hb
  cases demand.symm.trans demand'
  obtain ⟨o, q, finite, result⟩ :=
    correct.2.2 ⟨⟨oa, observed⟩, ConcreteSpec.Slice0Source.not_diverges a⟩ env ready
  obtain ⟨p, pfin, pres, -⟩ := (correct.2.1 env ready).1 q o finite result
  obtain ⟨p', pfin', pres', -⟩ := (correct'.2.1 env ready).1 q o finite result
  exact ⟨o, ⟨p, pfin, pres⟩, ⟨p', pfin', pres'⟩⟩

/-- **No image claims two programs with different observations.** If the certificate observation
`e` reads as the first program's observation and not as the second's, no image has
conditional-stack claims over both. -/
theorem exclusive {profile : ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux}
    {n : Models profile aarch64} {exe : ByteArray} {a b : ConcreteSpec.Core.SourcePathSpan.Project ×
      ConcreteSpec.Surface0.Program} {oa ob : ConcreteSpec.Transition.Observation}
    {e : Arm64Refine.Expected}
    (observesA : ConcreteSpec.Slice0Source.Execution.observes a oa)
    (observesB : ConcreteSpec.Slice0Source.Execution.observes b ob)
    (readsA : Reads e.status e.stderr oa) (notB : ¬ Reads e.status e.stderr ob)
    (ha : ImageClaim.conditionalStack.proposition n a.1 a.2 exe)
    (hb : ImageClaim.conditionalStack.proposition n b.1 b.2 exe) : False := by
  obtain ⟨o, toA, toB⟩ := shared_observation ha hb
  have isA := Option.some.inj
    ((ConcreteSpec.Slice0Source.observes_iff.mp observesA).symm.trans
      (ConcreteSpec.Slice0Source.observes_iff.mp toA))
  have isB := Option.some.inj
    ((ConcreteSpec.Slice0Source.observes_iff.mp observesB).symm.trans
      (ConcreteSpec.Slice0Source.observes_iff.mp toB))
  exact notB (isA.trans isB.symm ▸ readsA)

/-- The replay of a conditional-stack claim through the production registry, at an aarch64-linux
profile, over `input`'s program and `exe`, gives the claim under the registered policy with
`anyViews`, for the program the registered frontend reads. -/
theorem claim_of_replay {codec : Codec} {d : Digest .evidence} {profile : ImageTheorem.Profile}
    (aarch64 : profile.target = .aarch64Linux) {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    (source : SourceProgram input program) {exe : ByteArray}
    (replay : ImageBindingReplays codec nativeReference ConcreteSpec.StageInterface.slice0 input profile exe
      (.imageValidated .conditionalStack d)) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models (anyViews profile aarch64))
      input.project program exe := by
  obtain ⟨-, program', source', ⟨r, found, holds⟩, -⟩ := replay
  cases source.unique source'
  obtain ⟨Env, reference, policy⟩ := r
  cases profile with | mk target slots stack work tools =>
  cases aarch64
  cases Option.some.inj (registered.symm.trans found)
  exact holds (anyViews _ rfl)

/-- **Wrong source.** `zeroInput`'s registered run succeeds, and for every plan of its output and
every trace the plan accepts whose linked image is the `answer` LCB image: the checker refuses at the
replay, every conjunct of the receipt checks other than the replay holds, and the checks fail, since
the image's claim over the `zero` program would make the two programs' observations one. -/
theorem otherSource_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        checkReceipt policy cwd zeroInput trace = .error .replay ∧
        (ReplayOf soundEvidence nativeReference plan trace zeroInput →
          ChecksOf soundEvidence nativeReference plan trace zeroInput c) ∧
        ¬ ChecksOf soundEvidence nativeReference plan trace zeroInput c := by
  obtain ⟨c, ran⟩ := zeroRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked => ⟨?_, ?_, fun checks => ?_⟩⟩
  · rw [checkReceipt_eq ran planned accepted, linked, zero_answerImage_replayCheck]
    rfl
  · exact (checks_iff_replay soundEvidence nativeReference zeroInput ran planned accepted).mpr
  · have replay := (checks_iff_replay soundEvidence nativeReference zeroInput ran planned accepted).mp
      checks
    rw [ReplayOf, linked] at replay
    exact exclusive answer_observes zero_observes answer_reads answer_not_zero
      (answerLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.answerLcbCert.window ≤ productionProfile.maxImageStackBytes; decide))
      (claim_of_replay rfl zero_source replay)

/-- **Wrong image.** For the `answer` source's registered run, every plan of its output and every
trace the plan accepts whose linked image is the `trap` LCB image: the checker refuses at the replay,
every conjunct other than the replay holds, and the checks fail, since that image's claim is over
the `trap` program (`trapLcb_claim`). -/
theorem trapImage_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = trapLcbFile →
        checkReceipt policy cwd answerInput trace = .error .replay ∧
        (ReplayOf soundEvidence nativeReference plan trace answerInput →
          ChecksOf soundEvidence nativeReference plan trace answerInput c) ∧
        ¬ ChecksOf soundEvidence nativeReference plan trace answerInput c := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked => ⟨?_, ?_, fun checks => ?_⟩⟩
  · rw [checkReceipt_eq ran planned accepted, linked, answer_trapImage_replayCheck]
    rfl
  · exact (checks_iff_replay soundEvidence nativeReference answerInput ran planned accepted).mpr
  · have replay := (checks_iff_replay soundEvidence nativeReference answerInput ran planned accepted).mp
      checks
    rw [ReplayOf, linked] at replay
    exact exclusive trap_observes answer_observes trap_reads trap_not_answer
      (trapLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.trapLcbCert.window ≤ productionProfile.maxImageStackBytes; decide))
      (claim_of_replay rfl answer_source replay)

/-- The planted-`svc` image (`CheckWitnesses.svcImage`, the `trap` LLVM image with `svc #0` planted on its executed path),
byte for byte. -/
def svcFile : ByteArray := bytesOf CheckWitnesses.svcImage

/-- **An image without a demand.** The receipt of a build of the `answer` source whose linked image
is the planted-`svc` image is refused, for every run, plan and trace: its bytes determine no stack
demand (`CheckWitnesses.svc_no_demand`), and the claim needs one. -/
theorem undemanded_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    (linked : trace.lcbBuild.image = svcFile) :
    ¬ ChecksOf soundEvidence nativeReference plan trace answerInput c := by
  intro checks
  have replay : ReplayOf soundEvidence nativeReference plan trace answerInput := checks.2.2.2.2.2.2.2.2
  rw [ReplayOf, linked] at replay
  obtain ⟨-, stack, demand, -⟩ := claim_of_replay rfl answer_source replay
  have none : Arm64Check.stackDemand svcFile = none :=
    (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans CheckWitnesses.svc_no_demand
  rw [show (aarch64LinuxReference (receiptProfile plan).target rfl).stackDemand svcFile =
    Arm64Check.stackDemand svcFile from rfl, none] at demand
  cases demand

/-- **Unregistered target.** `answerReceipt_selected`'s receipt with only the registry changed to one
with no reference for aarch64-linux is refused, for every run, plan and trace. -/
theorem unregistered_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} :
    ¬ ChecksOf soundEvidence (fun _ => none) plan trace answerInput c :=
  fun checks => by
    obtain ⟨-, -, -, ⟨_, found, -⟩, -⟩ := checks.2.2.2.2.2.2.2.2
    cases found

/-- **Refused evidence.** `answerReceipt_selected`'s receipt with only the evidence reader changed to
one that accepts nothing is refused, for every run, plan and trace. -/
theorem refusedEvidence_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} :
    ¬ ChecksOf (fun _ _ => False) nativeReference plan trace answerInput c :=
  fun checks => by
    obtain ⟨-, _, -, _, accepted⟩ := checks.2.2.2.2.2.2.2.2
    exact accepted

end ConcreteChecks.NativeImage.ImageReceipt
