import ConcreteChecks.NativeImage.ImageClaims
import Concrete.NativeImage.Receipt

/-!
# The production receipt producer and checker on aarch64-linux builds (R-0754, milestone 2)

The production receipt of a checked Slice 0 LCB build on aarch64-linux and its evidence are what
`Receipt.issue` produces, and `Receipt.checkReceipt` checks a receipt and its evidence (sound:
`Receipt.checkReceipt_sound`, which gives the selected receipt checks
`Certificate.SelectedReceiptChecks` under the linked image's evidence reader
`Receipt.imageEvidence`). The checker refuses at the first step that fails: the registered checked
run of the input at the production profile, the native plan of its output, the plan's check of the
trace (`Native.check`), the evidence (the certificate the linked image's bytes determine), the
replay of the binding over that image (`ImageReplay.replayCheck`), and the receipt (the one the
build and the evidence determine).

**The end-to-end control is the census.** `scripts/checks/compiler/native_image_census.lean`
(`receiptControls`) runs the native runner's real builds of `tests/slice0/answer.con`,
`tests/slice0/trap.con` and `tests/slice0/zero.con` under the pinned aarch64-linux policy,
requires each accepted LCB trace to record the image its build wrote, requires the `answer` image
to be byte-identical to the committed `tests/golden/native_image/aarch64-linux/answer-lcb.exe`
(`ImageClaims.answerLcbFile`), issues the receipt and evidence of the `answer` and `zero` builds and
checks them: it accepts both, and refuses the `answer` build checked with the `zero` build's receipt
(a stale receipt) at the receipt, with corrupted evidence at the evidence, and refuses at the replay
the `zero` build with its linked image replaced by the `answer` image and the `answer` build with
the `trap` LCB image. The plan's trace check accepts those replacements, since the linker is an
opaque tool (`P_build_orchestration`).

**What the kernel proves of the same producer and checker**, for every policy, stage directory, plan
and trace (no trace is in the kernel; the census supplies the real one):

- `answer_accepted`: the registered run of `answerInput` succeeds (`answerRun`, kernel-evaluated),
  and for every trace its native plan accepts whose image is the committed `answer` LCB image,
  `issue` gives the build's receipt with the evidence `answerLcbCert` and `checkReceipt` accepts
  them: the replay check of that image is kernel-evaluated (`answer_replayCheck`).
  `answerReceipt_selected` is `checkReceipt_sound` on it.
- `staleReceipt_refused`: the same build checked with the receipt of any build of `zeroInput` is
  refused at the receipt (their source digests differ).
- `corruptedEvidence_refused`: the same build checked with `answerLcbCert` with its bound changed is
  refused at the evidence.
- `otherDigest_refused`: the receipt checks of a build with that image fail under the image's evidence
  reader whenever the binding's evidence digest is not `answerLcbCert`'s.
- `otherSource_refused`: `zeroInput` (`tests/slice0/zero.con`, which returns 0) has a
  successful registered run too (`zeroRun`); with the `answer` image linked, `checkReceipt`
  refuses every receipt at the replay, every conjunct of the receipt checks other than the replay
  holds (`Receipt.checks_iff_replay`), and the checks fail: the image's claim over the `zero`
  program would make the two programs' observations one (`exclusive`).
- `trapImage_refused`: the `answer` source's build with the `trap` LCB image linked, likewise.
- `undemanded_refused`, `unregistered_refused`: the receipt checks fail, under every evidence
  reader and digest, for an image whose bytes determine no stack demand and for a registry without
  an aarch64-linux reference.

**What is not the production route.** The canonical codec (its encoders, digests and evidence
format) does not exist yet (ISS-0160): `Receipt.receiptCodec`'s hash is the identity and the
evidence's bytes are its certificate's `Repr` rendering, and the receipt and evidence pass between
producer and checker as Lean values. The replay context's compiler and spec bytes and the
certificate's checked frontend, BIR, adapter and profile evidence are placeholders (ISS-0157).
-/

namespace ConcreteChecks.NativeImage.ImageReceipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Receipt
open Concrete.NativeImage.ImageReplay
  (replayCheck replayCheck_eq claimChecks_eq referenceLaunch certificateOf_of_agree)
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

theorem answerLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_answer_lcb answerLcbCert referenceLaunch =
      true := by decide +kernel

theorem trapLcb_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux aarch64Linux_trap_lcb trapLcbCert referenceLaunch =
      true := by decide +kernel

/-- The replay check reads only the profile's target and image stack bound, which every plan's
receipt profile takes from the production profile. -/
theorem replayCheck_receiptProfile (plan : Native.Plan) :
    replayCheck (receiptProfile plan) = replayCheck productionProfile := rfl

/-- **The replay check accepts the committed `answer` LCB image for `answerInput`**, at every plan's
receipt profile. -/
theorem answer_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput answerLcbFile = true := by
  rw [replayCheck_receiptProfile, answerLcbFile_eq,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.answerLcb_derived answer_read,
    claimChecks_eq CheckWitnesses.answerLcb_checked (by decide) answer_observation
      answerLcb_provisioned]
  exact decide_eq_true answer_reads

/-- The replay check refuses the `answer` LCB image for `zeroInput`: the image's expected
observation does not read as the `zero` source's. -/
theorem zero_answerImage_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) zeroInput answerLcbFile = false := by
  rw [replayCheck_receiptProfile, answerLcbFile_eq,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.answerLcb_derived zero_read,
    claimChecks_eq CheckWitnesses.answerLcb_checked (by decide) zero_observation
      answerLcb_provisioned]
  exact decide_eq_false answer_not_zero

/-- The replay check refuses the `trap` LCB image for `answerInput`. -/
theorem answer_trapImage_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput trapLcbFile = false := by
  rw [replayCheck_receiptProfile, trapLcbFile_eq,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.trapLcb_derived answer_read,
    claimChecks_eq CheckWitnesses.trapLcb_checked (by decide) answer_observation
      trapLcb_provisioned]
  exact decide_eq_false trap_not_answer

/-- The certificate the committed `answer` LCB image's bytes determine. -/
theorem answerLcbFile_derived :
    Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray answerLcbFile) = some answerLcbCert :=
  (certificateOf_of_agree (bytesOf_agree _)).trans CheckWitnesses.answerLcb_derived

/-- The certificate the committed `trap` LCB image's bytes determine. -/
theorem trapLcbFile_derived :
    Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trapLcbFile) = some trapLcbCert :=
  (certificateOf_of_agree (bytesOf_agree _)).trans CheckWitnesses.trapLcb_derived

/-! ## The positive receipt -/

/-- **The producer and the checker accept the `answer` build.** The registered checked LCB run of
`answerInput` succeeds, and for every policy, stage directory, plan of its output and trace the plan
accepts whose image is the committed `answer` LCB image, `issue` gives the build's receipt with the
evidence `answerLcbCert`, and `checkReceipt` accepts them. -/
theorem answer_accepted :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        issue policy cwd answerInput trace =
            .ok (receiptFor trace answerInput c plan answerLcbCert, answerLcbCert) ∧
          checkReceipt policy cwd answerInput trace (receiptFor trace answerInput c plan answerLcbCert)
            answerLcbCert = .ok () := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun planned accepted linked => ?_⟩
  have derived := linked ▸ answerLcbFile_derived
  refine ⟨issue_eq ran planned accepted derived, ?_⟩
  rw [checkReceipt_eq ran planned accepted derived, linked, answer_replayCheck]
  simp only [↓reduceIte]

/-- **The receipt of the `answer` build passes the selected checks**, through the checker
(`checkReceipt_sound`): for every trace `answer_accepted` accepts, the claim and codec the
certificate selects are the checked Slice 0 LCB instance's and the binding, whose evidence digest
is `answerLcbCert`'s, replays the image's conditional-stack claim over the program the registered
frontend reads, under the verifier's reference registry and the image's evidence reader. -/
theorem answerReceipt_selected :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        SelectedReceiptChecks (slice := slice0) (receiptClaims (imageEvidence trace.lcbBuild.image))
          .checked (receiptContext trace (receiptProfile plan).tools) nativeReference trace.tools noNote
          answerInput none (receiptFor trace answerInput c plan answerLcbCert)
          c.bir c.output trace.lcbBuild trace.lcbBuild.image := by
  obtain ⟨c, ran, accepts⟩ := answer_accepted
  refine ⟨c, ran, fun planned accepted linked => ?_⟩
  obtain ⟨c', ran', plan', planned', -, -, -, -, checks⟩ :=
    checkReceipt_sound (accepts planned accepted linked).2
  cases Except.ok.inj (ran.symm.trans ran')
  cases Except.ok.inj (planned.symm.trans planned')
  exact checks

/-! ## The receipt and its evidence

Each control changes one of the two things the checker consumes besides the trace: the receipt or
the evidence. -/

/-- The `zero` and `answer` sources differ. -/
theorem zero_source_ne : zeroInput.source ≠ answerInput.source := by decide +kernel

/-- **Stale receipt.** For the `answer` source's registered run, every plan of its output and every
trace the plan accepts whose linked image is the committed `answer` LCB image, the checker with the
build's evidence refuses at the receipt the receipt of any build of `zeroInput`, with any evidence:
it records the `zero` source's digest. -/
theorem staleReceipt_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        ∀ (zc : Driver.Carriers slice0 lcbProfile) (zplan : Native.Plan) (ztrace : Native.Trace)
          (zcert : Arm64Check.Certificate),
          checkReceipt policy cwd answerInput trace (receiptFor ztrace zeroInput zc zplan zcert)
            answerLcbCert = .error .receipt := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked zc zplan ztrace zcert => ?_⟩
  have derived := linked ▸ answerLcbFile_derived
  rw [checkReceipt_eq ran planned accepted derived, linked, answer_replayCheck]
  have stale : receiptFor ztrace zeroInput zc zplan zcert ≠
      receiptFor trace answerInput c plan answerLcbCert := fun same =>
    zero_source_ne (congrArg (fun r : Receipt => r.certificate.identity.source.bytes) same)
  simp only [stale, ↓reduceIte]

/-- **Corrupted evidence.** For the same builds, the checker with the build's receipt and
`answerLcbCert` with its bound changed refuses at the evidence: it is not the certificate the
image's bytes determine. -/
theorem corruptedEvidence_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        checkReceipt policy cwd answerInput trace (receiptFor trace answerInput c plan answerLcbCert)
          { answerLcbCert with bound := answerLcbCert.bound + 1 } = .error .evidence := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked => ?_⟩
  refine checkReceipt_evidence ran planned accepted ?_ _
  rw [linked, answerLcbFile_derived]
  exact fun same => Nat.succ_ne_self _ (congrArg Arm64Check.Certificate.bound (Option.some.inj same)).symm

/-- **Another digest.** The receipt checks of a build whose linked image is the committed `answer`
LCB image fail under the image's evidence reader, for every run, plan and trace, when the binding's
evidence digest is not `answerLcbCert`'s: the reader accepts only the digest of the certificate the
image's bytes determine. -/
theorem otherDigest_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} {d : Digest .evidence}
    (linked : trace.lcbBuild.image = answerLcbFile) (other : d ≠ evidenceOf answerLcbCert) :
    ¬ ChecksOf (imageEvidence trace.lcbBuild.image) nativeReference plan trace answerInput c d :=
  fun checks => by
    obtain ⟨-, _, -, _, -, cert, derived, -, digest⟩ := checks.2.2.2.2.2.2.2.2
    rw [linked, answerLcbFile_derived] at derived
    cases Option.some.inj derived
    exact other digest

/-! ## Single-change controls

Each control changes one thing in the positive receipt and is refused by the replay conjunct alone:
the source, the linked image, the registry or the evidence reader. The source and image controls
also show where the checker refuses (`.replay`) and that every other conjunct holds
(`Receipt.checks_iff_replay`). -/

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
every trace the plan accepts whose linked image is the `answer` LCB image: the checker refuses every
receipt with the image's evidence at the replay, every conjunct of the receipt checks other than the
replay holds, and the checks fail, since the image's claim over the `zero` program would make the
two programs' observations one. -/
theorem otherSource_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        (∀ r, checkReceipt policy cwd zeroInput trace r answerLcbCert = .error .replay) ∧
        ∀ evidence d, (ReplayOf evidence nativeReference plan trace zeroInput d →
          ChecksOf evidence nativeReference plan trace zeroInput c d) ∧
        ¬ ChecksOf evidence nativeReference plan trace zeroInput c d := by
  obtain ⟨c, ran⟩ := zeroRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked =>
    ⟨fun r => ?_, fun evidence d => ⟨?_, fun checks => ?_⟩⟩⟩
  · rw [checkReceipt_eq ran planned accepted (linked ▸ answerLcbFile_derived), linked,
      zero_answerImage_replayCheck]
    rfl
  · exact (checks_iff_replay evidence nativeReference zeroInput ran planned accepted d).mpr
  · have replay := (checks_iff_replay evidence nativeReference zeroInput ran planned accepted d).mp
      checks
    have claim := claim_of_replay rfl zero_source replay
    rw [linked] at claim
    exact exclusive answer_observes zero_observes answer_reads answer_not_zero
      (answerLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.answerLcbCert.window ≤ productionProfile.maxImageStackBytes; decide)) claim

/-- **Wrong image.** For the `answer` source's registered run, every plan of its output and every
trace the plan accepts whose linked image is the `trap` LCB image: the checker refuses every receipt
with the image's evidence at the replay, every conjunct other than the replay holds, and the checks
fail, since that image's claim is over the `trap` program (`trapLcb_claim`). -/
theorem trapImage_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = trapLcbFile →
        (∀ r, checkReceipt policy cwd answerInput trace r trapLcbCert = .error .replay) ∧
        ∀ evidence d, (ReplayOf evidence nativeReference plan trace answerInput d →
          ChecksOf evidence nativeReference plan trace answerInput c d) ∧
        ¬ ChecksOf evidence nativeReference plan trace answerInput c d := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked =>
    ⟨fun r => ?_, fun evidence d => ⟨?_, fun checks => ?_⟩⟩⟩
  · rw [checkReceipt_eq ran planned accepted (linked ▸ trapLcbFile_derived), linked,
      answer_trapImage_replayCheck]
    rfl
  · exact (checks_iff_replay evidence nativeReference answerInput ran planned accepted d).mpr
  · have replay := (checks_iff_replay evidence nativeReference answerInput ran planned accepted d).mp
      checks
    have claim := claim_of_replay rfl answer_source replay
    rw [linked] at claim
    exact exclusive trap_observes answer_observes trap_reads trap_not_answer
      (trapLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.trapLcbCert.window ≤ productionProfile.maxImageStackBytes; decide)) claim

/-- The planted-`svc` image (`CheckWitnesses.svcImage`, the `trap` LLVM image with `svc #0` planted on its executed path),
byte for byte. -/
def svcFile : ByteArray := bytesOf CheckWitnesses.svcImage

/-- **An image without a demand.** The receipt of a build of the `answer` source whose linked image
is the planted-`svc` image is refused, for every run, plan, trace, evidence reader and digest: its
bytes determine no stack demand (`CheckWitnesses.svc_no_demand`), and the claim needs one. -/
theorem undemanded_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    {evidence : Digest .evidence → Prop → Prop} {d : Digest .evidence}
    (linked : trace.lcbBuild.image = svcFile) :
    ¬ ChecksOf evidence nativeReference plan trace answerInput c d := by
  intro checks
  have replay : ReplayOf evidence nativeReference plan trace answerInput d := checks.2.2.2.2.2.2.2.2
  have claim := claim_of_replay rfl answer_source replay
  rw [linked] at claim
  obtain ⟨-, stack, demand, -⟩ := claim
  have none : Arm64Check.stackDemand svcFile = none :=
    (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans CheckWitnesses.svc_no_demand
  rw [show (aarch64LinuxReference (receiptProfile plan).target rfl).stackDemand svcFile =
    Arm64Check.stackDemand svcFile from rfl, none] at demand
  cases demand

/-- **Unregistered target.** `answerReceipt_selected`'s receipt with only the registry changed to one
with no reference for aarch64-linux is refused, for every run, plan, trace, evidence reader and
digest. -/
theorem unregistered_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    {evidence : Digest .evidence → Prop → Prop} {d : Digest .evidence} :
    ¬ ChecksOf evidence (fun _ => none) plan trace answerInput c d :=
  fun checks => by
    obtain ⟨-, -, -, ⟨_, found, -⟩, -⟩ := checks.2.2.2.2.2.2.2.2
    cases found

end ConcreteChecks.NativeImage.ImageReceipt
