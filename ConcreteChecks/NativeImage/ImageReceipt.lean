import ConcreteChecks.NativeImage.ReturnCheckControls
import Concrete.NativeImage.Receipt

/-!
# The production receipt producer and checker on aarch64-linux builds (R-0754, milestones 2 and 3)

The production receipt of a checked Slice 0 LCB build on aarch64-linux and its evidence are what
`Receipt.issue` produces: the receipt file in the library's record encoding (`Evidence.Records`) and
the certificate the linked image's bytes determine. `Receipt.checkReceipt` checks a receipt file and
its evidence (sound: `Receipt.checkReceipt_sound`, which gives that the file decodes within the
record limits to the build's receipt and the selected receipt checks
`Certificate.SelectedValidatedReceiptChecks` under the linked image's evidence reader
`Receipt.imageEvidence`). The checker refuses at the first step that fails: the registered checked
run of the input at the production profile, the native plan of its output, the plan's check of the
trace (`Native.check`), the evidence (the certificate the linked image's bytes determine), the
O-IW checks of that image against the run's output (`ReturnCheck.wordsCheck`), the replay of the
binding over that image (`ImageReplay.replayCheck`), the build's receipt (a payload
outside SHA-256's domain), the file (the encoding of the receipt the build and the evidence
determine) and the record limits.

**The end-to-end control is the census.** `scripts/checks/compiler/native_image_census.lean`
(`receiptControls`) runs the native runner's real builds of `tests/slice0/answer.con`,
`tests/slice0/trap.con` and `tests/slice0/zero.con` under the pinned aarch64-linux policy,
requires each accepted LCB trace to record the image its build wrote, requires the `answer` image
to be byte-identical to the committed `tests/golden/native_image/aarch64-linux/answer-lcb.exe`
(`ImageClaims.answerLcbFile`), issues the receipt file and evidence of the `answer` and `zero` builds
and checks them: it accepts both, and refuses the `answer` build checked with the `zero` build's
receipt file (a stale receipt) at the receipt, with corrupted evidence at the evidence, and refuses
at the return words the `zero` build with its linked image replaced by the `answer` image and the
`answer` build with the `trap` LCB image. The plan's trace check accepts those replacements, since the
linker is an opaque tool (`P_build_orchestration`).

**What the kernel proves of the same producer and checker**, for every policy, stage directory, plan
and trace (no trace is in the kernel; the census supplies the real one). The build's receipt
(`Receipt.receiptFor`) hashes the trace's files, so the statements are for every receipt it records
and, where the producer is run, whose file is within the record limits:

- `answer_accepted`: the registered run of `answerInput` succeeds (`answerRun`, kernel-evaluated),
  and for every trace its native plan accepts whose image is the committed `answer` LCB image,
  `issue` gives the build's receipt file with the evidence `answerLcbCert` and `checkReceipt` accepts
  them: the O-IW checks (`ReturnCheckControls.answer_wordsCheck`) and the replay check
  (`answer_replayCheck`) of that image are kernel-evaluated. `answerReceipt_selected` is
  `checkReceipt_sound` on it.
- `staleReceipt_refused`: the same build checked with the receipt file of any build of `zeroInput`
  is refused at the receipt (their source digests differ, `zero_digest_ne`, kernel-evaluated
  SHA-256).
- `corruptedEvidence_refused`: the same build checked with `answerLcbCert` with its bound changed is
  refused at the evidence, whatever the file.
- `otherDigest_refused`: the receipt checks of a build with that image fail under the image's evidence
  reader whenever the binding's evidence digest is not `answerLcbCert`'s.
- `otherSource_refused` (a body that does not simulate): `zeroInput` (`tests/slice0/zero.con`, which
  returns 0) has a successful registered run too (`zeroRun`, whose body returns 0); with the `answer`
  image linked, the O-IW check accepts the image (both tables are empty) and the simulation check
  refuses it (its body returns 42), and `checkReceipt` refuses every file at the return words. Every
  conjunct of the receipt checks other than the replay holds (`Receipt.checks_iff_replay`), and the
  checks fail: the image's claim over the `zero` program would make the two programs' observations
  one (`exclusive`).
- `trapImage_refused` (the wrong table): the `answer` source's build with the `trap` LCB image
  linked. The O-IW check refuses the image at the table, with its reach check accepting it, and
  `checkReceipt` refuses every file at the return words; the receipt checks fail likewise. The
  simulation check refuses this pair too (`ReturnCheckControls.trap_answerBody_refused`), so the
  control does not isolate the table check (ISS-XXXX).
- `reentryImage_refused`, `unnamedImage_refused`: the replay check accepts each image for the
  `answer` source, and only the O-IW checks refuse it, at the return words. `reentry`
  (`ReturnCheckControls.reentry`, whose `main` has a branch into the body after the call) is refused
  by the simulation check, whose returns check refuses it. The table check, which runs first, refuses
  it too, so the control does not isolate the simulation check (ISS-XXXX). `unnamed` (the `answer`
  image with its `concrete_body` symbol renamed, so it has no call site; its code, data and
  certificate are the `answer` image's) is refused by the O-IW check at the table; the simulation check needs a call site
  too, so this control does not isolate the table check either (ISS-XXXX).
- `undemanded_refused`, `unregistered_refused`: the receipt checks fail for an image whose bytes
  determine no stack demand and for a registry without an aarch64-linux reference.
- `answer_siteObligation_refuted`: for every trace the `answer` output's plan accepts, the statement
  that every build whose handoff consumes that output links an image with a call site
  (`Arm64Claim.callSite`) is false: the handoff relinked to the image with no bytes is still a
  handoff (`Arm64Claim.handoffs_relink`, `siteObligation_vacuous`). O-IW at the image must be
  bounded by the image's own bytes, not by the handoff.

**What is not the production route.** The evidence's bytes are its certificate's `Repr` rendering
(`Receipt.certificateBytes`), not a canonical encoding, and the evidence passes between producer and
checker as a Lean value. The replay environment's compiler and specification bytes are fixed
placeholders (`Receipt.compilerBytes`, `Receipt.specBytes`).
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
open ConcreteChecks.NativeImage.ReturnCheckControls (answerLcb_provisioned trapLcb_provisioned
  answerRun_input answer_wordsCheck runtimeInput_of_lines answerLcb_table answerLcb_reached answerLcb_returns
  trap_answerInput_refused reentry reentryCert reentry_derived reentry_checked reentry_provisioned
  reentry_refused)
open Concrete.NativeImage.ReturnCheck (wordsCheck wordsCheck_of_agree returnCheck simulateCheck
  tableCheck_of tableCheck_sound simulateCheck_refused simulateCheck_of_none bodyWord reachCheck)
open Concrete.Backend.Runtime (qbeDiagnostics)
open ConcreteSpec.StageInterface

/-! ## The runs -/

/-- The registered checked LCB run of `answerInput` at the production profile, as the kernel
evaluates it (at the profile's fields, which are `lcbProfile`'s). -/
theorem answerRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c :=
  have ⟨c, ran, _⟩ := answerRun_input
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
the kernel evaluates it: its runtime input renders the empty table (the run has no trap site,
`ReturnCheckControls.runtimeInput_of_lines`), and its LCB body returns 0 (`ReturnCheck.bodyWord`). -/
theorem zeroRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput = (qbeDiagnostics []).toUTF8 ∧
      bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 0 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked zeroInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine zeroInput.stageSource.project) = some [] ∧
        bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 0)) = true := by
    unfold zeroInput; decide +kernel
  have ⟨c, ran, test⟩ := Driver.KernelEval.carriers_of_test evaluated
  have ⟨lines, word⟩ := of_decide_eq_true test
  ⟨c, ran, runtimeInput_of_lines ran lines, word⟩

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

/-- **The route's O-IW checks accept the committed `answer` LCB image** against the registered
checked run of `answerInput`, as the checker reads the file
(`ReturnCheckControls.answer_wordsCheck`). -/
theorem answerFile_words {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c) :
    wordsCheck (c.output : Interfaces.LCBInput lcbProfile) (Elf64.LEBytes.ofByteArray answerLcbFile) =
      true := by
  obtain ⟨c', ran', words⟩ := answer_wordsCheck
  cases Except.ok.inj (ran.symm.trans ran')
  exact (wordsCheck_of_agree (bytesOf_agree _)).trans words

/-- **The producer and the checker accept the `answer` build.** The registered checked LCB run of
`answerInput` succeeds, and for every policy, stage directory, plan of its output and trace the plan
accepts whose image is the committed `answer` LCB image, and for the build's receipt `r` by the
evidence `answerLcbCert` whose file is within the record limits, `issue` gives that file with the
evidence `answerLcbCert`, and `checkReceipt` accepts them. -/
theorem answer_accepted :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        ∀ {r : Receipt}, receiptFor trace answerInput c plan answerLcbCert = some r →
        Evidence.Records.within (Evidence.Records.receiptFile.encode r) = true →
        issue policy cwd answerInput trace = .ok (Evidence.Records.receiptFile.encode r, answerLcbCert) ∧
          checkReceipt policy cwd answerInput trace (Evidence.Records.receiptFile.encode r)
            answerLcbCert = .ok () := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, @fun _ _ _ _ planned accepted linked _ recorded within => ?_⟩
  have derived := linked ▸ answerLcbFile_derived
  refine ⟨issue_eq ran planned accepted derived recorded within, ?_⟩
  rw [checkReceipt_eq ran planned accepted derived recorded]
  simp only [linked, answerFile_words ran, answer_replayCheck, ↓reduceIte, within]

/-- **The receipt of the `answer` build passes the selected checks**, through the checker
(`checkReceipt_sound`): for every trace and receipt `answer_accepted` accepts, the file decodes to
the receipt, the claim and evidence reader the certificate selects are the checked Slice 0 LCB
instance's, and the binding, whose evidence digest is `answerLcbCert`'s, replays the image's
conditional-stack claim over the program the registered frontend reads, under the verifier's
reference registry and the image's evidence reader. -/
theorem answerReceipt_selected :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        ∀ {r : Receipt}, receiptFor trace answerInput c plan answerLcbCert = some r →
        Evidence.Records.within (Evidence.Records.receiptFile.encode r) = true →
        Evidence.Records.receiptFile.readBounded Evidence.Records.within
            (Evidence.Records.receiptFile.encode r) = some r ∧
          ∃ same : r.certificate.profile = receiptProfile plan,
            SelectedValidatedReceiptChecks (slice := slice0) (imageClaims trace.lcbBuild.image) .checked
              (receiptContext trace r.certificate.tools) nativeReference trace.tools noNote answerInput none r
              (same ▸ c.bir) (same ▸ c.output) trace.lcbBuild trace.lcbBuild.image := by
  obtain ⟨c, ran, accepts⟩ := answer_accepted
  refine ⟨c, ran, @fun _ _ _ _ planned accepted linked _ recorded within => ?_⟩
  obtain ⟨c', ran', plan', planned', -, -, -, -, -, r', decoded, recorded', checks⟩ :=
    checkReceipt_sound (accepts planned accepted linked recorded within).2
  cases Except.ok.inj (ran.symm.trans ran')
  cases Except.ok.inj (planned.symm.trans planned')
  cases Option.some.inj (recorded.symm.trans recorded')
  exact ⟨decoded, checks⟩

/-! ## The receipt and its evidence

Each control changes one of the two things the checker consumes besides the trace: the receipt file
or the evidence. -/

/-- The `zero` and `answer` sources have different digests (kernel-evaluated SHA-256). -/
theorem zero_digest_ne :
    Evidence.Digest.shaList .source zeroInput.source.data.toList ≠
      Evidence.Digest.shaList .source answerInput.source.data.toList := by
  unfold zeroInput answerInput; decide +kernel

/-- The source digest a recorded receipt's certificate records is the digest of its input's source. -/
theorem receiptFor_source {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    Evidence.Digest.shaList .source input.source.data.toList = some r.certificate.identity.source := by
  obtain ⟨_, _, _, _, _, _, _, _, _, hr₀, rfl⟩ := receiptFor_spec recorded
  obtain ⟨_, _, certified, _, rfl⟩ := Evidence.Produce.lcbRecord_spec hr₀
  obtain ⟨_, _, _, _, _, _, identity, _, _, rfl⟩ := Evidence.Produce.lcbCertificate_spec certified
  exact identity.1

/-- **Stale receipt.** For the `answer` source's registered run, every plan of its output and every
trace the plan accepts whose linked image is the committed `answer` LCB image and for which the
build's receipt is `r`, the checker with the build's evidence refuses at the receipt the receipt file
of any build of `zeroInput`, by any evidence: it records the `zero` source's digest. -/
theorem staleReceipt_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        ∀ {r : Receipt}, receiptFor trace answerInput c plan answerLcbCert = some r →
        ∀ (zc : Driver.Carriers slice0 lcbProfile) (zplan : Native.Plan) (ztrace : Native.Trace)
          (zcert : Arm64Check.Certificate) {zr : Receipt}, receiptFor ztrace zeroInput zc zplan zcert = some zr →
          checkReceipt policy cwd answerInput trace (Evidence.Records.receiptFile.encode zr)
            answerLcbCert = .error .receipt := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked {r} recorded zc zplan ztrace zcert
    {zr} zrecorded => ?_⟩
  have derived := linked ▸ answerLcbFile_derived
  rw [checkReceipt_eq ran planned accepted derived recorded]
  simp only [linked, answerFile_words ran, answer_replayCheck, ↓reduceIte]
  have stale : Evidence.Records.receiptFile.encode zr ≠ Evidence.Records.receiptFile.encode r :=
    fun same => by
      cases Evidence.Wire.Codec.encode_injective _ same
      exact zero_digest_ne ((receiptFor_source zrecorded).trans (receiptFor_source recorded).symm)
  simp only [stale, ↓reduceIte]

/-- **Corrupted evidence.** For the same builds, the checker with any file and `answerLcbCert` with
its bound changed refuses at the evidence: it is not the certificate the image's bytes determine. -/
theorem corruptedEvidence_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile → ∀ file,
        checkReceipt policy cwd answerInput trace file
          { answerLcbCert with bound := answerLcbCert.bound + 1 } = .error .evidence := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {policy cwd plan trace} planned accepted linked file => ?_⟩
  refine checkReceipt_evidence ran planned accepted ?_ file
  rw [linked, answerLcbFile_derived]
  exact fun same => Nat.succ_ne_self _ (congrArg Arm64Check.Certificate.bound (Option.some.inj same)).symm

/-- **Another digest.** The receipt checks of a build whose linked image is the committed `answer`
LCB image fail under the image's evidence reader, for every run, plan, trace and receipt, when the
binding is image-validated by a digest other than `answerLcbCert`'s: the reader accepts only the
digest of the certificate the image's bytes determine. -/
theorem otherDigest_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} {r : Receipt}
    {d : Evidence.Digest .evidence} (linked : trace.lcbBuild.image = answerLcbFile)
    (binding : r.binding = .imageValidated .conditionalStack d) (other : evidenceOf answerLcbCert ≠ some d) :
    ¬ ChecksOf nativeReference plan trace answerInput c r := fun checks => by
  have replay := checks.replayOf
  unfold ReplayOf at replay
  rw [binding] at replay
  obtain ⟨-, _, -, _, -, cert, derived, -, digest⟩ := replay
  rw [linked, answerLcbFile_derived] at derived
  cases Option.some.inj derived
  exact other digest

/-! ## Single-change controls

Each control changes one thing in the positive receipt: the source, the linked image or the
registry. The receipt checks (`ChecksOf`) then fail by their replay conjunct. The source and image
controls also show that the receipt checks hold if that conjunct does
(`Receipt.checks_iff_replay`), and where the checker `checkReceipt` refuses: at the return words
(`.returnWords`), since it runs the O-IW checks before the replay check. -/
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
theorem claim_of_replay {read : Evidence.Digest .evidence → Prop → Prop} {d : Evidence.Digest .evidence}
    {profile : ImageTheorem.Profile}
    (aarch64 : profile.target = .aarch64Linux) {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    (source : SourceProgram input program) {exe : ByteArray}
    (replay : ImageBindingReplays read nativeReference ConcreteSpec.StageInterface.slice0 input profile exe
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

/-- The claim the checks of a recorded receipt replay, over the program the registered frontend
reads from `input`. -/
theorem claim_of_checks {plan : Native.Plan} {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {cert : Arm64Check.Certificate} {r : Receipt}
    (recorded : receiptFor trace input c plan cert = some r) {program : ConcreteSpec.Surface0.Program}
    (source : SourceProgram input program) (checks : ChecksOf nativeReference plan trace input c r) :
    ImageClaim.conditionalStack.proposition
      (aarch64LinuxPolicy.models (anyViews (receiptProfile plan) rfl)) input.project program
      trace.lcbBuild.image := by
  obtain ⟨d, -, binding⟩ := receiptFor_binding recorded
  have replay := checks.replayOf
  unfold ReplayOf at replay
  rw [binding] at replay
  exact claim_of_replay rfl source replay

/-- **Wrong source: the body does not simulate.** `zeroInput`'s registered run succeeds. The O-IW
check accepts the `answer` LCB image against its output's runtime input (both tables are empty, and
the reach check accepts the image), and the simulation check refuses it against its body, which
returns 0 where every return of the image's body returns 42 (`ReturnCheckControls.answerLcb_returns`).
For every plan of the output and every trace the plan accepts whose linked image is the `answer`
image, the checker refuses every file with the image's evidence at the return words; and for every
receipt `receiptFor` records, every conjunct of the receipt checks other than the replay holds, and
the checks fail, since the image's claim over the `zero` program would make the two programs'
observations one. -/
theorem otherSource_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_answer_lcb = true ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body aarch64Linux_answer_lcb = false ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        (∀ file, checkReceipt policy cwd zeroInput trace file answerLcbCert = .error .returnWords) ∧
        ∀ cert r, receiptFor trace zeroInput c plan cert = some r →
          (ReplayOf nativeReference plan trace zeroInput r → ChecksOf nativeReference plan trace zeroInput c r) ∧
          ¬ ChecksOf nativeReference plan trace zeroInput c r := by
  obtain ⟨c, ran, input, word⟩ := zeroRun
  have table : returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput
      aarch64Linux_answer_lcb = true := by
    simp only [returnCheck, tableCheck_of answerLcb_table rfl input, answerLcb_reached, Bool.and_self]
  have simulated : simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body
      aarch64Linux_answer_lcb = false :=
    simulateCheck_refused answerLcb_returns word (by decide)
  refine ⟨c, ran, table, simulated, fun {policy cwd plan trace} planned accepted linked =>
    ⟨fun file => ?_, fun cert r recorded => ⟨?_, fun checks => ?_⟩⟩⟩
  · refine checkReceipt_returnWords_refused ran planned accepted (linked ▸ answerLcbFile_derived) ?_ file
    rw [linked]
    refine (wordsCheck_of_agree (bytesOf_agree _)).trans ?_
    simp only [wordsCheck, simulated, Bool.and_false]
  · exact (checks_iff_replay nativeReference zeroInput ran planned accepted recorded).mpr
  · have claim := claim_of_checks recorded zero_source checks
    rw [linked] at claim
    exact exclusive answer_observes zero_observes answer_reads answer_not_zero
      (answerLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.answerLcbCert.window ≤ productionProfile.maxImageStackBytes; decide)) claim

/-- **Wrong image: the wrong table.** For the `answer` source's registered run, the O-IW check
refuses the `trap` LCB image against its output's runtime input at the table: the reach check
accepts the image (`ReturnCheckControls.trap_answerInput_refused`), and the image dispatches the
`trap` source's four lines, not the empty table. For every plan of the output and every trace the
plan accepts whose linked image is the `trap` image, the checker refuses every file with the image's
evidence at the return words; and for every receipt `receiptFor` records, every conjunct other than
the replay holds, and the checks fail, since that image's claim is over the `trap` program
(`trapLcb_claim`). -/
theorem trapImage_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_trap_lcb = false ∧
      reachCheck aarch64Linux_trap_lcb = true ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = trapLcbFile →
        (∀ file, checkReceipt policy cwd answerInput trace file trapLcbCert = .error .returnWords) ∧
        ∀ cert r, receiptFor trace answerInput c plan cert = some r →
          (ReplayOf nativeReference plan trace answerInput r →
            ChecksOf nativeReference plan trace answerInput c r) ∧
          ¬ ChecksOf nativeReference plan trace answerInput c r := by
  obtain ⟨c, ran, table, reach⟩ := trap_answerInput_refused
  refine ⟨c, ran, table, reach, fun {policy cwd plan trace} planned accepted linked =>
    ⟨fun file => ?_, fun cert r recorded => ⟨?_, fun checks => ?_⟩⟩⟩
  · refine checkReceipt_returnWords_refused ran planned accepted (linked ▸ trapLcbFile_derived) ?_ file
    rw [linked]
    refine (wordsCheck_of_agree (bytesOf_agree _)).trans ?_
    simp only [wordsCheck, table, Bool.false_and]
  · exact (checks_iff_replay nativeReference answerInput ran planned accepted recorded).mpr
  · have claim := claim_of_checks recorded answer_source checks
    rw [linked] at claim
    exact exclusive trap_observes answer_observes trap_reads trap_not_answer
      (trapLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
        (by change CheckWitnesses.trapLcbCert.window ≤ productionProfile.maxImageStackBytes; decide)) claim

/-! ## Images the replay accepts and the O-IW checks refuse

The replay check accepts each image below for the `answer` source: the final-image checker accepts
the certificate its bytes determine, whose observation reads as the source's, and the reference
launch provisions its window. Only the O-IW checks refuse it, so without them the checker would
accept it. -/

/-- The `answer` LCB image with a branch from `main`'s trap block into the body
(`ReturnCheckControls.reentry`), byte for byte. -/
def reentryFile : ByteArray := bytesOf reentry

/-- **The replay check accepts `reentry` for `answerInput`**: its certificate is the `answer`
image's with one load's row changed, so its observation reads as the source's. -/
theorem reentry_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput reentryFile = true := by
  rw [replayCheck_receiptProfile, reentryFile,
    replayCheck_eq (bytesOf_agree _) rfl reentry_derived answer_read,
    claimChecks_eq reentry_checked (by decide) answer_observation reentry_provisioned]
  exact decide_eq_true answer_reads

/-- **An image the simulation check refuses.** For the `answer` source's registered run, the
simulation check refuses `reentry` (its returns check refuses, `ReturnCheckControls.reentry_refused`).
No execution that enters the body again is exhibited. The table check, which `wordsCheck` runs first,
refuses `reentry` too (not stated here), so the checker's refusal is not the simulation check's alone
(ISS-XXXX). For every plan of the output and every trace the plan accepts whose linked image is
`reentry`, the replay check accepts the image and the checker refuses every file with the image's
evidence at the return words. -/
theorem reentryImage_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body reentry = false ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = reentryFile →
        replayCheck (receiptProfile plan) answerInput trace.lcbBuild.image = true ∧
          ∀ file, checkReceipt policy cwd answerInput trace file reentryCert = .error .returnWords := by
  obtain ⟨c, ran⟩ := answerRun
  have simulated : simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body reentry = false :=
    simulateCheck_of_none reentry_refused.2.2
  refine ⟨c, ran, simulated, fun {policy cwd plan trace} planned accepted linked =>
    ⟨linked ▸ reentry_replayCheck plan, fun file => ?_⟩⟩
  have derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) =
      some reentryCert := by
    rw [linked]; exact (certificateOf_of_agree (bytesOf_agree _)).trans reentry_derived
  refine checkReceipt_returnWords_refused ran planned accepted derived ?_ file
  rw [linked, reentryFile]
  refine (wordsCheck_of_agree (bytesOf_agree _)).trans ?_
  simp only [wordsCheck, simulated, Bool.and_false]

/-- The word `unnamed` replaces: the name offset of the `answer` image's `concrete_body` symbol
(`.symtab` at `0x380`, 24-byte entries, `concrete_body` entry 21 at `0x578`). -/
theorem unnamed_field : Elf64.readLEFrom aarch64Linux_answer_lcb.get 0x578 4 = 0x1fe := by
  decide +kernel

/-- The `answer` LCB image with its `concrete_body` symbol renamed `oncrete_body` (its name offset
moved one byte), so no symbol is named `concrete_body`. The symbol table is outside every load, so
the code, the data and the certificate are the `answer` image's. -/
def unnamed : Elf64.LEBytes := ElfControls.patch aarch64Linux_answer_lcb 0x578 4 0x1ff

/-- The `unnamed` image, byte for byte. -/
def unnamedFile : ByteArray := bytesOf unnamed

theorem unnamed_derived : Arm64Check.certificateOf unnamed = some answerLcbCert := by decide +kernel
theorem unnamed_checked : Arm64Check.check unnamed answerLcbCert = true := by decide +kernel
theorem unnamed_provisioned :
    LaunchWitness.provisioned Elf64.aarch64Linux unnamed answerLcbCert referenceLaunch = true := by
  decide +kernel

/-- `unnamed` has no call site: `main`'s first call targets no symbol named `concrete_body`. -/
theorem unnamed_noSite : callSiteWith unnamed.length unnamed.get = none := by decide +kernel

/-- **The replay check accepts `unnamed` for `answerInput`.** -/
theorem unnamed_replayCheck (plan : Native.Plan) :
    replayCheck (receiptProfile plan) answerInput unnamedFile = true := by
  rw [replayCheck_receiptProfile, unnamedFile,
    replayCheck_eq (bytesOf_agree _) rfl unnamed_derived answer_read,
    claimChecks_eq unnamed_checked (by decide) answer_observation unnamed_provisioned]
  exact decide_eq_true answer_reads

/-- **No call site.** For the `answer` source's registered run, the O-IW check refuses `unnamed` at
the table, which needs a call site (`ReturnCheck.tableCheck_sound`); for every plan of the output
and every trace the plan accepts whose linked image is `unnamed`, the replay check accepts the image
and the checker refuses every file with the image's evidence at the return words. -/
theorem unnamedImage_refused :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput unnamed = false ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = unnamedFile →
        replayCheck (receiptProfile plan) answerInput trace.lcbBuild.image = true ∧
          ∀ file, checkReceipt policy cwd answerInput trace file answerLcbCert = .error .returnWords := by
  obtain ⟨c, ran⟩ := answerRun
  have table : returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput unnamed = false :=
    Bool.eq_false_iff.mpr fun accepted => by
      simp only [returnCheck, Bool.and_eq_true] at accepted
      obtain ⟨body, ret, site⟩ := (tableCheck_sound accepted.1).1
      rw [unnamed_noSite] at site
      cases site
  refine ⟨c, ran, table, fun {policy cwd plan trace} planned accepted linked =>
    ⟨linked ▸ unnamed_replayCheck plan, fun file => ?_⟩⟩
  have derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) =
      some answerLcbCert := by
    rw [linked]; exact (certificateOf_of_agree (bytesOf_agree _)).trans unnamed_derived
  refine checkReceipt_returnWords_refused ran planned accepted derived ?_ file
  rw [linked, unnamedFile]
  refine (wordsCheck_of_agree (bytesOf_agree _)).trans ?_
  simp only [wordsCheck, table, Bool.false_and]

/-- The planted-`svc` image (`CheckWitnesses.svcImage`, the `trap` LLVM image with `svc #0` planted on its executed path),
byte for byte. -/
def svcFile : ByteArray := bytesOf CheckWitnesses.svcImage

/-- **An image without a demand.** A receipt `receiptFor` records for a build of the `answer` source
whose linked image is the planted-`svc` image fails the receipt checks, for every run, plan, trace and
evidence: the image's bytes determine no stack demand (`CheckWitnesses.svc_no_demand`), and the claim
needs one. -/
theorem undemanded_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace answerInput c plan cert = some r)
    (linked : trace.lcbBuild.image = svcFile) :
    ¬ ChecksOf nativeReference plan trace answerInput c r := by
  intro checks
  have claim := claim_of_checks recorded answer_source checks
  rw [linked] at claim
  obtain ⟨-, stack, demand, -⟩ := claim
  have none : Arm64Check.stackDemand svcFile = none :=
    (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans CheckWitnesses.svc_no_demand
  rw [show (aarch64LinuxReference (receiptProfile plan).target rfl).stackDemand svcFile =
    Arm64Check.stackDemand svcFile from rfl, none] at demand
  cases demand

/-- **Unregistered target.** A receipt `receiptFor` records, checked with only the registry changed
to one with no reference for aarch64-linux, fails the receipt checks, for every run, plan, trace and
evidence. -/
theorem unregistered_refused {plan : Native.Plan} {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    ¬ ChecksOf (fun _ => none) plan trace input c r := fun checks => by
  obtain ⟨d, -, binding⟩ := receiptFor_binding recorded
  have replay := checks.replayOf
  unfold ReplayOf at replay
  rw [binding] at replay
  obtain ⟨-, -, -, ⟨_, found, -⟩, -⟩ := replay
  cases found

/-- **The handoff does not bound the image (milestone 3's first statement, as the plan writes it, is
vacuous).** For the `answer` source's registered run, every plan of its output and every trace the
plan accepts, the statement that every build whose handoff consumes the output links an image with a
call site is false: the accepted trace's handoff (`Native.lcb_handoffs`) relinked to the image with no
bytes is still a handoff (`Arm64Claim.handoffs_relink`), and that image has no call site
(`Arm64Claim.siteObligation_vacuous`). The census's real accepted traces of the `answer` build are such
traces. -/
theorem answer_siteObligation_refuted :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan policy cwd c.output = .ok plan → Native.check plan trace = .ok () →
        ¬ ∀ tools resolve build, Premises.RegistryLCBHandoffs (receiptProfile plan) tools resolve c.output build →
          ∃ body ret, callSite build.image = some (body, ret) := by
  obtain ⟨c, ran⟩ := answerRun
  exact ⟨c, ran, fun planned accepted sites =>
    siteObligation_vacuous sites _ _ _ (Native.lcb_handoffs (profile := productionProfile) planned accepted)⟩

end ConcreteChecks.NativeImage.ImageReceipt
