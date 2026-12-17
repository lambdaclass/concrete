import ConcreteChecks.NativeImage.ReturnCheckControls
import ConcreteChecks.NativeImage.CertificateFileControls
import Concrete.NativeImage.Receipt

/-!
# Controls of the image-validated receipt's producer (R-0754)

`NativeImage.Receipt.issue` gives the image-validated receipt of a traced LCB build
(`issue_sound`, `issue_image`). No trace is in the kernel: the statements below are for every trace
whose image is the named one, every environment, policy, stage directory, certificate file and every
selection of the named source and route at the aarch64-linux production profile (`Builds`). The
census (`scripts/checks/compiler/native_image_census.lean`, `receiptControls`) runs the producer on
the native runner's real builds.

**Accepted** (`Accepted`): the registered run succeeds, the checks of the image against it pass
(`imageChecks`, kernel-evaluated), and when the traced build, the driver-attested record, the digest of
the certificate file and the record limits are accepted, `issue` gives the image-validated receipt for
the certificate file `CertificateFile.issue` writes:

- `answer_accepted`: `tests/slice0/answer.con` on the checked route, with the committed `answer` LCB
  image;
- `trap_accepted`: `tests/slice0/trap.con` on the unchecked route, with the committed `trap` LCB
  image.

**Refused at the O-IW checks** (`Refused`): the registered run succeeds, `imageChecks` refuses the
image at `.returnWords`, and `issue` gives no file, whatever the certificate file:

- `otherSource_refused`: the `answer` image for `tests/slice0/zero.con`, which returns 0. Of the two
  O-IW checks, the table check accepts it (both tables are empty) and the simulation check refuses it.
  The replay check refuses it too (`otherSource_replayCheck`), and a build that links it has no
  certificate, so `concrete build` writes the notes `lcb.cert-refused` and `lcb.image-receipt-refused`
  in place of the certificate and the image-validated receipt, and still publishes the image: that is no
  refusal of the build;
- `wrongTable_refused`: the `trap` image for a source with the same first trap and one addition
  (`sumInput`), on the unchecked route. The replay check and the simulation check accept it; only the
  table check refuses it;
- `unconfinedImages_refused`, `unfreshImage_refused`: images that the replay check and the table check
  accept for `answer`; only the simulation check refuses them, the first three through
  its confinement check and the last through its freshness check (`ReturnCheckControls`);
- `unreturnedImage_refused`: an image whose body never returns to `main`. The replay check accepts it and
  the simulation check refuses it; the table check refuses it too (not stated here);
- `trapImage_refused`: the `trap` image for `answer`. The table check refuses it; the simulation
  check refuses it too (`ReturnCheckControls.trap_answerBody_refused`);
- `reentryImage_refused`, `unnamedImage_refused`: images whose replay check accepts the `answer`
  source, so without the O-IW checks they would be accepted. `reentry` is refused by the simulation
  check, and the table check refuses it too (not stated here); `unnamed` has no call site, which the
  table check and the simulation check both need.

**The binding's replay** (`Certificate.ImageBindingReplays`) fails, under every evidence reader, for
the `answer` image over `zero`, the `trap` image over `answer`, an image without a stack demand
(`undemanded_refused`) and a registry without an aarch64-linux reference (`unregistered_refused`).

**Refused at the certificate**, for every traced build of the named image:
- `widerCertificate_refused`: the `answer` build's certificate file with the bound 42 in place of 41, or
  the window 80 in place of 64. `CertificateFile.verify` accepts both; `issue` refuses them because
  they are not the certificate the image's bytes determine (`.undetermined`);
- `otherRoute_refused`: the build's certificate file naming another compilation route, at its `route`
  line;
- `plantedSvc_refused`: the `answer` LCB image with `svc #0` on its executed path. It determines no
  certificate, so `CertificateFile.issue` writes none for any claim and `issue` gives no file for any
  text;
- `alteredRuntime_refused`: the `answer` LCB image with `_exit`'s `udf #0` or `movz x8, #94` changed. It
  determines the original's certificate, and `check` refuses it at the entry object's words.

**Files.** `otherCertificate_refused`: no certificate that names another image's digest gives a
receipt of a build of the `answer` image. `staleReceipt_ne`: a receipt issued for `zero` is not the
bytes issued for `answer` (their source digests differ, kernel-evaluated SHA-256), and `concrete
verify` compares a published receipt with the bytes `issue` gives
(`Native.Reproduce.checkImageRecords`).

**Evidence.** `kernelLabel_refused`: a receipt that labels the image's check kernel-checked is refused:
compiled code makes it when it writes the receipt. The kernel's own check of a published image is
`Native.Verify.lcbImage`, which `concrete verify` reports and no receipt records; its controls run on
real builds (the census, `kernelControls`).

**One project.** `single_file_absent`: no selection names a manifest it does not hold.
`otherProject_refused`: for a build in single-file mode, the build's own certificate with a present
manifest's digest in its `project` line is refused at that line.

`answer_siteObligation_refuted`: for every trace the `answer` output's plan accepts, the statement
that every build whose handoff consumes that output links an image with a call site is false. O-IW at
the image must be bounded by the image's own bytes, not by the handoff.
-/

namespace ConcreteChecks.NativeImage.ImageReceipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Receipt
open Concrete.NativeImage.ImageReplay
  (replayCheck replayCheck_eq replayCheck_sound claimChecks_eq referenceLaunch)
open Concrete.NativeImage.Arm64Process (Reads)
open ConcreteChecks.NativeImage.ImageClaims
open ConcreteChecks.NativeImage.Fixtures (aarch64Linux_answer_lcb aarch64Linux_trap_lcb)
open ConcreteChecks.NativeImage.CheckWitnesses (answerObs trapObs answerLcbCert trapLcbCert)
open ConcreteChecks.NativeImage.CertificateFileControls (answer_frontend trap_frontend
  answer_observation trap_observation answerLcbBinding answerLcb_imageDigest)
open ConcreteChecks.NativeImage.ReturnCheckControls (answerLcb_provisioned trapLcb_provisioned
  answerRun_input answer_wordsCheck trap_wordsCheck answerLcb_table
  answerLcb_returns trapLcb_table trapLcb_returns trap_answerInput_refused reentry reentry_derived reentry_checked
  reentry_provisioned reentry_refused)
open Concrete.NativeImage.ReturnCheck (wordsCheck wordsCheck_of_agree simulateCheck
  tableCheckWith tableCheck_of tableCheck_sound simulateCheck_of simulateCheck_refused simulateCheck_of_none
  bodyWord)
open Concrete.Backend.Runtime (qbeDiagnostics)
open ConcreteSpec.StageInterface

/-- The certificate a file's bytes determine, and the checker's verdict on it, are those of the bytes. -/
theorem certificateOf_bytesOf (bytes : Elf64.LEBytes) :
    Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray (bytesOf bytes)) = Arm64Check.certificateOf bytes :=
  ImageReplay.certificateOf_of_agree (bytesOf_agree bytes)
theorem check_bytesOf (bytes : Elf64.LEBytes) (cert : Arm64Check.Certificate) :
    Arm64Check.check (Elf64.LEBytes.ofByteArray (bytesOf bytes)) cert = Arm64Check.check bytes cert := by
  obtain ⟨length, get⟩ := ImageReplay.ofByteArray_of_agree (bytesOf_agree bytes)
  unfold Arm64Check.check
  rw [length, get]

/-! ## The producer on a named source, route and image -/

/-- A selection of `input` on `route` at the aarch64-linux production profile. -/
structure Builds (s : Driver.Selection) (route : Interfaces.Route) (input : Stages.Input) : Prop where
  route : s.route = route
  input : s.input = input
  target : s.target = .aarch64Linux
  work : s.ssaWork = Driver.productionSSAWork
  stack : s.imageStack = Driver.productionImageStackBytes

/-- The checks `issue` makes of an image on a traced build of such a selection are the checks against
the registered run of its source. -/
theorem imageChecks_builds {s : Driver.Selection} {route : Interfaces.Route} {input : Stages.Input}
    (builds : Builds s route input) {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) route input.stageSource = .ok c)
    {policy : NativePolicy.Policy} {cwd : System.FilePath} {trace : Native.Trace}
    {c' : Driver.Carriers slice0 (Receipt.lcbProfile s)} {plan : Native.Plan}
    (ht : traced policy cwd s trace = .ok (c', plan)) (image : ByteArray) :
    imageChecks (Native.Receipt.profile s plan) s.input
        (c'.output : Interfaces.LCBInput (Receipt.lcbProfile s)) image =
      imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile) image := by
  -- The statement at any target and limits, of which the selection's are the named ones.
  have at_profile : ∀ {t : Backend.LCB.Target} {w stack : Nat} (_ : t = .aarch64Linux)
      (_ : w = Driver.productionSSAWork) (_ : stack = Driver.productionImageStackBytes)
      {c' : Driver.Carriers slice0 (Driver.productionProfile .lcb t w stack)},
      Driver.carriers (Driver.production (Driver.productionProfile .lcb t w stack)) route input.stageSource = .ok c' →
      imageChecks ⟨t, Driver.productionBIRSlots, stack, w, plan.pins⟩ input
          (c'.output : Interfaces.LCBInput (Driver.productionProfile .lcb t w stack)) image =
        imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile) image := by
    rintro _ _ _ rfl rfl rfl c' same
    cases Except.ok.inj (ran.symm.trans same)
    rfl
  have same := (traced_ok ht).1
  rw [builds.route, builds.input] at same
  rw [builds.input]
  exact at_profile builds.target builds.work builds.stack same

/-- The producer accepts the builds of `input` on `route` that link `image` (header). -/
def Accepted (route : Interfaces.Route) (input : Stages.Input) (image : ByteArray) : Prop :=
  ∃ c, Driver.carriers (Driver.production lcbProfile) route input.stageSource = .ok c ∧
    imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile) image = .ok () ∧
    ∀ {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
      {s : Driver.Selection} {trace : Native.Trace} {text : List UInt8}, Builds s route input →
      trace.lcbBuild.image = image → ∀ {c plan r d}, traced policy cwd s trace = .ok (c, plan) →
      CertificateFile.issue (Elf64.LEBytes.ofByteArray image) (claimOf s plan trace) = .ok text →
      Native.Receipt.lcbReceipt env s plan trace = .ok r → Evidence.Digest.shaList .evidence text = some d →
      Evidence.Records.within (Evidence.Records.receiptFile.encode (validated d r)) = true →
      issue env policy cwd s trace text = .ok (Evidence.Records.receiptFile.encode (validated d r))

theorem accepted_of {route : Interfaces.Route} {input : Stages.Input} {image : ByteArray}
    {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) route input.stageSource = .ok c)
    (checked : imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile) image = .ok ()) :
    Accepted route input image := by
  refine ⟨c, ran, checked, fun {env policy cwd s trace text} builds linked {c' plan r d} ht written
    recorded digest within => ?_⟩
  have checks := (imageChecks_builds builds ran ht image).trans checked
  subst linked
  obtain ⟨cert, derived, verified⟩ := CertificateFile.verify_issue written
  delta issue
  simp only [ht, verified, derived, ne_eq, not_true_eq_false, checks, recorded, digest, within, ↓reduceIte]

/-- The O-IW checks refuse `image` against the registered run of `input` on `route`, and the producer
gives no receipt of a build that links it (header). -/
def Refused (route : Interfaces.Route) (input : Stages.Input) (image : ByteArray) : Prop :=
  ∃ c, Driver.carriers (Driver.production lcbProfile) route input.stageSource = .ok c ∧
    imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile) image = .error .returnWords ∧
    ∀ {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
      {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}, Builds s route input →
      trace.lcbBuild.image = image → issue env policy cwd s trace text ≠ .ok file

theorem refused_of {route : Interfaces.Route} {input : Stages.Input} {bytes : Elf64.LEBytes}
    {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) route input.stageSource = .ok c)
    (words : wordsCheck (c.output : Interfaces.LCBInput lcbProfile) bytes = false) :
    Refused route input (bytesOf bytes) := by
  have checks : imageChecks productionProfile input (c.output : Interfaces.LCBInput lcbProfile)
      (bytesOf bytes) = .error .returnWords := by
    delta imageChecks
    simp only [(wordsCheck_of_agree (bytesOf_agree _)).trans words, ↓reduceIte]
  refine ⟨c, ran, checks, fun builds linked issued => ?_⟩
  obtain ⟨c', plan, ht, -, checked, -⟩ := issue_ok issued
  rw [linked, imageChecks_builds builds ran ht, checks] at checked
  cases checked

/-! ## The runs -/

/-- The registered checked LCB run of `answerInput` at the production profile, as the kernel
evaluates it. -/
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
`Receipt.runtimeInput_of_lines`), and its LCB body returns 0 (`ReturnCheck.bodyWord`). -/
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

/-! ## Accepted builds -/

/-- **The replay check accepts the committed `answer` LCB image for `answerInput`.** -/
theorem answer_replayCheck : replayCheck productionProfile answerInput answerLcbFile = true := by
  rw [answerLcbFile_eq,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.answerLcb_derived answer_frontend,
    claimChecks_eq CheckWitnesses.answerLcb_checked (by decide) answer_observation
      answerLcb_provisioned]
  exact decide_eq_true answer_reads

/-- **The replay check accepts the committed `trap` LCB image for `trapInput`.** -/
theorem trap_replayCheck : replayCheck productionProfile trapInput trapLcbFile = true := by
  rw [trapLcbFile_eq,
    replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.trapLcb_derived trap_frontend,
    claimChecks_eq CheckWitnesses.trapLcb_checked (by decide) trap_observation
      trapLcb_provisioned]
  exact decide_eq_true trap_reads

/-- **The producer accepts the checked-route `answer` build.** -/
theorem answer_accepted : Accepted .checked answerInput answerLcbFile := by
  obtain ⟨c, ran, words⟩ := answer_wordsCheck
  exact accepted_of ran (imageChecks_ok.mpr
    ⟨(wordsCheck_of_agree (bytesOf_agree _)).trans words, answer_replayCheck⟩)

/-- **The producer accepts the unchecked-route `trap` build**: the unchecked-trap witness goes through
the same producer, with its O-IW checks against the unchecked run's output. -/
theorem trap_accepted : Accepted .unchecked trapInput trapLcbFile := by
  obtain ⟨c, ran, words⟩ := trap_wordsCheck
  exact accepted_of ran (imageChecks_ok.mpr
    ⟨(wordsCheck_of_agree (bytesOf_agree _)).trans words, trap_replayCheck⟩)

/-! ## Files -/

/-- The `zero` and `answer` sources have different digests (kernel-evaluated SHA-256). -/
theorem zero_digest_ne :
    Evidence.Digest.shaList .source zeroInput.source.data.toList ≠
      Evidence.Digest.shaList .source answerInput.source.data.toList := by
  unfold zeroInput answerInput; decide +kernel

/-- The source digest an issued receipt records is its selection's source's. -/
theorem issued_source {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ r, file = Evidence.Records.receiptFile.encode r ∧
      Evidence.Digest.shaList .source s.input.source.data.toList = some r.certificate.identity.source := by
  obtain ⟨_, _, -, -, -, r₀, d, recorded, -, rfl, -⟩ := issue_ok issued
  obtain ⟨_, _, -, -, published⟩ := Native.Receipt.lcbReceipt_spec recorded
  obtain ⟨_, _, _, _, -, -, -, produced⟩ := Evidence.Produce.lcbPublish_spec published
  obtain ⟨-, -, -, -, -, hr₀, -⟩ := Evidence.Produce.lcbOn_spec produced
  obtain ⟨_, _, certified, _, rfl⟩ := Evidence.Produce.lcbRecord_spec hr₀
  obtain ⟨_, _, _, _, _, identity, _, _, rfl⟩ := Evidence.Produce.lcbCertificate_spec certified
  exact ⟨_, rfl, identity.1⟩

/-- **Stale receipt.** A receipt issued for a selection of `zeroInput` is never the bytes issued for a
selection of `answerInput`, whatever the two builds. -/
theorem staleReceipt_ne {env env' : Evidence.Replay.Environment} {policy policy' : NativePolicy.Policy}
    {cwd cwd' : System.FilePath} {s s' : Driver.Selection} {trace trace' : Native.Trace}
    {text text' file file' : List UInt8} (source : s.input = answerInput) (source' : s'.input = zeroInput)
    (issued : issue env policy cwd s trace text = .ok file)
    (issued' : issue env' policy' cwd' s' trace' text' = .ok file') : file' ≠ file := by
  obtain ⟨r, rfl, digest⟩ := issued_source issued
  obtain ⟨r', rfl, digest'⟩ := issued_source issued'
  intro same
  cases Evidence.Wire.Codec.encode_injective _ same
  exact zero_digest_ne (source ▸ source' ▸ digest'.trans digest.symm)

/-- **A certificate of another image.** For every build whose image is the committed `answer` LCB
image, no certificate file whose binding names another image digest gives a receipt. -/
theorem otherCertificate_refused {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} {trace : Native.Trace} {file : List UInt8}
    {b : CertificateFile.Binding} {cert : Arm64Check.Certificate} (nodup : (cert.code.map Prod.fst).Nodup)
    (other : b.image ≠ answerLcbBinding.image) (linked : trace.lcbBuild.image = answerLcbFile) :
    issue env policy cwd s trace (CertificateFile.write ⟨b, cert⟩) ≠ .ok file := fun issued => by
  obtain ⟨_, _, -, ⟨_, -, verified⟩, -⟩ := issue_ok issued
  rw [linked, answerLcbFile_eq] at verified
  unfold CertificateFile.verify CertificateFile.verifyWith at verified
  dsimp only at verified
  split at verified
  · cases verified
  next b' bound =>
  split at verified
  · cases verified
  next read =>
  have same := CertificateFile.parse_write ⟨b, cert⟩ nodup
  unfold CertificateFile.read at read
  rw [same] at read
  dsimp only at read
  split at read
  · cases read
  next matched =>
  cases CertificateFile.mismatch_none matched
  unfold CertificateFile.bindingOf at bound
  split at bound
  · next image _ _ =>
    have digest : CertificateFile.imageDigest (Elf64.LEBytes.ofByteArray (bytesOf aarch64Linux_answer_lcb)) =
        CertificateFile.imageDigest aarch64Linux_answer_lcb := by
      unfold CertificateFile.imageDigest
      rw [CertificateFile.bytesOf_ofByteArray]
    rw [digest, answerLcb_imageDigest] at image
    split at bound <;> try cases bound
    split at bound <;> cases bound
    exact other (Option.some.inj image).symm
  · cases bound

/-- **A certificate of another binding.** For every traced build, a certificate written under a binding
that differs from the build's own is refused at the first field that differs. -/
theorem otherBinding_refused {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} {trace : Native.Trace} {c plan}
    (ht : traced policy cwd s trace = .ok (c, plan)) {b other : CertificateFile.Binding}
    {cert : Arm64Check.Certificate} {f : CertificateFile.BindingField}
    (bound : CertificateFile.bindingOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) = .ok b)
    (nodup : (cert.code.map Prod.fst).Nodup) (differs : CertificateFile.mismatch b other = some f) :
    issue env policy cwd s trace (CertificateFile.write ⟨other, cert⟩) = .error (.certificate (.binding f)) := by
  delta issue
  simp only [ht, CertificateFileControls.field_refused bound nodup differs]

/-- **Route substitution.** For every traced build, the certificate that differs from the build's own
only in naming another compilation route is refused at the route. -/
theorem otherRoute_refused {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} {trace : Native.Trace} {c plan}
    (ht : traced policy cwd s trace = .ok (c, plan)) {b : CertificateFile.Binding} {cert : Arm64Check.Certificate}
    (bound : CertificateFile.bindingOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) = .ok b)
    (nodup : (cert.code.map Prod.fst).Nodup) {route : Interfaces.Route} (other : s.route ≠ route) :
    issue env policy cwd s trace (CertificateFile.write ⟨{ b with route }, cert⟩) =
      .error (.certificate (.binding .route)) := by
  refine otherBinding_refused ht bound nodup ?_
  have own : b.route = s.route := (CertificateFile.bindingOf_ok bound).1
  simp [CertificateFile.mismatch, own, other]

/-- **A wider certificate.** For every traced build of `answerInput` linking the committed `answer` LCB
image, the build's certificate file with the bound 42 (its own is 41), or with the window 80 (its own
is 64), is one `CertificateFile.verify` accepts, and the producer refuses it: it is not the certificate
the image's bytes determine. -/
theorem widerCertificate_refused {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} (source : s.input = answerInput) {trace : Native.Trace} {c plan}
    (ht : traced policy cwd s trace = .ok (c, plan)) (linked : trace.lcbBuild.image = answerLcbFile)
    {b : CertificateFile.Binding}
    (bound : CertificateFile.bindingOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) = .ok b)
    {cert : Arm64Check.Certificate}
    (wider : cert = { answerLcbCert with bound := 42 } ∨ cert = { answerLcbCert with window := 80 }) :
    CertificateFile.verify (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) none
        (CertificateFile.write ⟨b, cert⟩) = .ok cert ∧
      issue env policy cwd s trace (CertificateFile.write ⟨b, cert⟩) = .error .undetermined := by
  have facts : Arm64Check.check aarch64Linux_answer_lcb cert = true ∧ cert ≠ answerLcbCert ∧
      cert.observation = answerObs ∧ ∀ backend, CertificateFile.endingAgrees backend cert.ending = true := by
    rcases wider with rfl | rfl
    · exact ⟨CheckWitnesses.wider_checked.1, fun same => absurd (congrArg (·.bound) same) (by decide), rfl, fun _ => rfl⟩
    · exact ⟨CheckWitnesses.wider_checked.2, fun same => absurd (congrArg (·.window) same) (by decide), rfl, fun _ => rfl⟩
  obtain ⟨checked, ne, observation, agrees⟩ := facts
  have checked' := (check_bytesOf _ cert).trans checked
  have derived := (certificateOf_bytesOf aarch64Linux_answer_lcb).trans CheckWitnesses.answerLcb_derived
  rw [← answerLcbFile_eq, ← linked] at checked' derived
  have input : frontend (claimOf s plan trace).input = some answerProgram :=
    (congrArg frontend source).trans answer_frontend
  have reads : ImageReplay.sourceReads (claimOf s plan trace).input answerProgram cert = true :=
    (congrArg (ImageReplay.sourceReads · answerProgram cert) source).trans
      (CertificateFileControls.answer_sourceReads observation)
  have verified : CertificateFile.verify (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) none
      (CertificateFile.write ⟨b, cert⟩) = .ok cert := by
    rw [CertificateFile.verify_write bound checked',
      CertificateFile.certificateChecks_eq (agrees b.backend) checked' input, reads]
    rfl
  refine ⟨verified, ?_⟩
  delta issue
  simp only [ht, verified, derived, ne_eq, Option.some.injEq, ne.symm, not_false_eq_true, ↓reduceIte]

/-- **A planted system call.** The `answer` LCB image with `svc #0` in place of a `b #4` on its executed
path determines no certificate, while with `nop` there it does (`CheckWitnesses.lcbNop_derived`): the
writer gives none for any claim, and the producer gives no receipt of a build that links it. -/
theorem plantedSvc_refused :
    (∀ claim, CertificateFile.issue CheckWitnesses.lcbSvcImage claim = .error .uncertified) ∧
    ∀ {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
      {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8},
      trace.lcbBuild.image = bytesOf CheckWitnesses.lcbSvcImage → issue env policy cwd s trace text ≠ .ok file := by
  refine ⟨fun claim => by simp [CertificateFile.issue, CheckWitnesses.lcbSvc_underived], fun linked issued => ?_⟩
  obtain ⟨_, _, -, ⟨_, derived, -⟩, -⟩ := issue_ok issued
  rw [linked, certificateOf_bytesOf, CheckWitnesses.lcbSvc_underived] at derived
  cases derived

/-- What the producer says of an image whose certificate `check` refuses: `CertificateFile.issue` writes
none, at `check`, for any claim it binds, and no build that links it has a receipt. -/
def Unchecked (bytes : Elf64.LEBytes) : Prop :=
  (∀ {claim b}, CertificateFile.bindingOf bytes claim = .ok b → CertificateFile.issue bytes claim = .error .check) ∧
  ∀ {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8},
    trace.lcbBuild.image = bytesOf bytes → issue env policy cwd s trace text ≠ .ok file

theorem unchecked_of {bytes : Elf64.LEBytes} (derived : Arm64Check.certificateOf bytes = some answerLcbCert)
    (refused : Arm64Check.check bytes answerLcbCert = false) : Unchecked bytes := by
  refine ⟨fun bound => ?_, fun linked issued => ?_⟩
  · rw [CertificateFile.issue_eq derived bound, CertificateFileControls.certificateChecks_unchecked rfl refused]
    rfl
  · obtain ⟨_, _, -, ⟨cert, derived', verified⟩, -⟩ := issue_ok issued
    obtain ⟨_, -, checks, -⟩ := CertificateFile.verifyWith_sound verified
    obtain ⟨-, checked, -⟩ := CertificateFile.certificateChecks_sound checks
    rw [linked, certificateOf_bytesOf, derived] at derived'
    cases derived'
    rw [linked, check_bytesOf, refused] at checked
    cases checked

/-- **Altered runtime bytes.** The `answer` LCB image with `_exit`'s `udf #0` or its `movz x8, #94`
changed, off the executed path. -/
theorem alteredRuntime_refused : Unchecked CheckWitnesses.lcbUdfAltered ∧ Unchecked CheckWitnesses.lcbExitAltered :=
  ⟨unchecked_of CheckWitnesses.lcb_runtime_altered_derived.1 CheckWitnesses.lcb_runtime_altered_refused.1,
    unchecked_of CheckWitnesses.lcb_runtime_altered_derived.2 CheckWitnesses.lcb_runtime_altered_refused.2⟩

/-- **One project.** No selection holds no manifest and names one: its manifest's identity is that of
the bytes it holds (`Driver.Selection.identity`). -/
theorem single_file_absent {s : Driver.Selection} (single : s.manifestBytes = none) : s.manifest = .absent := by
  have same := s.identity
  rw [single] at same
  exact (Option.some.inj same).symm

/-- **A certificate of another project** (the mismatch of the round 1 review: a certificate naming a
manifest for a build without one): for every traced single-file build, the certificate that differs
from the build's own only in naming the project of `otherManifest`, a manifest the resolver admits
(`CertificateFileControls.otherProject_admitted`), is refused at the project. -/
theorem otherProject_refused {env : Evidence.Replay.Environment} {policy : NativePolicy.Policy}
    {cwd : System.FilePath} {s : Driver.Selection} (single : s.manifestBytes = none) {trace : Native.Trace} {c plan}
    (ht : traced policy cwd s trace = .ok (c, plan)) {b : CertificateFile.Binding} {cert : Arm64Check.Certificate}
    (bound : CertificateFile.bindingOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) = .ok b)
    (nodup : (cert.code.map Prod.fst).Nodup) :
    issue env policy cwd s trace
        (CertificateFile.write ⟨{ b with project := CertificateFileControls.otherProject }, cert⟩) =
      .error (.certificate (.binding .project)) := by
  refine otherBinding_refused ht bound nodup ?_
  have project : b.project = .absent :=
    (CertificateFile.bindingOf_project bound).1.trans (single_file_absent single)
  simp [CertificateFile.mismatch, project, CertificateFileControls.otherProject_admitted.2.symm]

/-- **The final-image node says what checked it.** The image-validated layer with its final image
labelled kernel-checked, and the facts of that graph, fails the graph checks, which the layer itself
passes (`Receipt.validated_graph`): the binding's evidence is compiler-checked. -/
theorem kernelLabel_refused (d : Evidence.Digest .evidence) {r : Receipt}
    (empty : r.certificate.evidenceGraph = []) (path : r.certificate.loweringPath = lcbPath .aarch64Linux) :
    let graph := Evidence.Produce.graphOf 0 (ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack)
      (.kernelChecked d)
    ReceiptGraphChecks (validated d r) ∧
      ¬ ReceiptGraphChecks { validated d r with evidenceGraph := graph, facts := factsFromEvidence graph } := by
  intro graph
  refine ⟨validated_graph d empty path, fun checks => ?_⟩
  obtain ⟨-, -, -, -, -, -, -, node, member, final, evidence⟩ := checks
  change node ∈ graph at member
  change node.evidence = .compilerChecked d at evidence
  rcases List.mem_append.mp member with premise | last
  · obtain ⟨⟨_, _⟩, -, rfl⟩ := List.mem_map.mp premise
    cases evidence
  · rw [List.mem_singleton] at last
    subst last
    cases evidence

/-! ## The binding's replay -/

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

/-- The `answer` image's claim is not over the `zero` program. -/
theorem otherSource_replay_refused (read : Evidence.Digest .evidence → Prop → Prop)
    (d : Evidence.Digest .evidence) :
    ¬ ImageBindingReplays read nativeReference slice0 zeroInput productionProfile answerLcbFile
      (.imageValidated .conditionalStack d) := fun replay =>
  exclusive answer_observes zero_observes answer_reads answer_not_zero
    (answerLcb_claim (anyViews productionProfile rfl) (by decide)) (claim_of_replay rfl zero_source replay)

/-- So the replay check refuses the `answer` image for `zeroInput`. -/
theorem otherSource_replayCheck : replayCheck productionProfile zeroInput answerLcbFile = false :=
  Bool.eq_false_iff.mpr fun accepted =>
    otherSource_replay_refused (fun _ p => p) ⟨⟨(List.replicate 32 0).toArray⟩, rfl⟩
      (replayCheck_sound accepted fun _ holds => holds)

/-- The `trap` image's claim is not over the `answer` program. -/
theorem trapImage_replay_refused (read : Evidence.Digest .evidence → Prop → Prop)
    (d : Evidence.Digest .evidence) :
    ¬ ImageBindingReplays read nativeReference slice0 answerInput productionProfile trapLcbFile
      (.imageValidated .conditionalStack d) := fun replay =>
  exclusive trap_observes answer_observes trap_reads trap_not_answer
    (trapLcb_claim (anyViews productionProfile rfl) (by decide)) (claim_of_replay rfl answer_source replay)

/-- The planted-`svc` LCB image (`CheckWitnesses.lcbSvcImage`), byte for byte. -/
def svcFile : ByteArray := bytesOf CheckWitnesses.lcbSvcImage

/-- **An image without a demand.** The planted-`svc` image's bytes determine no stack demand
(`CheckWitnesses.lcbSvc_no_demand`), and the claim needs one. -/
theorem undemanded_refused (read : Evidence.Digest .evidence → Prop → Prop) (d : Evidence.Digest .evidence) :
    ¬ ImageBindingReplays read nativeReference slice0 answerInput productionProfile svcFile
      (.imageValidated .conditionalStack d) := fun replay => by
  obtain ⟨-, stack, demand, -⟩ := claim_of_replay rfl answer_source replay
  have none : Arm64Check.stackDemand svcFile = none :=
    (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans CheckWitnesses.lcbSvc_no_demand
  rw [show (aarch64LinuxReference productionProfile.target rfl).stackDemand svcFile =
    Arm64Check.stackDemand svcFile from rfl, none] at demand
  cases demand

/-- **Unregistered target.** The `answer` build's binding replays through the production registry
(`ImageClaims.production_bindings`) and not through one with no aarch64-linux reference. -/
theorem unregistered_refused (read : Evidence.Digest .evidence → Prop → Prop) (d : Evidence.Digest .evidence) :
    ¬ ImageBindingReplays read (fun _ => none) slice0 answerInput productionProfile answerLcbFile
      (.imageValidated .conditionalStack d) :=
  fun ⟨_, _, _, ⟨_, found, _⟩, _⟩ => nomatch found

/-! ## Images the O-IW checks refuse -/

/-- **Wrong source: the body does not simulate.** The table check accepts the `answer` image against
`zeroInput`'s registered output; the simulation check refuses it: the output's body returns 0, where
every return of the image's body returns 42 (`ReturnCheckControls.answerLcb_returns`). The control
isolates the simulation check within the O-IW checks only (`otherSource_replayCheck`). -/
theorem otherSource_refused :
    (∃ c, Driver.carriers (Driver.production lcbProfile) .checked zeroInput.stageSource = .ok c ∧
      tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_answer_lcb.length
        aarch64Linux_answer_lcb.get = true ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body aarch64Linux_answer_lcb = false) ∧
    Refused .checked zeroInput answerLcbFile := by
  obtain ⟨c, ran, input, word⟩ := zeroRun
  have simulated : simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body
      aarch64Linux_answer_lcb = false :=
    simulateCheck_refused answerLcb_returns word (by decide)
  exact ⟨⟨c, ran, tableCheck_of answerLcb_table rfl input, simulated⟩,
    refused_of ran (by simp only [wordsCheck, simulated, Bool.and_false])⟩

/-- **Wrong image: the wrong table.** The table check refuses the `trap` image against `answerInput`'s
registered output (`ReturnCheckControls.trap_answerInput_refused`). -/
theorem trapImage_refused : Refused .checked answerInput trapLcbFile := by
  obtain ⟨c, ran, table⟩ := trap_answerInput_refused
  exact refused_of ran (by simp only [wordsCheck, table, Bool.false_and])

/-- `tests/slice0/trap.con` with `return a + b;`, at its path: the same first trap, without the two
additions after it. -/
def sumText : String :=
  "fn main() -> u8 {\n    let a: u8 = 100 + 50;\n    let b: u8 = 106;\n    return a + b;\n}\n"

@[irreducible] def sumInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/trap.con" sumText.toUTF8).toOption.get (by decide +kernel)

@[irreducible] def sumProgram : ConcreteSpec.Surface0.Program :=
  (Certificate.frontend sumInput).get (by decide +kernel)

@[irreducible] def sumObservation : ConcreteSpec.Transition.Observation :=
  (Certificate.sourceObservation sumInput.project sumProgram).get (by decide +kernel)

theorem sum_read : Certificate.frontend sumInput = some sumProgram := by
  unfold sumProgram; exact (Option.some_get _).symm

theorem sum_observation : sourceObservation sumInput.project sumProgram = some sumObservation := by
  unfold sumObservation; exact (Option.some_get _).symm

/-- The `trap` certificate's expected observation reads as the `sum` source's: the first trap, at the
same place. -/
theorem trap_reads_sum : Reads trapObs.status trapObs.stderr sumObservation := by decide +kernel

/-- **The registered unchecked LCB run of `sumInput`**: its runtime input renders two lines, the first
and second of the `trap` source's, and its LCB body returns 257, as the `trap` source's does. -/
theorem sumRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked sumInput.stageSource = .ok c ∧
      (c.output : Interfaces.LCBInput lcbProfile).runtimeInput =
        (qbeDiagnostics (trapDiagnostics.take 2)).toUTF8 ∧
      bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 257 :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .unchecked sumInput.stageSource
      (fun c => decide ((c.output : Interfaces.LCBInput lcbProfile).sites.toList.mapM
        (·.diagnosticLine sumInput.stageSource.project) = some (trapDiagnostics.take 2) ∧
        bodyWord (c.output : Interfaces.LCBInput lcbProfile).body = some 257)) = true := by
    unfold sumInput; decide +kernel
  have ⟨c, ran, test⟩ := Driver.KernelEval.carriers_of_test evaluated
  have ⟨lines, word⟩ := of_decide_eq_true test
  ⟨c, ran, runtimeInput_of_lines ran lines, word⟩

/-- **Only the wrong table.** The unchecked-route `sum` build linking the `trap` image is refused at the
table, whose four lines are not the two the output renders. The replay check and the simulation check
accept it. -/
theorem wrongTable_refused :
    replayCheck productionProfile sumInput trapLcbFile = true ∧
    (∃ c, Driver.carriers (Driver.production lcbProfile) .unchecked sumInput.stageSource = .ok c ∧
      tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput aarch64Linux_trap_lcb.length
        aarch64Linux_trap_lcb.get = false ∧
      simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body aarch64Linux_trap_lcb = true) ∧
    Refused .unchecked sumInput trapLcbFile := by
  obtain ⟨c, ran, input, word⟩ := sumRun
  have table : tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput
      aarch64Linux_trap_lcb.length aarch64Linux_trap_lcb.get = false :=
    Bool.eq_false_iff.mpr fun accepted => by
      have linked := (tableCheck_sound accepted).2 _ input
      rw [trapLcb_table, Option.some.injEq] at linked
      exact absurd (congrArg List.length linked) (by decide +kernel)
  refine ⟨?_, ⟨c, ran, table, simulateCheck_of trapLcb_returns word⟩,
    refused_of ran (by simp only [wordsCheck, table, Bool.false_and])⟩
  rw [trapLcbFile_eq, replayCheck_eq (bytesOf_agree _) rfl CheckWitnesses.trapLcb_derived sum_read,
    claimChecks_eq CheckWitnesses.trapLcb_checked (by decide) sum_observation trapLcb_provisioned]
  exact decide_eq_true trap_reads_sum

/-! ### Images the replay accepts

The replay check accepts each image below for the `answer` source: the final-image checker accepts
the certificate its bytes determine, whose observation reads as the source's, and the reference
launch provisions its window. Only the O-IW checks refuse it. -/

/-- The `answer` LCB image with a branch from `main`'s trap block into the body
(`ReturnCheckControls.reentry`), byte for byte. -/
def reentryFile : ByteArray := bytesOf reentry

/-- **The replay check accepts `reentry` for `answerInput`**: its certificate is the `answer`
image's with one load's row changed, so its observation reads as the source's. -/
theorem reentry_replayCheck : replayCheck productionProfile answerInput reentryFile = true := by
  rw [reentryFile, replayCheck_eq (bytesOf_agree _) rfl reentry_derived answer_frontend,
    claimChecks_eq reentry_checked (by decide) answer_observation reentry_provisioned]
  exact decide_eq_true answer_reads

/-- **An image the simulation check refuses**: its returns check refuses `reentry`
(`ReturnCheckControls.reentry_refused`). No execution that enters the body again is exhibited. -/
theorem reentryImage_refused :
    replayCheck productionProfile answerInput reentryFile = true ∧ Refused .checked answerInput reentryFile := by
  obtain ⟨c, ran⟩ := answerRun
  exact ⟨reentry_replayCheck, refused_of ran (by
    simp only [wordsCheck, simulateCheck_of_none reentry_refused.2, Bool.and_false])⟩

/-- What the route says of an image only the returns check refuses: the replay check and the table
check accept it for `answerInput`'s registered checked run, and the producer gives no
receipt of a build that links it. -/
def OnlySimulation (bytes : Elf64.LEBytes) : Prop :=
  replayCheck productionProfile answerInput (bytesOf bytes) = true ∧
  (∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
    tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput bytes.length bytes.get = true ∧
    simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body bytes = false) ∧
  Refused .checked answerInput (bytesOf bytes)

theorem onlySimulation_of {bytes : Elf64.LEBytes} {cert : Arm64Check.Certificate}
    (only : ReturnCheckControls.OnlyReturns bytes cert) (observation : cert.observation = answerObs)
    (window : cert.window ≤ productionProfile.maxImageStackBytes) : OnlySimulation bytes := by
  obtain ⟨c, ran, input, -⟩ := answerRun_input
  have simulated := simulateCheck_of_none (body := (c.output : Interfaces.LCBInput lcbProfile).body) only.refused
  refine ⟨?_, ⟨c, ran, tableCheck_of only.table rfl input, simulated⟩,
    refused_of ran (by simp only [wordsCheck, simulated, Bool.and_false])⟩
  rw [replayCheck_eq (bytesOf_agree _) rfl only.derived answer_frontend,
    claimChecks_eq only.checked window answer_observation only.provisioned, observation]
  exact decide_eq_true answer_reads

/-- **Only the simulation check, through its confinement check**: at a branch into the body, at a
store through a register other than the stack pointer and at a `ret` of unknown target. -/
theorem unconfinedImages_refused :
    OnlySimulation ReturnCheckControls.reenterable ∧ OnlySimulation ReturnCheckControls.strayStore ∧
      OnlySimulation ReturnCheckControls.blindRet :=
  ⟨onlySimulation_of ReturnCheckControls.reenterable_refused rfl (by decide),
    onlySimulation_of ReturnCheckControls.strayStore_refused rfl (by decide),
    onlySimulation_of ReturnCheckControls.blindRet_refused rfl (by decide)⟩

/-- **Only the simulation check, through its freshness check.** -/
theorem unfreshImage_refused : OnlySimulation ReturnCheckControls.dataLoad :=
  onlySimulation_of ReturnCheckControls.dataLoad_refused rfl (by decide)

/-- **A body that never returns.** The replay check accepts `unreturned` for `answerInput`, and the
simulation check refuses it, with the returns check (`ReturnCheckControls.unreturned_refused`). The
table check refuses it too (not stated here). -/
theorem unreturnedImage_refused :
    replayCheck productionProfile answerInput (bytesOf ReturnCheckControls.unreturned) = true ∧
      Refused .checked answerInput (bytesOf ReturnCheckControls.unreturned) := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨?_, refused_of ran (by
    simp only [wordsCheck, simulateCheck_of_none ReturnCheckControls.unreturned_refused, Bool.and_false])⟩
  rw [replayCheck_eq (bytesOf_agree _) rfl ReturnCheckControls.unreturned_derived answer_frontend,
    claimChecks_eq ReturnCheckControls.unreturned_checked (by decide) answer_observation
      ReturnCheckControls.unreturned_provisioned]
  exact decide_eq_true answer_reads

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
theorem unnamed_replayCheck : replayCheck productionProfile answerInput unnamedFile = true := by
  rw [unnamedFile, replayCheck_eq (bytesOf_agree _) rfl unnamed_derived answer_frontend,
    claimChecks_eq unnamed_checked (by decide) answer_observation unnamed_provisioned]
  exact decide_eq_true answer_reads

/-- **No call site.** The table check needs a call site (`ReturnCheck.tableCheck_sound`), which
`unnamed` does not have. -/
theorem unnamedImage_refused :
    replayCheck productionProfile answerInput unnamedFile = true ∧ Refused .checked answerInput unnamedFile := by
  obtain ⟨c, ran⟩ := answerRun
  have table : tableCheckWith (c.output : Interfaces.LCBInput lcbProfile).runtimeInput unnamed.length
      unnamed.get = false :=
    Bool.eq_false_iff.mpr fun accepted => by
      obtain ⟨body, ret, site⟩ := (tableCheck_sound accepted).1
      rw [unnamed_noSite] at site
      cases site
  exact ⟨unnamed_replayCheck, refused_of ran (by simp only [wordsCheck, table, Bool.false_and])⟩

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
        ¬ ∀ tools resolve build, Premises.RegistryLCBHandoffs (plan.profile productionProfile) tools resolve c.output build →
          ∃ body ret, callSite build.image = some (body, ret) := by
  obtain ⟨c, ran⟩ := answerRun
  exact ⟨c, ran, fun planned accepted sites =>
    siteObligation_vacuous sites _ _ _ (Native.lcb_handoffs (profile := productionProfile) planned accepted)⟩

end ConcreteChecks.NativeImage.ImageReceipt
