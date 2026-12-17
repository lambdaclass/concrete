import Concrete.NativeImage.ReturnCheck
import Concrete.NativeImage.CertificateFile
import Concrete.Native.Receipt
import Concrete.Native.Runner

/-!
# The image-validated receipt `concrete build` publishes (R-0754)

`concrete build` publishes a driver-attested receipt for each backend (`Native.Receipt`) and, for an
aarch64-linux image the final-image checker accepts, the detached certificate `<backend>.cert`
(`CertificateFile.issue`). This module is the producer (`issue`) of the receipt that rests on that
certificate: for the LCB image, the same record with its binding image-validated.

`issue env policy cwd s trace text` refuses, in order:

1. `.run`, `.plan`, `.trace`: the registered run of the selection's source on the selection's route
   at its production profile, the native plan of that run's output, and the plan's acceptance of the
   trace (`traced`);
2. `.certificate`: the certificate file `text` is not one `CertificateFile.verify` accepts for the
   traced image, with the selection's route, source and project and the trace's published inventory
   (`claimOf`); `.undetermined`: the certificate it holds is not the one the image's bytes determine
   (`Arm64Check.certificateOf`), for instance one with a larger bound or window, which `verify` alone
   accepts. So `text` is the file `CertificateFile.issue` writes for the image;
3. `.returnWords`, `.replay`: the checks of the image against the run (`imageChecks`): the O-IW checks
   (`ReturnCheck.wordsCheck`) and the replay check (`ImageReplay.replayCheck`);
4. `.record`: the driver-attested producer refuses the build (`Native.Receipt.lcbReceipt`);
5. `.digest`, `.limits`: the certificate file has no evidence digest, or the receipt file is outside
   the record limits.

Otherwise it gives the file of that receipt with its binding image-validated by the certificate
file's digest (`validated`): the conditional-stack claim, the premises that stay open under it
(`Certificate.ImageClaim.openPremises`) and their graph.

**What is proved**, for every selection, on either route, with no premise that a check accepted:

- `issue_sound`: the issued file decodes within the record limits to a receipt whose binding is
  image-validated by the digest of `text`, the file `CertificateFile.issue` writes of the certificate
  the image's bytes determine, and which passes the selected receipt checks with the
  binding's replay (`Certificate.SelectedValidatedReceiptChecks`) under the verifier's reference
  registry and the image's evidence reader (`imageEvidence`), in every replay context that
  identifies `env` and resolves the pins as the trace does;
- `issue_agrees`: that receipt and the certificate file name one project, source and route: the
  selection's;
- `issue_backend`: the traced image's code shows the LCB backend, since the inventory of an LCB build
  names no LLVM image (`inventory_not_llvm`);
- `issue_stackStatus`: the decoded receipt lists the image's stack budget (`P_image_stack`) among its
  open premises;
- `imageChecks_sourceImage`, `imageChecks_returnWords`: what the checks of step 3 establish of any image
  they accept against a registered run, with no trace: the two below are theirs for the traced image;
- `issue_image`: the image step of the end-to-end claim (`Chain.SourceImage`, the conclusion of
  `Native.lcb_tracedImage`) holds of the traced image, without that theorem's LCB-path premises
  (`Premises.RegistryLCBPremises`);
- `issue_bytes_image`: the same from the bytes `concrete build` reads, with the resolution of the
  manifest's bytes and the run on those bytes, as `Driver.bytes_refines` states them;
- `issue_returnWords`: per-program O-IW (`Arm64Claim.ImageReturnWords`) holds of the traced image. The
  premise catalog pairs it with `RouteReturnWords`.

That the trace records what the operating system ran is `P_build_orchestration`; that the compiled
`issue` computes what this definition states is `P_lean_compiler`. So the receipt records the image's
check as compiler-checked (`validated`). For a published image the kernel decides the same checks in
`concrete verify` (`Native.Verify.lcbImage`, `lcbImage_sound`), which needs no premise that `issue` gave a
file.
-/

namespace Concrete.NativeImage.Receipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.Evidence (Digest)
open Concrete.Evidence.Replay (Environment IdentityOf)
open ConcreteSpec.StageInterface

/-! ## The selection's run and its certificate claim -/

/-- The LCB profile `concrete build` runs a selection at. -/
abbrev lcbProfile (s : Driver.Selection) : Interfaces.Profile :=
  Driver.productionProfile .lcb s.target s.ssaWork

/-- What the traced image's certificate is verified against: the selection's route, source and project
and the inventory the build publishes of the trace (`Native.AcceptedBuild.inventory`). -/
def claimOf (s : Driver.Selection) (plan : Native.Plan) (trace : Native.Trace) : CertificateFile.Claim :=
  ⟨s.route, s.input, s.manifest, (trace.inventory plan).toUTF8.data.toList⟩

/-- **The image's evidence reader**: evidence `d` for `p` is accepted when `p` holds and `d` is the
digest of the certificate file `CertificateFile.issue` writes for the image `file` under `claim`,
which `CertificateFile.verify` accepts (`CertificateFile.verify_issue`). -/
def imageEvidence (file : ByteArray) (claim : CertificateFile.Claim) : Digest .evidence → Prop → Prop :=
  fun d p => p ∧ ∃ text, CertificateFile.issue (Elf64.LEBytes.ofByteArray file) claim = .ok text ∧
    Digest.shaList .evidence text = some d

/-- The Slice 0 claim registration over the image's evidence reader. -/
def imageClaims (file : ByteArray) (claim : CertificateFile.Claim) : ClaimRegistry :=
  slice0Claims ⟨imageEvidence file claim⟩

/-- The registration selects, at each route's key, the Slice 0 instance with the image's evidence
reader. -/
theorem imageClaims_select (file : ByteArray) (claim : CertificateFile.Claim) (route : Interfaces.Route)
    (p : Driver.ProfileFor .lcb) :
    Driver.selectClaim (imageClaims file claim) ⟨slice0, .lcb, route⟩ p (Native.Receipt.claim .lcb route) =
      .ok ⟨Driver.slice0Instance .lcb route, Native.Receipt.claim .lcb route, ⟨imageEvidence file claim⟩⟩ := by
  cases route <;> rfl

/-! ## The image-validated layer -/

/-- **The image-validated layer** of a receipt by the evidence `d`: the conditional-stack binding,
its open premises on the certificate's lowering path, their graph with the final image
compiler-checked by `d`: `issue` is compiled code (`Evidence.Produce.graphOf`, numbered after the certificate's nodes), and
the facts of the combined graph. -/
def validated (d : Digest .evidence) (r : Receipt) : Receipt :=
  let premises := ImageClaim.openPremises r.certificate.loweringPath .conditionalStack
  let graph := Evidence.Produce.graphOf r.certificate.evidenceGraph.length premises (.compilerChecked d)
  { r with
    binding := .imageValidated .conditionalStack d
    evidenceGraph := graph
    facts := factsFromEvidence (r.certificate.evidenceGraph ++ graph)
    openPremises := premises }

/-- The note format of an executable without a note: the published executable is the linked
image, and nothing is inserted. -/
def noNote : NoteFormat where
  read _ note := note = none
  insertNonLoaded _ _ _ := False

/-- The open premises of the conditional-stack claim on aarch64-linux's lowering path. -/
theorem openPremises_eq :
    ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-- **The image-validated layer passes the graph checks** of a receipt whose certificate records no
evidence node, on aarch64-linux's lowering path, whatever its evidence digest. -/
theorem validated_graph (d : Digest .evidence) {r : Receipt} (empty : r.certificate.evidenceGraph = [])
    (path : r.certificate.loweringPath = lcbPath .aarch64Linux) : ReceiptGraphChecks (validated d r) := by
  unfold ReceiptGraphChecks validated
  simp only [empty, path, openPremises_eq, List.nil_append]
  -- `delta`, not `simp [graphOf]`: the equation lemma of `graphOf` stays its owner's to export.
  delta Evidence.Produce.graphOf
  with_unfolding_all
    refine ⟨?_, rfl, rfl, ?_, ?_, ?_, ?_, ?_⟩
    · simp [OrderedGraph]
      exact ⟨List.nodup_range' .., fun id h => ⟨h, by omega⟩⟩
    · intro p
      cases p <;> simp [HasEvidence]
    · simp
    · simp [HasDependencies]
    · simp [HasDependencies, ImageDependencies, ImageBinding.openPremises, openPremises_eq]
    · simp [HasEvidence, ImageBinding.finalEvidence]

/-- **The image-validated layer is admitted in both graphs** at every run, whatever its evidence
digest, of a receipt whose certificate records no evidence node: neither graph has an SSA-pass node
(`Evidence.Produce.graphOf_admitted`). -/
theorem validated_admission {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input} (d : Digest .evidence) {r : Receipt}
    (empty : r.certificate.evidenceGraph = []) : ReceiptSSAPassAdmission inst p input (validated d r) := by
  refine ⟨fun _ _ => ?_, fun _ _ => ?_⟩
  · change SSAPassAdmitted _ r.certificate.evidenceGraph
    rw [empty]
    exact fun _ member => nomatch member
  · change SSAPassAdmitted _ (Evidence.Produce.graphOf _ _ (.compilerChecked d))
    exact Evidence.Produce.graphOf_admitted _ _ _ rfl


/-- The image-validated layer keeps the receipt's envelope. -/
theorem validated_envelope {env : Environment} {executable : Digest .executable} {d : Digest .evidence}
    {r : Receipt} :
    Evidence.Replay.EnvelopeChecks env executable (validated d r) ↔
      Evidence.Replay.EnvelopeChecks env executable r := Iff.rfl

/-- The image-validated layer keeps the receipt's note. -/
theorem validated_note {d : Digest .evidence} {r : Receipt} {backend : Interfaces.BackendKind} :
    Evidence.Replay.NoteDigestChecks (validated d r) backend ↔ Evidence.Replay.NoteDigestChecks r backend :=
  Iff.rfl

/-! ## The producer -/

/-- Why a build has no image-validated receipt. -/
inductive Refusal where
  | run
  | plan
  | trace (reason : Native.Reason)
  | certificate (reason : CertificateFile.Refusal)
  | undetermined
  | returnWords
  | replay
  | record (reason : String)
  | digest
  | limits

def Refusal.render : Refusal → String
  | .run => "the registered run of the source fails"
  | .plan => "the run's output has no native plan"
  | .trace reason => s!"the run's plan refuses the trace: {reason.render}"
  | .certificate reason => s!"the image's certificate is refused: {reason.render}"
  | .undetermined => "the certificate is not the one the image's bytes determine"
  | .returnWords => "the image is refused against the run's output (the O-IW checks)"
  | .replay => "the image's claim does not replay for the source"
  | .record reason => reason
  | .digest => "the certificate file is outside SHA-256's domain"
  | .limits => "the receipt file is outside the record limits"

/-- **The traced build of a selection** under `policy` in `cwd`: the registered run of its source on
its route at its production profile, and the native plan of the run's output, which accepts the
trace (`Native.check`). -/
def traced (policy : NativePolicy.Policy) (cwd : System.FilePath) (s : Driver.Selection)
    (trace : Native.Trace) : Except Refusal (Driver.Carriers slice0 (lcbProfile s) × Native.Plan) :=
  match Driver.carriers (Driver.production (lcbProfile s)) s.route s.input.stageSource with
  | .error _ => .error .run
  | .ok c =>
    match Native.lcbPlan policy cwd c.output with
    | .error _ => .error .plan
    | .ok plan =>
      match Native.check plan trace with
      | .error reason => .error (.trace reason)
      | .ok () => .ok (c, plan)

theorem traced_ok {policy : NativePolicy.Policy} {cwd : System.FilePath} {s : Driver.Selection}
    {trace : Native.Trace} {c : Driver.Carriers slice0 (lcbProfile s)} {plan : Native.Plan}
    (h : traced policy cwd s trace = .ok (c, plan)) :
    Driver.carriers (Driver.production (lcbProfile s)) s.route s.input.stageSource = .ok c ∧
      Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () := by
  unfold traced at h
  split at h
  · cases h
  · next c' ran =>
    split at h
    · cases h
    · next plan' planned =>
      split at h
      · cases h
      · next accepted =>
        cases h
        exact ⟨ran, planned, accepted⟩

/-- **The checks of an image against a registered run** at an image profile: the O-IW checks against
the run's output, then the replay check for the source. -/
def imageChecks (profile : ImageTheorem.Profile) (input : Stages.Input) {p : Interfaces.Profile}
    (output : Interfaces.LCBInput p) (image : ByteArray) : Except Refusal Unit :=
  if ReturnCheck.wordsCheck output (Elf64.LEBytes.ofByteArray image) = false then .error .returnWords
  else if ImageReplay.replayCheck profile input image = false then .error .replay
  else .ok ()

theorem imageChecks_ok {profile : ImageTheorem.Profile} {input : Stages.Input} {p : Interfaces.Profile}
    {output : Interfaces.LCBInput p} {image : ByteArray} :
    imageChecks profile input output image = .ok () ↔
      ReturnCheck.wordsCheck output (Elf64.LEBytes.ofByteArray image) = true ∧
        ImageReplay.replayCheck profile input image = true := by
  unfold imageChecks
  cases ReturnCheck.wordsCheck output (Elf64.LEBytes.ofByteArray image) <;>
    cases ImageReplay.replayCheck profile input image <;> simp

/-- **The producer**: the file of the image-validated receipt of the traced build of `s`, resting on
the certificate file `text` (header). -/
def issue (env : Environment) (policy : NativePolicy.Policy) (cwd : System.FilePath)
    (s : Driver.Selection) (trace : Native.Trace) (text : List UInt8) : Except Refusal (List UInt8) :=
  match traced policy cwd s trace with
  | .error e => .error e
  | .ok (c, plan) =>
    match CertificateFile.verify (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace)
        none text with
    | .error e => .error (.certificate e)
    | .ok cert =>
      if Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) ≠ some cert then
        .error .undetermined
      else
        match imageChecks (Native.Receipt.profile s plan) s.input
            (c.output : Interfaces.LCBInput (lcbProfile s)) trace.lcbBuild.image with
        | .error e => .error e
        | .ok () =>
          match Native.Receipt.lcbReceipt env s plan trace with
          | .error e => .error (.record e)
          | .ok r =>
            match Digest.shaList .evidence text with
            | none => .error .digest
            | some d =>
              if Evidence.Records.within (Evidence.Records.receiptFile.encode (validated d r)) then
                .ok (Evidence.Records.receiptFile.encode (validated d r))
              else .error .limits

/-- What an issued file went through: the traced build, the accepted certificate file, whose
certificate is the one the image's bytes determine, the image's checks and the driver-attested record whose image-validated layer it encodes. -/
theorem issue_ok {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ c plan, traced policy cwd s trace = .ok (c, plan) ∧
      (∃ cert, Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert ∧
        CertificateFile.verify (Elf64.LEBytes.ofByteArray trace.lcbBuild.image)
          (claimOf s plan trace) none text = .ok cert) ∧
      imageChecks (Native.Receipt.profile s plan) s.input
        (c.output : Interfaces.LCBInput (lcbProfile s)) trace.lcbBuild.image = .ok () ∧
      ∃ r d, Native.Receipt.lcbReceipt env s plan trace = .ok r ∧ Digest.shaList .evidence text = some d ∧
        file = Evidence.Records.receiptFile.encode (validated d r) ∧ Evidence.Records.within file = true := by
  unfold issue at issued
  split at issued
  · cases issued
  next c plan ht =>
  split at issued
  · cases issued
  next cert hv =>
  split at issued
  · cases issued
  next derived =>
  rw [ne_eq, Decidable.not_not] at derived
  split at issued
  · cases issued
  next hi =>
  split at issued
  · cases issued
  next r hr =>
  split at issued
  · cases issued
  next d hd =>
  split at issued
  · next within =>
    cases issued
    exact ⟨c, plan, ht, ⟨cert, derived, hv⟩, hi, r, d, hr, hd, rfl, within⟩
  · cases issued

/-! ## What an issued receipt establishes -/

/-- **The registered run of the driver is the registry's** (`Driver.run_erase`). -/
theorem registered_of {route : Interfaces.Route} {input : Source}
    {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {c : Driver.Carriers slice0 ⟨.lcb, target, maxSlots, maxStack, maxWork⟩}
    (ran : Driver.carriers (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route input = .ok c) :
    (Interfaces.Registry.pipeline (Slice0EndToEnd.passes ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route).run input = .ok c.output := by
  have output : Driver.run (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route input = .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have erased := Driver.run_erase (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route input
  rw [output] at erased
  exact erased.symm

/-- **The registered run's runtime input renders its site lines**: for the carriers of a registered
LCB run whose trap sites resolve to `diagnostics` in the source's project, the runtime input is
`diagnostics`' rendering (`Slice0EndToEnd.registered_runtimeMatches`). A kernel evaluation of it then
reads the site lines, not the rendered runtime text. -/
theorem runtimeInput_of_lines {route : Interfaces.Route} {input : Source}
    {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {c : Driver.Carriers slice0 ⟨.lcb, target, maxSlots, maxStack, maxWork⟩}
    (ran : Driver.carriers (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route input = .ok c)
    {diagnostics : List String}
    (lines : (c.output : Interfaces.LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩).sites.toList.mapM
      (·.diagnosticLine input.project) = some diagnostics) :
    (c.output : Interfaces.LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩).runtimeInput =
      (Backend.Runtime.qbeDiagnostics diagnostics).toUTF8 := by
  obtain ⟨d, lines', rendered⟩ := Slice0EndToEnd.registered_runtimeMatches route (registered_of ran)
  rw [lines, Option.some.injEq] at lines'
  exact lines' ▸ rendered

/-- **An image the checks accept corresponds with the source**: for the registered run of `input` on a
route and an image `imageChecks` accepts against its output, under the verifier's registered reference
and policy of the target, with any tool pins and intermediate views, the source program the registered
frontend reads corresponds with the image (`Chain.SourceImage`). -/
theorem imageChecks_sourceImage {route : Interfaces.Route} {input : Stages.Input}
    {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} {tools : List ToolInvocation}
    {c : Driver.Carriers slice0 ⟨.lcb, target, maxSlots, maxStack, maxWork⟩} {image : ByteArray}
    (ran : Driver.carriers (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route
      input.stageSource = .ok c)
    (checked : imageChecks ⟨target, maxSlots, maxStack, maxWork, tools⟩ input
      (c.output : Interfaces.LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) image = .ok ()) :
    ∃ reg, nativeReference target = some reg ∧
      ∀ views : NativeModels reg.Env ⟨target, maxSlots, maxStack, maxWork, tools⟩ reg.reference,
        Chain.SourceImage (reg.policy.models views)
          (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) input.stageSource image := by
  obtain ⟨-, replayed⟩ := imageChecks_ok.mp checked
  obtain ⟨program, source, replays⟩ := ImageReplay.replayCheck_replays replayed
  obtain ⟨reg, found, transported⟩ := replays.sourceImageObservations
  refine ⟨reg, found, fun views => ?_⟩
  obtain ⟨stream, ast, tree, program', lexed, lexes, parsed, parses, shape, decoded, -⟩ :=
    Slice0EndToEnd.registered_refines route (registered_of ran)
  cases source.unique ⟨stream, ast, tree, lexed, parsed, shape, decoded⟩
  exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, transported views⟩

/-- **An image the checks accept satisfies O-IW** for the registered run's output, under the registered
aarch64-linux policy with any tool pins and intermediate views: the O-IW checks and the replay check
give `ReturnCheck.imageReturnWords` its premises. -/
theorem imageChecks_returnWords {route : Interfaces.Route} {input : Stages.Input}
    {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat} {tools : List ToolInvocation}
    {c : Driver.Carriers slice0 ⟨.lcb, target, maxSlots, maxStack, maxWork⟩} {image : ByteArray}
    (ran : Driver.carriers (Driver.production ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) route
      input.stageSource = .ok c)
    (checked : imageChecks ⟨target, maxSlots, maxStack, maxWork, tools⟩ input
      (c.output : Interfaces.LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) image = .ok ()) :
    ∃ aarch64 : target = .aarch64Linux,
      ∀ views : Arm64Claim.Models ⟨target, maxSlots, maxStack, maxWork, tools⟩ aarch64,
        Arm64Claim.ImageReturnWords views
          (c.output : Interfaces.LCBInput ⟨.lcb, target, maxSlots, maxStack, maxWork⟩) image := by
  obtain ⟨words, replayed⟩ := imageChecks_ok.mp checked
  simp only [ReturnCheck.wordsCheck, Bool.and_eq_true] at words
  obtain ⟨cert, derived, launch⟩ := ImageReplay.replayCheck_provisioned replayed
  exact ⟨ImageReplay.replayCheck_target replayed, fun views =>
    ReturnCheck.imageReturnWords views route (registered_of ran) words.1 words.2 derived launch
      fun i => (Elf64.LEBytes.get_ofByteArray image i).symm⟩

/-- **The issued receipt is sound.** For every selection, policy, stage directory, trace and
certificate file for which `issue` gives a file: the registered run of the source on the selection's
route succeeds, its output's native plan accepts the trace, the certificate file is the one
`CertificateFile.issue` writes for the traced image, so `CertificateFile.verify` accepts it with the
certificate the image's bytes determine, and the file decodes within the record limits to a receipt
whose binding is the conditional-stack claim image-validated by the certificate file's digest. In
every replay context that identifies `env` and resolves tool pins as the trace does, that receipt
passes the selected receipt checks with its binding's replay, under the verifier's reference registry
and the image's evidence reader, for the run, the traced build and its linked image. -/
theorem issue_sound {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ c, Driver.carriers (Driver.production (lcbProfile s)) s.route s.input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        CertificateFile.issue (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) (claimOf s plan trace) =
          .ok text ∧
        (∃ cert, Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert ∧
          CertificateFile.verify (Elf64.LEBytes.ofByteArray trace.lcbBuild.image)
            (claimOf s plan trace) none text = .ok cert) ∧
        ∃ r d, Evidence.Records.receiptFile.readBounded Evidence.Records.within file = some r ∧
          Digest.shaList .evidence text = some d ∧ r.binding = .imageValidated .conditionalStack d ∧
          ∃ same : r.certificate.profile = Native.Receipt.profile s plan,
            ∀ ctx : ReplayContext, IdentityOf ctx env → ctx.resolve = trace.resolve →
              SelectedValidatedReceiptChecks (slice := slice0)
                (imageClaims trace.lcbBuild.image (claimOf s plan trace)) s.route ctx nativeReference
                trace.tools noNote s.input s.manifestBytes r (same ▸ c.bir) (same ▸ c.output)
                trace.lcbBuild trace.lcbBuild.image := by
  obtain ⟨c, plan, ht, ⟨cert, derived, verified⟩, checked, r₀, d, recorded, hd, rfl, within⟩ := issue_ok issued
  obtain ⟨ran, planned, accepted⟩ := traced_ok ht
  obtain ⟨-, replayed⟩ := imageChecks_ok.mp checked
  have aarch64 := ImageReplay.replayCheck_target replayed
  obtain ⟨native, tools, hnative, hpins, published⟩ := Native.Receipt.lcbReceipt_spec recorded
  obtain ⟨sel, selected, c', sparse, -, -, -, produced⟩ := Evidence.Produce.lcbPublish_spec published
  cases Except.ok.inj (selected.symm.trans (Native.Receipt.registry_select .lcb s.route _))
  rw [Driver.KernelEval.carriersSparse_eq, Option.some.injEq] at sparse
  cases Except.ok.inj (sparse.symm.trans ran)
  obtain ⟨-, -, -, work, production, hr₀, -⟩ := Evidence.Produce.lcbOn_spec produced
  obtain ⟨c₀, cd, certified, hcd, rfl⟩ := Evidence.Produce.lcbRecord_spec hr₀
  obtain ⟨w, stack, id, birDigest, inputs, hmanifest, identity, hbir, hinputs, rfl⟩ :=
    Evidence.Produce.lcbCertificate_spec certified
  have written := CertificateFile.issue_of_verify derived verified
  refine ⟨c, ran, plan, planned, accepted, written, ⟨cert, derived, verified⟩, _, d,
    (Evidence.Wire.Codec.readBounded_eq_some_iff _).mpr ⟨rfl, within⟩, hd, rfl, rfl, fun ctx identifies resolves => ?_⟩
  obtain ⟨envelope, -, -, -, project, -, -, lowering, -, -, -, note⟩ :=
    (Evidence.Produce.lcbRecord_checks rfl work hr₀).mpr
      ⟨(Evidence.Produce.receiptOf_envelope hcd).mpr rfl, production⟩
  have empty : Evidence.Produce.ssaGraph (ssaFieldsOf (Driver.production (lcbProfile s)) c) = [] := by
    rw [ssaFieldsOf_other c (by decide)]
    rfl
  obtain ⟨reads, linked⟩ := Native.Receipt.lcbNative_reads hnative
    (i := ⟨Native.Receipt.lcbRun env s trace.lcbBuild native, trace.lcbBuild.bodyAssembly⟩) rfl rfl rfl
  have pins : ToolPinsMatch ctx _ := Native.Receipt.pinsOf_toolPinsMatch hpins
    (c := ⟨id, Native.Receipt.profile s plan, lcbPath s.target, birDigest, .lcb inputs, native.linkInputs,
      tools, Evidence.Produce.ssaGraph (ssaFieldsOf (Driver.production (lcbProfile s)) c),
      Native.Receipt.claim .lcb s.route, stack⟩) rfl rfl resolves
  have handoffs := Native.lcb_handoffs
    (profile := ⟨s.target, Driver.productionBIRSlots, Driver.productionImageStackBytes, s.ssaWork, []⟩)
    planned accepted
  refine ⟨_, imageClaims_select _ _ s.route _, ?_, ?_⟩
  · exact Evidence.Replay.registryReceiptChecks_of
      (i := ⟨Native.Receipt.lcbRun env s trace.lcbBuild native, trace.lcbBuild.bodyAssembly⟩)
      (sel := ⟨Driver.slice0Instance .lcb s.route, Native.Receipt.claim .lcb s.route, ⟨_⟩⟩)
      (format := noNote) (validated_envelope.mpr envelope) (validated_graph d empty (congrArg lcbPath aarch64)) identity project
      rfl lowering hbir hinputs (validated_note.mpr note) (validated_admission d empty) ⟨c, ran, rfl, rfl⟩ rfl
      identifies reads ⟨pins, linked, resolves ▸ handoffs⟩ ⟨rfl, rfl⟩
  · exact ImageReplay.replayCheck_sound replayed fun _ h => ⟨h, text, written, hd⟩

/-- **The inventory of an LCB build names no LLVM image**: what the build publishes of a trace its plan
accepts lists no SHA-256 as `llvm.exe`. -/
theorem inventory_not_llvm {policy : NativePolicy.Policy} {cwd : System.FilePath} {p : Interfaces.Profile}
    {output : Interfaces.LCBInput p} {plan : Native.Plan} {trace : Native.Trace}
    (planned : Native.lcbPlan policy cwd output = .ok plan) (accepted : Native.check plan trace = .ok ())
    (digest : ByteArray) :
    ¬ CertificateFile.Lists (trace.inventory plan).toUTF8.data.toList
      (CertificateFile.inventoryLineOf digest .llvm) := by
  obtain ⟨ls, eq, lines, -⟩ := Native.Trace.inventory_lines plan trace
  rw [eq]
  refine CertificateFile.not_lists_join
    (names := ["lcb_body.s", "lcb_rt.ssa", "lcb_body.o", "lcb_rt.s", "lcb_rt.o", "lcb.exe"])
    (fun s hs => ?_) (by decide +kernel) digest
  obtain ⟨d, file, mem, one, rfl⟩ := lines s hs
  refine ⟨d, file.1.toString, ?_, one, rfl⟩
  obtain ⟨body, -, rfl⟩ := Native.lcbPlan_ok planned
  obtain ⟨steps, -⟩ := Native.check_steps accepted
  rcases List.mem_append.mp mem with mem | mem
  · simp only [List.mem_cons, List.not_mem_nil, or_false] at mem
    rcases mem with rfl | rfl <;> simp
  · obtain ⟨r, hr, mem⟩ := List.mem_flatMap.mp mem
    have out := (List.of_mem_zip mem).1
    have step := steps ▸ List.mem_map_of_mem (f := Native.Record.step) hr
    simp only [List.mem_cons, List.not_mem_nil, or_false] at step
    rcases step with step | step | step | step <;> rw [step] at out <;>
      simp only [Native.Step.outputs_process, Native.Step.outputs_lower, NativePolicy.Policy.assemble_eq,
        NativePolicy.Policy.codeJob_outputs, NativePolicy.Policy.link_outputs, List.mem_cons, List.not_mem_nil,
        or_false] at out <;> rw [out] <;> decide

/-- **The image of an issued receipt shows the LCB backend**: the certificate's binding takes the backend
the image's code shows, which the build's inventory must name for the image, and the inventory of an LCB
build names no LLVM image (`inventory_not_llvm`). -/
theorem issue_backend {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ImageBackend.imageBackend (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some .lcb := by
  obtain ⟨c, plan, ht, ⟨cert, -, verified⟩, -⟩ := issue_ok issued
  obtain ⟨-, planned, accepted⟩ := traced_ok ht
  obtain ⟨b, bound, -⟩ := CertificateFile.verifyWith_sound verified
  obtain ⟨-, -, shown, named⟩ := CertificateFile.bindingOf_ok bound
  obtain ⟨d, -, listed, -⟩ := CertificateFile.listedBackend_sound named
  cases backend : b.backend with
  | lcb => rw [shown, backend]
  | llvm => exact absurd (backend ▸ listed) (inventory_not_llvm planned accepted d)

/-- **An issued receipt and its certificate file name one build.** The certificate file is the writer's
output under the binding `b` the traced image and the selection determine, and `b`'s project, source
and route are the selection's and the decoded receipt's: the receipt's manifest identity is `b`'s
project, the identity of the manifest bytes the selection resolved; its source digest is `b`'s; and
its claim is the registered claim of the LCB key at `b`'s route. -/
theorem issue_agrees {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ c plan, traced policy cwd s trace = .ok (c, plan) ∧
      ∃ b cert, CertificateFile.bindingOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image)
          (claimOf s plan trace) = .ok b ∧ CertificateFile.write ⟨b, cert⟩ = text ∧
        ∃ r, Evidence.Records.receiptFile.readBounded Evidence.Records.within file = some r ∧
          r.certificate.identity.manifest = b.project ∧
          Driver.Project.ManifestIdentity.of? s.manifestBytes = some b.project ∧
          r.certificate.identity.source = b.source ∧
          b.route = s.route ∧ r.certificate.claim = Native.Receipt.claim .lcb b.route := by
  obtain ⟨c, plan, ht, ⟨cert, -, verified⟩, -, r₀, d, recorded, -, rfl, within⟩ := issue_ok issued
  obtain ⟨b, bound, -, wrote⟩ := CertificateFile.verifyWith_sound verified
  obtain ⟨project, source⟩ := CertificateFile.bindingOf_project bound
  have route : b.route = s.route := (CertificateFile.bindingOf_ok bound).1
  obtain ⟨_, _, -, -, published⟩ := Native.Receipt.lcbReceipt_spec recorded
  obtain ⟨_, _, _, _, -, -, -, produced⟩ := Evidence.Produce.lcbPublish_spec published
  obtain ⟨-, -, -, -, -, hr₀, -⟩ := Evidence.Produce.lcbOn_spec produced
  obtain ⟨_, _, certified, _, rfl⟩ := Evidence.Produce.lcbRecord_spec hr₀
  obtain ⟨_, _, _, _, _, resolved, identity, _, _, rfl⟩ := Evidence.Produce.lcbCertificate_spec certified
  refine ⟨c, plan, ht, b, cert, bound, wrote, _, (Evidence.Wire.Codec.readBounded_eq_some_iff _).mpr ⟨rfl, within⟩,
    ?_, project ▸ s.identity, Option.some.inj (identity.1.symm.trans source), route, route ▸ rfl⟩
  change manifestSelection s.manifestBytes = _ at resolved
  unfold manifestSelection at resolved
  rw [s.loaded.resolved] at resolved
  exact (congrArg Prod.fst (Option.some.inj resolved)).symm.trans project.symm

/-- **The stack status an issued receipt records.** Every file `issue` gives decodes to a receipt whose
claim is the conditional-stack one and whose open premises list the image's stack budget
(`P_image_stack`): it is not discharged. -/
theorem issue_stackStatus {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ r d, Evidence.Records.receiptFile.readBounded Evidence.Records.within file = some r ∧
      r.binding = .imageValidated .conditionalStack d ∧ .imageStack ∈ r.openPremises := by
  obtain ⟨_, _, -, -, -, r, d, -, -, rfl, within⟩ := issue_ok issued
  refine ⟨validated d r, d, (Evidence.Wire.Codec.readBounded_eq_some_iff _).mpr ⟨rfl, within⟩, rfl, ?_⟩
  change ExternalPremise.imageStack ∈ ImageClaim.openPremises r.certificate.loweringPath .conditionalStack
  cases r.certificate.loweringPath <;> decide

/-- **The image step of the end-to-end claim, from the issued receipt.** For every selection, policy,
stage directory, trace and certificate file for which `issue` gives a file, under the verifier's
registered reference and policy of the selection's target with any intermediate views, the source
program the registered frontend reads corresponds with the traced image (`Chain.SourceImage`). This is
the conclusion of `Native.lcb_tracedImage`, without the LCB-path premises that theorem takes. Its
launch conditions (`LaunchReady`, `RunReady`) are inside the conclusion. -/
theorem issue_image {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {s : Driver.Selection} {trace : Native.Trace} {text file : List UInt8}
    (issued : issue env policy cwd s trace text = .ok file) :
    ∃ c plan, traced policy cwd s trace = .ok (c, plan) ∧
      ∃ reg, nativeReference s.target = some reg ∧
        ∀ views : NativeModels reg.Env (Native.Receipt.profile s plan) reg.reference,
          Chain.SourceImage (reg.policy.models views) (Driver.production (lcbProfile s))
            s.input.stageSource trace.lcbBuild.image := by
  obtain ⟨c, plan, ht, -, checked, -⟩ := issue_ok issued
  exact ⟨c, plan, ht, imageChecks_sourceImage (traced_ok ht).1 checked⟩

/-- **The end-to-end claim of a build with an issued receipt, from its bytes to its image.** For the
bytes one `concrete build` reads and every selection of what loading them gives for which `issue`
gives a file: the `SOURCE` argument's bytes are admitted as `path`; the manifest's bytes resolve to
the selection's resolution; the run `issue` traces is the registered run from those bytes
(`Driver.BuildBytes.run`), at the production profile whose SSA work limit that resolution selects;
and under the registered reference and policy of the selection's target, with any intermediate views,
the source program of `path` and the source file's bytes corresponds with the traced image
(`Chain.SourceImage`). It extends `Driver.bytes_refines`, which ends at the LCB output of that same
run, to the image, with no assembler, linker, lowering, runtime or decoding premise. -/
theorem issue_bytes_image {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {bytes : Driver.BuildBytes} {s : Driver.Selection} (load : bytes.load = .ok s.loaded)
    {trace : Native.Trace} {text file : List UInt8} (issued : issue env policy cwd s trace text = .ok file) :
    ∃ path,
      ConcreteSpec.Core.SourcePath.parse (.ofBytes bytes.path.data.toList) = .ok path ∧
      Driver.conFile path = true ∧
      Driver.Project.resolve bytes.manifest = .ok s.loaded.resolution ∧
      ∃ c plan, traced policy cwd s trace = .ok (c, plan) ∧
        bytes.run .lcb s.route s.target = .ok ⟨s.loaded.resolution, c.output⟩ ∧
        ∃ reg, nativeReference s.target = some reg ∧
          ∀ views : NativeModels reg.Env (Native.Receipt.profile s plan) reg.reference,
            Chain.SourceImage (reg.policy.models views) (Driver.production (lcbProfile s))
              (bytes.stageSource path) trace.lcbBuild.image := by
  obtain ⟨path, parsed, con, resolved, source⟩ := Driver.BuildBytes.load_ok load
  obtain ⟨c, plan, ht, reg, found, claim⟩ := issue_image issued
  have ran : Driver.run (Driver.production (lcbProfile s)) s.route s.loaded.input.stageSource =
      .ok c.output := by
    rw [← Driver.carriers_output, (traced_ok ht).1]; rfl
  exact ⟨path, parsed, con, resolved, c, plan, ht, Driver.BuildBytes.run_of_load load ran, reg, found,
    source ▸ claim⟩

/-- **Per-program O-IW on the image-validated route**, the proposition the premise catalog pairs with
`issue_returnWords`: for every selection, on either route, policy, stage directory, trace and
certificate file for which `issue` gives a file, the selection's traced build has carriers `c` and a
plan, the selection's target is aarch64-linux, and under its registered policy, with any intermediate
views, the traced image satisfies O-IW for `c`'s output (`Arm64Claim.ImageReturnWords`). -/
abbrev RouteReturnWords : Prop :=
  ∀ {env : Environment} {policy : NativePolicy.Policy} {cwd : System.FilePath} {s : Driver.Selection}
    {trace : Native.Trace} {text file : List UInt8},
    issue env policy cwd s trace text = .ok file →
    ∃ c plan, traced policy cwd s trace = .ok (c, plan) ∧
      ∃ aarch64 : (Native.Receipt.profile s plan).target = .aarch64Linux,
        ∀ views : Arm64Claim.Models (Native.Receipt.profile s plan) aarch64,
          Arm64Claim.ImageReturnWords views (c.output : Interfaces.LCBInput (lcbProfile s))
            trace.lcbBuild.image

/-- **O-IW at every image with an issued receipt**, on either route (`RouteReturnWords`):
`imageChecks_returnWords` of the producer's own checks. -/
theorem issue_returnWords : RouteReturnWords := by
  intro env policy cwd s trace text file issued
  obtain ⟨c, plan, ht, -, checked, -⟩ := issue_ok issued
  exact ⟨c, plan, ht, imageChecks_returnWords (traced_ok ht).1 checked⟩

end Concrete.NativeImage.Receipt
