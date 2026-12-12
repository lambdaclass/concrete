import Concrete.NativeImage.ImageReplay
import Concrete.Native.Handoff

/-!
# The image-validated receipt of a traced aarch64-linux LCB build (R-0754, milestone 2)

The receipt of a checked Slice 0 LCB build on aarch64-linux whose binding is image-validated, its
producer (`issue`) and its checker (`checkReceipt`). `scripts/checks/compiler/native_image_census.lean`
runs both on the native runner's accepted builds of `tests/slice0/answer.con` and `zero.con`: the
producer issues each build's receipt and evidence, and the checker consumes them (and, as controls,
a stale receipt, corrupted evidence and traces with another linked image;
`ConcreteChecks.NativeImage.ImageReceipt`):

- the registered run is the checked LCB run of the input at the production profile
  (`productionProfile`, aarch64-linux with `concrete build`'s bounds);
- the build is the one a trace of the native plan of that run records (`Native.lcbPlan`,
  `Native.check`, `Native.Trace.lcbBuild`), accepted by the plan (`traced`); its handoff is
  `Native.lcb_handoffs` at the plan's profile (the production profile with the plan's tool pins,
  `Native.Plan.profile`), and its tool runs and executable resolution are the trace's
  (`Native.Trace.tools`, `Native.Trace.resolve`);
- **the evidence** is the certificate the linked image's bytes determine
  (`Arm64Check.certificateOf`), and the binding's evidence digest is that certificate's digest
  (`evidenceOf`). The codec's evidence reader for the image (`imageEvidence`) accepts a digest for
  a proposition only if the proposition holds and the digest is that of the certificate the image's
  bytes determine, which `check` accepts: a binding with another digest does not replay;
- the binding replays the conditional-stack claim of the build's linked image through
  `nativeReference` over the program the registered frontend reads, as `ImageReplay.replayCheck`
  decides.

`checkReceipt policy cwd input trace r evidence` refuses, in order: the run, the plan, the trace;
`.evidence` unless `evidence` is the certificate the image's bytes determine; `.replay` unless the
replay check accepts; `.receipt` unless `r` is the receipt the build and that evidence determine
(`receiptOf`). `checks_iff_replay` reduces the checks of every such receipt to its binding's replay:
every other conjunct holds for every accepted trace, whatever image it links. `checkReceipt_sound`
gives, for every input, policy, stage directory, trace, receipt and evidence it accepts, that the
receipt is the build's and passes the selected receipt checks (`Certificate.SelectedReceiptChecks`)
under the image's evidence reader. `checkReceipt_issue`: the checker accepts what the producer
issues exactly when the replay check does.

**What is not the production route.** The canonical codec (its encoders, digests and evidence
format) does not exist yet (ISS-0160): `receiptCodec`'s hash is the identity and its encoders are
`Repr` renderings and constants, so the receipt and its evidence are passed as Lean values and the
evidence's digest is its certificate's `Repr` rendering (`certificateBytes`). The replay context's
compiler and spec bytes and the certificate's checked frontend, BIR, adapter and profile evidence
are placeholders (`placeholderEvidence`, ISS-0157). That a trace records what the operating system
ran is `P_build_orchestration`.
-/

namespace Concrete.NativeImage.Receipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open ConcreteSpec.StageInterface

/-! ## The profile, the codec and the selection -/

/-- The production image profile on aarch64-linux: `concrete build`'s image stack bound
(`Driver.productionImageStackBytes`, 8 MiB), BIR slot bound and default SSA work limit. The tool
invocations do not enter the claim. -/
def productionProfile : ImageTheorem.Profile :=
  ⟨.aarch64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- The LCB profile the production image profile selects. -/
abbrev lcbProfile : Interfaces.Profile := Premises.RegistryLCBProfile productionProfile

/-- **The receipt codec**, with the evidence reader `evidence`. Its hash is the identity and its
encoders are `Repr` renderings or constants (the canonical codec is ISS-0160's). -/
def receiptCodec (evidence : Digest .evidence → Prop → Prop) : Codec where
  version := 1
  hash _ bytes := ⟨bytes⟩
  lcbFunction f := (reprStr f).toUTF8
  lcbJob j := (reprStr j).toUTF8
  sites _ := ByteArray.empty
  certificate _ := ByteArray.empty
  note _ := ByteArray.empty
  refusal _ := ByteArray.empty
  evidence := evidence

/-- **The evidence's bytes**: the certificate's `Repr` rendering (the canonical encoding is
ISS-0160's). -/
def certificateBytes (cert : Arm64Check.Certificate) : ByteArray := (reprStr cert).toUTF8

/-- **The evidence digest of a certificate**: the receipt codec's hash of its bytes. -/
def evidenceOf (cert : Arm64Check.Certificate) : Digest .evidence :=
  (receiptCodec fun _ _ => True).hash .evidence (certificateBytes cert)

/-- **The image's evidence reader**: evidence `d` for `p` is accepted when `p` holds and `d` is the
digest (`evidenceOf`) of the certificate the bytes of `file` determine (`Arm64Check.certificateOf`),
which `check` accepts. -/
def imageEvidence (file : ByteArray) : Digest .evidence → Prop → Prop := fun d p =>
  p ∧ ∃ cert, Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray file) = some cert ∧
    Arm64Check.check (Elf64.LEBytes.ofByteArray file) cert = true ∧ d = evidenceOf cert

/-- The claim codec at Slice 0: the receipt codec and the BIR carrier's canonical text. -/
def receiptClaimCodec (evidence : Digest .evidence → Prop → Prop) : ClaimCodec slice0 :=
  ⟨receiptCodec evidence, fun b => (BIR.birText b).toUTF8⟩

/-- The Slice 0 claim registration over the receipt claim codec. -/
def receiptClaims (evidence : Digest .evidence → Prop → Prop) : ClaimRegistry :=
  slice0Claims (receiptClaimCodec evidence)

/-- The checked Slice 0 LCB key. -/
abbrev lcbKey : Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩

/-- The claim a checked Slice 0 LCB build records under the receipt codec. -/
abbrev lcbClaim : Driver.ClaimId := Driver.slice0Claim 1 lcbKey

/-- The selection of the checked Slice 0 LCB instance. -/
def lcbSelection (evidence : Digest .evidence → Prop → Prop) {p : Driver.ProfileFor .lcb} :
    ClaimSelection lcbKey p :=
  ⟨Driver.slice0Instance .lcb .checked, lcbClaim, receiptClaimCodec evidence⟩

/-! ## The receipt of a traced build -/

/-- The replay context: the trace's executable resolution, one replay command per pin of the
plan's profile, and placeholder compiler and spec bytes. -/
def receiptContext (trace : Native.Trace) (pins : List ToolInvocation) : ReplayContext :=
  ⟨"concrete".toUTF8, "concrete spec".toUTF8, trace.resolve,
    pins.map fun pin => ⟨⟨pin, ⟨(trace.resolve pin).getD .empty⟩⟩, "."⟩, ["P_build_orchestration"]⟩

/-- The evidence digest of the certificate's frontend, BIR, adapter and profile evidence: a
placeholder (ISS-0157). -/
def placeholderEvidence : Digest .evidence := ⟨"placeholder evidence (ISS-0157)".toUTF8⟩

/-- The certificate's evidence graph: the frontend, BIR, adapter and profile evidence
(placeholders, ISS-0157) and the driver-attested tool handoffs. -/
def certificateGraph : List EvidenceNode :=
  [⟨0, .frontend, .kernelChecked placeholderEvidence, []⟩,
   ⟨1, .bir, .kernelChecked placeholderEvidence, [0]⟩,
   ⟨2, .lcbAdapter, .kernelChecked placeholderEvidence, [1]⟩,
   ⟨3, .lcbProfile, .kernelChecked placeholderEvidence, [2]⟩, ⟨4, .toolHandoffs, .driverAttested, [3]⟩]

/-- The open premises of the conditional-stack claim on aarch64-linux's lowering path. -/
theorem openPremises_eq :
    ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-- The receipt's evidence graph: one open-premise node per open premise, and the final image,
kernel-checked by the evidence `d`, depending on the frontend and on every open premise. -/
def receiptGraph (d : Digest .evidence) : List EvidenceNode :=
  ((ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack).zipIdx 5).map
      (fun (p, id) => ⟨id, .external p, .openPremise p.name, []⟩) ++
    [⟨15, .finalImage, .kernelChecked d, [0, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14]⟩]

/-- The pre-link certificate of the traced build of `input`'s run: its identity, BIR digest, LCB
inputs and link inputs are the input's, the run's and the build's; its tools are the profile's pins
with the digests of the executables the trace resolves them to. -/
def preLinkOf (evidence : Digest .evidence → Prop → Prop) (profile : ImageTheorem.Profile)
    (trace : Native.Trace) (input : Stages.Input) (bir : RegistryBIR (Premises.RegistryLCBProfile profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)) : PreLinkCertificate :=
  let codec := receiptCodec evidence
  let build := trace.lcbBuild
  let ctx := receiptContext trace profile.tools
  ⟨codec.version,
    ⟨codec.hash .source input.source, codec.hash .compiler ctx.compiler, codec.hash .spec ctx.spec,
      input.path, ConcreteSpec.Project.supportedLanguage, .absent⟩,
    profile, lcbPath profile.target, codec.hash .bir ((receiptClaimCodec evidence).bir bir),
    .lcb ⟨build.revision, build.compilerIdentity,
      codec.hash .lcbFunction (codec.lcbFunction output.body),
      codec.hash .lcbJob (codec.lcbJob (Backend.LCBJob.lcbFunctionJob output.body)),
      codec.hash .siteTable (codec.sites output.sites),
      codec.hash .runtimeInput output.runtimeInput, placeholderEvidence, placeholderEvidence,
      codec.hash .assembly build.bodyAssembly, codec.hash .assembly build.runtimeAssembly,
      codec.hash .objectFile build.bodyObject, codec.hash .objectFile build.runtimeObject⟩,
    build.linkInputs.map (codec.hash .linkInput),
    profile.tools.map fun pin => ⟨pin, codec.hash .tool ((trace.resolve pin).getD .empty)⟩,
    certificateGraph, lcbClaim⟩

/-- The receipt: the certificate, the build's linked image (no note), and the conditional-stack
image-validated binding by the evidence `d`, with its graph. -/
def receiptOf (evidence : Digest .evidence → Prop → Prop) (profile : ImageTheorem.Profile)
    (trace : Native.Trace) (input : Stages.Input) (bir : RegistryBIR (Premises.RegistryLCBProfile profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)) (d : Digest .evidence) :
    Receipt :=
  let codec := receiptCodec evidence
  let c := preLinkOf evidence profile trace input bir output
  ⟨codec.version, codec.hash .executable trace.lcbBuild.image, none, c,
    codec.hash .preLinkCertificate (codec.certificate c),
    .imageValidated .conditionalStack d, receiptGraph d,
    factsFromEvidence (certificateGraph ++ receiptGraph d),
    ImageClaim.openPremises (lcbPath profile.target) .conditionalStack,
    ["P_build_orchestration"], (receiptContext trace profile.tools).commands⟩

/-- The note format of an executable without a note: the published executable is the linked
image, and nothing is inserted. -/
def noNote : NoteFormat where
  read _ note := note = none
  insertNonLoaded _ _ _ := False

/-- **Every pin of an accepted LCB plan resolves**: the handoff resolves each of its four roles'
pins, and the plan has no other pins. -/
theorem pins_resolve {p : NativePolicy.Policy} {cwd : System.FilePath} {profile : ImageTheorem.Profile}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)} {plan : Native.Plan}
    {trace : Native.Trace} (planned : Native.lcbPlan p cwd output = .ok plan)
    (accepted : Native.check plan trace = .ok ()) :
    ∀ pin ∈ (plan.profile profile).tools, ∃ bytes, trace.resolve pin = some bytes := by
  obtain ⟨-, -, -, ⟨l, bl, hl, rl, -⟩, ⟨a, ba, ha, ra, -⟩, ⟨r, br, hr, rr, -⟩, ⟨k, bk, hk, rk, -⟩⟩ :=
    Native.lcb_handoffs planned accepted
  obtain ⟨_, -, shape⟩ := Native.lcbPlan_ok planned
  intro pin member
  have role : pin.role = .bodyAssembler ∨ pin.role = .runtimeLowering ∨
      pin.role = .runtimeAssembler ∨ pin.role = .linker := by
    subst shape
    simp only [Native.Plan.profile_tools, Native.Plan.pins_eq, List.filterMap_cons,
      Native.Step.pin?_handoff, List.filterMap_nil, List.mem_cons, List.not_mem_nil, or_false]
      at member
    rcases member with rfl | rfl | rfl | rfl <;> simp
  have pick : ∀ {role q}, (plan.profile profile).invocation role q → pin.role = role → pin = q :=
    fun {role q} h e => by
      have : pin ∈ (plan.profile profile).tools.filter (·.role == role) :=
        List.mem_filter.mpr ⟨member, by simp [e]⟩
      rw [show (plan.profile profile).tools.filter (·.role == role) = [q] from h] at this
      exact List.mem_singleton.mp this
  rcases role with e | e | e | e
  · exact ⟨_, (pick ha e) ▸ ra⟩
  · exact ⟨_, (pick hl e) ▸ rl⟩
  · exact ⟨_, (pick hr e) ▸ rr⟩
  · exact ⟨_, (pick hk e) ▸ rk⟩

/-- The receipt's evidence graph passes the graph checks at every aarch64-linux profile. -/
theorem receiptGraph_checks (evidence : Digest .evidence → Prop → Prop) {profile : ImageTheorem.Profile}
    (target : profile.target = .aarch64Linux) (trace : Native.Trace) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)) (d : Digest .evidence) :
    ReceiptGraphChecks (receiptOf evidence profile trace input bir output d) := by
  have premises : ImageClaim.openPremises (lcbPath profile.target) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := by
    rw [target]; rfl
  with_unfolding_all
    refine ⟨?_, rfl, ?_, ?_, ?_, ?_, ?_, ?_⟩
    · simp [OrderedGraph, receiptOf, preLinkOf, certificateGraph, receiptGraph, openPremises_eq]
    · simp [receiptOf, preLinkOf, ImageBinding.openPremises, premises]
    · intro p
      cases p <;> simp [receiptOf, receiptGraph, openPremises_eq, premises, HasEvidence]
    · simp [receiptOf, receiptGraph, openPremises_eq, premises]
    · simp [receiptOf, preLinkOf, certificateGraph, receiptGraph, openPremises_eq, HasDependencies]
    · simp [receiptOf, preLinkOf, certificateGraph, receiptGraph, openPremises_eq, premises,
        HasDependencies, ImageDependencies, ImageBinding.openPremises]
    · simp [receiptOf, receiptGraph, openPremises_eq, HasEvidence]

/-- The profile the receipt of a build planned as `plan` records: the production profile with the
plan's tool pins. -/
abbrev receiptProfile (plan : Native.Plan) : ImageTheorem.Profile := plan.profile productionProfile

/-- The receipt checks of the traced build of `input`'s registered run, with the build's linked
image published unchanged. -/
abbrev ChecksOf (evidence : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (plan : Native.Plan) (trace : Native.Trace) (input : Stages.Input)
    (c : Driver.Carriers slice0 lcbProfile) (d : Digest .evidence) : Prop :=
  RegistryReceiptChecks (sel := lcbSelection evidence) (receiptContext trace (receiptProfile plan).tools)
    references trace.tools noNote input none
    (receiptOf evidence (receiptProfile plan) trace input c.bir c.output d)
    c.bir c.output trace.lcbBuild trace.lcbBuild.image

/-- The replay of the receipt's image-validated binding by the evidence `d` over the build's linked
image. -/
abbrev ReplayOf (evidence : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (plan : Native.Plan) (trace : Native.Trace) (input : Stages.Input) (d : Digest .evidence) : Prop :=
  ImageBindingReplays (receiptCodec evidence) references slice0 input
    (receiptProfile plan) trace.lcbBuild.image (.imageValidated .conditionalStack d)

/-- **The receipt checks of a traced build reduce to its binding's replay.** For every registered
checked LCB run of an input at the production profile, every plan the native planner makes of its
output and every trace the plan accepts, the receipt of the traced build passes every conjunct of
`RegistryReceiptChecks` other than the replay: its envelopes, its tool pins and handoff
(`Native.lcb_handoffs`), its note, its evidence graph, its run binding and its project. -/
theorem checks_iff_replay (evidence : Digest .evidence → Prop → Prop)
    (references : NativeReferenceRegistry) {p : NativePolicy.Policy} {cwd : System.FilePath}
    {plan : Native.Plan} {trace : Native.Trace} (input : Stages.Input)
    {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan p cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    (d : Digest .evidence) :
    ChecksOf evidence references plan trace input c d ↔ ReplayOf evidence references plan trace input d := by
  refine ⟨fun checks => checks.2.2.2.2.2.2.2.2, fun replay => ?_⟩
  have handoffs := Native.lcb_handoffs (profile := productionProfile) planned accepted
  have resolves := pins_resolve (profile := productionProfile) planned accepted
  refine ⟨⟨rfl, rfl, rfl, rfl, rfl⟩,
    ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
    ⟨⟨?_, ?_⟩, rfl, handoffs⟩, ⟨rfl, rfl⟩,
    receiptGraph_checks evidence rfl trace input c.bir c.output d, ⟨c, ran, rfl, rfl⟩,
    projectMatches_standalone, rfl, replay⟩
  · simp [receiptOf, preLinkOf, List.map_map, Function.comp_def]
  · intro pin member
    simp only [receiptOf, preLinkOf, List.mem_map] at member
    obtain ⟨invocation, listed, rfl⟩ := member
    obtain ⟨bytes, resolved⟩ := resolves invocation listed
    exact ⟨bytes, resolved, by simp only [resolved, Option.getD_some]; rfl⟩

/-! ## The producer and the checker -/

/-- Why `issue` or `checkReceipt` refuses. -/
inductive Refusal where
  | run
  | plan
  | trace (reason : Native.Reason)
  | evidence
  | replay
  | receipt
  deriving Repr

/-- **The traced build of `input` under `policy` in `cwd`**: the registered checked run of the input
at the production profile, and the native plan of its output, which accepts the trace
(`Native.check`). -/
def traced (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) : Except Refusal (Driver.Carriers slice0 lcbProfile × Native.Plan) :=
  match Driver.carriers (Driver.production lcbProfile) .checked input.stageSource with
  | .error _ => .error .run
  | .ok c =>
    match Native.lcbPlan policy cwd c.output with
    | .error _ => .error .plan
    | .ok plan =>
      match Native.check plan trace with
      | .error reason => .error (.trace reason)
      | .ok () => .ok (c, plan)

/-- The receipt of the traced build with run `c` and plan `plan`, by the evidence `cert`, under the
linked image's evidence reader. -/
abbrev receiptFor (trace : Native.Trace) (input : Stages.Input) (c : Driver.Carriers slice0 lcbProfile)
    (plan : Native.Plan) (cert : Arm64Check.Certificate) : Receipt :=
  receiptOf (imageEvidence trace.lcbBuild.image) (receiptProfile plan) trace input c.bir c.output
    (evidenceOf cert)

/-- **The receipt producer**: the receipt of the traced build of `input` and its evidence, the
certificate the linked image's bytes determine (`Arm64Check.certificateOf`); refused at the run, the
plan or the trace like the checker, or at the evidence if the bytes determine no certificate. -/
def issue (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) : Except Refusal (Receipt × Arm64Check.Certificate) :=
  match traced policy cwd input trace with
  | .error e => .error e
  | .ok (c, plan) =>
    match Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) with
    | none => .error .evidence
    | some cert => .ok (receiptFor trace input c plan cert, cert)

/-- **The receipt checker** of the receipt `r` and the evidence `evidence` of the traced LCB build of
`input` under `policy` in `cwd`: the traced build (`traced`: the run, the plan and the trace); the
evidence is the certificate the linked image's bytes determine; the binding's replay over the linked
image is accepted (`ImageReplay.replayCheck`) at the receipt's profile; and `r` is the receipt the
build and the evidence determine (`receiptFor`). -/
def checkReceipt (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) (r : Receipt) (evidence : Arm64Check.Certificate) : Except Refusal Unit :=
  match traced policy cwd input trace with
  | .error e => .error e
  | .ok (c, plan) =>
    if Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) ≠ some evidence then
      .error .evidence
    else if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image = false then
      .error .replay
    else if r ≠ receiptFor trace input c plan evidence then .error .receipt
    else .ok ()

theorem traced_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ()) :
    traced policy cwd input trace = .ok (c, plan) := by
  simp only [traced, ran, planned, accepted]

theorem traced_ok {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {trace : Native.Trace} {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan}
    (h : traced policy cwd input trace = .ok (c, plan)) :
    Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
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

/-- **The checker past the traced build.** On an input whose registered run is `c`, a plan of its
output and a trace the plan accepts whose image's bytes determine the certificate `cert`,
`checkReceipt` with the receipt `r` and the evidence `cert` refuses at the replay unless the replay
check of the image accepts, and otherwise accepts exactly the receipt the build and `cert`
determine. -/
theorem checkReceipt_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert)
    (r : Receipt) :
    checkReceipt policy cwd input trace r cert =
      if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then
        if r = receiptFor trace input c plan cert then .ok () else .error .receipt
      else .error .replay := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [derived, ne_eq, not_true_eq_false, ↓reduceIte]
  cases ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image <;>
    by_cases same : r = receiptFor trace input c plan cert <;> simp [same]

/-- **Evidence the image does not determine is refused.** On an input whose registered run is `c`,
a plan of its output and a trace the plan accepts, `checkReceipt` with evidence other than the
certificate the image's bytes determine refuses at the evidence, whatever the receipt. -/
theorem checkReceipt_evidence {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan}
    {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {evidence : Arm64Check.Certificate}
    (other : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) ≠ some evidence)
    (r : Receipt) : checkReceipt policy cwd input trace r evidence = .error .evidence := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [other, ne_eq, not_false_eq_true, ↓reduceIte]

/-- **The producer issues the build's receipt and evidence.** On an input whose registered run is
`c`, a plan of its output and a trace the plan accepts whose image's bytes determine the certificate
`cert`, `issue` gives the receipt the build and `cert` determine, and `cert`. -/
theorem issue_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert) :
    issue policy cwd input trace = .ok (receiptFor trace input c plan cert, cert) := by
  simp only [issue, traced_eq ran planned accepted, derived]

/-- **The checker accepts what the producer issues exactly when the replay check does.** -/
theorem checkReceipt_issue {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {trace : Native.Trace} {r : Receipt} {cert : Arm64Check.Certificate}
    (issued : issue policy cwd input trace = .ok (r, cert)) :
    ∃ c plan, traced policy cwd input trace = .ok (c, plan) ∧
      checkReceipt policy cwd input trace r cert =
        if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then .ok ()
        else .error .replay := by
  unfold issue at issued
  split at issued
  · cases issued
  · next c plan hc =>
    split at issued
    · cases issued
    · next cert' derived =>
      cases issued
      obtain ⟨ran, planned, accepted⟩ := traced_ok hc
      refine ⟨c, plan, hc, ?_⟩
      rw [checkReceipt_eq ran planned accepted derived]
      simp only [↓reduceIte]

/-- **The receipt checker is sound.** For every input, policy, stage directory, trace, receipt `r`
and evidence it accepts: the registered checked run of the input succeeds, its output's native plan
accepts the trace, the evidence is the certificate the linked image's bytes determine and `check`
accepts it, `r` is the receipt of the traced build by that evidence, and `r` passes the selected
checks under the verifier's reference registry and the image's evidence reader: the claim and codec
the certificate selects are the checked Slice 0 LCB instance's, and the binding, whose evidence
digest is the evidence's, replays the linked image's conditional-stack claim over the program the
registered frontend reads. -/
theorem checkReceipt_sound {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {trace : Native.Trace} {r : Receipt} {evidence : Arm64Check.Certificate}
    (checked : checkReceipt policy cwd input trace r evidence = .ok ()) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some evidence ∧
        Arm64Check.check (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) evidence = true ∧
        r = receiptFor trace input c plan evidence ∧
        SelectedReceiptChecks (slice := slice0) (receiptClaims (imageEvidence trace.lcbBuild.image))
          .checked (receiptContext trace (receiptProfile plan).tools) nativeReference trace.tools noNote
          input none (receiptFor trace input c plan evidence) c.bir c.output trace.lcbBuild
          trace.lcbBuild.image := by
  unfold checkReceipt at checked
  split at checked
  · cases checked
  · next c plan hc =>
    obtain ⟨ran, planned, accepted⟩ := traced_ok hc
    split at checked
    · cases checked
    · next derived =>
      simp only [ne_eq, Decidable.not_not] at derived
      split at checked
      · cases checked
      · next replayed =>
        simp only [Bool.not_eq_false] at replayed
        split at checked
        · cases checked
        · next same =>
          simp only [ne_eq, Decidable.not_not] at same
          obtain ⟨cert, derived', ok⟩ := ImageReplay.replayCheck_certificate replayed
          cases derived.symm.trans derived'
          refine ⟨c, ran, plan, planned, accepted, derived, ok, same, lcbSelection _, rfl, ?_⟩
          exact (checks_iff_replay _ nativeReference input ran planned accepted _).mpr
            (ImageReplay.replayCheck_sound replayed fun _ h => ⟨h, evidence, derived, ok, rfl⟩)

end Concrete.NativeImage.Receipt
