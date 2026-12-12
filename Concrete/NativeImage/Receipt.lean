import Concrete.NativeImage.ImageReplay
import Concrete.Native.Handoff

/-!
# The image-validated receipt of a traced aarch64-linux LCB build (R-0754, milestone 2)

The receipt of a checked Slice 0 LCB build on aarch64-linux whose binding is image-validated
(`receiptOf`), and its checker (`checkReceipt`), which `scripts/checks/compiler/native_image_census.lean`
runs on the native runner's accepted builds of `tests/slice0/answer.con` and `zero.con` (and,
as controls, on those traces with another linked image; `ConcreteChecks.NativeImage.ImageReceipt`):

- the registered run is the checked LCB run of the input at the production profile
  (`productionProfile`, aarch64-linux with `concrete build`'s bounds);
- the build is the one a trace of the native plan of that run records (`Native.lcbPlan`,
  `Native.check`, `Native.Trace.lcbBuild`), accepted by the plan; its handoff is
  `Native.lcb_handoffs` at the plan's profile (the production profile with the plan's tool pins,
  `Native.Plan.profile`), and its tool runs and executable resolution are the trace's
  (`Native.Trace.tools`, `Native.Trace.resolve`);
- the binding replays the conditional-stack claim of the build's linked image through
  `nativeReference` over the program the registered frontend reads, as `ImageReplay.replayCheck`
  decides.

`checks_iff_replay` reduces the checks of every such receipt to its binding's replay: every other
conjunct holds for every accepted trace, whatever image it links. `checkReceipt_sound` gives the
selected receipt checks (`Certificate.SelectedReceiptChecks`) from the checker's acceptance, for
every input, policy, stage directory and trace.

**What is not the production route.** The canonical codec (its encoders, digests and evidence
format) does not exist yet (ISS-0160): `receiptCodec`'s hash is the identity and its encoders are
`Repr` renderings and constants; its evidence reader is a parameter, and the checker uses the one
that accepts what holds (`soundEvidence`). The replay context's compiler and spec bytes and the
certificate's checked frontend, BIR, adapter and profile evidence are placeholders (ISS-0157). That
a trace records what the operating system ran is `P_build_orchestration`.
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

/-- **The sound evidence reader**: evidence for a proposition is accepted only if it holds. -/
def soundEvidence : Digest .evidence → Prop → Prop := fun _ p => p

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

/-- The evidence digest of the image-validated binding. -/
def claimEvidence : Digest .evidence := ⟨"conditional-stack image claim".toUTF8⟩

/-- The certificate's evidence graph: the frontend, BIR, adapter and profile evidence
(placeholders, ISS-0157) and the driver-attested tool handoffs. -/
def certificateGraph : List EvidenceNode :=
  [⟨0, .frontend, .kernelChecked claimEvidence, []⟩, ⟨1, .bir, .kernelChecked claimEvidence, [0]⟩,
   ⟨2, .lcbAdapter, .kernelChecked claimEvidence, [1]⟩,
   ⟨3, .lcbProfile, .kernelChecked claimEvidence, [2]⟩, ⟨4, .toolHandoffs, .driverAttested, [3]⟩]

/-- The open premises of the conditional-stack claim on aarch64-linux's lowering path. -/
theorem openPremises_eq :
    ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-- The receipt's evidence graph: one open-premise node per open premise, and the final image,
kernel-checked, depending on the frontend and on every open premise. -/
def receiptGraph : List EvidenceNode :=
  ((ImageClaim.openPremises (lcbPath .aarch64Linux) .conditionalStack).zipIdx 5).map
      (fun (p, id) => ⟨id, .external p, .openPremise p.name, []⟩) ++
    [⟨15, .finalImage, .kernelChecked claimEvidence, [0, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14]⟩]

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
      codec.hash .runtimeInput output.runtimeInput, claimEvidence, claimEvidence,
      codec.hash .assembly build.bodyAssembly, codec.hash .assembly build.runtimeAssembly,
      codec.hash .objectFile build.bodyObject, codec.hash .objectFile build.runtimeObject⟩,
    build.linkInputs.map (codec.hash .linkInput),
    profile.tools.map fun pin => ⟨pin, codec.hash .tool ((trace.resolve pin).getD .empty)⟩,
    certificateGraph, lcbClaim⟩

/-- The receipt: the certificate, the build's linked image (no note), and the conditional-stack
image-validated binding with its graph. -/
def receiptOf (evidence : Digest .evidence → Prop → Prop) (profile : ImageTheorem.Profile)
    (trace : Native.Trace) (input : Stages.Input) (bir : RegistryBIR (Premises.RegistryLCBProfile profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)) : Receipt :=
  let codec := receiptCodec evidence
  let c := preLinkOf evidence profile trace input bir output
  ⟨codec.version, codec.hash .executable trace.lcbBuild.image, none, c,
    codec.hash .preLinkCertificate (codec.certificate c),
    .imageValidated .conditionalStack claimEvidence, receiptGraph,
    factsFromEvidence (certificateGraph ++ receiptGraph),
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
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile profile)) :
    ReceiptGraphChecks (receiptOf evidence profile trace input bir output) := by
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
    (c : Driver.Carriers slice0 lcbProfile) : Prop :=
  RegistryReceiptChecks (sel := lcbSelection evidence) (receiptContext trace (receiptProfile plan).tools)
    references trace.tools noNote input none (receiptOf evidence (receiptProfile plan) trace input c.bir c.output)
    c.bir c.output trace.lcbBuild trace.lcbBuild.image

/-- The replay of the receipt's image-validated binding over the build's linked image. -/
abbrev ReplayOf (evidence : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (plan : Native.Plan) (trace : Native.Trace) (input : Stages.Input) : Prop :=
  ImageBindingReplays (receiptCodec evidence) references slice0 input
    (receiptProfile plan) trace.lcbBuild.image (.imageValidated .conditionalStack claimEvidence)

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
    (planned : Native.lcbPlan p cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ()) :
    ChecksOf evidence references plan trace input c ↔ ReplayOf evidence references plan trace input := by
  refine ⟨fun checks => checks.2.2.2.2.2.2.2.2, fun replay => ?_⟩
  have handoffs := Native.lcb_handoffs (profile := productionProfile) planned accepted
  have resolves := pins_resolve (profile := productionProfile) planned accepted
  refine ⟨⟨rfl, rfl, rfl, rfl, rfl⟩,
    ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
    ⟨⟨?_, ?_⟩, rfl, handoffs⟩, ⟨rfl, rfl⟩,
    receiptGraph_checks evidence rfl trace input c.bir c.output, ⟨c, ran, rfl, rfl⟩,
    projectMatches_standalone, rfl, replay⟩
  · simp [receiptOf, preLinkOf, List.map_map, Function.comp_def]
  · intro pin member
    simp only [receiptOf, preLinkOf, List.mem_map] at member
    obtain ⟨invocation, listed, rfl⟩ := member
    obtain ⟨bytes, resolved⟩ := resolves invocation listed
    exact ⟨bytes, resolved, by simp only [resolved, Option.getD_some]; rfl⟩

/-! ## The receipt checker -/

/-- Why `checkReceipt` refuses. -/
inductive Refusal where
  | run
  | plan
  | trace (reason : Native.Reason)
  | replay
  deriving Repr

/-- **The receipt checker** of the traced LCB build of `input` under `policy` in `cwd`: the
registered checked run of the input at the production profile succeeds, the native planner plans its
output, the plan accepts the trace (`Native.check`), and the binding's replay over the linked image
is accepted (`ImageReplay.replayCheck`) at the receipt's profile. -/
def checkReceipt (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) : Except Refusal Unit :=
  match Driver.carriers (Driver.production lcbProfile) .checked input.stageSource with
  | .error _ => .error .run
  | .ok c =>
    match Native.lcbPlan policy cwd c.output with
    | .error _ => .error .plan
    | .ok plan =>
      match Native.check plan trace with
      | .error reason => .error (.trace reason)
      | .ok () =>
        if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then .ok ()
        else .error .replay

/-- **The checker past its first three steps.** On an input whose registered run is `c`, a plan of
its output and a trace the plan accepts, `checkReceipt` is the replay check of the trace's image. -/
theorem checkReceipt_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ()) :
    checkReceipt policy cwd input trace =
      if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then .ok ()
      else .error .replay := by
  simp only [checkReceipt, ran, planned, accepted]

/-- **The receipt checker is sound.** For every input, policy, stage directory and trace it
accepts, the registered checked run of the input succeeds, its output's native plan accepts the
trace, and the receipt of the traced build passes the selected checks under the verifier's
reference registry and the sound evidence reader: the claim and codec the certificate selects are
the checked Slice 0 LCB instance's, and the binding replays the linked image's conditional-stack
claim over the program the registered frontend reads. -/
theorem checkReceipt_sound {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {trace : Native.Trace}
    (checked : checkReceipt policy cwd input trace = .ok ()) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        SelectedReceiptChecks (slice := slice0) (receiptClaims soundEvidence) .checked
          (receiptContext trace (receiptProfile plan).tools) nativeReference trace.tools noNote
          input none (receiptOf soundEvidence (receiptProfile plan) trace input c.bir c.output)
          c.bir c.output trace.lcbBuild trace.lcbBuild.image := by
  unfold checkReceipt at checked
  split at checked
  · cases checked
  · next c ran =>
    split at checked
    · cases checked
    · next plan planned =>
      split at checked
      · cases checked
      · next accepted =>
        split at checked
        · next replayed =>
          refine ⟨c, ran, plan, planned, accepted, lcbSelection soundEvidence, rfl, ?_⟩
          exact (checks_iff_replay soundEvidence nativeReference input ran planned accepted).mpr
            (ImageReplay.replayCheck_sound replayed fun _ h => h)
        · cases checked

end Concrete.NativeImage.Receipt
