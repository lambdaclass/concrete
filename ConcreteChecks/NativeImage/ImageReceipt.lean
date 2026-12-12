import ConcreteChecks.NativeImage.ImageClaims
import Concrete.Native.Handoff

/-!
# The image-validated receipt of a production aarch64-linux build (R-0754, milestone 2)

The receipt of `concrete build`'s LCB build of `tests/slice0/answer.con` on aarch64-linux passes
the selected receipt checks (`Certificate.SelectedReceiptChecks`), with its image-validated binding
replayed through the production registry, for every build the native runner performs:

- the registered run is the checked LCB run of `answerInput` at the production profile
  (`ImageClaims.productionProfile`, aarch64-linux with `concrete build`'s bounds), evaluated by the
  kernel (`answerRun`), with the in-process body assembly;
- the build is the one an accepted trace of the native plan of that run records
  (`Native.lcbPlan`, `Native.check`, `Native.Trace.lcbBuild`): its handoff is `Native.lcb_handoffs`
  at the plan's profile, the production profile with the plan's tool pins (`Native.Plan.profile`),
  and its tool runs and executable resolution are the trace's (`Native.Trace.tools`,
  `Native.Trace.resolve`). Its linked image is the committed aarch64-linux image
  (`tests/golden/native_image/aarch64-linux/answer-lcb.exe`, `ImageClaims.answerLcbFile`): the
  census (`scripts/checks/compiler/native_image_census.lean`) requires the image the runner links
  for this run to be byte-identical to it;
- the binding's claim is the conditional-stack claim of that image (`ImageClaims.answerLcb_claim`),
  from the certificate the image's bytes determine (`Arm64Check.certificateOf`, which `certify`
  produces and `check` accepts), replayed through `nativeReference` over the program the registered
  frontend reads;
- the codec's evidence reader accepts a proposition only if it holds (`receiptCodec`).

`checks_iff_replay` reduces the checks of every such receipt to its binding's replay: every
other conjunct holds for every accepted trace, whatever image it links. So each control below
changes one thing and is refused by the replay alone:

- `answerReceipt_selected`: the positive receipt;
- `otherSource_refused`: the `trap` source in place of the `answer` source;
- `trapImage_refused`: a trace linking the `trap` LCB image in place of the `answer` image;
- `undemanded_refused`: a trace linking an image whose bytes determine no stack demand (the planted
  `svc` image, `CheckWitnesses.svc_no_demand`);
- `unregistered_refused`: a registry with no reference for aarch64-linux;
- `refusedEvidence_refused`: an evidence reader that accepts nothing.

**What is not the production route.** No trace is in the kernel: the positive receipt holds for every
accepted trace whose image is the committed one, and that the runner produces such a trace is the
census's and `P_build_orchestration`'s. The canonical codec (its encoders, digests and evidence
format) does not exist yet (ISS-0160); `receiptCodec`'s hash is the identity and its encoders are
`Repr` renderings and constants, so only its evidence reader is constrained. The replay context's
compiler and spec bytes and the certificate's checked frontend, BIR, adapter and profile evidence
are placeholders (ISS-0157).
-/

namespace ConcreteChecks.NativeImage.ImageReceipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.NativeImage Concrete.NativeImage.Arm64Claim
open ConcreteChecks.NativeImage.ImageClaims
open ConcreteSpec.StageInterface

/-! ## The run, the codec and the selection -/

/-- The LCB profile the production image profile selects. -/
abbrev lcbProfile : Interfaces.Profile := Premises.RegistryLCBProfile productionProfile

/-- The registered checked LCB run of `answerInput` at the production profile, as the kernel
evaluates it (at the profile's fields, which are `lcbProfile`'s). The body's in-process assembly is
the native plan's (`Native.lcbPlan_ok`), not evaluated here. -/
theorem answerRun :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c :=
  have evaluated : Driver.KernelEval.carriersTest (Driver.production ⟨.lcb, .aarch64Linux,
      Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork⟩)
      .checked answerInput.stageSource (fun _ => true) = true := by
    unfold answerInput; decide +kernel
  have ⟨c, ran, _⟩ := Driver.KernelEval.carriers_of_test evaluated
  ⟨c, ran⟩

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
    (c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile) : Prop :=
  RegistryReceiptChecks (sel := lcbSelection evidence) (receiptContext trace (receiptProfile plan).tools)
    references trace.tools noNote input none (receiptOf evidence (receiptProfile plan) trace input c.bir c.output)
    c.bir c.output trace.lcbBuild trace.lcbBuild.image

/-- The replay of the receipt's image-validated binding over the build's linked image. -/
abbrev ReplayOf (evidence : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (plan : Native.Plan) (trace : Native.Trace) (input : Stages.Input) : Prop :=
  ImageBindingReplays (receiptCodec evidence) references ConcreteSpec.StageInterface.slice0 input
    (receiptProfile plan) trace.lcbBuild.image (.imageValidated .conditionalStack claimEvidence)

/-- **The receipt checks of a traced build reduce to its binding's replay.** For every registered
checked LCB run of an input at the production profile, every plan the native planner makes of its
output and every trace the plan accepts, the receipt of the traced build passes every conjunct of
`RegistryReceiptChecks` other than the replay: its envelopes, its tool pins and handoff
(`Native.lcb_handoffs`), its note, its evidence graph, its run binding and its project. -/
theorem checks_iff_replay (evidence : Digest .evidence → Prop → Prop)
    (references : NativeReferenceRegistry) {p : NativePolicy.Policy} {cwd : System.FilePath}
    {plan : Native.Plan} {trace : Native.Trace} (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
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


/-! ## The positive receipt -/

/-- The replay of the conditional-stack claim of the `answer` LCB image over `answerInput`'s
program at the profile of every plan (the production profile with the plan's pins). -/
theorem answer_replays (plan : Native.Plan) :
    ImageClaim.conditionalStack.Replays nativeReference (receiptProfile plan) answerInput.project
      answerProgram answerLcbFile :=
  ⟨_, registered, fun views => answerLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) views
    (by change CheckWitnesses.answerLcbCert.window ≤ productionProfile.maxImageStackBytes; decide)⟩

/-- **The receipt of the production build of `answer.con` passes the selected checks.** The
registered checked LCB run of `answerInput` at the production profile succeeds (`answerRun`), and
for every plan the native planner makes of its output and every trace the plan accepts whose linked
image is the committed aarch64-linux `answer` LCB image, the receipt of the traced build passes the
selected checks under the production registry and the sound evidence reader: the claim and codec
the certificate selects are the checked Slice 0 LCB instance's, and the binding replays the image's
conditional-stack claim (`answer_replays`) over the program the registered frontend reads. -/
theorem answerReceipt_selected :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked answerInput.stageSource = .ok c ∧
      ∀ {p : NativePolicy.Policy} {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace},
        Native.lcbPlan p cwd c.output = .ok plan → Native.check plan trace = .ok () →
        trace.lcbBuild.image = answerLcbFile →
        SelectedReceiptChecks (slice := ConcreteSpec.StageInterface.slice0) (receiptClaims soundEvidence)
          .checked (receiptContext trace (receiptProfile plan).tools) nativeReference trace.tools noNote
          answerInput none (receiptOf soundEvidence (receiptProfile plan) trace answerInput c.bir c.output)
          c.bir c.output trace.lcbBuild trace.lcbBuild.image := by
  obtain ⟨c, ran⟩ := answerRun
  refine ⟨c, ran, fun {p cwd plan trace} planned accepted linked => ⟨lcbSelection soundEvidence, rfl, ?_⟩⟩
  refine (checks_iff_replay soundEvidence nativeReference answerInput ran planned accepted).mpr ?_
  rw [ReplayOf, linked]
  exact ⟨rfl, _, answer_source, answer_replays plan, answer_replays plan⟩


/-! ## Single-change controls

Each control changes one thing in `answerReceipt_selected` and is refused by the replay conjunct
alone: the source, the linked image, the registry or the evidence reader. The image controls hold
for every trace, accepted or not, whose image is the changed one. -/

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

/-- **No image claims both sources.** No image has conditional-stack claims over both the `answer`
and the `trap` programs: their source observations differ (`answer_not_trap`). -/
theorem answer_trap_exclusive {profile : ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux}
    {n : Models profile aarch64} {exe : ByteArray}
    (answer : ImageClaim.conditionalStack.proposition n answerInput.project answerProgram exe)
    (trap : ImageClaim.conditionalStack.proposition n trapInput.project trapProgram exe) : False := by
  obtain ⟨o, ha, hb⟩ := shared_observation (a := (answerInput.project, answerProgram))
    (b := (trapInput.project, trapProgram)) answer trap
  have toAnswer := ConcreteSpec.Slice0Source.observes_iff.mp ha
  have toTrap := ConcreteSpec.Slice0Source.observes_iff.mp hb
  have answerIs := Option.some.inj
    ((ConcreteSpec.Slice0Source.observes_iff.mp answer_observes).symm.trans toAnswer)
  have trapIs := Option.some.inj
    ((ConcreteSpec.Slice0Source.observes_iff.mp trap_observes).symm.trans toTrap)
  exact answer_not_trap (answerIs.trans trapIs.symm ▸ answer_reads)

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

/-- **Wrong source.** The receipt of a build of the `trap` source whose linked image is the `answer`
LCB image is refused, for every run, plan and trace: the image's claim over the `trap` program would
make the `answer` and `trap` observations one (`answer_trap_exclusive`). -/
theorem otherSource_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    (linked : trace.lcbBuild.image = answerLcbFile) :
    ¬ ChecksOf soundEvidence nativeReference plan trace trapInput c := by
  intro checks
  have replay : ReplayOf soundEvidence nativeReference plan trace trapInput := checks.2.2.2.2.2.2.2.2
  rw [ReplayOf, linked] at replay
  exact answer_trap_exclusive
    (answerLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
      (by change CheckWitnesses.answerLcbCert.window ≤ productionProfile.maxImageStackBytes; decide))
    (claim_of_replay rfl trap_source replay)

/-- **Wrong image.** The receipt of a build of the `answer` source whose linked image is the `trap`
LCB image is refused, for every run, plan and trace: that image's claim is over the `trap` program
(`trapLcb_claim`). -/
theorem trapImage_refused {plan : Native.Plan} {trace : Native.Trace}
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbProfile}
    (linked : trace.lcbBuild.image = trapLcbFile) :
    ¬ ChecksOf soundEvidence nativeReference plan trace answerInput c := by
  intro checks
  have replay : ReplayOf soundEvidence nativeReference plan trace answerInput := checks.2.2.2.2.2.2.2.2
  rw [ReplayOf, linked] at replay
  exact answer_trap_exclusive (claim_of_replay rfl answer_source replay)
    (trapLcb_claim (profile := receiptProfile plan) (aarch64 := rfl) (anyViews _ rfl)
      (by change CheckWitnesses.trapLcbCert.window ≤ productionProfile.maxImageStackBytes; decide))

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
