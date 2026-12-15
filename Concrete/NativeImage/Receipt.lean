import Concrete.NativeImage.ReturnCheck
import Concrete.Native.Handoff
import Concrete.Evidence.Produce

/-!
# The image-validated receipt of a traced aarch64-linux LCB build (R-0754, milestones 2 and 3)

The receipt of a checked Slice 0 LCB build on aarch64-linux whose binding is image-validated, its
producer (`issue`) and its checker (`checkReceipt`). `scripts/checks/compiler/native_image_census.lean`
runs both on the native runner's accepted builds of `tests/slice0/answer.con` and `zero.con`: the
producer issues each build's receipt file and evidence, and the checker consumes them (and, as
controls, a stale receipt, corrupted evidence and traces with another linked image;
`ConcreteChecks.NativeImage.ImageReceipt`):

- the registered run is the checked LCB run of the input at the production profile
  (`productionProfile`, aarch64-linux with `concrete build`'s bounds);
- the build is the one a trace of the native plan of that run records (`Native.lcbPlan`,
  `Native.check`, `Native.Trace.lcbBuild`), accepted by the plan (`traced`); its handoff is
  `Native.lcb_handoffs` at the plan's profile (the production profile with the plan's tool pins,
  `Native.Plan.profile`), and its tool runs and executable resolution are the trace's
  (`Native.Trace.tools`, `Native.Trace.resolve`);
- **the record** is the library's (`Evidence.Records`, `Records.receiptFile`): the driver-attested
  receipt the library's LCB producer records for the build (`Evidence.Produce.lcbRecord`, every
  digest `Evidence.Digest.sha`), with its image binding made image-validated (`validated`): the
  conditional-stack claim, its open premises and their graph (`Evidence.Produce.graphOf`);
- **the evidence** is the certificate the linked image's bytes determine
  (`Arm64Check.certificateOf`), and the binding's evidence digest is the digest of that certificate's
  bytes (`evidenceOf`). The image's evidence reader (`imageEvidence`) accepts a digest for a
  proposition only if the proposition holds and the digest is that of the certificate the image's
  bytes determine, which `check` accepts: a binding with another digest does not replay;
- the binding replays the conditional-stack claim of the build's linked image through
  `nativeReference` over the program the registered frontend reads, as `ImageReplay.replayCheck`
  decides;
- **the return words** (milestone 3, plan step 6): the linked image passes the O-IW checks against
  the registered output (`ReturnCheck.wordsCheck`: the table and reach check `ReturnCheck.returnCheck`
  against the output's runtime input, and the simulation check `ReturnCheck.simulateCheck` against
  its body).

`checkReceipt policy cwd input trace file evidence` refuses, in order: the run, the plan, the trace;
`.evidence` unless `evidence` is the certificate the image's bytes determine; `.returnWords` unless
the O-IW checks accept the image against the run's output; `.replay` unless the replay check accepts; `.digest` if a payload of the receipt is outside SHA-256's domain; `.receipt`
unless `file` is the encoding of the receipt the build and that evidence determine (`receiptFor`);
`.limits` unless that file is within the record limits (`Records.within`). `checks_iff_replay`
reduces the checks of every such receipt to its binding's replay: every other conjunct holds for
every accepted trace, whatever image it links. `checkReceipt_sound` gives, for every input, policy,
stage directory, trace, file and evidence it accepts, that the file decodes within the record limits
to the build's receipt, which passes the selected receipt checks with the binding's replay
(`Certificate.SelectedValidatedReceiptChecks`)
under the image's evidence reader, and that the O-IW checks accept the image. `checkReceipt_issue`:
the checker accepts what the producer issues exactly when the O-IW checks and the replay check do.
`checkReceipt_returnWords`: the image of every build the checker accepts satisfies O-IW for the
output of its input's registered checked run (`Arm64Claim.ImageReturnWords`) under the registered
aarch64-linux policy; the premise catalog pairs it with `RouteReturnWords`.

**What is not the production route.** The evidence's bytes are its certificate's `Repr` rendering
(`certificateBytes`), not a canonical encoding of the certificate, and the evidence passes between
producer and checker as a Lean value. The replay environment's compiler and specification bytes are
fixed placeholders (`compilerBytes`, `specBytes`): `concrete build` does not issue this receipt.
That a trace records what the operating system ran is `P_build_orchestration`.
-/

namespace Concrete.NativeImage.Receipt

open Concrete Concrete.ImageTheorem Concrete.Certificate
open Concrete.Evidence (Digest)
open Concrete.Evidence.Replay (Environment NativeDigests BuildInputs IdentityOf ReadsBuild)
open ConcreteSpec.StageInterface

/-! ## The profile, the evidence and the selection -/

/-- The production image profile on aarch64-linux: `concrete build`'s image stack bound
(`Driver.productionImageStackBytes`, 8 MiB), BIR slot bound and default SSA work limit. The tool
invocations do not enter the claim. -/
def productionProfile : ImageTheorem.Profile :=
  ⟨.aarch64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

/-- The LCB profile the production image profile selects. -/
abbrev lcbProfile : Interfaces.Profile := Premises.RegistryLCBProfile productionProfile

/-- **The evidence's bytes**: the certificate's `Repr` rendering. -/
def certificateBytes (cert : Arm64Check.Certificate) : List UInt8 := (reprStr cert).toUTF8.data.toList

/-- **The evidence digest of a certificate**: the digest of its bytes, if SHA-256 accepts them. -/
def evidenceOf (cert : Arm64Check.Certificate) : Option (Digest .evidence) :=
  Digest.shaList .evidence (certificateBytes cert)

/-- **The image's evidence reader**: evidence `d` for `p` is accepted when `p` holds and `d` is the
digest (`evidenceOf`) of the certificate the bytes of `file` determine (`Arm64Check.certificateOf`),
which `check` accepts. -/
def imageEvidence (file : ByteArray) : Digest .evidence → Prop → Prop := fun d p =>
  p ∧ ∃ cert, Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray file) = some cert ∧
    Arm64Check.check (Elf64.LEBytes.ofByteArray file) cert = true ∧ evidenceOf cert = some d

/-- The Slice 0 claim registration over the image's evidence reader. -/
def imageClaims (file : ByteArray) : ClaimRegistry := slice0Claims ⟨imageEvidence file⟩

/-- The checked Slice 0 LCB key. -/
abbrev lcbKey : Driver.InstanceKey := ⟨slice0, .lcb, .checked⟩

/-- The claim a checked Slice 0 LCB build records, in the library's record format. -/
abbrev lcbClaim : Driver.ClaimId := Driver.slice0Claim Evidence.Records.format lcbKey

/-- The selection of the checked Slice 0 LCB instance under the image's evidence reader. -/
def lcbSelection (file : ByteArray) {p : Driver.ProfileFor .lcb} : ClaimSelection lcbKey p :=
  ⟨Driver.slice0Instance .lcb .checked, lcbClaim, ⟨imageEvidence file⟩⟩

/-! ## The receipt of a traced build -/

/-- The replay environment's compiler bytes: a fixed placeholder. -/
def compilerBytes : ByteArray := "concrete".toUTF8

/-- The replay environment's specification bytes: a fixed placeholder. -/
def specBytes : ByteArray := "concrete spec".toUTF8

/-- The tool pins a certificate records: each pin with the digest of the executable the trace
resolves it to; `none` if a pin does not resolve or its executable has no digest. -/
def pinsOf (trace : Native.Trace) (pins : List ToolInvocation) : Option (List PinnedInvocation) :=
  pins.mapM fun pin => (trace.resolve pin).bind fun bytes => (Digest.sha .tool bytes).map (⟨pin, ·⟩)

/-- The replay commands of the recorded pins: one per pin, in the stage directory. -/
def commandsOf (tools : List PinnedInvocation) : List ReplayCommand := tools.map (⟨·, "."⟩)

/-- The replay context: the placeholder compiler and specification bytes, the trace's executable
resolution, one replay command per recorded pin, and the build-orchestration trust. -/
def receiptContext (trace : Native.Trace) (tools : List PinnedInvocation) : ReplayContext :=
  ⟨compilerBytes, specBytes, trace.resolve, commandsOf tools, ["P_build_orchestration"]⟩

/-- The replay environment the context identifies: the digests of its compiler and specification
bytes, its replay commands and its trust list. -/
def environment (tools : List PinnedInvocation) : Option Environment := do
  let compiler ← Digest.sha .compiler compilerBytes
  let spec ← Digest.sha .spec specBytes
  pure ⟨compiler, spec, commandsOf tools, ["P_build_orchestration"]⟩

/-- The digests of the native files of a build: its objects, its link inputs and its image. -/
def nativeDigests (build : Premises.RegistryLCBBuild) : Option NativeDigests := do
  let bodyObject ← Digest.sha .objectFile build.bodyObject
  let runtimeObject ← Digest.sha .objectFile build.runtimeObject
  let linkInputs ← build.linkInputs.mapM (Digest.sha .linkInput)
  let executable ← Digest.sha .executable build.image
  pure ⟨bodyObject, runtimeObject, linkInputs, executable⟩

/-- The inputs of the library's LCB producer for a build of `input` at the checked Slice 0 key on
aarch64-linux, in single-file mode: the build's assemblies, the environment and the native digests. -/
def buildInputs (input : Stages.Input) (build : Premises.RegistryLCBBuild) (env : Environment)
    (native : NativeDigests) : BuildInputs :=
  ⟨⟨slice0, .checked, .aarch64Linux, input, none, build.runtimeAssembly, env, native⟩, build.bodyAssembly⟩

/-- **The image-validated layer** of a receipt by the evidence `d`: the conditional-stack binding,
its open premises on the certificate's lowering path, their graph with the final image
kernel-checked by `d` (`Evidence.Produce.graphOf`, numbered after the certificate's nodes), and
the facts of the combined graph. -/
def validated (d : Digest .evidence) (r : Receipt) : Receipt :=
  let premises := ImageClaim.openPremises r.certificate.loweringPath .conditionalStack
  let graph := Evidence.Produce.graphOf r.certificate.evidenceGraph.length premises (.kernelChecked d)
  { r with
    binding := .imageValidated .conditionalStack d
    evidenceGraph := graph
    facts := factsFromEvidence (r.certificate.evidenceGraph ++ graph)
    openPremises := premises }

/-- The profile the receipt of a build planned as `plan` records: the production profile with the
plan's tool pins. -/
abbrev receiptProfile (plan : Native.Plan) : ImageTheorem.Profile := plan.profile productionProfile

/-- **The receipt of the traced build** with run `c` and plan `plan`, by the evidence `cert`: the
library's LCB record of the build (`Evidence.Produce.lcbRecord`) at the receipt profile, with the
trace's pins, made image-validated by `cert`'s digest; `none` if a payload is outside SHA-256's
domain or a pin does not resolve. -/
def receiptFor (trace : Native.Trace) (input : Stages.Input) (c : Driver.Carriers slice0 lcbProfile)
    (plan : Native.Plan) (cert : Arm64Check.Certificate) : Option Receipt := do
  let tools ← pinsOf trace (receiptProfile plan).tools
  let env ← environment tools
  let native ← nativeDigests trace.lcbBuild
  let d ← evidenceOf cert
  let r ← Evidence.Produce.lcbRecord (buildInputs input trace.lcbBuild env native) lcbClaim
    (receiptProfile plan) tools c.bir c.output (ssaFieldsOf (Driver.production lcbProfile) c)
  pure (validated d r)

/-- The note format of an executable without a note: the published executable is the linked
image, and nothing is inserted. -/
def noNote : NoteFormat where
  read _ note := note = none
  insertNonLoaded _ _ _ := False

/-! ## What the receipt records -/

/-- What `pinsOf` records: the pins themselves, each with the digest of the executable the trace
resolves it to. -/
theorem pinsOf_spec {trace : Native.Trace} :
    ∀ {pins : List ToolInvocation} {tools : List PinnedInvocation}, pinsOf trace pins = some tools →
      tools.map (·.invocation) = pins ∧
      ∀ pin ∈ tools, ∃ bytes, trace.resolve pin.invocation = some bytes ∧
        Digest.sha .tool bytes = some pin.binary
  | [], tools, h => by
    simp only [pinsOf, List.mapM_nil, Option.pure_def, Option.some.injEq] at h
    subst h
    exact ⟨rfl, fun _ h => nomatch h⟩
  | pin :: pins, tools, h => by
    simp only [pinsOf, List.mapM_cons, Option.pure_def, Option.bind_eq_bind, Option.bind_eq_some_iff,
      Option.some.injEq] at h
    obtain ⟨p, hp, rest, hrest, rfl⟩ := h
    obtain ⟨bytes, resolved, hp⟩ := hp
    obtain ⟨d, hashed, rfl⟩ := Option.map_eq_some_iff.mp hp
    obtain ⟨names, digests⟩ := pinsOf_spec (pins := pins) hrest
    refine ⟨by simp [names], ?_⟩
    intro q member
    rcases List.mem_cons.mp member with rfl | member
    · exact ⟨bytes, resolved, hashed⟩
    · exact digests q member

/-- What `environment` records: the digests of the placeholder bytes, and the replay context's
commands and trust list, so the context identifies it (`Evidence.Replay.IdentityOf`). -/
theorem environment_identity {trace : Native.Trace} {tools : List PinnedInvocation} {env : Environment}
    (h : environment tools = some env) : IdentityOf (receiptContext trace tools) env := by
  simp only [environment, Option.pure_def, Option.bind_eq_bind, Option.bind_eq_some_iff,
    Option.some.injEq] at h
  obtain ⟨compiler, hc, spec, hs, rfl⟩ := h
  exact ⟨hc, hs, rfl, rfl⟩

/-- What `nativeDigests` records: the digests of the build's objects, link inputs and image, so
reading the build's files gives them (`Evidence.Replay.ReadsBuild`). -/
theorem nativeDigests_reads {input : Stages.Input} {build : Premises.RegistryLCBBuild} {env : Environment}
    {native : NativeDigests} (h : nativeDigests build = some native) :
    ReadsBuild (buildInputs input build env native) build build.image ∧
      build.linkInputs.mapM (Digest.sha .linkInput) = some native.linkInputs := by
  simp only [nativeDigests, Option.pure_def, Option.bind_eq_bind, Option.bind_eq_some_iff,
    Option.some.injEq] at h
  obtain ⟨b, hb, r, hr, l, hl, e, he, rfl⟩ := h
  exact ⟨⟨rfl, rfl, hb, hr, he⟩, hl⟩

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

/-- The certificate graph the producer records of a Slice 0 run is empty: the run has no SSA-pass
fields (`ssaFieldsOf_other`). -/
theorem certificateGraph_empty (c : Driver.Carriers slice0 lcbProfile) :
    Evidence.Produce.ssaGraph (ssaFieldsOf (Driver.production lcbProfile) c) = [] := by
  rw [ssaFieldsOf_other c (by decide)]
  rfl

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
  · change SSAPassAdmitted _ (Evidence.Produce.graphOf _ _ (.kernelChecked d))
    exact Evidence.Produce.graphOf_admitted _ _ _ rfl

/-- What `receiptFor` records: the image-validated layer, by the evidence's digest, of the library's
LCB record of the build under the recorded pins, environment and native digests. -/
theorem receiptFor_spec {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    ∃ tools env native d r₀, pinsOf trace (receiptProfile plan).tools = some tools ∧
      environment tools = some env ∧ nativeDigests trace.lcbBuild = some native ∧
      evidenceOf cert = some d ∧
      Evidence.Produce.lcbRecord (buildInputs input trace.lcbBuild env native) lcbClaim
        (receiptProfile plan) tools c.bir c.output (ssaFieldsOf (Driver.production lcbProfile) c) =
          some r₀ ∧ r = validated d r₀ := by
  simp only [receiptFor, Option.pure_def, Option.bind_eq_bind, Option.bind_eq_some_iff,
    Option.some.injEq] at recorded
  obtain ⟨tools, ht, env, he, native, hn, d, hd, r₀, hr, rfl⟩ := recorded
  exact ⟨tools, env, native, d, r₀, ht, he, hn, hd, hr, rfl⟩

/-- The receipt checks of the traced build of `input`'s registered run for the receipt `r`, with
the build's linked image published unchanged, at the receipt's recorded profile (the plan's). -/
def ChecksOf (references : NativeReferenceRegistry) (plan : Native.Plan) (trace : Native.Trace)
    (input : Stages.Input) (c : Driver.Carriers slice0 lcbProfile) (r : Receipt) : Prop :=
  ∃ same : r.certificate.profile = receiptProfile plan,
    ValidatedReceiptChecks (sel := lcbSelection trace.lcbBuild.image)
      (receiptContext trace r.certificate.tools) references trace.tools noNote input none r
      (same ▸ c.bir) (same ▸ c.output) trace.lcbBuild trace.lcbBuild.image

/-- The replay of the receipt's image binding over the build's linked image, under the image's
evidence reader. -/
def ReplayOf (references : NativeReferenceRegistry) (plan : Native.Plan) (trace : Native.Trace)
    (input : Stages.Input) (r : Receipt) : Prop :=
  ImageBindingReplays (imageEvidence trace.lcbBuild.image) references slice0 input (receiptProfile plan)
    trace.lcbBuild.image r.binding

/-- A recorded receipt's certificate records the checked Slice 0 LCB claim and the receipt profile. -/
theorem receiptFor_certificate {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    r.certificate.claim = lcbClaim ∧ r.certificate.profile = receiptProfile plan := by
  obtain ⟨_, _, _, _, r₀, _, _, _, _, hr₀, rfl⟩ := receiptFor_spec recorded
  exact Evidence.Produce.lcbRecord_certificate (r := r₀) hr₀

/-- The image-validated layer keeps the receipt's envelope. -/
theorem validated_envelope {env : Environment} {executable : Digest .executable} {d : Digest .evidence}
    {r : Receipt} :
    Evidence.Replay.EnvelopeChecks env executable (validated d r) ↔
      Evidence.Replay.EnvelopeChecks env executable r := Iff.rfl

/-- The image-validated layer keeps the receipt's note. -/
theorem validated_note {d : Digest .evidence} {r : Receipt} {backend : Interfaces.BackendKind} :
    Evidence.Replay.NoteDigestChecks (validated d r) backend ↔ Evidence.Replay.NoteDigestChecks r backend :=
  Iff.rfl

/-- The binding of a receipt `receiptFor` records: the conditional-stack claim by the evidence's
digest. -/
theorem receiptFor_binding {trace : Native.Trace} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {cert : Arm64Check.Certificate}
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    ∃ d, evidenceOf cert = some d ∧ r.binding = .imageValidated .conditionalStack d := by
  obtain ⟨_, _, _, d, _, _, _, _, hd, _, rfl⟩ := receiptFor_spec recorded
  exact ⟨d, hd, rfl⟩

/-- The checks of a receipt include its binding's replay. -/
theorem ChecksOf.replayOf {references : NativeReferenceRegistry} {plan : Native.Plan}
    {trace : Native.Trace} {input : Stages.Input} {c : Driver.Carriers slice0 lcbProfile} {r : Receipt}
    (checks : ChecksOf references plan trace input c r) : ReplayOf references plan trace input r := by
  obtain ⟨same, checks⟩ := checks
  have replay := checks.2
  rw [same] at replay
  exact replay

/-- **The receipt checks of a traced build reduce to its binding's replay.** For every registered
checked LCB run of an input at the production profile, every plan the native planner makes of its
output, every trace the plan accepts and every certificate, the receipt `receiptFor` records passes
every conjunct of `ValidatedReceiptChecks` other than the replay: its envelopes, its tool pins and
handoff (`Native.lcb_handoffs`), its note, its evidence graph, its run binding, its project and its
stack bound. -/
theorem checks_iff_replay (references : NativeReferenceRegistry) {p : NativePolicy.Policy}
    {cwd : System.FilePath} {plan : Native.Plan} {trace : Native.Trace} (input : Stages.Input)
    {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan p cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate} {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) :
    ChecksOf references plan trace input c r ↔ ReplayOf references plan trace input r := by
  obtain ⟨tools, env, native, d, r₀, htools, henv, hnative, -, hr₀, rfl⟩ := receiptFor_spec recorded
  obtain ⟨c₀, cd, certified, hcd, rfl⟩ := Evidence.Produce.lcbRecord_spec hr₀
  obtain ⟨w, stack, id, birDigest, inputs, hmanifest, identity, hbir, hinputs, rfl⟩ :=
    Evidence.Produce.lcbCertificate_spec certified
  refine ⟨ChecksOf.replayOf, fun replay => ⟨rfl, ?_⟩⟩
  obtain ⟨names, digests⟩ := pinsOf_spec htools
  -- The production profile with its pins: `productionProfile`'s bounds, the pins `pinsOf` read of
  -- the plan's invocations, and the plan's roles (`Native.lcbPlan_roles`).
  have production : ProductionProfile lcbRoles (receiptProfile plan) tools :=
    ⟨rfl, rfl, names, Native.lcbPlan_roles planned⟩
  have checks₀ := (Evidence.Produce.lcbRecord_checks rfl rfl hr₀).mpr
    ⟨(Evidence.Produce.receiptOf_envelope hcd).mpr rfl, production⟩
  obtain ⟨envelope, -, -, -, project, ⟨-, stackFixed, -⟩, -, lowering, -, -, -, note⟩ := checks₀
  obtain ⟨reads, linked⟩ := nativeDigests_reads (input := input) (env := env) hnative
  have handoffs := Native.lcb_handoffs (profile := productionProfile) planned accepted
  refine ⟨Evidence.Replay.registryReceiptChecks_of (i := buildInputs input trace.lcbBuild env native)
    (sel := lcbSelection trace.lcbBuild.image) (format := noNote) (validated_envelope.mpr envelope)
    (validated_graph d (certificateGraph_empty c) rfl) identity project stackFixed lowering hbir hinputs
    (validated_note.mpr note) (validated_admission d (certificateGraph_empty c)) ⟨c, ran, rfl, rfl⟩ rfl
    (environment_identity henv) reads
    ⟨⟨names, digests⟩, linked, handoffs⟩ ⟨rfl, rfl⟩, replay⟩

/-! ## The producer and the checker -/

/-- Why `issue` or `checkReceipt` refuses. -/
inductive Refusal where
  | run
  | plan
  | trace (reason : Native.Reason)
  | evidence
  | returnWords
  | replay
  | digest
  | receipt
  | limits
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

/-- **The receipt producer**: the receipt file of the traced build of `input` (`receiptFor`, in the
library's record encoding) and its evidence, the certificate the linked image's bytes determine
(`Arm64Check.certificateOf`); refused at the run, the plan or the trace like the checker, at the
evidence if the bytes determine no certificate, at the digest if a payload is outside SHA-256's
domain, and at the limits if the file is outside the record limits. -/
def issue (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) : Except Refusal (List UInt8 × Arm64Check.Certificate) :=
  match traced policy cwd input trace with
  | .error e => .error e
  | .ok (c, plan) =>
    match Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) with
    | none => .error .evidence
    | some cert =>
      match receiptFor trace input c plan cert with
      | none => .error .digest
      | some r =>
        if Evidence.Records.within (Evidence.Records.receiptFile.encode r) then
          .ok (Evidence.Records.receiptFile.encode r, cert)
        else .error .limits

/-- **The receipt checker** of the receipt file `file` and the evidence `evidence` of the traced LCB
build of `input` under `policy` in `cwd`: the traced build (`traced`: the run, the plan and the
trace); the evidence is the certificate the linked image's bytes determine; the binding's replay
over the linked image is accepted (`ImageReplay.replayCheck`) at the receipt's profile; the receipt
the build and the evidence determine (`receiptFor`) exists; `file` is its encoding; and the file is
within the record limits. -/
def checkReceipt (policy : NativePolicy.Policy) (cwd : System.FilePath) (input : Stages.Input)
    (trace : Native.Trace) (file : List UInt8) (evidence : Arm64Check.Certificate) : Except Refusal Unit :=
  match traced policy cwd input trace with
  | .error e => .error e
  | .ok (c, plan) =>
    if Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) ≠ some evidence then
      .error .evidence
    else if ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
        (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = false then
      .error .returnWords
    else if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image = false then
      .error .replay
    else
      match receiptFor trace input c plan evidence with
      | none => .error .digest
      | some r =>
        if file ≠ Evidence.Records.receiptFile.encode r then .error .receipt
        else if Evidence.Records.within file = false then .error .limits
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
output and a trace the plan accepts whose image's bytes determine the certificate `cert`, for which
the build's receipt is `r`, `checkReceipt` with the file `file` and the evidence `cert` refuses at
the return words unless the O-IW checks accept the image against `c`'s output, then at the replay
unless the replay check of the image accepts, and otherwise accepts exactly `r`'s encoding, when it
is within the record limits. -/
theorem checkReceipt_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert)
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r) (file : List UInt8) :
    checkReceipt policy cwd input trace file cert =
      if ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
          (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) then
        if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then
          if file = Evidence.Records.receiptFile.encode r then
            if Evidence.Records.within file then .ok () else .error .limits
          else .error .receipt
        else .error .replay
      else .error .returnWords := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [derived, ne_eq, not_true_eq_false, ↓reduceIte, recorded]
  cases ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
      (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) <;>
    cases ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image <;>
    by_cases same : file = Evidence.Records.receiptFile.encode r <;>
    cases Evidence.Records.within file <;> simp [same]

/-- **An image the O-IW checks refuse is refused at the return words.** On an input whose registered
run is `c`, a plan of its output and a trace the plan accepts whose image's bytes determine the
certificate `cert`, `checkReceipt` with `cert` refuses at the return words whatever the file, when
the O-IW checks (`ReturnCheck.wordsCheck`) refuse the image against `c`'s output. -/
theorem checkReceipt_returnWords_refused {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan}
    {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert)
    (refused : ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
      (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = false)
    (file : List UInt8) : checkReceipt policy cwd input trace file cert = .error .returnWords := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [derived, ne_eq, not_true_eq_false, ↓reduceIte, refused]

/-- **An image the replay check refuses is refused at the replay.** On an input whose registered run
is `c`, a plan of its output and a trace the plan accepts whose image's bytes determine the
certificate `cert` and the O-IW checks accept against `c`'s output, `checkReceipt` with `cert`
refuses at the replay whatever the file, when the replay check refuses the image. -/
theorem checkReceipt_replay {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert)
    (words : ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
      (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = true)
    (refused : ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image = false)
    (file : List UInt8) : checkReceipt policy cwd input trace file cert = .error .replay := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [derived, ne_eq, not_true_eq_false, ↓reduceIte, words, Bool.true_eq_false, refused]

/-- **Evidence the image does not determine is refused.** On an input whose registered run is `c`,
a plan of its output and a trace the plan accepts, `checkReceipt` with evidence other than the
certificate the image's bytes determine refuses at the evidence, whatever the file. -/
theorem checkReceipt_evidence {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan}
    {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {evidence : Arm64Check.Certificate}
    (other : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) ≠ some evidence)
    (file : List UInt8) : checkReceipt policy cwd input trace file evidence = .error .evidence := by
  unfold checkReceipt
  rw [traced_eq ran planned accepted]
  simp only [other, ne_eq, not_false_eq_true, ↓reduceIte]

/-- **The producer issues the build's receipt file and evidence.** On an input whose registered run
is `c`, a plan of its output and a trace the plan accepts whose image's bytes determine the
certificate `cert`, for which the build's receipt is `r` and its encoding is within the record
limits, `issue` gives that encoding and `cert`. -/
theorem issue_eq {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {c : Driver.Carriers slice0 lcbProfile} {plan : Native.Plan} {trace : Native.Trace}
    (ran : Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c)
    (planned : Native.lcbPlan policy cwd c.output = .ok plan) (accepted : Native.check plan trace = .ok ())
    {cert : Arm64Check.Certificate}
    (derived : Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some cert)
    {r : Receipt} (recorded : receiptFor trace input c plan cert = some r)
    (within : Evidence.Records.within (Evidence.Records.receiptFile.encode r) = true) :
    issue policy cwd input trace = .ok (Evidence.Records.receiptFile.encode r, cert) := by
  simp only [issue, traced_eq ran planned accepted, derived, recorded, within, ↓reduceIte]

/-- **The checker accepts what the producer issues exactly when the O-IW checks and the replay check
do.** -/
theorem checkReceipt_issue {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input}
    {trace : Native.Trace} {file : List UInt8} {cert : Arm64Check.Certificate}
    (issued : issue policy cwd input trace = .ok (file, cert)) :
    ∃ c plan, traced policy cwd input trace = .ok (c, plan) ∧
      checkReceipt policy cwd input trace file cert =
        if ReturnCheck.wordsCheck (c.output : Interfaces.LCBInput lcbProfile)
            (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) then
          if ImageReplay.replayCheck (receiptProfile plan) input trace.lcbBuild.image then .ok ()
          else .error .replay
        else .error .returnWords := by
  unfold issue at issued
  split at issued
  · cases issued
  · next c plan hc =>
    split at issued
    · cases issued
    · next cert' derived =>
      split at issued
      · cases issued
      · next r recorded =>
        split at issued
        · next within =>
          cases issued
          obtain ⟨ran, planned, accepted⟩ := traced_ok hc
          refine ⟨c, plan, hc, ?_⟩
          rw [checkReceipt_eq ran planned accepted derived recorded]
          simp only [↓reduceIte, within]
        · cases issued

/-- **The receipt checker is sound.** For every input, policy, stage directory, trace, file and
evidence it accepts: the registered checked run of the input succeeds, its output's native plan
accepts the trace, the evidence is the certificate the linked image's bytes determine and `check`
accepts it, the O-IW check accepts the linked image against the output's runtime input and the
simulation check against its body (the two acceptances `ReturnCheck.imageReturnWords` takes), and
the file decodes within the record limits to the receipt of the traced build by that evidence, which passes the selected checks under the verifier's reference registry and the
image's evidence reader at its recorded profile (the plan's): the claim and evidence reader the
certificate selects are the checked Slice 0 LCB instance's, and the binding, whose evidence digest
is the evidence's, replays the linked image's conditional-stack claim over the program the
registered frontend reads. -/
theorem checkReceipt_sound {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {trace : Native.Trace} {file : List UInt8} {evidence : Arm64Check.Certificate}
    (checked : checkReceipt policy cwd input trace file evidence = .ok ()) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        Arm64Check.certificateOf (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = some evidence ∧
        Arm64Check.check (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) evidence = true ∧
        ReturnCheck.returnCheck (c.output : Interfaces.LCBInput lcbProfile).runtimeInput
          (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = true ∧
        ReturnCheck.simulateCheck (c.output : Interfaces.LCBInput lcbProfile).body
          (Elf64.LEBytes.ofByteArray trace.lcbBuild.image) = true ∧
        ∃ r, Evidence.Records.receiptFile.readBounded Evidence.Records.within file = some r ∧
          receiptFor trace input c plan evidence = some r ∧
          ∃ same : r.certificate.profile = receiptProfile plan,
            SelectedValidatedReceiptChecks (slice := slice0) (imageClaims trace.lcbBuild.image) .checked
              (receiptContext trace r.certificate.tools) nativeReference trace.tools noNote input none r
              (same ▸ c.bir) (same ▸ c.output) trace.lcbBuild trace.lcbBuild.image := by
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
      · next words =>
      simp only [Bool.not_eq_false, ReturnCheck.wordsCheck, Bool.and_eq_true] at words
      split at checked
      · cases checked
      · next replayed =>
        simp only [Bool.not_eq_false] at replayed
        split at checked
        · cases checked
        · next r recorded =>
          split at checked
          · cases checked
          · next same =>
            simp only [ne_eq, Decidable.not_not] at same
            split at checked
            · cases checked
            · next within =>
              simp only [Bool.not_eq_false] at within
              subst same
              obtain ⟨cert, derived', ok⟩ := ImageReplay.replayCheck_certificate replayed
              cases derived.symm.trans derived'
              obtain ⟨d, hd, binding⟩ := receiptFor_binding recorded
              have replay : ReplayOf nativeReference plan trace input r := by
                unfold ReplayOf
                rw [binding]
                exact ImageReplay.replayCheck_sound replayed fun _ h => ⟨h, evidence, derived, ok, hd⟩
              obtain ⟨sameProfile, checks⟩ :=
                (checks_iff_replay nativeReference input ran planned accepted recorded).mpr replay
              exact ⟨c, ran, plan, planned, accepted, derived, ok, words.1, words.2, r,
                (Evidence.Wire.Codec.readBounded_eq_some_iff _).mpr ⟨rfl, within⟩, recorded, sameProfile,
                lcbSelection _, by rw [(receiptFor_certificate recorded).1]; rfl, checks⟩

/-! ## O-IW on the route -/

/-- **The registered run of the driver is the registry's** (`Driver.run_erase`). -/
theorem registered_of {route : Interfaces.Route} {input : Source}
    {c : Driver.Carriers slice0 lcbProfile}
    (ran : Driver.carriers (Driver.production lcbProfile) route input = .ok c) :
    (Interfaces.Registry.pipeline (Slice0EndToEnd.passes lcbProfile) route).run input = .ok c.output := by
  have output : Driver.run (Driver.production lcbProfile) route input = .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have erased := Driver.run_erase (Driver.production lcbProfile) route input
  rw [output] at erased
  exact erased.symm

/-- **Per-program O-IW on the image-validated route**, the proposition the premise catalog pairs
with `checkReceipt_returnWords`: for every input,
policy, stage directory, trace, file and evidence the receipt checker accepts, the registered checked
run of the input succeeds with carriers `c`, a native plan of its output accepts the trace, and under
the registered aarch64-linux policy at the receipt's profile, with any intermediate views, the image
the trace links satisfies O-IW for `c`'s output (`Arm64Claim.ImageReturnWords`). -/
abbrev RouteReturnWords : Prop :=
  ∀ {policy : NativePolicy.Policy} {cwd : System.FilePath} {input : Stages.Input} {trace : Native.Trace}
    {file : List UInt8} {evidence : Arm64Check.Certificate},
    checkReceipt policy cwd input trace file evidence = .ok () →
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        ∀ views : Arm64Claim.Models (receiptProfile plan) rfl,
          Arm64Claim.ImageReturnWords views (c.output : Interfaces.LCBInput lcbProfile)
            trace.lcbBuild.image

/-- **O-IW at every image the receipt checker accepts** (plan step 6). For every input, policy,
stage directory, trace, file and evidence `checkReceipt` accepts, the registered checked run of the
input succeeds, its output's native plan accepts the trace, and the image the trace links satisfies
O-IW for that output (`Arm64Claim.ImageReturnWords`) under the registered aarch64-linux policy at
the receipt's profile, with any intermediate views: the checker's own O-IW checks
(`checkReceipt_sound`) give `ReturnCheck.imageReturnWords` its two acceptances. The premise
catalog pairs this theorem with `RouteReturnWords`. -/
theorem checkReceipt_returnWords {policy : NativePolicy.Policy} {cwd : System.FilePath}
    {input : Stages.Input} {trace : Native.Trace} {file : List UInt8} {evidence : Arm64Check.Certificate}
    (checked : checkReceipt policy cwd input trace file evidence = .ok ()) :
    ∃ c, Driver.carriers (Driver.production lcbProfile) .checked input.stageSource = .ok c ∧
      ∃ plan, Native.lcbPlan policy cwd c.output = .ok plan ∧ Native.check plan trace = .ok () ∧
        ∀ views : Arm64Claim.Models (receiptProfile plan) rfl,
          Arm64Claim.ImageReturnWords views (c.output : Interfaces.LCBInput lcbProfile)
            trace.lcbBuild.image := by
  obtain ⟨c, ran, plan, planned, accepted, -, -, table, simulated, -⟩ := checkReceipt_sound checked
  exact ⟨c, ran, plan, planned, accepted, fun views =>
    ReturnCheck.imageReturnWords views .checked (registered_of ran) table simulated
      fun i => (Elf64.LEBytes.get_ofByteArray trace.lcbBuild.image i).symm⟩

end Concrete.NativeImage.Receipt
