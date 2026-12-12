import Concrete.Theorem
import Concrete.Premises
import Concrete.BIR.Text
import Concrete.Driver.Project
import ConcreteSpec.CoreEquations

namespace Concrete.Certificate

open ImageTheorem

/-- Domain tags for the canonical, versioned digest encoding. Domains describe payload identity;
semantic correspondence is established by evidence at the appropriate edge. -/
inductive DigestDomain where
  | source | compiler | spec | bir | llvmModule | lcbFunction | lcbJob | siteTable
  | runtimeInput | assembly | objectFile | linkInput | tool | executable | executableNote
  | preLinkCertificate | refusalCertificate | evidence | receipt
  deriving DecidableEq

/-- The digest of exact bytes in a specific domain. The canonical encoding and digest
verification are obligations of the future bounded reader. -/
structure Digest (_domain : DigestDomain) where
  bytes : ByteArray
  deriving DecidableEq

/-- Both backends use the same artifact envelope and canonical encoding. -/
inductive Backend where
  | llvm | lcb
  deriving DecidableEq

/-- Identity common to the pre-link certificate, the refusal certificate and the receipt. -/
structure BuildIdentity where
  source : Digest .source
  compiler : Digest .compiler
  spec : Digest .spec
  sourcePath : String
  /-- The effective language-rules version the build selected (`Driver.Project.resolve`), recorded
  in single-file mode as well. The versioned wire format encodes it as its canonical text
  (`LanguageRulesVersion.canonical`, `"0.1"`), docs/decisions.md#decided-2026-12-06-language-rules-pin. -/
  languageRules : ConcreteSpec.Project.LanguageRulesVersion
  /-- The project's root manifest the build resolved (`Driver.Project.Resolution.identity`): the
  fixed marker `absent` in single-file mode, otherwise the domain-separated SHA-256 of the
  manifest's exact bytes (`Artifact.digest .manifest 0`, role `manifest`, slot 0), not of a
  normalized form, so a change of whitespace or comments is another manifest. The versioned wire
  format encodes `absent` as its own tag, distinct from every digest. -/
  manifest : Driver.Project.ManifestIdentity

/-- A resolved tool pin and its actual effective argument vector. -/
structure PinnedInvocation where
  invocation : ToolInvocation
  binary : Digest .tool

/-- Evidence names fixed obligations instead of supplying its own proposition. -/
inductive Obligation where
  | frontend | bir | llvmPrint | lcbAdapter | lcbProfile
  | toolHandoffs | finalImage | refusal
  | external (premise : ExternalPremise)
  deriving DecidableEq

/-- An evidence reference for one obligation in the artifact's dependency graph. -/
inductive EdgeEvidence where
  | kernelChecked (evidence : Digest .evidence)
  | driverAttested
  | openPremise (name : String)

/-- A dependency node names its obligation, the evidence used at production, and the exact
nodes on which the obligation depends. Canonical readers will validate the graph and its IDs. -/
structure EvidenceNode where
  id : Nat
  obligation : Obligation
  evidence : EdgeEvidence
  dependencies : List Nat

/-- LLVM evidence binds both tool inputs and their respective objects. -/
structure LLVMInputs where
  componentModule : Digest .llvmModule
  launcherModule : Digest .llvmModule
  checkedCorrespondence : Digest .evidence
  componentObject : Digest .objectFile
  launcherObject : Digest .objectFile

/-- LCB evidence refers to the actual in-process input and profile job, plus the precise
runtime, site table, assembly and object inputs used by downstream tools. -/
structure LCBInputs where
  revision : String
  compilerIdentity : String
  function : Digest .lcbFunction
  job : Digest .lcbJob
  siteTable : Digest .siteTable
  runtimeInput : Digest .runtimeInput
  checkedAdapter : Digest .evidence
  checkedProfile : Digest .evidence
  bodyAssembly : Digest .assembly
  runtimeAssembly : Digest .assembly
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile

/-- Backend-specific checked and attested inputs in the common pre-link schema. -/
inductive BackendInputs where
  | llvm (inputs : LLVMInputs)
  | lcb (inputs : LCBInputs)

/-- Layer (i), the exact accepted build up to the link operation. The evidence identifies
local pass witnesses and the graph records checked and driver-attested handoffs. -/
structure PreLinkCertificate where
  schemaVersion : Nat
  identity : BuildIdentity
  profile : Profile
  loweringPath : LoweringPath
  bir : Digest .bir
  inputs : BackendInputs
  orderedLinkInputs : List (Digest .linkInput)
  tools : List PinnedInvocation
  evidenceGraph : List EvidenceNode
  /-- The claim the build recorded: the key, the claim's statement, the format and the evidence
  version, by which replay selects the instance and the codec (`Driver.selectClaim`). -/
  claim : Driver.ClaimId

/-- Where `concrete build`'s checked route refused: in the source phase, which is the same at
every profile and backend (`Driver.front_production`, `Driver.Failure.toRefusal_fromFront`), or
at a stage of the target phase (`Driver.TargetStage`) run at the selected registered profile,
which fixes the backend, the target and every resource limit. -/
inductive RefusalStage where
  | shared
  | target (profile : Interfaces.Profile) (stage : Driver.TargetStage)

/-- A refused compilation's evidence binds the exact source, the stage and profile at which it
refused, and the typed refusal. It has no successful BIR or image attachment. -/
structure RefusalCertificate where
  schemaVersion : Nat
  identity : BuildIdentity
  stage : RefusalStage
  refusal : Refusal
  evidenceGraph : List EvidenceNode

/-- Layer (ii), the optional, non-loaded note. It can be embedded before final-image hashing
because it carries only immutable upstream identity and routing information. -/
structure ExecutableNote where
  schemaVersion : Nat
  certificate : Digest .preLinkCertificate
  source : Digest .source
  compiler : Digest .compiler
  spec : Digest .spec
  bir : Digest .bir
  backend : Backend
  target : Concrete.Backend.LCB.Target
  loweringPath : LoweringPath

/-- The two kernel claims differ in whether the proof includes the final-image stack bound. -/
inductive ImageClaim where
  | conditionalStack
  | provedStack

/-- The strength of the receipt's final-image correspondence. -/
inductive ImageBinding where
  | driverAttested
  | imageValidated (claim : ImageClaim) (evidence : Digest .evidence)

/-- A fact records its production status and the evidence nodes needed to re-evaluate current
acceptance when a checker or assumption is revoked. -/
inductive FactStatus where
  | established | conditional | refuted | notEstablished | notApplicable

inductive FactJudgment where
  | sourceCorrespondence | birCorrespondence | llvmModuleCorrespondence
  | lcbAdapterCorrespondence | lcbProfileValidation | buildHandoffs
  | imageCorrespondence

/-- A fact with its production status and its direct dependencies in the evidence graph. -/
structure Fact where
  judgment : FactJudgment
  productionStatus : FactStatus
  dependencies : List Nat

/-- An offline replay invocation in argument-vector form. -/
structure ReplayCommand where
  invocation : PinnedInvocation
  workingDirectory : String

/-- Layer (iii), the external receipt. The optional note and the final executable are hashed
as separate payloads. Upstream inputs and pins remain accessible through the pre-link certificate.
The receipt's own digest, if needed, belongs to its enclosing transport. -/
structure Receipt where
  schemaVersion : Nat
  executable : Digest .executable
  note : Option (Digest .executableNote)
  certificate : PreLinkCertificate
  certificateDigest : Digest .preLinkCertificate
  binding : ImageBinding
  evidenceGraph : List EvidenceNode
  facts : List Fact
  openPremises : List ExternalPremise
  executionTrust : List String
  replay : List ReplayCommand

/-- The registered Slice 0 BIR carrier at `profile` (`Driver.Carriers.bir`). -/
abbrev RegistryBIR (profile : Interfaces.Profile) :=
  Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.slice0) profile

/-- The slice-independent part of a claim's codec. The canonical codec and evidence reader
implement this interface in step 7d.4 (ISS-0160). The replay relation refers to evidence bytes
for a particular kernel proposition. A slice's BIR encoder is part of its claim's codec
(`ClaimCodec`). -/
structure Codec where
  version : Nat
  hash : (domain : DigestDomain) → ByteArray → Digest domain
  lcbFunction : LeanCompilerBackend.Verified.Source.Function → ByteArray
  lcbJob : LeanCompilerBackend.Verified.FunctionJob → ByteArray
  sites : Interfaces.TrapTable → ByteArray
  certificate : PreLinkCertificate → ByteArray
  note : ExecutableNote → ByteArray
  refusal : RefusalCertificate → ByteArray
  evidence : Digest .evidence → Prop → Prop

/-- The codec of a claim at `slice`: the slice-independent codec and the encoder of the slice's
BIR carrier. -/
structure ClaimCodec (slice : ConcreteSpec.StageInterface.Slice) where
  codec : Codec
  bir : {profile : Interfaces.Profile} →
    Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile → ByteArray

/-- A registration build and replay share, over claim codecs (`Driver.ClaimRegistry`). -/
abbrev ClaimRegistry := Driver.ClaimRegistry ClaimCodec

/-- The selection build and replay share at a key and a full profile of its backend, over claim
codecs (`Driver.ClaimSelection`, made by `Driver.selectClaim`). -/
abbrev ClaimSelection (key : Driver.InstanceKey) (p : Driver.ProfileFor key.backend) :=
  Driver.ClaimSelection ClaimCodec key p

/-- The format a claim codec writes: its version. -/
def ClaimCodec.format {slice : ConcreteSpec.StageInterface.Slice} (codec : ClaimCodec slice) : Nat :=
  codec.codec.version

/-- The Slice 0 registration over a Slice 0 claim codec (`Driver.slice0Claims`). The canonical
Slice 0 codec belongs to step 7d.4 (ISS-0160). -/
def slice0Claims (codec : ClaimCodec ConcreteSpec.StageInterface.slice0) : ClaimRegistry :=
  Driver.slice0Claims ClaimCodec.format codec

/-- Build identity and binary resolution are supplied by the replay environment, which
must verify the exact compiler, spec and external tool binaries. -/
structure ReplayContext where
  compiler : ByteArray
  spec : ByteArray
  resolve : ToolResolver
  commands : List ReplayCommand
  executionTrust : List String

def ToolPinsMatch (codec : Codec) (ctx : ReplayContext) (c : PreLinkCertificate) : Prop :=
  c.tools.map (·.invocation) = c.profile.tools ∧
  ∀ pin ∈ c.tools, ∃ bytes, ctx.resolve pin.invocation = some bytes ∧
    pin.binary = codec.hash .tool bytes

/-- IDs are global. Strictly backward references within the combined graph prove
acyclicity; upstream evidence can reference only other upstream nodes. -/
def OrderedGraph (graph : List EvidenceNode) : Prop :=
  (graph.map (·.id)).Nodup ∧ (graph.map (·.obligation)).Nodup ∧
  ∀ node ∈ graph, node.dependencies.Nodup ∧
    ∀ id ∈ node.dependencies, id < node.id ∧ ∃ previous ∈ graph, previous.id = id

/-- Resolve dependency names to the unique graph IDs. The exact prerequisite set is
part of the obligation, so a receipt cannot omit a dependency to survive revocation. -/
def HasDependencies (graph : List EvidenceNode) (goal : Obligation)
    (required : List Obligation) : Prop :=
  ∀ node ∈ graph, node.obligation = goal →
    ∀ prior ∈ graph, prior.id ∈ node.dependencies ↔ prior.obligation ∈ required

def Checked (codec : Codec) (d : Digest .evidence) (p : Prop) : Prop :=
  p ∧ codec.evidence d p

def HasEvidence (graph : List EvidenceNode) (goal : Obligation) (evidence : EdgeEvidence) : Prop :=
  ∃ node ∈ graph, node.obligation = goal ∧ node.evidence = evidence

def Replays (codec : Codec) (graph : List EvidenceNode) (goal : Obligation) (p : Prop) : Prop :=
  ∃ d, HasEvidence graph goal (.kernelChecked d) ∧ Checked codec d p

/-- Revocation is recursive in the graph, independently of the production status. -/
inductive StillAccepted (revoked : Obligation → Prop) (graph : List EvidenceNode) :
    Nat → Prop where
  | node {n : EvidenceNode} :
      n ∈ graph → ¬ revoked n.obligation →
      (∀ id ∈ n.dependencies, StillAccepted revoked graph id) → StillAccepted revoked graph n.id

def Fact.currentlyAccepted (fact : Fact) (revoked : Obligation → Prop)
    (graph : List EvidenceNode) : Prop :=
  (fact.productionStatus = .established ∨ fact.productionStatus = .conditional) ∧
  ∀ id ∈ fact.dependencies, StillAccepted revoked graph id

/-- The catalog is the projection of the validated obligations. Each fact depends on
its own node, so revocation also follows that node's transitive dependencies. -/
def factsFromEvidence (graph : List EvidenceNode) : List Fact :=
  graph.filterMap fun node =>
    let fact judgment status := some ⟨judgment, status, [node.id]⟩
    match node.obligation with
    | .frontend => fact .sourceCorrespondence .established
    | .bir => fact .birCorrespondence .established
    | .llvmPrint => fact .llvmModuleCorrespondence .established
    | .lcbAdapter => fact .lcbAdapterCorrespondence .established
    | .lcbProfile => fact .lcbProfileValidation .established
    | .toolHandoffs => fact .buildHandoffs .conditional
    | .finalImage => fact .imageCorrespondence .conditional
    | .external _ | .refusal => none

/-- List dependencies of the checked final-image claim. An omitted intermediate
contract is bypassed by the final-image proof. Only the proved-stack claim
supplies the stack premise itself. -/
def ImageClaim.openPremises (path : LoweringPath) (claim : ImageClaim) : List ExternalPremise :=
  path.premises.filter fun p =>
    match (Premises.image p).use with
    | .notNeededForCheckedImage => false
    | .dischargedByStackProof .. => match claim with
      | .conditionalStack => true
      | .provedStack => false
    | .residual => true

def ImageBinding.openPremises (path : LoweringPath) : ImageBinding → List ExternalPremise
  | .driverAttested => path.premises
  | .imageValidated claim _ => claim.openPremises path

def ImageDependencies (path : LoweringPath) (binding : ImageBinding) : List Obligation :=
  (match binding with
   | .driverAttested => [.toolHandoffs]
   | .imageValidated .. => [.frontend]) ++ (binding.openPremises path).map Obligation.external

/-- Replay selects one of two fixed propositions. The checked claim supplies the
dependency list, which is never inferred from the receipt's declared premises.

The proposition is over the Slice 0 source semantics (`Slice0Source.Execution`, the semantics the
registered refinement `Slice0EndToEnd.registered_refines` is stated against) at the source project
and program: its trap observations name the structural diagnostic slot the compiler emits. The
image decodes, the source observes something, and the image's stack demand (the reference's
`stackDemand`, determined from the exact image bytes by the target's checker, not chosen by the
claim) exists and is within the profile's byte bound; some launch providing it is run-ready, and the
image is correct for every launch providing it. The proved-stack claim adds that every admitted
launch provides it (`ImageStackAdequate`). -/
def ImageClaim.proposition {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (claim : ImageClaim)
    (n : NativeModels Env profile reference) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (exe : ByteArray) : Prop :=
  (∃ decoded, reference.decode exe = some decoded) ∧
  (∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o) ∧
  ∃ stack, reference.stackDemand exe = some stack ∧ stack ≤ profile.maxImageStackBytes ∧
    (∃ env, RunReadyAt n exe env stack) ∧
    ImageCorrect n ConcreteSpec.Slice0Source.Execution (project, program) exe stack ∧
    match claim with
    | .conditionalStack => True
    | .provedStack => ∀ env, n.launchAdmitted exe env → n.stackAdequate exe env stack

/-- The replayed proved-stack proposition establishes the catalog proposition of
`P_image_stack` (`ImageStackAdequate`) for the exact executable, at its demand. -/
theorem ImageClaim.checkedStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    {exe : ByteArray} {codec : Codec} {digest : Digest .evidence}
    (checked : Checked codec digest (ImageClaim.provedStack.proposition n project program exe)) :
    ImageStackAdequate n exe :=
  have ⟨_, _, stack, demand, bound, _, _, all⟩ := checked.1
  ⟨stack, demand, bound, all⟩

/-- **Registry-bound image replay.** The verifier's registry has a reference for the profile's
target, and the claim's proposition holds over that reference under the registered execution
policy, with any intermediate views (the proposition reads only the reference's process, decoder
and stack demand and the policy's judgments). -/
def ImageClaim.Replays (registry : NativeReferenceRegistry) (claim : ImageClaim) (profile : Profile)
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (program : ConcreteSpec.Surface0.Program)
    (exe : ByteArray) : Prop :=
  ∃ r, registry profile.target = some r ∧
    ∀ views : NativeModels r.Env profile r.reference,
      claim.proposition (r.policy.models views) project program exe

/-- **Image transport.** A claim's proposition gives the source-to-image correspondence of the
composed theorem's image step (`Premises.SourceImageObservations`, the shape `Chain.SourceImage`
and `Premises.Slice0LCBImage` conclude): its readiness (`LaunchReady`, `RunReady`) is at the image's
stack demand, the demand the claim is stated at. The source safety comes from the source's
observation (`Slice0Source.safe_of_observation`), and its termination, which the liveness conjunct
needs, from the observation and the absence of source divergence (`Slice0Source.not_diverges`). -/
theorem ImageClaim.sourceImageObservations {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {claim : ImageClaim} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (holds : claim.proposition n project program exe) :
    Premises.SourceImageObservations n project program exe := by
  obtain ⟨_, ⟨o, observed⟩, stack, demand, _, _, ⟨prefixes, maximal, live⟩, _⟩ := holds
  have launch : ∀ env, LaunchReady n exe env → LaunchReadyAt n exe env stack :=
    fun _ => (launchReady_iff demand).mp
  have run : ∀ env, RunReady n exe env → RunReadyAt n exe env stack :=
    fun _ => (runReady_iff demand).mp
  refine ⟨(ConcreteSpec.Slice0Source.safe_of_observation
      (ConcreteSpec.Slice0Source.observes_iff.mp observed)).1, ?_, ?_, ?_, ?_⟩
  · intro env ready q finite
    exact (prefixes env (launch env ready) q finite).1
  · intro env ready q o' finite result
    obtain ⟨p, pf, pr, -⟩ := (maximal env (run env ready)).1 q o' finite result
    exact ⟨p, pf, pr⟩
  · intro env ready r divergent
    obtain ⟨source, sd, -⟩ := (maximal env (run env ready)).2.1 r divergent
    exact ⟨source, sd⟩
  · intro _ env ready
    exact live ⟨⟨o, observed⟩, ConcreteSpec.Slice0Source.not_diverges _⟩ env (run env ready)

/-- A replayed claim transports through its registration. -/
theorem ImageClaim.Replays.sourceImageObservations {registry : NativeReferenceRegistry}
    {claim : ImageClaim} {profile : Profile} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (replays : claim.Replays registry profile project program exe) :
    ∃ r, registry profile.target = some r ∧ ∀ views : NativeModels r.Env profile r.reference,
      Premises.SourceImageObservations (r.policy.models views) project program exe :=
  have ⟨r, registered, holds⟩ := replays
  ⟨r, registered, fun views => ImageClaim.sourceImageObservations (holds views)⟩

/-! ## Validation at the registered evidence boundary

The receipt validation propositions indexed by the retired scalar run (`PreLinkValid`,
`RefusalValid`, `ImageReplay`, `ReceiptValid`) retired with it. These are the parts that
do not depend on that run, stated at the registered route's evidence boundary: the
handoff from the exact registered LCB output (`Premises.RegistryLCBHandoffs`), the linked
image of that build, the receipt's own evidence graph, and the receipt's and certificate's
envelopes against the replay context, the input and the registered output (`ReceiptEnvelope`,
`PreLinkEnvelope`), composed as `RegistryReceiptChecks` with the carriers bound to the
selected instance's run at the certificate's recorded profile (`InstanceRunAt`), the LLVM certificate's
envelope and run binding (`RegistryLLVMPreLinkChecks`), and refusal certificates against
the registered run's refusal at the recorded stage and profile (`RegistryRefusalChecks`). An
image-validated binding replays its claim through the verifier's reference registry over the
source program the registered frontend reads (`ImageBindingReplays`). What still needs the run's
values (frontend, BIR and backend correspondence evidence) stays with ISS-0157. -/

/-- Pre-link tool validation on the registered LCB route: the certificate's pins resolve in
the replay context to the digests it records, its link-input digests are the build's, and
the context's resolver attests every tool step of the handoff from the exact registered
output to the build. -/
def PreLinkToolsMatch (codec : Codec) (ctx : ReplayContext) (tools : NativeTools)
    (c : PreLinkCertificate) (output : Interfaces.LCBInput (Premises.RegistryLCBProfile c.profile))
    (build : Premises.RegistryLCBBuild) : Prop :=
  ToolPinsMatch codec ctx c ∧
  c.orderedLinkInputs = build.linkInputs.map (codec.hash .linkInput) ∧
  Premises.RegistryLCBHandoffs c.profile tools ctx.resolve output build

/-- The note a certificate determines for an image of `backend`. -/
def ExpectedNote (codec : Codec) (c : PreLinkCertificate) (backend : Backend) : ExecutableNote :=
  ⟨codec.version, codec.hash .preLinkCertificate (codec.certificate c),
   c.identity.source, c.identity.compiler, c.identity.spec, c.bir,
   backend, c.profile.target, c.loweringPath⟩

/-- Parse the actual note and validate insertion after link. Insertion must leave the
loaded image unchanged, including entry state and relocations. The link inputs and
pre-link digest precede insertion, so the note cannot depend on itself. -/
structure NoteFormat where
  read : ByteArray → Option ByteArray → Prop
  insertNonLoaded : ByteArray → ByteArray → ByteArray → Prop

/-- The note, if any, is the certificate's expected note inserted into the exact linked
image (`RegistryLCBBuild.image`) to give the published executable. -/
def NoteMatches (codec : Codec) (format : NoteFormat) (c : PreLinkCertificate)
    (backend : Backend) (linked exe : ByteArray) (digest : Option (Digest .executableNote)) : Prop :=
  match digest with
  | none => exe = linked ∧ format.read exe none
  | some d =>
    let bytes := codec.note (ExpectedNote codec c backend)
    d = codec.hash .executableNote bytes ∧ format.read exe (some bytes) ∧
    format.insertNonLoaded linked bytes exe

/-- Note insertion preserves decoding, the stack demand, launch admission independently of stack
adequacy, and the verifier's readiness and behavior guarantees, from the linked image to
the published executable. Both images have the same stack demand, and have one: an image without a
demand has no ready launch (`LaunchReady`), so without it the readiness-guarded guarantees would
hold vacuously. -/
structure ImagePreserved {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (linked exe : ByteArray) : Prop where
  decoding : platform.decode exe = platform.decode linked
  demand : ∃ stack, platform.stackDemand linked = some stack ∧ platform.stackDemand exe = some stack
  admission : ∀ env, n.launchAdmitted linked env ↔ n.launchAdmitted exe env
  launchReady : ∀ env, LaunchReady n linked env ↔ LaunchReady n exe env
  runReady : ∀ env, RunReady n linked env ↔ RunReady n exe env
  prefixes : ∀ env, LaunchReady n exe env →
    Contracts.PrefixSafety n.process n.process (linked, env) (exe, env)
  maximal : ∀ env, RunReady n exe env →
    Contracts.MaximalRefinement n.process n.process (linked, env) (exe, env) ∧
    ((∃ o, n.process.observes (linked, env) o) →
      ∃ o, n.process.observes (exe, env) o)

/-- Replay of a driver-attested image: the models follow the verifier's policy and the
published bytes preserve the linked image. The image-validated binding instead replays its
claim over the source program through the reference registry (`ImageBindingReplays`). -/
def DriverAttestedReplay {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (policy : ExecutionPolicy Env)
    (n : NativeModels Env profile platform) (linked exe : ByteArray) : Prop :=
  policy.Anchors n ∧ ImagePreserved n linked exe

/-- The receipt's evidence-graph validation: one acyclic graph over the certificate and
receipt nodes, facts projected from it, the binding's open premises each with exactly one
open-premise node, and the final image depending on exactly the obligations its binding
requires. -/
def ReceiptGraphChecks (r : Receipt) : Prop :=
  OrderedGraph (r.certificate.evidenceGraph ++ r.evidenceGraph) ∧
  r.facts = factsFromEvidence (r.certificate.evidenceGraph ++ r.evidenceGraph) ∧
  r.openPremises = r.binding.openPremises r.certificate.loweringPath ∧
  (∀ p, p ∈ r.openPremises ↔ HasEvidence r.evidenceGraph (.external p) (.openPremise p.name)) ∧
  (∀ node ∈ r.evidenceGraph, node.obligation = .finalImage ∨
    ∃ p ∈ r.openPremises, node.obligation = .external p) ∧
  (∀ p, HasDependencies (r.certificate.evidenceGraph ++ r.evidenceGraph) (.external p) []) ∧
  HasDependencies (r.certificate.evidenceGraph ++ r.evidenceGraph) .finalImage
    (ImageDependencies r.certificate.loweringPath r.binding) ∧
  match r.binding with
  | .driverAttested => HasEvidence r.evidenceGraph .finalImage .driverAttested
  | .imageValidated _ d => HasEvidence r.evidenceGraph .finalImage (.kernelChecked d)

/-- The certificate's build identity is the replayed source's and the context's compiler and
spec: source digest and path of the loaded input, compiler and spec digests. -/
def IdentityMatches (codec : Codec) (ctx : ReplayContext)
    (input : Stages.Input) (identity : BuildIdentity) : Prop :=
  identity.source = codec.hash .source input.source ∧ identity.sourcePath = input.path ∧
  identity.compiler = codec.hash .compiler ctx.compiler ∧ identity.spec = codec.hash .spec ctx.spec

/-- The replayed project's selection: its root manifest's bytes (`none` in single-file mode)
resolved by the compiler's own boundary (`Driver.Project.resolve`, the function `concrete build`
runs before compilation), giving the manifest's identity, the selected language-rules version and
the effective SSA work limit with the compiler's default applied (`Driver.ssaWorkOf`); none if the
boundary refuses the manifest, for instance for a missing or unsupported pin. -/
def manifestSelection (manifest : Option ByteArray) :
    Option (Driver.Project.ManifestIdentity × ConcreteSpec.Project.LanguageRulesVersion × Nat) :=
  (Driver.Project.resolve manifest).toOption.map fun r =>
    (r.identity, r.version, Driver.ssaWorkOf r.settings)

/-- A recorded manifest identity, language-rules version and SSA work limit are the replayed
project's. A certificate recording another manifest, version or limit is refused even when the
program would compile under both. -/
def ProjectMatches (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork : Nat) : Prop :=
  manifestSelection manifest = some (identity, version, ssaWork)

instance (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork : Nat) :
    Decidable (ProjectMatches manifest identity version ssaWork) :=
  inferInstanceAs (Decidable (_ = _))

/-- Single-file mode records the absent manifest, the supported version and the default SSA work
limit. -/
theorem projectMatches_standalone :
    ProjectMatches none .absent ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork := rfl

/-- A project that selects `identity`, `version` and `limit` binds no other recorded triple. -/
theorem ProjectMatches.ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion} {limit recorded : Nat}
    (resolved : ProjectMatches manifest identity version limit)
    (differs : (identity, version, limit) ≠ (recordedIdentity, recordedVersion, recorded)) :
    ¬ ProjectMatches manifest recordedIdentity recordedVersion recorded := fun h =>
  differs (Option.some.inj (resolved.symm.trans h))

/-- A manifest the boundary refuses binds no recorded identity, version and limit. -/
theorem ProjectMatches.refused {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork : Nat}
    (refused : manifestSelection manifest = none) :
    ¬ ProjectMatches manifest identity version ssaWork := by
  intro h
  unfold ProjectMatches at h
  rw [refused] at h
  cases h

/-- The certificate's LCB inputs are those of the exact registered output and its build: the
pinned revision and compiler identity, the digests of the output's LCB source function, its
LCB job (`LCBJob.lcbFunctionJob`), its trap table (`Codec.sites`) and its runtime input, and of
the build's assemblies and objects. The checked adapter and profile evidence stay with
ISS-0157. -/
def RegistryInputsMatch {profile : Interfaces.Profile} (codec : Codec) (inputs : BackendInputs)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  match inputs with
  | .lcb i =>
    i.revision = build.revision ∧ i.compilerIdentity = build.compilerIdentity ∧
    i.function = codec.hash .lcbFunction (codec.lcbFunction output.body) ∧
    i.job = codec.hash .lcbJob (codec.lcbJob (Backend.LCBJob.lcbFunctionJob output.body)) ∧
    i.siteTable = codec.hash .siteTable (codec.sites output.sites) ∧
    i.runtimeInput = codec.hash .runtimeInput output.runtimeInput ∧
    i.bodyAssembly = codec.hash .assembly build.bodyAssembly ∧
    i.runtimeAssembly = codec.hash .assembly build.runtimeAssembly ∧
    i.bodyObject = codec.hash .objectFile build.bodyObject ∧
    i.runtimeObject = codec.hash .objectFile build.runtimeObject
  | .llvm _ => False

/-- The registered run whose carriers a certificate records: the run of the instance the
certificate's claim selects (`Driver.selectClaim`), at a full profile of its backend, on the input's
stage source for the key's slice, succeeded with exactly the BIR carrier `bir` and the backend
output `output`. For Slice 0 this is the checked route of the production bundle, the route
`concrete build` runs (`Driver.build`). A check states it at the profile its certificate records (`Premises.RegistryLCBProfile`,
`Premises.RegistryLLVMProfile`), and what that binds differs by field:

* The backend and target select the run's emitter, so the carriers are those of that target.
* The SSA work limit is an upper bound the run enforces, and `ProjectMatches` binds the recorded
  value exactly to the replayed project's.
* The BIR slot bound is a lower bound by design: the run refuses a program whose frame exceeds it
  (`Driver.TargetStage.birSlots`), so a recorded bound below the frame has no carriers, but a
  certificate recording any bound the program still fits describes the same run and passes.
* The image stack bound is not read by the run at all: it only indexes the carriers' types, so this
  check does not bind it, and a certificate recording any image stack bound passes with the same
  run (`registeredLLVMPreLinkChecks` holds at every native profile). It constrains the produced
  image, so it belongs to the image step (`Premises.Slice0LCBImage`'s stack premise
  `P_image_stack`, and the image-validated binding's claim, which bounds the image's checked stack
  demand by it, `ImageClaim.proposition`). -/
def InstanceRunAt {key : Driver.InstanceKey} (inst : Driver.ExecutableInstance key)
    (p : Driver.ProfileFor key.backend) (input : Stages.Input)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage key.slice) p.val)
    (output : Interfaces.BackendOutput p.val) : Prop :=
  ∃ c, Driver.carriersFor inst p (input.stageSourceFor key.slice) = .ok c ∧
    c.bir = bir ∧ c.output = output

/-- One instance run binds one BIR carrier and one output: a certificate recording another
carrier or output for the same instance, profile and input is rejected. -/
theorem InstanceRunAt.unique {key : Driver.InstanceKey} {inst : Driver.ExecutableInstance key}
    {p : Driver.ProfileFor key.backend} {input : Stages.Input}
    {bir bir' : Interfaces.BIR (Interfaces.sliceLoweringLanguage key.slice) p.val}
    {output output' : Interfaces.BackendOutput p.val}
    (run : InstanceRunAt inst p input bir output) (run' : InstanceRunAt inst p input bir' output') :
    bir = bir' ∧ output = output' := by
  obtain ⟨c, ran, rfl, rfl⟩ := run
  obtain ⟨c', ran', rfl, rfl⟩ := run'
  cases ran.symm.trans ran'
  exact ⟨rfl, rfl⟩

/-- The pre-link certificate's envelope at the registered LCB run: its schema version, its build
identity against the input and the context, its LCB lowering path for the profile's target, its
BIR digest against the run's BIR carrier, and its LCB inputs against the run's output and the
build. -/
def PreLinkEnvelope {slice : ConcreteSpec.StageInterface.Slice} {profile : Interfaces.Profile}
    (codec : ClaimCodec slice) (ctx : ReplayContext) (input : Stages.Input) (c : PreLinkCertificate)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  c.schemaVersion = codec.codec.version ∧ IdentityMatches codec.codec ctx input c.identity ∧
  c.loweringPath = lcbPath c.profile.target ∧ c.bir = codec.codec.hash .bir (codec.bir bir) ∧
  RegistryInputsMatch codec.codec c.inputs output build

/-- The certificate's LLVM inputs are those of the exact registered LLVM output and its build:
the digests of the two module byte arrays `concrete build` writes for the output
(`LLVMInput.bytesAt`) and of the build's two objects. The checked print correspondence
evidence stays with ISS-0157. -/
def RegistryLLVMInputsMatch {profile : Interfaces.Profile} (codec : Codec) (inputs : BackendInputs)
    (output : Interfaces.LLVMInput profile) (build : Premises.RegistryLLVMBuild) : Prop :=
  match inputs with
  | .llvm i =>
    i.componentModule = codec.hash .llvmModule (output.bytesAt .component) ∧
    i.launcherModule = codec.hash .llvmModule (output.bytesAt .launcher) ∧
    i.componentObject = codec.hash .objectFile build.componentObject ∧
    i.launcherObject = codec.hash .objectFile build.launcherObject
  | .lcb _ => False

/-- Pre-link validation of an LLVM certificate at the registered LLVM run, independent of the
LLVM tool handoff (no registered LLVM handoff proposition exists, ISS-0157): its schema version,
its build identity against the input and the context, the LLVM lowering path, its BIR digest
against the run's BIR carrier, its LLVM inputs against the run's output and the build
(`RegistryLLVMInputsMatch`), its tool pins against the context (`ToolPinsMatch`), its
link-input digests against the build's, and the BIR carrier and output being those of the
selected instance's run at the LLVM profile the certificate's recorded profile selects
(`InstanceRunAt`; `PreLinkValid`'s `BIRSlotsFit c.profile out.bir`). The module digests are of
the bytes rendered at that profile, whose header names its target (`LLVMInput.bytesAt`). The
run's SSA work limit is the certificate's recorded `c.profile.maxSSAWork`, which with its
recorded manifest identity and language-rules version must be the replayed project's `manifest`
selection (`ProjectMatches`). The certificate's recorded claim is the selection's. The codec is
the selection's (`Driver.selectClaim`, `SelectedLLVMPreLinkChecks`). -/
def RegistryLLVMPreLinkChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext) (input : Stages.Input) (manifest : Option ByteArray) (c : PreLinkCertificate)
    (sel : ClaimSelection ⟨slice, .llvm, route⟩ ⟨Premises.RegistryLLVMProfile c.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLLVMProfile c.profile))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile c.profile))
    (build : Premises.RegistryLLVMBuild) : Prop :=
  c.schemaVersion = sel.codec.codec.version ∧ IdentityMatches sel.codec.codec ctx input c.identity ∧
  c.loweringPath = .llvm ∧ c.bir = sel.codec.codec.hash .bir (sel.codec.bir bir) ∧
  RegistryLLVMInputsMatch sel.codec.codec c.inputs output build ∧
  ToolPinsMatch sel.codec.codec ctx c ∧
  c.orderedLinkInputs = build.linkInputs.map (sel.codec.codec.hash .linkInput) ∧
  InstanceRunAt sel.inst sel.profile input bir output ∧
  ProjectMatches manifest c.identity.manifest c.identity.languageRules c.profile.maxSSAWork ∧
  c.claim = sel.claim

/-- LLVM pre-link replay at the shared selection: the certificate's recorded claim and the LLVM
profile its recorded profile selects choose the instance and the codec from the registration
(`Driver.selectClaim`), and the certificate passes the checks at that selection. -/
def SelectedLLVMPreLinkChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (input : Stages.Input) (manifest : Option ByteArray)
    (c : PreLinkCertificate)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLLVMProfile c.profile))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile c.profile))
    (build : Premises.RegistryLLVMBuild) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .llvm, route⟩ ⟨Premises.RegistryLLVMProfile c.profile, rfl⟩
      c.claim = .ok sel ∧
    RegistryLLVMPreLinkChecks ctx input manifest c sel bir output build

/-- The replay of a refusal at its recorded stage through the registered driver: a `shared`
refusal is the CLI's source phase refusing (`Driver.sourcePhase`); a target-phase refusal at
`profile` and `stage` is the source phase succeeding and the target phase, run at exactly
`profile` (`Driver.production profile`), failing at `stage` (`Driver.stagedAfterAdmission`)
with a failure whose CLI refusal on the profile's backend is the refusal. -/
def RegistryRefusalAt (input : Stages.Input) : RefusalStage → Refusal → Prop
  | .shared, refusal => Driver.sourcePhase input.stageSource = .error refusal
  | .target profile stage, refusal => ∃ admitted failure,
    Driver.sourcePhase input.stageSource = .ok admitted ∧
    Driver.stagedAfterAdmission (Driver.production profile) admitted = .error (stage, failure) ∧
    failure.toRefusal profile.backend = refusal

/-- The stages `concrete build --backend backend` on `target` at the effective SSA work limit
`ssaWork` can record: the source phase, or a target-phase stage at the production profile they
select. -/
def RefusalStage.Selects (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (ssaWork : Nat) : RefusalStage → Prop
  | .shared => True
  | .target profile _ => profile = Driver.productionProfile backend target ssaWork

/-- A replayed refusal at a stage `concrete build` selects is that build's refusal. -/
theorem RegistryRefusalAt.build {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    {backend : Interfaces.BackendKind} {target : Backend.LCB.Target} {ssaWork : Nat}
    (replayed : RegistryRefusalAt input stage refusal) (selected : stage.Selects backend target ssaWork) :
    Driver.build backend target ssaWork input.stageSource = .error refusal := by
  rw [Driver.build_eq_phases]
  cases stage with
  | shared =>
    change Driver.sourcePhase input.stageSource = .error refusal at replayed
    rw [replayed]; rfl
  | target profile stage =>
    change profile = Driver.productionProfile backend target ssaWork at selected
    subst selected
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    rw [source]
    change (Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork)) admitted).mapError (Driver.Failure.toRefusal backend) = _
    rw [Driver.afterAdmission_error_of_staged staged, ← rendered]
    rfl

/-- Every refusal of `concrete build` replays at a stage that build selects. -/
theorem RegistryRefusalAt.of_build {input : Stages.Input} {refusal : Refusal}
    {backend : Interfaces.BackendKind} {target : Backend.LCB.Target} {ssaWork : Nat}
    (refused : Driver.build backend target ssaWork input.stageSource = .error refusal) :
    ∃ stage, stage.Selects backend target ssaWork ∧ RegistryRefusalAt input stage refusal := by
  rw [Driver.build_eq_phases] at refused
  cases source : Driver.sourcePhase input.stageSource with
  | error r =>
    rw [source] at refused; cases refused
    exact ⟨.shared, trivial, source⟩
  | ok admitted =>
    rw [source] at refused
    change (Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork)) admitted).mapError (Driver.Failure.toRefusal backend) = _ at refused
    cases after : Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork))
        admitted with
    | ok _ => rw [after] at refused; cases refused
    | error failure =>
      rw [after] at refused; cases refused
      obtain ⟨stage, staged⟩ := Driver.afterAdmission_error_staged after
      exact ⟨.target (Driver.productionProfile backend target ssaWork) stage, rfl,
        admitted, failure, source, staged, rfl⟩

/-- A recorded refusal stage, manifest identity and language-rules version against the replayed
project's `manifest`: the manifest resolves to that identity and version (the CLI resolves it
before the source phase, so a source-phase refusal also requires a manifest the CLI accepts), and
a target-phase stage's recorded profile has the project's effective SSA work limit
(`ProjectMatches`). -/
def RefusalStage.ProjectMatches (manifest : Option ByteArray)
    (identity : Driver.Project.ManifestIdentity) (version : ConcreteSpec.Project.LanguageRulesVersion) :
    RefusalStage → Prop
  | .shared => (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
  | .target profile _ => Certificate.ProjectMatches manifest identity version profile.maxSSAWork

/-- Refusal-certificate validation at the registered boundary: the schema version is the
codec's, the identity is the input's and the context's, the graph is ordered, every node is a
refusal node, one kernel-checked node replays the refusal at the certificate's recorded stage
and profile through the registered driver (`RegistryRefusalAt`), and the recorded manifest
identity, language-rules version and stage's SSA work limit are the replayed project's
(`RefusalStage.ProjectMatches`). -/
def RegistryRefusalChecks (codec : Codec) (ctx : ReplayContext) (input : Stages.Input)
    (manifest : Option ByteArray) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = codec.version ∧ IdentityMatches codec ctx input c.identity ∧
  OrderedGraph c.evidenceGraph ∧
  Replays codec c.evidenceGraph .refusal (RegistryRefusalAt input c.stage c.refusal) ∧
  (∀ node ∈ c.evidenceGraph, node.obligation = .refusal) ∧
  c.stage.ProjectMatches manifest c.identity.manifest c.identity.languageRules

/-- A refusal certificate with an empty evidence graph replays no refusal. -/
example (codec : Codec) (ctx : ReplayContext) (input : Stages.Input) (manifest : Option ByteArray)
    (c : RefusalCertificate) (empty : c.evidenceGraph = []) :
    ¬ RegistryRefusalChecks codec ctx input manifest c := by
  rintro ⟨_, _, _, ⟨_, ⟨node, member, _, _⟩, _⟩, _⟩
  rw [empty] at member
  exact List.not_mem_nil member

/-- The receipt envelope against the replay context: the schema version is the codec's, the
executable digest is the published executable's, the pre-link certificate digest is that of
the receipt's own certificate, and the replay commands and execution-trust list are the
context's. -/
def ReceiptEnvelope (codec : Codec) (ctx : ReplayContext) (exe : ByteArray) (r : Receipt) : Prop :=
  r.schemaVersion = codec.version ∧
  r.executable = codec.hash .executable exe ∧
  r.certificateDigest = codec.hash .preLinkCertificate (codec.certificate r.certificate) ∧
  r.replay = ctx.commands ∧
  r.executionTrust = ctx.executionTrust

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- The Slice 0 surface program the registered frontend reads from the input: the registered
lexer's token stream, the registered parser's tree and its decoded surface program, the frontend
`Slice0EndToEnd.registered_refines` and `Chain.SourceImage` state the source program by. -/
def SourceProgram (input : Stages.Input) (program : ConcreteSpec.Surface0.Program) : Prop :=
  ∃ stream ast tree, Lex.lexStream input.stageSource = .ok stream ∧
    (Interfaces.parserEntry (sliceParser slice0) (sliceParser_nonExhausted slice0)).run stream =
      .ok ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Elab.surfaceProgram tree = some program

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- **The frontend as the kernel evaluates it**: the surface program the registered frontend reads
from a loaded input, by the registered lexer's token stream, the certified sparse engine's parse
(the registered parser's, `Parse.KernelEval.parserEntry_run_of_sparse`) and its decoded surface
program. It produces the program a `SourceProgram` replay is over (`sourceProgram_of_frontend`). -/
def frontend (input : Stages.Input) : Option ConcreteSpec.Surface0.Program := do
  let stream ← (Lex.lexStream input.stageSource).toOption
  let ast ← (Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => Elab.surfaceProgram tree
  | .inr _ => none

open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar in
/-- The program the frontend evaluates to is the one the registered frontend reads. -/
theorem sourceProgram_of_frontend {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    (h : frontend input = some program) : SourceProgram input program := by
  unfold frontend at h
  obtain ⟨stream, lexed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨ast, parsed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨res, hres, hast⟩ := Option.bind_eq_some_iff.mp parsed
  have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice0) hres
  cases res with
  | error _ => cases hast
  | ok _ =>
    cases hast
    cases hlex : Lex.lexStream input.stageSource with
    | error _ => rw [hlex] at lexed; cases lexed
    | ok _ =>
      rw [hlex] at lexed
      cases lexed
      split at h
      · next tree shape => exact ⟨stream, _, tree, hlex, entry, shape, h⟩
      · cases h

/-- The registered frontend reads at most one program from an input. -/
theorem SourceProgram.unique {input : Stages.Input} {program program' : ConcreteSpec.Surface0.Program}
    (h : SourceProgram input program) (h' : SourceProgram input program') : program = program' := by
  obtain ⟨stream, ast, tree, lexed, parsed, shape, decoded⟩ := h
  obtain ⟨stream', ast', tree', lexed', parsed', shape', decoded'⟩ := h'
  cases Except.ok.inj (lexed.symm.trans lexed')
  cases Except.ok.inj (parsed.symm.trans parsed')
  cases Sum.inl.inj (shape.symm.trans shape')
  exact Option.some.inj (decoded.symm.trans decoded')

/-- The Slice 0 source semantics' observation of a program in a project: that of its final state,
as the kernel evaluates it. -/
def sourceObservation (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) : Option ConcreteSpec.Transition.Observation :=
  ConcreteSpec.Slice0Source.observe (project, program)
    (.done (ConcreteSpec.Slice0Source.eval program))

/-- The source semantics observes what `sourceObservation` evaluates to. -/
theorem observes_of {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} (h : (sourceObservation project program).isSome) :
    ConcreteSpec.Slice0Source.Execution.observes (project, program)
      ((sourceObservation project program).get h) :=
  ConcreteSpec.Slice0Source.observes_iff.mpr (Option.some_get h).symm

/-- The replay of a receipt's image binding at the selection's slice: none for a driver-attested
image (its correspondence is the handoff and the named premises of `Premises.Slice0LCBImage`); for
an image-validated one, the selection is at Slice 0, and the binding's kernel-checked evidence
replays its claim through the verifier's reference registry (`ImageClaim.Replays`) at the
certificate's profile, over the published executable and the source project and program the
registered frontend reads from the input. Image validation exists at Slice 0 only: its source
program is read by the Slice 0 grammar (`SourceProgram`) and its claim is over the Slice 0 source
semantics (`ImageClaim.proposition`), so an image-validated binding at a selection of another slice
never replays (`ImageBindingReplays.slice0`). -/
def ImageBindingReplays (codec : Codec) (references : NativeReferenceRegistry)
    (slice : ConcreteSpec.StageInterface.Slice) (input : Stages.Input) (profile : Profile)
    (exe : ByteArray) : ImageBinding → Prop
  | .driverAttested => True
  | .imageValidated claim d => slice = ConcreteSpec.StageInterface.slice0 ∧
    ∃ program, SourceProgram input program ∧
      Checked codec d (claim.Replays references profile input.project program exe)

/-- **An image-validated binding replays only at Slice 0.** -/
theorem ImageBindingReplays.slice0 {codec : Codec} {references : NativeReferenceRegistry}
    {slice : ConcreteSpec.StageInterface.Slice} {input : Stages.Input} {profile : Profile}
    {exe : ByteArray} {claim : ImageClaim} {d : Digest .evidence}
    (replays : ImageBindingReplays codec references slice input profile exe (.imageValidated claim d)) :
    slice = ConcreteSpec.StageInterface.slice0 :=
  replays.1

/-- Receipt validation at the registered LCB boundary: every conjunct of the retired scalar
`ReceiptChecks` (and of its `PreLinkValid`) that does not name the scalar run. The receipt
envelope, the certificate's envelope (`PreLinkEnvelope`), its tool pins and the handoff from
the exact registered output (`PreLinkToolsMatch`), the note over the build's linked image
(`NoteMatches`), the evidence graph (`ReceiptGraphChecks`), and the BIR carrier and output
being those of the selected instance's run at the certificate's recorded profile
(`InstanceRunAt`), which
restores `PreLinkValid`'s `BIRSlotsFit c.profile out.bir` and binds the rest of the profile to
the run as described there, including its recorded SSA work limit, which with the recorded
manifest identity and language-rules version must be the replayed project's selection
(`ProjectMatches` against the root `manifest`). The certificate's recorded claim is the
selection's, and every codec is the selection's (`Driver.selectClaim`, `SelectedReceiptChecks`).
An image-validated binding replays its claim through the verifier's reference registry
`references` (`ImageBindingReplays`), and so gives the image step's source-to-image
correspondence (`RegistryReceiptChecks.sourceImageObservations`). The frontend, BIR and backend
correspondence evidence and the certificate's own evidence-graph shape over those obligations stay
with ISS-0157. -/
def RegistryReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (manifest : Option ByteArray)
    (r : Receipt)
    (sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ReceiptEnvelope sel.codec.codec ctx exe r ∧
  PreLinkEnvelope sel.codec ctx input r.certificate bir output build ∧
  PreLinkToolsMatch sel.codec.codec ctx tools r.certificate output build ∧
  NoteMatches sel.codec.codec format r.certificate .lcb build.image exe r.note ∧
  ReceiptGraphChecks r ∧
  InstanceRunAt sel.inst sel.profile input bir output ∧
  ProjectMatches manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.claim = sel.claim ∧
  ImageBindingReplays sel.codec.codec references slice input r.certificate.profile exe r.binding

/-- **The image step of an image-validated receipt.** A receipt that passes the registered checks
with an image-validated binding gives, for the source program the registered frontend reads from
its input, the source-to-image correspondence (`Premises.SourceImageObservations`) of the published
executable under the registered reference and policy of its target, with any intermediate views. -/
theorem RegistryReceiptChecks.sourceImageObservations {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Digest .evidence}
    (checks : RegistryReceiptChecks ctx references tools format input manifest r sel bir output build exe)
    (validated : r.binding = .imageValidated claim d) :
    ∃ program, SourceProgram input program ∧ ∃ reg, references r.certificate.profile.target = some reg ∧
      ∀ views : NativeModels reg.Env r.certificate.profile reg.reference,
        Premises.SourceImageObservations (reg.policy.models views) input.project program exe := by
  have replay := checks.2.2.2.2.2.2.2.2
  rw [validated] at replay
  obtain ⟨-, program, source, replays, _⟩ := replay
  exact ⟨program, source, replays.sourceImageObservations⟩

/-- **Control: image validation is refused at another slice.** A receipt whose binding is
image-validated fails the registered checks at a selection of any slice other than Slice 0, whatever
its other fields; at Slice 0 the same binding replays (`ConcreteChecks.NativeImage.ImageClaims`,
`production_bindings`). -/
theorem RegistryReceiptChecks.imageValidated_slice0 {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Digest .evidence} (other : slice ≠ ConcreteSpec.StageInterface.slice0)
    (validated : r.binding = .imageValidated claim d) :
    ¬ RegistryReceiptChecks ctx references tools format input manifest r sel bir output build exe := by
  intro checks
  have replay := checks.2.2.2.2.2.2.2.2
  rw [validated] at replay
  exact other replay.1

/-- Receipt replay at the shared selection: the certificate's recorded claim and the LCB profile
its recorded profile selects choose the instance and the codec from the registration
(`Driver.selectClaim`), and the receipt passes the checks at that selection. -/
def SelectedReceiptChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat)
    (input : Stages.Input) (manifest : Option ByteArray) (r : Receipt)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .lcb, route⟩
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    RegistryReceiptChecks ctx references tools format input manifest r sel bir output build exe

example : OrderedGraph [⟨0, .frontend, .driverAttested, []⟩,
    ⟨1, .bir, .driverAttested, [0]⟩] := by
  refine ⟨by decide, by decide, ?_⟩
  intro node membership
  simp only [List.mem_cons, List.not_mem_nil, or_false] at membership
  rcases membership with rfl | rfl
  · exact ⟨List.nodup_nil, fun _ h => by cases h⟩
  · refine ⟨by decide, ?_⟩
    intro id member
    have h : id = 0 := List.mem_singleton.mp member
    subst id
    exact ⟨by decide, _, List.Mem.head _, rfl⟩

example : ¬ OrderedGraph [⟨0, .frontend, .driverAttested, [0]⟩] := by
  intro h
  have cycle := (h.2.2 _ (List.Mem.head _)).2 0 (List.Mem.head _)
  exact Nat.lt_irrefl _ cycle.1

section Sanity

private def revocationGraph : List EvidenceNode :=
  [⟨0, .frontend, .kernelChecked ⟨ByteArray.empty⟩, []⟩,
   ⟨1, .external .linker, .openPremise "linker", []⟩,
   ⟨2, .finalImage, .driverAttested, [1]⟩]

private def linkerRevoked (goal : Obligation) : Prop := goal = .external .linker

example : factsFromEvidence revocationGraph =
    [⟨.sourceCorrespondence, .established, [0]⟩,
     ⟨.imageCorrespondence, .conditional, [2]⟩] := rfl

example : StillAccepted linkerRevoked revocationGraph 0 := by
  apply StillAccepted.node (n := ⟨0, .frontend, .kernelChecked ⟨ByteArray.empty⟩, []⟩)
  · exact List.Mem.head _
  · intro h
    cases h
  · intro _ h
    cases h

private theorem acceptedNode {revoked graph id} (h : StillAccepted revoked graph id) :
    ∃ node ∈ graph, node.id = id ∧ ¬ revoked node.obligation ∧
      ∀ dep ∈ node.dependencies, StillAccepted revoked graph dep := by
  cases h with
  | node member ok deps => exact ⟨_, member, rfl, ok, deps⟩

example : ¬ StillAccepted linkerRevoked revocationGraph 2 := by
  intro h
  obtain ⟨node, member, id, _, deps⟩ := acceptedNode h
  simp only [revocationGraph, List.mem_cons, List.not_mem_nil, or_false] at member
  rcases member with rfl | rfl | rfl
  · cases id
  · cases id
  · obtain ⟨node, member, id, ok, _⟩ := acceptedNode (deps 1 (List.Mem.head _))
    simp only [revocationGraph, List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl | rfl
    · cases id
    · exact ok rfl
    · cases id

example (graph : List EvidenceNode) (fact : Fact) (h : fact ∈ factsFromEvidence graph) :
    fact.dependencies ≠ [] := by
  unfold factsFromEvidence at h
  obtain ⟨node, _, found⟩ := List.mem_filterMap.mp h
  dsimp at found
  split at found <;> cases found <;> simp

example : (.external .imageStack : Obligation) ∈
    ImageDependencies .llvm (.imageValidated .conditionalStack ⟨ByteArray.empty⟩) := by decide

example : (.external .imageStack : Obligation) ∉
    ImageDependencies .llvm (.imageValidated .provedStack ⟨ByteArray.empty⟩) := by decide

example : .toolHandoffs ∉
    ImageDependencies .llvm (.imageValidated .provedStack ⟨ByteArray.empty⟩) := by decide

open ImageTheorem.Sanity

private def testEvidence : Digest .evidence := ⟨ByteArray.empty⟩

/-- The eight big-endian bytes of `n` mod 2^64. -/
private def natBytes (n : Nat) : ByteArray :=
  ⟨#[(n >>> 56).toUInt8, (n >>> 48).toUInt8, (n >>> 40).toUInt8, (n >>> 32).toUInt8,
    (n >>> 24).toUInt8, (n >>> 16).toUInt8, (n >>> 8).toUInt8, n.toUInt8]⟩

/-- An origin's operation site and source span, each as `natBytes`. -/
private def originBytes (o : ConcreteSpec.StageInterface.Origin) : ByteArray :=
  natBytes o.operation.id ++ natBytes o.lexical.file.index ++ natBytes o.lexical.startOffset ++
    natBytes o.lexical.endOffset ++ natBytes o.lexical.line ++ natBytes o.lexical.col

/-- A trap entry's kind, then its origin (`originBytes`). -/
private def trapEntryBytes (e : Interfaces.TrapEntry) : ByteArray :=
  natBytes e.kind.ctorIdx ++ originBytes e.origin

/-- The test encoding of a trap table: its entry count, then each entry in order. The kernel
reduces it, so controls can tell registered trap tables apart by evaluation. -/
private def trapTableBytes (sites : Interfaces.TrapTable) : ByteArray :=
  natBytes sites.size ++ (sites.toList.map trapEntryBytes).foldl (· ++ ·) ByteArray.empty

/-- A list's length, then each element's encoding in order. -/
private def listBytes {α : Type} (f : α → ByteArray) (xs : List α) : ByteArray :=
  natBytes xs.length ++ (xs.map f).foldl (· ++ ·) ByteArray.empty

/-! The kernel-evaluable part of the test encoding of a BIR carrier: its instruction stream.
`BIR.birText` renders types, operators, names and layouts through `Repr`, whose pretty printer
is a `partial` function and so has no kernel-visible value; the controls can tell BIR carriers
apart only by what this part encodes. Per function in order, its entry block and each block's
identifier, parameters, operations and terminator: an operation's origin or synthetic-site
constructor, its constructor, its value identifiers, literal operand bytes, place roots and
checks; a terminator's constructor, edges, operands and trap index. -/
namespace TestBIRBytes

private abbrev Ty := (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0).operands.Ty
private abbrev Lang := Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.slice0

private def read {ty : Ty} : Interfaces.SSARead Ty Lang.literal ty → ByteArray
  | .value v => natBytes 0 ++ natBytes v.id
  | .literal l => natBytes 1 ++ listBytes (fun b => ⟨#[b]⟩) l.encoding

private def place {ty : Ty} (p : Interfaces.Place Ty ty) : ByteArray :=
  natBytes p.root.id ++ natBytes p.path.length

private def dest {ty : Ty} : Interfaces.SSADest Ty ty → ByteArray
  | .reg v => natBytes 0 ++ natBytes v.id
  | .place p => natBytes 1 ++ place p

private def args {tys : List Ty} : Interfaces.Args (Interfaces.SSARead Ty Lang.literal) tys → ByteArray
  | .nil => natBytes 0
  | .cons a rest => natBytes 1 ++ read a ++ args rest

private def check (c : Interfaces.OperationCheck) : ByteArray :=
  natBytes c.discriminator ++ natBytes c.trap.ctorIdx ++ natBytes c.disposition.ctorIdx

private def inst : Interfaces.SSAInst Lang → ByteArray
  | .op (opcode := o) d _ as checks addresses =>
    natBytes 0 ++ natBytes o.ctorIdx ++ dest d ++ args as ++ listBytes check checks ++
      listBytes (fun a => place a.2) addresses
  | .addWithOverflow t d flag l r =>
    natBytes 1 ++ natBytes t.ctorIdx ++ dest d ++ dest flag ++ read l ++ read r
  | .destructure src bindings =>
    natBytes 2 ++ (match src with
      | .register v => natBytes 0 ++ natBytes v.id
      | .materialized p => natBytes 1 ++ place p) ++
      listBytes (fun b => dest b.2.2) bindings
  | .assign d src => natBytes 3 ++ place d ++ read src
  | .beginLifetime p => natBytes 4 ++ natBytes p.id
  | .endLifetime p => natBytes 5 ++ natBytes p.id
  | .call _ d as checks =>
    natBytes 6 ++ (match d with
      | none => natBytes 0
      | some d => natBytes 1 ++ dest d.2) ++
      listBytes (fun a => read a.2) as ++ listBytes check checks

private def synthetic : Interfaces.SyntheticInst Lang → ByteArray
  | .transfer dests as =>
    natBytes 0 ++ listBytes (fun d => place d.2) dests ++ listBytes (fun a => read a.2) as
  | .load mode d src => natBytes 1 ++ natBytes mode.ctorIdx ++ natBytes d.id ++ place src

private def op : Interfaces.SSAOp Lang → ByteArray
  | .located origin i => natBytes 0 ++ originBytes origin ++ inst i
  | .synthetic site i => natBytes 1 ++ natBytes site.ctorIdx ++ synthetic i

private def edge (e : Interfaces.CFGEdge (Sigma (Interfaces.SSARead Ty Lang.literal))) : ByteArray :=
  natBytes e.target.id ++ listBytes (fun a => read a.2) e.arguments

private def term : Interfaces.BIRTerm (Sigma (Interfaces.SSARead Ty Lang.literal))
    (Interfaces.SSARead Ty Lang.literal Lang.bool) → ByteArray
  | .jump e => natBytes 0 ++ edge e
  | .branch c y n => natBytes 1 ++ read c ++ edge y ++ edge n
  | .ret v => natBytes 2 ++ (match v with
      | none => natBytes 0
      | some v => natBytes 1 ++ read v.2)
  | .trap entry => natBytes 3 ++ natBytes entry.index

/-- The instruction stream of a registered BIR carrier. -/
private def program {profile : Interfaces.Profile} (bir : RegistryBIR profile) : ByteArray :=
  listBytes (fun (_, _, graph) =>
    natBytes graph.entry.id ++ listBytes (fun b =>
      natBytes b.id.id ++ listBytes (fun p => natBytes p.2.id) b.params ++ listBytes op b.body ++
        term b.ending ++ listBytes originBytes b.boundaryOrigins) graph.blocks.toList) bir.functions

end TestBIRBytes

/-- The test codec. Its encoders are content-sensitive: the trap table by `trapTableBytes`; a BIR
carrier by its trap table's encoding, then its instruction stream (`TestBIRBytes.program`),
then its canonical text (`BIR.birText`); and the LCB source function and job by their `Repr`.
The trap-table and instruction-stream parts are kernel-evaluable; the `Repr` renderings are
not (`Format.pretty` is `partial`), so the controls distinguish carriers by the former (ISS-0160). Its hash
is the identity, so a digest equation is an equation between encodings. -/
private def testCodec : Codec where
  version := 1
  hash _ bytes := ⟨bytes⟩
  lcbFunction f := (reprStr f).toUTF8
  lcbJob j := (reprStr j).toUTF8
  sites := trapTableBytes
  certificate _ := ByteArray.empty
  note _ := "test note".toUTF8
  refusal _ := ByteArray.empty
  evidence _ _ := True

/-- The test claim codec at Slice 0: the test codec and its BIR encoder. -/
private def testClaimCodec : ClaimCodec ConcreteSpec.StageInterface.slice0 :=
  ⟨testCodec, fun b => trapTableBytes b.sites ++ (TestBIRBytes.program b ++ (BIR.birText b).toUTF8)⟩

/-- The test claim registration: the Slice 0 claims over the test claim codec. -/
private def testClaims : ClaimRegistry := slice0Claims testClaimCodec

/-- The checked Slice 0 key of `backend`. -/
private abbrev checkedKey (backend : Interfaces.BackendKind) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, backend, .checked⟩

/-- The claim a checked Slice 0 build of `backend` records under the test codec. -/
private abbrev testClaim (backend : Interfaces.BackendKind) : Driver.ClaimId :=
  Driver.slice0Claim testCodec.version (checkedKey backend)

/-- The test selection of the checked Slice 0 instance of `backend`. -/
private def testSelection (backend : Interfaces.BackendKind) {p : Driver.ProfileFor backend} :
    ClaimSelection (checkedKey backend) p :=
  ⟨Driver.slice0Instance backend .checked, testClaim backend, testClaimCodec⟩

private def testContext : ReplayContext :=
  ⟨"test compiler".toUTF8, "test spec".toUTF8, testResolve, [], []⟩

private def testPreLink : PreLinkCertificate :=
  ⟨1, ⟨⟨answerInput.source⟩, ⟨testContext.compiler⟩, ⟨testContext.spec⟩, answerInput.path,
      ConcreteSpec.Project.supportedLanguage, .absent⟩,
    sampleProfile, .llvm, ⟨ByteArray.empty⟩,
    .llvm ⟨⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩, testEvidence, ⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩⟩,
    [], sampleProfile.tools.map (fun pin => ⟨pin, ⟨pin.tool.toUTF8⟩⟩),
    [⟨0, .frontend, .kernelChecked testEvidence, []⟩,
     ⟨1, .bir, .kernelChecked testEvidence, [0]⟩,
     ⟨2, .llvmPrint, .kernelChecked testEvidence, [1]⟩,
     ⟨3, .toolHandoffs, .driverAttested, [2]⟩],
    testClaim .llvm⟩

private def substitutedBinary : ByteArray := "different executable".toUTF8

private def substitutedContext : ReplayContext :=
  { testContext with resolve := fun _ => some substitutedBinary }

private def substitutedPins : PreLinkCertificate :=
  { testPreLink with
    tools := sampleProfile.tools.map fun pin => ⟨pin, ⟨substitutedBinary⟩⟩ }

/-- Replacing the resolver and the recorded digests together still satisfies the pin check. -/
example : ToolPinsMatch testCodec substitutedContext substitutedPins := by
  refine ⟨rfl, ?_⟩
  intro pin member
  obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
  exact ⟨substitutedBinary, rfl, rfl⟩

private def testOpenNodes : List EvidenceNode :=
  ((ImageClaim.openPremises .llvm .provedStack).zipIdx 4).map fun (p, id) =>
    ⟨id, .external p, .openPremise p.name, []⟩

private theorem testOpenNodes_eq : testOpenNodes =
    [⟨4, .external .loader, .openPremise ExternalPremise.loader.name, []⟩,
     ⟨5, .external .stackProvision, .openPremise ExternalPremise.stackProvision.name, []⟩,
     ⟨6, .external .launch, .openPremise ExternalPremise.launch.name, []⟩,
     ⟨7, .external .osLiveness, .openPremise ExternalPremise.osLiveness.name, []⟩,
     ⟨8, .external .stderrProgress, .openPremise ExternalPremise.stderrProgress.name, []⟩,
     ⟨9, .external .isa, .openPremise ExternalPremise.isa.name, []⟩,
     ⟨10, .external .processFidelity, .openPremise ExternalPremise.processFidelity.name, []⟩,
     ⟨11, .external .buildOrchestration, .openPremise ExternalPremise.buildOrchestration.name, []⟩,
     ⟨12, .external .digestBinding, .openPremise ExternalPremise.digestBinding.name, []⟩] := rfl

private theorem testProvedPremises : ImageClaim.openPremises .llvm .provedStack =
    [.loader, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa, .processFidelity,
      .buildOrchestration, .digestBinding] := rfl

private theorem testConditionalPremises : ImageClaim.openPremises .llvm .conditionalStack =
    [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
      .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-! ### Controls at the registered evidence boundary -/

open Interfaces in
/-- The test build of a registered LCB output: the tool outputs the test models fix, with
`answerImage` as the linked image. -/
private def registeredBuild 
    (output : LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    Premises.RegistryLCBBuild :=
  ⟨pinnedLCBRevision.getD "", LeanCompilerBackend.Verified.compilerBuildIdentity, assembly.toUTF8,
    output.runtimeInput, answerImage, ⟨#[4]⟩, [answerImage, ⟨#[4]⟩], answerImage⟩

private def registeredPreLink (build : Premises.RegistryLCBBuild) : PreLinkCertificate :=
  { testPreLink with
    loweringPath := lcbPath sampleProfile.target
    claim := testClaim .lcb
    orderedLinkInputs := build.linkInputs.map (testCodec.hash .linkInput) }

open Interfaces in
/-- Every successful registered run whose body the in-process assembler accepts has a build
whose handoff the pinned test tools attest under the pinned resolver. -/
private theorem registeredToolsMatch (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile sampleProfile)}
    (_ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Premises.RegistryLCBProfile sampleProfile)) route).run input = .ok output)
    {assembly : String} (assembled : Backend.EmitLCB.assemble output = .ok assembly) :
    PreLinkToolsMatch testCodec testContext testTools
      (registeredPreLink (registeredBuild output assembly)) output
      (registeredBuild output assembly) := by
  refine ⟨⟨rfl, ?_⟩, rfl, ?_, rfl, ⟨assembly, assembled, rfl⟩,
    ⟨sampleProfile.tools[2]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeLowering (sampleProfile.tools[2]'(by decide))), rfl, rfl, by decide, rfl⟩,
    ⟨sampleProfile.tools[3]'(by decide), _,
      (by rfl : sampleProfile.invocation .bodyAssembler (sampleProfile.tools[3]'(by decide))), rfl, rfl, .inl (by decide)⟩,
    ⟨sampleProfile.tools[4]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeAssembler (sampleProfile.tools[4]'(by decide))), rfl, rfl, .inr ⟨by decide, rfl⟩⟩,
    ⟨sampleProfile.tools[5]'(by decide), _,
      (by rfl : sampleProfile.invocation .linker (sampleProfile.tools[5]'(by decide))), rfl, rfl, by decide, rfl, rfl⟩⟩
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨invocation.tool.toUTF8, rfl, rfl⟩
  · change pinnedLCBRevision = some (pinnedLCBRevision.getD "")
    rw [pinnedRevision]
    rfl

private def substitutedPinsFor (build : Premises.RegistryLCBBuild) : PreLinkCertificate :=
  { registeredPreLink build with
    tools := sampleProfile.tools.map fun pin => ⟨pin, ⟨substitutedBinary⟩⟩ }

open Interfaces in
/-- Substituting the resolver and the recorded digests together still satisfies the pin
check, but the original handoff cannot attest the substituted binaries for any registered
output and build. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (build : Premises.RegistryLCBBuild) :
    ToolPinsMatch testCodec substitutedContext (substitutedPinsFor build) ∧
      ¬ PreLinkToolsMatch testCodec substitutedContext testTools (substitutedPinsFor build)
        output build := by
  refine ⟨⟨rfl, ?_⟩, ?_⟩
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨substitutedBinary, rfl, rfl⟩
  · rintro ⟨_, _, _, _, _, ⟨pin, binary, _, resolved, attested, isRuntime, _⟩, _⟩
    have sameBinary : substitutedBinary = pin.tool.toUTF8 :=
      (Option.some.inj resolved).trans attested
    subst isRuntime
    exact (by decide : substitutedBinary ≠ "test-qbe".toUTF8) sameBinary

private def testNoteFormat (linked : ByteArray) : NoteFormat where
  read exe note := exe = (note.map (linked ++ ·)).getD linked
  insertNonLoaded linked note exe := exe = linked ++ note

open Interfaces in
/-- The expected note inserted into the registered build's linked image matches. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) :
    let build := registeredBuild output assembly
    NoteMatches testCodec (testNoteFormat build.image) (registeredPreLink build) .lcb build.image
      (build.image ++ "test note".toUTF8) (some ⟨"test note".toUTF8⟩) :=
  ⟨rfl, rfl, rfl⟩

open Interfaces in
/-- A substituted note digest does not match. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) :
    let build := registeredBuild output assembly
    ¬ NoteMatches testCodec (testNoteFormat build.image) (registeredPreLink build) .lcb build.image
      (build.image ++ "test note".toUTF8) (some ⟨"substituted note".toUTF8⟩) := by
  intro _ h
  have bytes := congrArg Digest.bytes h.1
  exact (by decide : "substituted note".toUTF8 ≠ "test note".toUTF8) bytes

private def wrongImage : ByteArray := ⟨#[43]⟩

open Interfaces in
/-- The expected note bound to an image other than the build's linked image does not match. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) :
    let build := registeredBuild output assembly
    ¬ NoteMatches testCodec (testNoteFormat build.image) (registeredPreLink build) .lcb build.image
      (wrongImage ++ "test note".toUTF8) (some ⟨"test note".toUTF8⟩) := by
  intro _ h
  exact (by decide : wrongImage ++ "test note".toUTF8 ≠ answerImage ++ "test note".toUTF8) h.2.2

private def conditionalGraph (deps : List Nat) : List EvidenceNode :=
  testOpenNodes ++
    [⟨13, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩,
     ⟨14, .finalImage, .kernelChecked testEvidence, deps⟩]

private def conditionalReceipt (deps : List Nat) : Receipt :=
  ⟨1, ⟨answerImage⟩, none, testPreLink, ⟨testCodec.certificate testPreLink⟩,
    .imageValidated .conditionalStack testEvidence, conditionalGraph deps,
    factsFromEvidence (testPreLink.evidenceGraph ++ conditionalGraph deps),
    ImageClaim.openPremises .llvm .conditionalStack, [], []⟩

/-- The final image depends on the frontend and on every open premise of its binding. -/
example : ReceiptGraphChecks (conditionalReceipt [0, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13]) := by
  with_unfolding_all
    refine ⟨?_, rfl, rfl, ?_, ?_, ?_, ?_, ?_⟩
    · simp [OrderedGraph, conditionalReceipt, conditionalGraph, testOpenNodes_eq, testPreLink]
    · intro p
      cases p <;> simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, testConditionalPremises, HasEvidence]
    · simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, testConditionalPremises]
    · simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, testPreLink, HasDependencies]
    · simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, testPreLink, HasDependencies,
        ImageDependencies, ImageBinding.openPremises, testConditionalPremises]
    · simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, HasEvidence]

/-- The stack premise is present and the only omitted dependency is its edge. -/
example : ¬ ReceiptGraphChecks (conditionalReceipt [0, 4, 5, 6, 7, 8, 9, 10, 11, 12]) := by
  intro valid
  obtain ⟨_, _, _, _, _, _, deps, _⟩ := valid
  have missing : 13 ∈ ([0, 4, 5, 6, 7, 8, 9, 10, 11, 12] : List Nat) :=
    (deps ⟨14, .finalImage, .kernelChecked testEvidence, [0, 4, 5, 6, 7, 8, 9, 10, 11, 12]⟩
      (by simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq]) rfl
      ⟨13, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩
      (by simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq])).mpr
      (by decide)
  exact (by decide : 13 ∉ ([0, 4, 5, 6, 7, 8, 9, 10, 11, 12] : List Nat)) missing

/-- A replay context with one replay command per pinned tool and a non-empty execution-trust
list, so that the envelope's replay and trust fields are constrained. Its resolver is the test
resolver. -/
private def receiptContext : ReplayContext :=
  { testContext with
    commands := testPreLink.tools.map (⟨·, "."⟩)
    executionTrust := ["test execution trust"] }

private theorem conditionalPremisesLCB :
    ImageClaim.openPremises (lcbPath sampleProfile.target) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-- The pre-link certificate of a registered build of `input`: its identity is the input's and
the test context's, its BIR digest is the run's BIR carrier's, and its LCB inputs, including the
trap-table digest, are the output's and the build's. The checked adapter and profile evidence are
placeholders (ISS-0157). -/
private def registeredCertificate {profile : Interfaces.Profile} (input : Stages.Input)
    (bir : RegistryBIR profile) (output : Interfaces.LCBInput profile)
    (build : Premises.RegistryLCBBuild) (manifest : Driver.Project.ManifestIdentity := .absent) :
    PreLinkCertificate :=
  { registeredPreLink build with
    identity := ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
      testCodec.hash .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩
    bir := testCodec.hash .bir (testClaimCodec.bir bir)
    inputs := .lcb ⟨build.revision, build.compilerIdentity,
      testCodec.hash .lcbFunction (testCodec.lcbFunction output.body),
      testCodec.hash .lcbJob (testCodec.lcbJob (Backend.LCBJob.lcbFunctionJob output.body)),
      testCodec.hash .siteTable (testCodec.sites output.sites),
      testCodec.hash .runtimeInput output.runtimeInput, testEvidence, testEvidence,
      testCodec.hash .assembly build.bodyAssembly, testCodec.hash .assembly build.runtimeAssembly,
      testCodec.hash .objectFile build.bodyObject, testCodec.hash .objectFile build.runtimeObject⟩ }

/-- The receipt of a registered build: its certificate is the build's pre-link certificate,
its executable the build's linked image (no note), its envelope the codec's and the context's,
and its evidence graph the conditional-stack graph with every required dependency. -/
private def registeredReceipt (c : PreLinkCertificate) (build : Premises.RegistryLCBBuild) : Receipt :=
  let graph := conditionalGraph [0, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13]
  ⟨testCodec.version, testCodec.hash .executable build.image, none, c,
    testCodec.hash .preLinkCertificate (testCodec.certificate c),
    .imageValidated .conditionalStack testEvidence, graph,
    factsFromEvidence (c.evidenceGraph ++ graph),
    ImageClaim.openPremises c.loweringPath .conditionalStack,
    receiptContext.executionTrust, receiptContext.commands⟩

/-- The receipt of the registered build of `input`'s run, its certificate recording the manifest
identity `manifest` (single-file mode's absent manifest unless given). -/
private abbrev receiptOf (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (manifest : Driver.Project.ManifestIdentity := .absent) : Receipt :=
  registeredReceipt (registeredCertificate input bir output (registeredBuild output assembly) manifest)
    (registeredBuild output assembly)

open Interfaces in
/-- **Positive receipt witness at the registered boundary.** For every successful registered
checked run whose body the in-process assembler accepts, the receipt of its build passes the
receipt and certificate envelopes (with the run's BIR carrier and output), tool-pin and handoff,
note and evidence-graph checks against the replay context, and its carriers are the registered
run's at the certificate's profile; replayed against a project that resolves to the recorded
manifest identity, the supported version and the receipt profile's limit, it passes the project
binding too (single-file mode: `projectMatches_standalone`). Its image-validated binding passes
when its claim replays over the input's source program through the test registry (`replay`;
`ConcreteChecks.NativeImage.ImageClaims` replays real images' claims through the production
registry). -/
private theorem registeredReceiptChecks (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    (replay : ImageBindingReplays testCodec testRegistry ConcreteSpec.StageInterface.slice0 input sampleProfile answerImage
      (.imageValidated .conditionalStack testEvidence))
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage
      sampleProfile.maxSSAWork) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools (testNoteFormat answerImage) input
      manifest (receiptOf input c.bir c.output assembly identity) c.bir c.output
      (registeredBuild c.output assembly) answerImage := by
  have output : Driver.run (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have erased := Driver.run_erase (Driver.production (Premises.RegistryLCBProfile sampleProfile))
    .checked input.stageSource
  rw [output, Driver.production_eq] at erased
  refine ⟨⟨rfl, rfl, rfl, rfl, rfl⟩,
    ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
    registeredToolsMatch .checked erased.symm assembled, ⟨rfl, rfl⟩, ?_, ⟨c, ran, rfl, rfl⟩, project, rfl,
    replay⟩
  with_unfolding_all
    refine ⟨?_, rfl, rfl, ?_, ?_, ?_, ?_, ?_⟩
    · simp [OrderedGraph, receiptOf, registeredReceipt, registeredCertificate, registeredPreLink,
        conditionalGraph, testOpenNodes_eq, testPreLink]
    · intro p
      cases p <;> simp [receiptOf, registeredReceipt, registeredCertificate, registeredPreLink,
        conditionalGraph, testOpenNodes_eq, conditionalPremisesLCB, HasEvidence]
    · simp [receiptOf, registeredReceipt, registeredCertificate, registeredPreLink, conditionalGraph,
        testOpenNodes_eq, conditionalPremisesLCB]
    · simp [receiptOf, registeredReceipt, registeredCertificate, registeredPreLink, conditionalGraph,
        testOpenNodes_eq, testPreLink, HasDependencies]
    · simp [receiptOf, registeredReceipt, registeredCertificate, registeredPreLink, conditionalGraph,
        testOpenNodes_eq, testPreLink, HasDependencies, ImageDependencies, ImageBinding.openPremises,
        conditionalPremisesLCB]
    · simp [receiptOf, registeredReceipt, conditionalGraph, testOpenNodes_eq, HasEvidence]

/-! Each envelope control changes one field of the registered receipt or of its certificate;
every other conjunct of `RegistryReceiptChecks` is the positive witness's. -/

/-- The registered receipt check of `r` for the build of `input`'s run. -/
private abbrev checksOf (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (r : Receipt)
    (same : r.certificate.profile = sampleProfile := by rfl) : Prop :=
  RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
    (testNoteFormat answerImage) input none r (same ▸ bir) (same ▸ output) (registeredBuild output assembly)
    answerImage

open Interfaces in
/-- **Positive receipt replay at the shared selection.** The registered receipt's claim and
profile select the build's instance and the registered codec, and pass the checks, for any input
whose binding replays (`answerReceipt_selected` supplies the run, the assembly and the replay from
the producer for `answerInput`). -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    (replay : ImageBindingReplays testCodec testRegistry ConcreteSpec.StageInterface.slice0 input sampleProfile answerImage
      (.imageValidated .conditionalStack testEvidence)) :
    SelectedReceiptChecks testClaims .checked receiptContext testRegistry testTools (testNoteFormat answerImage)
      input none (receiptOf input c.bir c.output assembly) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  ⟨testSelection .lcb, rfl, registeredReceiptChecks input ran assembled replay projectMatches_standalone⟩

/-- Another receipt schema version is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      { receiptOf input bir output assembly with schemaVersion := testCodec.version + 1 } := by
  intro h
  exact Nat.succ_ne_self _ h.1.1

/-- An executable digest of other bytes than the published executable is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      { receiptOf input bir output assembly with executable := testCodec.hash .executable wrongImage } := by
  intro h
  exact (by decide : wrongImage ≠ answerImage) (congrArg Digest.bytes h.1.2.1)

/-- A pre-link certificate digest other than the receipt certificate's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      { receiptOf input bir output assembly with certificateDigest := ⟨"other certificate".toUTF8⟩ } := by
  intro h
  exact (by decide : "other certificate".toUTF8 ≠ ByteArray.empty) (congrArg Digest.bytes h.1.2.2.1)

/-- Replay commands other than the context's are refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly { receiptOf input bir output assembly with replay := [] } := by
  intro h
  have same : ([] : List ReplayCommand).length = receiptContext.commands.length :=
    congrArg List.length h.1.2.2.2.1
  exact (by decide : (0 : Nat) ≠ sampleProfile.tools.length) same

/-- An execution-trust list other than the context's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly { receiptOf input bir output assembly with executionTrust := [] } := by
  intro h
  exact List.cons_ne_nil _ _ h.1.2.2.2.2.symm

/-- The registered build's receipt with its certificate changed by `f`. -/
private abbrev withCertificate (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String)
    (f : PreLinkCertificate → PreLinkCertificate) : Receipt :=
  registeredReceipt (f (registeredCertificate input bir output (registeredBuild output assembly)))
    (registeredBuild output assembly)

/-- Another certificate schema version is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly ({ · with schemaVersion := testCodec.version + 1 })) := by
  intro h
  exact Nat.succ_ne_self _ h.2.1.1

/-- A certificate naming another source path than the input's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c =>
        { c with identity := { c.identity with sourcePath := input.path ++ "x" } }) := by
  intro h
  have same : input.path ++ "x" = input.path := h.2.1.2.1.2.1
  have length := congrArg String.length same
  simp [String.length_append] at length

/-- A certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c =>
        { c with identity := { c.identity with compiler := ⟨"other compiler".toUTF8⟩ } }) := by
  intro h
  exact (by decide : "other compiler".toUTF8 ≠ "test compiler".toUTF8) (congrArg Digest.bytes h.2.1.2.1.2.2.1)

/-- A certificate whose lowering path is not the LCB path of its target is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly ({ · with loweringPath := .llvm })) := by
  intro h
  exact (by decide : LoweringPath.llvm ≠ lcbPath sampleProfile.target) h.2.1.2.2.1

/-- A certificate whose runtime-input digest is not the registered output's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with runtimeInput := ⟨output.runtimeInput ++ ⟨#[0]⟩⟩ }
        | other => other }) := by
  intro h
  have same : output.runtimeInput ++ ⟨#[0]⟩ = output.runtimeInput :=
    congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.2.2.1
  have size := congrArg ByteArray.size same
  have one : (⟨#[0]⟩ : ByteArray).size = 1 := rfl
  rw [ByteArray.size_append, one] at size
  omega

/-- Appending a byte changes the bytes. -/
private theorem append_byte_ne (bytes : ByteArray) : bytes ++ ⟨#[0]⟩ ≠ bytes := by
  intro same
  have size := congrArg ByteArray.size same
  have one : (⟨#[0]⟩ : ByteArray).size = 1 := rfl
  rw [ByteArray.size_append, one] at size
  omega

/-- A certificate whose BIR digest is not that of the run's BIR carrier is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly ({ · with bir := ⟨testClaimCodec.bir bir ++ ⟨#[0]⟩⟩ })) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.1.2.2.2.1)

/-- A certificate whose trap-table digest is not that of the registered output's trap table is
refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := ⟨testCodec.sites output.sites ++ ⟨#[0]⟩⟩ }
        | other => other }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.2.1)

/-- A certificate whose LCB source-function digest is not that of the registered output's body is
refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with function := ⟨testCodec.lcbFunction output.body ++ ⟨#[0]⟩⟩ }
        | other => other }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.1)

/-- A certificate whose LCB job digest is not that of the registered output's job is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    ¬ checksOf input bir output assembly
      (withCertificate input bir output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with job := ⟨testCodec.lcbJob (Backend.LCBJob.lcbFunctionJob output.body) ++ ⟨#[0]⟩⟩ }
        | other => other }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.1)

/-! #### Substitution between registered carriers

The two controls above change a digest's bytes. These record the digest of another registered
program's carrier instead: the registered unchecked run of the overflow program, whose trap table
has one entry, against the registered checked run of `return 20 + 22`, whose trap table is
empty. The test codec's encodings of a trap table and of a BIR carrier begin with the table's
entry count (`trapTableBytes_count`), which the kernel evaluates on both runs. -/

/-- The overflow program of the registered unchecked-route controls. -/
private def overflowInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/sum.con"
    r#"// overflow control
fn main() -> u8 {
return 250 + 6;
}
"#.toUTF8).toOption.get (by rfl)

/-- A registered run of the production bundle the kernel evaluates to carriers satisfying `test`
(`Driver.KernelEval.carriers_of_test`). -/
private theorem carriers_of_eval {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {test : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile → Bool}
    (h : Driver.KernelEval.carriersTest (Driver.production profile) route input.stageSource test = true) :
    ∃ c, Driver.carriers (Driver.production profile) route input.stageSource = .ok c ∧ test c = true :=
  Driver.KernelEval.carriers_of_test h

/-- The carriers of a successful run are determined by it. -/
private theorem carriers_unique {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {c c' : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile}
    (ran : Driver.carriers (Driver.production profile) route input.stageSource = .ok c)
    (ran' : Driver.carriers (Driver.production profile) route input.stageSource = .ok c') : c = c' :=
  Except.ok.inj (ran.symm.trans ran')

/-- A trap table's encoding begins with its entry count, whatever follows it. -/
private theorem trapTableBytes_count (sites : Interfaces.TrapTable) (rest : ByteArray) :
    (trapTableBytes sites ++ rest).extract 0 8 = natBytes sites.size := by
  unfold trapTableBytes
  rw [ByteArray.append_assoc]
  exact ByteArray.extract_append_eq_left rfl

/-- Encodings of trap tables with no entry and with one entry differ, whatever follows them. -/
private theorem trapTableBytes_ne {sites sites' : Interfaces.TrapTable} (rest rest' : ByteArray)
    (empty : sites.size = 0) (one : sites'.size = 1) :
    trapTableBytes sites' ++ rest' ≠ trapTableBytes sites ++ rest := by
  intro same
  have prefixes := congrArg (·.extract 0 8) same
  simp only [trapTableBytes_count, empty, one] at prefixes
  exact absurd prefixes (by decide)

/-- The LCB profile of the receipt controls, whose recorded SSA work limit is the default. -/
private abbrev lcbSample : Interfaces.Profile :=
  Premises.RegistryLCBProfile sampleProfile

/-- The answer program with another second operand. -/
private def answerOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con"
    r#"fn main() -> u8 { return 20 + 21; }"#.toUTF8).toOption.get (by rfl)

/-! ### A producer-backed image-validated receipt

The registered frontend reads `answerInput`'s program (`frontend`, evaluated by the kernel), the
source semantics observes exit 42 for it, and the test reference's process observes exit 42 for
`answerImage`; so the claim replays through the test registry and the receipt of the registered run
passes the selected checks with every conjunct supplied by the producer: the run and assembly the
kernel evaluates (`carriers_of_eval`), the frontend's program and the claim's proof
(`answerReceipt_selected`). The paired control changes only the source: the receipt of the
registered run of `answerOtherInput` (`return 20 + 21`, which exits 41) at the same image is refused,
by its replay alone (`otherSource_replay_refused`, `otherSource_receipt_refused`). Changing only
the registry to one without the target's reference, or only the codec to one whose evidence check
accepts nothing, refuses the same replay (`unregistered_replay_refused`,
`refusedEvidence_replay_refused`). -/

/-- The program the registered frontend reads from `answerInput`. -/
@[irreducible] private def answerSourceProgram : ConcreteSpec.Surface0.Program :=
  (frontend answerInput).get (by decide +kernel)

/-- The program the registered frontend reads from `answerOtherInput`. -/
@[irreducible] private def answerOtherProgram : ConcreteSpec.Surface0.Program :=
  (frontend answerOtherInput).get (by decide +kernel)

private theorem answer_sourceProgram : SourceProgram answerInput answerSourceProgram :=
  sourceProgram_of_frontend (by unfold answerSourceProgram; exact (Option.some_get _).symm)

private theorem answerOther_sourceProgram : SourceProgram answerOtherInput answerOtherProgram :=
  sourceProgram_of_frontend (by unfold answerOtherProgram; exact (Option.some_get _).symm)

/-- Whether an observation is an exit with status `code` and no stderr. -/
private def exitsWith (code : UInt8) : Option ConcreteSpec.Transition.Observation → Bool
  | some (.returned status stderr) => status == code && stderr.data.toList.isEmpty
  | _ => false

private theorem of_exitsWith {code : UInt8} {o : Option ConcreteSpec.Transition.Observation}
    (h : exitsWith code o = true) : o = some (.returned code ByteArray.empty) := by
  unfold exitsWith at h
  split at h
  · next status stderr =>
    simp only [Bool.and_eq_true, beq_iff_eq, List.isEmpty_iff] at h
    obtain ⟨rfl, empty⟩ := h
    obtain ⟨⟨bytes⟩⟩ := stderr
    subst empty
    rfl
  · cases h

private theorem answer_sourceObservation :
    sourceObservation answerInput.project answerSourceProgram = some (.returned 42 ByteArray.empty) :=
  of_exitsWith (by unfold answerSourceProgram; decide +kernel)

private theorem answerOther_sourceObservation :
    sourceObservation answerOtherInput.project answerOtherProgram =
      some (.returned 41 ByteArray.empty) :=
  of_exitsWith (by unfold answerOtherProgram; decide +kernel)

/-- The test registry's entry at the sample profile's target. -/
private theorem testRegistry_sample :
    testRegistry sampleProfile.target = some ⟨Unit, testReference, testExecutionPolicy⟩ := rfl

/-- **The conditional-stack claim of `answerImage` over `answerInput`'s program**, under the test
reference and policy with any views: the process observes exit 42 at once, as the source does. -/
private theorem answer_claim (views : NativeModels Unit sampleProfile testReference) :
    ImageClaim.conditionalStack.proposition (testExecutionPolicy.models views) answerInput.project
      answerSourceProgram answerImage := by
  obtain ⟨p, pfin, pres⟩ : ConcreteSpec.Slice0Source.Execution.observes
      (answerInput.project, answerSourceProgram) (.returned 42 ByteArray.empty) :=
    ConcreteSpec.Slice0Source.observes_iff.mpr answer_sourceObservation
  have psafe : ConcreteSpec.Slice0Source.Execution.safe (answerInput.project, answerSourceProgram) p :=
    .inl (by rw [show ConcreteSpec.Slice0Source.observe _ p = some _ from pres]; rfl)
  have refines : Contracts.Refines ConcreteSpec.Slice0Source.Execution testReference.process
      (answerInput.project, answerSourceProgram) (answerImage, ()) :=
    refinementsToInstant _ _ _ _ (fun _ he => nomatch (he : _ ∈ []))
      ⟨p, pfin, psafe, pres, ConcreteSpec.Slice0Source.terminal_trace pres⟩
  exact ⟨⟨answerImage, rfl⟩, ⟨_, p, pfin, pres⟩, 0, rfl, Nat.zero_le _,
    ⟨(), ⟨trivial, trivial⟩, trivial, trivial⟩,
    ⟨fun () _ => refines.1, fun () _ => refines.2, fun _ () _ => ⟨_, instantObserves _ _⟩⟩, trivial⟩

/-- The image-validated binding of `answerImage` replays over `answerInput`'s program. -/
private theorem answer_replay :
    ImageBindingReplays testCodec testRegistry ConcreteSpec.StageInterface.slice0 answerInput
      sampleProfile answerImage (.imageValidated .conditionalStack testEvidence) :=
  ⟨rfl, answerSourceProgram, answer_sourceProgram, ⟨_, testRegistry_sample, answer_claim⟩, trivial⟩

/-- The registered checked LCB run of `answerInput` at the receipt profile, with the in-process
assembler accepting its body, as the kernel evaluates them. -/
private theorem answerLcbRun :
    ∃ c, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok c ∧
      (Backend.EmitLCB.assemble c.output).isOk = true :=
  carriers_of_eval (by decide +kernel)

/-- **A producer-backed image-validated receipt passes the selected checks**: the receipt of the
kernel-evaluated registered run of `answerInput`, with its assembly and an image-validated binding
of `answerImage`, at the shared selection. -/
private theorem answerReceipt_selected :
    ∃ c assembly, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok c ∧
      SelectedReceiptChecks testClaims .checked receiptContext testRegistry testTools
        (testNoteFormat answerImage) answerInput none (receiptOf answerInput c.bir c.output assembly)
        c.bir c.output (registeredBuild c.output assembly) answerImage := by
  obtain ⟨c, ran, accepted⟩ := answerLcbRun
  cases assembled : Backend.EmitLCB.assemble c.output with
  | error _ => rw [assembled] at accepted; cases accepted
  | ok assembly =>
    exact ⟨c, assembly, ran, testSelection .lcb, rfl,
      registeredReceiptChecks answerInput ran assembled answer_replay projectMatches_standalone⟩

/-- **Wrong source (replay).** The image-validated binding of `answerImage` does not replay over
`answerOtherInput`'s program: the source exits 41, and the test process exits 42. -/
private theorem otherSource_replay_refused :
    ¬ ImageBindingReplays testCodec testRegistry ConcreteSpec.StageInterface.slice0 answerOtherInput
      sampleProfile answerImage (.imageValidated .conditionalStack testEvidence) := by
  rintro ⟨-, program, source, ⟨r, registered, holds⟩, -⟩
  cases answerOther_sourceProgram.unique source
  rw [testRegistry_sample] at registered
  cases Option.some.inj registered
  have claim : ImageClaim.conditionalStack.proposition (testExecutionPolicy.models testNative)
      answerOtherInput.project answerOtherProgram answerImage := holds testNative
  obtain ⟨-, -, _, -, -, -, ⟨-, maximal, -⟩, -⟩ := claim
  obtain ⟨p, pfin, pres, -⟩ :=
    (maximal () ⟨⟨trivial, trivial⟩, trivial, trivial⟩).1 () _ ⟨(), trivial, .nil ()⟩ rfl
  have observed := ConcreteSpec.Slice0Source.observes_iff.mp ⟨p, pfin, pres⟩
  exact absurd (congrArg (exitsWith 41) (answerOther_sourceObservation.symm.trans observed))
    (by decide)

/-- **Unregistered target (replay).** `answer_replay` with only the registry changed to one with no
reference for the sample profile's target is refused. -/
private theorem unregistered_replay_refused :
    ¬ ImageBindingReplays testCodec (fun _ => none) ConcreteSpec.StageInterface.slice0 answerInput
      sampleProfile answerImage (.imageValidated .conditionalStack testEvidence) := by
  rintro ⟨-, _, -, ⟨_, registered, -⟩, -⟩
  cases registered

/-- **Refused evidence (replay).** `answer_replay` with only the codec's evidence check changed to
one that accepts nothing at the binding's digest is refused. -/
private theorem refusedEvidence_replay_refused :
    ¬ ImageBindingReplays { testCodec with evidence := fun _ _ => False } testRegistry
      ConcreteSpec.StageInterface.slice0 answerInput sampleProfile answerImage
      (.imageValidated .conditionalStack testEvidence) := by
  rintro ⟨-, _, -, -, accepted⟩
  exact accepted

/-- **Wrong source (receipt).** The receipt of any registered run of `answerOtherInput` with an
image-validated binding of `answerImage` is refused by its replay; every other conjunct is the one
`registeredReceiptChecks` supplies for any input, as for `answerReceipt_selected`. -/
private theorem otherSource_receipt_refused
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} {assembly : String} :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerOtherInput none
      (receiptOf answerOtherInput c.bir c.output assembly) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  fun h => otherSource_replay_refused h.2.2.2.2.2.2.2.2


/-- Another overflow program, with its one overflow check at another operation and span. -/
private def overflowOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/overflow.con"
    r#"fn main() -> u8 { return 255 + 1; }"#.toUTF8).toOption.get (by rfl)

/-- Two registered runs the kernel evaluates, as `carriers_of_eval` does one, to carriers
satisfying a joint `test`. -/
private theorem carriers_of_eval₂ {profile : Interfaces.Profile} {route route' : Interfaces.Route}
    {input input' : Stages.Input}
    {test : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile →
      Driver.Carriers ConcreteSpec.StageInterface.slice0 profile → Bool}
    (h : (match Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource,
        Driver.KernelEval.carriersSparse (Driver.production profile) route' input'.stageSource with
      | some (.ok c), some (.ok c') => test c c'
      | _, _ => false) = true) :
    ∃ c c', Driver.carriers (Driver.production profile) route input.stageSource = .ok c ∧
      Driver.carriers (Driver.production profile) route' input'.stageSource = .ok c' ∧
      test c c' = true := by
  revert h
  cases sparse : Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
  | none => intro h; cases h
  | some result =>
    cases sparse' : Driver.KernelEval.carriersSparse (Driver.production profile) route' input'.stageSource with
    | none => cases result <;> intro h <;> cases h
    | some result' =>
      cases result with
      | error _ => intro h; cases h
      | ok c =>
        cases result' with
        | error _ => intro h; cases h
        | ok c' => intro h; exact ⟨c, c', Driver.KernelEval.carriers_of_sparse sparse,
            Driver.KernelEval.carriers_of_sparse sparse', h⟩

/-- The kernel-evaluable prefix of a BIR carrier's test encoding: its trap table's encoding,
then its instruction stream. -/
private def birPrefix {profile : Interfaces.Profile} (b : RegistryBIR profile) : ByteArray :=
  trapTableBytes b.sites ++ TestBIRBytes.program b

/-- BIR carriers whose kernel-evaluable prefixes have equal sizes and differ have different test
encodings, whatever their texts. -/
private theorem bir_ne {profile profile' : Interfaces.Profile} {b : RegistryBIR profile}
    {b' : RegistryBIR profile'} (sizes : (birPrefix b).size = (birPrefix b').size)
    (differ : birPrefix b ≠ birPrefix b') : testClaimCodec.bir b ≠ testClaimCodec.bir b' := by
  intro same
  unfold birPrefix at sizes differ
  have prefixes := congrArg (·.extract 0 (trapTableBytes b.sites ++ TestBIRBytes.program b).size) same
  simp only [testClaimCodec, ← ByteArray.append_assoc] at prefixes
  rw [ByteArray.extract_append_eq_left rfl, ByteArray.extract_append_eq_left sizes] at prefixes
  exact differ prefixes

/-- The registered checked runs of `return 20 + 22` and `return 20 + 21` at that profile: both
BIR trap tables empty, the first's output trap table empty, and kernel-evaluable BIR prefixes of
equal size that differ. -/
private theorem answerPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource = .ok b ∧
      (a.output.sites.size == 0 && a.bir.sites.size == 0 && b.bir.sites.size == 0 &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered unchecked runs of the two overflow programs at that profile: one entry in
each BIR trap table and in each output trap table; the outputs' trap-table encodings differ, and
the kernel-evaluable BIR prefixes have equal sizes and differ. -/
private theorem overflowPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 1 && b.bir.sites.size == 1 &&
        a.output.sites.size == 1 && b.output.sites.size == 1 &&
        decide (testCodec.sites a.output.sites ≠ testCodec.sites b.output.sites) &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- **BIR carrier substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered overflow run's BIR carrier is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly
        ({ · with bir := testCodec.hash .bir (testClaimCodec.bir overflow.bir) })) := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, sizesO⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizesO
  exact trapTableBytes_ne _ _ sizesA.1.1.1.2 sizesO.1.1.1.1.1.1 (congrArg Digest.bytes h.2.1.2.2.2.1)

/-- **Trap-table substitution.** The receipt of the registered answer run whose certificate
records the trap-table digest of the registered overflow run's output is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := testCodec.hash .siteTable (testCodec.sites overflow.output.sites) }
        | other => other }) := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, sizesO⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizesO
  have differ := trapTableBytes_ne ByteArray.empty ByteArray.empty sizesA.1.1.1.1 sizesO.1.1.1.1.2
  simp only [ByteArray.append_empty] at differ
  exact differ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.2.1)

/-! #### Content-sensitive substitutions

The two controls above tell the registered carriers apart only by their trap tables' entry
counts. These pin the content the digests encode.

* The registered checked runs of `return 20 + 22` and `return 20 + 21` have identical trap
  tables (both empty: each discharges its one overflow check) and instruction streams that
  differ in an add operand. Recording the second's BIR digest in the first's certificate is
  refused by the full receipt check, so a BIR encoder that records only the trap table
  (`trapTableBytes b.sites`), or only its entry count, fails this control.
* The registered unchecked runs of the overflow program above and of `return 255 + 1` each have
  one trap-table entry, at different operations and spans, in their BIR carriers and in their
  outputs. Recording the second's trap-table digest in the first's certificate is refused, so a
  trap-table encoder that records only the entry count fails this control. Recording the
  second's BIR digest is refused too; a BIR encoder's trap-table part is not isolated by it,
  since each trap entry's origin is also its operation's in the instruction stream, so no pair
  of registered carriers differs in trap entries alone.

The registered checked runs these controls evaluate have empty trap tables, so no checked run
hosts a same-count, different-entry substitution under `RegistryReceiptChecks`, whose last
conjunct is the checked run (`InstanceRunAt`). The trap-table content controls are therefore
stated on `PreLinkEnvelope`, the conjunct of `RegistryReceiptChecks` that carries every digest
equation, at the registered unchecked runs' certificates, which pass it
(`registeredEnvelope`). -/

/-- **BIR content substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is identical
(both empty), is refused. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.bir answer.output assembly
        ({ · with bir := testCodec.hash .bir (testClaimCodec.bir other.bir) })) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.1.2.2.2.1).symm

/-- The certificate of a registered build passes the envelope: schema version, identity, LCB
lowering path, BIR digest and LCB inputs. -/
private theorem registeredEnvelope (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    PreLinkEnvelope testClaimCodec receiptContext input
      (registeredCertificate input bir output (registeredBuild output assembly)) bir output
      (registeredBuild output assembly) :=
  ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩

/-- The registered unchecked overflow run's certificate passes the envelope. -/
example : ∃ a : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample,
    Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
    ∀ assembly, PreLinkEnvelope testClaimCodec receiptContext overflowInput
      (registeredCertificate overflowInput a.bir a.output (registeredBuild a.output assembly))
      a.bir a.output (registeredBuild a.output assembly) :=
  let ⟨a, _, ranA, _, _⟩ := overflowPairLCB
  ⟨a, ranA, registeredEnvelope overflowInput a.bir a.output⟩

/-- **Trap-table content substitution.** The certificate of the registered unchecked overflow
run that records the trap-table digest of the registered unchecked run of `return 255 + 1`,
whose trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ PreLinkEnvelope testClaimCodec receiptContext overflowInput
      ({ registeredCertificate overflowInput overflow.bir overflow.output
          (registeredBuild overflow.output assembly) with
        inputs := match (registeredCertificate overflowInput overflow.bir overflow.output
            (registeredBuild overflow.output assembly)).inputs with
          | .lcb i => .lcb { i with siteTable := testCodec.hash .siteTable (testCodec.sites other.output.sites) }
          | inputs => inputs })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨⟨_, differ⟩, _⟩, _⟩ := test
  exact differ (congrArg Digest.bytes h.2.2.2.2.2.2.2.2.1).symm

/-- **BIR substitution between same-count trap tables.** The certificate of the registered
unchecked overflow run that records the BIR digest of the registered unchecked run of
`return 255 + 1`, whose BIR trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) :
    ¬ PreLinkEnvelope testClaimCodec receiptContext overflowInput
      ({ registeredCertificate overflowInput overflow.bir overflow.output
          (registeredBuild overflow.output assembly) with
        bir := testCodec.hash .bir (testClaimCodec.bir other.bir) })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.2.2.1).symm

/-! LLVM pre-link controls: the certificate of a registered LLVM output and build passes
`RegistryLLVMPreLinkChecks`; changing any one of its four LLVM input digests is refused. -/

/-- A test build of a registered LLVM output: two objects, their ordered link inputs and the
linked image. -/
private def registeredLLVMBuild : Premises.RegistryLLVMBuild :=
  ⟨⟨#[1]⟩, ⟨#[2]⟩, [⟨#[1]⟩, ⟨#[2]⟩], answerImage⟩

/-- The pre-link certificate at the native profile `native` of a registered LLVM output and
build: the test certificate with that profile and its tools pinned under the test resolver, the
input's identity, the module digests of the output's exact bytes (`LLVMInput.bytesAt`), the
build's object and link-input digests. -/
private def registeredLLVMCertificate (native : ImageTheorem.Profile) {profile : Interfaces.Profile}
    (input : Stages.Input) (bir : RegistryBIR profile) (output : Interfaces.LLVMInput profile)
    (build : Premises.RegistryLLVMBuild) (manifest : Driver.Project.ManifestIdentity := .absent) :
    PreLinkCertificate :=
  { testPreLink with
    profile := native
    tools := native.tools.map fun pin => ⟨pin, ⟨pin.tool.toUTF8⟩⟩
    identity := ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
      testCodec.hash .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩
    bir := testCodec.hash .bir (testClaimCodec.bir bir)
    inputs := .llvm ⟨testCodec.hash .llvmModule (output.bytesAt .component),
      testCodec.hash .llvmModule (output.bytesAt .launcher), testEvidence,
      testCodec.hash .objectFile build.componentObject, testCodec.hash .objectFile build.launcherObject⟩
    orderedLinkInputs := build.linkInputs.map (testCodec.hash .linkInput) }

open Interfaces in
/-- **Positive LLVM pre-link witness at the registered boundary.** For every native profile,
every project manifest that resolves to the manifest identity and the supported language-rules
version, which the certificate records, and the SSA work limit the profile records, and every
successful registered checked run on the LLVM profile it selects, the certificate at that
profile of the run's BIR carrier, its output and the build passes the LLVM pre-link checks
against the test context. -/
private theorem registeredLLVMPreLinkChecks (native : ImageTheorem.Profile) (input : Stages.Input)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage native.maxSSAWork)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile native)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile native))
      .checked input.stageSource = .ok c) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input manifest
      (registeredLLVMCertificate native input c.bir c.output registeredLLVMBuild identity) c.bir c.output
      registeredLLVMBuild := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, ⟨?_, ?_⟩, rfl, ⟨c, ran, rfl, rfl⟩,
    project, rfl⟩
  · change List.map _ (List.map _ native.tools) = native.tools
    rw [List.map_map]
    exact List.map_id _
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨invocation.tool.toUTF8, rfl, rfl⟩

/-! #### Shared claim and codec selection

The certificate's recorded claim and profile select the instance and the codec from the
registration (`Driver.selectClaim`). The checked Slice 0 LLVM claim selects the build's instance and the
test codec; a claim in another format, at another evidence version, for another statement or
key, a profile of the other backend and an unregistered slice are refused at selection, and a
certificate recording such a claim fails the selected checks. -/

-- The registered LLVM claim selects the checked LLVM instance and the registered codec.
example (native : ImageTheorem.Profile) :
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
      (testClaim .llvm) = .ok (testSelection .llvm) := rfl

-- Another format, evidence version, statement or key is refused at selection, by the claim check:
-- the registered claim (the baseline above) is selected at the same key, registry and profile.
example (native : ImageTheorem.Profile) :
    let refused : Except Concrete.Refusal (ClaimSelection (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩) :=
      .error (.internal "the claim, format or evidence version is not the key's registered claim")
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with format := testCodec.version + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with statement := (testClaim .lcb).statement } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (testClaim .lcb) = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (Driver.slice0Claim testCodec.version ⟨ConcreteSpec.StageInterface.slice0, .llvm, .unchecked⟩) =
      refused :=
  ⟨rfl, rfl, rfl, rfl, rfl⟩

-- A profile of the other backend is no full profile of the key's backend; a slice without a
-- registered instance is refused by the instance selection; and a registration whose claim is not
-- in its codec's format is refused by the well-formedness check, at the baseline's key, profile
-- and claim.
example (native : ImageTheorem.Profile) :
    Driver.ProfileFor.select? (checkedKey .llvm).backend (Premises.RegistryLCBProfile native) = none ∧
    Driver.selectClaim testClaims ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩
        ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with key := ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩ } =
      .error (.internal "no registered instance for slice 1") ∧
    Driver.selectClaim { testClaims with format := fun c => c.codec.version + 1 } (checkedKey .llvm)
        ⟨Premises.RegistryLLVMProfile native, rfl⟩ (testClaim .llvm) =
      .error (.internal "the key's registered claim is not of its key and its codec's format") :=
  ⟨rfl, rfl, rfl⟩

open Interfaces in
/-- **Positive LLVM pre-link replay at the shared selection.** The registered certificate's claim
and profile select the build's instance and the registered codec, and pass the checks. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage native.maxSSAWork)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile native)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile native))
      .checked input.stageSource = .ok c) :
    SelectedLLVMPreLinkChecks testClaims .checked testContext input manifest
      (registeredLLVMCertificate native input c.bir c.output registeredLLVMBuild identity) c.bir c.output
      registeredLLVMBuild :=
  ⟨testSelection .llvm, rfl, registeredLLVMPreLinkChecks native input project ran⟩

/-- A certificate recording the registered claim at another evidence version is refused at the
shared selection, whatever its other fields. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ SelectedLLVMPreLinkChecks testClaims .checked testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        claim := { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } }
      bir output registeredLLVMBuild := by
  rintro ⟨_, selected, _⟩
  cases selected

/-- At a selection, a certificate recording another claim than the selected one is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        claim := testClaim .lcb }
      bir output registeredLLVMBuild :=
  fun h => by cases h.2.2.2.2.2.2.2.2.2

/-- The LLVM pre-link check of the registered certificate with its LLVM inputs changed by `f`. -/
private abbrev llvmChecksWith (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native))
    (f : LLVMInputs → LLVMInputs) : Prop :=
  RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
    { registeredLLVMCertificate native input bir output registeredLLVMBuild with
      inputs := match (registeredLLVMCertificate native input bir output registeredLLVMBuild).inputs with
        | .llvm i => .llvm (f i)
        | other => other }
    bir output registeredLLVMBuild

/-- An LLVM certificate whose BIR digest is not that of the run's BIR carrier is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        bir := ⟨testClaimCodec.bir bir ++ ⟨#[0]⟩⟩ } bir output registeredLLVMBuild :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1)

/-- A component-module digest of other bytes than the output's component module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with componentModule := ⟨output.bytesAt .component ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.1)

/-- A launcher-module digest of other bytes than the output's launcher module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with launcherModule := ⟨output.bytesAt .launcher ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.1)

/-- A component-object digest of other bytes than the build's component object is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with componentObject := ⟨registeredLLVMBuild.componentObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.2.1)

/-- A launcher-object digest of other bytes than the build's launcher object is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with launcherObject := ⟨registeredLLVMBuild.launcherObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.2.2)

/-- Swapping the two module digests is refused whenever the output's two modules differ. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native))
    (differ : output.bytesAt .component ≠ output.bytesAt .launcher) :
    ¬ llvmChecksWith native input bir output
      (fun i => { i with componentModule := i.launcherModule, launcherModule := i.componentModule }) :=
  fun h => differ (congrArg Digest.bytes h.2.2.2.2.1.1).symm

/-- The refusal certificate of `input` refusing with `refusal` at `stage`. -/
private def refusalCertificate (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal)
    (manifest : Driver.Project.ManifestIdentity := .absent) : RefusalCertificate :=
  ⟨testCodec.version, ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
    testCodec.hash .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩, stage, refusal,
    [⟨0, .refusal, .kernelChecked testEvidence, []⟩]⟩

private theorem singleRefusalOrdered :
    OrderedGraph [(⟨0, .refusal, .kernelChecked testEvidence, []⟩ : EvidenceNode)] := by
  refine ⟨by decide, by decide, ?_⟩
  intro node member
  rcases List.mem_singleton.mp member with rfl
  exact ⟨List.nodup_nil, fun _ h => by cases h⟩

/-- **Positive refusal witness at the registered boundary.** A refusal that replays at a stage
and profile, against a project manifest that resolves to a manifest identity, the supported
language-rules version and the stage's SSA work limit, gives a certificate recording them that
passes the registered refusal checks. -/
private theorem registeredRefusalChecks (input : Stages.Input) {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {stage : RefusalStage} {refusal : Refusal} (replayed : RegistryRefusalAt input stage refusal)
    (project : stage.ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage) :
    RegistryRefusalChecks testCodec testContext input manifest
      (refusalCertificate input stage refusal identity) := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, singleRefusalOrdered,
    ⟨testEvidence, ⟨_, List.Mem.head _, rfl, rfl⟩, ⟨replayed, trivial⟩⟩, ?_, project⟩
  intro node member
  rcases List.mem_singleton.mp member with rfl
  rfl

/-- A stage `concrete build` selects at the effective SSA work limit of `manifest`, recorded with
the identity and version `manifest` resolves to, matches the project. -/
theorem RefusalStage.Selects.projectMatches {backend : Interfaces.BackendKind}
    {target : Backend.LCB.Target} {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork : Nat}
    (resolved : Certificate.ProjectMatches manifest identity version ssaWork) :
    ∀ {stage : RefusalStage}, stage.Selects backend target ssaWork →
      stage.ProjectMatches manifest identity version
  | .shared, _ => by
    change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
    rw [resolved]; rfl
  | .target _ _, selected => by
    change _ = _ at selected
    subst selected
    exact resolved

/-- Every refusal of `concrete build` on a project, at the effective SSA work limit its root
manifest resolves to (`Driver.Project.resolve`, as the CLI runs it), has a certificate, recording
the manifest identity and version that resolution gives and a stage that build selects, that
passes the registered refusal checks against that manifest. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    {manifest : Option ByteArray} {resolution : Driver.Project.Resolution}
    (resolved : Driver.Project.resolve manifest = .ok resolution) {refusal : Refusal}
    (refused : Driver.build backend target (Driver.ssaWorkOf resolution.settings) input.stageSource =
      .error refusal) :
    ∃ stage, stage.Selects backend target (Driver.ssaWorkOf resolution.settings) ∧
      RegistryRefusalChecks testCodec testContext input manifest
        (refusalCertificate input stage refusal resolution.identity) := by
  have project : ProjectMatches manifest resolution.identity ConcreteSpec.Project.supportedLanguage
      (Driver.ssaWorkOf resolution.settings) := by
    unfold ProjectMatches manifestSelection
    rw [resolved, ← Driver.Project.resolve_supported resolved]
    rfl
  obtain ⟨stage, selected, replayed⟩ := RegistryRefusalAt.of_build refused
  exact ⟨stage, selected, registeredRefusalChecks input replayed (selected.projectMatches project)⟩

/-- A refusal certificate naming another refusal than the replayed one at the same stage is
refused. -/
example (input : Stages.Input) {stage : RefusalStage} {refusal other : Refusal}
    (replayed : RegistryRefusalAt input stage refusal) (differs : other ≠ refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none (refusalCertificate input stage other) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨same, _⟩⟩, _⟩
  cases stage with
  | shared =>
    change Driver.sourcePhase _ = _ at same replayed
    rw [replayed] at same
    exact differs (Except.error.inj same).symm
  | target profile stage =>
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    obtain ⟨admitted', failure', source', staged', rendered'⟩ := same
    rw [source] at source'; cases source'
    rw [staged] at staged'; cases staged'
    exact differs (rendered'.symm.trans rendered)

/-- Another refusal-certificate schema version is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none
      { refusalCertificate input stage refusal with schemaVersion := testCodec.version + 1 } :=
  fun h => Nat.succ_ne_self _ h.1

/-- A refusal certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none
      { refusalCertificate input stage refusal with
        identity := { (refusalCertificate input stage refusal).identity with
          compiler := ⟨"other compiler".toUTF8⟩ } } :=
  fun h => (by decide : "other compiler".toUTF8 ≠ "test compiler".toUTF8) (congrArg Digest.bytes h.2.1.2.2.1)

/-! #### Stage and profile binding

The witness is the LLVM invocation whose BIR frame-slot bound is zero: `return 20 + 22` needs one
slot, so the registered target phase at that profile refuses at BIR construction with
`backendResource "LLVM" "BIR slots" 1 0`. Each control keeps that refusal and changes only the
recorded stage or only the recorded profile. -/

/-- The LLVM production profile of `concrete build --backend llvm` on x86_64 Linux. -/
private abbrev llvmProduction : Interfaces.Profile :=
  Driver.productionProfile .llvm .x86_64Linux Driver.productionSSAWork

/-- That profile with a BIR frame-slot bound of zero. -/
private abbrev llvmNoSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
private abbrev llvmOneSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 1 }

/-- The LCB production profile with a BIR frame-slot bound of zero. -/
private abbrev lcbNoSlot : Interfaces.Profile :=
  { Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork with maxBIRSlots := 0 }

private abbrev slotRefusal : Refusal := .backendResource "LLVM" "BIR slots" 1 0

/-- At the zero-slot LLVM profile the registered target phase refuses `return 20 + 22` at BIR
construction with the LLVM slot refusal. -/
private theorem answerNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal llvmNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- At the zero-slot LCB profile it refuses at the same stage, naming the LCB backend. -/
private theorem answerLCBNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production lcbNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal lcbNoSlot.backend = .backendResource "LCB" "BIR slots" 1 0 :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- At the LLVM production profile the target phase succeeds. -/
private theorem answerLLVMProduction :
    ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmProduction) admitted = .ok output :=
  Driver.KernelEval.target_ok_of_sparse (by decide +kernel)

/-- At the one-slot LLVM profile the target phase succeeds. -/
private theorem answerOneSlot :
    ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmOneSlot) admitted = .ok output :=
  Driver.KernelEval.target_ok_of_sparse (by decide +kernel)

/-- The certificate of the zero-slot LLVM invocation's refusal at BIR construction passes. -/
example : RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal) :=
  registeredRefusalChecks answerInput answerNoSlot projectMatches_standalone

/-- A target-phase replay at a profile where the target phase succeeds fails. -/
private theorem target_ok_not_replayed {profile : Interfaces.Profile} {stage : Driver.TargetStage}
    {refusal : Refusal}
    (ok : ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production profile) admitted = .ok output) :
    ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target profile stage) refusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', output, source', staged'⟩ := ok
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'

/-- Stage only: the same refusal and profile recorded at another target-phase stage is refused. -/
example (stage : Driver.TargetStage) (other : stage ≠ .birSlots) :
    ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target llvmNoSlot stage) slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', _, source', staged', _⟩ := answerNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  exact other rfl

/-- Stage only: the same refusal recorded at the source phase is refused (the source phase
succeeds). -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput .shared slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨replayed, _⟩⟩, _⟩
  obtain ⟨_, _, source, _⟩ := answerNoSlot
  change Driver.sourcePhase _ = _ at replayed
  rw [source] at replayed; cases replayed

/-- Profile only: the same refusal and stage recorded at the LLVM production profile is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmProduction .birSlots) slotRefusal) :=
  target_ok_not_replayed answerLLVMProduction

/-- Profile only, the resource limit alone: the same refusal and stage recorded at the LLVM
profile whose slot bound is one instead of zero is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmOneSlot .birSlots) slotRefusal) :=
  target_ok_not_replayed answerOneSlot

/-- Profile only, the backend alone: the same refusal and stage recorded at the zero-slot LCB
profile is refused (that profile's refusal names LCB). -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target lcbNoSlot .birSlots) slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, failure, source, staged, rendered⟩, _⟩⟩, _⟩
  obtain ⟨admitted', failure', source', staged', rendered'⟩ := answerLCBNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  have same := rendered'.symm.trans rendered
  exact absurd same (by decide)

/-! #### Profile binding of pre-link certificates

A pre-link check states the carriers at the profile its certificate records and requires them to
be the selected run's there (`InstanceRunAt`). That binds each recorded field only as the run
reads it: the recorded target selects the run's emitter, so a target that disagrees with the run
is refused; the BIR slot bound is a lower bound the run enforces, so a recorded bound below the
program's frame is refused (the run refuses there) while any bound the frame fits passes with the
same run (the one-slot certificate below); and the image stack bound is not read by the run, so
these checks do not bind it and a certificate recording any image stack bound passes
(`registeredLLVMPreLinkChecks` holds at every native profile). The stack budget is bound with its
enforcement at the image step (`Premises.Slice0LCBImage`, ISS-0157). The witnesses are the LLVM
invocations of `return 20 + 22` at the production profile, at a slot bound of one and at a slot
bound of zero (which the registered target phase refuses, `answerNoSlot`). Each control changes
only the certificate's recorded profile. -/

/-- A target phase that refuses at `profile` leaves the checked route there without carriers. -/
private theorem no_carriers_of_refusal {profile : Interfaces.Profile} {input : Stages.Input}
    {admitted : ConcreteSpec.StageInterface.Admitted
      (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)}
    {stage : Driver.TargetStage} {failure : Driver.Failure}
    (source : Driver.sourcePhase input.stageSource = .ok admitted)
    (staged : Driver.stagedAfterAdmission (Driver.production profile) admitted = .error (stage, failure))
    (c : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile) :
    Driver.carriers (Driver.production profile) .checked input.stageSource ≠ .ok c := by
  intro ran
  have front : Driver.front (Driver.production profile) input.stageSource = .ok admitted := by
    unfold Driver.sourcePhase Driver.sourcePhaseOf at source
    change (Driver.front (Driver.production (Driver.productionProfile .lcb .x86_64Linux
      Driver.productionSSAWork)) input.stageSource).mapError _ = _ at source
    rw [Driver.front_production profile (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork)]
    revert source
    cases Driver.front (Driver.production (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork)) input.stageSource with
    | error _ => intro source; cases source
    | ok _ => intro source; cases source; rfl
  rw [Driver.carriers_checked, front] at ran
  have after : (Driver.afterAdmissionCarriers (Driver.production profile) admitted).map
      Driver.Carriers.output = .ok c.output := by
    change Driver.afterAdmissionCarriers _ admitted = .ok c at ran
    rw [ran]; rfl
  rw [Driver.afterAdmissionCarriers_output, ← Driver.stagedAfterAdmission_mapError, staged] at after
  cases after

/-- The native profile that selects the LLVM production profile at the production SSA budget,
with the test tools. -/
private abbrev nativeProduction : Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
    sampleProfile.tools⟩

/-- That profile with a BIR frame-slot bound of zero. -/
private abbrev nativeNoSlot : Profile := { nativeProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
private abbrev nativeOneSlot : Profile := { nativeProduction with maxBIRSlots := 1 }

/-- That profile targeting aarch64 macOS. -/
private abbrev nativeMacos : Profile := { nativeProduction with target := .aarch64Macos }

example : Premises.RegistryLLVMProfile nativeProduction = llvmProduction := rfl
example : Premises.RegistryLLVMProfile nativeNoSlot = llvmNoSlot := rfl
example : Premises.RegistryLLVMProfile nativeOneSlot = llvmOneSlot := rfl

/-- The registered checked LLVM runs of `return 20 + 22` and `return 20 + 21` at the production
profile: both BIR trap tables empty, and kernel-evaluable BIR prefixes of equal size that
differ. -/
private theorem answerPairLLVM :
    ∃ a b, Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 0 && b.bir.sites.size == 0 &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered unchecked LLVM run of the overflow program there: one trap-table entry. -/
private theorem overflowLLVMCarriers :
    ∃ c, Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource = .ok c ∧
      (c.bir.sites.size == 1) = true :=
  carriers_of_eval (by decide +kernel)

/-- The registered checked LLVM run of `return 20 + 22` at the one-slot profile succeeds. -/
private theorem answerOneSlotCarriers :
    ∃ c, Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c ∧
      true = true :=
  carriers_of_eval (test := fun _ => true) (by decide +kernel)

/-- The certificate of the registered answer run at the production profile passes at the shared
selection: the kernel-evaluated run's BIR carrier and its ordered module bytes
(`LLVMInput.bytesAt`) bind to the selected claim and codec. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction,
    SelectedLLVMPreLinkChecks testClaims .checked testContext
    answerInput none (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, testSelection .llvm, rfl,
    registeredLLVMPreLinkChecks nativeProduction answerInput projectMatches_standalone ran⟩

/-- **BIR carrier substitution (LLVM).** The certificate of the registered answer run that records
the BIR digest of the registered overflow run's BIR carrier is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource =
      .ok overflow) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput answer.bir answer.output registeredLLVMBuild with
        bir := testCodec.hash .bir (testClaimCodec.bir overflow.bir) }
      answer.bir answer.output registeredLLVMBuild := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLLVM
  obtain ⟨o, ranO, sizeO⟩ := overflowLLVMCarriers
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizeO
  exact trapTableBytes_ne _ _ sizesA.1.1.1 sizeO (congrArg Digest.bytes h.2.2.2.1)

/-- **BIR content substitution (LLVM).** The certificate of the registered answer run that
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is identical
(both empty), is refused, so a BIR encoder that records only the trap table, or only its entry
count, fails this control. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource =
      .ok other) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput answer.bir answer.output registeredLLVMBuild with
        bir := testCodec.hash .bir (testClaimCodec.bir other.bir) }
      answer.bir answer.output registeredLLVMBuild := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLLVM
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.2.2.1).symm

/-- The LLVM module header for a target, as `LLVMInput.bytesAt` renders it. -/
private def llvmHeader (target : Backend.LCB.Target) : String :=
  let profile : Interfaces.Profile := ⟨.llvm, target, 0, 0, 0⟩
  s!"target datalayout = \"{profile.llvmDataLayout}\"\ntarget triple = \"{profile.llvmTriple}\"\n"

/-- The module bytes at a profile are its target's header followed by the rendered module. -/
private theorem bytesAt_header {profile : Interfaces.Profile} (output : Interfaces.LLVMInput profile)
    (role : Interfaces.LLVMRole) :
    output.bytesAt role = (llvmHeader profile.backendTarget ++
      Backend.LLVM.render (output.moduleAt role).items).toUTF8 := rfl

/-- Byte strings that begin with two strings and agree agree on any common prefix of both. -/
private theorem toUTF8_prefix {s t rest rest' : String} {k : Nat}
    (same : (s ++ rest).toUTF8 = (t ++ rest').toUTF8) (hs : k ≤ s.toUTF8.size) (ht : k ≤ t.toUTF8.size) :
    s.toUTF8.extract 0 k = t.toUTF8.extract 0 k := by
  have prefixes := congrArg (·.extract 0 k) same
  simp only [String.toUTF8_eq_toByteArray, String.toByteArray_append, ByteArray.extract_append] at prefixes
  simp only [String.toUTF8_eq_toByteArray] at hs ht ⊢
  simpa only [Nat.sub_eq_zero_of_le hs, Nat.sub_eq_zero_of_le ht, Nat.zero_sub, ByteArray.extract_same,
    ByteArray.append_empty] using prefixes

/-- Module bytes rendered for x86-64 Linux are never module bytes rendered for aarch64 macOS:
their data layouts differ in the object format (`e-m:e` against `e-m:o`). -/
private theorem bytesAt_x86_ne_macos {p q : Interfaces.Profile} (x86 : p.backendTarget = .x86_64Linux)
    (macos : q.backendTarget = .aarch64Macos) (output : Interfaces.LLVMInput p)
    (output' : Interfaces.LLVMInput q) (role role' : Interfaces.LLVMRole) :
    output.bytesAt role ≠ output'.bytesAt role' := by
  intro same
  rw [bytesAt_header, bytesAt_header, x86, macos] at same
  have prefixes := toUTF8_prefix (k := 26) same (by decide +kernel) (by decide +kernel)
  exact absurd prefixes (by decide +kernel)

/-- Profile only, the target alone: the certificate of a registered LLVM run at the production
profile with only its recorded target changed to aarch64 macOS is refused, for every BIR
carrier and output at the profile it then selects: its module digests are of bytes
rendered for x86-64 Linux. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile nativeProduction)}
    (_ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile nativeProduction))
      .checked input.stageSource = .ok c)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile nativeMacos))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile nativeMacos)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate nativeProduction input c.bir c.output registeredLLVMBuild with
        profile := nativeMacos } bir output registeredLLVMBuild :=
  fun h => bytesAt_x86_ne_macos rfl rfl c.output output .component .component
    (congrArg Digest.bytes h.2.2.2.2.1.1)

/-- Profile only, the slot bound alone: the certificate of the registered answer run at the
production profile with only its recorded slot bound changed to zero is refused for every BIR
carrier and output, because the registered run at the zero-slot profile refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (_ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild with
        profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged run ran

/-- The certificate of the registered one-slot answer run at the one-slot profile passes. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext
    answerInput none (registeredLLVMCertificate nativeOneSlot answerInput c.bir c.output registeredLLVMBuild)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerOneSlotCarriers
  ⟨c, registeredLLVMPreLinkChecks nativeOneSlot answerInput projectMatches_standalone ran⟩

/-- **The one-slot output with a zero-slot certificate.** The certificate of the registered
answer run at the one-slot profile, with its recorded profile the zero-slot profile that the
registered driver refuses, is refused for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot}
    (_ran : Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeOneSlot answerInput c.bir c.output registeredLLVMBuild with
        profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged run ran

/-! #### Manifest identity, language-rules version and SSA work limit binding

A certificate records the replayed project's manifest identity (`BuildIdentity.manifest`), its
effective language-rules version (`BuildIdentity.languageRules`) and its SSA work limit
(`Profile.maxSSAWork`), and the replay binds all three to the replayed project's root manifest
through the compiler's own resolver (`ProjectMatches`, `Driver.Project.resolve`). The limit controls
use one tick above the default, which also admits `return 20 + 22`, so each refusal below comes
from the binding alone: at that limit the registered run succeeds and, with a manifest selecting
it, the certificate passes. The version controls change only the recorded version of a
certificate that passes, and the identity controls only the manifest's bytes or their presence.
Each control records the identity of the manifest it is replayed against unless the identity is
what it changes. -/

open Driver.Project (ManifestIdentity) in
/-- The identity a test certificate records for `manifest` (`ManifestIdentity.of?`). -/
private def recorded (manifest : Option ByteArray) : ManifestIdentity :=
  (ManifestIdentity.of? manifest).getD .absent

/-- A manifest whose bytes decode to the supported version and the SSA work limit `ticks`, and whose
digest SHA-256 computes, binds its identity, the supported version and the effective limit, through
the resolver (`Driver.Project.resolve_ok`). Controls evaluate the decoding (`cbv`) and the digest
(`decide +kernel`) apart. -/
private theorem projectMatches_of {bytes : ByteArray} {ticks : Option Nat}
    (decodes : (Driver.Project.decodeManifest bytes).toOption.map
      (fun d => (d.1, d.2.ssaWorkTicks)) = some (ConcreteSpec.Project.supportedLanguage, ticks))
    (hashed : (Driver.Project.ManifestIdentity.of? (some bytes)).isSome = true) :
    ProjectMatches (some bytes) (recorded (some bytes)) ConcreteSpec.Project.supportedLanguage
      (ticks.getD Driver.productionSSAWork) := by
  cases decoded : Driver.Project.decodeManifest bytes with
  | error _ => simp [decoded, Except.toOption] at decodes
  | ok d =>
    obtain ⟨version, settings⟩ := d
    simp only [decoded, Except.toOption, Option.map_some, Option.some.injEq, Prod.mk.injEq] at decodes
    obtain ⟨rfl, ticksEq⟩ := decodes
    obtain ⟨identity, hash⟩ := Option.isSome_iff_exists.mp hashed
    unfold ProjectMatches manifestSelection recorded
    rw [Driver.Project.resolve_ok decoded hash, hash]
    simp [Except.toOption, Driver.ssaWorkOf, ticksEq]

/-- A pinned root manifest whose remaining text is `rest`. -/
private def pinned (rest : String) : Option ByteArray :=
  some ("language-rules-version = \"0.1\"\n" ++ rest).toUTF8

/-- Pinned manifests whose rest is an inline table (raw strings: the source scanner reads a brace in
an ordinary string as an interpolation). -/
private def inlineRaised : Option ByteArray := pinned r#"budgets = {ssa-work-ticks=64000001}
"#
private def inlineEmpty : Option ByteArray := pinned r#"budgets = {}
"#
private def inlineDependencies : Option ByteArray := pinned r#"dependencies = {}
"#
private def inlineZero : Option ByteArray := pinned r#"budgets = { ssa-work-ticks = 0 }
"#

/-- The root manifest that raises the SSA work limit one tick above the default. -/
private def raisedManifest : Option ByteArray := pinned "[budgets]\nssa-work-ticks = 64000001\n"

private theorem raisedManifest_project :
    ProjectMatches raisedManifest (recorded raisedManifest) ConcreteSpec.Project.supportedLanguage
      (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (by cbv) (by decide +kernel)

/-- The raised limit written through a dotted key and as an inline table: TOML 1.0.0 defines the
same table, so both select the raised limit, as the header form does, and differ from it only in
the manifest identity. -/
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000001\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000001\n")) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (by cbv) (by decide +kernel)
example : ProjectMatches inlineRaised
    (recorded inlineRaised) ConcreteSpec.Project.supportedLanguage
    (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (by cbv) (by decide +kernel)

/-! A pin alone, an omitted key, an empty `[budgets]` table, written as a header or as an inline table,
and the explicit default in each TOML integer form (decimal, with underscores, hexadecimal) give
single-file mode's version and limit
(`projectMatches_standalone`), so they select identical profiles; every TOML string form of the pin
decodes to the same version. They differ from single-file mode only in the manifest identity they
bind. The resolver refuses an empty manifest (no pin), a malformed or wrongly typed pin, an unknown
table and an integer outside the TOML grammar, so none of them binds a certificate. Each is
evaluated on its own. -/

example : ProjectMatches (pinned "") (recorded (pinned "")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "[budgets]\n") (recorded (pinned "[budgets]\n"))
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64000000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64000000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 64_000_000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 64_000_000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches (pinned "budgets.ssa-work-ticks = 0x3D09000\n")
    (recorded (pinned "budgets.ssa-work-ticks = 0x3D09000\n")) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := some 64000000) (by cbv) (by decide +kernel)
example : ProjectMatches inlineEmpty (recorded inlineEmpty)
    ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : ProjectMatches (some "language-rules-version = '0.1'\n".toUTF8)
    (recorded (some "language-rules-version = '0.1'\n".toUTF8)) ConcreteSpec.Project.supportedLanguage
    Driver.productionSSAWork := projectMatches_of (ticks := none) (by cbv) (by decide +kernel)
example : manifestSelection (some "".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = \"0.01\"\n".toUTF8) = none := by cbv
example : manifestSelection (some "language-rules-version = 1\n".toUTF8) = none := by cbv
example : manifestSelection (pinned "[policy]\n") = none := by cbv
example : manifestSelection (pinned "[tool]\n") = none := by cbv
example : manifestSelection inlineDependencies = none := by cbv
example : manifestSelection (pinned "workspace.members = []\n") = none := by cbv
example : manifestSelection inlineZero = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 1__0\n") = none := by cbv
example : manifestSelection (pinned "budgets.ssa-work-ticks = 01\n") = none := by cbv

/-- The raising manifest without its pin. -/
private def unpinnedRaised : Option ByteArray := some "[budgets]\nssa-work-ticks = 64000001\n".toUTF8

/-- The raising manifest pinning the unsupported version 0.2. -/
private def unsupportedRaised : Option ByteArray :=
  some "language-rules-version = \"0.2\"\n[budgets]\nssa-work-ticks = 64000001\n".toUTF8

private theorem unpinnedRaised_refused : manifestSelection unpinnedRaised = none := by cbv
private theorem unsupportedRaised_refused : manifestSelection unsupportedRaised = none := by cbv

/-- A manifest pinning 0.2 with a table only a later version could define is refused, by the pin
gate, before its tables are read. -/
example : manifestSelection (some "language-rules-version = \"0.2\"\n[policy]\nx = 1\n".toUTF8) = none := by
  cbv

/-! The bounded parse reads the whole TOML 1.0.0 grammar before the pin gate (ISS-0162 closed): a
0.2 pin beside a float, a date-time or an array of tables is refused at the pin gate, for its pin,
and under the 0.1 pin a float or a date-time assigned to `budgets.ssa-work-ticks` is a value
refusal at its whole value and an array of tables at the budgets path an unknown item. -/
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\n[policy]\nx = 1.5\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\nx = 1979-05-27T07:32:00Z\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.2\"\n[[workspace.members]]\nname = 'a'\n".toUTF8 with
    | .error (.languagePin (.unsupported ⟨0, 2⟩ ⟨0, 1⟩) ⟨25, 30⟩) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.1\"\nbudgets.ssa-work-ticks = 1.5\n".toUTF8 with
    | .error (.schema (.ssaWorkTicks .float ⟨56, 59⟩)) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest
    "language-rules-version = \"0.1\"\nbudgets.ssa-work-ticks = 1979-05-27\n".toUTF8 with
    | .error (.schema (.ssaWorkTicks .localDate ⟨56, 66⟩)) => true
    | _ => false) = true := by cbv
open Driver.Project (decodeManifest) in
example : (match decodeManifest "language-rules-version = \"0.1\"\n[[budgets]]\n".toUTF8 with
    | .error (.schema (.unknown (.arrayTable ["budgets"]) ⟨33, 40⟩)) => true
    | _ => false) = true := by cbv

/-- The native and LLVM production profiles at the raised limit. -/
private abbrev nativeRaised : Profile := { nativeProduction with maxSSAWork := Driver.productionSSAWork + 1 }
private abbrev llvmRaised : Interfaces.Profile := { llvmProduction with maxSSAWork := Driver.productionSSAWork + 1 }

example : Premises.RegistryLLVMProfile nativeRaised = llvmRaised := rfl

/-- The registered checked LLVM run of `return 20 + 22` at the raised limit succeeds. -/
private theorem answerRaisedCarriers :
    ∃ c, Driver.carriers (Driver.production llvmRaised) .checked answerInput.stageSource = .ok c ∧
      true = true :=
  carriers_of_eval (test := fun _ => true) (by decide +kernel)

/-- At the raised limit, against a manifest that selects it, the certificate passes. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerRaisedCarriers
  ⟨c, registeredLLVMPreLinkChecks nativeRaised answerInput raisedManifest_project ran⟩

/-- **Recorded limit only.** The same certificate recording single-file mode's absent manifest,
replayed against single-file mode with the default limit, is refused although both limits admit the
program. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild)
      c.bir c.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2.2.2.2.1

/-- **Manifest limit only.** The certificate of the registered answer run at the production profile,
recording the raising manifest's identity, replayed against the raising manifest is refused,
although that run passes against the default. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2.2.2.2.1

/-- **Missing or unsupported pin.** The certificate that passes against the raising manifest is
refused when that manifest lacks its pin or pins version 0.2, even recording that manifest's
identity: the resolver refuses both. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unpinnedRaised
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded unpinnedRaised))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unsupportedRaised
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded unsupportedRaised))
      c.bir c.output registeredLLVMBuild :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2.2.2.2.1⟩

/-- **Recorded version only.** The certificate of the registered answer run at the production
profile, which passes in single-file mode, is refused there once it records version 0.2, although
the program still compiles at the recorded profile. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild with
        identity := { (registeredLLVMCertificate nativeProduction answerInput c.bir c.output
          registeredLLVMBuild).identity with languageRules := ⟨0, 2⟩ } }
      c.bir c.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork) (by decide) h.2.2.2.2.2.2.2.2.1

/-! The identity controls replay the registered answer run's certificate at the production profile
against the pin-only manifest `pinnedOnly`, its copy `spacedOnly` with one space before the line
break, and single-file mode. All three select version 0.1 and the default limit, so only the
recorded manifest identity tells them apart. -/

/-- The pin-only manifest and its whitespace-only variant. -/
private def pinnedOnly : Option ByteArray := pinned ""
private def spacedOnly : Option ByteArray := some "language-rules-version = \"0.1\" \n".toUTF8

private theorem pinnedOnly_project :
    ProjectMatches pinnedOnly (recorded pinnedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)

private theorem spacedOnly_project :
    ProjectMatches spacedOnly (recorded spacedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (by cbv) (by decide +kernel)

/-- The pin-only manifest with only its pin changed: removed (the empty manifest), or requesting
the unsupported version 0.2. Read past the pin gate, both would select the default limit, so the
pin gate alone refuses them. -/
private def unpinnedOnly : Option ByteArray := some "".toUTF8
private def unsupportedOnly : Option ByteArray := some "language-rules-version = \"0.2\"\n".toUTF8

private theorem unpinnedOnly_refused : manifestSelection unpinnedOnly = none := by cbv
private theorem unsupportedOnly_refused : manifestSelection unsupportedOnly = none := by cbv

/-- The two manifests' identities differ from each other and from the absent marker. -/
private theorem pinnedOnly_ne_spaced : recorded pinnedOnly ≠ recorded spacedOnly := by decide +kernel
private theorem pinnedOnly_ne_absent : recorded pinnedOnly ≠ .absent := by decide +kernel

/-- The certificate recording the pin-only manifest's identity passes against that manifest. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, registeredLLVMPreLinkChecks nativeProduction answerInput pinnedOnly_project ran⟩

/-- **Manifest bytes only.** That certificate is refused against the whitespace-only variant, which
selects the same version and limit: a different manifest. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput spacedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
    h.2.2.2.2.2.2.2.2.1

/-- **Absence only.** It is refused in single-file mode, and the single-file certificate, recording
the absent manifest, is refused against the pin-only manifest: absence is bound. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild)
      c.bir c.output registeredLLVMBuild :=
  ⟨fun h => projectMatches_standalone.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm)
    h.2.2.2.2.2.2.2.2.1,
   fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
    h.2.2.2.2.2.2.2.2.1⟩

/-- The zero-slot LLVM profile at the raised limit, where `return 20 + 22` refuses at BIR
construction with the same refusal. -/
private abbrev llvmRaisedNoSlot : Interfaces.Profile := { llvmRaised with maxBIRSlots := 0 }

private theorem answerRaisedNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmRaisedNoSlot) admitted =
        .error (.birSlots, failure) ∧
      failure.toRefusal llvmRaisedNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- A refusal recorded at the raised limit passes against a manifest that selects it. -/
example : RegistryRefusalChecks testCodec testContext answerInput raisedManifest
    (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
      (recorded raisedManifest)) :=
  registeredRefusalChecks answerInput answerRaisedNoSlot raisedManifest_project

/-- **Recorded limit only (refusal).** Recording the absent manifest and replayed against
single-file mode it is refused, although the refusal replays at the recorded profile. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal) :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2

/-- **Manifest limit only (refusal).** The default-limit refusal certificate, recording the raising
manifest's identity, replayed against the raising manifest is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput raisedManifest
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded raisedManifest)) :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2

/-- **Missing or unsupported pin (refusal).** The refusal certificate that passes against the
raising manifest is refused when that manifest lacks its pin or pins version 0.2. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput unpinnedRaised
      (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unpinnedRaised)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput unsupportedRaised
      (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unsupportedRaised)) :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2⟩

/-- **Recorded version only (refusal).** The zero-slot refusal certificate, which passes in
single-file mode, is refused there once it records version 0.2. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    { refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal with
      identity := { (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal).identity
        with languageRules := ⟨0, 2⟩ } } :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork) (by decide) h.2.2.2.2.2

/-- **Manifest bytes only (refusal).** The zero-slot refusal certificate recording the pin-only
manifest's identity passes against it and is refused against its whitespace-only variant. -/
example : RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput spacedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) :=
  ⟨registeredRefusalChecks answerInput answerNoSlot pinnedOnly_project,
   fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
    h.2.2.2.2.2⟩

/-! A source-phase refusal: the CLI resolves the manifest before the source phase
(`Driver.Project.checkInvocation` in `Main.lean`), so a source-phase refusal certificate is bound
to a manifest the resolver accepts, and its identity, like every other. The refused program uses
an unknown local, refused by the registered source phase, whose refusal the kernel evaluates from
the certified sparse engine (`Driver.KernelEval.source_refusal_of_sparse`). -/

/-- A program the registered source phase refuses. -/
private def unknownLocalInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/unknown.con"
    r#"fn main() -> u8 {
return x;
}
"#.toUTF8).toOption.get (by rfl)

/-- The registered source phase refuses it. -/
private theorem unknownLocalRefused :
    ∃ refusal, Driver.sourcePhase unknownLocalInput.stageSource = .error refusal := by
  have evaluated : (match Driver.KernelEval.phasesSparse llvmProduction unknownLocalInput.stageSource with
      | some (.error _) => true
      | _ => false) = true := by decide +kernel
  split at evaluated
  · next refusal source => exact ⟨refusal, Driver.KernelEval.source_refusal_of_sparse source⟩
  · cases evaluated

/-- **Source-phase refusal.** Its certificate recording the pin-only manifest passes against that
manifest; it is refused against the whitespace-only variant, and against that manifest with only
its pin removed or changed to 0.2, even recording that manifest's identity, because the CLI fails
at resolving the invocation before the source phase runs. -/
example : ∃ refusal,
    RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput spacedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput unpinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded unpinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput unsupportedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded unsupportedOnly)) := by
  obtain ⟨refusal, source⟩ := unknownLocalRefused
  have shared : RefusalStage.ProjectMatches pinnedOnly (recorded pinnedOnly)
      ConcreteSpec.Project.supportedLanguage .shared := by
    change (manifestSelection pinnedOnly).map (fun s => (s.1, s.2.1)) = _
    rw [pinnedOnly_project]; rfl
  refine ⟨refusal, registeredRefusalChecks unknownLocalInput source shared, ?_, ?_, ?_⟩
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection spacedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [spacedOnly_project] at bound
    exact pinnedOnly_ne_spaced (congrArg (·.1) (Option.some.inj bound)).symm
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection unpinnedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unpinnedOnly_refused] at bound
    cases bound
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection unsupportedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unsupportedOnly_refused] at bound
    cases bound

/-- A shared-stage refusal certificate binds only the identity and version its project resolves to. -/
private theorem sharedProjectMatches_ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion} {limit : Nat}
    (resolved : ProjectMatches manifest identity version limit)
    (differs : (identity, version) ≠ (recordedIdentity, recordedVersion)) :
    ¬ RefusalStage.ProjectMatches manifest recordedIdentity recordedVersion .shared := by
  intro h
  change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = _ at h
  rw [resolved] at h
  exact differs (Option.some.inj h)

/-! The remaining replay controls of the manifest identity, on every path that records it: the LLVM
pre-link check, the LCB receipt, target-stage refusal and shared source-phase refusal. A certificate
recording a tampered digest in place of the pin-only manifest's is refused against that manifest;
a certificate recording the pin-only manifest is refused in single-file mode and the reverse; and
the shared source-phase refusal certificate is refused once its recorded version alone changes.
Each control changes only the recorded identity or version, so only `ProjectMatches` refutes it. -/

/-- Thirty-two zero bytes recorded in place of the pin-only manifest's digest. -/
private def tamperedDigest : Driver.Project.ManifestIdentity :=
  .present (ByteArray.mk (Array.replicate 32 0))

private theorem pinnedOnly_ne_tampered : recorded pinnedOnly ≠ tamperedDigest := by decide +kernel

/-- **Tampered digest (LLVM).** -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        tamperedDigest)
      c.bir c.output registeredLLVMBuild :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2.2.2.2.1

/-- **Tampered digest (target-stage refusal).** -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal tamperedDigest) :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2

/-- **Tampered digest, project and single-file swaps and recorded version (shared source-phase
refusal).** For every refusal: a certificate recording the tampered digest is refused against the
pin-only manifest; one recording the pin-only manifest is refused in single-file mode; one
recording the absent manifest is refused against the pin-only manifest; and one recording version
0.2 is refused in single-file mode. -/
example (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal tamperedDigest) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput none
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput none
      { refusalCertificate unknownLocalInput .shared refusal with
        identity := { (refusalCertificate unknownLocalInput .shared refusal).identity
          with languageRules := ⟨0, 2⟩ } } :=
  ⟨fun h => sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same)) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne projectMatches_standalone
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same)) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne projectMatches_standalone (recordedIdentity := .absent)
      (recordedVersion := ⟨0, 2⟩) (by decide) h.2.2.2.2.2⟩

/-- **Project and single-file swaps (target-stage refusal).** The zero-slot refusal certificate
recording the pin-only manifest is refused in single-file mode, and the one recording the absent
manifest is refused against the pin-only manifest. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal) :=
  ⟨fun h => projectMatches_standalone.ne
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2,
   fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
      h.2.2.2.2.2⟩

/-- **Tampered digest, whitespace-only substitution and project-to-single-file swap (LCB
receipt).** For every BIR carrier and output, the receipt of a registered answer run whose
certificate records the tampered digest is refused against the pin-only manifest, one recording
the pin-only manifest is refused against its whitespace-only variant and in single-file mode. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := tamperedDigest } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput spacedOnly
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := recorded pinnedOnly } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := recorded pinnedOnly } })
      bir output (registeredBuild c.output assembly) answerImage :=
  ⟨fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
      h.2.2.2.2.2.2.1,
   fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
      h.2.2.2.2.2.2.1,
   fun h => projectMatches_standalone.ne
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2.2.1⟩

/-- **Recorded limit only (LCB receipt).** A receipt of a registered answer run whose certificate
records only a raised SSA work limit is refused against single-file mode, for every BIR carrier
and output at the profile it then selects. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile
      { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 }))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile
      { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 })) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        ({ · with profile := { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 } }))
      bir output (registeredBuild c.output assembly) answerImage :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2.2.1

/-- **Recorded version only (LCB receipt).** The receipt of a registered answer run, which passes
in single-file mode (`registeredReceiptChecks`), is refused there once its certificate records
version 0.2. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with languageRules := ⟨0, 2⟩ } })
      c.bir c.output (registeredBuild c.output assembly) answerImage :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork) (by decide) h.2.2.2.2.2.2.1

/-- The receipt of a registered answer run recording the pin-only manifest's identity passes against
that manifest, at the receipt profile's default limit, which that manifest selects. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    (replay : ImageBindingReplays testCodec testRegistry ConcreteSpec.StageInterface.slice0 input sampleProfile answerImage
      (.imageValidated .conditionalStack testEvidence)) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools (testNoteFormat answerImage) input
      pinnedOnly (receiptOf input c.bir c.output assembly (recorded pinnedOnly)) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  registeredReceiptChecks input ran assembled replay pinnedOnly_project

/-- **Missing or unsupported pin (LCB receipt).** That passing receipt, with the manifest changed
only in its pin (removed, or requesting 0.2) and the recorded identity updated to the changed
manifest's, is refused for every BIR carrier and output: the limit and every other recorded field
still agree, and the resolver refuses both manifests at the pin gate. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput unpinnedOnly
      (receiptOf answerInput c.bir c.output assembly (recorded unpinnedOnly))
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput unsupportedOnly
      (receiptOf answerInput c.bir c.output assembly (recorded unsupportedOnly))
      bir output (registeredBuild c.output assembly) answerImage :=
  ⟨fun h => ProjectMatches.refused unpinnedOnly_refused h.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedOnly_refused h.2.2.2.2.2.2.1⟩

/-- **Absence only (LCB receipt).** The receipt of a registered answer run, which passes in
single-file mode, is refused against the pin-only manifest, which selects the same version and
limit, for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (receiptOf answerInput c.bir c.output assembly)
      bir output (registeredBuild c.output assembly) answerImage :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
    h.2.2.2.2.2.2.1

/-- The zero-slot LCB profile of the receipt controls. -/
private abbrev sampleNoSlot : Profile := { sampleProfile with maxBIRSlots := 0 }

/-- At the zero-slot LCB profile of the receipt controls the registered target phase refuses
`return 20 + 22` at BIR construction. -/
private theorem answerSampleNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission
        (Driver.production (Premises.RegistryLCBProfile sampleNoSlot)) admitted =
          .error (.birSlots, failure) ∧
      failure.toRefusal .lcb = .backendResource "LCB" "BIR slots" 1 0 :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- Profile only, the slot bound alone (LCB): the receipt of a registered answer run whose
certificate records only a zero slot bound is refused for every BIR carrier and output at the
profile it then selects, because the registered run there refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (_ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok c)
    (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleNoSlot))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleNoSlot)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testRegistry testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly ({ · with profile := sampleNoSlot }))
      bir output (registeredBuild c.output assembly) answerImage := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerSampleNoSlot
  exact no_carriers_of_refusal source staged run ran

open Interfaces in
/-- The registered build's linked image is the image the replay controls start from. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) : (registeredBuild output assembly).image = answerImage := rfl

/-- Unchanged published bytes replay. -/
example : DriverAttestedReplay testExecutionPolicy testNative answerImage answerImage := by
  with_unfolding_all
    exact ⟨testAnchor, ⟨rfl, ⟨0, rfl, rfl⟩, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl,
      fun env _ => (instantRefines _ _ (answerImage, env) (answerImage, env) rfl).1,
      fun env _ => ⟨(instantRefines _ _ (answerImage, env) (answerImage, env) rfl).2, id⟩⟩⟩

private def noteBytes := answerImage ++ "test note".toUTF8

private def changedByNote : TargetReference Unit sampleProfile.target :=
  {testReference with
    decode := fun bytes => some ⟨#[bytes.data[0]?.getD 0]⟩
    process := instant fun (bytes, _) =>
      .returned (if bytes.size == 1 then 42 else 1) ByteArray.empty }

private def noteModels (platform : TargetReference Unit sampleProfile.target) :
    NativeModels Unit sampleProfile platform where
  llvmModule := testNative.llvmModule
  llvmWellFormed := testNative.llvmWellFormed
  lcbBodyAssembly := testNative.lcbBodyAssembly
  lcbAssembly := testNative.lcbAssembly
  objectOperands := testNative.objectOperands
  objects := testNative.objects
  linked := testNative.linked
  loaded := testNative.loaded
  runtime := testNative.runtime
  stackAdequate := testNative.stackAdequate
  launchAdmitted := testNative.launchAdmitted
  osLive := testNative.osLive
  stderrAndExitAvailable := testNative.stderrAndExitAvailable

/-- Altered bytes that decode the same but change the exit status do not replay. -/
example : changedByNote.decode noteBytes = changedByNote.decode answerImage ∧
    ¬ DriverAttestedReplay testExecutionPolicy (noteModels changedByNote) answerImage noteBytes := by
  refine ⟨rfl, ?_⟩
  intro replay
  have ready : RunReady (noteModels changedByNote) noteBytes () := ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩
  have refines := (replay.2.maximal () ready).1
  have observed : changedByNote.process.observes (noteBytes, ()) (.returned 1 ByteArray.empty) :=
    instantObserves _ _
  obtain ⟨state, finite, returned⟩ := observed
  obtain ⟨_, _, linkedResult, _⟩ := refines.1 state _ finite returned
  have conflict : (42 : UInt8) = 1 := (ConcreteSpec.Transition.Observation.returned.inj linkedResult).1
  exact (by decide : (42 : UInt8) ≠ 1) conflict

/-- Suppressing launch admission in the model cannot make replay vacuous. -/
example : ¬ DriverAttestedReplay testExecutionPolicy (profile := sampleProfile) (platform := changedByNote)
    {noteModels changedByNote with launchAdmitted := fun _ _ => False} answerImage noteBytes := by
  intro replay
  have conflict : False = True := congrFun (congrFun replay.1.2.1 noteBytes) ()
  exact Eq.mpr conflict trivial

private def unchangedByNote : TargetReference Unit sampleProfile.target :=
  { changedByNote with process := testReference.process }

/-- With a process that ignores the inserted bytes, the same insertion replays. -/
example : DriverAttestedReplay testExecutionPolicy (noteModels unchangedByNote) answerImage noteBytes := by
  refine ⟨⟨rfl, rfl, rfl, rfl⟩, ⟨rfl, ⟨0, rfl, rfl⟩, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, ?_, ?_⟩⟩
  · intro env _
    exact (instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).1
  · intro env _
    exact ⟨(instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).2,
      fun _ => ⟨_, instantObserves _ (noteBytes, env)⟩⟩

/-- **An absent demand refuses replay**: the replaying insertion above, with the reference changed
only in having no stack demand for either image, is refused, although its readiness and behavior
fields would then hold vacuously (no launch is ready without a demand). -/
example : ¬ DriverAttestedReplay testExecutionPolicy
    (noteModels { unchangedByNote with stackDemand := fun _ => none }) answerImage noteBytes ∧
    ∀ image env, ¬ LaunchReady (noteModels { unchangedByNote with stackDemand := fun _ => none })
      image env :=
  ⟨fun ⟨_, preserved⟩ => (by obtain ⟨_, absent, _⟩ := preserved.demand; cases absent),
   fun _ _ ⟨_, absent, _⟩ => nomatch absent⟩

private def linkedOnlyPolicy : ExecutionPolicy Unit :=
  { testExecutionPolicy with launchAdmitted := fun _ bytes _ => bytes = answerImage }

private def linkedOnlyModels : NativeModels Unit sampleProfile changedByNote :=
  { noteModels changedByNote with launchAdmitted := fun bytes _ => bytes = answerImage }

/-- The same verifier policy admits the linked bytes and refuses the altered bytes. -/
example : RunReady linkedOnlyModels answerImage () ∧
    ¬ DriverAttestedReplay linkedOnlyPolicy linkedOnlyModels answerImage noteBytes := by
  have linkedReady : RunReady linkedOnlyModels answerImage () :=
    ⟨⟨0, rfl, trivial, rfl⟩, trivial, trivial⟩
  refine ⟨linkedReady, ?_⟩
  intro replay
  have finalReady := (replay.2.runReady ()).mp linkedReady
  obtain ⟨⟨_, _, _, admitted⟩, _⟩ := finalReady
  exact (by decide : noteBytes ≠ answerImage) admitted

private def unestablishedStackPolicy : ExecutionPolicy Unit :=
  { linkedOnlyPolicy with stackAdequate := fun _ _ _ _ => False }

private def unestablishedStackModels : NativeModels Unit sampleProfile changedByNote :=
  { linkedOnlyModels with stackAdequate := fun _ _ _ => False }

/-- With stack adequacy open on both images, both readiness implications are
vacuous. Replay still rejects the altered bytes on admission alone. -/
example :
    unestablishedStackPolicy.launchAdmitted sampleProfile answerImage () ∧
    ¬ unestablishedStackPolicy.launchAdmitted sampleProfile noteBytes () ∧
    (∀ image env, ¬ LaunchReady unestablishedStackModels image env) ∧
    (∀ image env, ¬ RunReady unestablishedStackModels image env) ∧
    ¬ DriverAttestedReplay unestablishedStackPolicy unestablishedStackModels answerImage noteBytes := by
  have refuses : noteBytes ≠ answerImage := by decide
  refine ⟨rfl, refuses, fun _ _ ⟨_, _, never, _⟩ => never, fun _ _ ⟨⟨_, _, never, _⟩, _⟩ => never, ?_⟩
  intro replay
  exact refuses ((replay.2.admission ()).mp rfl)

end Sanity

end Concrete.Certificate
