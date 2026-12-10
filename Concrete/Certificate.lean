import Concrete.Theorem
import Concrete.Premises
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
  /-- The project's resolved `[policy] max-stack-bytes` budget (`Driver.imageStackBytesOf`),
  recorded separately from `profile.maxImageStackBytes` (fixed at the 8 MiB OS-provisioning
  allowance for `P_image_stack`; 2026-12-09 interim Coordinator Ruling under Amendment 2026-12-06). -/
  policyMaxStackBytes : Nat := Driver.productionImageStackBytes

/-- Where `concrete build`'s checked route refused: in the source phase, which is the same at
every profile and backend (`Driver.front_production`, `Driver.Failure.toRefusal_fromFront`), or
at a stage of the target phase (`Driver.TargetStage`) run at the selected registered profile,
which fixes the backend, the target and every resource limit, together with the project's
resolved `[policy] max-stack-bytes` budget (`policyMaxStackBytes`, kept separate from
`profile.maxImageStackBytes`). -/
inductive RefusalStage where
  | shared
  | target (profile : Interfaces.Profile) (stage : Driver.TargetStage)
      (policyMaxStackBytes : Nat := Driver.productionImageStackBytes)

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
dependency list, which is never inferred from the receipt's declared premises. -/
def ImageClaim.proposition {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (claim : ImageClaim)
    (n : NativeModels Env profile reference) (path : String) (core : Elab.Output)
    (exe : ByteArray) : Prop :=
  (∃ decoded, reference.decode exe = some decoded) ∧
  (∃ env, RunReady n exe env) ∧ ImageCorrect n admittedCoreSemantics path core exe ∧
  match claim with
  | .conditionalStack => True
  | .provedStack => ImageStackAdequate n exe

/-- The replayed proved-stack proposition establishes the catalog proposition of
`P_image_stack` (`ImageStackAdequate`) for the exact executable. -/
theorem ImageClaim.checkedStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {path : String} {core : Elab.Output} {exe : ByteArray}
    {codec : Codec} {digest : Digest .evidence}
    (checked : Checked codec digest (ImageClaim.provedStack.proposition n path core exe)) :
    ImageStackAdequate n exe :=
  checked.1.2.2.2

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
the registered run's refusal at the recorded stage and profile (`RegistryRefusalChecks`). What
still needs the run's values (frontend, BIR and backend correspondence evidence and the
image-validated claim over the source program) stays with ISS-0157. -/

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

/-- Note insertion preserves decoding, launch admission independently of stack
adequacy, and the verifier's readiness and behavior guarantees, from the linked image to
the published executable. -/
structure ImagePreserved {Env : Type} {profile : Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    (linked exe : ByteArray) : Prop where
  decoding : platform.decode exe = platform.decode linked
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
published bytes preserve the linked image. The image-validated binding also replays its
claim over the source program, which stays with ISS-0157. -/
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
runs before compilation), giving the manifest's identity, the selected language-rules version,
the effective SSA work limit (`Driver.ssaWorkOf`), and the effective image stack budget
(`Driver.imageStackBytesOf`); none if the boundary refuses the manifest, for instance for a missing
or unsupported pin. -/
def manifestSelection (manifest : Option ByteArray) :
    Option (Driver.Project.ManifestIdentity × ConcreteSpec.Project.LanguageRulesVersion × Nat × Nat) :=
  (Driver.Project.resolve manifest).toOption.map fun r =>
    (r.identity, r.version, Driver.ssaWorkOf r.settings, Driver.imageStackBytesOf r.settings)

/-- A recorded manifest identity, language-rules version, SSA work limit and image stack budget are
the replayed project's. A certificate recording another manifest, version or limit is refused even
when the program would compile under both (docs/decisions.md#amendment-2026-12-06-stack-budget). -/
def ProjectMatches (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork : Nat)
    (imageStackBytes : Nat := Driver.productionImageStackBytes) : Prop :=
  manifestSelection manifest = some (identity, version, ssaWork, imageStackBytes)

instance (manifest : Option ByteArray) (identity : Driver.Project.ManifestIdentity)
    (version : ConcreteSpec.Project.LanguageRulesVersion) (ssaWork imageStackBytes : Nat) :
    Decidable (ProjectMatches manifest identity version ssaWork imageStackBytes) :=
  inferInstanceAs (Decidable (_ = _))

/-- Single-file mode records the absent manifest, the supported version, the default SSA work
limit, and the default 8 MiB image stack budget. -/
theorem projectMatches_standalone :
    ProjectMatches none .absent ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork
      Driver.productionImageStackBytes := rfl

/-- A project that selects `identity`, `version`, `limit` and `stackLimit` binds no other recorded
quadruple. -/
theorem ProjectMatches.ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion}
    {limit recorded stackLimit recordedStack : Nat}
    (resolved : ProjectMatches manifest identity version limit stackLimit)
    (differs : (identity, version, limit, stackLimit) ≠
      (recordedIdentity, recordedVersion, recorded, recordedStack)) :
    ¬ ProjectMatches manifest recordedIdentity recordedVersion recorded recordedStack := fun h =>
  differs (Option.some.inj (resolved.symm.trans h))

/-- A manifest the boundary refuses binds no recorded identity, version, SSA limit or stack budget. -/
theorem ProjectMatches.refused {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork imageStackBytes : Nat}
    (refused : manifestSelection manifest = none) :
    ¬ ProjectMatches manifest identity version ssaWork imageStackBytes := by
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
* The project's `[policy] max-stack-bytes` budget (`Driver.imageStackBytesOf`) is recorded
  separately in `policyMaxStackBytes` and bound by `ProjectMatches`
  (`docs/decisions.md#amendment-2026-12-06-stack-budget`), while `profile.maxImageStackBytes`
  remains fixed at the 8 MiB OS-provisioning allowance (`Driver.productionImageStackBytes`) so
  `P_image_stack` (`ImageStackAdequate`) is never instantiated with the user's policy budget
  (2026-12-09 interim Coordinator Ruling). -/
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
  ProjectMatches manifest c.identity.manifest c.identity.languageRules c.profile.maxSSAWork
    c.policyMaxStackBytes ∧
  c.claim = sel.claim ∧
  c.profile.maxImageStackBytes = Driver.productionImageStackBytes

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
  | .target profile stage _, refusal => ∃ admitted failure,
    Driver.sourcePhase input.stageSource = .ok admitted ∧
    Driver.stagedAfterAdmission (Driver.production profile) admitted = .error (stage, failure) ∧
    failure.toRefusal profile.backend = refusal

/-- The stages `concrete build --backend backend` on `target` at the effective SSA work limit
`ssaWork` and resolved `[policy] max-stack-bytes` budget `policyStackBytes` can record: the
source phase, or a target-phase stage at the production profile (whose `maxImageStackBytes`
stays fixed at `Driver.productionImageStackBytes`) and `policyStackBytes`. -/
def RefusalStage.Selects (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (ssaWork : Nat) (policyStackBytes : Nat := Driver.productionImageStackBytes) :
    RefusalStage → Prop
  | .shared => True
  | .target profile _ recordedPolicyStack =>
    profile = Driver.productionProfile backend target ssaWork ∧
    recordedPolicyStack = policyStackBytes

/-- A replayed refusal at a stage `concrete build` selects is that build's refusal. -/
theorem RegistryRefusalAt.build {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    {backend : Interfaces.BackendKind} {target : Backend.LCB.Target}
    {ssaWork policyStackBytes : Nat}
    (replayed : RegistryRefusalAt input stage refusal)
    (selected : stage.Selects backend target ssaWork policyStackBytes) :
    Driver.build backend target ssaWork input.stageSource = .error refusal := by
  rw [Driver.build_eq_phases]
  cases stage with
  | shared =>
    change Driver.sourcePhase input.stageSource = .error refusal at replayed
    rw [replayed]; rfl
  | target profile stage _ =>
    obtain ⟨hProf, _⟩ := selected
    subst hProf
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    rw [source]
    change (Driver.afterAdmission (Driver.production (Driver.productionProfile backend target ssaWork)) admitted).mapError (Driver.Failure.toRefusal backend) = _
    rw [Driver.afterAdmission_error_of_staged staged, ← rendered]
    rfl

/-- Every refusal of `concrete build` replays at a stage that build selects. -/
theorem RegistryRefusalAt.of_build {input : Stages.Input} {refusal : Refusal}
    {backend : Interfaces.BackendKind} {target : Backend.LCB.Target}
    {ssaWork : Nat} (policyStackBytes : Nat := Driver.productionImageStackBytes)
    (refused : Driver.build backend target ssaWork input.stageSource = .error refusal) :
    ∃ stage, stage.Selects backend target ssaWork policyStackBytes ∧
      RegistryRefusalAt input stage refusal := by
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
      exact ⟨.target (Driver.productionProfile backend target ssaWork) stage policyStackBytes,
        ⟨rfl, rfl⟩, admitted, failure, source, staged, rfl⟩

/-- A recorded refusal stage, manifest identity and language-rules version against the replayed
project's `manifest`: the manifest resolves to that identity and version (the CLI resolves it
before the source phase, so a source-phase refusal also requires a manifest the CLI accepts), and
a target-phase stage binds its SSA work limit and `policyMaxStackBytes` via `ProjectMatches`
while keeping `profile.maxImageStackBytes` at `Driver.productionImageStackBytes`. -/
def RefusalStage.ProjectMatches (manifest : Option ByteArray)
    (identity : Driver.Project.ManifestIdentity) (version : ConcreteSpec.Project.LanguageRulesVersion) :
    RefusalStage → Prop
  | .shared => (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
  | .target profile _ policyMaxStackBytes =>
    Certificate.ProjectMatches manifest identity version profile.maxSSAWork policyMaxStackBytes ∧
    profile.maxImageStackBytes = Driver.productionImageStackBytes

/-- A stage `concrete build` selects at the effective SSA work limit and image stack budget of
`manifest`, recorded with the identity and version `manifest` resolves to, matches the project. -/
theorem RefusalStage.Selects.projectMatches {backend : Interfaces.BackendKind}
    {target : Backend.LCB.Target} {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {ssaWork policyStackBytes : Nat}
    (resolved : Certificate.ProjectMatches manifest identity version ssaWork policyStackBytes) :
    ∀ {stage : RefusalStage}, stage.Selects backend target ssaWork policyStackBytes →
      stage.ProjectMatches manifest identity version
  | .shared, _ => by
    change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
    rw [resolved]; rfl
  | .target _ _ _, selected => by
    obtain ⟨hProf, hPolicy⟩ := selected
    subst hProf; subst hPolicy
    exact ⟨resolved, rfl⟩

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
(`ProjectMatches` against the root `manifest`). The frontend, BIR and backend
correspondence evidence, the certificate's own evidence-graph shape over those obligations
and the image-validated replay stay with ISS-0157. The certificate's recorded claim is the
selection's, and every codec is the selection's (`Driver.selectClaim`, `SelectedReceiptChecks`). -/
def RegistryReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext)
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
    r.certificate.profile.maxSSAWork r.certificate.policyMaxStackBytes ∧
  r.certificate.claim = sel.claim ∧
  r.certificate.profile.maxImageStackBytes = Driver.productionImageStackBytes

/-- Receipt replay at the shared selection: the certificate's recorded claim and the LCB profile
its recorded profile selects choose the instance and the codec from the registration
(`Driver.selectClaim`), and the receipt passes the checks at that selection. -/
def SelectedReceiptChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (tools : NativeTools) (format : NoteFormat)
    (input : Stages.Input) (manifest : Option ByteArray) (r : Receipt)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .lcb, route⟩
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    RegistryReceiptChecks ctx tools format input manifest r sel bir output build exe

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

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- the controls in `ConcreteChecks.Certificate` unfold these definitions, so their equation lemmas
-- are realized here, once, and every importer shares one realization.
#guard_msgs (drop info) in #print axioms OrderedGraph.eq_1
#guard_msgs (drop info) in #print axioms HasDependencies.eq_1
#guard_msgs (drop info) in #print axioms HasEvidence.eq_1
#guard_msgs (drop info) in #print axioms ImageBinding.openPremises.eq_1
#guard_msgs (drop info) in #print axioms ImageBinding.openPremises.eq_2
#guard_msgs (drop info) in #print axioms ImageDependencies.eq_1
#guard_msgs (drop info) in #print axioms ImageDependencies.eq_2
#guard_msgs (drop info) in #print axioms manifestSelection.eq_1

end Concrete.Certificate
