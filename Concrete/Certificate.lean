import Concrete.Theorem
import Concrete.Premises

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

/-- Identity common to the pre-link certificate and the receipt. -/
structure BuildIdentity where
  source : Digest .source
  compiler : Digest .compiler
  spec : Digest .spec
  sourcePath : String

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

/-- A refused compilation's evidence binds the exact source and typed refusal. It has no
successful BIR or image attachment. -/
inductive RefusalStage where
  | shared
  | lcbPreparation (profile : Profile)
  | birSlotLimit (profile : Profile) (backend : Backend)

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

/-- The canonical codec and evidence reader implement this interface in step 5.
The replay relation refers to evidence bytes for a particular kernel proposition. -/
structure Codec where
  version : Nat
  hash : (domain : DigestDomain) → ByteArray → Digest domain
  bir : Concrete.BIR.Program → ByteArray
  lcbFunction : LeanCompilerBackend.Verified.Source.Function → ByteArray
  lcbJob : LeanCompilerBackend.Verified.FunctionJob → ByteArray
  sites : Interfaces.TrapTable → ByteArray
  certificate : PreLinkCertificate → ByteArray
  note : ExecutableNote → ByteArray
  refusal : RefusalCertificate → ByteArray
  evidence : Digest .evidence → Prop → Prop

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
`PreLinkEnvelope`), composed as `RegistryReceiptChecks`, and refusal certificates against
the registered build's refusal (`RegistryRefusalChecks`). What still needs the run's values
(frontend, BIR and backend correspondence evidence, the refusal certificate's scalar stage
field, and the image-validated claim over the source program) stays with ISS-0157. -/

/-- Pre-link tool validation on the registered LCB route: the certificate's pins resolve in
the replay context to the digests it records, its link-input digests are the build's, and
the context's resolver attests every tool step of the handoff from the exact registered
output to the build. -/
def PreLinkToolsMatch {maxWork : Nat} (codec : Codec) (ctx : ReplayContext) (tools : NativeTools)
    (c : PreLinkCertificate) (output : Interfaces.LCBInput (Premises.RegistryLCBProfile c.profile maxWork))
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

/-- The pre-link certificate's fields that do not name the scalar run: its schema version,
its build identity against the input and the context, its LCB lowering path for the
profile's target, and its LCB inputs against the registered output and build. -/
def PreLinkEnvelope {profile : Interfaces.Profile} (codec : Codec) (ctx : ReplayContext)
    (input : Stages.Input) (c : PreLinkCertificate) (output : Interfaces.LCBInput profile)
    (build : Premises.RegistryLCBBuild) : Prop :=
  c.schemaVersion = codec.version ∧ IdentityMatches codec ctx input c.identity ∧
  c.loweringPath = lcbPath c.profile.target ∧ RegistryInputsMatch codec c.inputs output build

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

/-- Pre-link validation of an LLVM certificate at the registered LLVM output, independent of
the LLVM tool handoff (no registered LLVM handoff proposition exists, ISS-0157): its schema
version, its build identity against the input and the context, the LLVM lowering path, its LLVM
inputs against the registered output and build (`RegistryLLVMInputsMatch`), its tool pins
against the context (`ToolPinsMatch`) and its link-input digests against the build's. -/
def RegistryLLVMPreLinkChecks {profile : Interfaces.Profile} (codec : Codec) (ctx : ReplayContext)
    (input : Stages.Input) (c : PreLinkCertificate) (output : Interfaces.LLVMInput profile)
    (build : Premises.RegistryLLVMBuild) : Prop :=
  c.schemaVersion = codec.version ∧ IdentityMatches codec ctx input c.identity ∧
  c.loweringPath = .llvm ∧ RegistryLLVMInputsMatch codec c.inputs output build ∧
  ToolPinsMatch codec ctx c ∧ c.orderedLinkInputs = build.linkInputs.map (codec.hash .linkInput)

/-- Refusal-certificate validation at the registered boundary: the schema version is the
codec's, the identity is the input's and the context's, the graph is ordered, every node is a
refusal node, and one kernel-checked node replays that `concrete build`'s registered checked
run (`Driver.build`) of the input at the production profile of `backend` on `target` refuses
with exactly the certificate's refusal. The certificate's `stage` field indexes the retired
scalar stages and is not read (ISS-0157). -/
def RegistryRefusalChecks (codec : Codec) (ctx : ReplayContext) (input : Stages.Input)
    (backend : Interfaces.BackendKind) (target : Backend.LCB.Target) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = codec.version ∧ IdentityMatches codec ctx input c.identity ∧
  OrderedGraph c.evidenceGraph ∧
  Replays codec c.evidenceGraph .refusal
    (match Driver.build backend target input.stageSource with
     | .error r => r = c.refusal
     | .ok _ => False) ∧
  ∀ node ∈ c.evidenceGraph, node.obligation = .refusal

/-- A refusal certificate with an empty evidence graph replays no refusal. -/
example (codec : Codec) (ctx : ReplayContext) (input : Stages.Input)
    (backend : Interfaces.BackendKind) (target : Backend.LCB.Target) (c : RefusalCertificate)
    (empty : c.evidenceGraph = []) : ¬ RegistryRefusalChecks codec ctx input backend target c := by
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
(`NoteMatches`) and the evidence graph (`ReceiptGraphChecks`). The frontend, BIR and backend
correspondence evidence, the certificate's own evidence-graph shape over those obligations
and the image-validated replay stay with ISS-0157. -/
def RegistryReceiptChecks {maxWork : Nat} (codec : Codec) (ctx : ReplayContext)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (r : Receipt)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile maxWork))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ReceiptEnvelope codec ctx exe r ∧
  PreLinkEnvelope codec ctx input r.certificate output build ∧
  PreLinkToolsMatch codec ctx tools r.certificate output build ∧
  NoteMatches codec format r.certificate .lcb build.image exe r.note ∧
  ReceiptGraphChecks r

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

private def testCodec : Codec where
  version := 1
  hash _ bytes := ⟨bytes⟩
  bir p := (reprStr p).toUTF8
  lcbFunction _ := ByteArray.empty
  lcbJob _ := ByteArray.empty
  sites _ := ByteArray.empty
  certificate _ := ByteArray.empty
  note _ := "test note".toUTF8
  refusal _ := ByteArray.empty
  evidence _ _ := True

private def testContext : ReplayContext :=
  ⟨"test compiler".toUTF8, "test spec".toUTF8, testResolve, [], []⟩

private def testPreLink : PreLinkCertificate :=
  ⟨1, ⟨⟨answerInput.source⟩, ⟨testContext.compiler⟩, ⟨testContext.spec⟩, answerInput.path⟩,
    sampleProfile, .llvm, ⟨ByteArray.empty⟩,
    .llvm ⟨⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩, testEvidence, ⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩⟩,
    [], sampleProfile.tools.map (fun pin => ⟨pin, ⟨pin.tool.toUTF8⟩⟩),
    [⟨0, .frontend, .kernelChecked testEvidence, []⟩,
     ⟨1, .bir, .kernelChecked testEvidence, [0]⟩,
     ⟨2, .llvmPrint, .kernelChecked testEvidence, [1]⟩,
     ⟨3, .toolHandoffs, .driverAttested, [2]⟩]⟩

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
     ⟨5, .external .launch, .openPremise ExternalPremise.launch.name, []⟩,
     ⟨6, .external .osLiveness, .openPremise ExternalPremise.osLiveness.name, []⟩,
     ⟨7, .external .stderrProgress, .openPremise ExternalPremise.stderrProgress.name, []⟩,
     ⟨8, .external .isa, .openPremise ExternalPremise.isa.name, []⟩,
     ⟨9, .external .buildOrchestration, .openPremise ExternalPremise.buildOrchestration.name, []⟩,
     ⟨10, .external .digestBinding, .openPremise ExternalPremise.digestBinding.name, []⟩] := rfl

private theorem testProvedPremises : ImageClaim.openPremises .llvm .provedStack =
    [.loader, .launch, .osLiveness, .stderrProgress, .isa, .buildOrchestration, .digestBinding] := rfl

private theorem testConditionalPremises : ImageClaim.openPremises .llvm .conditionalStack =
    [.loader, .imageStack, .launch, .osLiveness, .stderrProgress, .isa, .buildOrchestration, .digestBinding] := rfl

/-! ### Controls at the registered evidence boundary -/

open Interfaces in
/-- The test build of a registered LCB output: the tool outputs the test models fix, with
`answerImage` as the linked image. -/
private def registeredBuild {maxWork : Nat}
    (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    Premises.RegistryLCBBuild :=
  ⟨pinnedLCBRevision.getD "", LeanCompilerBackend.Verified.compilerBuildIdentity, assembly.toUTF8,
    output.runtimeInput, answerImage, ⟨#[4]⟩, [answerImage, ⟨#[4]⟩], answerImage⟩

private def registeredPreLink (build : Premises.RegistryLCBBuild) : PreLinkCertificate :=
  { testPreLink with
    loweringPath := lcbPath sampleProfile.target
    orderedLinkInputs := build.linkInputs.map (testCodec.hash .linkInput) }

open Interfaces in
/-- Every successful registered run whose body the in-process assembler accepts has a build
whose handoff the pinned test tools attest under the pinned resolver. -/
private theorem registeredToolsMatch {maxWork : Nat} (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)}
    (_ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Premises.RegistryLCBProfile sampleProfile maxWork)) route).run input = .ok output)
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
example {maxWork : Nat} (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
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
example {maxWork : Nat} (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
    (assembly : String) :
    let build := registeredBuild output assembly
    NoteMatches testCodec (testNoteFormat build.image) (registeredPreLink build) .lcb build.image
      (build.image ++ "test note".toUTF8) (some ⟨"test note".toUTF8⟩) :=
  ⟨rfl, rfl, rfl⟩

open Interfaces in
/-- A substituted note digest does not match. -/
example {maxWork : Nat} (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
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
example {maxWork : Nat} (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
    (assembly : String) :
    let build := registeredBuild output assembly
    ¬ NoteMatches testCodec (testNoteFormat build.image) (registeredPreLink build) .lcb build.image
      (wrongImage ++ "test note".toUTF8) (some ⟨"test note".toUTF8⟩) := by
  intro _ h
  exact (by decide : wrongImage ++ "test note".toUTF8 ≠ answerImage ++ "test note".toUTF8) h.2.2

private def conditionalGraph (deps : List Nat) : List EvidenceNode :=
  testOpenNodes ++
    [⟨11, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩,
     ⟨12, .finalImage, .kernelChecked testEvidence, deps⟩]

private def conditionalReceipt (deps : List Nat) : Receipt :=
  ⟨1, ⟨answerImage⟩, none, testPreLink, ⟨testCodec.certificate testPreLink⟩,
    .imageValidated .conditionalStack testEvidence, conditionalGraph deps,
    factsFromEvidence (testPreLink.evidenceGraph ++ conditionalGraph deps),
    ImageClaim.openPremises .llvm .conditionalStack, [], []⟩

/-- The final image depends on the frontend and on every open premise of its binding. -/
example : ReceiptGraphChecks (conditionalReceipt [0, 4, 5, 6, 7, 8, 9, 10, 11]) := by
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
example : ¬ ReceiptGraphChecks (conditionalReceipt [0, 4, 5, 6, 7, 8, 9, 10]) := by
  intro valid
  obtain ⟨_, _, _, _, _, _, deps, _⟩ := valid
  have missing : 11 ∈ ([0, 4, 5, 6, 7, 8, 9, 10] : List Nat) :=
    (deps ⟨12, .finalImage, .kernelChecked testEvidence, [0, 4, 5, 6, 7, 8, 9, 10]⟩
      (by simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq]) rfl
      ⟨11, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩
      (by simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq])).mpr
      (by decide)
  exact (by decide : 11 ∉ ([0, 4, 5, 6, 7, 8, 9, 10] : List Nat)) missing

/-- A replay context with one replay command per pinned tool and a non-empty execution-trust
list, so that the envelope's replay and trust fields are constrained. Its resolver is the test
resolver. -/
private def receiptContext : ReplayContext :=
  { testContext with
    commands := testPreLink.tools.map (⟨·, "."⟩)
    executionTrust := ["test execution trust"] }

private theorem conditionalPremisesLCB :
    ImageClaim.openPremises (lcbPath sampleProfile.target) .conditionalStack =
      [.loader, .imageStack, .launch, .osLiveness, .stderrProgress, .isa, .buildOrchestration,
        .digestBinding] := rfl

/-- The pre-link certificate of a registered build of `input`: its identity is the input's and
the test context's, and its LCB inputs, including the trap-table digest, are the output's and
the build's. The checked adapter and profile evidence are placeholders (ISS-0157). -/
private def registeredCertificate {profile : Interfaces.Profile} (input : Stages.Input)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : PreLinkCertificate :=
  { registeredPreLink build with
    identity := ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
      testCodec.hash .spec testContext.spec, input.path⟩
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
  let graph := conditionalGraph [0, 4, 5, 6, 7, 8, 9, 10, 11]
  ⟨testCodec.version, testCodec.hash .executable build.image, none, c,
    testCodec.hash .preLinkCertificate (testCodec.certificate c),
    .imageValidated .conditionalStack testEvidence, graph,
    factsFromEvidence (c.evidenceGraph ++ graph),
    ImageClaim.openPremises c.loweringPath .conditionalStack,
    receiptContext.executionTrust, receiptContext.commands⟩

/-- The receipt of the registered build of `input`'s run. -/
private abbrev receiptOf {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
    (assembly : String) : Receipt :=
  registeredReceipt (registeredCertificate input output (registeredBuild output assembly))
    (registeredBuild output assembly)

open Interfaces in
/-- **Positive receipt witness at the registered boundary.** For every successful registered
run whose body the in-process assembler accepts, the receipt of its build passes the receipt
and certificate envelopes, tool-pin and handoff, note and evidence-graph checks against the
replay context. -/
private theorem registeredReceiptChecks {maxWork : Nat} (route : Route) (input : Stages.Input)
    {output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)}
    (ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Premises.RegistryLCBProfile sampleProfile maxWork)) route).run input.stageSource = .ok output)
    {assembly : String} (assembled : Backend.EmitLCB.assemble output = .ok assembly) :
    RegistryReceiptChecks testCodec receiptContext testTools (testNoteFormat answerImage) input
      (receiptOf input output assembly) output (registeredBuild output assembly) answerImage := by
  refine ⟨⟨rfl, rfl, rfl, rfl, rfl⟩,
    ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩,
    registeredToolsMatch route ran assembled, ⟨rfl, rfl⟩, ?_⟩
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
private abbrev checksOf {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
    (assembly : String) (r : Receipt)
    (same : r.certificate.profile = sampleProfile := by rfl) : Prop :=
  RegistryReceiptChecks (maxWork := maxWork) testCodec receiptContext testTools
    (testNoteFormat answerImage) input r (same ▸ output) (registeredBuild output assembly) answerImage

/-- Another receipt schema version is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      { receiptOf input output assembly with schemaVersion := testCodec.version + 1 } := by
  intro h
  exact Nat.succ_ne_self _ h.1.1

/-- An executable digest of other bytes than the published executable is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      { receiptOf input output assembly with executable := testCodec.hash .executable wrongImage } := by
  intro h
  exact (by decide : wrongImage ≠ answerImage) (congrArg Digest.bytes h.1.2.1)

/-- A pre-link certificate digest other than the receipt certificate's is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      { receiptOf input output assembly with certificateDigest := ⟨"other certificate".toUTF8⟩ } := by
  intro h
  exact (by decide : "other certificate".toUTF8 ≠ ByteArray.empty) (congrArg Digest.bytes h.1.2.2.1)

/-- Replay commands other than the context's are refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly { receiptOf input output assembly with replay := [] } := by
  intro h
  have same : ([] : List ReplayCommand).length = receiptContext.commands.length :=
    congrArg List.length h.1.2.2.2.1
  exact (by decide : (0 : Nat) ≠ sampleProfile.tools.length) same

/-- An execution-trust list other than the context's is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly { receiptOf input output assembly with executionTrust := [] } := by
  intro h
  exact List.cons_ne_nil _ _ h.1.2.2.2.2.symm

/-- The registered build's receipt with its certificate changed by `f`. -/
private abbrev withCertificate {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String)
    (f : PreLinkCertificate → PreLinkCertificate) : Receipt :=
  registeredReceipt (f (registeredCertificate input output (registeredBuild output assembly)))
    (registeredBuild output assembly)

/-- Another certificate schema version is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly ({ · with schemaVersion := testCodec.version + 1 })) := by
  intro h
  exact Nat.succ_ne_self _ h.2.1.1

/-- A certificate naming another source path than the input's is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly fun c =>
        { c with identity := { c.identity with sourcePath := input.path ++ "x" } }) := by
  intro h
  have same : input.path ++ "x" = input.path := h.2.1.2.1.2.1
  have length := congrArg String.length same
  simp [String.length_append] at length

/-- A certificate naming another compiler digest than the context's is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly fun c =>
        { c with identity := { c.identity with compiler := ⟨"other compiler".toUTF8⟩ } }) := by
  intro h
  exact (by decide : "other compiler".toUTF8 ≠ "test compiler".toUTF8) (congrArg Digest.bytes h.2.1.2.1.2.2.1)

/-- A certificate whose lowering path is not the LCB path of its target is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly ({ · with loweringPath := .llvm })) := by
  intro h
  exact (by decide : LoweringPath.llvm ≠ lcbPath sampleProfile.target) h.2.1.2.2.1

/-- A certificate whose runtime-input digest is not the registered output's is refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with runtimeInput := ⟨output.runtimeInput ++ ⟨#[0]⟩⟩ }
        | other => other }) := by
  intro h
  have same : output.runtimeInput ++ ⟨#[0]⟩ = output.runtimeInput :=
    congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.2.1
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

/-- A certificate whose trap-table digest is not that of the registered output's trap table is
refused. -/
example {maxWork : Nat} (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork)) (assembly : String) :
    ¬ checksOf input output assembly
      (withCertificate input output assembly fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := ⟨testCodec.sites output.sites ++ ⟨#[0]⟩⟩ }
        | other => other }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.1.2.2.2.2.2.2.2.1)

/-! LLVM pre-link controls: the certificate of a registered LLVM output and build passes
`RegistryLLVMPreLinkChecks`; changing any one of its four LLVM input digests is refused. -/

/-- A test build of a registered LLVM output: two objects, their ordered link inputs and the
linked image. -/
private def registeredLLVMBuild : Premises.RegistryLLVMBuild :=
  ⟨⟨#[1]⟩, ⟨#[2]⟩, [⟨#[1]⟩, ⟨#[2]⟩], answerImage⟩

/-- The pre-link certificate of a registered LLVM output and build: the test certificate with
the input's identity, the module digests of the output's exact bytes (`LLVMInput.bytesAt`), the
build's object and link-input digests. -/
private def registeredLLVMCertificate {profile : Interfaces.Profile} (input : Stages.Input)
    (output : Interfaces.LLVMInput profile) (build : Premises.RegistryLLVMBuild) : PreLinkCertificate :=
  { testPreLink with
    identity := ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
      testCodec.hash .spec testContext.spec, input.path⟩
    inputs := .llvm ⟨testCodec.hash .llvmModule (output.bytesAt .component),
      testCodec.hash .llvmModule (output.bytesAt .launcher), testEvidence,
      testCodec.hash .objectFile build.componentObject, testCodec.hash .objectFile build.launcherObject⟩
    orderedLinkInputs := build.linkInputs.map (testCodec.hash .linkInput) }

open Interfaces in
/-- **Positive LLVM pre-link witness at the registered boundary.** For every successful
registered run on the LLVM profile that the native profile selects, the certificate of its
output and the build passes the LLVM pre-link checks against the test context. -/
private theorem registeredLLVMPreLinkChecks {maxWork : Nat} (route : Route) (input : Stages.Input)
    {output : LLVMInput (Premises.RegistryLLVMProfile sampleProfile maxWork)}
    (_ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Premises.RegistryLLVMProfile sampleProfile maxWork)) route).run input.stageSource = .ok output) :
    RegistryLLVMPreLinkChecks testCodec testContext input
      (registeredLLVMCertificate input output registeredLLVMBuild) output registeredLLVMBuild := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, ⟨rfl, rfl, rfl, rfl⟩, ⟨rfl, ?_⟩, rfl⟩
  intro pin member
  obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
  exact ⟨invocation.tool.toUTF8, rfl, rfl⟩

/-- The LLVM pre-link check of the registered certificate with its LLVM inputs changed by `f`. -/
private abbrev llvmChecksWith {profile : Interfaces.Profile} (input : Stages.Input)
    (output : Interfaces.LLVMInput profile) (f : LLVMInputs → LLVMInputs) : Prop :=
  RegistryLLVMPreLinkChecks testCodec testContext input
    { registeredLLVMCertificate input output registeredLLVMBuild with
      inputs := match (registeredLLVMCertificate input output registeredLLVMBuild).inputs with
        | .llvm i => .llvm (f i)
        | other => other }
    output registeredLLVMBuild

/-- A component-module digest of other bytes than the output's component module is refused. -/
example {profile : Interfaces.Profile} (input : Stages.Input) (output : Interfaces.LLVMInput profile) :
    ¬ llvmChecksWith input output
      ({ · with componentModule := ⟨output.bytesAt .component ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1.1)

/-- A launcher-module digest of other bytes than the output's launcher module is refused. -/
example {profile : Interfaces.Profile} (input : Stages.Input) (output : Interfaces.LLVMInput profile) :
    ¬ llvmChecksWith input output
      ({ · with launcherModule := ⟨output.bytesAt .launcher ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1.2.1)

/-- A component-object digest of other bytes than the build's component object is refused. -/
example {profile : Interfaces.Profile} (input : Stages.Input) (output : Interfaces.LLVMInput profile) :
    ¬ llvmChecksWith input output
      ({ · with componentObject := ⟨registeredLLVMBuild.componentObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1.2.2.1)

/-- A launcher-object digest of other bytes than the build's launcher object is refused. -/
example {profile : Interfaces.Profile} (input : Stages.Input) (output : Interfaces.LLVMInput profile) :
    ¬ llvmChecksWith input output
      ({ · with launcherObject := ⟨registeredLLVMBuild.launcherObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1.2.2.2)

/-- Swapping the two module digests is refused whenever the output's two modules differ. -/
example {profile : Interfaces.Profile} (input : Stages.Input) (output : Interfaces.LLVMInput profile)
    (differ : output.bytesAt .component ≠ output.bytesAt .launcher) :
    ¬ llvmChecksWith input output
      (fun i => { i with componentModule := i.launcherModule, launcherModule := i.componentModule }) :=
  fun h => differ (congrArg Digest.bytes h.2.2.2.1.1).symm

/-- The refusal certificate of a registered build of `input` refusing with `refusal`. -/
private def refusalCertificate (input : Stages.Input) (refusal : Refusal) : RefusalCertificate :=
  ⟨testCodec.version, ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
    testCodec.hash .spec testContext.spec, input.path⟩, .shared, refusal,
    [⟨0, .refusal, .kernelChecked testEvidence, []⟩]⟩

private theorem singleRefusalOrdered :
    OrderedGraph [(⟨0, .refusal, .kernelChecked testEvidence, []⟩ : EvidenceNode)] := by
  refine ⟨by decide, by decide, ?_⟩
  intro node member
  rcases List.mem_singleton.mp member with rfl
  exact ⟨List.nodup_nil, fun _ h => by cases h⟩

/-- **Positive refusal witness at the registered boundary.** Whenever `concrete build`'s
registered run refuses an input, the certificate of that refusal passes the registered refusal
checks against the replay context. -/
private theorem registeredRefusalChecks (input : Stages.Input) (backend : Interfaces.BackendKind)
    (target : Backend.LCB.Target) {refusal : Refusal}
    (refused : Driver.build backend target input.stageSource = .error refusal) :
    RegistryRefusalChecks testCodec testContext input backend target (refusalCertificate input refusal) := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, singleRefusalOrdered,
    ⟨testEvidence, ⟨_, List.Mem.head _, rfl, rfl⟩, ⟨?_, trivial⟩⟩, ?_⟩
  · rw [refused]; rfl
  · intro node member
    rcases List.mem_singleton.mp member with rfl
    rfl

/-- A refusal certificate naming another refusal than the build's is refused. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    {refusal other : Refusal} (refused : Driver.build backend target input.stageSource = .error refusal)
    (differs : other ≠ refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input backend target (refusalCertificate input other) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨same, _⟩⟩, _⟩
  rw [refused] at same
  exact differs same.symm

/-- Another refusal-certificate schema version is refused. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input backend target
      { refusalCertificate input refusal with schemaVersion := testCodec.version + 1 } :=
  fun h => Nat.succ_ne_self _ h.1

/-- A refusal certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input backend target
      { refusalCertificate input refusal with
        identity := { (refusalCertificate input refusal).identity with compiler := ⟨"other compiler".toUTF8⟩ } } :=
  fun h => (by decide : "other compiler".toUTF8 ≠ "test compiler".toUTF8) (congrArg Digest.bytes h.2.1.2.2.1)

open Interfaces in
/-- The registered build's linked image is the image the replay controls start from. -/
example {maxWork : Nat} (output : LCBInput (Premises.RegistryLCBProfile sampleProfile maxWork))
    (assembly : String) : (registeredBuild output assembly).image = answerImage := rfl

/-- Unchanged published bytes replay. -/
example : DriverAttestedReplay testExecutionPolicy testNative answerImage answerImage := by
  with_unfolding_all
    exact ⟨testAnchor, ⟨rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl,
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
  have ready : RunReady (noteModels changedByNote) noteBytes () := ⟨⟨trivial, trivial⟩, trivial, trivial⟩
  have refines := (replay.2.maximal () ready).1
  have observed : changedByNote.process.observes (noteBytes, ()) (.returned 1 ByteArray.empty) :=
    instantObserves _ _
  obtain ⟨state, finite, returned⟩ := observed
  obtain ⟨_, _, linkedResult, _⟩ := refines.1 state _ finite returned
  have conflict : (42 : UInt8) = 1 := (Contracts.Observation.returned.inj linkedResult).1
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
  refine ⟨⟨rfl, rfl, rfl, rfl⟩, ⟨rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, ?_, ?_⟩⟩
  · intro env _
    exact (instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).1
  · intro env _
    exact ⟨(instantRefines _ _ (answerImage, env) (noteBytes, env) rfl).2,
      fun _ => ⟨_, instantObserves _ (noteBytes, env)⟩⟩

private def linkedOnlyPolicy : ExecutionPolicy Unit :=
  { testExecutionPolicy with launchAdmitted := fun _ bytes _ => bytes = answerImage }

private def linkedOnlyModels : NativeModels Unit sampleProfile changedByNote :=
  { noteModels changedByNote with launchAdmitted := fun bytes _ => bytes = answerImage }

/-- The same verifier policy admits the linked bytes and refuses the altered bytes. -/
example : RunReady linkedOnlyModels answerImage () ∧
    ¬ DriverAttestedReplay linkedOnlyPolicy linkedOnlyModels answerImage noteBytes := by
  have linkedReady : RunReady linkedOnlyModels answerImage () :=
    ⟨⟨trivial, rfl⟩, trivial, trivial⟩
  refine ⟨linkedReady, ?_⟩
  intro replay
  have finalReady := (replay.2.runReady ()).mp linkedReady
  exact (by decide : noteBytes ≠ answerImage) finalReady.1.2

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
  refine ⟨rfl, refuses, fun _ _ ready => ready.1, fun _ _ ready => ready.1.1, ?_⟩
  intro replay
  exact refuses ((replay.2.admission ()).mp rfl)

end Sanity

end Concrete.Certificate
