import Concrete.Evidence.Schema
import Concrete.Evidence.Records
import ConcreteSpec.CoreEquations

/-!
# The evidence checks

The checks of the evidence schema (`Concrete.Evidence.Schema`: the pre-link certificate, the
refusal certificate, the executable note and the receipt; R-0743 step 7d.4, the decision and the
kernel replay design are in `Concrete.Evidence.Codecs`). Every check is the fail-closed equation
`Evidence.Digest.sha d payload = some recorded` over the recomputed or read payload, the one hash
route: a payload outside SHA-256's domain has no digest and fails every check. Every carrier
digest hashes the carrier's canonical encoding (`Wire.Canonical.payload`, through
the fixed carrier codecs of `Concrete.Evidence.Carriers`, ISS-0160), and every record digest or
note hashes the record's canonical encoding (`Concrete.Evidence.Records`). No registration supplies
an encoder: a claim registers only the reader of its kernel-checked evidence (`ClaimEvidence`),
and its format is the library's record format (`Evidence.Records.format`).
-/

namespace Concrete.Certificate

open ImageTheorem

open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)

/-- The registered Slice 0 BIR carrier at `profile` (`Driver.Carriers.bir`). -/
abbrev RegistryBIR (profile : Interfaces.Profile) :=
  Interfaces.BIR (Interfaces.sliceLoweringLanguage ConcreteSpec.StageInterface.slice0) profile

/-- What a claim at `slice` registers besides its instance and statement: the reader of its
kernel-checked evidence nodes, relating an evidence digest to the proposition it establishes
(`Checked`). It holds no encoder: the carriers' and the records' encodings are fixed
(`Evidence.Carriers`, `Evidence.Records`), so no registration can choose another. -/
structure ClaimEvidence (_slice : ConcreteSpec.StageInterface.Slice) where
  evidence : Digest .evidence → Prop → Prop

/-- A registration build and replay share, over claim evidence readers (`Driver.ClaimRegistry`). -/
abbrev ClaimRegistry := Driver.ClaimRegistry ClaimEvidence

/-- The selection build and replay share at a key and a full profile of its backend
(`Driver.ClaimSelection`, made by `Driver.selectClaim`). -/
abbrev ClaimSelection (key : Driver.InstanceKey) (p : Driver.ProfileFor key.backend) :=
  Driver.ClaimSelection ClaimEvidence key p

/-- The format of every claim: the library's record format (`Evidence.Records.format`). -/
def ClaimEvidence.format {slice : ConcreteSpec.StageInterface.Slice} (_ : ClaimEvidence slice) : Nat :=
  Evidence.Records.format

/-- The Slice 0 registration over a Slice 0 evidence reader (`Driver.slice0Claims`): every claim in
the library's record format. -/
def slice0Claims (reader : ClaimEvidence ConcreteSpec.StageInterface.slice0) : ClaimRegistry :=
  Driver.slice0Claims ClaimEvidence.format reader

/-- Build identity and binary resolution are supplied by the replay environment, which
must verify the exact compiler, spec and external tool binaries. -/
structure ReplayContext where
  compiler : ByteArray
  spec : ByteArray
  resolve : ToolResolver
  commands : List ReplayCommand
  executionTrust : List String

def ToolPinsMatch (ctx : ReplayContext) (c : PreLinkCertificate) : Prop :=
  c.tools.map (·.invocation) = c.profile.tools ∧
  ∀ pin ∈ c.tools, ∃ bytes, ctx.resolve pin.invocation = some bytes ∧
    Digest.sha .tool bytes = some pin.binary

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

def Checked (read : Digest .evidence → Prop → Prop) (d : Digest .evidence) (p : Prop) : Prop :=
  p ∧ read d p

def HasEvidence (graph : List EvidenceNode) (goal : Obligation) (evidence : EdgeEvidence) : Prop :=
  ∃ node ∈ graph, node.obligation = goal ∧ node.evidence = evidence

def Replays (read : Digest .evidence → Prop → Prop) (graph : List EvidenceNode) (goal : Obligation)
    (p : Prop) : Prop :=
  ∃ d, HasEvidence graph goal (.kernelChecked d) ∧ Checked read d p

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

/-- The evidence the final-image node of a receipt with `binding` carries: driver attestation, or
the image-validated claim's kernel-checked evidence. -/
def ImageBinding.finalEvidence : ImageBinding → EdgeEvidence
  | .driverAttested => .driverAttested
  | .imageValidated _ d => .kernelChecked d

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
    {read : Digest .evidence → Prop → Prop} {digest : Digest .evidence}
    (checked : Checked read digest (ImageClaim.provedStack.proposition n path core exe)) :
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
def PreLinkToolsMatch (ctx : ReplayContext) (tools : NativeTools)
    (c : PreLinkCertificate) (output : Interfaces.LCBInput (Premises.RegistryLCBProfile c.profile))
    (build : Premises.RegistryLCBBuild) : Prop :=
  ToolPinsMatch ctx c ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some c.orderedLinkInputs ∧
  Premises.RegistryLCBHandoffs c.profile tools ctx.resolve output build

/-- The note a certificate determines for an image of `backend`: in the library's record format,
with the certificate's digest `certificate` (the receipt's, which `ReceiptEnvelope` checks against
the certificate's canonical encoding). -/
def ExpectedNote (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Backend) : ExecutableNote :=
  ⟨Evidence.Records.format, certificate,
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
def NoteMatches (format : NoteFormat) (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Backend) (linked exe : ByteArray) (digest : Option (Digest .executableNote)) : Prop :=
  match digest with
  | none => exe = linked ∧ format.read exe none
  | some d =>
    let bytes := payload (ExpectedNote c certificate backend)
    Digest.sha .executableNote bytes = some d ∧ format.read exe (some bytes) ∧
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

/-- The evidence-graph validation of a receipt with certificate graph `certificateGraph`, receipt
graph `graph`, facts `facts`, open premises `openPremises` and image binding `binding` on lowering
path `path`: one acyclic graph over the certificate and receipt nodes, facts projected from it,
the binding's open premises each with exactly one open-premise node, and the final image
depending on exactly the obligations its binding requires. -/
def GraphChecks (certificateGraph graph : List EvidenceNode) (facts : List Fact)
    (openPremises : List ExternalPremise) (binding : ImageBinding) (path : LoweringPath) : Prop :=
  OrderedGraph (certificateGraph ++ graph) ∧
  facts = factsFromEvidence (certificateGraph ++ graph) ∧
  openPremises = binding.openPremises path ∧
  (∀ p, p ∈ openPremises ↔ HasEvidence graph (.external p) (.openPremise p.name)) ∧
  (∀ node ∈ graph, node.obligation = .finalImage ∨ ∃ p ∈ openPremises, node.obligation = .external p) ∧
  (∀ p, HasDependencies (certificateGraph ++ graph) (.external p) []) ∧
  HasDependencies (certificateGraph ++ graph) .finalImage (ImageDependencies path binding) ∧
  HasEvidence graph .finalImage binding.finalEvidence

/-- The receipt's evidence-graph validation (`GraphChecks` of its graphs, facts, open premises,
binding and its certificate's lowering path). -/
def ReceiptGraphChecks (r : Receipt) : Prop :=
  GraphChecks r.certificate.evidenceGraph r.evidenceGraph r.facts r.openPremises r.binding
    r.certificate.loweringPath

instance OrderedGraph.decidable (graph : List EvidenceNode) : Decidable (OrderedGraph graph) :=
  inferInstanceAs (Decidable (_ ∧ _ ∧ _))

instance HasDependencies.decidable (graph : List EvidenceNode) (goal : Obligation)
    (required : List Obligation) : Decidable (HasDependencies graph goal required) :=
  inferInstanceAs (Decidable (∀ node ∈ graph, _))

instance HasEvidence.decidable (graph : List EvidenceNode) (goal : Obligation)
    (evidence : EdgeEvidence) : Decidable (HasEvidence graph goal evidence) :=
  inferInstanceAs (Decidable (∃ node ∈ graph, _))

/-- Every external premise is in the catalog's enumeration (`Premises.external`). -/
theorem mem_external (p : ExternalPremise) : p ∈ Premises.external := by
  cases p <;> decide

/-- **The graph checks are decided**: the two quantifiers over external premises range over the
catalog's enumeration (`mem_external`), and every other quantifier is bounded by a graph or a list.
`Replay.check` evaluates this instance in the kernel. -/
instance GraphChecks.decidable (certificateGraph graph : List EvidenceNode) (facts : List Fact)
    (openPremises : List ExternalPremise) (binding : ImageBinding) (path : LoweringPath) :
    Decidable (GraphChecks certificateGraph graph facts openPremises binding path) :=
  decidable_of_iff (OrderedGraph (certificateGraph ++ graph) ∧
      facts = factsFromEvidence (certificateGraph ++ graph) ∧
      openPremises = binding.openPremises path ∧
      (∀ p ∈ Premises.external,
        (p ∈ openPremises ↔ HasEvidence graph (.external p) (.openPremise p.name))) ∧
      (∀ node ∈ graph, node.obligation = .finalImage ∨ ∃ p ∈ openPremises, node.obligation = .external p) ∧
      (∀ p ∈ Premises.external, HasDependencies (certificateGraph ++ graph) (.external p) []) ∧
      HasDependencies (certificateGraph ++ graph) .finalImage (ImageDependencies path binding) ∧
      HasEvidence graph .finalImage binding.finalEvidence)
    ⟨fun ⟨a, b, c, d, e, f, g, h⟩ => ⟨a, b, c, fun p => d p (mem_external p), e,
        fun p => f p (mem_external p), g, h⟩,
      fun ⟨a, b, c, d, e, f, g, h⟩ => ⟨a, b, c, fun p _ => d p, e, fun p _ => f p, g, h⟩⟩

instance ReceiptGraphChecks.decidable (r : Receipt) : Decidable (ReceiptGraphChecks r) :=
  inferInstanceAs (Decidable (GraphChecks _ _ _ _ _ _))

/-- The certificate's build identity is the replayed source's and the context's compiler and
spec: source digest and path of the loaded input, compiler and spec digests. -/
def IdentityMatches (ctx : ReplayContext)
    (input : Stages.Input) (identity : BuildIdentity) : Prop :=
  Digest.sha .source input.source = some identity.source ∧ identity.sourcePath = input.path ∧
  Digest.sha .compiler ctx.compiler = some identity.compiler ∧
  Digest.sha .spec ctx.spec = some identity.spec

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
LCB job (`LCBJob.lcbFunctionJob`) and its trap table, each by its canonical encoding
(`Wire.Canonical.payload`), its runtime input, and the build's assemblies and objects. The
checked adapter and profile evidence stay with ISS-0157. -/
def RegistryInputsMatch {profile : Interfaces.Profile} (inputs : BackendInputs)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  match inputs with
  | .lcb i =>
    i.revision = build.revision ∧ i.compilerIdentity = build.compilerIdentity ∧
    Digest.sha .lcbFunction (payload output.body) = some i.function ∧
    Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body)) = some i.job ∧
    Digest.sha .siteTable (payload output.sites) = some i.siteTable ∧
    Digest.sha .runtimeInput output.runtimeInput = some i.runtimeInput ∧
    Digest.sha .assembly build.bodyAssembly = some i.bodyAssembly ∧
    Digest.sha .assembly build.runtimeAssembly = some i.runtimeAssembly ∧
    Digest.sha .objectFile build.bodyObject = some i.bodyObject ∧
    Digest.sha .objectFile build.runtimeObject = some i.runtimeObject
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
  `P_image_stack` and the receipt's image binding, ISS-0157). -/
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

/-- The pre-link certificate's envelope at the registered LCB run: its claim's format (the
library's record format), its build
identity against the input and the context, its LCB lowering path for the profile's target, its
BIR digest against the run's BIR carrier, and its LCB inputs against the run's output and the
build. -/
def PreLinkEnvelope {slice : ConcreteSpec.StageInterface.Slice} {profile : Interfaces.Profile}
    (ctx : ReplayContext) (input : Stages.Input) (c : PreLinkCertificate)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) profile)
    (output : Interfaces.LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  c.claim.format = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  c.loweringPath = lcbPath c.profile.target ∧ Digest.sha .bir (payload bir) = some c.bir ∧
  RegistryInputsMatch c.inputs output build

/-- The certificate's LLVM inputs are those of the exact registered LLVM output and its build:
the digests of the two module byte arrays `concrete build` writes for the output
(`LLVMInput.bytesAt`) and of the build's two objects. The checked print correspondence
evidence stays with ISS-0157. -/
def RegistryLLVMInputsMatch {profile : Interfaces.Profile} (inputs : BackendInputs)
    (output : Interfaces.LLVMInput profile) (build : Premises.RegistryLLVMBuild) : Prop :=
  match inputs with
  | .llvm i =>
    Digest.sha .llvmModule (output.bytesAt .component) = some i.componentModule ∧
    Digest.sha .llvmModule (output.bytesAt .launcher) = some i.launcherModule ∧
    Digest.sha .objectFile build.componentObject = some i.componentObject ∧
    Digest.sha .objectFile build.launcherObject = some i.launcherObject
  | .lcb _ => False

/-- Pre-link validation of an LLVM certificate at the registered LLVM run, independent of the
LLVM tool handoff (no registered LLVM handoff proposition exists, ISS-0157): its claim's format,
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
  c.claim.format = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  c.loweringPath = .llvm ∧ Digest.sha .bir (payload bir) = some c.bir ∧
  RegistryLLVMInputsMatch c.inputs output build ∧
  ToolPinsMatch ctx c ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some c.orderedLinkInputs ∧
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

/-- Refusal-certificate validation at the registered boundary, with the evidence reader `read`: the
schema version is the library's record format, the identity is the input's and the context's, the graph is ordered, every node is a
refusal node, one kernel-checked node replays the refusal at the certificate's recorded stage
and profile through the registered driver (`RegistryRefusalAt`), and the recorded manifest
identity, language-rules version and stage's SSA work limit are the replayed project's
(`RefusalStage.ProjectMatches`). -/
def RegistryRefusalChecks (read : Digest .evidence → Prop → Prop) (ctx : ReplayContext)
    (input : Stages.Input) (manifest : Option ByteArray) (c : RefusalCertificate) : Prop :=
  c.schemaVersion = Evidence.Records.format ∧ IdentityMatches ctx input c.identity ∧
  OrderedGraph c.evidenceGraph ∧
  Replays read c.evidenceGraph .refusal (RegistryRefusalAt input c.stage c.refusal) ∧
  (∀ node ∈ c.evidenceGraph, node.obligation = .refusal) ∧
  c.stage.ProjectMatches manifest c.identity.manifest c.identity.languageRules

/-- A refusal certificate with an empty evidence graph replays no refusal. -/
example (read : Digest .evidence → Prop → Prop) (ctx : ReplayContext) (input : Stages.Input)
    (manifest : Option ByteArray) (c : RefusalCertificate) (empty : c.evidenceGraph = []) :
    ¬ RegistryRefusalChecks read ctx input manifest c := by
  rintro ⟨_, _, _, ⟨_, ⟨node, member, _, _⟩, _⟩, _⟩
  rw [empty] at member
  exact List.not_mem_nil member

/-- The receipt envelope against the replay context: the format (its certificate's claim's, stored
once) is the library's record format, the executable digest is the published executable's, the
pre-link certificate digest is that of the canonical encoding of the receipt's own certificate,
and the replay commands and execution-trust list are the context's. -/
def ReceiptEnvelope (ctx : ReplayContext) (exe : ByteArray) (r : Receipt) : Prop :=
  r.certificate.claim.format = Evidence.Records.format ∧
  Digest.sha .executable exe = some r.executable ∧
  Digest.sha .preLinkCertificate (payload r.certificate) = some r.certificateDigest ∧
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
selection's (`Driver.selectClaim`, `SelectedReceiptChecks`), and every encoding is fixed. -/
def RegistryReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (manifest : Option ByteArray)
    (r : Receipt)
    (sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ReceiptEnvelope ctx exe r ∧
  PreLinkEnvelope ctx input r.certificate bir output build ∧
  PreLinkToolsMatch ctx tools r.certificate output build ∧
  NoteMatches format r.certificate r.certificateDigest .lcb build.image exe r.note ∧
  ReceiptGraphChecks r ∧
  InstanceRunAt sel.inst sel.profile input bir output ∧
  ProjectMatches manifest r.certificate.identity.manifest r.certificate.identity.languageRules
    r.certificate.profile.maxSSAWork ∧
  r.certificate.claim = sel.claim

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

section Sanity

/-- The evidence digest the test graphs record (the test evidence reader accepts every one). -/
private def testEvidence : Digest .evidence := Digest.of .evidence "test evidence".toUTF8

private def revocationGraph : List EvidenceNode :=
  [⟨0, .frontend, .kernelChecked testEvidence, []⟩,
   ⟨1, .external .linker, .openPremise "linker", []⟩,
   ⟨2, .finalImage, .driverAttested, [1]⟩]

private def linkerRevoked (goal : Obligation) : Prop := goal = .external .linker

example : factsFromEvidence revocationGraph =
    [⟨.sourceCorrespondence, .established, [0]⟩,
     ⟨.imageCorrespondence, .conditional, [2]⟩] := rfl

example : StillAccepted linkerRevoked revocationGraph 0 := by
  apply StillAccepted.node (n := ⟨0, .frontend, .kernelChecked testEvidence, []⟩)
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
    ImageDependencies .llvm (.imageValidated .conditionalStack testEvidence) := by decide

example : (.external .imageStack : Obligation) ∉
    ImageDependencies .llvm (.imageValidated .provedStack testEvidence) := by decide

example : .toolHandoffs ∉
    ImageDependencies .llvm (.imageValidated .provedStack testEvidence) := by decide

open ImageTheorem.Sanity

/-- The test evidence reader: it accepts every evidence digest, so these controls test the
checks' other conjuncts (the evidence replay is ISS-0157). Encodings are fixed and not part of it. -/
private def testEvidenceReader : ClaimEvidence ConcreteSpec.StageInterface.slice0 := ⟨fun _ _ => True⟩

/-- The test claim registration: the Slice 0 claims over the test evidence reader. -/
private def testClaims : ClaimRegistry := slice0Claims testEvidenceReader

/-- The checked Slice 0 key of `backend`. -/
private abbrev checkedKey (backend : Interfaces.BackendKind) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, backend, .checked⟩

/-- The claim a checked Slice 0 build of `backend` records under the test codec. -/
private abbrev testClaim (backend : Interfaces.BackendKind) : Driver.ClaimId :=
  Driver.slice0Claim Evidence.Records.format (checkedKey backend)

/-- The test selection of the checked Slice 0 instance of `backend`. -/
private def testSelection (backend : Interfaces.BackendKind) {p : Driver.ProfileFor backend} :
    ClaimSelection (checkedKey backend) p :=
  ⟨Driver.slice0Instance backend .checked, testClaim backend, testEvidenceReader⟩

private def testContext : ReplayContext :=
  ⟨"test compiler".toUTF8, "test spec".toUTF8, testResolve, [], []⟩

/-- Every tool the sample profile pins has a digest. -/
private theorem sampleTools_defined :
    ∀ pin ∈ sampleProfile.tools, Digest.Defined .tool pin.tool.toUTF8 := by
  decide +kernel

/-- The sample profile's pins, each with the digest of the binary the test resolver resolves. -/
private def samplePins : List PinnedInvocation :=
  sampleProfile.tools.attach.map fun (pin : {p // p ∈ sampleProfile.tools}) =>
    ⟨pin.1, Digest.of .tool pin.1.tool.toUTF8 (sampleTools_defined pin.1 pin.2)⟩

/-- The sample pins pass the pin check against the test resolver. -/
private theorem samplePins_match :
    samplePins.map (·.invocation) = sampleProfile.tools ∧
      ∀ pin ∈ samplePins, ∃ bytes, testResolve pin.invocation = some bytes ∧
        Digest.sha .tool bytes = some pin.binary := by
  refine ⟨by simp [samplePins], ?_⟩
  intro pin member
  obtain ⟨⟨invocation, _⟩, _, rfl⟩ := List.mem_map.mp member
  exact ⟨invocation.tool.toUTF8, rfl, Digest.sha_of _⟩

/-- The test certificate: test digests (`Digest.of` of literal payloads) where no run is replayed. -/
private def testPreLink : PreLinkCertificate :=
  ⟨⟨Digest.of .source "test source".toUTF8, Digest.of .compiler testContext.compiler,
      Digest.of .spec testContext.spec, answerInput.path,
      ConcreteSpec.Project.supportedLanguage, .absent⟩,
    sampleProfile, .llvm, Digest.of .bir "test bir".toUTF8,
    .llvm ⟨Digest.of .llvmModule "test component".toUTF8, Digest.of .llvmModule "test launcher".toUTF8,
      testEvidence, Digest.of .objectFile "test component object".toUTF8,
      Digest.of .objectFile "test launcher object".toUTF8⟩,
    [], samplePins,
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
    tools := sampleProfile.tools.map fun pin => ⟨pin, Digest.of .tool substitutedBinary⟩ }

/-- Replacing the resolver and the recorded digests together still satisfies the pin check. -/
example : ToolPinsMatch substitutedContext substitutedPins := by
  refine ⟨rfl, ?_⟩
  intro pin member
  obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
  exact ⟨substitutedBinary, rfl, Digest.sha_of _⟩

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
private def registeredBuild 
    (output : LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    Premises.RegistryLCBBuild :=
  ⟨pinnedLCBRevision.getD "", LeanCompilerBackend.Verified.compilerBuildIdentity, assembly.toUTF8,
    output.runtimeInput, answerImage, ⟨#[4]⟩, [answerImage, ⟨#[4]⟩], answerImage⟩

/-- The digests a producer records for a registered run and build, given as data. A positive
witness takes the producer's equations (`RunDigests.LCB`, `RunDigests.LLVM`: `Digest.sha` of each
payload is the recorded digest; a producer refuses a payload SHA-256 refuses, and every payload
below 2^60 bytes has a digest, `Digest.defined_of_size`). A control holds whatever digests the
fields it does not change record. -/
private structure RunDigests where
  source : Digest .source
  bir : Digest .bir
  function : Digest .lcbFunction
  job : Digest .lcbJob
  siteTable : Digest .siteTable
  runtimeInput : Digest .runtimeInput
  bodyAssembly : Digest .assembly
  runtimeAssembly : Digest .assembly
  componentModule : Digest .llvmModule
  launcherModule : Digest .llvmModule
  bodyObject : Digest .objectFile
  runtimeObject : Digest .objectFile
  componentObject : Digest .objectFile
  launcherObject : Digest .objectFile
  linkInputs : List (Digest .linkInput)
  executable : Digest .executable
  tool : ToolInvocation → Digest .tool

open Interfaces in
/-- The producer's digests of a registered LCB run of `input` and its build. -/
private def RunDigests.LCB (ds : RunDigests) (input : Stages.Input) {profile : Interfaces.Profile}
    (bir : RegistryBIR profile) (output : LCBInput profile) (build : Premises.RegistryLCBBuild) : Prop :=
  Digest.sha .source input.source = some ds.source ∧
  Digest.sha .bir (payload bir) = some ds.bir ∧
  Digest.sha .lcbFunction (payload output.body) = some ds.function ∧
  Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body)) = some ds.job ∧
  Digest.sha .siteTable (payload output.sites) = some ds.siteTable ∧
  Digest.sha .runtimeInput output.runtimeInput = some ds.runtimeInput ∧
  Digest.sha .assembly build.bodyAssembly = some ds.bodyAssembly ∧
  Digest.sha .assembly build.runtimeAssembly = some ds.runtimeAssembly ∧
  Digest.sha .objectFile build.bodyObject = some ds.bodyObject ∧
  Digest.sha .objectFile build.runtimeObject = some ds.runtimeObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some ds.linkInputs ∧
  Digest.sha .executable build.image = some ds.executable

open Interfaces in
/-- The producer's digests of a registered LLVM run of `input` at the native profile `native`
and its build. -/
private def RunDigests.LLVM (ds : RunDigests) (native : ImageTheorem.Profile) (input : Stages.Input)
    {profile : Interfaces.Profile} (bir : RegistryBIR profile) (output : LLVMInput profile)
    (build : Premises.RegistryLLVMBuild) : Prop :=
  Digest.sha .source input.source = some ds.source ∧
  Digest.sha .bir (payload bir) = some ds.bir ∧
  Digest.sha .llvmModule (output.bytesAt .component) = some ds.componentModule ∧
  Digest.sha .llvmModule (output.bytesAt .launcher) = some ds.launcherModule ∧
  Digest.sha .objectFile build.componentObject = some ds.componentObject ∧
  Digest.sha .objectFile build.launcherObject = some ds.launcherObject ∧
  build.linkInputs.mapM (Digest.sha .linkInput) = some ds.linkInputs ∧
  ∀ pin ∈ native.tools, Digest.sha .tool pin.tool.toUTF8 = some (ds.tool pin)

private def registeredPreLink (ds : RunDigests) : PreLinkCertificate :=
  { testPreLink with
    loweringPath := lcbPath sampleProfile.target
    claim := testClaim .lcb
    orderedLinkInputs := ds.linkInputs }

open Interfaces in
/-- Every successful registered run whose body the in-process assembler accepts has a build
whose handoff the pinned test tools attest under the pinned resolver. -/
private theorem registeredToolsMatch (route : Route) {input : ConcreteSpec.StageInterface.Source}
    {output : LCBInput (Premises.RegistryLCBProfile sampleProfile)}
    (_ran : (Registry.pipeline (Slice0EndToEnd.passes
      (Premises.RegistryLCBProfile sampleProfile)) route).run input = .ok output)
    {assembly : String} (assembled : Backend.EmitLCB.assemble output = .ok assembly)
    {ds : RunDigests}
    (links : (registeredBuild output assembly).linkInputs.mapM (Digest.sha .linkInput) = some ds.linkInputs) :
    PreLinkToolsMatch testContext testTools (registeredPreLink ds) output
      (registeredBuild output assembly) := by
  refine ⟨samplePins_match, links, ?_, rfl, ⟨assembly, assembled, rfl⟩,
    ⟨sampleProfile.tools[2]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeLowering (sampleProfile.tools[2]'(by decide))), rfl, rfl, by decide, rfl⟩,
    ⟨sampleProfile.tools[3]'(by decide), _,
      (by rfl : sampleProfile.invocation .bodyAssembler (sampleProfile.tools[3]'(by decide))), rfl, rfl, .inl (by decide)⟩,
    ⟨sampleProfile.tools[4]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeAssembler (sampleProfile.tools[4]'(by decide))), rfl, rfl, .inr ⟨by decide, rfl⟩⟩,
    ⟨sampleProfile.tools[5]'(by decide), _,
      (by rfl : sampleProfile.invocation .linker (sampleProfile.tools[5]'(by decide))), rfl, rfl, by decide, rfl, rfl⟩⟩
  · change pinnedLCBRevision = some (pinnedLCBRevision.getD "")
    rw [pinnedRevision]
    rfl

private def substitutedPinsFor (ds : RunDigests) : PreLinkCertificate :=
  { registeredPreLink ds with
    tools := sampleProfile.tools.map fun pin => ⟨pin, Digest.of .tool substitutedBinary⟩ }

open Interfaces in
/-- Substituting the resolver and the recorded digests together still satisfies the pin
check, but the original handoff cannot attest the substituted binaries for any registered
output and build. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (build : Premises.RegistryLCBBuild) (ds : RunDigests) :
    ToolPinsMatch substitutedContext (substitutedPinsFor ds) ∧
      ¬ PreLinkToolsMatch substitutedContext testTools (substitutedPinsFor ds)
        output build := by
  refine ⟨⟨rfl, ?_⟩, ?_⟩
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨substitutedBinary, rfl, Digest.sha_of _⟩
  · rintro ⟨_, _, _, _, _, ⟨pin, binary, _, resolved, attested, isRuntime, _⟩, _⟩
    have sameBinary : substitutedBinary = pin.tool.toUTF8 :=
      (Option.some.inj resolved).trans attested
    subst isRuntime
    exact (by decide : substitutedBinary ≠ "test-qbe".toUTF8) sameBinary

private def testNoteFormat (linked : ByteArray) : NoteFormat where
  read exe note := exe = (note.map (linked ++ ·)).getD linked
  insertNonLoaded linked note exe := exe = linked ++ note

/-- The canonical encoding of the registered certificate's expected note, with certificate digest
`cd`. -/
private abbrev expectedNoteBytes (ds : RunDigests) (cd : Digest .preLinkCertificate) : ByteArray :=
  payload (ExpectedNote (registeredPreLink ds) cd .lcb)

open Interfaces in
/-- The expected note inserted into the registered build's linked image, recorded with its
digest, matches. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate)
    {note : Digest .executableNote}
    (noted : Digest.sha .executableNote (expectedNoteBytes ds cd) = some note) :
    let build := registeredBuild output assembly
    NoteMatches (testNoteFormat build.image) (registeredPreLink ds) cd .lcb build.image
      (build.image ++ expectedNoteBytes ds cd) (some note) :=
  ⟨noted, rfl, rfl⟩

open Interfaces in
/-- The digest of another note (the same certificate's note for the other backend) does not
match unless SHA-256 collides. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate)
    {note : Digest .executableNote}
    (recorded : Digest.sha .executableNote (payload (ExpectedNote (registeredPreLink ds) cd .llvm)) = some note) :
    let build := registeredBuild output assembly
    NoteMatches (testNoteFormat build.image) (registeredPreLink ds) cd .lcb build.image
      (build.image ++ expectedNoteBytes ds cd) (some note) → Sha256Collision := by
  intro _ h
  exact Digest.sha_ne (payload_ne_of (·.backend) (fun same => by cases payload_injective same)) recorded h.1

private def wrongImage : ByteArray := ⟨#[43]⟩

/-- Byte strings with different prefixes differ after the same suffix. -/
private theorem append_ne_append {a b : ByteArray} (rest : ByteArray) (differ : a ≠ b) : a ++ rest ≠ b ++ rest :=
  fun same => differ (ByteArray.ext (by
    simpa [ByteArray.data_append] using congrArg (fun x : ByteArray => x.data.toList) same))

open Interfaces in
/-- The expected note bound to an image other than the build's linked image does not match. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) (note : Digest .executableNote) :
    let build := registeredBuild output assembly
    ¬ NoteMatches (testNoteFormat build.image) (registeredPreLink ds) cd .lcb build.image
      (wrongImage ++ expectedNoteBytes ds cd) (some note) := by
  intro _ h
  exact append_ne_append _ (by decide : wrongImage ≠ answerImage) h.2.2

private def conditionalGraph (deps : List Nat) : List EvidenceNode :=
  testOpenNodes ++
    [⟨11, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩,
     ⟨12, .finalImage, .kernelChecked testEvidence, deps⟩]

private def conditionalReceipt (deps : List Nat) : Receipt :=
  ⟨Digest.of .executable answerImage, none, testPreLink,
    Digest.of .preLinkCertificate "test certificate".toUTF8,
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
    · simp [conditionalReceipt, conditionalGraph, testOpenNodes_eq, HasEvidence, ImageBinding.finalEvidence]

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
the test context's, its BIR digest is the run's BIR carrier's, and its LCB inputs, including the
trap-table digest, are the output's and the build's. The checked adapter and profile evidence are
placeholders (ISS-0157). -/
private def registeredCertificate (input : Stages.Input) (build : Premises.RegistryLCBBuild)
    (ds : RunDigests) (manifest : Driver.Project.ManifestIdentity := .absent) : PreLinkCertificate :=
  { registeredPreLink ds with
    identity := ⟨ds.source, Digest.of .compiler testContext.compiler,
      Digest.of .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩
    bir := ds.bir
    inputs := .lcb ⟨build.revision, build.compilerIdentity, ds.function, ds.job, ds.siteTable,
      ds.runtimeInput, testEvidence, testEvidence, ds.bodyAssembly, ds.runtimeAssembly,
      ds.bodyObject, ds.runtimeObject⟩ }

/-- The receipt of a registered build: its certificate is `c`, recorded with the digest `cd`, its
executable digest the producer's (the build's linked image, no note), its envelope the context's,
and its evidence graph the conditional-stack graph with every required dependency. -/
private def registeredReceipt (c : PreLinkCertificate) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    Receipt :=
  let graph := conditionalGraph [0, 4, 5, 6, 7, 8, 9, 10, 11]
  ⟨ds.executable, none, c, cd,
    .imageValidated .conditionalStack testEvidence, graph,
    factsFromEvidence (c.evidenceGraph ++ graph),
    ImageClaim.openPremises c.loweringPath .conditionalStack,
    receiptContext.executionTrust, receiptContext.commands⟩

/-- The receipt of the registered build of `input`'s run with the digests `ds` and the certificate
digest `cd`, its certificate recording the manifest identity `manifest` (single-file mode's absent
manifest unless given). -/
private abbrev receiptOf (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate)
    (manifest : Driver.Project.ManifestIdentity := .absent) : Receipt :=
  registeredReceipt (registeredCertificate input (registeredBuild output assembly) ds manifest) ds cd

open Interfaces in
/-- **Positive receipt witness at the registered boundary.** For every successful registered
checked run whose body the in-process assembler accepts, the receipt of its build passes the
receipt and certificate envelopes (with the run's BIR carrier and output), tool-pin and handoff,
note and evidence-graph checks against the replay context, and its carriers are the registered
run's at the certificate's profile; replayed against a project that resolves to the recorded
manifest identity, the supported version and the receipt profile's limit, it passes the project
binding too (single-file mode: `projectMatches_standalone`). Its digests are the producer's
(`RunDigests.LCB`, and the certificate digest of the certificate's canonical encoding). -/
private theorem registeredReceiptChecks (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage
      sampleProfile.maxSSAWork)
    {ds : RunDigests} (digests : ds.LCB input c.bir c.output (registeredBuild c.output assembly))
    {cd : Digest .preLinkCertificate}
    (certified : Digest.sha .preLinkCertificate
      (payload (registeredCertificate input (registeredBuild c.output assembly) ds identity)) = some cd) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools (testNoteFormat answerImage) input
      manifest (receiptOf input c.output assembly ds cd identity) c.bir c.output
      (registeredBuild c.output assembly) answerImage := by
  obtain ⟨source, bir, function, job, sites, runtime, bodyAssembly, runtimeAssembly, bodyObject,
    runtimeObject, links, executable⟩ := digests
  have output : Driver.run (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c.output := by
    rw [← Driver.carriers_output, ran]; rfl
  have erased := Driver.run_erase (Driver.production (Premises.RegistryLCBProfile sampleProfile))
    .checked input.stageSource
  rw [output, Driver.production_eq] at erased
  refine ⟨⟨rfl, executable, certified, rfl, rfl⟩,
    ⟨rfl, ⟨source, rfl, Digest.sha_of _, Digest.sha_of _⟩, rfl, bir, rfl, rfl, function, job, sites,
      runtime, bodyAssembly, runtimeAssembly, bodyObject, runtimeObject⟩,
    registeredToolsMatch .checked erased.symm assembled links, ⟨rfl, rfl⟩, ?_, ⟨c, ran, rfl, rfl⟩,
    project, rfl⟩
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
    · simp [receiptOf, registeredReceipt, conditionalGraph, testOpenNodes_eq, HasEvidence, ImageBinding.finalEvidence]

/-! Each envelope control changes one field of the registered receipt or of its certificate;
every other conjunct of `RegistryReceiptChecks` is the positive witness's.

The receipt's and the certificate's digests are data (`RunDigests`, the certificate digest `cd`):
every control holds whatever digests the fields it does not change record, and with the
producer's digests (`RunDigests.LCB` and the certificate's own digest) every other conjunct is the
positive witness's. Digests are the one evidence hash (`Evidence.Digest.sha`, SHA-256, fail
closed), so a control that records the digest of another payload takes one of two forms. Over
concrete payloads the kernel evaluates both digests and the control concludes the refusal
outright. Over a payload given symbolically (a registered run's carrier, an arbitrary output) no
evaluation is possible, and the control records any digest `x` of the other payload and concludes
`Sha256Collision`: the substituted certificate passes only if SHA-256 collides (`Digest.sha_ne`),
which is exactly what `P_digest_binding` names. A "refused" below means one of these two. -/

/-- The registered receipt check of `r` for the build of `input`'s run. -/
private abbrev checksOf (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) (r : Receipt)
    (same : r.certificate.profile = sampleProfile := by rfl) : Prop :=
  RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
    (testNoteFormat answerImage) input none r (same ▸ bir) (same ▸ output) (registeredBuild output assembly)
    answerImage

open Interfaces in
/-- **Positive receipt replay at the shared selection.** The registered receipt's claim and
profile select the build's instance and the registered codec, and pass the checks. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    {ds : RunDigests} (digests : ds.LCB input c.bir c.output (registeredBuild c.output assembly))
    {cd : Digest .preLinkCertificate}
    (certified : Digest.sha .preLinkCertificate
      (payload (registeredCertificate input (registeredBuild c.output assembly) ds)) = some cd) :
    SelectedReceiptChecks testClaims .checked receiptContext testTools (testNoteFormat answerImage)
      input none (receiptOf input c.output assembly ds cd) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  ⟨testSelection .lcb, rfl,
    registeredReceiptChecks input ran assembled projectMatches_standalone digests certified⟩

/-- Appending a byte changes the bytes. -/
private theorem append_byte_ne (bytes : ByteArray) : bytes ++ ⟨#[0]⟩ ≠ bytes := by
  intro same
  have size := congrArg ByteArray.size same
  have one : (⟨#[0]⟩ : ByteArray).size = 1 := rfl
  rw [ByteArray.size_append, one] at size
  omega

/-- The compiler digests of two different compiler identities differ (SHA-256, evaluated by the
kernel). -/
private theorem otherCompiler_ne :
    Digest.sha .compiler testContext.compiler ≠ some (Digest.of .compiler "other compiler".toUTF8) := by
  decide +kernel

/-- An executable digest of other bytes than the published executable is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly
      { receiptOf input output assembly ds cd with executable := Digest.of .executable wrongImage } := by
  intro h
  exact (by decide +kernel :
    Digest.sha .executable answerImage ≠ some (Digest.of .executable wrongImage)) h.1.2.1

/-- A pre-link certificate digest other than the receipt certificate's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String)
    (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      { receiptOf input output assembly ds cd with
        certificateDigest := Digest.of .preLinkCertificate "other certificate".toUTF8 } →
      Sha256Collision := by
  intro h
  -- A canonical record encoding starts with the tree tag of a node (`2`); the text starts with `o`.
  have head : (payload (receiptOf input output assembly ds cd).certificate).data.toList.head? = some 2 := rfl
  exact Digest.sha_ne (fun same => by rw [← same] at head; exact absurd head (by decide))
    (Digest.sha_of _) h.1.2.2.1

/-- Replay commands other than the context's are refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly { receiptOf input output assembly ds cd with replay := [] } := by
  intro h
  have same : ([] : List ReplayCommand).length = receiptContext.commands.length :=
    congrArg List.length h.1.2.2.2.1
  have len : receiptContext.commands.length = sampleProfile.tools.length := by
    change (List.map _ samplePins).length = _
    rw [List.length_map, samplePins, List.length_map, List.length_attach]
  exact (by decide : (0 : Nat) ≠ sampleProfile.tools.length) (same.trans len)

/-- An execution-trust list other than the context's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly { receiptOf input output assembly ds cd with executionTrust := [] } := by
  intro h
  exact List.cons_ne_nil _ _ h.1.2.2.2.2.symm

/-- The registered build's receipt with its certificate changed by `f`. -/
private abbrev withCertificate (input : Stages.Input)
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String)
    (ds : RunDigests) (cd : Digest .preLinkCertificate)
    (f : PreLinkCertificate → PreLinkCertificate) : Receipt :=
  registeredReceipt (f (registeredCertificate input (registeredBuild output assembly) ds)) ds cd

/-- A certificate whose claim records another format is refused by the receipt envelope and by
the certificate's, each on its own (the format is stored once, in the claim). -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    let r := withCertificate input output assembly ds cd
      (fun c => { c with claim := { c.claim with format := Evidence.Records.format + 1 } })
    ¬ ReceiptEnvelope receiptContext answerImage r ∧
      ¬ PreLinkEnvelope receiptContext input r.certificate bir output (registeredBuild output assembly) := by
  intro _
  exact ⟨fun h => Nat.succ_ne_self _ h.1, fun h => Nat.succ_ne_self _ h.1⟩

/-- A certificate naming another source path than the input's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c =>
        { c with identity := { c.identity with sourcePath := input.path ++ "x" } }) := by
  intro h
  have same : input.path ++ "x" = input.path := h.2.1.2.1.2.1
  have length := congrArg String.length same
  simp [String.length_append] at length

/-- A certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c =>
        { c with identity := { c.identity with compiler := Digest.of .compiler "other compiler".toUTF8 } }) := by
  intro h
  exact otherCompiler_ne h.2.1.2.1.2.2.1

/-- A certificate whose lowering path is not the LCB path of its target is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ checksOf input bir output assembly
      (withCertificate input output assembly ds cd ({ · with loweringPath := .llvm })) := by
  intro h
  exact (by decide : LoweringPath.llvm ≠ lcbPath sampleProfile.target) h.2.1.2.2.1

/-- A certificate whose runtime-input digest is not the registered output's is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) {x : Digest .runtimeInput}
    (recorded : Digest.sha .runtimeInput (output.runtimeInput ++ ⟨#[0]⟩) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with runtimeInput := x }
        | other => other }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.1.2.2.2.2.2.2.2.2.2.1

/-- A certificate whose BIR digest is not that of the run's BIR carrier is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload bir ++ ⟨#[0]⟩) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      (withCertificate input output assembly ds cd ({ · with bir := x })) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.1.2.2.2.1

/-- A certificate whose trap-table digest is not that of the registered output's trap table is
refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) {x : Digest .siteTable}
    (recorded : Digest.sha .siteTable (payload output.sites ++ ⟨#[0]⟩) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := x }
        | other => other }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.1.2.2.2.2.2.2.2.2.1

/-- A certificate whose LCB source-function digest is not that of the registered output's body is
refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) {x : Digest .lcbFunction}
    (recorded : Digest.sha .lcbFunction (payload output.body ++ ⟨#[0]⟩) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with function := x }
        | other => other }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.1.2.2.2.2.2.2.1

/-- A certificate whose LCB job digest is not that of the registered output's job is refused. -/
example (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) {x : Digest .lcbJob}
    (recorded : Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob output.body) ++ ⟨#[0]⟩) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf input bir output assembly
      (withCertificate input output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with job := x }
        | other => other }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.1.2.2.2.2.2.2.2.1

/-! #### Substitution between registered carriers

The controls above change a digest's bytes. These record the digest of another registered
program's carrier instead. Every carrier digest hashes the carrier's canonical encoding
(`Wire.Canonical.payload`), which is injective (`payload_injective`), so a substitution is refused
as soon as the two carriers differ; the kernel evaluates, on both registered runs, which part of
the carriers differs and which parts agree, so each control isolates the part it targets. -/

/-- The overflow program of the registered unchecked-route controls. -/
private def overflowInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/sum.con"
    r#"// overflow control
fn main() -> u8 {
return 250 + 6;
}
"#.toUTF8).toOption.get (by rfl)

/-- A registered run the kernel evaluates, with the parser run from the certified sparse engine
(`Driver.KernelEval.carriers_of_sparse`), to carriers satisfying `test`. -/
private theorem carriers_of_eval {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {test : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile → Bool}
    (h : (match Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
      | some (.ok c) => test c
      | _ => false) = true) :
    ∃ c, Driver.carriers (Driver.production profile) route input.stageSource = .ok c ∧ test c = true := by
  revert h
  cases sparse : Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
  | none => intro h; cases h
  | some result =>
    cases result with
    | error _ => intro h; cases h
    | ok c => intro h; exact ⟨c, Driver.KernelEval.carriers_of_sparse sparse, h⟩

/-- The carriers of a successful run are determined by it. -/
private theorem carriers_unique {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {c c' : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile}
    (ran : Driver.carriers (Driver.production profile) route input.stageSource = .ok c)
    (ran' : Driver.carriers (Driver.production profile) route input.stageSource = .ok c') : c = c' :=
  Except.ok.inj (ran.symm.trans ran')

/-- The LCB profile of the receipt controls, whose recorded SSA work limit is the default. -/
private abbrev lcbSample : Interfaces.Profile :=
  Premises.RegistryLCBProfile sampleProfile

/-- The answer program with another second operand. -/
private def answerOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con"
    r#"fn main() -> u8 { return 20 + 21; }"#.toUTF8).toOption.get (by rfl)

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

/-- Carriers whose trap tables have different entry counts have different payloads. -/
private theorem sites_payload_ne {sites sites' : Interfaces.TrapTable} (sizes : sites.size ≠ sites'.size) :
    payload sites ≠ payload sites' :=
  fun same => sizes (congrArg Array.size (payload_injective same))

/-- The answer program's text under another path. -/
private def answerRenamedInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer_renamed.con"
    r#"fn main() -> u8 { return 20 + 22; }"#.toUTF8).toOption.get (by rfl)

/-- A program with one local, `first`. -/
private def firstInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/local.con"
    r#"fn main() -> u8 { let first: u8 = 42; return first; }"#.toUTF8).toOption.get (by rfl)

/-- The same program with the local named `other`, of the same length. -/
private def otherLocalInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/local.con"
    r#"fn main() -> u8 { let other: u8 = 42; return other; }"#.toUTF8).toOption.get (by rfl)

/-- The registered checked runs of `return 20 + 22` and `return 20 + 21` at that profile: the
first's BIR and output trap tables are empty, the two BIR trap tables are equal, and the BIR
instruction parts (`functions`), the LCB source functions and the LCB jobs differ. -/
private theorem answerPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource = .ok b ∧
      (a.output.sites.size == 0 && a.bir.sites.size == 0 &&
        decide (payload a.bir.sites = payload b.bir.sites) &&
        decide (payload a.bir.functions ≠ payload b.bir.functions) &&
        decide (payload a.output.body ≠ payload b.output.body) &&
        decide (payload (Backend.LCBJob.lcbFunctionJob a.output.body) ≠
          payload (Backend.LCBJob.lcbFunctionJob b.output.body))) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered unchecked runs of the two overflow programs at that profile: one entry in
each BIR trap table and in each output trap table, and output trap tables that differ. -/
private theorem overflowPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 1 && b.bir.sites.size == 1 &&
        a.output.sites.size == 1 && b.output.sites.size == 1 &&
        decide (payload a.output.sites ≠ payload b.output.sites) &&
        decide (payload a.bir ≠ payload b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered checked runs of one program text under two paths: equal BIR trap tables,
equal BIR instruction parts, equal LCB source functions, and BIR carriers that differ (in the
project's file path, a name). -/
private theorem renamedPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked answerRenamedInput.stageSource = .ok b ∧
      (decide (payload a.bir.sites = payload b.bir.sites) &&
        decide (payload a.bir.functions = payload b.bir.functions) &&
        decide (payload a.output.body = payload b.output.body) &&
        decide (payload a.bir.project ≠ payload b.bir.project)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered checked runs of one program with its local named `first` and `other`: equal
BIR trap tables, equal LCB source functions (the LCB function has no names), and BIR
instruction parts that differ (in the evidence keys that name the local). -/
private theorem localPairLCB :
    ∃ a b, Driver.carriers (Driver.production lcbSample) .checked firstInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production lcbSample) .checked otherLocalInput.stageSource = .ok b ∧
      (decide (payload a.bir.sites = payload b.bir.sites) &&
        decide (payload a.output.body = payload b.output.body) &&
        decide (payload a.bir.functions ≠ payload b.bir.functions)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- **BIR carrier substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered overflow run's BIR carrier is refused: their trap tables
have different entry counts. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload overflow.bir) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd
        ({ · with bir := x })) →
      Sha256Collision := by
  intro h
  obtain ⟨a, _, ranA, _, testA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, testO⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at testA testO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by simp only; omega))) recorded h.2.1.2.2.2.1

/-- **Trap-table substitution.** The receipt of the registered answer run whose certificate
records the trap-table digest of the registered overflow run's output is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) {x : Digest .siteTable}
    (recorded : Digest.sha .siteTable (payload overflow.output.sites) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with siteTable := x }
        | other => other }) →
      Sha256Collision := by
  intro h
  obtain ⟨a, _, ranA, _, testA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, testO⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at testA testO
  exact Digest.sha_ne (sites_payload_ne (by simp only; omega)) recorded h.2.1.2.2.2.2.2.2.2.2.1

/-! #### Content-sensitive substitutions

The two controls above tell the registered carriers apart by their trap tables' entry counts.
These pin the content the digests encode, one part at a time.

* **Instruction part.** The registered checked runs of `return 20 + 22` and `return 20 + 21` have
  equal BIR trap tables (both empty: each discharges its one overflow check) and BIR instruction
  parts that differ in an add operand. Recording the second's BIR digest in the first's
  certificate is refused, so a BIR encoder that records only the trap table fails this control.
  The same pair's LCB source functions and jobs differ, and recording the second's function or
  job digest is refused.
* **Trap-table part.** The registered unchecked runs of the overflow program above and of
  `return 255 + 1` each have one trap-table entry, at different operations and spans. Recording
  the second's output trap-table digest in the first's certificate is refused, so a trap-table
  encoder that records only the entry count fails. No pair of registered BIR carriers differs in
  trap entries alone, since each entry's origin is also its operation's in the instruction part;
  the BIR encoder's trap-table part is isolated by a carrier that is the registered answer run's
  with only its trap table replaced by the registered overflow run's.
* **Content the `Repr` text carried (ISS-0160).** One program text under two paths gives BIR
  carriers with equal trap tables, equal instruction parts and equal LCB source functions, that
  differ only in the project's file path, a name. One program with its local named `first` and
  `other` (names of equal length, so every span agrees) gives BIR carriers with equal trap tables
  and equal LCB source functions whose instruction parts differ only in the evidence keys that
  name the local. Recording either pair's second BIR digest in the first's certificate is
  refused. The kernel-evaluable prefix the previous test encoder hashed (trap entries, and
  operations with their sites and spans but not their evidence keys) could tell neither pair
  apart. Slice 0's programs are all of type `u8` and admit no mutable local, so no registered
  pair differs in a type, a layout or mutability alone; the codec writes all three
  (`Evidence.Carriers`, "The rule").

The registered checked runs these controls evaluate have empty trap tables, so no checked run
hosts a same-count, different-entry substitution under `RegistryReceiptChecks`, whose last
conjunct is the checked run (`InstanceRunAt`). The trap-table content controls are therefore
stated on `PreLinkEnvelope`, the conjunct of `RegistryReceiptChecks` that carries every digest
equation, at the registered unchecked runs' certificates, which pass it
(`registeredEnvelope`). -/

/-- **BIR instruction substitution.** The receipt of the registered answer run whose certificate
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is equal, is
refused. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload other.bir) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd
        ({ · with bir := x })) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm test.1.1.2)) recorded h.2.1.2.2.2.1

/-- **LCB source-function substitution.** The receipt of the registered answer run whose
certificate records the LCB source-function digest of the registered run of `return 20 + 21` is
refused. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly : String) {x : Digest .lcbFunction}
    (recorded : Digest.sha .lcbFunction (payload other.output.body) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with function := x }
        | other => other }) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (Ne.symm test.1.2) recorded h.2.1.2.2.2.2.2.2.1

/-- **LCB job substitution.** The receipt of the registered answer run whose certificate records
the LCB job digest of the registered run of `return 20 + 21` is refused. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked answerOtherInput.stageSource =
      .ok other) (assembly : String) {x : Digest .lcbJob}
    (recorded : Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob other.output.body)) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd fun c => { c with inputs := match c.inputs with
        | .lcb i => .lcb { i with job := x }
        | other => other }) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (Ne.symm test.2) recorded h.2.1.2.2.2.2.2.2.2.1

/-- **BIR substitution by path (ISS-0160).** The receipt of the registered answer run whose
certificate records the BIR digest of the registered run of the same text under another path,
whose trap table, instruction part and LCB source function are equal, is refused. -/
example {answer renamed : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranRenamed : Driver.carriers (Driver.production lcbSample) .checked answerRenamedInput.stageSource =
      .ok renamed) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload renamed.bir) = some x) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    checksOf answerInput answer.bir answer.output assembly
      (withCertificate answerInput answer.output assembly ds cd
        ({ · with bir := x })) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := renamedPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranRenamed ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (payload_ne_of (·.project) (Ne.symm test.2)) recorded h.2.1.2.2.2.1

/-- The certificate of a registered build with the producer's digests passes the envelope: claim
format, identity, LCB lowering path, BIR digest and LCB inputs. -/
private theorem registeredEnvelope (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String)
    {ds : RunDigests} (digests : ds.LCB input bir output (registeredBuild output assembly)) :
    PreLinkEnvelope receiptContext input
      (registeredCertificate input (registeredBuild output assembly) ds) bir output
      (registeredBuild output assembly) :=
  let ⟨source, bir, function, job, sites, runtime, bodyAssembly, runtimeAssembly, bodyObject,
    runtimeObject, _⟩ := digests
  ⟨rfl, ⟨source, rfl, Digest.sha_of _, Digest.sha_of _⟩, rfl, bir, rfl, rfl, function, job, sites,
    runtime, bodyAssembly, runtimeAssembly, bodyObject, runtimeObject⟩

/-- **BIR substitution by a local's name (ISS-0160).** The certificate of the registered run with
the local `first` that records the BIR digest of the registered run with the local `other`, whose
trap table and LCB source function are equal, is refused by the envelope. -/
example {first other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked firstInput.stageSource = .ok first)
    (ranOther : Driver.carriers (Driver.production lcbSample) .checked otherLocalInput.stageSource =
      .ok other) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload other.bir) = some x) (ds : RunDigests) :
    PreLinkEnvelope receiptContext firstInput
      ({ registeredCertificate firstInput (registeredBuild first.output assembly) ds with
        bir := x })
      first.bir first.output (registeredBuild first.output assembly) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := localPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm test.2)) recorded h.2.2.2.1

/-- The registered unchecked overflow run's certificate passes the envelope. -/
example : ∃ a : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample,
    Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok a ∧
    ∀ assembly (ds : RunDigests), ds.LCB overflowInput a.bir a.output (registeredBuild a.output assembly) →
      PreLinkEnvelope receiptContext overflowInput
        (registeredCertificate overflowInput (registeredBuild a.output assembly) ds)
        a.bir a.output (registeredBuild a.output assembly) :=
  let ⟨a, _, ranA, _, _⟩ := overflowPairLCB
  ⟨a, ranA, fun assembly _ digests => registeredEnvelope overflowInput a.bir a.output assembly digests⟩

/-- **Trap-table content substitution.** The certificate of the registered unchecked overflow
run that records the trap-table digest of the registered unchecked run of `return 255 + 1`,
whose trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) {x : Digest .siteTable}
    (recorded : Digest.sha .siteTable (payload other.output.sites) = some x) (ds : RunDigests) :
    PreLinkEnvelope receiptContext overflowInput
      ({ registeredCertificate overflowInput (registeredBuild overflow.output assembly) ds with
        inputs := match (registeredCertificate overflowInput (registeredBuild overflow.output assembly) ds).inputs with
          | .lcb i => .lcb { i with siteTable := x }
          | inputs => inputs })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (Ne.symm test.1.2) recorded h.2.2.2.2.2.2.2.2.1

/-- **BIR substitution between same-count trap tables.** The certificate of the registered
unchecked overflow run that records the BIR digest of the registered unchecked run of
`return 255 + 1`, whose BIR trap table has as many entries, is refused by the envelope. -/
example {overflow other : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource = .ok overflow)
    (ranOther : Driver.carriers (Driver.production lcbSample) .unchecked overflowOtherInput.stageSource =
      .ok other) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload other.bir) = some x) (ds : RunDigests) :
    PreLinkEnvelope receiptContext overflowInput
      ({ registeredCertificate overflowInput (registeredBuild overflow.output assembly) ds with
        bir := x })
      overflow.bir overflow.output (registeredBuild overflow.output assembly) →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (Ne.symm test.2) recorded h.2.2.2.1

/-- **BIR trap-table part.** The certificate of the registered answer run that records the BIR
digest of its own BIR carrier with only the trap table replaced by the registered overflow run's
is refused by the envelope. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production lcbSample) .unchecked overflowInput.stageSource =
      .ok overflow) (assembly : String) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload ({ answer.bir with sites := overflow.bir.sites } : RegistryBIR lcbSample)) = some x) (ds : RunDigests) :
    PreLinkEnvelope receiptContext answerInput
      ({ registeredCertificate answerInput (registeredBuild answer.output assembly) ds with
        bir := x })
      answer.bir answer.output (registeredBuild answer.output assembly) →
      Sha256Collision := by
  intro h
  obtain ⟨a, _, ranA, _, testA⟩ := answerPairLCB
  obtain ⟨o, _, ranO, _, testO⟩ := overflowPairLCB
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at testA testO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by simp only; omega))) recorded h.2.2.2.1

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
private def registeredLLVMCertificate (native : ImageTheorem.Profile) (input : Stages.Input)
    (ds : RunDigests) (manifest : Driver.Project.ManifestIdentity := .absent) : PreLinkCertificate :=
  { testPreLink with
    profile := native
    tools := native.tools.map fun pin => ⟨pin, ds.tool pin⟩
    identity := ⟨ds.source, Digest.of .compiler testContext.compiler,
      Digest.of .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩
    bir := ds.bir
    inputs := .llvm ⟨ds.componentModule, ds.launcherModule, testEvidence, ds.componentObject,
      ds.launcherObject⟩
    orderedLinkInputs := ds.linkInputs }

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
      .checked input.stageSource = .ok c)
    {ds : RunDigests} (digests : ds.LLVM native input c.bir c.output registeredLLVMBuild) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input manifest
      (registeredLLVMCertificate native input ds identity) c.bir c.output registeredLLVMBuild := by
  obtain ⟨source, bir, component, launcher, componentObject, launcherObject, links, tools⟩ := digests
  refine ⟨rfl, ⟨source, rfl, Digest.sha_of _, Digest.sha_of _⟩, rfl, bir,
    ⟨component, launcher, componentObject, launcherObject⟩, ⟨?_, ?_⟩, links, ⟨c, ran, rfl, rfl⟩,
    project, rfl⟩
  · change List.map _ (List.map _ native.tools) = native.tools
    rw [List.map_map]
    exact List.map_id _
  · intro pin member
    obtain ⟨invocation, mem, rfl⟩ := List.mem_map.mp member
    exact ⟨invocation.tool.toUTF8, rfl, tools invocation mem⟩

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
        { testClaim .llvm with format := Evidence.Records.format + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with statement := (testClaim .lcb).statement } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (testClaim .lcb) = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (Driver.slice0Claim Evidence.Records.format ⟨ConcreteSpec.StageInterface.slice0, .llvm, .unchecked⟩) =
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
    Driver.selectClaim { testClaims with format := fun _ => Evidence.Records.format + 1 } (checkedKey .llvm)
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
      .checked input.stageSource = .ok c)
    {ds : RunDigests} (digests : ds.LLVM native input c.bir c.output registeredLLVMBuild) :
    SelectedLLVMPreLinkChecks testClaims .checked testContext input manifest
      (registeredLLVMCertificate native input ds identity) c.bir c.output
      registeredLLVMBuild :=
  ⟨testSelection .llvm, rfl, registeredLLVMPreLinkChecks native input project ran digests⟩

/-- A certificate recording the registered claim at another evidence version is refused at the
shared selection, whatever its other fields. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) (ds : RunDigests) :
    ¬ SelectedLLVMPreLinkChecks testClaims .checked testContext input none
      { registeredLLVMCertificate native input ds with
        claim := { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } }
      bir output registeredLLVMBuild := by
  rintro ⟨_, selected, _⟩
  cases selected

/-- At a selection, a certificate recording another claim than the selected one is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input ds with
        claim := testClaim .lcb }
      bir output registeredLLVMBuild :=
  fun h => by cases h.2.2.2.2.2.2.2.2.2

/-- The LLVM pre-link check of the registered certificate with its LLVM inputs changed by `f`. -/
private abbrev llvmChecksWith (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) (ds : RunDigests)
    (f : LLVMInputs → LLVMInputs) : Prop :=
  RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
    { registeredLLVMCertificate native input ds with
      inputs := match (registeredLLVMCertificate native input ds).inputs with
        | .llvm i => .llvm (f i)
        | other => other }
    bir output registeredLLVMBuild

/-- An LLVM certificate whose BIR digest is not that of the run's BIR carrier is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload bir ++ ⟨#[0]⟩) = some x) (ds : RunDigests) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input ds with
        bir := x } bir output registeredLLVMBuild →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.2.2.1

/-- A component-module digest of other bytes than the output's component module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) {x : Digest .llvmModule}
    (recorded : Digest.sha .llvmModule (output.bytesAt .component ++ ⟨#[0]⟩) = some x) (ds : RunDigests) :
    llvmChecksWith native input bir output ds
      ({ · with componentModule := x }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.2.2.2.1.1

/-- A launcher-module digest of other bytes than the output's launcher module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) {x : Digest .llvmModule}
    (recorded : Digest.sha .llvmModule (output.bytesAt .launcher ++ ⟨#[0]⟩) = some x) (ds : RunDigests) :
    llvmChecksWith native input bir output ds
      ({ · with launcherModule := x }) →
      Sha256Collision :=
  fun h => Digest.sha_ne (append_byte_ne _) recorded h.2.2.2.2.1.2.1

/-- A component-object digest of other bytes than the build's component object is refused (the kernel
evaluates both digests). -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) (ds : RunDigests) :
    ¬ llvmChecksWith native input bir output ds
      ({ · with componentObject := Digest.of .objectFile (registeredLLVMBuild.componentObject ++ ⟨#[0]⟩) }) :=
  fun h => (by decide +kernel : Digest.sha .objectFile registeredLLVMBuild.componentObject ≠
    some (Digest.of .objectFile (registeredLLVMBuild.componentObject ++ ⟨#[0]⟩))) h.2.2.2.2.1.2.2.1

/-- A launcher-object digest of other bytes than the build's launcher object is refused (the kernel
evaluates both digests). -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) (ds : RunDigests) :
    ¬ llvmChecksWith native input bir output ds
      ({ · with launcherObject := Digest.of .objectFile (registeredLLVMBuild.launcherObject ++ ⟨#[0]⟩) }) :=
  fun h => (by decide +kernel : Digest.sha .objectFile registeredLLVMBuild.launcherObject ≠
    some (Digest.of .objectFile (registeredLLVMBuild.launcherObject ++ ⟨#[0]⟩))) h.2.2.2.2.1.2.2.2

/-- Swapping the two module digests is refused whenever the output's two modules differ, unless
SHA-256 collides: the launcher digest the producer records is then the component module's too. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native))
    (differ : output.bytesAt .component ≠ output.bytesAt .launcher) (ds : RunDigests)
    (launched : Digest.sha .llvmModule (output.bytesAt .launcher) = some ds.launcherModule) :
    llvmChecksWith native input bir output ds
      (fun i => { i with componentModule := i.launcherModule, launcherModule := i.componentModule }) →
      Sha256Collision :=
  fun h => Digest.sha_ne differ h.2.2.2.2.1.1 launched

/-- The source digest of a literal test input, its size decided by the kernel. -/
private def sourceDigest (input : Stages.Input) (small : input.source.size < 2^60 := by decide +kernel) :
    Digest .source :=
  Digest.of .source input.source (Digest.defined_of_size small)

/-- A literal test input's source digest is its producer's. -/
private theorem sourceDigest_sha (input : Stages.Input) (small : input.source.size < 2^60 := by decide +kernel) :
    Digest.sha .source input.source = some (sourceDigest input small) :=
  Digest.sha_of _

/-- The refusal certificate of `input`, recording the source digest `source`, refusing with
`refusal` at `stage`. -/
private def refusalCertificate (input : Stages.Input) (source : Digest .source) (stage : RefusalStage)
    (refusal : Refusal) (manifest : Driver.Project.ManifestIdentity := .absent) : RefusalCertificate :=
  ⟨Evidence.Records.format, ⟨source, Digest.of .compiler testContext.compiler,
    Digest.of .spec testContext.spec, input.path,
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
    {source : Digest .source} (sourced : Digest.sha .source input.source = some source)
    {stage : RefusalStage} {refusal : Refusal} (replayed : RegistryRefusalAt input stage refusal)
    (project : stage.ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage) :
    RegistryRefusalChecks testEvidenceReader.evidence testContext input manifest
      (refusalCertificate input source stage refusal identity) := by
  refine ⟨rfl, ⟨sourced, rfl, Digest.sha_of _, Digest.sha_of _⟩, singleRefusalOrdered,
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
      .error refusal) {source : Digest .source} (sourced : Digest.sha .source input.source = some source) :
    ∃ stage, stage.Selects backend target (Driver.ssaWorkOf resolution.settings) ∧
      RegistryRefusalChecks testEvidenceReader.evidence testContext input manifest
        (refusalCertificate input source stage refusal resolution.identity) := by
  have project : ProjectMatches manifest resolution.identity ConcreteSpec.Project.supportedLanguage
      (Driver.ssaWorkOf resolution.settings) := by
    unfold ProjectMatches manifestSelection
    rw [resolved, ← Driver.Project.resolve_supported resolved]
    rfl
  obtain ⟨stage, selected, replayed⟩ := RegistryRefusalAt.of_build refused
  exact ⟨stage, selected, registeredRefusalChecks input sourced replayed (selected.projectMatches project)⟩

/-- A refusal certificate naming another refusal than the replayed one at the same stage is
refused. -/
example (input : Stages.Input) {stage : RefusalStage} {refusal other : Refusal}
    (replayed : RegistryRefusalAt input stage refusal) (differs : other ≠ refusal) (source : Digest .source) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none (refusalCertificate input source stage other) := by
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
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) (source : Digest .source) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none
      { refusalCertificate input source stage refusal with schemaVersion := Evidence.Records.format + 1 } :=
  fun h => Nat.succ_ne_self _ h.1

/-- A refusal certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) (source : Digest .source) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none
      { refusalCertificate input source stage refusal with
        identity := { (refusalCertificate input source stage refusal).identity with
          compiler := Digest.of .compiler "other compiler".toUTF8 } } :=
  fun h => otherCompiler_ne h.2.1.2.2.1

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
example : RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal) :=
  registeredRefusalChecks answerInput (sourceDigest_sha answerInput) answerNoSlot projectMatches_standalone

/-- A target-phase replay at a profile where the target phase succeeds fails. -/
private theorem target_ok_not_replayed {profile : Interfaces.Profile} {stage : Driver.TargetStage}
    {refusal : Refusal}
    (ok : ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production profile) admitted = .ok output) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
      (refusalCertificate answerInput (sourceDigest answerInput) (.target profile stage) refusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', output, source', staged'⟩ := ok
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'

/-- Stage only: the same refusal and profile recorded at another target-phase stage is refused. -/
example (stage : Driver.TargetStage) (other : stage ≠ .birSlots) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot stage) slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', _, source', staged', _⟩ := answerNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  exact other rfl

/-- Stage only: the same refusal recorded at the source phase is refused (the source phase
succeeds). -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) .shared slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨replayed, _⟩⟩, _⟩
  obtain ⟨_, _, source, _⟩ := answerNoSlot
  change Driver.sourcePhase _ = _ at replayed
  rw [source] at replayed; cases replayed

/-- Profile only: the same refusal and stage recorded at the LLVM production profile is refused. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmProduction .birSlots) slotRefusal) :=
  target_ok_not_replayed answerLLVMProduction

/-- Profile only, the resource limit alone: the same refusal and stage recorded at the LLVM
profile whose slot bound is one instead of zero is refused. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmOneSlot .birSlots) slotRefusal) :=
  target_ok_not_replayed answerOneSlot

/-- Profile only, the backend alone: the same refusal and stage recorded at the zero-slot LCB
profile is refused (that profile's refusal names LCB). -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) (.target lcbNoSlot .birSlots) slotRefusal) := by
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
profile: the first's BIR trap table empty, the two equal, and BIR instruction parts that
differ. -/
private theorem answerPairLLVM :
    ∃ a b, Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 0 && decide (payload a.bir.sites = payload b.bir.sites) &&
        decide (payload a.bir.functions ≠ payload b.bir.functions)) = true :=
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
    ∀ ds : RunDigests, ds.LLVM nativeProduction answerInput c.bir c.output registeredLLVMBuild →
    SelectedLLVMPreLinkChecks testClaims .checked testContext
    answerInput none (registeredLLVMCertificate nativeProduction answerInput ds)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, fun _ digests => ⟨testSelection .llvm, rfl,
    registeredLLVMPreLinkChecks nativeProduction answerInput projectMatches_standalone ran digests⟩⟩

/-- **BIR carrier substitution (LLVM).** The certificate of the registered answer run that records
the BIR digest of the registered overflow run's BIR carrier is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource =
      .ok overflow) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload overflow.bir) = some x) (ds : RunDigests) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput ds with
        bir := x }
      answer.bir answer.output registeredLLVMBuild →
      Sha256Collision := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLLVM
  obtain ⟨o, ranO, sizeO⟩ := overflowLLVMCarriers
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizeO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by omega))) recorded h.2.2.2.1

/-- **BIR content substitution (LLVM).** The certificate of the registered answer run that
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is identical
(both empty), is refused, so a BIR encoder that records only the trap table, or only its entry
count, fails this control. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource =
      .ok other) {x : Digest .bir}
    (recorded : Digest.sha .bir (payload other.bir) = some x) (ds : RunDigests) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput ds with
        bir := x }
      answer.bir answer.output registeredLLVMBuild →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLLVM
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, decide_eq_true_eq] at test
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm test.2)) recorded h.2.2.2.1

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
carrier and output at the profile it then selects, unless SHA-256 collides: its module digests
are the producer's, of bytes rendered for x86-64 Linux. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile nativeProduction)}
    (_ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile nativeProduction))
      .checked input.stageSource = .ok c)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile nativeMacos))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile nativeMacos)) (ds : RunDigests)
    (component : Digest.sha .llvmModule (c.output.bytesAt .component) = some ds.componentModule) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate nativeProduction input ds with
        profile := nativeMacos } bir output registeredLLVMBuild →
      Sha256Collision :=
  fun h => Digest.sha_ne (bytesAt_x86_ne_macos rfl rfl c.output output .component .component)
    component h.2.2.2.2.1.1

/-- Profile only, the slot bound alone: the certificate of the registered answer run at the
production profile with only its recorded slot bound changed to zero is refused for every BIR
carrier and output, because the registered run at the zero-slot profile refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (_ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput ds with
        profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged run ran

/-- The certificate of the registered one-slot answer run at the one-slot profile passes. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot,
    ∀ ds : RunDigests, ds.LLVM nativeOneSlot answerInput c.bir c.output registeredLLVMBuild →
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext
    answerInput none (registeredLLVMCertificate nativeOneSlot answerInput ds)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerOneSlotCarriers
  ⟨c, fun _ digests => registeredLLVMPreLinkChecks nativeOneSlot answerInput projectMatches_standalone ran digests⟩

/-- **The one-slot output with a zero-slot certificate.** The certificate of the registered
answer run at the one-slot profile, with its recorded profile the zero-slot profile that the
registered driver refuses, is refused for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot}
    (_ran : Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeOneSlot answerInput ds with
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
    ∀ ds : RunDigests, ds.LLVM nativeRaised answerInput c.bir c.output registeredLLVMBuild →
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeRaised answerInput ds
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerRaisedCarriers
  ⟨c, fun _ digests => registeredLLVMPreLinkChecks nativeRaised answerInput raisedManifest_project ran digests⟩

/-- **Recorded limit only.** The same certificate recording single-file mode's absent manifest,
replayed against single-file mode with the default limit, is refused although both limits admit the
program. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeRaised answerInput ds)
      c.bir c.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2.2.2.2.1

/-- **Manifest limit only.** The certificate of the registered answer run at the production profile,
recording the raising manifest's identity, replayed against the raising manifest is refused,
although that run passes against the default. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeProduction answerInput ds
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2.2.2.2.1

/-- **Missing or unsupported pin.** The certificate that passes against the raising manifest is
refused when that manifest lacks its pin or pins version 0.2, even recording that manifest's
identity: the resolver refuses both. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unpinnedRaised
      (registeredLLVMCertificate nativeRaised answerInput ds
        (recorded unpinnedRaised))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unsupportedRaised
      (registeredLLVMCertificate nativeRaised answerInput ds
        (recorded unsupportedRaised))
      c.bir c.output registeredLLVMBuild :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2.2.2.2.1⟩

/-- **Recorded version only.** The certificate of the registered answer run at the production
profile, which passes in single-file mode, is refused there once it records version 0.2, although
the program still compiles at the recorded profile. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput ds with
        identity := { (registeredLLVMCertificate nativeProduction answerInput ds).identity with languageRules := ⟨0, 2⟩ } }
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
    ∀ ds : RunDigests, ds.LLVM nativeProduction answerInput c.bir c.output registeredLLVMBuild →
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput ds
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, fun _ digests => registeredLLVMPreLinkChecks nativeProduction answerInput pinnedOnly_project ran digests⟩

/-- **Manifest bytes only.** That certificate is refused against the whitespace-only variant, which
selects the same version and limit: a different manifest. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput spacedOnly
      (registeredLLVMCertificate nativeProduction answerInput ds
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
    h.2.2.2.2.2.2.2.2.1

/-- **Absence only.** It is refused in single-file mode, and the single-file certificate, recording
the absent manifest, is refused against the pin-only manifest: absence is bound. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeProduction answerInput ds
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput ds)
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
example : RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput raisedManifest
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmRaisedNoSlot .birSlots) slotRefusal
      (recorded raisedManifest)) :=
  registeredRefusalChecks answerInput (sourceDigest_sha answerInput) answerRaisedNoSlot raisedManifest_project

/-- **Recorded limit only (refusal).** Recording the absent manifest and replayed against
single-file mode it is refused, although the refusal replays at the recorded profile. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmRaisedNoSlot .birSlots) slotRefusal) :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2

/-- **Manifest limit only (refusal).** The default-limit refusal certificate, recording the raising
manifest's identity, replayed against the raising manifest is refused. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput raisedManifest
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal (recorded raisedManifest)) :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2

/-- **Missing or unsupported pin (refusal).** The refusal certificate that passes against the
raising manifest is refused when that manifest lacks its pin or pins version 0.2. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput unpinnedRaised
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unpinnedRaised)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput unsupportedRaised
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unsupportedRaised)) :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2⟩

/-- **Recorded version only (refusal).** The zero-slot refusal certificate, which passes in
single-file mode, is refused there once it records version 0.2. -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
    { refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal with
      identity := { (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal).identity
        with languageRules := ⟨0, 2⟩ } } :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork) (by decide) h.2.2.2.2.2

/-- **Manifest bytes only (refusal).** The zero-slot refusal certificate recording the pin-only
manifest's identity passes against it and is refused against its whitespace-only variant. -/
example : RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput spacedOnly
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) :=
  ⟨registeredRefusalChecks answerInput (sourceDigest_sha answerInput) answerNoSlot pinnedOnly_project,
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
    RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput spacedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput unpinnedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal (recorded unpinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput unsupportedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal (recorded unsupportedOnly)) := by
  obtain ⟨refusal, source⟩ := unknownLocalRefused
  have shared : RefusalStage.ProjectMatches pinnedOnly (recorded pinnedOnly)
      ConcreteSpec.Project.supportedLanguage .shared := by
    change (manifestSelection pinnedOnly).map (fun s => (s.1, s.2.1)) = _
    rw [pinnedOnly_project]; rfl
  refine ⟨refusal, registeredRefusalChecks unknownLocalInput (sourceDigest_sha unknownLocalInput) source shared, ?_, ?_, ?_⟩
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
  .present ⟨⟨Array.replicate 32 0⟩, rfl⟩

private theorem pinnedOnly_ne_tampered : recorded pinnedOnly ≠ tamperedDigest := by decide +kernel

/-- **Tampered digest (LLVM).** -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} (ds : RunDigests) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput ds
        tamperedDigest)
      c.bir c.output registeredLLVMBuild :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2.2.2.2.1

/-- **Tampered digest (target-stage refusal).** -/
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly
    (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal tamperedDigest) :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2

/-- **Tampered digest, project and single-file swaps and recorded version (shared source-phase
refusal).** For every refusal: a certificate recording the tampered digest is refused against the
pin-only manifest; one recording the pin-only manifest is refused in single-file mode; one
recording the absent manifest is refused against the pin-only manifest; and one recording version
0.2 is refused in single-file mode. -/
example (refusal : Refusal) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal tamperedDigest) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput none
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput none
      { refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal with
        identity := { (refusalCertificate unknownLocalInput (sourceDigest unknownLocalInput) .shared refusal).identity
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
example : ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly
      (refusalCertificate answerInput (sourceDigest answerInput) (.target llvmNoSlot .birSlots) slotRefusal) :=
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
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (withCertificate answerInput c.output assembly ds cd
        fun cert => { cert with identity := { cert.identity with manifest := tamperedDigest } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput spacedOnly
      (withCertificate answerInput c.output assembly ds cd
        fun cert => { cert with identity := { cert.identity with manifest := recorded pinnedOnly } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.output assembly ds cd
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
      { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 })) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.output assembly ds cd
        ({ · with profile := { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 } }))
      bir output (registeredBuild c.output assembly) answerImage :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2.2.1

/-- **Recorded version only (LCB receipt).** The receipt of a registered answer run, which passes
in single-file mode (`registeredReceiptChecks`), is refused there once its certificate records
version 0.2. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.output assembly ds cd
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
    {ds : RunDigests} (digests : ds.LCB input c.bir c.output (registeredBuild c.output assembly))
    {cd : Digest .preLinkCertificate}
    (certified : Digest.sha .preLinkCertificate (payload
      (registeredCertificate input (registeredBuild c.output assembly) ds (recorded pinnedOnly))) = some cd) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools (testNoteFormat answerImage) input
      pinnedOnly (receiptOf input c.output assembly ds cd (recorded pinnedOnly)) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  registeredReceiptChecks input ran assembled pinnedOnly_project digests certified

/-- **Missing or unsupported pin (LCB receipt).** That passing receipt, with the manifest changed
only in its pin (removed, or requesting 0.2) and the recorded identity updated to the changed
manifest's, is refused for every BIR carrier and output: the limit and every other recorded field
still agree, and the resolver refuses both manifests at the pin gate. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput unpinnedOnly
      (receiptOf answerInput c.output assembly ds cd (recorded unpinnedOnly))
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput unsupportedOnly
      (receiptOf answerInput c.output assembly ds cd (recorded unsupportedOnly))
      bir output (registeredBuild c.output assembly) answerImage :=
  ⟨fun h => ProjectMatches.refused unpinnedOnly_refused h.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedOnly_refused h.2.2.2.2.2.2.1⟩

/-- **Absence only (LCB receipt).** The receipt of a registered answer run, which passes in
single-file mode, is refused against the pin-only manifest, which selects the same version and
limit, for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (receiptOf answerInput c.output assembly ds cd)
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
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleNoSlot)) (ds : RunDigests) (cd : Digest .preLinkCertificate) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.output assembly ds cd ({ · with profile := sampleNoSlot }))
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
