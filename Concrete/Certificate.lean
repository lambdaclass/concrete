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
dependency list, which is never inferred from the receipt's declared premises.

The proposition is over the Slice 0 source semantics (`Slice0Source.Execution`, the semantics the
registered refinement `Slice0EndToEnd.registered_refines` is stated against) at the source project
and program: its trap observations name the structural diagnostic slot the compiler emits. The
image decodes, and the image's stack demand (the reference's `stackDemand`, determined from the
exact image bytes by the target's checker, not chosen by the claim) exists and is within the
profile's byte bound; some launch providing it is run-ready, and the image is correct for every
launch providing it. The source then observes something (`ImageClaim.sourceObserves`): the ready
launch's maximal refinement leaves the process neither stuck nor divergent, so it has a result,
which is a source observation. The proved-stack claim adds that every admitted launch provides it
(`ImageStackAdequate`). -/
def ImageClaim.proposition {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} (claim : ImageClaim)
    (n : NativeModels Env profile reference) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (exe : ByteArray) : Prop :=
  (∃ decoded, reference.decode exe = some decoded) ∧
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
    {exe : ByteArray} {read : Digest .evidence → Prop → Prop} {digest : Digest .evidence}
    (checked : Checked read digest (ImageClaim.provedStack.proposition n project program exe)) :
    ImageStackAdequate n exe :=
  have ⟨_, stack, demand, bound, _, _, all⟩ := checked.1
  ⟨stack, demand, bound, all⟩

/-- **A maximal refinement into a source that never diverges gives a source observation.** The
target has an initial state; a finite target state with no result is not stuck, so it has a
successor, which is finite. Without a source observation no finite target state has a result (it
would be one), so these successors make a target run, which the refinement makes a source run. -/
theorem sourceObserves_of_maximal {A B E : Type} {s : ConcreteSpec.Transition.Semantics A E}
    {t : ConcreteSpec.Transition.Semantics B E} {a : A} {b : B}
    (maximal : Contracts.MaximalRefinement s t a b) (converges : ∀ run, ¬ s.diverges a run) :
    ∃ o, s.observes a o := by
  refine Classical.byContradiction fun silent => ?_
  have extend : ∀ q, t.finite b q → ∃ q', t.step b q q' ∧ t.finite b q' := by
    intro q finite
    refine Classical.byContradiction fun final => maximal.2.2 q ⟨finite, fun q' step => ?_, fun o result => ?_⟩
    · obtain ⟨start, initial, path⟩ := finite
      exact final ⟨q', step, start, initial, path.snoc step⟩
    · obtain ⟨p, pf, pr, -⟩ := maximal.1 q o finite result
      exact silent ⟨o, p, pf, pr⟩
  obtain ⟨q₀, initial⟩ := t.initialized b
  let next : {q // t.finite b q} → {q // t.finite b q} := fun q =>
    ⟨Classical.choose (extend q.1 q.2), (Classical.choose_spec (extend q.1 q.2)).2⟩
  let run : Nat → {q // t.finite b q} := fun i =>
    Nat.rec (motive := fun _ => {q // t.finite b q}) ⟨q₀, q₀, initial, .nil q₀⟩ (fun _ q => next q) i
  have stepping : ∀ i, t.step b (run i).1 (run (i + 1)).1 :=
    fun i => (Classical.choose_spec (extend (run i).1 (run i).2)).1
  obtain ⟨source, diverges, -⟩ := maximal.2.1 (fun i => (run i).1) ⟨initial, stepping⟩
  exact converges source diverges

/-- **A claim's source observes something**: the source never diverges
(`Slice0Source.not_diverges`), and a launch is run-ready at the image's demand, where the image is
correct (`sourceObserves_of_maximal`). -/
theorem ImageClaim.sourceObserves {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {claim : ImageClaim} {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} {exe : ByteArray}
    (holds : claim.proposition n project program exe) :
    ∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o :=
  have ⟨_, _, _, _, ⟨env, ready⟩, ⟨_, maximal, _⟩, _⟩ := holds
  sourceObserves_of_maximal (maximal env ready) (ConcreteSpec.Slice0Source.not_diverges _)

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
  obtain ⟨o, observed⟩ := ImageClaim.sourceObserves holds
  obtain ⟨_, stack, demand, _, _, ⟨prefixes, maximal, live⟩, _⟩ := holds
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
source program the registered frontend reads (`ImageBindingReplays`, which `ValidatedReceiptChecks`
adds to the receipt checks). What still needs the run's
values (frontend, BIR and backend correspondence evidence) stays with ISS-0157. -/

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
    (backend : Interfaces.BackendKind) : ExecutableNote :=
  ⟨Evidence.Records.format, certificate,
   c.identity.source, c.identity.compiler, c.identity.spec, c.bir,
   backend, c.profile.target, c.loweringPath⟩

/-- **Every expected note has a digest**: its canonical encoding is a fixed-size record (the format,
five 32-byte digests, `Evidence.Codecs.digest_tree_length`, and three enumerations), far inside
SHA-256's domain. -/
theorem ExpectedNote.defined (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.Defined .executableNote (payload (ExpectedNote c certificate backend)) := by
  apply Digest.defined_of_size
  show (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend)).toArray.size < _
  rw [List.size_toArray, Evidence.Wire.Canonical.encode_eq]
  have := Evidence.Codecs.digest_tree_length certificate
  have := Evidence.Codecs.digest_tree_length c.identity.source
  have := Evidence.Codecs.digest_tree_length c.identity.compiler
  have := Evidence.Codecs.digest_tree_length c.identity.spec
  have := Evidence.Codecs.digest_tree_length c.bir
  have : (Evidence.Wire.Canonical.toTree backend).encode.length = 2 := by cases backend <;> rfl
  have : (Evidence.Wire.Canonical.toTree c.profile.target).encode.length = 2 := by
    cases c.profile.target <;> rfl
  have : (Evidence.Wire.Canonical.toTree c.loweringPath).encode.length = 2 := by
    cases c.loweringPath <;> rfl
  have : (Evidence.Wire.Canonical.toTree Evidence.Records.format).encode.length = 2 := rfl
  have : (Evidence.Wire.Codec.nat.encode 0).length = 1 := rfl
  have : (Evidence.Wire.Codec.nat.encode 2).length = 1 := rfl
  open Evidence.Wire in
  show (Tree.node 0 [Canonical.toTree Evidence.Records.format, Tree.node 0 [Canonical.toTree certificate,
    Tree.node 0 [Canonical.toTree c.identity.source, Tree.node 0 [Canonical.toTree c.identity.compiler,
    Tree.node 0 [Canonical.toTree c.identity.spec, Tree.node 0 [Canonical.toTree c.bir,
    Tree.node 0 [Canonical.toTree backend, Tree.node 0 [Canonical.toTree c.profile.target,
      Canonical.toTree c.loweringPath]]]]]]]]).encode.length < _
  simp only [Evidence.Wire.Tree.encode, Evidence.Wire.Tree.encodeAll, List.length_cons, List.length_append,
    List.length_nil, *]
  omega

/-- The digest of the expected note of `c` with certificate digest `certificate` for `backend`, as
the checked terms recompute it (`Digest.shaList`); every expected note has one
(`ExpectedNote.defined`). -/
def ExpectedNote.digest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) : Digest .executableNote :=
  (Digest.shaList .executableNote (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend))).get
    (by rw [Digest.shaList_eq]; exact ExpectedNote.defined c certificate backend)

theorem ExpectedNote.shaList_digest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.shaList .executableNote (Evidence.Wire.Canonical.encode (ExpectedNote c certificate backend)) =
      some (ExpectedNote.digest c certificate backend) :=
  (Option.some_get _).symm

/-- The expected note's digest is the recorded note `NoteDigest` accepts. -/
theorem ExpectedNote.noteDigest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) :
    Digest.sha .executableNote (payload (ExpectedNote c certificate backend)) =
      some (ExpectedNote.digest c certificate backend) :=
  (Digest.shaList_eq _ _).symm.trans (ExpectedNote.shaList_digest c certificate backend)

/-- Parse the actual note and validate insertion after link. Insertion must leave the
loaded image unchanged, including entry state and relocations. The link inputs and
pre-link digest precede insertion, so the note cannot depend on itself. -/
structure NoteFormat where
  read : ByteArray → Option ByteArray → Prop
  insertNonLoaded : ByteArray → ByteArray → ByteArray → Prop

/-- The recorded note digest, if any, is the digest of the certificate's expected note: a fact
of the record alone, which replay recomputes (`Evidence.Replay.NoteDigestChecks`). -/
def NoteDigest (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate) (backend : Interfaces.BackendKind) :
    Option (Digest .executableNote) → Prop
  | none => True
  | some d => Digest.sha .executableNote (payload (ExpectedNote c certificate backend)) = some d

/-- The note's placement in the published executable: with no note, the executable is the exact
linked image (`RegistryLCBBuild.image`) and reads as having none; with a note, the executable reads
as carrying the expected note's bytes, inserted into the linked image without changing what loads.
A fact of the native files, which replay does not read. -/
def NotePlaced (format : NoteFormat) (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) (linked exe : ByteArray) : Option (Digest .executableNote) → Prop
  | none => exe = linked ∧ format.read exe none
  | some _ =>
    let bytes := payload (ExpectedNote c certificate backend)
    format.read exe (some bytes) ∧ format.insertNonLoaded linked bytes exe

/-- The note, if any, is the certificate's expected note (`NoteDigest`) inserted into the exact
linked image to give the published executable (`NotePlaced`). -/
def NoteMatches (format : NoteFormat) (c : PreLinkCertificate) (certificate : Digest .preLinkCertificate)
    (backend : Interfaces.BackendKind) (linked exe : ByteArray) (digest : Option (Digest .executableNote)) : Prop :=
  NoteDigest c certificate backend digest ∧ NotePlaced format c certificate backend linked exe digest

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
def ImageBindingReplays (read : Digest .evidence → Prop → Prop) (references : NativeReferenceRegistry)
    (slice : ConcreteSpec.StageInterface.Slice) (input : Stages.Input) (profile : Profile)
    (exe : ByteArray) : ImageBinding → Prop
  | .driverAttested => True
  | .imageValidated claim d => slice = ConcreteSpec.StageInterface.slice0 ∧
    ∃ program, SourceProgram input program ∧
      Checked read d (claim.Replays references profile input.project program exe)

/-- **An image-validated binding replays only at Slice 0.** -/
theorem ImageBindingReplays.slice0 {read : Digest .evidence → Prop → Prop} {references : NativeReferenceRegistry}
    {slice : ConcreteSpec.StageInterface.Slice} {input : Stages.Input} {profile : Profile}
    {exe : ByteArray} {claim : ImageClaim} {d : Digest .evidence}
    (replays : ImageBindingReplays read references slice input profile exe (.imageValidated claim d)) :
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
(`ProjectMatches` against the root `manifest`). The frontend, BIR and backend
correspondence evidence and the certificate's own evidence-graph shape over those obligations
stay with ISS-0157; an image-validated binding's replay is the conjunct `ValidatedReceiptChecks`
adds. The certificate's recorded claim is the selection's (`Driver.selectClaim`,
`SelectedReceiptChecks`), and every encoding is fixed. -/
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

/-- **Receipt validation with the image binding's replay**: the registered checks
(`RegistryReceiptChecks`) and, for an image-validated binding, the replay of its claim through the
verifier's reference registry `references` under the selection's evidence reader
(`ImageBindingReplays`; a driver-attested binding replays trivially). It gives the image step's
source-to-image correspondence (`ValidatedReceiptChecks.sourceImageObservations`). The image
checker's receipt (`Concrete.NativeImage.Receipt`) is checked against it. -/
def ValidatedReceiptChecks {slice : ConcreteSpec.StageInterface.Slice} {route : Interfaces.Route}
    (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat) (input : Stages.Input) (manifest : Option ByteArray)
    (r : Receipt)
    (sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  RegistryReceiptChecks ctx tools format input manifest r sel bir output build exe ∧
  ImageBindingReplays sel.codec.evidence references slice input r.certificate.profile exe r.binding

/-- **The image step of an image-validated receipt.** A receipt that passes the validated checks
with an image-validated binding gives, for the source program the registered frontend reads from
its input, the source-to-image correspondence (`Premises.SourceImageObservations`) of the published
executable under the registered reference and policy of its target, with any intermediate views. -/
theorem ValidatedReceiptChecks.sourceImageObservations {slice : ConcreteSpec.StageInterface.Slice}
    {route : Interfaces.Route} {ctx : ReplayContext} {references : NativeReferenceRegistry}
    {tools : NativeTools} {format : NoteFormat} {input : Stages.Input} {manifest : Option ByteArray}
    {r : Receipt}
    {sel : ClaimSelection ⟨slice, .lcb, route⟩ ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile)}
    {output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)}
    {build : Premises.RegistryLCBBuild} {exe : ByteArray} {claim : ImageClaim}
    {d : Digest .evidence}
    (checks : ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe)
    (validated : r.binding = .imageValidated claim d) :
    ∃ program, SourceProgram input program ∧ ∃ reg, references r.certificate.profile.target = some reg ∧
      ∀ views : NativeModels reg.Env r.certificate.profile reg.reference,
        Premises.SourceImageObservations (reg.policy.models views) input.project program exe := by
  have replay := checks.2
  rw [validated] at replay
  obtain ⟨-, program, source, replays, _⟩ := replay
  exact ⟨program, source, replays.sourceImageObservations⟩

/-- **Control: image validation is refused at another slice.** A receipt whose binding is
image-validated fails the validated checks at a selection of any slice other than Slice 0, whatever
its other fields; at Slice 0 the same binding replays (`ConcreteChecks.NativeImage.ImageClaims`,
`production_bindings`). -/
theorem ValidatedReceiptChecks.imageValidated_slice0 {slice : ConcreteSpec.StageInterface.Slice}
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
    ¬ ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe := by
  intro checks
  have replay := checks.2
  rw [validated] at replay
  exact other replay.1

/-- Validated receipt replay at the shared selection: the certificate's recorded claim and the LCB
profile its recorded profile selects choose the instance and the evidence reader from the
registration (`Driver.selectClaim`), and the receipt passes the validated checks at that selection. -/
def SelectedValidatedReceiptChecks (registry : ClaimRegistry) {slice : ConcreteSpec.StageInterface.Slice}
    (route : Interfaces.Route) (ctx : ReplayContext) (references : NativeReferenceRegistry)
    (tools : NativeTools) (format : NoteFormat)
    (input : Stages.Input) (manifest : Option ByteArray) (r : Receipt)
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice)
      (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile))
    (build : Premises.RegistryLCBBuild) (exe : ByteArray) : Prop :=
  ∃ sel, Driver.selectClaim registry ⟨slice, .lcb, route⟩
      ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    ValidatedReceiptChecks ctx references tools format input manifest r sel bir output build exe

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

end Concrete.Certificate

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `Concrete.Evidence.Replay` and `ConcreteChecks.Certificate.Fixtures` unfold these, so their
-- equation lemmas are realized here.
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.finalEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.finalEvidence.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageDependencies.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageDependencies.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.openPremises.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.ImageBinding.openPremises.eq_2
#guard_msgs (drop info) in #print axioms Concrete.Certificate.HasDependencies.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.HasEvidence.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.OrderedGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Certificate.manifestSelection.eq_1
