import Concrete.Theorem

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
  sites : Concrete.BIR.SiteTable → ByteArray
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
    | .dischargedByStackProof _ => match claim with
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
  | .provedStack => ∀ env, n.launchAdmitted exe env →
      n.stackAdequate exe env profile.maxImageStackBytes

/-- The replayed proved-stack proposition establishes stack adequacy for
every admitted launch of the exact executable, at the profile's byte bound. -/
theorem ImageClaim.checkedStackAdequate {Env : Type} {profile : Profile}
    {reference : TargetReference Env profile.target} {n : NativeModels Env profile reference}
    {path : String} {core : Elab.Output} {exe : ByteArray}
    {codec : Codec} {digest : Digest .evidence}
    (checked : Checked codec digest (ImageClaim.provedStack.proposition n path core exe)) :
    ∀ env, n.launchAdmitted exe env → n.stackAdequate exe env profile.maxImageStackBytes :=
  checked.1.2.2.2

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

end Sanity

end Concrete.Certificate
