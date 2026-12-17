import Concrete.Theorem
import Concrete.Premises
import Concrete.Driver.Project
import Concrete.Evidence.Digest
import Concrete.Driver.Slice1Payload

/-!
# The evidence schema (R-0743 step 7d.4)

The pre-link certificate, the refusal certificate, the executable note and the receipt are the one
evidence schema (the decision and the kernel replay design are in `Concrete.Evidence.Codecs`).
This module holds their types only, so that their canonical codecs (`Concrete.Evidence.Codecs`,
`Concrete.Evidence.Records`) precede the checks of `Concrete.Certificate` that hash them. Every
digest they record is an `Evidence.Digest` (32 bytes). A record's format is stored once, in its
claim (`PreLinkCertificate.claim`); the refusal certificate and the executable note, which carry
no claim, keep their own `schemaVersion`.
-/

namespace Concrete.Certificate

open ImageTheorem

open Concrete.Evidence (Digest DigestDomain)

/-- Identity common to the pre-link certificate, the refusal certificate and the receipt. -/
structure BuildIdentity where
  source : Digest .source
  compiler : Digest .compiler
  spec : Digest .spec
  sourcePath : String
  /-- The effective language-rules version the build selected (`Driver.Project.resolve`), recorded
  in single-file mode as well, typed (docs/decisions.md#decided-2026-12-06-language-rules-pin, item
  5). The canonical wire format writes its major and minor components as numbers
  (its canonical tree, `Concrete.Evidence.Codecs`); `"0.1"` is the text a manifest pins. -/
  languageRules : ConcreteSpec.Project.LanguageRulesVersion
  /-- The project's root manifest the build resolved (`Driver.Project.Resolution.identity`): the
  fixed marker `absent` in single-file mode, otherwise the evidence digest of the manifest's exact
  bytes in the `manifest` domain (`Evidence.Digest.sha`, role `manifest`, slot 0), not of a
  normalized form, so a change of whitespace or comments is another manifest. The canonical wire
  format writes `absent` as `none` and a present manifest as `some` of its digest, distinct from every
  digest (`Concrete.Evidence.Codecs`). -/
  manifest : Driver.Project.ManifestIdentity
  deriving DecidableEq

/-- A resolved tool pin and its actual effective argument vector. -/
structure PinnedInvocation where
  invocation : ToolInvocation
  binary : Digest .tool
  deriving DecidableEq

/-- Evidence names fixed obligations instead of supplying its own proposition. -/
inductive Obligation where
  | frontend | bir | llvmPrint | lcbAdapter | lcbProfile
  | toolHandoffs | finalImage | refusal
  | external (premise : ExternalPremise)
  /-- The SSA passes of a Slice 1 run: the carrier they hand on is related to the carrier
  `buildSSA` hands off (`Driver.Slice1.SSAPassExact`). Its evidence is a payload
  (`EdgeEvidence.ssaPass`), admitted only against the selected run (`Certificate.SSAPassAdmitted`). -/
  | ssaPasses
  deriving DecidableEq

/-- An evidence reference for one obligation in the artifact's dependency graph: what checked the
obligation when the artifact was produced, and the digest of what it checked. -/
inductive EdgeEvidence where
  /-- The kernel checked this very obligation when the artifact was produced: an issuer may record it only
  then, and not because the kernel could check the obligation, or checked another like it. No producer of
  this library issues it, since each is compiled code that runs no kernel. The record codec reads it
  (`Evidence.Records`), and every replay term refuses a record that carries it: a refusal's node must be
  `compilerChecked` (`Evidence.Replay.refusalGraph`), a certificate's only node is the SSA pass's
  (`Evidence.Replay.Attested`, `Certificate.SSAPassAdmitted`), and a receipt's other nodes are open
  premises and the final image with its binding's evidence (`Certificate.GraphChecks`). -/
  | kernelChecked (evidence : Digest .evidence)
  | driverAttested
  | openPremise (name : String)
  /-- The SSA-pass payload of a Slice 1 run (`Driver.Slice1.SSAPassPayload`): the digests of the
  two SSA carriers (`Digest .ssa`, of their canonical encodings) and the work beside each. -/
  | ssaPass (payload : Driver.Slice1.SSAPassPayload (Digest .ssa))
  /-- A check compiled code evaluated when the artifact was produced, and no kernel did, so the node
  rests on the Lean compiler and runtime (`P_lean_compiler`, `P_lean_runtime`): the final image of an
  image-validated binding (`Certificate.ImageBinding.finalEvidence`), and every refusal
  (`Evidence.Replay.refusalGraph`). A later kernel check of the same obligation (for the image,
  `concrete verify`'s `Native.Verify.lcbImage`; for a refusal, `Concrete.Evidence.Replay`, header) does not
  change the node. -/
  | compilerChecked (evidence : Digest .evidence)
  deriving DecidableEq

/-- A dependency node names its obligation, the evidence used at production, and the exact
nodes on which the obligation depends. Canonical readers will validate the graph and its IDs. -/
structure EvidenceNode where
  id : Nat
  obligation : Obligation
  evidence : EdgeEvidence
  dependencies : List Nat
  deriving DecidableEq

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

/-- Where `concrete build`'s checked route refused: in the source stage (`Driver.sourceStage`: the source limits and the source phase), which is the same at
every profile and backend (`Driver.front_production`, `Driver.Failure.toRefusal_fromFront`), or
at a stage of the target phase (`Driver.TargetStage`) run at the selected registered profile,
which fixes the backend, the target and every limit, the project's `[policy] max-stack-bytes` budget
(`profile.maxImageStackBytes`) among them; or the stack policy after both phases succeed (`stack`), with
the same profile and the digest of the linked image it refused, `none` when the build was refused
before its native jobs (`Driver.targetStackRefusal`). -/
inductive RefusalStage where
  | shared
  | target (profile : Interfaces.Profile) (stage : Driver.TargetStage)
  | stack (profile : Interfaces.Profile) (image : Option (Digest .executable))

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
  backend : Interfaces.BackendKind
  target : Concrete.Backend.LCB.Target
  loweringPath : LoweringPath

/-- The two kernel claims differ in whether the proof includes the final-image stack bound. -/
inductive ImageClaim where
  | conditionalStack
  | provedStack
  deriving DecidableEq

/-- The strength of the receipt's final-image correspondence. -/
inductive ImageBinding where
  | driverAttested
  | imageValidated (claim : ImageClaim) (evidence : Digest .evidence)
  deriving DecidableEq

/-- A fact records its production status and the evidence nodes needed to re-evaluate current
acceptance when a checker or assumption is revoked. -/
inductive FactStatus where
  | established | conditional | refuted | notEstablished | notApplicable
  deriving DecidableEq

inductive FactJudgment where
  | sourceCorrespondence | birCorrespondence | llvmModuleCorrespondence
  | lcbAdapterCorrespondence | lcbProfileValidation | buildHandoffs
  | imageCorrespondence
  /-- The SSA-pass correspondence of a Slice 1 run (`Driver.Slice1.SSAPassExact` between the run's
  SSA endpoints), projected from an admitted SSA-pass node. -/
  | ssaPassCorrespondence
  deriving DecidableEq

/-- A fact with its production status and its direct dependencies in the evidence graph. -/
structure Fact where
  judgment : FactJudgment
  productionStatus : FactStatus
  dependencies : List Nat
  deriving DecidableEq

/-- An offline replay invocation in argument-vector form. -/
structure ReplayCommand where
  invocation : PinnedInvocation
  workingDirectory : String
  deriving DecidableEq

/-- Layer (iii), the external receipt. The optional note and the final executable are hashed
as separate payloads. Upstream inputs and pins remain accessible through the pre-link certificate.
The receipt's own digest, if needed, belongs to its enclosing transport. -/
structure Receipt where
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

end Concrete.Certificate
