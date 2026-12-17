import Concrete.Evidence.Refusals

/-!
# Record codecs of the evidence schema (R-0743 step 7d.4)

The canonical codecs of the four schema records (`Concrete.Evidence.Schema`): the pre-link
certificate, the refusal certificate, the executable note and the receipt. Each is a
`Canonical.codec`, a tree written by the rule of `Concrete.Evidence.Tree`, and so are its
components (`Concrete.Evidence.Codecs`: digests, build identity, backend profile, claim, target):
a record is one tree, with no component framed in another format.

A record's fields are written in declaration order, except that the pre-link certificate writes
its claim first, so the format (`ClaimId.format`, the one place a record stores its format version)
is the first field of the certificate; a receipt writes its executable and note digests before its
certificate. A record file is the magic `concrete-evidence` (`Codecs.magic`) followed by the
record's tree (`file`, `receiptFile`, `refusalFile`), read only within `Codecs.recordLimits`
(`within`); a digest of a record (`Receipt.certificateDigest`, the note's certificate digest)
hashes the record's encoding without the magic (`Canonical.payload`).

These codecs replaced the encoder fields of the retired `Certificate.Codec`: every check hashes these
fixed encodings, and a registration supplies only an evidence reader (`Certificate.ClaimEvidence`).
-/

namespace Concrete.Evidence.Records

open Wire Canonical
open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence (Digest DigestDomain)

/-- The record format of this library's codecs: the format every claim records (`ClaimId.format`)
and the schema version of every refusal certificate and executable note. A change to any record
or carrier codec is a new format; replay's claim selection refuses every other
(`Driver.selectClaim`, `Certificate.slice0Claims`). Format `3` records the locus of a positional
admission refusal (`Admission.Refusal.atPosition`), which format `2` did not. Format `4` records the
project's `[policy] max-stack-bytes` budget in the pre-link certificate
(`PreLinkCertificate.policyMaxStackBytes`) and in a target-phase refusal stage, and the stack-budget
refusal (`Refusal.stackBudget`) and the `policy.max-stack-bytes` value refusal
(`SchemaError.maxStackBytes`), which format `3` did not
(docs/decisions.md#amendment-2026-12-06-stack-budget). Format `5` records a boolean manifest
value with its value (`Value.boolean`) and the `[policy]` clause-value refusal
(`SchemaError.clauseValue`, before `maxStackBytes`), which format `4` did not: format `4`'s
encodings of a boolean value and of a `max-stack-bytes` value refusal do not decode in format `5`
(`ConcreteChecks.Evidence.Records`). Format `6` was used twice, each extending format `5` on a
separate branch: one adds the Slice 1 SSA-pass node (the obligation `.ssaPasses`, its payload
evidence `EdgeEvidence.ssaPass` and the fact judgment `.ssaPassCorrespondence`, obligation 5 of
"Obligations for 7d.4", `docs/compiler/STAGE_INTERFACES.md`), the other records the external
premises `stackProvision` and `processFidelity` (R-0754 milestone 2) among an image's open
premises, which shifts the tags of the premises after `imageStack` and of those after `isa`. The
merged library wrote both changes and was format `7`, so a record of either format `6` (and of
format `5`) is refused by its number. Format `8` records a malformed bare manifest value as its own
error (`Manifest.Error.badValue`, before `depth`; R-0759), which format `7` recorded as `malformed`.
That shifts the tags of `depth` and `redefined`: format `7`'s encoding of a depth error is format
`8`'s of a malformed bare value, so only the number tells the two apart, and a record of format `7`
is refused by it (`ConcreteChecks.Evidence.ReplayRefusal`). Format `9` (R-0754) adds the evidence
`EdgeEvidence.compilerChecked`, which the final-image node of an image-validated receipt carries;
no earlier format has a name for a check compiled code made. The addition changes the encoding of driver
attestation (`.driverAttested`), which every driver-attested receipt carries, and no other: format `8`'s
does not decode in format `9` (`ConcreteChecks.Evidence.Replay`), and kernel-checked evidence keeps its
encoding. No earlier schema used `9` (the CLI's registration records
`0`, `Driver.cliClaims`). Format `10` adds the stack-policy refusal stage (`RefusalStage.stack`: the
profile and the refused image's digest) and records a stack-budget refusal's reason
(`StackShortfall`) and the span of the manifest key that sets the limit; format `9` recorded an
optional number and a text there, which are another encoding of `Refusal.stackBudget`. It records the
project's image stack budget in the profile (`Profile.maxImageStackBytes`), where the image claim reads it,
and not a second time beside it: formats `4` to `9` recorded the 8 MiB default in the profile and the budget
as a field of its own in the pre-link certificate and the target-phase stage, so their certificates do not
decode in format `10`. A `shared` stage may record a refusal of the source limits or the `.con` rule
(`Driver.sourceStage`), which replay in format `9` did not reach. A refusal certificate's node is
`compilerChecked` in format `10` at every stage, where formats up to `9` recorded `kernelChecked`. That changes
what the producer records and replay requires, not a codec, so it needs no number of its own; replay refuses the older certificates by theirs. -/
def format : Nat := 10

/-! ## Components -/

instance : Canonical LoweringPath :=
  ofEnum (·.ctorIdx) [.llvm, .lcbVerified, .lcbCompatibility] (fun p => by cases p <;> rfl)
instance : Canonical ToolRole :=
  ofEnum (·.ctorIdx) [.llvmComponentObject, .llvmLauncherObject, .runtimeLowering, .bodyAssembler,
    .runtimeAssembler, .linker] (fun r => by cases r <;> rfl)
instance : Canonical ToolInvocation :=
  ofEquiv (β := ToolRole × String × String × List String) (fun (r, t, v, a) => ⟨r, t, v, a⟩)
    (fun i => (i.role, i.tool, i.revision, i.arguments)) (fun _ => rfl)
/-- A certificate's native profile: target, BIR slot bound, image stack bound, SSA work limit,
tool invocations. -/
instance : Canonical ImageTheorem.Profile :=
  ofEquiv (β := Backend.LCB.Target × Nat × Nat × Nat × List ToolInvocation)
    (fun (t, s, k, w, i) => ⟨t, s, k, w, i⟩)
    (fun p => (p.target, p.maxBIRSlots, p.maxImageStackBytes, p.maxSSAWork, p.tools)) (fun _ => rfl)
instance : Canonical PinnedInvocation :=
  ofEquiv (β := ToolInvocation × Digest .tool) (fun (i, b) => ⟨i, b⟩) (fun p => (p.invocation, p.binary))
    (fun _ => rfl)
instance : Canonical ExternalPremise :=
  ofEnum (·.ctorIdx) [.llvmPrinter, .llvmModuleWellFormed, .llvmModuleSemantics, .llvmObject, .lcbNative,
    .lcbCompatibility, .runtimeLowering, .assembler, .linkInputs, .linker, .decoder, .loader, .runtime,
    .trapRendering, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
    .processFidelity, .buildOrchestration, .digestBinding] (fun p => by cases p <;> rfl)
/-- An obligation: a fixed obligation is the left `nat` of its index; an external premise is the
right. -/
instance : Canonical Obligation :=
  ofEquiv (β := Nat ⊕ ExternalPremise)
    (fun | .inl k => ([.frontend, .bir, .llvmPrint, .lcbAdapter, .lcbProfile, .toolHandoffs, .finalImage,
             .refusal, .ssaPasses][k]?).getD .refusal
         | .inr p => .external p)
    (fun | .frontend => .inl 0 | .bir => .inl 1 | .llvmPrint => .inl 2 | .lcbAdapter => .inl 3
         | .lcbProfile => .inl 4 | .toolHandoffs => .inl 5 | .finalImage => .inl 6 | .refusal => .inl 7
         | .ssaPasses => .inl 8 | .external p => .inr p)
    (fun o => by cases o <;> rfl)
/-- Edge evidence: a kernel-checked evidence digest; driver attestation, or a compiler-checked evidence
digest; an open premise's name; or an SSA-pass payload (its canonical tree, `Driver.Slice1Payload`). The
two kinds that rest on compiled code share a summand, so the payload, the deepest one, nests no deeper
(`receipt_depth`), and kernel-checked evidence keeps format `8`'s encoding. -/
instance : Canonical EdgeEvidence :=
  ofEquiv (β := Digest .evidence ⊕ (Unit ⊕ Digest .evidence) ⊕ String ⊕ Driver.Slice1.SSAPassPayload (Digest .ssa))
    (fun | .inl d => .kernelChecked d
         | .inr (.inl (.inl ())) => .driverAttested | .inr (.inl (.inr d)) => .compilerChecked d
         | .inr (.inr (.inl n)) => .openPremise n | .inr (.inr (.inr p)) => .ssaPass p)
    (fun | .kernelChecked d => .inl d
         | .driverAttested => .inr (.inl (.inl ())) | .compilerChecked d => .inr (.inl (.inr d))
         | .openPremise n => .inr (.inr (.inl n)) | .ssaPass p => .inr (.inr (.inr p)))
    (fun e => by cases e <;> rfl)
instance : Canonical EvidenceNode :=
  ofEquiv (β := Nat × Obligation × EdgeEvidence × List Nat) (fun (i, o, e, d) => ⟨i, o, e, d⟩)
    (fun n => (n.id, n.obligation, n.evidence, n.dependencies)) (fun _ => rfl)
instance : Canonical LLVMInputs :=
  ofEquiv (β := Digest .llvmModule × Digest .llvmModule × Digest .evidence × Digest .objectFile ×
      Digest .objectFile)
    (fun (c, l, e, co, lo) => ⟨c, l, e, co, lo⟩)
    (fun i => (i.componentModule, i.launcherModule, i.checkedCorrespondence, i.componentObject,
      i.launcherObject)) (fun _ => rfl)
instance : Canonical LCBInputs :=
  ofEquiv (β := String × String × Digest .lcbFunction × Digest .lcbJob × Digest .siteTable ×
      Digest .runtimeInput × Digest .evidence × Digest .evidence × Digest .assembly × Digest .assembly ×
      Digest .objectFile × Digest .objectFile)
    (fun (r, c, f, j, s, ri, a, p, ba, ra, bo, ro) => ⟨r, c, f, j, s, ri, a, p, ba, ra, bo, ro⟩)
    (fun i => (i.revision, i.compilerIdentity, i.function, i.job, i.siteTable, i.runtimeInput,
      i.checkedAdapter, i.checkedProfile, i.bodyAssembly, i.runtimeAssembly, i.bodyObject, i.runtimeObject))
    (fun _ => rfl)
instance : Canonical BackendInputs :=
  ofEquiv (β := LLVMInputs ⊕ LCBInputs) (fun | .inl i => .llvm i | .inr i => .lcb i)
    (fun | .llvm i => .inl i | .lcb i => .inr i) (fun i => by cases i <;> rfl)
instance : Canonical Driver.TargetStage :=
  ofEnum (·.ctorIdx) [.lowering, .birSlots, .emission] (fun s => by cases s <;> rfl)
/-- A refusal stage: the source stage; a target-phase stage with its profile; or the stack policy with its
profile and the refused image's digest, if there is one. -/
instance : Canonical RefusalStage :=
  ofEquiv (β := Unit ⊕ (Interfaces.Profile × Driver.TargetStage) ⊕
      (Interfaces.Profile × Option (Digest .executable)))
    (fun | .inl () => .shared | .inr (.inl (p, s)) => .target p s | .inr (.inr (p, i)) => .stack p i)
    (fun | .shared => .inl () | .target p s => .inr (.inl (p, s)) | .stack p i => .inr (.inr (p, i)))
    (fun s => by cases s <;> rfl)
instance : Canonical ImageClaim :=
  ofEnum (·.ctorIdx) [.conditionalStack, .provedStack] (fun c => by cases c <;> rfl)
instance : Canonical ImageBinding :=
  ofEquiv (β := Unit ⊕ (ImageClaim × Digest .evidence))
    (fun | .inl () => .driverAttested | .inr (c, e) => .imageValidated c e)
    (fun | .driverAttested => .inl () | .imageValidated c e => .inr (c, e)) (fun b => by cases b <;> rfl)
instance : Canonical FactStatus :=
  ofEnum (·.ctorIdx) [.established, .conditional, .refuted, .notEstablished, .notApplicable]
    (fun s => by cases s <;> rfl)
instance : Canonical FactJudgment :=
  ofEnum (·.ctorIdx) [.sourceCorrespondence, .birCorrespondence, .llvmModuleCorrespondence,
    .lcbAdapterCorrespondence, .lcbProfileValidation, .buildHandoffs, .imageCorrespondence,
    .ssaPassCorrespondence]
    (fun j => by cases j <;> rfl)
instance : Canonical Fact :=
  ofEquiv (β := FactJudgment × FactStatus × List Nat) (fun (j, s, d) => ⟨j, s, d⟩)
    (fun f => (f.judgment, f.productionStatus, f.dependencies)) (fun _ => rfl)
instance : Canonical ReplayCommand :=
  ofEquiv (β := PinnedInvocation × String) (fun (i, w) => ⟨i, w⟩) (fun c => (c.invocation, c.workingDirectory))
    (fun _ => rfl)

/-! ## The four records -/

/-- A pre-link certificate: its claim first, then identity, profile, lowering path, BIR digest,
backend inputs, ordered link inputs, tools and evidence graph. -/
instance : Canonical PreLinkCertificate :=
  ofEquiv (β := Driver.ClaimId × BuildIdentity × ImageTheorem.Profile × LoweringPath × Digest .bir ×
      BackendInputs × List (Digest .linkInput) × List PinnedInvocation × List EvidenceNode)
    (fun (claim, i, p, l, b, inputs, link, tools, graph) =>
      ⟨i, p, l, b, inputs, link, tools, graph, claim⟩)
    (fun c => (c.claim, c.identity, c.profile, c.loweringPath, c.bir, c.inputs, c.orderedLinkInputs, c.tools,
      c.evidenceGraph))
    (fun _ => rfl)

/-- A refusal certificate: schema version, identity, stage, typed refusal, evidence graph. -/
instance : Canonical RefusalCertificate :=
  ofEquiv (β := Nat × BuildIdentity × RefusalStage × Refusal × List EvidenceNode)
    (fun (v, i, s, r, g) => ⟨v, i, s, r, g⟩)
    (fun c => (c.schemaVersion, c.identity, c.stage, c.refusal, c.evidenceGraph)) (fun _ => rfl)

/-- An executable note: schema version, then the certificate, source, compiler, specification and
BIR digests, the backend, the target and the lowering path. -/
instance : Canonical ExecutableNote :=
  ofEquiv (β := Nat × Digest .preLinkCertificate × Digest .source × Digest .compiler × Digest .spec ×
      Digest .bir × Interfaces.BackendKind × Backend.LCB.Target × LoweringPath)
    (fun (v, c, s, k, p, b, be, t, l) => ⟨v, c, s, k, p, b, be, t, l⟩)
    (fun n => (n.schemaVersion, n.certificate, n.source, n.compiler, n.spec, n.bir, n.backend, n.target,
      n.loweringPath))
    (fun _ => rfl)

/-- A receipt, its fields in declaration order. -/
instance : Canonical Receipt :=
  ofEquiv (β := Digest .executable × Option (Digest .executableNote) × PreLinkCertificate ×
      Digest .preLinkCertificate × ImageBinding × List EvidenceNode × List Fact × List ExternalPremise ×
      List String × List ReplayCommand)
    (fun (e, n, c, d, b, g, f, o, t, r) => ⟨e, n, c, d, b, g, f, o, t, r⟩)
    (fun r => (r.executable, r.note, r.certificate, r.certificateDigest, r.binding, r.evidenceGraph, r.facts,
      r.openPremises, r.executionTrust, r.replay))
    (fun _ => rfl)

/-- The pre-link certificate's codec. -/
abbrev preLinkCertificate : Codec PreLinkCertificate := codec _
/-- The refusal certificate's codec. -/
abbrev refusalCertificate : Codec RefusalCertificate := codec _
/-- The executable note's codec. -/
abbrev note : Codec ExecutableNote := codec _
/-- The receipt's codec. -/
abbrev receipt : Codec Receipt := codec _

/-- A record file: the magic, then the record. -/
def file {α : Type} (c : Codec α) : Codec α where
  encode a := Codecs.magic ++ c.encode a
  decode bytes := match Codec.stripPrefix Codecs.magic bytes with
    | some r => c.decode r
    | none => none
  exact bytes a rest := by
    constructor
    · intro h
      split at h
      · rename_i r stripped
        rw [Codec.stripPrefix_eq_some_iff.1 stripped, (c.exact _ _ _).1 h, List.append_assoc]
      · cases h
    · rintro rfl
      rw [List.append_assoc, Codec.stripPrefix_eq_some_iff.2 rfl]
      exact c.decode_encode a rest
  nonempty a h := c.nonempty a (List.append_eq_nil_iff.mp h).2

/-- The bound replay reads a record file within: the record after the magic is one tree within
`Codecs.recordLimits`. -/
def within (bytes : List UInt8) : Bool :=
  Tree.within Codecs.recordLimits (bytes.drop Codecs.magic.length)

/-- A receipt file. -/
abbrev receiptFile : Codec Receipt := file receipt
/-- A refusal certificate file. -/
abbrev refusalFile : Codec RefusalCertificate := file refusalCertificate
/-- A pre-link certificate file (`concrete build` publishes the receipt's certificate in one). -/
abbrev certificateFile : Codec PreLinkCertificate := file preLinkCertificate

/-- A record file is within the record limits exactly when the record's encoding is. -/
theorem within_file {α : Type} (c : Codec α) (a : α) :
    within ((file c).encode a) = Tree.within Codecs.recordLimits (c.encode a) := by
  simp [within, file]

/-! ## Nesting

The schema bounds how deep a record nests (read off the instances by applying the
`Wire.Canonical.depth_le_*` lemmas): no receipt nests more than 22 nodes and no refusal certificate more than 38, both below
the record limits' 64. So the depth bound refuses no record file the guard-free checks accept (those
accept only a record's canonical encoding): it bounds the decoder's work on hostile input only. -/

/-- **No receipt nests more than 22 nodes.** -/
theorem receipt_depth : ∀ r : Receipt, (toTree r).depth ≤ 22 := by
  repeat' first
    | exact depth_le_nat | exact depth_le_bytes | exact depth_le_ofEnum
    | apply depth_le_list | apply depth_le_option | apply depth_le_prod | apply depth_le_sum
    | apply depth_le_sigma | exact depth_le_unit | apply depth_le_written | intro _

/-- **No refusal certificate nests more than 38 nodes.** -/
theorem refusalCertificate_depth : ∀ c : RefusalCertificate, (toTree c).depth ≤ 38 := by
  repeat' first
    | exact depth_le_nat | exact depth_le_bytes | exact depth_le_ofEnum
    | apply depth_le_list | apply depth_le_option | apply depth_le_prod | apply depth_le_sum
    | apply depth_le_sigma | exact depth_le_unit | apply depth_le_written | intro _

/-- **The depth bound refuses no receipt**: the record limits decide every receipt's file as the
same limits with any depth bound of at least 22 decide its encoding. -/
theorem within_receipt (r : Receipt) {depth : Nat} (deep : 22 ≤ depth) :
    within (receiptFile.encode r) = Tree.within { Codecs.recordLimits with depth } (Canonical.encode r) := by
  rw [within_file]
  change Tree.within _ (Canonical.encode r) = _
  rw [Canonical.encode_eq]
  have bounded := receipt_depth r
  have recorded : (toTree r).depth ≤ Codecs.recordLimits.depth := by
    show _ ≤ 64
    omega
  have given : (toTree r).depth ≤ ({ Codecs.recordLimits with depth } : Tree.Limits).depth := by
    show _ ≤ depth
    omega
  exact Tree.within_depth (L := Codecs.recordLimits) (L' := { Codecs.recordLimits with depth }) rfl rfl rfl
    recorded given

/-- **The depth bound refuses no refusal certificate**: as `within_receipt`, at depth 38. -/
theorem within_refusal (c : RefusalCertificate) {depth : Nat} (deep : 38 ≤ depth) :
    within (refusalFile.encode c) =
      Tree.within { Codecs.recordLimits with depth } (Canonical.encode c) := by
  rw [within_file]
  change Tree.within _ (Canonical.encode c) = _
  rw [Canonical.encode_eq]
  have bounded := refusalCertificate_depth c
  have recorded : (toTree c).depth ≤ Codecs.recordLimits.depth := by
    show _ ≤ 64
    omega
  have given : (toTree c).depth ≤ ({ Codecs.recordLimits with depth } : Tree.Limits).depth := by
    show _ ≤ depth
    omega
  exact Tree.within_depth (L := Codecs.recordLimits) (L' := { Codecs.recordLimits with depth }) rfl rfl rfl
    recorded given

end Concrete.Evidence.Records
