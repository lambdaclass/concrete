import Concrete.Evidence.Replay

/-!
# The receipt and refusal producers (R-0743 step 7d.4)

`Produce.lcbReceipt` and `Produce.llvmReceipt` record the evidence of a build of the registered
instance at the key and target the verifier's inputs name: they select the claim's instance with
the shared selection of build and replay (`Driver.selectClaim`), run it on the source as replay
does (`Driver.KernelEval.carriersSparse`, the registered run by
`Driver.KernelEval.carriersSparse_eq`), and record the digest of every payload the checked term
recomputes (by the same route, `Digest.shaList`), the claim's evidence digests among them
(`claimEvidence`). The native object digests and the link-input digests they copy from the
verifier's native inputs (`i.native`), and the replay environment from the inputs they are handed;
the checked term compares those copies, it does not recompute them. Each record carries the
evidence graph of a driver-attested image (`graph`). `Produce.refusal`
records the refusal of `concrete build` at the backend and target the verifier's inputs name and
the project's effective limits (`Driver.productionProfile`, run by
`Driver.KernelEval.phasesSparse`), at the stage that refuses, with the evidence graph of a
replayed refusal at that stage (`Replay.refusalGraph`). Each takes the inputs the verifier hands its checked term, record bytes
excepted, and the receipt producers also take what a build chooses and records: the claim, the
profile and the tool pins. So they record exactly what replay will compare.

**Completeness** (`lcbReceipt_check`, `llvmReceipt_check`, `refusal_check`): for every registry,
claim, profile, tool pins and inputs, a record a producer returns passes its checked term on its
own file encoding: what a build records is what replay accepts, for all inputs, with no producer
equation taken as a hypothesis.

The producers return `none` on a claim the registry does not select at the key, a profile whose
target is not the verifier's, a failed run (or, for a refusal, a run that does not refuse), a
published body other than the kernel's assembly on the verified path (`Replay.KernelBody`), a
claim outside the library's record format, a project whose manifest does not resolve (or, for a
receipt, does not resolve to the profile's SSA work limit and image stack budget), a receipt profile that is
not the production profile with its tool pins (`Certificate.ProductionProfile`: the fixed
`Driver.productionBIRSlots`, and tool invocations exactly those the pins name), a
payload outside SHA-256's domain, and
a record file outside the record limits (`Records.within`). Each is a check the checked term makes,
which is what completeness needs; no theorem states the converse (that the term accepts only
records a producer returns), and none is claimed.
`lcbRecord` is the LCB producer without its guards: it records whatever run and files it is
handed, which the controls use to build a receipt that differs from a produced one in one input.
`lcbPublish` is one run's publication: the body `concrete build` publishes for the run's output on
every lowering path (the in-process assembly `Backend.EmitLCB.assemble`, `none` where it refuses, as
the build does) and the receipt `lcbOn` records for the inputs with that body (`lcbPublish_check`);
the body-assembly digest it records is that assembly's (`lcbPublish_assembled`), never a body the
caller hands it. A caller needing the body takes it from here rather than running the compiler again.

**Evidence.** A receipt's certificate graph is the SSA-pass graph of the selected run's fields
(`ssaGraph` of `Certificate.ssaFieldsOf`): where the run has fields (a Slice 1 run whose SSA endpoints
are the registered passes' and have digests), one `.ssaPasses` node, depending on no node, carrying the
payload of those fields; otherwise empty (Slice 0 records no per-build witness). The receipt's own graph
is the driver-attested image's (`graph`): one open-premise node per premise of the lowering path and the
final image depending on all of them, numbered after the certificate's nodes. A refusal certificate's
graph is one refusal node whose evidence digest is that of the replayed stage and refusal
(`Replay.refusalEvidence`), marked `kernelChecked` where the kernel evaluates the replay and
`compilerChecked` where only compiled code does (`RefusalStage.evidence`: the stack policy's refusal of a linked
image or after the Linux LCB assembly). Other per-edge evidence (R-0582) comes with a new format and the checks that
read it.
-/

namespace Concrete.Evidence.Produce

open Concrete.Certificate Concrete.ImageTheorem
open Concrete.Evidence.Wire (Canonical)
open Replay

/-- A receipt graph after `base` certificate nodes: the open-premise node of each of `premises`,
numbered from `base`, then the final image with evidence `final`, depending on every one of them.
Node ids are positions in the certificate's graph followed by the receipt's. -/
def graphOf (base : Nat) (premises : List ExternalPremise) (final : EdgeEvidence) : List EvidenceNode :=
  (premises.zipIdx base).map (fun (p, k) => ⟨k, .external p, .openPremise p.name, []⟩) ++
    [⟨base + premises.length, .finalImage, final, List.range' base premises.length⟩]

/-- The receipt graph of a driver-attested image on `path` after `base` certificate nodes: `graphOf`
the path's premises. -/
def graph (base : Nat) (path : LoweringPath) : List EvidenceNode := graphOf base path.premises .driverAttested

/-- **The certificate graph of a run with SSA-pass fields `fields`**: at a Slice 1 run, the one
SSA-pass node (id 0, no dependencies) whose payload is the run's fields decoded; elsewhere empty. -/
def ssaGraph : SSAFields → List EvidenceNode
  | some f => [⟨0, .ssaPasses, .ssaPass (Driver.Slice1.SSAPassPayload.ofFields f), []⟩]
  | none => []

/-- The certificate graph a run with fields `fields` records is admitted against those fields. -/
theorem ssaGraph_admitted (fields : SSAFields) : SSAPassAdmitted fields (ssaGraph fields) := by
  cases fields with
  | none => intro _ member; cases member
  | some f =>
    intro node member _
    rw [ssaGraph, List.mem_singleton] at member
    subst member
    exact ⟨rfl, rfl, rfl⟩

/-- A receipt graph whose final evidence is not an SSA-pass payload (a driver-attested image, or
one compiler-checked by an image evidence digest) has no SSA-pass node, so it is admitted against
every run's fields. -/
theorem graphOf_admitted (fields : SSAFields) (base : Nat) (premises : List ExternalPremise)
    {final : EdgeEvidence} (notSSA : final.isSSAPass = false) :
    SSAPassAdmitted fields (graphOf base premises final) := by
  intro node member ssa
  unfold graphOf at member
  rcases List.mem_append.mp member with inPremises | last
  · obtain ⟨⟨p, k⟩, -, rfl⟩ := List.mem_map.mp inPremises
    rcases ssa with h | h <;> cases h
  · rw [List.mem_singleton] at last
    subst last
    rcases ssa with h | h
    · cases h
    · exact absurd (notSSA.symm.trans h) Bool.false_ne_true

/-- The graph of a driver-attested image passes the graph checks on every lowering path, after the
certificate graph of a run with any fields. -/
theorem graph_checks (fields : SSAFields) (path : LoweringPath) :
    GraphChecks (ssaGraph fields) (graph (ssaGraph fields).length path)
      (factsFromEvidence (ssaGraph fields ++ graph (ssaGraph fields).length path)) path.premises
      .driverAttested path := by
  cases fields <;> cases path <;> exact of_decide_eq_true (by rfl)

/-- The identity a build records: the source digest and path, the environment's compiler and
specification digests, the language-rules version and manifest identity. -/
def identity (env : Environment) (input : Stages.Input) (rules : ConcreteSpec.Project.LanguageRulesVersion)
    (manifest : Driver.Project.ManifestIdentity) : Option BuildIdentity := do
  let source ← Digest.shaList .source input.source.data.toList
  pure ⟨source, env.compiler, env.spec, input.path, rules, manifest⟩

theorem identity_checks {env : Environment} {input : Stages.Input}
    {rules : ConcreteSpec.Project.LanguageRulesVersion} {manifest : Driver.Project.ManifestIdentity}
    {id : BuildIdentity} (recorded : identity env input rules manifest = some id) :
    IdentityChecks env input id ∧ id.languageRules = rules ∧ id.manifest = manifest := by
  simp only [identity, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at recorded
  obtain ⟨source, hsource, rfl⟩ := recorded
  exact ⟨⟨hsource, rfl, rfl, rfl⟩, rfl, rfl⟩

/-- The receipt of certificate `c` with certificate digest `cd`: the verifier's executable digest,
no note, a driver-attested image with its graph (numbered after the certificate's nodes), the facts
of the certificate's graph followed by the receipt's (`factsFromEvidence`, the stated fact order),
open premises, and the replay environment. -/
def receiptOf (env : Environment) (executable : Digest .executable) (c : PreLinkCertificate)
    (cd : Digest .preLinkCertificate) : Receipt :=
  ⟨executable, none, c, cd, .driverAttested, graph c.evidenceGraph.length c.loweringPath,
    factsFromEvidence (c.evidenceGraph ++ graph c.evidenceGraph.length c.loweringPath),
    c.loweringPath.premises, env.executionTrust, env.commands⟩

/-- The receipt of certificate `c`, with the digest of its canonical encoding. -/
def receipt (env : Environment) (executable : Digest .executable) (c : PreLinkCertificate) :
    Option Receipt :=
  (Digest.shaList .preLinkCertificate (Canonical.encode c)).map (receiptOf env executable c)

/-- What `receipt` records: the receipt of `c` with the digest of `c`'s canonical encoding. -/
theorem receipt_spec {env : Environment} {executable : Digest .executable} {c : PreLinkCertificate}
    {r : Receipt} (recorded : receipt env executable c = some r) :
    ∃ cd, Digest.shaList .preLinkCertificate (Canonical.encode c) = some cd ∧ r = receiptOf env executable c cd := by
  simp only [receipt, Option.map_eq_some_iff] at recorded
  obtain ⟨cd, hcd, rfl⟩ := recorded
  exact ⟨cd, hcd, rfl⟩

/-- The receipt the producer records of a receipt's certificate with another evidence graph
regraphs that receipt (`Regraphs`). -/
theorem receipt_regraphs {env : Environment} {executable : Digest .executable} {r : Receipt}
    {graph : List EvidenceNode} {r' : Receipt}
    (recorded : receipt env executable { r.certificate with evidenceGraph := graph } = some r') : Regraphs r r' := by
  obtain ⟨cd, hashed, rfl⟩ := receipt_spec recorded
  exact ⟨rfl, hashed⟩

/-- The envelope of the receipt of certificate `c` with its digest holds exactly when `c`'s claim is in
the library's record format: the receipt records the verifier's executable, replay commands and
execution-trust list and the certificate's digest. -/
theorem receiptOf_envelope {env : Environment} {executable : Digest .executable} {c : PreLinkCertificate}
    {cd : Digest .preLinkCertificate} (digest : Digest.shaList .preLinkCertificate (Canonical.encode c) = some cd) :
    EnvelopeChecks env executable (receiptOf env executable c cd) ↔ c.claim.format = Evidence.Records.format :=
  ⟨fun envelope => envelope.1, fun format => ⟨format, rfl, digest, rfl, rfl⟩⟩

/-- The receipt of a certificate whose evidence graph is a run's SSA-pass graph is attested by the
driver, its graph is the attested image's, and both graphs are admitted against the run's fields. -/
theorem receiptOf_attested {env : Environment} {executable : Digest .executable} {c : PreLinkCertificate}
    {cd : Digest .preLinkCertificate} {fields : SSAFields} (recorded : c.evidenceGraph = ssaGraph fields) :
    Attested (receiptOf env executable c cd) ∧ ReceiptGraphChecks (receiptOf env executable c cd) ∧
      Admits fields (receiptOf env executable c cd) := by
  refine ⟨⟨rfl, fun node member => ?_⟩, ?_, ?_⟩
  · change node ∈ c.evidenceGraph at member
    rw [recorded] at member
    cases fields with
    | none => cases member
    | some f => rw [ssaGraph, List.mem_singleton] at member; subst member; rfl
  · have := graph_checks fields c.loweringPath
    rw [← recorded] at this
    exact this
  · refine ⟨?_, graphOf_admitted fields _ _ rfl⟩
    change SSAPassAdmitted fields c.evidenceGraph
    rw [recorded]
    exact ssaGraph_admitted fields

/-! ## LCB -/

/-- The pre-link certificate of an LCB run with BIR carrier `bir` and output `output`. -/
def lcbCertificate (i : BuildInputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LCBInput p)
    (fields : SSAFields) : Option PreLinkCertificate := do
  let (manifest, rules, _) ← manifestSelection i.manifest
  let id ← identity i.env i.input rules manifest
  let revision ← pinnedLCBRevision
  let birDigest ← Digest.shaList .bir (Canonical.encode bir)
  let function ← Digest.shaList .lcbFunction (Canonical.encode output.body)
  let job ← Digest.shaList .lcbJob (Canonical.encode (Backend.LCBJob.lcbFunctionJob output.body))
  let siteTable ← Digest.shaList .siteTable (Canonical.encode output.sites)
  let runtimeInput ← Digest.shaList .runtimeInput output.runtimeInput.data.toList
  let evidence ← claimEvidence claim
  let bodyAssembly ← Digest.shaList .assembly i.bodyAssemblyFile.data.toList
  let runtimeAssembly ← Digest.shaList .assembly i.runtimeAssemblyFile.data.toList
  pure ⟨id, profile, lcbPath profile.target, birDigest,
    .lcb ⟨revision, LeanCompilerBackend.Verified.compilerBuildIdentity, function, job, siteTable,
      runtimeInput, evidence, evidence, bodyAssembly, runtimeAssembly, i.native.bodyObject,
      i.native.runtimeObject⟩,
    i.native.linkInputs, tools, ssaGraph fields, claim⟩

/-- **What an LCB certificate records**: the identity the term checks (`IdentityChecks`), whose
manifest identity and language-rules version are the project's selection, the profile, the LCB path
of its target, the BIR digest, the LCB inputs (`LCBInputsAt`: the digests the term recomputes,
the claim's evidence digests among them, and the native body and runtime object digests copied
from `i.native`), the link inputs copied from `i.native`, the tool pins, the SSA-pass graph of the
run's fields (`ssaGraph`) and the claim. -/
theorem lcbCertificate_spec {i : BuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} {c : PreLinkCertificate}
    (certified : lcbCertificate i claim profile tools bir output fields = some c) :
    ∃ limits id birDigest inputs,
      manifestSelection i.manifest = some (id.manifest, id.languageRules, limits) ∧
      IdentityChecks i.env i.input id ∧
      Digest.shaList .bir (Canonical.encode bir) = some birDigest ∧
      LCBInputsAt i claim output (.lcb inputs) ∧
      c = ⟨id, profile, lcbPath profile.target, birDigest, .lcb inputs, i.native.linkInputs, tools,
        ssaGraph fields, claim⟩ := by
  simp only [lcbCertificate, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at certified
  obtain ⟨⟨manifest, rules, limits⟩, hmanifest, id, hid, revision, hrevision, birDigest, hbir, function,
    hfunction, job, hjob, sites, hsites, runtimeInput, hruntimeInput, evidence, hevidence, bodyDigest,
    hbodyDigest, runtimeDigest, hruntimeDigest, rfl⟩ := certified
  obtain ⟨identityChecks, hrules, hmanifestId⟩ := identity_checks hid
  subst hrules hmanifestId
  exact ⟨limits, id, birDigest, _, hmanifest, identityChecks, hbir,
    ⟨hrevision, rfl, hfunction, hjob, hsites, hruntimeInput, hevidence, hevidence, hbodyDigest,
      hruntimeDigest, rfl, rfl⟩, rfl⟩

/-- The receipt of an LCB run, recorded without the producer's guards. -/
def lcbRecord (i : BuildInputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LCBInput p)
    (fields : SSAFields) : Option Receipt := do
  let c ← lcbCertificate i claim profile tools bir output fields
  receipt i.env i.native.executable c

/-- The receipt of an LCB run with the producer's guards: `none` where a check of the checked term
other than selection and the run would fail. -/
def lcbOn (i : BuildInputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LCBInput p)
    (fields : SSAFields) : Option Receipt :=
  if profile.target = i.target ∧ kernelBody (lcbPath i.target) output i.bodyAssemblyFile ∧
      claim.format = Evidence.Records.format ∧
      (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes) ∧
      ProductionProfile lcbRoles profile tools then do
    let r ← lcbRecord i claim profile tools bir output fields
    if Records.within (Records.receiptFile.encode r) then some r else none
  else none

/-- **The LCB producer.** Select the claim's instance at the inputs' key and the LCB profile
`profile` selects, run it on the source (through the certified sparse parse, which is the
registered run, `Driver.KernelEval.carriersSparse_eq`, and which the kernel evaluates), and record
the receipt of its certificate, or `none` where a check of the checked term would fail. -/
def lcbReceipt (registry : ClaimRegistry) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (i : BuildInputs) : Option Receipt :=
  match Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) with
    | some (.ok c) => lcbOn i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
    | _ => none

/-- **The LCB build's publication.** What a build publishes and records from one run: the body `concrete
build` publishes on every lowering path, the in-process assembly of the run's output
(`Backend.EmitLCB.assemble`, which `Driver.selectBuild` runs and whose refusal refuses the build), and
the receipt the producer records for the inputs with that body (`lcbPublish_check`). The caller hands
the run's inputs (`RunInputs`), which carry no body: the body is the run's (`lcbPublish_assembled`). A
caller that needs the published body takes it from here rather than running the compiler again. -/
def lcbPublish (registry : ClaimRegistry) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (i : RunInputs) : Option (ByteArray × Receipt) :=
  match Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) with
    | some (.ok c) =>
      match Backend.EmitLCB.assemble c.output with
      | .ok assembly =>
        (lcbOn ⟨i, assembly.toUTF8⟩ claim profile tools c.bir c.output
          (ssaFieldsOf (sel.inst.passes sel.profile) c)).map (assembly.toUTF8, ·)
      | .error _ => none
    | _ => none

/-- The project a certificate records passes `ProjectMatches` when the manifest resolves to the
profile's SSA work limit and image stack budget. -/
private theorem project_of {manifest : Option ByteArray} {m : Driver.Project.ManifestIdentity}
    {rules : ConcreteSpec.Project.LanguageRulesVersion} {resolved : Nat × Nat} {work stack : Nat}
    (selected : manifestSelection manifest = some (m, rules, resolved))
    (limits : (manifestSelection manifest).map (·.2.2) = some (work, stack)) :
    ProjectMatches manifest m rules work stack := by
  simp only [selected, Option.map_some, Option.some.injEq] at limits
  subst limits
  exact selected

/-- What `lcbRecord` records: the receipt (`receiptOf`) of the producer's certificate with the
digest of that certificate's canonical encoding. -/
theorem lcbRecord_spec {i : BuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} {r : Receipt} (recorded : lcbRecord i claim profile tools bir output fields = some r) :
    ∃ c cd, lcbCertificate i claim profile tools bir output fields = some c ∧
      Digest.shaList .preLinkCertificate (Canonical.encode c) = some cd ∧ r = receiptOf i.env i.native.executable c cd := by
  simp only [lcbRecord, bind, Option.bind_eq_some_iff] at recorded
  obtain ⟨c, certified, receipted⟩ := recorded
  obtain ⟨cd, hcd, rfl⟩ := receipt_spec receipted
  exact ⟨c, cd, certified, hcd, rfl⟩

/-- A recorded receipt's certificate records the claim and the profile it was recorded with. -/
theorem lcbRecord_certificate {i : BuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} {r : Receipt} (recorded : lcbRecord i claim profile tools bir output fields = some r) :
    r.certificate.claim = claim ∧ r.certificate.profile = profile := by
  obtain ⟨c, cd, certified, -, rfl⟩ := lcbRecord_spec recorded
  obtain ⟨-, -, -, -, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
  exact ⟨rfl, rfl⟩

/-- **The checks of a recorded receipt.** At the run it was recorded from, for a profile of the
verifier's target and a project whose manifest resolves to the profile's SSA work limit and image stack
budget, the checks hold of the receipt `lcbRecord` records exactly when its envelope's do
(`EnvelopeChecks`) and its profile is the production profile with its tool pins (`ProductionProfile`):
the producer recomputes every digest the other checks recompute, the claim's evidence digests among
them, for the claim it is given, whatever that claim's format, and copies from `i.native` the native
object digests and link-input digests the other checks compare with `i.native`. Of the envelope, only
the format can fail (`receiptOf_envelope`). -/
theorem lcbRecord_checks {i : BuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} (target : profile.target = i.target)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    {r : Receipt} (recorded : lcbRecord i claim profile tools bir output fields = some r) :
    Checks i r bir output ↔ EnvelopeChecks i.env i.native.executable r ∧ ProductionProfile lcbRoles profile tools := by
  obtain ⟨cert₀, cd, certified, -, rfl⟩ := lcbRecord_spec recorded
  obtain ⟨_, id, birDigest, inputs, hmanifest, identityChecks, hbir, hinputs, rfl⟩ :=
    lcbCertificate_spec certified
  exact ⟨fun checks => ⟨checks.1, checks.2.2.2.2.2.1⟩, fun ⟨envelope, production⟩ =>
    ⟨envelope, (receiptOf_attested rfl).1, (receiptOf_attested rfl).2.1, identityChecks, project_of hmanifest limits,
      production, target, rfl, hbir, hinputs, rfl, rfl⟩⟩

/-- A recorded receipt's graphs are admitted against the fields it was recorded with. -/
theorem lcbRecord_admits {i : BuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} {r : Receipt} (recorded : lcbRecord i claim profile tools bir output fields = some r) :
    Admits fields r := by
  obtain ⟨cert₀, cd, certified, -, rfl⟩ := lcbRecord_spec recorded
  obtain ⟨-, -, -, -, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
  exact (receiptOf_attested rfl).2.2

/-- **What replay decides of a receipt regraphing a recorded receipt.** For a selected claim, a run, a
profile of the verifier's target, a claim in the library's record format and a project whose manifest
resolves to the profile's SSA work limit and image stack budget, the checked term on the file of a
receipt `r'` that regraphs the receipt `lcbRecord` records (`Regraphs`: its certificate with any
evidence graph, and the digest of that certificate) is exactly `kernelBody`, the receipt's own fields
(`ReceiptFieldChecks`) and the admission of its two graphs against the run's SSA-pass fields (`Admits`),
when the recorded profile is the production profile with its tool pins at the LCB plan's roles
(`ProductionProfile lcbRoles`): every other check of the certificate passes. -/
theorem lcbRecord_checkWith_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    (production : ProductionProfile lcbRoles profile tools)
    {r : Receipt}
    {fields : SSAFields} (recorded : lcbRecord i claim profile tools c.bir c.output fields = some r)
    {r' : Receipt} (regraphs : Regraphs r r') :
    checkWith Records.receiptFile.read registry ⟨i, Records.receiptFile.encode r'⟩ =
      (kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile &&
        decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) &&
        decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r')) := by
  have checks := fun envelope => (lcbRecord_checks target limits recorded).mpr ⟨envelope, production⟩
  obtain ⟨cert₀, cd, certified, hcd, rfl⟩ := lcbRecord_spec recorded
  obtain ⟨_, _, _, _, _, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
  have fields := Checks.iff_fields (checks ((receiptOf_envelope hcd).mpr format)) regraphs
  obtain ⟨cert, -⟩ := regraphs
  obtain ⟨_, _, ⟨_, _, _, _, _, _, _, _, _, _⟩, _, _, _, _, _, _, _⟩ := r'
  simp only [receiptOf, PreLinkCertificate.mk.injEq] at cert
  obtain ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, -, rfl, rfl⟩ := cert
  unfold checkWith
  dsimp only
  rw [Wire.Codec.read_encode]
  dsimp only
  rw [ite_eq_left_of_eq_true _ _ (eq_true target), selected]
  dsimp only
  rw [sparse]
  dsimp only
  exact congrArg (· && _) (congrArg (_ && ·) (decide_eq_decide.mpr fields))

/-- The receipt `receiptOf` records passes its own field checks against the environment and the
executable digest it was recorded with, when its certificate's graph is a run's SSA-pass graph. -/
theorem receiptOf_fields {env : Environment} {executable : Digest .executable} {c : PreLinkCertificate}
    {cd : Digest .preLinkCertificate} {fields : SSAFields} (recorded : c.evidenceGraph = ssaGraph fields)
    (backend : Interfaces.BackendKind) :
    ReceiptFieldChecks env executable (receiptOf env executable c cd) backend :=
  have attested := receiptOf_attested (env := env) (executable := executable) (cd := cd) recorded
  ⟨rfl, rfl, rfl, attested.1, attested.2.1, rfl⟩

/-- **What replay decides of a recorded receipt.** Under the hypotheses of
`lcbRecord_checkWith_fields`, the checked term on the file of the receipt `lcbRecord` records with
the selected run's SSA-pass fields is exactly `kernelBody`: every other check, admission included,
passes. So a recorded receipt whose published body is not
the kernel's assembly on the verified path is refused by that check alone. -/
theorem lcbRecord_checkWith {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    (production : ProductionProfile lcbRoles profile tools)
    {r : Receipt}
    (recorded : lcbRecord i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r) :
    checkWith Records.receiptFile.read registry ⟨i, Records.receiptFile.encode r⟩ =
      kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile := by
  have admits := lcbRecord_admits recorded
  obtain ⟨c', cd, certified, hcd, rfl⟩ := lcbRecord_spec recorded
  rw [lcbRecord_checkWith_fields selected sparse target format limits production recorded ⟨rfl, hcd⟩,
    decide_eq_true admits]
  obtain ⟨-, -, -, -, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
  rw [decide_eq_true (receiptOf_fields rfl .lcb), Bool.and_true, Bool.and_true]

/-- **What replay decides of a receipt regraphing a recorded receipt, within the record limits**:
the limits, `kernelBody`, the receipt's own fields and admission (`lcbRecord_checkWith_fields`,
`check_eq_within`). -/
theorem lcbRecord_check_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    (production : ProductionProfile lcbRoles profile tools)
    {r : Receipt}
    {fields : SSAFields} (recorded : lcbRecord i claim profile tools c.bir c.output fields = some r)
    {r' : Receipt} (regraphs : Regraphs r r') :
    check registry ⟨i, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile &&
          decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) &&
          decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r'))) := by
  rw [check_eq_within]
  exact congrArg (Records.within (Records.receiptFile.encode r') && ·)
    (lcbRecord_checkWith_fields selected sparse target format limits production recorded regraphs)

/-- **What replay decides of a recorded receipt within the record limits**: exactly `kernelBody`
(`lcbRecord_checkWith`, under the limits, `check_eq_within`). -/
theorem lcbRecord_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    (production : ProductionProfile lcbRoles profile tools)
    {r : Receipt}
    (recorded : lcbRecord i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r)
    (within : Records.within (Records.receiptFile.encode r) = true) :
    check registry ⟨i, Records.receiptFile.encode r⟩ =
      kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile := by
  rw [check_eq_within]
  change (Records.within (Records.receiptFile.encode r) && _) = _
  rw [within, lcbRecord_checkWith selected sparse target format limits production recorded, Bool.true_and]

/-- **What replay decides of a recorded receipt at any profile and tool pins.** For a selected claim, a
run, a profile of the verifier's target, a claim in the library's record format and a project whose
manifest resolves to the profile's SSA work limit and image stack budget, the checked term on the file
of the receipt `lcbRecord` records with the selected run's SSA-pass fields is exactly the record limits,
`kernelBody` and whether the recorded profile is the production profile with its tool pins
(`ProductionProfile`): every other check, admission included, passes. So a receipt recorded at a profile
that differs from the production profile in one field, or whose pins name other tool invocations than
its profile, is refused by that check alone. -/
theorem lcbRecord_check_profile {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    {r : Receipt}
    (recorded : lcbRecord i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r) :
    check registry ⟨i, Records.receiptFile.encode r⟩ =
      (Records.within (Records.receiptFile.encode r) &&
        (kernelBody (lcbPath i.target) c.output i.bodyAssemblyFile && decide (ProductionProfile lcbRoles profile tools))) := by
  have admits := lcbRecord_admits recorded
  have checks := lcbRecord_checks target limits recorded
  obtain ⟨cert₀, cd, certified, hcd, rfl⟩ := lcbRecord_spec recorded
  obtain ⟨_, _, _, _, _, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
  have envelope := (receiptOf_envelope (env := i.env) (executable := i.native.executable) hcd).mpr format
  rw [check_eq_within]
  refine congrArg (Records.within _ && ·) ?_
  unfold checkWith
  dsimp only
  rw [Wire.Codec.read_encode]
  dsimp only [receiptOf] at admits checks envelope ⊢
  rw [ite_eq_left_of_eq_true _ _ (eq_true target), selected]
  dsimp only
  rw [sparse]
  dsimp only
  rw [decide_eq_true admits, Bool.and_true]
  exact congrArg (_ && ·) (decide_eq_decide.mpr (checks.trans (and_iff_right envelope)))

/-- What the producer's guards establish of a guarded receipt: the profile is of the verifier's
target, `kernelBody` passes, the claim is in the library's record format, the project resolves to
the profile's SSA work limit and image stack budget, the profile is the production profile with its tool pins
(`ProductionProfile`), the receipt is the one `lcbRecord` records, and its file is within
the record limits. -/
theorem lcbOn_spec {claim : Driver.ClaimId} {profile : ImageTheorem.Profile} {tools : List PinnedInvocation}
    {i : BuildInputs} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LCBInput p}
    {fields : SSAFields} {r : Receipt} (produced : lcbOn i claim profile tools bir output fields = some r) :
    profile.target = i.target ∧ kernelBody (lcbPath i.target) output i.bodyAssemblyFile = true ∧
      claim.format = Evidence.Records.format ∧
      (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes) ∧
      ProductionProfile lcbRoles profile tools ∧
      lcbRecord i claim profile tools bir output fields = some r ∧
      Records.within (Records.receiptFile.encode r) = true := by
  unfold lcbOn at produced
  split at produced
  case isFalse => cases produced
  rename_i guards
  obtain ⟨target, body, format, limits, production⟩ := guards
  simp only [bind, Option.bind_eq_some_iff] at produced
  obtain ⟨r', recorded, rest⟩ := produced
  split at rest
  case isFalse => cases rest
  rename_i within
  cases rest
  exact ⟨target, body, format, limits, production, recorded, within⟩

/-- What the checked term decides of a guarded receipt of the selected run: it passes. -/
theorem lcbOn_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    {r : Receipt}
    (produced : lcbOn i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r) :
    check registry ⟨i, Records.receiptFile.encode r⟩ = true := by
  obtain ⟨target, body, format, limits, production, recorded, within⟩ := lcbOn_spec produced
  rw [lcbRecord_check selected sparse target format limits production recorded within, body]

/-- **What replay decides of a receipt regraphing a guarded record, whatever fields it records.**
A receipt `lcbOn` records at a selected claim and a run with SSA-pass fields `fields`, any fields,
records the SSA-pass graph of `fields` (`ssaGraph`) and the digest of its certificate. The checked
term on the file of a receipt `r'` that regraphs it (`Regraphs`) is exactly the record limits, the
receipt's own fields (`ReceiptFieldChecks`) and the admission of its graphs against the run's
fields (`Admits` at `ssaFieldsOf` of the selected run): every other check of the certificate, the
selection, the run and the body pass. -/
theorem lcbOn_check_recorded {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    {fields : SSAFields} {r : Receipt} (produced : lcbOn i claim profile tools c.bir c.output fields = some r) :
    r.certificate.evidenceGraph = ssaGraph fields ∧
    Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest ∧
    ∀ {r' : Receipt}, Regraphs r r' →
    check registry ⟨i, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) &&
          decide (Admits (ssaFieldsOf (sel.inst.passes sel.profile) c) r'))) := by
  obtain ⟨target, kbody, format, limits, production, recorded, -⟩ := lcbOn_spec produced
  have graph : r.certificate.evidenceGraph = ssaGraph fields ∧
      Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest := by
    obtain ⟨cert₀, cd, certified, hcd, rfl⟩ := lcbRecord_spec recorded
    obtain ⟨_, _, _, _, _, -, -, -, -, rfl⟩ := lcbCertificate_spec certified
    exact ⟨rfl, hcd⟩
  refine ⟨graph.1, graph.2, fun regraphs => ?_⟩
  rw [lcbRecord_check_fields selected sparse target format limits production recorded regraphs, kbody,
    Bool.true_and]

/-- **What replay decides of a receipt regraphing a guarded record.** A receipt `lcbOn` records at a
selected claim and a run, with the run's own fields (`ssaFieldsOf`; no fields outside Slice 1,
`ssaFieldsOf_other`), records the SSA-pass graph of those fields (`ssaGraph`) and the digest of its
certificate. The checked term on the file of a receipt `r'` that regraphs it (`Regraphs`) is exactly
the record limits, the receipt's own fields (`ReceiptFieldChecks`) and the admission of its graphs
against those fields (`Admits`, `lcbOn_check_recorded`). -/
theorem lcbOn_check_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    {r : Receipt}
    (produced : lcbOn i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r) :
    ∃ fields, (i.slice ≠ ConcreteSpec.StageInterface.sliceOne → fields = none) ∧
    r.certificate.evidenceGraph = ssaGraph fields ∧
    Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest ∧
    ∀ {r' : Receipt}, Regraphs r r' →
    check registry ⟨i, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) && decide (Admits fields r'))) :=
  ⟨ssaFieldsOf (sel.inst.passes sel.profile) c, ssaFieldsOf_other c, lcbOn_check_recorded selected sparse produced⟩

/-- **What replay decides of a receipt regraphing a produced receipt** (`lcbOn_check_fields` at the
producer's selection and run). -/
theorem lcbReceipt_check_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs} {r : Receipt}
    (produced : lcbReceipt registry claim profile tools i = some r) :
    ∃ fields, (i.slice ≠ ConcreteSpec.StageInterface.sliceOne → fields = none) ∧
    r.certificate.evidenceGraph = ssaGraph fields ∧
    Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest ∧
    ∀ {r' : Receipt}, Regraphs r r' →
    check registry ⟨i, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) && decide (Admits fields r'))) := by
  unfold lcbReceipt at produced
  split at produced
  · cases produced
  rename_i sel selected
  split at produced
  case h_2 => cases produced
  rename_i c sparse
  exact lcbOn_check_fields selected sparse produced

/-- **Completeness of LCB replay for produced receipts.** Every receipt the producer returns passes
the checked term on its own file encoding, with the inputs it was produced from. -/
theorem lcbReceipt_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs} {r : Receipt}
    (produced : lcbReceipt registry claim profile tools i = some r) :
    check registry ⟨i, Records.receiptFile.encode r⟩ = true := by
  unfold lcbReceipt at produced
  split at produced
  · cases produced
  rename_i sel selected
  split at produced
  case h_2 => cases produced
  rename_i c sparse
  exact lcbOn_check selected sparse produced

/-- **What a publication is**: the selection of the claim at the inputs' key and profile, the run
through the certified sparse parse, the in-process assembly of its output, the assembly's bytes as
the published body, and the guarded receipt `lcbOn` records for the inputs with that body. -/
theorem lcbPublish_spec {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : RunInputs} {body : ByteArray}
    {r : Receipt} (published : lcbPublish registry claim profile tools i = some (body, r)) :
    ∃ sel, Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel ∧
    ∃ c, Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) = some (.ok c) ∧
    ∃ assembly, Backend.EmitLCB.assemble c.output = .ok assembly ∧ body = assembly.toUTF8 ∧
      lcbOn ⟨i, body⟩ claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r := by
  unfold lcbPublish at published
  split at published
  · cases published
  rename_i sel selected
  split at published
  case h_2 => cases published
  rename_i c sparse
  split at published
  case h_2 => cases published
  rename_i assembly assembled
  simp only [Option.map_eq_some_iff, Prod.mk.injEq] at published
  obtain ⟨r', produced, rfl, rfl⟩ := published
  exact ⟨sel, selected, c, sparse, assembly, assembled, rfl, produced⟩

/-- **Completeness of LCB replay for a publication.** The receipt of a build's publication passes the
checked term on its own file encoding, with the inputs it was produced from and the body published. -/
theorem lcbPublish_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : RunInputs} {body : ByteArray}
    {r : Receipt} (published : lcbPublish registry claim profile tools i = some (body, r)) :
    check registry ⟨⟨i, body⟩, Records.receiptFile.encode r⟩ = true := by
  obtain ⟨sel, selected, c, sparse, -, -, -, produced⟩ := lcbPublish_spec published
  exact lcbOn_check (i := ⟨i, body⟩) selected sparse produced

/-- **What replay decides of a receipt regraphing a publication's** (`lcbOn_check_fields` at the
publication's selection and run, with the body published). -/
theorem lcbPublish_check_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : RunInputs} {body : ByteArray}
    {r : Receipt} (published : lcbPublish registry claim profile tools i = some (body, r)) :
    ∃ fields, (i.slice ≠ ConcreteSpec.StageInterface.sliceOne → fields = none) ∧
    r.certificate.evidenceGraph = ssaGraph fields ∧
    Digest.shaList .preLinkCertificate (Canonical.encode r.certificate) = some r.certificateDigest ∧
    ∀ {r' : Receipt}, Regraphs r r' →
    check registry ⟨⟨i, body⟩, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (decide (ReceiptFieldChecks i.env i.native.executable r' .lcb) && decide (Admits fields r'))) := by
  obtain ⟨sel, selected, c, sparse, -, -, -, produced⟩ := lcbPublish_spec published
  exact lcbOn_check_fields (i := ⟨i, body⟩) selected sparse produced

/-- A publication's receipt records the claim and the profile it was published with. -/
theorem lcbPublish_certificate {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : RunInputs} {body : ByteArray}
    {r : Receipt} (published : lcbPublish registry claim profile tools i = some (body, r)) :
    r.certificate.claim = claim ∧ r.certificate.profile = profile := by
  obtain ⟨_, _, _, _, _, _, _, produced⟩ := lcbPublish_spec published
  exact lcbRecord_certificate (lcbOn_spec produced).2.2.2.2.2.1

/-- **The published digest is the run's assembly's.** A publication's body is the in-process
assembly of the selected run's output, on every lowering path, and the body-assembly digest its
receipt records is the digest of exactly those bytes. -/
theorem lcbPublish_assembled {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : RunInputs} {body : ByteArray}
    {r : Receipt} (published : lcbPublish registry claim profile tools i = some (body, r)) :
    ∃ sel, Driver.selectClaim registry i.key ⟨Premises.RegistryLCBProfile profile, rfl⟩ claim = .ok sel ∧
    ∃ c, Driver.carriers (sel.inst.passes sel.profile) i.route (i.input.stageSourceFor i.slice) = .ok c ∧
    ∃ assembly, Backend.EmitLCB.assemble c.output = .ok assembly ∧ body = assembly.toUTF8 ∧
    ∃ l, r.certificate.inputs = .lcb l ∧ Digest.sha .assembly body = some l.bodyAssembly := by
  obtain ⟨sel, selected, c, sparse, assembly, assembled, rfl, produced⟩ := lcbPublish_spec published
  refine ⟨sel, selected, c, Driver.KernelEval.carriers_of_sparse sparse, assembly, assembled, rfl, ?_⟩
  unfold lcbOn at produced
  split at produced
  case isFalse => cases produced
  simp only [bind, Option.bind_eq_some_iff] at produced
  obtain ⟨r', recorded, rest⟩ := produced
  split at rest
  case isFalse => cases rest
  cases rest
  simp only [lcbRecord, bind, Option.bind_eq_some_iff] at recorded
  obtain ⟨cert, certified, receipted⟩ := recorded
  obtain ⟨cd, -, rfl⟩ := receipt_spec receipted
  obtain ⟨-, -, -, inputs, -, -, -, hinputs, rfl⟩ := lcbCertificate_spec certified
  exact ⟨inputs, rfl, Digest.shaList_bytes .assembly _ ▸ hinputs.2.2.2.2.2.2.2.2.1⟩

/-- A receipt file the producer wrote decodes, within the record limits, to the receipt. -/
theorem decode_receipt {r r' : Receipt}
    (decoded : Records.receiptFile.readBounded Records.within (Records.receiptFile.encode r) = some r') :
    r' = r :=
  Records.receiptFile.encode_injective ((Wire.Codec.readBounded_eq_some_iff Records.receiptFile).1 decoded).1.symm

/-- **The producer's receipts pass the registered checks** (the non-vacuity of `RegistryReceiptChecks`,
for every input): a receipt the producer returns is driver-attested, at the production profile with its
tool pins (`ProductionProfile`) and of the inputs' target, its recorded claim selects an instance at the
inputs' key, and at every replay context the environment identifies, every native build the verifier
read, and every native tools and note format under which the certificate passes the tool handoff and the
note is placed, it passes `RegistryReceiptChecks` at the run of that instance. -/
theorem lcbReceipt_registry {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : BuildInputs} {r : Receipt}
    (produced : lcbReceipt registry claim profile tools i = some r) :
    ∃ sel, Driver.selectClaim registry i.key
        ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim = .ok sel ∧
    Attested r ∧ ProductionProfile lcbRoles r.certificate.profile r.certificate.tools ∧
    r.certificate.profile.target = i.target ∧
    ∃ bir output, KernelBody (lcbPath i.target) output i.bodyAssemblyFile ∧
      ∀ (ctx : ReplayContext), IdentityOf ctx i.env →
      ∀ (build : Premises.RegistryLCBBuild) (exe : ByteArray), ReadsBuild i build exe →
      ∀ (tools : NativeTools) (format : NoteFormat),
        PreLinkToolsMatch ctx tools r.certificate output build →
        NotePlaced format r.certificate r.certificateDigest .lcb build.image exe r.note →
        RegistryReceiptChecks ctx tools format i.input i.manifest r sel bir output build exe := by
  obtain ⟨r', decoded, rest⟩ := sound (lcbReceipt_check produced)
  cases decode_receipt decoded
  exact rest

/-! ## LLVM -/

/-- The pre-link certificate of an LLVM run with BIR carrier `bir` and output `output`: the digests
of the two modules as written (`LLVMInput.bytesAt`). -/
def llvmCertificate (i : LLVMBuildInputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LLVMInput p)
    (fields : SSAFields) : Option PreLinkCertificate := do
  let (manifest, rules, _) ← manifestSelection i.manifest
  let id ← identity i.env i.input rules manifest
  let birDigest ← Digest.shaList .bir (Canonical.encode bir)
  let component ← Digest.shaList .llvmModule (output.bytesAt .component).data.toList
  let launcher ← Digest.shaList .llvmModule (output.bytesAt .launcher).data.toList
  let evidence ← claimEvidence claim
  pure ⟨id, profile, .llvm, birDigest,
    .llvm ⟨component, launcher, evidence, i.native.componentObject, i.native.launcherObject⟩,
    i.native.linkInputs, tools, ssaGraph fields, claim⟩

/-- **What an LLVM certificate records**: as `lcbCertificate_spec`, on the LLVM path, with the LLVM
inputs (`LLVMInputsAt`: the module and claim-evidence digests the term recomputes and the native
component and launcher object digests copied from `i.native`). -/
theorem llvmCertificate_spec {i : LLVMBuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LLVMInput p}
    {fields : SSAFields} {c : PreLinkCertificate}
    (certified : llvmCertificate i claim profile tools bir output fields = some c) :
    ∃ limits id birDigest inputs,
      manifestSelection i.manifest = some (id.manifest, id.languageRules, limits) ∧
      IdentityChecks i.env i.input id ∧
      Digest.shaList .bir (Canonical.encode bir) = some birDigest ∧
      LLVMInputsAt i claim output (.llvm inputs) ∧
      c = ⟨id, profile, .llvm, birDigest, .llvm inputs, i.native.linkInputs, tools, ssaGraph fields, claim⟩ := by
  simp only [llvmCertificate, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at certified
  obtain ⟨⟨manifest, rules, limits⟩, hmanifest, id, hid, birDigest, hbir, component, hcomponent, launcher,
    hlauncher, evidence, hevidence, rfl⟩ := certified
  obtain ⟨identityChecks, hrules, hmanifestId⟩ := identity_checks hid
  subst hrules hmanifestId
  exact ⟨limits, id, birDigest, _, hmanifest, identityChecks, hbir,
    ⟨hcomponent, hlauncher, hevidence, rfl, rfl⟩, rfl⟩

/-- The receipt of an LLVM run, recorded without the producer's guards (`llvmReceipt` with its guards;
`lcbRecord` on the LCB path). -/
def llvmRecord (i : LLVMBuildInputs) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    (bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p) (output : Interfaces.LLVMInput p)
    (fields : SSAFields) : Option Receipt := do
  let cert ← llvmCertificate i claim profile tools bir output fields
  receipt i.env i.native.executable cert

/-- **The LLVM producer.** Select the claim's instance at the inputs' key and the LLVM profile
`profile` selects, run it on the source through the sparse parse, and record the receipt of its
certificate, or `none` where a check of the checked term would fail. -/
def llvmReceipt (registry : ClaimRegistry) (claim : Driver.ClaimId) (profile : ImageTheorem.Profile)
    (tools : List PinnedInvocation) (i : LLVMBuildInputs) : Option Receipt :=
  match Driver.selectClaim registry i.key ⟨Premises.RegistryLLVMProfile profile, rfl⟩ claim with
  | .error _ => none
  | .ok sel =>
    match Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) with
    | some (.ok c) =>
      if profile.target = i.target ∧ claim.format = Evidence.Records.format ∧
          (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes) ∧
          ProductionProfile llvmRoles profile tools then do
        let r ← llvmRecord i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c)
        if Records.within (Records.receiptFile.encode r) then some r else none
      else none
    | _ => none

/-- What the LLVM producer returns: the receipt (`receiptOf`) of the producer's certificate of the
selected run, with the digest of that certificate's canonical encoding, recorded under its guards (a
profile of the verifier's target, a claim in the library's record format, a project resolving to the
profile's SSA work limit and image stack budget, the production profile with its tool pins
(`ProductionProfile`), a file within the record limits). -/
theorem llvmReceipt_spec {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : LLVMBuildInputs} {r : Receipt}
    (produced : llvmReceipt registry claim profile tools i = some r) :
    ∃ sel, Driver.selectClaim registry i.key ⟨Premises.RegistryLLVMProfile profile, rfl⟩ claim = .ok sel ∧
    ∃ c, Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
        (i.input.stageSourceFor i.slice) = some (.ok c) ∧
      profile.target = i.target ∧ claim.format = Evidence.Records.format ∧
      (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes) ∧
      ProductionProfile llvmRoles profile tools ∧
    ∃ cert cd, llvmCertificate i claim profile tools c.bir c.output
        (ssaFieldsOf (sel.inst.passes sel.profile) c) = some cert ∧
      Digest.shaList .preLinkCertificate (Canonical.encode cert) = some cd ∧
      r = receiptOf i.env i.native.executable cert cd ∧
      Records.within (Records.receiptFile.encode r) = true := by
  unfold llvmReceipt at produced
  split at produced
  · cases produced
  rename_i sel selected
  split at produced
  case h_2 => cases produced
  rename_i c sparse
  split at produced
  case isFalse => cases produced
  rename_i guards
  obtain ⟨target, format, limits, production⟩ := guards
  simp only [bind, Option.bind_eq_some_iff] at produced
  obtain ⟨r', recorded, rest⟩ := produced
  simp only [llvmRecord, bind, Option.bind_eq_some_iff] at recorded
  obtain ⟨cert, certified, receipted⟩ := recorded
  obtain ⟨cd, hcd, rfl⟩ := receipt_spec receipted
  split at rest
  case isFalse => cases rest
  rename_i within
  cases rest
  exact ⟨sel, selected, c, sparse, target, format, limits, production, cert, cd, certified, hcd, rfl, within⟩

/-- A produced LLVM receipt's certificate records the claim and the profile it was produced with. -/
theorem llvmReceipt_certificate {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : LLVMBuildInputs} {r : Receipt}
    (produced : llvmReceipt registry claim profile tools i = some r) :
    r.certificate.claim = claim ∧ r.certificate.profile = profile := by
  obtain ⟨_, _, _, _, _, _, _, _, cert, cd, certified, -, rfl, -⟩ := llvmReceipt_spec produced
  obtain ⟨-, -, -, -, -, -, -, -, rfl⟩ := llvmCertificate_spec certified
  exact ⟨rfl, rfl⟩

/-- **What LLVM replay decides of a receipt with a produced receipt's certificate.** A produced LLVM
receipt records the SSA-pass graph of the selected run's fields (`ssaGraph`; no fields outside Slice 1,
`ssaFieldsOf_other`), and the checked term on the file of a receipt `r'` with its certificate and
certificate digest is exactly the record limits, the receipt's own fields (`ReceiptFieldChecks`) and the
admission of its graphs against those fields (`Admits`): every check of the certificate, the selection
and the run pass. -/
theorem llvmReceipt_check_fields {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : LLVMBuildInputs} {r : Receipt}
    (produced : llvmReceipt registry claim profile tools i = some r) :
    ∃ fields, (i.slice ≠ ConcreteSpec.StageInterface.sliceOne → fields = none) ∧
    r.certificate.evidenceGraph = ssaGraph fields ∧
    ∀ {r' : Receipt}, r'.certificate = r.certificate → r'.certificateDigest = r.certificateDigest →
    checkLLVM registry ⟨i, Records.receiptFile.encode r'⟩ =
      (Records.within (Records.receiptFile.encode r') &&
        (decide (ReceiptFieldChecks i.env i.native.executable r' .llvm) && decide (Admits fields r'))) := by
  obtain ⟨sel, selected, c, sparse, target, format, limits, production, cert₀, cd, certified, hcd, rfl, -⟩ :=
    llvmReceipt_spec produced
  obtain ⟨_, id, birDigest, inputs, hmanifest, identityChecks, hbir, hinputs, rfl⟩ :=
    llvmCertificate_spec certified
  refine ⟨ssaFieldsOf (sel.inst.passes sel.profile) c, ssaFieldsOf_other c, rfl, fun {r'} cert digest => ?_⟩
  have checks : LLVMChecks i (receiptOf i.env i.native.executable _ cd) c.bir c.output :=
    ⟨(receiptOf_envelope hcd).mpr format, (receiptOf_attested rfl).1, (receiptOf_attested rfl).2.1, identityChecks,
      project_of hmanifest limits, production, target, rfl, hbir, hinputs, rfl, rfl⟩
  have fields := LLVMChecks.iff_fields checks cert digest
  cases r'
  dsimp only [receiptOf] at cert digest fields
  subst cert digest
  rw [checkLLVM_eq_within]
  refine congrArg (Records.within _ && ·) ?_
  unfold checkLLVMWith
  dsimp only
  rw [Wire.Codec.read_encode]
  dsimp only
  rw [ite_eq_left_of_eq_true _ _ (eq_true ⟨target, rfl⟩), selected]
  dsimp only
  rw [sparse]
  dsimp only
  exact congrArg (· && _) (decide_eq_decide.mpr fields)

/-- **Completeness of LLVM replay for produced receipts.** -/
theorem llvmReceipt_check {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : LLVMBuildInputs} {r : Receipt}
    (produced : llvmReceipt registry claim profile tools i = some r) :
    checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ = true := by
  obtain ⟨_, _, _, _, _, _, _, _, cert, cd, certified, -, recorded, within⟩ := llvmReceipt_spec produced
  obtain ⟨fields, -, recordedGraph, decided⟩ := llvmReceipt_check_fields produced
  rw [decided rfl rfl, within, Bool.true_and]
  subst recorded
  rw [Bool.and_eq_true]
  exact ⟨decide_eq_true (receiptOf_fields (cd := cd) (env := i.env) (executable := i.native.executable)
    recordedGraph .llvm), decide_eq_true (receiptOf_attested recordedGraph).2.2⟩

/-- **The checks of a recorded LLVM receipt** (`lcbRecord_checks` on the LLVM path): at the run it was
recorded from, for a profile of the verifier's target and a project whose manifest resolves to the
profile's SSA work limit and image stack budget, the checks hold of the receipt `llvmRecord` records
exactly when its envelope's do and its profile is the production profile with its tool pins
(`ProductionProfile`). -/
theorem llvmRecord_checks {i : LLVMBuildInputs} {claim : Driver.ClaimId} {profile : ImageTheorem.Profile}
    {tools : List PinnedInvocation} {slice : ConcreteSpec.StageInterface.Slice} {p : Interfaces.Profile}
    {bir : Interfaces.BIR (Interfaces.sliceLoweringLanguage slice) p} {output : Interfaces.LLVMInput p}
    {fields : SSAFields} (target : profile.target = i.target)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    {r : Receipt} (recorded : llvmRecord i claim profile tools bir output fields = some r) :
    LLVMChecks i r bir output ↔ EnvelopeChecks i.env i.native.executable r ∧ ProductionProfile llvmRoles profile tools := by
  simp only [llvmRecord, bind, Option.bind_eq_some_iff] at recorded
  obtain ⟨cert, certified, receipted⟩ := recorded
  obtain ⟨cd, -, rfl⟩ := receipt_spec receipted
  obtain ⟨_, id, birDigest, inputs, hmanifest, identityChecks, hbir, hinputs, rfl⟩ :=
    llvmCertificate_spec certified
  exact ⟨fun checks => ⟨checks.1, checks.2.2.2.2.2.1⟩, fun ⟨envelope, production⟩ =>
    ⟨envelope, (receiptOf_attested rfl).1, (receiptOf_attested rfl).2.1, identityChecks, project_of hmanifest limits,
      production, target, rfl, hbir, hinputs, rfl, rfl⟩⟩

/-- **What LLVM replay decides of a recorded receipt at any profile and tool pins**
(`lcbRecord_check_profile` on the LLVM path): the record limits and whether the recorded profile is
the production profile with its tool pins (`ProductionProfile`); every other check, admission
included, passes. -/
theorem llvmRecord_check_profile {registry : ClaimRegistry} {claim : Driver.ClaimId}
    {profile : ImageTheorem.Profile} {tools : List PinnedInvocation} {i : LLVMBuildInputs}
    {sel : ClaimSelection i.key ⟨Premises.RegistryLLVMProfile profile, rfl⟩}
    (selected : Driver.selectClaim registry i.key ⟨Premises.RegistryLLVMProfile profile, rfl⟩ claim = .ok sel)
    {c : Driver.Carriers i.slice sel.profile.1}
    (sparse : Driver.KernelEval.carriersSparse (sel.inst.passes sel.profile) i.route
      (i.input.stageSourceFor i.slice) = some (.ok c))
    (target : profile.target = i.target) (format : claim.format = Evidence.Records.format)
    (limits : (manifestSelection i.manifest).map (·.2.2) =
      some (profile.maxSSAWork, profile.maxImageStackBytes))
    {r : Receipt}
    (recorded : llvmRecord i claim profile tools c.bir c.output (ssaFieldsOf (sel.inst.passes sel.profile) c) = some r) :
    checkLLVM registry ⟨i, Records.receiptFile.encode r⟩ =
      (Records.within (Records.receiptFile.encode r) && decide (ProductionProfile llvmRoles profile tools)) := by
  have checks := llvmRecord_checks target limits recorded
  simp only [llvmRecord, bind, Option.bind_eq_some_iff] at recorded
  obtain ⟨cert, certified, receipted⟩ := recorded
  obtain ⟨cd, hcd, rfl⟩ := receipt_spec receipted
  obtain ⟨_, _, _, _, -, -, -, -, hcert⟩ := llvmCertificate_spec certified
  have admits := (receiptOf_attested (env := i.env) (executable := i.native.executable) (cd := cd)
    (show cert.evidenceGraph = ssaGraph (ssaFieldsOf (sel.inst.passes sel.profile) c) by rw [hcert])).2.2
  subst hcert
  have envelope := (receiptOf_envelope (env := i.env) (executable := i.native.executable) hcd).mpr format
  rw [checkLLVM_eq_within]
  refine congrArg (Records.within _ && ·) ?_
  unfold checkLLVMWith
  dsimp only
  rw [Wire.Codec.read_encode]
  dsimp only [receiptOf] at admits checks envelope ⊢
  rw [ite_eq_left_of_eq_true _ _ (eq_true ⟨target, rfl⟩), selected]
  dsimp only
  rw [sparse]
  dsimp only
  rw [decide_eq_true admits, Bool.and_true]
  exact decide_eq_decide.mpr (checks.trans (and_iff_right envelope))

/-! ## Refusals -/

/-- The refusal certificate of a refusal at `stage`: the identity, the stage and refusal, and one
refusal node whose evidence is the stage's (`RefusalStage.evidence`) of the digest of the replayed stage
and refusal. -/
def refusalRecord (i : RefusalBuildInputs) (stage : RefusalStage) (refusal : Refusal) :
    Option RefusalCertificate := do
  let (manifest, rules, _, _) ← manifestSelection i.manifest
  let id ← identity i.env i.input rules manifest
  let d ← Digest.shaList .evidence (Canonical.encode (stage, refusal))
  pure ⟨Evidence.Records.format, id, stage, refusal, refusalGraph stage d⟩

/-- The digest a stack-policy stage records of the refused image, `none` without one; no value for an
image outside SHA-256's domain. -/
def refusedImageDigest : Option ByteArray → Option (Option (Digest .executable))
  | none => some none
  | some image => (Digest.sha .executable image).map some

/-- The refusal certificate of the stack policy's refusal of the inputs' image at `profile`, recording the
image's digest, or `none` if the policy does not refuse or the image is outside SHA-256's domain. -/
def stackRefusalAt (i : RefusalBuildInputs) (profile : Interfaces.Profile) : Option RefusalCertificate := do
  let digest ← refusedImageDigest i.image
  let r ← Driver.stackPolicyRefusal i.manifest profile.backendTarget profile.backend i.image
  refusalRecord i (.stack profile digest) r

/-- The refusal certificate of the stage that refuses with the target phase at `profile`, or `none` if the
build does not refuse or its refusal has no stage (LCB's body assembly). -/
def refusalAt (i : RefusalBuildInputs) (profile : Interfaces.Profile) : Option RefusalCertificate :=
  match Driver.KernelEval.phasesSparse profile i.input with
  | some (.error r) => refusalRecord i .shared r
  | some (.ok (.error (stage, r))) => refusalRecord i (.target profile stage) r
  | some (.ok (.ok none)) => stackRefusalAt i profile
  | some (.ok (.ok (some _))) | none => none

/-- **The refusal producer.** Run `concrete build`'s checks in their order
(`Driver.KernelEval.phasesSparse`: the source limits, the source phase, the target phase at the production
profile of the inputs' backend and target and the project's limits, and the assembly) and record the refusal
certificate of the stage that refuses; when none does, of the stack policy's refusal of the inputs' image
(`stackRefusalAt`). The result is `none` if the build does not refuse, if the assembly refuses (a refusal no
stage records), or if a check of the checked term would fail. -/
def refusal (i : RefusalBuildInputs) : Option RefusalCertificate := do
  let (_, _, work, stack) ← manifestSelection i.manifest
  let c ← refusalAt i (Driver.productionProfile i.backend i.target work stack)
  if Records.within (Records.refusalFile.encode c) then some c else none

/-- A source-stage refusal of the sparse phases does not depend on the target profile. -/
private theorem phasesSparse_error {profile profile' : Interfaces.Profile} {input : Stages.Input} {r : Refusal}
    (h : Driver.KernelEval.phasesSparse profile input = some (.error r)) :
    Driver.KernelEval.phasesSparse profile' input = some (.error r) := by
  unfold Driver.KernelEval.phasesSparse at h ⊢
  cases early : Driver.earlyRefusal input with
  | some _ => rw [early] at h; exact h
  | none =>
    rw [early] at h
    dsimp only at h ⊢
    generalize Driver.KernelEval.frontSparse (Driver.production (Driver.sourceProfile .lcb).1)
      input.stageSource = front at h ⊢
    cases front with
    | none => cases h
    | some res =>
      cases res with
      | error _ => simpa using h
      | ok _ => simp at h

/-- What a recorded refusal certificate holds. -/
theorem refusalRecord_spec {i : RefusalBuildInputs} {stage : RefusalStage} {r : Refusal}
    {c : RefusalCertificate} (recorded : refusalRecord i stage r = some c) :
    ∃ m rules w stack, manifestSelection i.manifest = some (m, rules, w, stack) ∧
      c.stage = stage ∧ c.refusal = r ∧ c.identity.manifest = m ∧ c.identity.languageRules = rules ∧
      c.schemaVersion = Evidence.Records.format ∧ IdentityChecks i.env i.input c.identity ∧
      ∃ d, refusalEvidence c = some d ∧ c.evidenceGraph = refusalGraph c.stage d := by
  simp only [refusalRecord, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at recorded
  obtain ⟨⟨m, rules, w, stack⟩, hselection, id, hid, d, hd, rfl⟩ := recorded
  obtain ⟨identityChecks, hrules, hmanifestId⟩ := identity_checks hid
  exact ⟨m, rules, w, stack, hselection, rfl, rfl, hmanifestId, hrules, rfl, identityChecks, d, hd, rfl⟩

/-- **Completeness of refusal replay for produced certificates.** Every refusal certificate the
producer returns passes the checked term on its own file encoding. -/
theorem refusal_check {i : RefusalBuildInputs} {c : RefusalCertificate} (produced : refusal i = some c) :
    checkRefusal ⟨i, Records.refusalFile.encode c⟩ = true := by
  simp only [refusal, bind, Option.bind_eq_some_iff] at produced
  obtain ⟨⟨m, rules, work, stack⟩, hselection, c', recorded, rest⟩ := produced
  unfold refusalAt at recorded
  split at rest
  case isFalse => cases rest
  rename_i within
  cases rest
  have decoded := (Wire.Codec.readBounded_eq_some_iff Records.refusalFile).2 ⟨rfl, within⟩
  unfold checkRefusal checkRefusalWith
  dsimp only
  rw [decoded]
  dsimp only
  split at recorded
  · rename_i r phases
    obtain ⟨m', rules', w', stack', hselection', hstage, hrefusal, hm, hr, version, identity, d, hd, graph⟩ :=
      refusalRecord_spec recorded
    rw [hselection] at hselection'
    cases hselection'
    rw [Bool.and_eq_true_iff]
    refine ⟨decide_eq_true (inst := RefusalChecks.decidable _ _) ⟨version, identity, ⟨d, hd, graph⟩, ?_,
        by rw [hstage]; trivial⟩,
      by rw [hstage, hrefusal]; exact beq_iff_eq.mpr (phasesSparse_error phases)⟩
    rw [hstage]
    show (manifestSelection i.manifest).map (fun s => (s.1, s.2.1)) = _
    rw [hselection, hm, hr]
    rfl
  · rename_i stage r phases
    obtain ⟨m', rules', w', stack', hselection', hstage, hrefusal, hm, hr, version, identity, d, hd, graph⟩ :=
      refusalRecord_spec recorded
    rw [hselection] at hselection'
    cases hselection'
    rw [Bool.and_eq_true_iff]
    refine ⟨decide_eq_true (inst := RefusalChecks.decidable _ _) ⟨version, identity, ⟨d, hd, graph⟩, ?_,
        by rw [hstage]; exact rfl⟩,
      by rw [hstage, hrefusal]; exact beq_iff_eq.mpr phases⟩
    rw [hstage]
    show manifestSelection i.manifest = _
    rw [hselection, hm, hr]
  · rename_i phases
    simp only [stackRefusalAt, bind, Option.bind_eq_some_iff] at recorded
    obtain ⟨digest, hashed, r, refused, recorded⟩ := recorded
    obtain ⟨m', rules', w', stack', hselection', hstage, hrefusal, hm, hr, version, identity, d, hd, graph⟩ :=
      refusalRecord_spec recorded
    rw [hselection] at hselection'
    cases hselection'
    have digested : i.image.map (Digest.sha .executable) = digest.map some := by
      cases image : i.image with
      | none => rw [image] at hashed; cases hashed; rfl
      | some bytes =>
        rw [image] at hashed
        obtain ⟨e, sha, rfl⟩ := Option.map_eq_some_iff.mp hashed
        simp [sha]
    rw [Bool.and_eq_true_iff]
    refine ⟨decide_eq_true (inst := RefusalChecks.decidable _ _) ⟨version, identity, ⟨d, hd, graph⟩, ?_,
        by rw [hstage]; exact rfl⟩, ?_⟩
    · rw [hstage]
      show manifestSelection i.manifest = _
      rw [hselection, hm, hr]
    · rw [hstage, hrefusal]
      simp only [replayRefusal, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq]
      exact ⟨⟨digested, refused⟩, phases⟩
  all_goals cases recorded

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- `ConcreteChecks.Certificate.Fixtures` unfolds `receiptOf`, so it is realized here.
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Produce.receiptOf.eq_1

end Concrete.Evidence.Produce
