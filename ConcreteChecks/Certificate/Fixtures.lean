import Concrete.Evidence.Produce

/-!
# Fixtures of the evidence-check controls (R-0743 step 7d.4)

The test builds the controls of `ConcreteChecks.Certificate`'s submodules
(`ConcreteChecks.Certificate.Receipt`, `ConcreteChecks.Certificate.Substitution`,
`ConcreteChecks.Certificate.LLVM`, `ConcreteChecks.Certificate.Refusal` and the manifest modules)
share, and the producer's records of them (`Evidence.Produce`), with the lemmas that read each
record's fields off the producer's specification, and the manifest helpers. The controls
themselves, and what they establish, are described in `ConcreteChecks.Certificate.Receipt`.
-/

namespace Concrete.Certificate.Controls

open ImageTheorem
open ImageTheorem.Sanity
open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)


/-- The evidence digest the test graphs record (the test evidence reader accepts every one). -/
def testEvidence : Digest .evidence := Digest.of .evidence "test evidence".toUTF8

/-- The test evidence reader: it accepts every evidence digest, so these controls test the
checks' other conjuncts (the evidence replay is ISS-0157). Encodings are fixed and not part of it. -/
def testEvidenceReader : ClaimEvidence ConcreteSpec.StageInterface.slice0 := ⟨fun _ _ => True⟩

/-- The test claim registration: the Slice 0 claims over the test evidence reader. -/
def testClaims : ClaimRegistry := slice0Claims testEvidenceReader

/-- The Slice 0 key of `backend` and `route`. -/
abbrev testKey (backend : Interfaces.BackendKind) (route : Interfaces.Route) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, backend, route⟩

/-- The claim a Slice 0 build of `backend` on `route` records: the CLI's registered claim
(`slice0Claims`, here with the test evidence reader), in the library's record format. The
certificate fixtures take the route from the run (`Run`): no fixture defaults it. -/
abbrev testClaim (backend : Interfaces.BackendKind) (route : Interfaces.Route) : Driver.ClaimId :=
  Driver.slice0Claim Evidence.Records.format (testKey backend route)

/-- The test selection of the Slice 0 instance of `backend` on `route`. -/
def testSelection (backend : Interfaces.BackendKind) (route : Interfaces.Route) {p : Driver.ProfileFor backend} :
    ClaimSelection (testKey backend route) p :=
  ⟨Driver.slice0Instance backend route, testClaim backend route, testEvidenceReader⟩

def testContext : ReplayContext :=
  ⟨"test compiler".toUTF8, "test spec".toUTF8, testResolve, [], []⟩

/-- Every tool the sample profile pins has a digest. -/
theorem sampleTools_defined :
    ∀ pin ∈ sampleProfile.tools, Digest.Defined .tool pin.tool.toUTF8 := by
  decide +kernel

/-- The sample profile's pins, each with the digest of the binary the test resolver resolves. -/
def samplePins : List PinnedInvocation :=
  sampleProfile.tools.attach.map fun (pin : {p // p ∈ sampleProfile.tools}) =>
    ⟨pin.1, Digest.of .tool pin.1.tool.toUTF8 (sampleTools_defined pin.1 pin.2)⟩

/-- The sample pins pass the pin check against the test resolver. -/
theorem samplePins_match :
    samplePins.map (·.invocation) = sampleProfile.tools ∧
      ∀ pin ∈ samplePins, ∃ bytes, testResolve pin.invocation = some bytes ∧
        Digest.sha .tool bytes = some pin.binary := by
  refine ⟨by simp [samplePins], ?_⟩
  intro pin member
  obtain ⟨⟨invocation, _⟩, _, rfl⟩ := List.mem_map.mp member
  exact ⟨invocation.tool.toUTF8, rfl, Digest.sha_of _⟩

def testOpenNodes : List EvidenceNode :=
  ((ImageClaim.openPremises .llvm .provedStack).zipIdx 4).map fun (p, id) =>
    ⟨id, .external p, .openPremise p.name, []⟩

theorem testOpenNodes_eq : testOpenNodes =
    [⟨4, .external .loader, .openPremise ExternalPremise.loader.name, []⟩,
     ⟨5, .external .stackProvision, .openPremise ExternalPremise.stackProvision.name, []⟩,
     ⟨6, .external .launch, .openPremise ExternalPremise.launch.name, []⟩,
     ⟨7, .external .osLiveness, .openPremise ExternalPremise.osLiveness.name, []⟩,
     ⟨8, .external .stderrProgress, .openPremise ExternalPremise.stderrProgress.name, []⟩,
     ⟨9, .external .isa, .openPremise ExternalPremise.isa.name, []⟩,
     ⟨10, .external .processFidelity, .openPremise ExternalPremise.processFidelity.name, []⟩,
     ⟨11, .external .buildOrchestration, .openPremise ExternalPremise.buildOrchestration.name, []⟩,
     ⟨12, .external .digestBinding, .openPremise ExternalPremise.digestBinding.name, []⟩] := rfl

/-! ### LCB fixtures

Every LCB certificate and receipt of the controls is the producer's (`Evidence.Produce.lcbCertificate`,
`Evidence.Produce.receipt`) on the verifier's inputs of a test build: the test context's replay
environment (`testEnv`, `receiptEnv`: the digests of its compiler and specification bytes, which
`P_replay_identity` makes the verifying library's) and the native digests of the test build's fixed
files (`lcbNative`: what the verifier's compiled hashing computes). On top of the producer's LCB
certificate the controls layer the evidence the Slice 0 producer never records
(`Evidence.Replay.Attested`): a certificate evidence graph (`certificateGraph`) and an
image-validation binding with its graph (`validatedWith`). The receipt of a layered certificate is
again the producer's (`receiptFor`, through `Evidence.Produce.receipt`), so its certificate digest
is that of the certificate it records, recomputed after every change. -/

/-- The replay context of the receipt controls: one replay command per pinned tool and a non-empty
execution-trust list, so that the envelope's replay and trust fields are constrained. Its resolver
is the test resolver. -/
def receiptContext : ReplayContext :=
  { testContext with
    commands := samplePins.map (⟨·, "."⟩)
    executionTrust := ["test execution trust"] }

/-- The compiler and specification digests of the test context's bytes. -/
def testCompiler : Digest .compiler := Digest.of .compiler testContext.compiler
def testSpec : Digest .spec := Digest.of .spec testContext.spec

/-- The replay environment of the test context, and of the receipt context. -/
def testEnv : Evidence.Replay.Environment := ⟨testCompiler, testSpec, [], []⟩
def receiptEnv : Evidence.Replay.Environment :=
  ⟨testCompiler, testSpec, receiptContext.commands, receiptContext.executionTrust⟩

theorem testEnv_identity : Evidence.Replay.IdentityOf testContext testEnv :=
  ⟨Digest.sha_of _, Digest.sha_of _, rfl, rfl⟩

theorem receiptEnv_identity : Evidence.Replay.IdentityOf receiptContext receiptEnv :=
  ⟨Digest.sha_of _, Digest.sha_of _, rfl, rfl⟩

open Interfaces in
/-- The test build of a registered LCB output: the tool outputs the test models fix, with
`answerImage` as the linked image. -/
def registeredBuild (output : LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) :
    Premises.RegistryLCBBuild :=
  ⟨pinnedLCBRevision.getD "", LeanCompilerBackend.Verified.compilerBuildIdentity, assembly.toUTF8,
    output.runtimeInput, answerImage, ⟨#[4]⟩, [answerImage, ⟨#[4]⟩], answerImage⟩

/-- The registered build's revision is the pinned backend's. -/
theorem registeredBuild_revision (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) : pinnedLCBRevision = some (registeredBuild output assembly).revision := by
  change pinnedLCBRevision = some (pinnedLCBRevision.getD "")
  rw [pinnedRevision]
  rfl

/-- The native digests the verifier computes of the test LCB build's objects, link inputs and
linked image (fixed bytes; the kernel computes each digest). -/
def lcbNative : Evidence.Replay.NativeDigests :=
  ⟨Digest.of .objectFile answerImage, Digest.of .objectFile ⟨#[4]⟩,
    [Digest.of .linkInput answerImage, Digest.of .linkInput ⟨#[4]⟩], Digest.of .executable answerImage⟩

/-- The LCB profile of the receipt controls, whose recorded SSA work limit is the default. -/
abbrev lcbSample : Interfaces.Profile :=
  Premises.RegistryLCBProfile sampleProfile

/-- **A registered run of a test build at `profile`**: a route and an input, and the carriers the
registered pipeline produces from them there (`ran`). The controls take every LCB and LLVM
certificate of a run (`lcbCertificateOf`, `llvmCertificateOf`), so the claim it records is the one the
registration records for the run's own route and the carriers it certifies are that route's: no
caller chooses a claim apart from the run. -/
structure Run (profile : Interfaces.Profile) where
  route : Interfaces.Route
  input : Stages.Input
  carriers : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile
  ran : Driver.carriers (Driver.production profile) route input.stageSource = .ok carriers

/-- The SSA-pass fields of a run, as the producer computes them (`Certificate.ssaFieldsOf`). -/
abbrev Run.fields {profile : Interfaces.Profile} (run : Run profile) : SSAFields :=
  ssaFieldsOf (Driver.production profile) run.carriers

/-- A Slice 0 run has no SSA-pass fields (`Certificate.ssaFieldsOf_other`). -/
theorem Run.fields_none {profile : Interfaces.Profile} (run : Run profile) : run.fields = none :=
  ssaFieldsOf_other run.carriers (by decide)

/-- A registered LCB run of the test build, at the sample LCB profile. -/
abbrev LCBRun := Run lcbSample

/-- The registered run of `input` on `route` at `profile`, as the kernel evaluates it: the parse from
the certified sparse engine (`Driver.KernelEval.carriers_of_sparse`). -/
def Run.eval (profile : Interfaces.Profile) (route : Interfaces.Route) (input : Stages.Input) :
    Option (Run profile) :=
  match sparse : Driver.KernelEval.carriersSparse (Driver.production profile) route input.stageSource with
  | some (.ok c) => some ⟨route, input, c, Driver.KernelEval.carriers_of_sparse sparse⟩
  | _ => none

/-- A registered run the kernel evaluates (`Run.eval`) to one satisfying `test`. -/
theorem run_of_eval {profile : Interfaces.Profile} {route : Interfaces.Route} {input : Stages.Input}
    {test : Run profile → Bool} (h : (Run.eval profile route input).map test = some true) :
    ∃ run : Run profile, run.route = route ∧ run.input = input ∧ test run = true := by
  revert h
  unfold Run.eval
  split
  · intro h
    exact ⟨_, rfl, rfl, Option.some.inj h⟩
  · intro h
    cases h

/-- The verifier's inputs of the test build of `run` with published body `assembly`, against the
root manifest `manifest`: the run's route and input, the sample profile's target, the receipt
environment and the native digests. -/
def lcbInputs (run : LCBRun) (assembly : String) (manifest : Option ByteArray := none) :
    Evidence.Replay.BuildInputs :=
  ⟨⟨ConcreteSpec.StageInterface.slice0, run.route, sampleProfile.target, run.input, manifest,
    run.carriers.output.runtimeInput, receiptEnv, lcbNative⟩, assembly.toUTF8⟩

/-- The verifier read the test build. -/
theorem lcbInputs_reads (run : LCBRun) (assembly : String) (manifest : Option ByteArray) :
    Evidence.Replay.ReadsBuild (lcbInputs run assembly manifest) (registeredBuild run.carriers.output assembly)
      answerImage :=
  ⟨rfl, rfl, Digest.sha_of _, Digest.sha_of _, Digest.sha_of _⟩

/-- The test build's link inputs have the native link-input digests. -/
theorem lcbNative_links (output : Interfaces.LCBInput lcbSample) (assembly : String) :
    (registeredBuild output assembly).linkInputs.mapM (Digest.sha .linkInput) = some lcbNative.linkInputs := by
  have image : Digest.sha .linkInput answerImage = some (Digest.of .linkInput answerImage) := Digest.sha_of _
  have runtime : Digest.sha .linkInput ⟨#[4]⟩ = some (Digest.of .linkInput ⟨#[4]⟩) := Digest.sha_of _
  simp only [registeredBuild, lcbNative, List.mapM_cons, List.mapM_nil, image, runtime]
  rfl

/-- The certificate evidence the controls layer on the producer's LCB certificate, which records
none: kernel-checked frontend, BIR and print nodes and the driver-attested tool handoffs, so that an
image-validated receipt graph has the frontend node its final image depends on. -/
def certificateGraph : List EvidenceNode :=
  [⟨0, .frontend, .kernelChecked testEvidence, []⟩,
   ⟨1, .bir, .kernelChecked testEvidence, [0]⟩,
   ⟨2, .llvmPrint, .kernelChecked testEvidence, [1]⟩,
   ⟨3, .toolHandoffs, .driverAttested, [2]⟩]

/-- The shape of an LCB certificate of a test build on `route` (`lcbCertificateOf_spec`). -/
abbrev lcbShape (route : Interfaces.Route) (id : BuildIdentity) (bir : Digest .bir) (inputs : LCBInputs)
    (stack : Nat) : PreLinkCertificate :=
  ⟨id, sampleProfile, lcbPath sampleProfile.target, bir, .lcb inputs, lcbNative.linkInputs, samplePins,
    certificateGraph, testClaim .lcb route, stack⟩

/-- **The LCB certificate of the test build of `run`**: the producer's
(`Evidence.Produce.lcbCertificate`) on the verifier's inputs of the run, of the run's carriers, with
the claim the registration records for the run's route (`testClaim`), the sample profile and its
pins, and the certificate evidence layered on. The claim is derived from the run, so no certificate
of this form records a claim other than its carriers' route's (`ConcreteChecks.Certificate.Substitution`
keeps the free-route form as a local copy in a negative control). -/
def lcbCertificateOf (run : LCBRun) (assembly : String) (manifest : Option ByteArray := none) :
    Option PreLinkCertificate :=
  (Evidence.Produce.lcbCertificate (lcbInputs run assembly manifest) (testClaim .lcb run.route)
    sampleProfile samplePins run.carriers.bir run.carriers.output run.fields).map
    ({ · with evidenceGraph := certificateGraph })

/-- What the LCB certificate of the test build records (`Evidence.Produce.lcbCertificate_spec`). -/
theorem lcbCertificateOf_spec {run : LCBRun} {assembly : String} {manifest : Option ByteArray}
    {c : PreLinkCertificate} (certified : lcbCertificateOf run assembly manifest = some c) :
    ∃ work stack id birDigest inputs,
      manifestSelection manifest = some (id.manifest, id.languageRules, work, stack) ∧
      Evidence.Replay.IdentityChecks receiptEnv run.input id ∧
      Digest.shaList .bir (Evidence.Wire.Canonical.encode run.carriers.bir) = some birDigest ∧
      Evidence.Replay.LCBInputsAt (lcbInputs run assembly manifest) (testClaim .lcb run.route) run.carriers.output
        (.lcb inputs) ∧
      c = lcbShape run.route id birDigest inputs stack := by
  simp only [lcbCertificateOf, Option.map_eq_some_iff] at certified
  obtain ⟨c, produced, rfl⟩ := certified
  obtain ⟨work, stack, id, birDigest, inputs, selected, identity, hbir, hinputs, rfl⟩ :=
    Evidence.Produce.lcbCertificate_spec produced
  exact ⟨work, stack, id, birDigest, inputs, selected, identity, hbir, hinputs, rfl⟩

/-- The certificate evidence has no SSA-pass node, so it is admitted against every run's fields. -/
theorem certificateGraph_admitted (fields : SSAFields) : SSAPassAdmitted fields certificateGraph :=
  SSAPassAdmitted.of_none (by decide)

def conditionalGraph (deps : List Nat) : List EvidenceNode :=
  testOpenNodes ++
    [⟨13, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩,
     ⟨14, .finalImage, .compilerChecked testEvidence, deps⟩]

/-- The conditional-stack receipt graph has no SSA-pass node, so it is admitted against every run's
fields. -/
theorem conditionalGraph_admitted (fields : SSAFields) (deps : List Nat) :
    SSAPassAdmitted fields (conditionalGraph deps) :=
  SSAPassAdmitted.of_none (by simp [conditionalGraph, testOpenNodes_eq, EdgeEvidence.isSSAPass])

/-- Every dependency the final image of the conditional-stack graph needs. -/
abbrev allDeps : List Nat := [0, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13]

/-- The image-validated receipt layer: the conditional-stack binding with its graph, whose final
image depends on `deps`, its facts and its open premises. -/
def validatedWith (deps : List Nat) (r : Receipt) : Receipt :=
  { r with
    binding := .imageValidated .conditionalStack testEvidence
    evidenceGraph := conditionalGraph deps
    facts := factsFromEvidence (r.certificate.evidenceGraph ++ conditionalGraph deps)
    openPremises := ImageClaim.openPremises r.certificate.loweringPath .conditionalStack }

/-- **The receipt of certificate `c`**: the producer's (`Evidence.Produce.receipt`: the digest of `c`'s own
canonical encoding, the verifier's executable digest, the environment's commands and trust list)
with the image-validated layer. -/
def receiptFor (c : PreLinkCertificate) (deps : List Nat := allDeps) : Option Receipt :=
  (Evidence.Produce.receipt receiptEnv lcbNative.executable c).map (validatedWith deps)

theorem receiptFor_spec {c : PreLinkCertificate} {deps : List Nat} {r : Receipt}
    (recorded : receiptFor c deps = some r) :
    ∃ cd, Digest.shaList .preLinkCertificate (Evidence.Wire.Canonical.encode c) = some cd ∧
      r = validatedWith deps (Evidence.Produce.receiptOf receiptEnv lcbNative.executable c cd) := by
  simp only [receiptFor, Option.map_eq_some_iff] at recorded
  obtain ⟨r, receipted, rfl⟩ := recorded
  obtain ⟨cd, hcd, rfl⟩ := Evidence.Produce.receipt_spec receipted
  exact ⟨cd, hcd, rfl⟩

theorem conditionalPremisesLCB :
    ImageClaim.openPremises (lcbPath sampleProfile.target) .conditionalStack =
      [.loader, .imageStack, .stackProvision, .launch, .osLiveness, .stderrProgress, .isa,
        .processFidelity, .buildOrchestration, .digestBinding] := rfl

/-- The image-validated receipt of an LCB certificate of the test build passes the graph checks:
its final image depends on the frontend and on every open premise of its binding. -/
theorem validated_graph (route : Interfaces.Route) (id : BuildIdentity) (bir : Digest .bir) (inputs : LCBInputs) (stack : Nat)
    (cd : Digest .preLinkCertificate) :
    ReceiptGraphChecks (validatedWith allDeps
      (Evidence.Produce.receiptOf receiptEnv lcbNative.executable (lcbShape route id bir inputs stack) cd)) := by
  with_unfolding_all
    refine ⟨?_, rfl, rfl, ?_, ?_, ?_, ?_, ?_⟩
    · simp [OrderedGraph, validatedWith, Evidence.Produce.receiptOf, conditionalGraph, testOpenNodes_eq,
        certificateGraph]
    · intro p
      cases p <;> simp [validatedWith, Evidence.Produce.receiptOf, conditionalGraph, testOpenNodes_eq,
        conditionalPremisesLCB, HasEvidence]
    · simp [validatedWith, Evidence.Produce.receiptOf, conditionalGraph, testOpenNodes_eq, conditionalPremisesLCB]
    · simp [validatedWith, Evidence.Produce.receiptOf, conditionalGraph, testOpenNodes_eq, certificateGraph,
        HasDependencies]
    · simp [validatedWith, Evidence.Produce.receiptOf, conditionalGraph, testOpenNodes_eq, certificateGraph,
        HasDependencies, ImageDependencies, ImageBinding.openPremises, conditionalPremisesLCB]
    · simp [validatedWith, conditionalGraph, testOpenNodes_eq, HasEvidence, ImageBinding.finalEvidence]

open Interfaces in
/-- Every LCB output whose body the in-process assembler accepts has a build whose handoff the
pinned test tools attest under the pinned resolver, for every LCB certificate of the test build. -/
theorem registeredToolsMatch {output : LCBInput lcbSample}
    {assembly : String} (assembled : Backend.EmitLCB.assemble output = .ok assembly)
    (route : Route) (id : BuildIdentity) (bir : Digest .bir) (inputs : LCBInputs) (stack : Nat) :
    PreLinkToolsMatch testContext testTools (lcbShape route id bir inputs stack) output
      (registeredBuild output assembly) := by
  refine ⟨samplePins_match, lcbNative_links output assembly, registeredBuild_revision output assembly, rfl,
    ⟨assembly, assembled, rfl⟩,
    ⟨sampleProfile.tools[2]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeLowering (sampleProfile.tools[2]'(by decide))), rfl, rfl, by decide, rfl⟩,
    ⟨sampleProfile.tools[3]'(by decide), _,
      (by rfl : sampleProfile.invocation .bodyAssembler (sampleProfile.tools[3]'(by decide))), rfl, rfl, .inl (by decide)⟩,
    ⟨sampleProfile.tools[4]'(by decide), _,
      (by rfl : sampleProfile.invocation .runtimeAssembler (sampleProfile.tools[4]'(by decide))), rfl, rfl, .inr ⟨by decide, rfl⟩⟩,
    ⟨sampleProfile.tools[5]'(by decide), _,
      (by rfl : sampleProfile.invocation .linker (sampleProfile.tools[5]'(by decide))), rfl, rfl, by decide, rfl, rfl⟩⟩

def testNoteFormat (linked : ByteArray) : NoteFormat where
  read exe note := exe = (note.map (linked ++ ·)).getD linked
  insertNonLoaded linked note exe := exe = linked ++ note

/-- The registered receipt check of `r` for the build of `input`'s run on `route`, against the root
manifest `manifest`, at the receipt profile `r` records. -/
abbrev checksOf (route : Interfaces.Route) (input : Stages.Input) (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) (assembly : String) (r : Receipt)
    (manifest : Option ByteArray := none) : Prop :=
  ∃ same : r.certificate.profile = sampleProfile,
    RegistryReceiptChecks (sel := testSelection .lcb route) receiptContext testTools (testNoteFormat answerImage)
      input manifest r (same ▸ bir) (same ▸ output) (registeredBuild output assembly) answerImage

open Interfaces in
/-- **Positive receipt witness at the registered boundary.** For every route, every successful
registered run on it whose body the in-process assembler accepts and every project whose manifest resolves to the
sample profile's SSA work limit, the receipt the producer records for the producer's certificate of
its build passes the registered receipt checks: the receipt and certificate envelopes, tool pins
and handoff, note, evidence graph, run and project binding (`Evidence.Replay.registryReceiptChecks_of`, from
the producer's records, `Evidence.Produce.lcbCertificate_spec` and `Evidence.Produce.receipt_spec`). -/
theorem receiptChecksAt (run : LCBRun)
    {assembly : String} (assembled : Backend.EmitLCB.assemble run.carriers.output = .ok assembly)
    {manifest : Option ByteArray} (work : (manifestSelection manifest).map (·.2.2.1) = some sampleProfile.maxSSAWork)
    {cert : PreLinkCertificate} (certified : lcbCertificateOf run assembly manifest = some cert)
    {r : Receipt} (recorded : receiptFor cert = some r) :
    checksOf run.route run.input run.carriers.bir run.carriers.output assembly r manifest := by
  obtain ⟨w, stack, id, birDigest, inputs, selected, identity, hbir, hinputs, rfl⟩ := lcbCertificateOf_spec certified
  obtain ⟨cd, hcd, rfl⟩ := receiptFor_spec recorded
  have project : ProjectMatches manifest id.manifest id.languageRules sampleProfile.maxSSAWork stack := by
    simp only [selected, Option.map_some, Option.some.injEq] at work
    rw [← work]
    exact selected
  have envelope : Evidence.Replay.EnvelopeChecks receiptEnv lcbNative.executable
      (validatedWith allDeps (Evidence.Produce.receiptOf receiptEnv lcbNative.executable
        (lcbShape run.route id birDigest inputs stack) cd)) := ⟨rfl, rfl, hcd, rfl, rfl⟩
  have handoff : PreLinkToolsMatch receiptContext testTools (lcbShape run.route id birDigest inputs stack)
      run.carriers.output (registeredBuild run.carriers.output assembly) :=
    registeredToolsMatch assembled run.route id birDigest inputs stack
  have instRun : InstanceRunAt (testSelection .lcb run.route (p := ⟨lcbSample, rfl⟩)).inst ⟨lcbSample, rfl⟩
      run.input run.carriers.bir run.carriers.output :=
    ⟨run.carriers, run.ran, rfl, rfl⟩
  refine ⟨rfl, ?_⟩
  exact Evidence.Replay.registryReceiptChecks_of (i := lcbInputs run assembly manifest)
    (sel := testSelection .lcb run.route) envelope (validated_graph run.route id birDigest inputs stack cd) identity
    project rfl rfl hbir hinputs rfl
    ⟨fun _ _ => certificateGraph_admitted _, fun _ _ => conditionalGraph_admitted _ _⟩ instRun rfl receiptEnv_identity (lcbInputs_reads run assembly manifest) handoff
    ⟨rfl, rfl⟩

/-- What the checks recompute of the LCB certificate of the test build: its BIR digest and its LCB
inputs' carrier digests are `Digest.sha` of the run's carriers. -/
theorem lcbCertificateOf_sha {run : LCBRun} {assembly : String} {manifest : Option ByteArray}
    {c : PreLinkCertificate} (certified : lcbCertificateOf run assembly manifest = some c) :
    ∃ id b inputs stack, c = lcbShape run.route id b inputs stack ∧ Digest.sha .bir (payload run.carriers.bir) = some b ∧
      Digest.sha .lcbFunction (payload run.carriers.output.body) = some inputs.function ∧
      Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob run.carriers.output.body)) = some inputs.job ∧
      Digest.sha .siteTable (payload run.carriers.output.sites) = some inputs.siteTable ∧
      Digest.sha .runtimeInput run.carriers.output.runtimeInput = some inputs.runtimeInput := by
  obtain ⟨-, stack, id, b, inputs, -, -, hbir, hinputs, rfl⟩ := lcbCertificateOf_spec certified
  obtain ⟨-, -, function, job, sites, runtimeInput, -⟩ := hinputs
  exact ⟨id, b, inputs, stack, rfl, Digest.shaList_eq .bir _ ▸ hbir, Digest.shaList_eq .lcbFunction _ ▸ function,
    Digest.shaList_eq .lcbJob _ ▸ job, Digest.shaList_eq .siteTable _ ▸ sites,
    Digest.shaList_bytes .runtimeInput _ ▸ runtimeInput⟩

/-- The compiler digests of two different compiler identities differ (SHA-256, evaluated by the
kernel). -/
theorem otherCompiler_ne :
    Digest.sha .compiler testContext.compiler ≠ some (Digest.of .compiler "other compiler".toUTF8) := by
  decide +kernel

/-- The certificate with its LCB inputs changed by `f`. -/
abbrev lcbChange (f : LCBInputs → LCBInputs) (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with inputs := match c.inputs with
    | .lcb i => .lcb (f i)
    | other => other }

/-! ### Registered runs

The programs of the controls, and the kernel's evaluation of their registered runs, with the parser
run from the certified sparse engine (`Driver.KernelEval.carriers_of_sparse`). -/

/-- The overflow program of the registered unchecked-route controls. -/
def overflowInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/sum.con"
    r#"// overflow control
fn main() -> u8 {
return 250 + 6;
}
"#.toUTF8).toOption.get (by rfl)

/-- The carriers of a successful run are determined by it. -/
theorem carriers_unique {profile : Interfaces.Profile} {route : Interfaces.Route}
    {input : Stages.Input} {c c' : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile}
    (ran : Driver.carriers (Driver.production profile) route input.stageSource = .ok c)
    (ran' : Driver.carriers (Driver.production profile) route input.stageSource = .ok c') : c = c' :=
  Except.ok.inj (ran.symm.trans ran')

/-- The answer program with another second operand. -/
def answerOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con"
    r#"fn main() -> u8 { return 20 + 21; }"#.toUTF8).toOption.get (by rfl)

/-- Another overflow program, with its one overflow check at another operation and span. -/
def overflowOtherInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/overflow.con"
    r#"fn main() -> u8 { return 255 + 1; }"#.toUTF8).toOption.get (by rfl)

/-- Two registered runs the kernel evaluates, as `Driver.KernelEval.carriers_of_test` does one,
to carriers satisfying a joint `test`. -/
theorem carriers_of_eval₂ {profile : Interfaces.Profile} {route route' : Interfaces.Route}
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
theorem sites_payload_ne {sites sites' : Interfaces.TrapTable} (sizes : sites.size ≠ sites'.size) :
    payload sites ≠ payload sites' :=
  fun same => sizes (congrArg Array.size (payload_injective same))

/-- The answer program's text under another path. -/
def answerRenamedInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer_renamed.con"
    r#"fn main() -> u8 { return 20 + 22; }"#.toUTF8).toOption.get (by rfl)

/-- A program with one local, `first`. -/
def firstInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/local.con"
    r#"fn main() -> u8 { let first: u8 = 42; return first; }"#.toUTF8).toOption.get (by rfl)

/-- The same program with the local named `other`, of the same length. -/
def otherLocalInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/local.con"
    r#"fn main() -> u8 { let other: u8 = 42; return other; }"#.toUTF8).toOption.get (by rfl)

/-- Values whose canonical encodings differ have different payloads: the kernel compares the
encodings as lists, which costs a fraction of comparing the payloads as byte arrays. -/
theorem payload_ne {α : Type} [Evidence.Wire.Canonical α] {a b : α}
    (differ : Evidence.Wire.Canonical.encode a ≠ Evidence.Wire.Canonical.encode b) : payload a ≠ payload b :=
  fun same => differ (congrArg _ (payload_injective same))

/-- Values with equal canonical encodings have equal payloads. -/
theorem payload_eq {α : Type} [Evidence.Wire.Canonical α] {a b : α}
    (same : Evidence.Wire.Canonical.encode a = Evidence.Wire.Canonical.encode b) : payload a = payload b :=
  congrArg (fun bytes : List UInt8 => (⟨bytes.toArray⟩ : ByteArray)) same

/-- What the checks recompute of an LCB certificate of the test build, named by its shape. -/
theorem lcbShape_sha {run : LCBRun} {assembly : String} {manifest : Option ByteArray}
    {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (certified : lcbCertificateOf run assembly manifest = some (lcbShape run.route id b inputs stack)) :
    Digest.sha .bir (payload run.carriers.bir) = some b ∧
      Digest.sha .lcbFunction (payload run.carriers.output.body) = some inputs.function ∧
      Digest.sha .lcbJob (payload (Backend.LCBJob.lcbFunctionJob run.carriers.output.body)) = some inputs.job ∧
      Digest.sha .siteTable (payload run.carriers.output.sites) = some inputs.siteTable := by
  obtain ⟨id', b', inputs', stack', same, hb, hf, hj, hs, -⟩ := lcbCertificateOf_sha certified
  simp only [lcbShape, PreLinkCertificate.mk.injEq, BackendInputs.lcb.injEq, true_and] at same
  obtain ⟨rfl, rfl, rfl, rfl⟩ := same
  exact ⟨hb, hf, hj, hs⟩

/-! ### LLVM fixtures

The LLVM certificate of a test build is the producer's (`Evidence.Produce.llvmCertificate`) on the
verifier's inputs: the test context's replay environment (`testEnv`) and the native digests of the
test build's fixed objects, link inputs and image (`llvmNative`), with the tools the native profile
pins, each with the digest the producer's list-form SHA-256 gives the binary the test resolver
resolves (`pinsOf`). -/

/-- A test build of a registered LLVM output: two objects, their ordered link inputs and the
linked image. -/
def registeredLLVMBuild : Premises.RegistryLLVMBuild :=
  ⟨⟨#[1]⟩, ⟨#[2]⟩, [⟨#[1]⟩, ⟨#[2]⟩], answerImage⟩

/-- The native digests the verifier computes of the test LLVM build's objects, link inputs and
linked image (fixed bytes; the kernel computes each digest). -/
def llvmNative : Evidence.Replay.LLVMNativeDigests :=
  ⟨Digest.of .objectFile ⟨#[1]⟩, Digest.of .objectFile ⟨#[2]⟩,
    [Digest.of .linkInput ⟨#[1]⟩, Digest.of .linkInput ⟨#[2]⟩], Digest.of .executable answerImage⟩

/-- The verifier's inputs of the test LLVM build of `run` for `target`, against the root manifest
`manifest`: the run's route and input, the test environment and the native digests. -/
def llvmInputs {p : Interfaces.Profile} (run : Run p) (target : Backend.LCB.Target)
    (manifest : Option ByteArray := none) : Evidence.Replay.LLVMBuildInputs :=
  ⟨ConcreteSpec.StageInterface.slice0, run.route, target, run.input, manifest, testEnv, llvmNative⟩

/-- The verifier read the test LLVM build. -/
theorem llvmInputs_reads {p : Interfaces.Profile} (run : Run p) (target : Backend.LCB.Target)
    (manifest : Option ByteArray) :
    Evidence.Replay.ReadsLLVMBuild (llvmInputs run target manifest) registeredLLVMBuild answerImage := by
  have first : Digest.sha .linkInput ⟨#[1]⟩ = some (Digest.of .linkInput ⟨#[1]⟩) := Digest.sha_of _
  have second : Digest.sha .linkInput ⟨#[2]⟩ = some (Digest.of .linkInput ⟨#[2]⟩) := Digest.sha_of _
  refine ⟨Digest.sha_of _, Digest.sha_of _, ?_, Digest.sha_of _⟩
  simp only [registeredLLVMBuild, llvmInputs, llvmNative, List.mapM_cons, List.mapM_nil, first, second]
  rfl

/-- The pins of the tools `tools`, each with the producer's digest (list-form SHA-256) of the binary
the test resolver resolves, or `none` where SHA-256 refuses one. -/
def pinsOf (tools : List ToolInvocation) : Option (List PinnedInvocation) :=
  tools.mapM fun pin => (Digest.shaList .tool pin.tool.toUTF8.data.toList).map (⟨pin, ·⟩)

/-- The pins `pinsOf` records pass the pin check against the test resolver. -/
theorem pinsOf_match : ∀ {tools : List ToolInvocation} {pins : List PinnedInvocation},
    pinsOf tools = some pins →
    pins.map (·.invocation) = tools ∧
      ∀ pin ∈ pins, ∃ bytes, testResolve pin.invocation = some bytes ∧ Digest.sha .tool bytes = some pin.binary
  | [], pins, h => by
    simp only [pinsOf, List.mapM_nil, pure, Option.some.injEq] at h
    subst h
    exact ⟨rfl, fun _ member => absurd member List.not_mem_nil⟩
  | tool :: tools, pins, h => by
    simp only [pinsOf, List.mapM_cons, bind, Option.bind_eq_some_iff, pure, Option.map_eq_some_iff,
      Option.some.injEq] at h
    obtain ⟨pin, ⟨binary, hbinary, rfl⟩, rest, hrest, rfl⟩ := h
    obtain ⟨names, resolved⟩ := pinsOf_match hrest
    refine ⟨by simp only [List.map_cons, names], ?_⟩
    intro pin member
    rcases List.mem_cons.mp member with rfl | member
    · exact ⟨tool.tool.toUTF8, rfl, Digest.shaList_bytes .tool _ ▸ hbinary⟩
    · exact resolved pin member

/-- The shape of an LLVM certificate of a test build on `route` (`llvmCertificateOf_spec`). -/
abbrev llvmShape (native : Profile) (route : Interfaces.Route) (id : BuildIdentity) (bir : Digest .bir)
    (inputs : LLVMInputs) (pins : List PinnedInvocation) (stack : Nat) : PreLinkCertificate :=
  ⟨id, native, .llvm, bir, .llvm inputs, llvmNative.linkInputs, pins, [], testClaim .llvm route, stack⟩

/-- **The LLVM certificate of the test build of `run`** at the native profile `native`: the
producer's (`Evidence.Produce.llvmCertificate`) on the verifier's inputs of the run, of the run's
carriers, with the claim the registration records for the run's route and the profile's pins
(`pinsOf`). As for `lcbCertificateOf`, the claim is derived from the run. -/
def llvmCertificateOf (native : Profile) (run : Run (Premises.RegistryLLVMProfile native))
    (manifest : Option ByteArray := none) : Option PreLinkCertificate := do
  let pins ← pinsOf native.tools
  Evidence.Produce.llvmCertificate (llvmInputs run native.target manifest) (testClaim .llvm run.route) native pins
    run.carriers.bir run.carriers.output run.fields

/-- What the LLVM certificate of the test build records (`Evidence.Produce.llvmCertificate_spec`). -/
theorem llvmCertificateOf_spec {native : Profile} {run : Run (Premises.RegistryLLVMProfile native)}
    {manifest : Option ByteArray} {c : PreLinkCertificate} (certified : llvmCertificateOf native run manifest = some c) :
    ∃ work stack id birDigest inputs pins, pinsOf native.tools = some pins ∧
      manifestSelection manifest = some (id.manifest, id.languageRules, work, stack) ∧
      Evidence.Replay.IdentityChecks testEnv run.input id ∧
      Digest.shaList .bir (Evidence.Wire.Canonical.encode run.carriers.bir) = some birDigest ∧
      Evidence.Replay.LLVMInputsAt (llvmInputs run native.target manifest) (testClaim .llvm run.route)
        run.carriers.output (.llvm inputs) ∧
      c = llvmShape native run.route id birDigest inputs pins stack := by
  simp only [llvmCertificateOf, bind, Option.bind_eq_some_iff] at certified
  obtain ⟨pins, hpins, produced⟩ := certified
  obtain ⟨work, stack, id, birDigest, inputs, selected, identity, hbir, hinputs, rfl⟩ :=
    Evidence.Produce.llvmCertificate_spec produced
  rw [run.fields_none]
  exact ⟨work, stack, id, birDigest, inputs, pins, hpins, selected, identity, hbir, hinputs, rfl⟩

/-- What the checks recompute of an LLVM certificate of the test build, named by its shape: the BIR
digest and the two module digests are `Digest.sha` of the run's carrier and modules, the object
digests are the native ones, and the pins pass the pin check. -/
theorem llvmShape_sha {native : Profile} {run : Run (Premises.RegistryLLVMProfile native)}
    {manifest : Option ByteArray} {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat}
    {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run manifest = some (llvmShape native run.route id b inputs pins stack)) :
    Digest.sha .bir (payload run.carriers.bir) = some b ∧
      Digest.sha .llvmModule (run.carriers.output.bytesAt .component) = some inputs.componentModule ∧
      Digest.sha .llvmModule (run.carriers.output.bytesAt .launcher) = some inputs.launcherModule ∧
      inputs.componentObject = llvmNative.componentObject ∧ inputs.launcherObject = llvmNative.launcherObject ∧
      pinsOf native.tools = some pins := by
  obtain ⟨-, stack', id', b', inputs', pins', hpins, -, -, hbir, hinputs, same⟩ := llvmCertificateOf_spec certified
  simp only [llvmShape, PreLinkCertificate.mk.injEq, BackendInputs.llvm.injEq, true_and] at same
  obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := same
  obtain ⟨component, launcher, -, componentObject, launcherObject⟩ := hinputs
  exact ⟨Digest.shaList_eq .bir _ ▸ hbir, Digest.shaList_bytes .llvmModule _ ▸ component,
    Digest.shaList_bytes .llvmModule _ ▸ launcher, componentObject, launcherObject, hpins⟩

open Interfaces in
/-- **Positive LLVM pre-link witness at the registered boundary.** For every native profile whose
image stack budget is the production one, every successful registered run on the LLVM profile it
selects and every project manifest that selects the profile's SSA work limit, the producer's certificate of the run passes the LLVM pre-link checks
against the test context at the selection of the run's route: the identity, project, lowering path,
BIR digest, LLVM inputs, link inputs, run, claim and recorded stack budget from the producer's records
(`Evidence.Replay.registryLLVMPreLinkChecks_of`, `llvmCertificateOf_spec`). -/
theorem llvmChecksAt (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {manifest : Option ByteArray} (work : (manifestSelection manifest).map (·.2.2.1) = some native.maxSSAWork)
    (stackFixed : native.maxImageStackBytes = Driver.productionImageStackBytes) {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run manifest = some (llvmShape native run.route id b inputs pins stack)) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input manifest
      (llvmShape native run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild := by
  obtain ⟨w, stack', id', b', inputs', pins', hpins, selected, identity, hbir, hinputs, same⟩ :=
    llvmCertificateOf_spec certified
  simp only [llvmShape, PreLinkCertificate.mk.injEq, BackendInputs.llvm.injEq, true_and] at same
  obtain ⟨rfl, rfl, rfl, rfl, rfl⟩ := same
  have project : ProjectMatches manifest id.manifest id.languageRules native.maxSSAWork stack := by
    simp only [selected, Option.map_some, Option.some.injEq] at work
    rw [← work]
    exact selected
  exact Evidence.Replay.registryLLVMPreLinkChecks_of (i := llvmInputs run native.target manifest)
    (c := llvmShape native run.route id b inputs pins stack) (sel := testSelection .llvm run.route) rfl identity project
    stackFixed rfl hbir hinputs rfl ⟨run.carriers, run.ran, rfl, rfl⟩ rfl testEnv_identity
    (llvmInputs_reads run native.target manifest) (pinsOf_match hpins)

/-- A registered LLVM run of `input` on `route` at the native profile `profile` that the kernel
evaluates (`Run.eval`), with the producer's certificate of it against `manifest`: nothing is assumed
of the run or of a digest. -/
theorem llvmCertified_of_eval {profile : Profile} {route : Interfaces.Route} {input : Stages.Input}
    {manifest : Option ByteArray}
    (h : (Run.eval (Premises.RegistryLLVMProfile profile) route input).map
      (fun run => (llvmCertificateOf profile run manifest).isSome) = some true) :
    ∃ (run : Run (Premises.RegistryLLVMProfile profile)) (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs)
      (pins : List PinnedInvocation) (stack : Nat), run.route = route ∧
      run.input = input ∧ llvmCertificateOf profile run manifest = some (llvmShape profile run.route id b inputs pins stack) := by
  obtain ⟨run, route, input, produced⟩ := run_of_eval h
  obtain ⟨cert, certified⟩ := Option.isSome_iff_exists.mp produced
  obtain ⟨-, stack, id, b, inputs, pins, -, -, -, -, -, rfl⟩ := llvmCertificateOf_spec certified
  exact ⟨run, id, b, inputs, pins, stack, route, input, certified⟩

/-! ### Refusal fixtures

The refusal certificate of a test build is the producer's (`Evidence.Produce.refusalRecord`) on the
verifier's inputs, the test environment among them, at the stage and refusal it is given. -/

/-- The verifier's inputs of a refusal of `input` against `manifest`, for `backend` and `target`. -/
def refusalInputs (input : Stages.Input) (manifest : Option ByteArray := none)
    (backend : Interfaces.BackendKind := .llvm) (target : Backend.LCB.Target := .x86_64Linux) :
    Evidence.Replay.RefusalBuildInputs :=
  ⟨backend, target, input, manifest, testEnv, none⟩

/-- **The refusal certificate of the test build**: the producer's (`Evidence.Produce.refusalRecord`)
of `refusal` at `stage`. -/
def refusalOf (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal)
    (manifest : Option ByteArray := none) (backend : Interfaces.BackendKind := .llvm)
    (target : Backend.LCB.Target := .x86_64Linux) : Option RefusalCertificate :=
  Evidence.Produce.refusalRecord (refusalInputs input manifest backend target) stage refusal

/-- What a refusal certificate of the test build records (`Evidence.Produce.refusalRecord_spec`). -/
theorem refusalOf_spec {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    {manifest : Option ByteArray} {backend : Interfaces.BackendKind} {target : Backend.LCB.Target}
    {c : RefusalCertificate} (produced : refusalOf input stage refusal manifest backend target = some c) :
    ∃ work stack, manifestSelection manifest = some (c.identity.manifest, c.identity.languageRules, work, stack) ∧
      c.stage = stage ∧ c.refusal = refusal ∧ c.schemaVersion = Evidence.Records.format ∧
      Evidence.Replay.IdentityChecks testEnv input c.identity ∧
      ∃ d, c.evidenceGraph = Evidence.Replay.refusalGraph d := by
  obtain ⟨m, rules, w, stack, selected, stage, refusal, hm, hrules, version, identity, d, -, graph⟩ :=
    Evidence.Produce.refusalRecord_spec produced
  subst hm hrules
  exact ⟨w, stack, selected, stage, refusal, version, identity, d, graph⟩

/-- The manifest selects the SSA work limit and the `[policy] max-stack-bytes` budget a target or
stack-policy stage records, at a profile whose image stack budget is the production one; a shared stage records
none. -/
def SelectsLimit (manifest : Option ByteArray) : RefusalStage → Prop
  | .shared => True
  | .target profile _ stack | .stack profile _ stack =>
    (manifestSelection manifest).map (·.2.2) = some (profile.maxSSAWork, stack) ∧
      profile.maxImageStackBytes = Driver.productionImageStackBytes

/-- A manifest selection binds every stage whose limits it selects. -/
theorem stageProject {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {work stack : Nat}
    (selected : manifestSelection manifest = some (identity, version, work, stack)) :
    ∀ {stage : RefusalStage}, SelectsLimit manifest stage → stage.ProjectMatches manifest identity version
  | .shared, _ => by
    change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = some (identity, version)
    rw [selected]; rfl
  | .target profile _ policy, ⟨limit, stackFixed⟩ | .stack profile _ policy, ⟨limit, stackFixed⟩ => by
    refine ⟨?_, stackFixed⟩
    change manifestSelection manifest = some (identity, version, profile.maxSSAWork, policy)
    simp only [selected, Option.map_some, Option.some.injEq, Prod.mk.injEq] at limit
    obtain ⟨rfl, rfl⟩ := limit
    exact selected

/-- **Positive refusal witness at the registered boundary.** A refusal that replays at a stage,
against a project manifest that selects the stage's SSA work limit, gives refusal certificates of
the test build that pass the registered refusal checks (`Evidence.Replay.registryRefusalChecks_of`,
from the producer's records). -/
theorem refusalChecksAt (input : Stages.Input) {manifest : Option ByteArray} {stage : RefusalStage}
    {refusal : Refusal} {backend : Interfaces.BackendKind} {target : Backend.LCB.Target} {c : RefusalCertificate}
    (produced : refusalOf input stage refusal manifest backend target = some c)
    (replayed : RegistryRefusalAt input manifest none stage refusal) (limit : SelectsLimit manifest stage) :
    RegistryRefusalChecks testEvidenceReader.evidence testContext input manifest none c := by
  obtain ⟨_, _, selected, rfl, rfl, version, identity, d, graph⟩ := refusalOf_spec produced
  exact Evidence.Replay.registryRefusalChecks_of (i := refusalInputs input manifest backend target) version
    identity graph (stageProject selected limit) replayed testEnv_identity trivial

/-! ### Profiles

The LLVM production profile of `concrete build --backend llvm` on x86_64 Linux and its variants,
with the native profiles that select them. At the zero-slot profile the registered target phase
refuses `return 20 + 22` at BIR construction (`answerNoSlot`): it needs one frame slot. -/

/-- The LLVM production profile of `concrete build --backend llvm` on x86_64 Linux. -/
abbrev llvmProduction : Interfaces.Profile :=
  Driver.productionProfile .llvm .x86_64Linux Driver.productionSSAWork

/-- That profile with a BIR frame-slot bound of zero. -/
abbrev llvmNoSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
abbrev llvmOneSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 1 }

/-- The LCB production profile with a BIR frame-slot bound of zero. -/
abbrev lcbNoSlot : Interfaces.Profile :=
  { Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork with maxBIRSlots := 0 }

abbrev slotRefusal : Refusal := .backendResource "LLVM" "BIR slots" 1 0

/-- At the zero-slot LLVM profile the registered target phase refuses `return 20 + 22` at BIR
construction with the LLVM slot refusal. -/
theorem answerNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal llvmNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- A target phase that refuses at `profile` leaves the checked route there without carriers. -/
theorem no_carriers_of_refusal {profile : Interfaces.Profile} {input : Stages.Input}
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
abbrev nativeProduction : Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
    sampleProfile.tools⟩

/-- That profile with a BIR frame-slot bound of zero. -/
abbrev nativeNoSlot : Profile := { nativeProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
abbrev nativeOneSlot : Profile := { nativeProduction with maxBIRSlots := 1 }

/-- That profile targeting aarch64 macOS. -/
abbrev nativeMacos : Profile := { nativeProduction with target := .aarch64Macos }

example : Premises.RegistryLLVMProfile nativeProduction = llvmProduction := rfl
example : Premises.RegistryLLVMProfile nativeNoSlot = llvmNoSlot := rfl
example : Premises.RegistryLLVMProfile nativeOneSlot = llvmOneSlot := rfl

/-- The native and LLVM production profiles at the raised limit. -/
abbrev nativeRaised : Profile := { nativeProduction with maxSSAWork := Driver.productionSSAWork + 1 }
abbrev llvmRaised : Interfaces.Profile := { llvmProduction with maxSSAWork := Driver.productionSSAWork + 1 }

example : Premises.RegistryLLVMProfile nativeRaised = llvmRaised := rfl

/-! ### Manifests

The root manifests of the project-binding controls and what the resolver selects for each. -/

open Driver.Project (ManifestIdentity) in
/-- The identity a test certificate records for `manifest` (`ManifestIdentity.of?`). -/
def recorded (manifest : Option ByteArray) : ManifestIdentity :=
  (ManifestIdentity.of? manifest).getD .absent

/-- A manifest whose bytes decode to the supported version, the SSA work limit `ticks` and the
`[policy] max-stack-bytes` budget `stack`, and whose digest SHA-256 computes, binds its identity,
the supported version and the effective limit and budget, through the resolver
(`Driver.Project.resolve_ok`). Controls evaluate the decoding (`cbv`) and the digest
(`decide +kernel`) apart. -/
theorem projectMatches_of {bytes : ByteArray} {ticks stack : Option Nat}
    (decodes : (Driver.Project.decodeManifest bytes).toOption.map
      (fun d => (d.1, d.2.ssaWorkTicks, d.2.maxStackBytes)) =
        some (ConcreteSpec.Project.supportedLanguage, ticks, stack))
    (hashed : (Driver.Project.ManifestIdentity.of? (some bytes)).isSome = true) :
    ProjectMatches (some bytes) (recorded (some bytes)) ConcreteSpec.Project.supportedLanguage
      (ticks.getD Driver.productionSSAWork) (stack.getD Driver.productionImageStackBytes) := by
  cases decoded : Driver.Project.decodeManifest bytes with
  | error _ => simp [decoded, Except.toOption] at decodes
  | ok d =>
    obtain ⟨version, settings⟩ := d
    simp only [decoded, Except.toOption, Option.map_some, Option.some.injEq, Prod.mk.injEq] at decodes
    obtain ⟨rfl, ticksEq, stackEq⟩ := decodes
    obtain ⟨identity, hash⟩ := Option.isSome_iff_exists.mp hashed
    unfold ProjectMatches manifestSelection recorded
    rw [Driver.Project.resolve_ok decoded hash, hash]
    simp [Except.toOption, Driver.ssaWorkOf, Driver.imageStackBytesOf, ticksEq, stackEq]

/-- A pinned root manifest whose remaining text is `rest`. -/
def pinned (rest : String) : Option ByteArray :=
  some ("language-rules-version = \"0.1\"\n" ++ rest).toUTF8

/-- The root manifest that raises the SSA work limit one tick above the default. -/
def raisedManifest : Option ByteArray := pinned "[budgets]\nssa-work-ticks = 64000001\n"

theorem raisedManifest_project :
    ProjectMatches raisedManifest (recorded raisedManifest) ConcreteSpec.Project.supportedLanguage
      (Driver.productionSSAWork + 1) :=
  projectMatches_of (ticks := some (Driver.productionSSAWork + 1)) (stack := none) (by cbv) (by decide +kernel)

/-- The raising manifest without its pin. -/
def unpinnedRaised : Option ByteArray := some "[budgets]\nssa-work-ticks = 64000001\n".toUTF8

/-- The raising manifest pinning the unsupported version 0.2. -/
def unsupportedRaised : Option ByteArray :=
  some "language-rules-version = \"0.2\"\n[budgets]\nssa-work-ticks = 64000001\n".toUTF8

/-- The root manifest whose `[policy] max-stack-bytes` budget is 4096 bytes, at the default SSA work
limit. -/
def customStackManifest : Option ByteArray := pinned "[policy]\nmax-stack-bytes = 4096\n"

theorem customStackManifest_project :
    ProjectMatches customStackManifest (recorded customStackManifest)
      ConcreteSpec.Project.supportedLanguage Driver.productionSSAWork 4096 :=
  projectMatches_of (ticks := none) (stack := some 4096) (by cbv) (by decide +kernel)

theorem unpinnedRaised_refused : manifestSelection unpinnedRaised = none := by cbv
theorem unsupportedRaised_refused : manifestSelection unsupportedRaised = none := by cbv

/-- The pin-only manifest and its whitespace-only variant. -/
def pinnedOnly : Option ByteArray := pinned ""
def spacedOnly : Option ByteArray := some "language-rules-version = \"0.1\" \n".toUTF8

theorem pinnedOnly_project :
    ProjectMatches pinnedOnly (recorded pinnedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)

theorem spacedOnly_project :
    ProjectMatches spacedOnly (recorded spacedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)

/-- The pin-only manifest with only its pin changed: removed (the empty manifest), or requesting
the unsupported version 0.2. Read past the pin gate, both would select the default limit, so the
pin gate alone refuses them. -/
def unpinnedOnly : Option ByteArray := some "".toUTF8
def unsupportedOnly : Option ByteArray := some "language-rules-version = \"0.2\"\n".toUTF8

theorem unpinnedOnly_refused : manifestSelection unpinnedOnly = none := by cbv
theorem unsupportedOnly_refused : manifestSelection unsupportedOnly = none := by cbv

/-- The two manifests' identities differ from each other and from the absent marker. -/
theorem pinnedOnly_ne_spaced : recorded pinnedOnly ≠ recorded spacedOnly := by decide +kernel
theorem pinnedOnly_ne_absent : recorded pinnedOnly ≠ .absent := by decide +kernel

/-- Thirty-two zero bytes recorded in place of the pin-only manifest's digest. -/
def tamperedDigest : Driver.Project.ManifestIdentity :=
  .present ⟨⟨Array.replicate 32 0⟩, rfl⟩

theorem pinnedOnly_ne_tampered : recorded pinnedOnly ≠ tamperedDigest := by decide +kernel

/-- Recorded selections that differ in the SSA work limit differ. -/
theorem limit_ne {identity identity' : Driver.Project.ManifestIdentity}
    {version version' : ConcreteSpec.Project.LanguageRulesVersion} {limit limit' stack stack' : Nat}
    (differ : limit ≠ limit') : (identity, version, limit, stack) ≠ (identity', version', limit', stack') :=
  fun same => differ (congrArg (·.2.2.1) same)

/-- Recorded selections that differ in the `[policy] max-stack-bytes` budget differ. -/
theorem stack_ne {identity identity' : Driver.Project.ManifestIdentity}
    {version version' : ConcreteSpec.Project.LanguageRulesVersion} {limit limit' stack stack' : Nat}
    (differ : stack ≠ stack') : (identity, version, limit, stack) ≠ (identity', version', limit', stack') :=
  fun same => differ (congrArg (·.2.2.2) same)

end Concrete.Certificate.Controls
