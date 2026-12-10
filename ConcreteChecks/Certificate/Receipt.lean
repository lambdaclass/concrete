import Concrete.Certificate
import Concrete.BIR.Text

/-!
# Certificate controls: Receipt

Controls of `Concrete.Certificate` at the registered evidence boundary: fact derivation and
revocation, image dependencies, the content-sensitive test codec and claim registration that the
other `ConcreteChecks.Certificate` modules share, tool pins and handoffs, executable notes, the
receipt evidence graph, and the receipt envelope controls, each changing one field of the
registered receipt or its certificate.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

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

def testEvidence : Digest .evidence := ⟨ByteArray.empty⟩

/-- The eight big-endian bytes of `n` mod 2^64. -/
def natBytes (n : Nat) : ByteArray :=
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
def trapTableBytes (sites : Interfaces.TrapTable) : ByteArray :=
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
def program {profile : Interfaces.Profile} (bir : RegistryBIR profile) : ByteArray :=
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
def testCodec : Codec where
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
def testClaimCodec : ClaimCodec ConcreteSpec.StageInterface.slice0 :=
  ⟨testCodec, fun b => trapTableBytes b.sites ++ (TestBIRBytes.program b ++ (BIR.birText b).toUTF8)⟩

-- Equation-lemma owner (ISS-0085): `ConcreteChecks.Certificate.Carriers` unfolds it.
#guard_msgs (drop info) in #print axioms testClaimCodec.eq_1

/-- The test claim registration: the Slice 0 claims over the test claim codec. -/
def testClaims : ClaimRegistry := slice0Claims testClaimCodec

/-- The checked Slice 0 key of `backend`. -/
abbrev checkedKey (backend : Interfaces.BackendKind) : Driver.InstanceKey :=
  ⟨ConcreteSpec.StageInterface.slice0, backend, .checked⟩

/-- The claim a checked Slice 0 build of `backend` records under the test codec. -/
abbrev testClaim (backend : Interfaces.BackendKind) : Driver.ClaimId :=
  Driver.slice0Claim testCodec.version (checkedKey backend)

/-- The test selection of the checked Slice 0 instance of `backend`. -/
def testSelection (backend : Interfaces.BackendKind) {p : Driver.ProfileFor backend} :
    ClaimSelection (checkedKey backend) p :=
  ⟨Driver.slice0Instance backend .checked, testClaim backend, testClaimCodec⟩

def testContext : ReplayContext :=
  ⟨"test compiler".toUTF8, "test spec".toUTF8, testResolve, [], []⟩

def testPreLink : PreLinkCertificate :=
  ⟨1, ⟨⟨answerInput.source⟩, ⟨testContext.compiler⟩, ⟨testContext.spec⟩, answerInput.path,
      ConcreteSpec.Project.supportedLanguage, .absent⟩,
    sampleProfile, .llvm, ⟨ByteArray.empty⟩,
    .llvm ⟨⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩, testEvidence, ⟨ByteArray.empty⟩, ⟨ByteArray.empty⟩⟩,
    [], sampleProfile.tools.map (fun pin => ⟨pin, ⟨pin.tool.toUTF8⟩⟩),
    [⟨0, .frontend, .kernelChecked testEvidence, []⟩,
     ⟨1, .bir, .kernelChecked testEvidence, [0]⟩,
     ⟨2, .llvmPrint, .kernelChecked testEvidence, [1]⟩,
     ⟨3, .toolHandoffs, .driverAttested, [2]⟩],
    testClaim .llvm,
    Driver.productionImageStackBytes⟩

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
def registeredBuild 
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

def testNoteFormat (linked : ByteArray) : NoteFormat where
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
def receiptContext : ReplayContext :=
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
def registeredCertificate {profile : Interfaces.Profile} (input : Stages.Input)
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
  let graph := conditionalGraph [0, 4, 5, 6, 7, 8, 9, 10, 11]
  ⟨testCodec.version, testCodec.hash .executable build.image, none, c,
    testCodec.hash .preLinkCertificate (testCodec.certificate c),
    .imageValidated .conditionalStack testEvidence, graph,
    factsFromEvidence (c.evidenceGraph ++ graph),
    ImageClaim.openPremises c.loweringPath .conditionalStack,
    receiptContext.executionTrust, receiptContext.commands⟩

/-- The receipt of the registered build of `input`'s run, its certificate recording the manifest
identity `manifest` (single-file mode's absent manifest unless given). -/
abbrev receiptOf (input : Stages.Input)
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
binding too (single-file mode: `projectMatches_standalone`). -/
theorem registeredReceiptChecks (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage
      sampleProfile.maxSSAWork sampleProfile.maxImageStackBytes) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools (testNoteFormat answerImage) input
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
    registeredToolsMatch .checked erased.symm assembled, ⟨rfl, rfl⟩, ?_, ⟨c, ran, rfl, rfl⟩,
    project, rfl, rfl⟩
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
abbrev checksOf (input : Stages.Input)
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
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly) :
    SelectedReceiptChecks testClaims .checked receiptContext testTools (testNoteFormat answerImage)
      input none (receiptOf input c.bir c.output assembly) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  ⟨testSelection .lcb, rfl, registeredReceiptChecks input ran assembled projectMatches_standalone⟩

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
abbrev withCertificate (input : Stages.Input)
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
theorem append_byte_ne (bytes : ByteArray) : bytes ++ ⟨#[0]⟩ ≠ bytes := by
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

end ConcreteChecks.Certificate
