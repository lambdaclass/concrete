import ConcreteChecks.Certificate.Fixtures

/-!
# Controls of the evidence checks: LCB receipts (R-0743 step 7d.4)

The positive and negative controls of the registered checks of `Concrete.Certificate`
(`RegistryReceiptChecks`, `RegistryLLVMPreLinkChecks`, `RegistryRefusalChecks` and their parts),
beside the producer (`Concrete.Evidence.Produce`), which the checks module cannot import. This
module holds the evidence-graph controls, the LCB receipt controls and the driver-attested replay
controls. The carrier substitutions are in `ConcreteChecks.Certificate.Substitution`, the LLVM
pre-link controls in `ConcreteChecks.Certificate.LLVM`, the refusal controls in
`ConcreteChecks.Certificate.Refusal` and the manifest resolution controls in
`ConcreteChecks.Certificate.Manifest` and its siblings, all over the test builds of
`ConcreteChecks.Certificate.Fixtures`; the split keeps each module's kernel evaluations within the
build budget. `ConcreteChecks.Certificate` imports every one of them.

**Records.** Every certificate, receipt and refusal certificate a control checks is the producer's
(`Evidence.Produce.lcbCertificate`, `Evidence.Produce.llvmCertificate`, `Evidence.Produce.receipt`,
`Evidence.Produce.refusalRecord`) on the verifier's inputs of a test build, taken in the form a
producer's completeness theorem takes it (`certified : lcbCertificateOf run … = some c`, of a registered
run `run : LCBRun`, whose route names the claim), or that
record with one field changed. A changed LCB certificate's receipt is again the producer's
(`receiptFor`), so its certificate digest is recomputed after the change. On the LCB path the
controls layer on the producer's certificate the evidence the Slice 0 producer never records: a
certificate evidence graph, an image-validation binding with its graph and, for the note controls,
the expected note's digest. The checked term refuses the first two (`Evidence.Replay.Attested`)
and checks a recorded note's digest (`Evidence.Replay.NoteDigestChecks`); the producer's own
records are controlled through it in
`ConcreteChecks.Evidence.Replay`, `ConcreteChecks.Evidence.ReplayLLVM` and
`ConcreteChecks.Evidence.ReplayRefusal`.

**Digests.** No control takes a digest equation from its caller. A positive witness reads every
digest equation it needs off the producer's specifications (`lcbCertificateOf_spec`,
`receiptFor_spec`, `llvmCertificateOf_spec`, `refusalOf_spec`); its closed instances on registered
runs evaluate the run and the producer in the kernel (`decide +kernel`), so none is vacuous. A
negative control does one of three things. It records a digest other than the producer's
(quantified: any `x` other than the producer's), which the checks refuse because they recompute
the producer's. Or it records the producer's digest of another registered run's carrier (from that
run's producer certificate), and concludes `Sha256Collision` (`Digest.sha_ne`): it passes only if
SHA-256 collides, which is what `P_digest_binding` names. Or it changes a field the checks compare
with something other than a digest (a format, a path, a profile, a recorded manifest identity,
version or `[policy] max-stack-bytes` budget), alone.
-/

namespace Concrete.Certificate

open ImageTheorem
open ImageTheorem.Sanity
open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)
open Controls

/-! ### Evidence graphs -/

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
  unfold EvidenceNode.fact at found
  split at found <;> cases found <;> simp

example : (.external .imageStack : Obligation) ∈
    ImageDependencies .llvm (.imageValidated .conditionalStack testEvidence) := by decide

example : (.external .imageStack : Obligation) ∉
    ImageDependencies .llvm (.imageValidated .provedStack testEvidence) := by decide

example : .toolHandoffs ∉
    ImageDependencies .llvm (.imageValidated .provedStack testEvidence) := by decide

/-! ### LCB receipts

Every LCB receipt below is the producer's receipt (`receiptFor`) of the producer's certificate of
the test build (`lcbCertificateOf`), or of that certificate with one field changed. -/

/-- The stack premise is present and the only omitted dependency is its edge: the receipt graph
check refuses. -/
example (id : BuildIdentity) (bir : Digest .bir) (inputs : LCBInputs) (stack : Nat) (cd : Digest .preLinkCertificate) :
    ¬ ReceiptGraphChecks (validatedWith [0, 4, 5, 6, 7, 8, 9, 10, 11, 12]
      (Evidence.Produce.receiptOf receiptEnv lcbNative.executable (lcbShape .checked id bir inputs stack) cd)) := by
  intro valid
  obtain ⟨_, _, _, _, _, _, deps, _⟩ := valid
  have missing : 13 ∈ ([0, 4, 5, 6, 7, 8, 9, 10, 11, 12] : List Nat) :=
    (deps ⟨14, .finalImage, .compilerChecked testEvidence, [0, 4, 5, 6, 7, 8, 9, 10, 11, 12]⟩
      (by simp [validatedWith, conditionalGraph, testOpenNodes_eq]) rfl
      ⟨13, .external .imageStack, .openPremise ExternalPremise.imageStack.name, []⟩
      (by simp [validatedWith, conditionalGraph, testOpenNodes_eq])).mpr
      (show _ ∈ ImageDependencies (lcbPath sampleProfile.target) (.imageValidated .conditionalStack testEvidence)
        by decide)
  exact (by decide : 13 ∉ ([0, 4, 5, 6, 7, 8, 9, 10, 11, 12] : List Nat)) missing

private def substitutedBinary : ByteArray := "different executable".toUTF8

private def substitutedContext : ReplayContext :=
  { testContext with resolve := fun _ => some substitutedBinary }

open Interfaces in
/-- Substituting the resolver and the recorded tool digests together still satisfies the pin check,
but the original handoff cannot attest the substituted binaries, for every LCB certificate of the
test build of every route and every registered output and build. -/
example (route : Route) (id : BuildIdentity) (bir : Digest .bir) (inputs : LCBInputs) (stack : Nat)
    (output : LCBInput lcbSample) (build : Premises.RegistryLCBBuild) :
    let substituted : PreLinkCertificate := { lcbShape route id bir inputs stack with
      tools := sampleProfile.tools.map fun pin => ⟨pin, Digest.of .tool substitutedBinary⟩ }
    ToolPinsMatch substitutedContext substituted ∧
      ¬ PreLinkToolsMatch substitutedContext testTools substituted output build := by
  intro substituted
  refine ⟨⟨rfl, ?_⟩, ?_⟩
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨substitutedBinary, rfl, Digest.sha_of _⟩
  · rintro ⟨_, _, _, _, _, ⟨pin, binary, _, resolved, attested, isRuntime, _⟩, _⟩
    have sameBinary : substitutedBinary = pin.tool.toUTF8 :=
      (Option.some.inj resolved).trans attested
    subst isRuntime
    exact (by decide : substitutedBinary ≠ "test-qbe".toUTF8) sameBinary

/-- The receipt with its expected note's digest (`ExpectedNote.digest`, which every expected note
has), as a build that inserts the note records it. -/
private def noted (r : Receipt) : Receipt :=
  { r with note := some (ExpectedNote.digest r.certificate r.certificateDigest .lcb) }

/-- The expected note's bytes of receipt `r`. -/
private abbrev noteBytes (r : Receipt) : ByteArray := payload (ExpectedNote r.certificate r.certificateDigest .lcb)

/-- **Positive note control.** For every LCB certificate of the test build, the producer's receipt
of it, recording its expected note's digest, matches the note inserted into the build's linked
image: the digest is the one the checks recompute, with no digest equation taken. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    let build := registeredBuild run.carriers.output assembly
    NoteMatches (testNoteFormat build.image) (noted r).certificate (noted r).certificateDigest .lcb build.image
      (build.image ++ noteBytes r) (noted r).note :=
  ⟨ExpectedNote.noteDigest _ _ _, rfl, rfl⟩

/-- The digest of another note (the same certificate's note for the other backend) does not match
unless SHA-256 collides. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    let build := registeredBuild run.carriers.output assembly
    NoteMatches (testNoteFormat build.image) r.certificate r.certificateDigest .lcb build.image
      (build.image ++ noteBytes r) (some (ExpectedNote.digest r.certificate r.certificateDigest .llvm)) →
      Sha256Collision := by
  intro _ h
  exact Digest.sha_ne (payload_ne_of (·.backend) (fun same => by cases payload_injective same))
    (ExpectedNote.noteDigest _ _ _) h.1

private def wrongImage : ByteArray := ⟨#[43]⟩

/-- Byte strings with different prefixes differ after the same suffix. -/
private theorem append_ne_append {a b : ByteArray} (rest : ByteArray) (differ : a ≠ b) : a ++ rest ≠ b ++ rest :=
  fun same => differ (ByteArray.ext (by
    simpa [ByteArray.data_append] using congrArg (fun x : ByteArray => x.data.toList) same))

/-- The expected note bound to an image other than the build's linked image does not match. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    let build := registeredBuild run.carriers.output assembly
    ¬ NoteMatches (testNoteFormat build.image) (noted r).certificate (noted r).certificateDigest .lcb build.image
      (wrongImage ++ noteBytes r) (noted r).note := by
  intro _ h
  exact append_ne_append _ (by decide : wrongImage ≠ answerImage) h.2.2

open Interfaces in
/-- **Positive receipt replay at the shared selection.** The registered receipt's claim and
profile select the build's instance and the registered codec, and pass the checks. -/
example (run : LCBRun)
    {assembly : String} (assembled : Backend.EmitLCB.assemble run.carriers.output = .ok assembly)
    {cert : PreLinkCertificate} (certified : lcbCertificateOf run assembly = some cert)
    {r : Receipt} (recorded : receiptFor cert = some r) :
    ∃ same : r.certificate.profile = sampleProfile,
      SelectedReceiptChecks testClaims run.route receiptContext testTools (testNoteFormat answerImage)
        run.input none r (same ▸ @id (RegistryBIR (Premises.RegistryLCBProfile sampleProfile)) run.carriers.bir)
        (same ▸ @id (Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) run.carriers.output)
        (registeredBuild run.carriers.output assembly) answerImage := by
  obtain ⟨same, checks⟩ := receiptChecksAt run assembled rfl certified recorded
  obtain ⟨-, stack, id, b, inputs, -, -, -, -, rfl⟩ := lcbCertificateOf_spec certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  refine ⟨same, testSelection .lcb run.route, ?_, checks⟩
  cases run.route <;> rfl

/-! Each envelope control changes one field of the producer's receipt or of its certificate; the
receipt of a changed certificate is the producer's receipt of it (`receiptFor`), so its certificate
digest is the changed certificate's own and the envelope's digest check passes: every other
conjunct of `RegistryReceiptChecks` is the positive witness's, and the control fails only on the
field it changes. A control that records a digest other than the one the producer records for a
payload is refused outright (the check recomputes the producer's); a control that records the
producer's digest of another payload, given symbolically, concludes `Sha256Collision`: it passes
only if SHA-256 collides (`Digest.sha_ne`), which is exactly what `P_digest_binding` names. -/

/-- An executable digest of other bytes than the published executable is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly { r with executable := Digest.of .executable wrongImage } := by
  rintro ⟨_, h⟩
  exact (by decide +kernel :
    Digest.sha .executable answerImage ≠ some (Digest.of .executable wrongImage)) h.1.2.1

/-- A certificate digest other than that of the receipt's certificate is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (recorded : receiptFor c = some r) (x : Digest .preLinkCertificate)
    (other : x ≠ r.certificateDigest) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly { r with certificateDigest := x } := by
  obtain ⟨cd, hcd, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  exact other (Option.some.inj (h.1.2.2.1.symm.trans (Digest.shaList_eq .preLinkCertificate _ ▸ hcd)))

/-- Replay commands other than the context's are refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly { r with replay := [] } := by
  rintro ⟨_, h⟩
  have same : ([] : List ReplayCommand).length = receiptContext.commands.length :=
    congrArg List.length h.1.2.2.2.1
  have len : receiptContext.commands.length = sampleProfile.tools.length := by
    change (List.map _ samplePins).length = _
    rw [List.length_map, samplePins, List.length_map, List.length_attach]
  exact (by decide : (0 : Nat) ≠ sampleProfile.tools.length) (same.trans len)

/-- An execution-trust list other than the context's is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (_certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (_recorded : receiptFor c = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly { r with executionTrust := [] } := by
  rintro ⟨_, h⟩
  exact List.cons_ne_nil _ _ h.1.2.2.2.2.symm

/-- A certificate whose claim records another format is refused by the receipt envelope and by
the certificate's, each on its own (the format is stored once, in the claim). -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    {r : Receipt}
    (recorded : receiptFor { c with claim := { c.claim with format := Evidence.Records.format + 1 } } = some r) :
    ¬ ReceiptEnvelope receiptContext answerImage r ∧
      ¬ PreLinkEnvelope receiptContext run.input r.certificate run.carriers.bir run.carriers.output (registeredBuild run.carriers.output assembly) := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  exact ⟨fun h => Nat.succ_ne_self _ h.1, fun h => Nat.succ_ne_self _ h.1⟩

/-- A certificate naming another source path than the input's is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    {r : Receipt}
    (recorded : receiptFor { c with identity := { c.identity with sourcePath := run.input.path ++ "x" } } = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  have same : run.input.path ++ "x" = run.input.path := h.2.1.2.1.2.1
  have length := congrArg String.length same
  simp [String.length_append] at length

/-- A certificate naming another compiler digest than the context's is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    {r : Receipt}
    (recorded : receiptFor { c with identity := { c.identity with
      compiler := Digest.of .compiler "other compiler".toUTF8 } } = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  exact otherCompiler_ne h.2.1.2.1.2.2.1

/-- A certificate whose lowering path is not the LCB path of its target is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    {r : Receipt} (recorded : receiptFor { c with loweringPath := .llvm } = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  exact (by decide : LoweringPath.llvm ≠ lcbPath sampleProfile.target) h.2.1.2.2.1

/-- A certificate that differs from the producer's only in its BIR digest is refused: the checks
recompute the digest the producer records. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    (x : Digest .bir) (other : x ≠ c.bir) {r : Receipt} (recorded : receiptFor { c with bir := x } = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, hbir, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  exact other (Option.some.inj (h.2.1.2.2.2.1.symm.trans hbir))

/-- A certificate that differs from the producer's only in its runtime-input digest is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    (x : Digest .runtimeInput) (other : lcbChange ({ · with runtimeInput := x }) c ≠ c) {r : Receipt}
    (recorded : receiptFor (lcbChange ({ · with runtimeInput := x }) c) = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -, -, -, -, runtimeInput⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain rfl := Option.some.inj (h.2.1.2.2.2.2.2.2.2.2.2.1.symm.trans runtimeInput)
  exact other rfl

/-- A certificate that differs from the producer's only in its trap-table digest is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    (x : Digest .siteTable) (other : lcbChange ({ · with siteTable := x }) c ≠ c) {r : Receipt}
    (recorded : receiptFor (lcbChange ({ · with siteTable := x }) c) = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -, -, -, sites, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain rfl := Option.some.inj (h.2.1.2.2.2.2.2.2.2.2.1.symm.trans sites)
  exact other rfl

/-- A certificate that differs from the producer's only in its LCB source-function digest is
refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    (x : Digest .lcbFunction) (other : lcbChange ({ · with function := x }) c ≠ c) {r : Receipt}
    (recorded : receiptFor (lcbChange ({ · with function := x }) c) = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -, function, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain rfl := Option.some.inj (h.2.1.2.2.2.2.2.2.1.symm.trans function)
  exact other rfl

/-- A certificate that differs from the producer's only in its LCB job digest is refused. -/
example (run : LCBRun) (assembly : String) {c : PreLinkCertificate}
    (certified : lcbCertificateOf run assembly = some c)
    (x : Digest .lcbJob) (other : lcbChange ({ · with job := x }) c ≠ c) {r : Receipt}
    (recorded : receiptFor (lcbChange ({ · with job := x }) c) = some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨id, b, inputs, stack, rfl, -, -, job, -⟩ := lcbCertificateOf_sha certified
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  rintro ⟨_, h⟩
  obtain rfl := Option.some.inj (h.2.1.2.2.2.2.2.2.2.1.symm.trans job)
  exact other rfl

/-- **The LCB receipt witness, closed.** On the answer program the kernel evaluates the registered
checked run, the in-process assembly of its body, the producer's certificate and the producer's
receipt of it; that receipt passes the registered receipt checks. Nothing is assumed of the run,
the assembly or a digest, so `receiptChecksAt` is not vacuous. -/
example : ∃ run : LCBRun, run.route = .checked ∧ run.input = answerInput ∧
    ∃ assembly cert r, Backend.EmitLCB.assemble run.carriers.output = .ok assembly ∧
      lcbCertificateOf run assembly = some cert ∧ receiptFor cert = some r ∧
      checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨run, route, input, produced⟩ := run_of_eval (profile := lcbSample) (route := .checked) (input := answerInput)
    (test := fun run => match Backend.EmitLCB.assemble run.carriers.output with
      | .ok assembly => ((lcbCertificateOf run assembly).bind receiptFor).isSome
      | .error _ => false)
    (by decide +kernel)
  revert produced
  cases assembled : Backend.EmitLCB.assemble run.carriers.output with
  | error _ => intro h; cases h
  | ok assembly =>
    intro produced
    obtain ⟨r, receipt⟩ := Option.isSome_iff_exists.mp produced
    obtain ⟨cert, certified, recorded⟩ := Option.bind_eq_some_iff.mp receipt
    exact ⟨run, route, input, assembly, cert, r, assembled, certified, recorded,
      receiptChecksAt run assembled rfl certified recorded⟩

/-! #### Project binding of LCB receipts

The producer's certificate records the manifest identity and version that the root manifest it is
given selects (`lcbCertificateOf_spec`). Each control produces the certificate against one manifest
and replays its receipt against another, or changes only the recorded identity, version or profile,
so only `ProjectMatches` (or, for the zero-slot profile, the run) refutes it. -/

/-- The identity, version and `[policy] max-stack-bytes` budget a certificate produced against
`manifest` records are the ones the manifest selects. -/
private theorem selected_identity {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {work policy : Nat}
    (resolved : ProjectMatches manifest identity version work policy) {run : LCBRun} {assembly : String}
    {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (certified : lcbCertificateOf run assembly manifest = some (lcbShape run.route id b inputs stack)) :
    id.manifest = identity ∧ id.languageRules = version ∧ stack = policy := by
  obtain ⟨w, stack', id', b', inputs', selected, -, -, -, same⟩ := lcbCertificateOf_spec certified
  simp only [lcbShape, PreLinkCertificate.mk.injEq, BackendInputs.lcb.injEq, true_and] at same
  obtain ⟨rfl, -, -, rfl⟩ := same
  have same := Option.some.inj (resolved.symm.trans selected)
  exact ⟨(congrArg (·.1) same).symm, (congrArg (·.2.1) same).symm, (congrArg (·.2.2.2) same).symm⟩

/-- **Tampered digest, whitespace-only substitution and project-to-single-file swap (LCB
receipt).** For every BIR carrier and output, the producer's receipt of every registered run's
certificate produced against the pin-only manifest is refused against that manifest once its
recorded identity is the tampered digest, and, unchanged, against the manifest's whitespace-only
variant and in single-file mode. -/
example (run : LCBRun) (assembly : String) {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (certified : lcbCertificateOf run assembly pinnedOnly = some (lcbShape run.route id b inputs stack))
    {r t : Receipt} (recorded : receiptFor (lcbShape run.route id b inputs stack) = some r)
    (tampered : receiptFor { lcbShape run.route id b inputs stack with identity := { id with manifest := tamperedDigest } } =
      some t)
    (bir : RegistryBIR lcbSample) (output : Interfaces.LCBInput lcbSample) :
    ¬ checksOf run.route run.input bir output assembly t pinnedOnly ∧
      ¬ checksOf run.route run.input bir output assembly r spacedOnly ∧
      ¬ checksOf run.route run.input bir output assembly r none := by
  have pinned := (selected_identity pinnedOnly_project certified).1
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  obtain ⟨cd', -, rfl⟩ := receiptFor_spec tampered
  refine ⟨fun ⟨_, h⟩ => ?_, fun ⟨_, h⟩ => ?_, fun ⟨_, h⟩ => ?_⟩
  · exact absurd h.2.2.2.2.2.2.2.1
      (pinnedOnly_project.ne fun same => pinnedOnly_ne_tampered (congrArg Prod.fst same))
  · exact absurd h.2.2.2.2.2.2.2.1
      (spacedOnly_project.ne fun same => pinnedOnly_ne_spaced ((congrArg Prod.fst same).trans pinned).symm)
  · exact absurd h.2.2.2.2.2.2.2.1
      (projectMatches_standalone.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans pinned).symm)

/-- **Recorded limit only (LCB receipt).** The producer's receipt of every registered run's
certificate produced in single-file mode, with only its recorded SSA work limit raised, is refused
in single-file mode for every BIR carrier and output at the profile it then records. -/
example (run : LCBRun) (assembly : String)
    {cert : PreLinkCertificate} (_certified : lcbCertificateOf run assembly = some cert)
    {r : Receipt}
    (recorded : receiptFor { cert with profile := { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 } } =
      some r)
    (bir : RegistryBIR (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb run.route) receiptContext testTools
      (testNoteFormat answerImage) run.input none r bir output (registeredBuild run.carriers.output assembly)
      answerImage := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  exact fun h => projectMatches_standalone.ne (limit_ne (Nat.ne_of_lt (Nat.lt_succ_self _))) h.2.2.2.2.2.2.2.1

/-- **Recorded version only (LCB receipt).** The producer's receipt of every registered run's
certificate produced in single-file mode, which passes there (`receiptChecksAt`), is refused there
once its certificate records version 0.2. -/
example (run : LCBRun) (assembly : String) {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (_certified : lcbCertificateOf run assembly = some (lcbShape run.route id b inputs stack)) {r : Receipt}
    (recorded : receiptFor { lcbShape run.route id b inputs stack with identity := { id with languageRules := ⟨0, 2⟩ } } =
      some r) :
    ¬ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  exact fun ⟨_, h⟩ => projectMatches_standalone.ne
    (fun same => (by decide : ConcreteSpec.Project.supportedLanguage ≠ ⟨0, 2⟩) (congrArg (·.2.1) same))
    h.2.2.2.2.2.2.2.1

/-- The producer's receipt of every registered run's certificate produced against the pin-only
manifest passes against that manifest, at the receipt profile's default limit, which that manifest
selects. -/
example (run : LCBRun)
    {assembly : String} (assembled : Backend.EmitLCB.assemble run.carriers.output = .ok assembly)
    {cert : PreLinkCertificate} (certified : lcbCertificateOf run assembly pinnedOnly = some cert)
    {r : Receipt} (recorded : receiptFor cert = some r) :
    checksOf run.route run.input run.carriers.bir run.carriers.output assembly r pinnedOnly := by
  have selected : manifestSelection pinnedOnly = _ := pinnedOnly_project
  exact receiptChecksAt run assembled (by rw [selected]; rfl) certified recorded

/-- **Missing or unsupported pin (LCB receipt).** That passing receipt, its certificate recording
the identity of the pin-only manifest changed only in its pin (removed, or requesting 0.2), is
refused against the changed manifest for every BIR carrier and output: the resolver refuses both
manifests at the pin gate. -/
example (run : LCBRun) (assembly : String) {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (_certified : lcbCertificateOf run assembly pinnedOnly = some (lcbShape run.route id b inputs stack))
    {r r' : Receipt}
    (unpinned : receiptFor { lcbShape run.route id b inputs stack with identity := { id with manifest := recorded unpinnedOnly } } =
      some r)
    (unsupported : receiptFor
      { lcbShape run.route id b inputs stack with identity := { id with manifest := recorded unsupportedOnly } } = some r')
    (bir : RegistryBIR lcbSample) (output : Interfaces.LCBInput lcbSample) :
    ¬ checksOf run.route run.input bir output assembly r unpinnedOnly ∧
      ¬ checksOf run.route run.input bir output assembly r' unsupportedOnly := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec unpinned
  obtain ⟨cd', -, rfl⟩ := receiptFor_spec unsupported
  exact ⟨fun ⟨_, h⟩ => ProjectMatches.refused unpinnedOnly_refused h.2.2.2.2.2.2.2.1,
    fun ⟨_, h⟩ => ProjectMatches.refused unsupportedOnly_refused h.2.2.2.2.2.2.2.1⟩

/-- **Absence only (LCB receipt).** The producer's receipt of every registered run's certificate
produced in single-file mode, which passes there, is refused against the pin-only manifest, which
selects the same version and limit, for every BIR carrier and output. -/
example (run : LCBRun) (assembly : String) {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (certified : lcbCertificateOf run assembly = some (lcbShape run.route id b inputs stack))
    {r : Receipt} (recorded : receiptFor (lcbShape run.route id b inputs stack) = some r)
    (bir : RegistryBIR lcbSample) (output : Interfaces.LCBInput lcbSample) :
    ¬ checksOf run.route run.input bir output assembly r pinnedOnly := by
  have absent := (selected_identity projectMatches_standalone certified).1
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  exact fun ⟨_, h⟩ => absurd h.2.2.2.2.2.2.2.1
    (pinnedOnly_project.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans absent))

/-! #### `[policy] max-stack-bytes` budget and the production image stack bound (LCB receipt)

As for the LLVM pre-link checks (`ConcreteChecks.Certificate.LLVM`): the receipt checks bind the
recorded `[policy] max-stack-bytes` budget through `ProjectMatches` and require the recorded image
stack bound to be the production allowance whatever the budget
(docs/decisions.md#amendment-2026-12-06-stack-budget). -/

/-- The producer's receipt of every registered run's certificate produced against the custom-stack
manifest passes against that manifest, and that certificate records the manifest's 4096-byte
budget. -/
example (run : LCBRun)
    {assembly : String} (assembled : Backend.EmitLCB.assemble run.carriers.output = .ok assembly)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (certified : lcbCertificateOf run assembly customStackManifest = some (lcbShape run.route id b inputs stack))
    {r : Receipt} (recorded : receiptFor (lcbShape run.route id b inputs stack) = some r) :
    stack = 4096 ∧ checksOf run.route run.input run.carriers.bir run.carriers.output assembly r customStackManifest := by
  have selected : manifestSelection customStackManifest = _ := customStackManifest_project
  exact ⟨(selected_identity customStackManifest_project certified).2.2,
    receiptChecksAt run assembled (by rw [selected]; rfl) certified recorded⟩

/-- **Recorded budget only (LCB receipt).** The producer's receipt of every registered run's
certificate produced in single-file mode, with only its recorded budget changed to 4096 bytes, is
refused in single-file mode; the one produced against the custom-stack manifest, with only its
recorded budget changed to the 8 MiB default, is refused against that manifest; both for every
BIR carrier and output. -/
example (run : LCBRun) (assembly : String)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (_certified : lcbCertificateOf run assembly = some (lcbShape run.route id b inputs stack))
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LCBInputs} {stack' : Nat}
    (_certifiedCustom : lcbCertificateOf run assembly customStackManifest =
      some (lcbShape run.route id' b' inputs' stack'))
    {r r' : Receipt}
    (recorded : receiptFor { lcbShape run.route id b inputs stack with policyMaxStackBytes := 4096 } = some r)
    (recordedCustom : receiptFor { lcbShape run.route id' b' inputs' stack' with
      policyMaxStackBytes := Driver.productionImageStackBytes } = some r')
    (bir : RegistryBIR lcbSample) (output : Interfaces.LCBInput lcbSample) :
    ¬ checksOf run.route run.input bir output assembly r ∧
      ¬ checksOf run.route run.input bir output assembly r' customStackManifest := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  obtain ⟨cd', -, rfl⟩ := receiptFor_spec recordedCustom
  exact ⟨fun ⟨_, h⟩ => projectMatches_standalone.ne
      (stack_ne (by decide : Driver.productionImageStackBytes ≠ 4096)) h.2.2.2.2.2.2.2.1,
    fun ⟨_, h⟩ => customStackManifest_project.ne
      (stack_ne (by decide : (4096 : Nat) ≠ Driver.productionImageStackBytes)) h.2.2.2.2.2.2.2.1⟩

/-- **Recorded image stack bound only (LCB receipt).** The producer's receipt of every registered
run's certificate produced against the custom-stack manifest, with only its recorded image stack
bound changed to that manifest's 4096-byte budget, is refused against that manifest for every BIR
carrier and output at the profile it then records. -/
example (run : LCBRun) (assembly : String)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LCBInputs} {stack : Nat}
    (_certified : lcbCertificateOf run assembly customStackManifest = some (lcbShape run.route id b inputs stack))
    {r : Receipt}
    (recorded : receiptFor { lcbShape run.route id b inputs stack with
      profile := { sampleProfile with maxImageStackBytes := 4096 } } = some r)
    (bir : RegistryBIR (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb run.route) receiptContext testTools
      (testNoteFormat answerImage) run.input customStackManifest r bir output
      (registeredBuild run.carriers.output assembly) answerImage := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  exact fun h => (by decide : (4096 : Nat) ≠ Driver.productionImageStackBytes) h.2.2.2.2.2.2.2.2.2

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

/-- **Profile only, the slot bound alone (LCB).** The producer's receipt of a registered answer
run's certificate with only its recorded slot bound changed to zero is refused for every BIR carrier
and output at the profile it then records, because the registered run there refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok c) (assembly : String)
    {cert : PreLinkCertificate} (_certified : lcbCertificateOf ⟨.checked, answerInput, c, ran⟩ assembly = some cert)
    {r : Receipt} (recorded : receiptFor { cert with profile := sampleNoSlot } = some r)
    (bir : RegistryBIR (Premises.RegistryLCBProfile r.certificate.profile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile r.certificate.profile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb .checked) receiptContext testTools (testNoteFormat answerImage)
      answerInput none r bir output (registeredBuild c.output assembly) answerImage := by
  obtain ⟨cd, -, rfl⟩ := receiptFor_spec recorded
  intro h
  obtain ⟨other, ranOther, _⟩ := h.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerSampleNoSlot
  exact no_carriers_of_refusal source staged other ranOther

/-! ### Driver-attested replay -/

open Interfaces in
/-- The registered build's linked image is the image the replay controls start from. -/
example (output : LCBInput (Premises.RegistryLCBProfile sampleProfile))
    (assembly : String) : (registeredBuild output assembly).image = answerImage := rfl

/-- Unchanged published bytes replay. -/
example : DriverAttestedReplay testExecutionPolicy testNative answerImage answerImage := by
  with_unfolding_all
    exact ⟨testAnchor, ⟨rfl, ⟨0, rfl, rfl⟩, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl,
      fun env _ => (instantRefines _ _ (answerImage, env) (answerImage, env) rfl).1,
      fun env _ => ⟨(instantRefines _ _ (answerImage, env) (answerImage, env) rfl).2, id⟩⟩⟩

private def notedImage := answerImage ++ "test note".toUTF8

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
example : changedByNote.decode notedImage = changedByNote.decode answerImage ∧
    ¬ DriverAttestedReplay testExecutionPolicy (noteModels changedByNote) answerImage notedImage := by
  refine ⟨rfl, ?_⟩
  intro replay
  have ready : RunReady (noteModels changedByNote) notedImage () := ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩
  have refines := (replay.2.maximal () ready).1
  have observed : changedByNote.process.observes (notedImage, ()) (.returned 1 ByteArray.empty) :=
    instantObserves _ _
  obtain ⟨state, finite, returned⟩ := observed
  obtain ⟨_, _, linkedResult, _⟩ := refines.1 state _ finite returned
  have conflict : (42 : UInt8) = 1 := (ConcreteSpec.Transition.Observation.returned.inj linkedResult).1
  exact (by decide : (42 : UInt8) ≠ 1) conflict

/-- Suppressing launch admission in the model cannot make replay vacuous. -/
example : ¬ DriverAttestedReplay testExecutionPolicy (profile := sampleProfile) (platform := changedByNote)
    {noteModels changedByNote with launchAdmitted := fun _ _ => False} answerImage notedImage := by
  intro replay
  have conflict : False = True := congrFun (congrFun replay.1.2.1 notedImage) ()
  exact Eq.mpr conflict trivial

private def unchangedByNote : TargetReference Unit sampleProfile.target :=
  { changedByNote with process := testReference.process }

/-- With a process that ignores the inserted bytes, the same insertion replays. -/
example : DriverAttestedReplay testExecutionPolicy (noteModels unchangedByNote) answerImage notedImage := by
  refine ⟨⟨rfl, rfl, rfl, rfl⟩, ⟨rfl, ⟨0, rfl, rfl⟩, fun _ => Iff.rfl, fun _ => Iff.rfl, fun _ => Iff.rfl, ?_, ?_⟩⟩
  · intro env _
    exact (instantRefines _ _ (answerImage, env) (notedImage, env) rfl).1
  · intro env _
    exact ⟨(instantRefines _ _ (answerImage, env) (notedImage, env) rfl).2,
      fun _ => ⟨_, instantObserves _ (notedImage, env)⟩⟩

/-- **An absent demand refuses replay**: the replaying insertion above, with the reference changed
only in having no stack demand for either image, is refused, although its readiness and behavior
fields would then hold vacuously (no launch is ready without a demand). -/
example : ¬ DriverAttestedReplay testExecutionPolicy
    (noteModels { unchangedByNote with stackDemand := fun _ => none }) answerImage notedImage ∧
    ∀ image env, ¬ LaunchReady (noteModels { unchangedByNote with stackDemand := fun _ => none })
      image env :=
  ⟨fun ⟨_, preserved⟩ => (by obtain ⟨_, absent, _⟩ := preserved.demand; cases absent),
   fun _ _ ⟨_, absent, _⟩ => nomatch absent⟩

private def linkedOnlyPolicy : ExecutionPolicy Unit :=
  { testExecutionPolicy with launchAdmitted := fun _ bytes _ => bytes = answerImage }

private def linkedOnlyModels : NativeModels Unit sampleProfile changedByNote :=
  { noteModels changedByNote with launchAdmitted := fun bytes _ => bytes = answerImage }

/-- The same verifier policy admits the linked bytes and refuses the altered bytes. -/
example : RunReady linkedOnlyModels answerImage () ∧
    ¬ DriverAttestedReplay linkedOnlyPolicy linkedOnlyModels answerImage notedImage := by
  have linkedReady : RunReady linkedOnlyModels answerImage () :=
    ⟨⟨0, rfl, trivial, rfl⟩, trivial, trivial⟩
  refine ⟨linkedReady, ?_⟩
  intro replay
  have finalReady := (replay.2.runReady ()).mp linkedReady
  obtain ⟨⟨_, _, _, admitted⟩, _⟩ := finalReady
  exact (by decide : notedImage ≠ answerImage) admitted

private def unestablishedStackPolicy : ExecutionPolicy Unit :=
  { linkedOnlyPolicy with stackAdequate := fun _ _ _ _ => False }

private def unestablishedStackModels : NativeModels Unit sampleProfile changedByNote :=
  { linkedOnlyModels with stackAdequate := fun _ _ _ => False }

/-- With stack adequacy open on both images, both readiness implications are
vacuous. Replay still rejects the altered bytes on admission alone. -/
example :
    unestablishedStackPolicy.launchAdmitted sampleProfile answerImage () ∧
    ¬ unestablishedStackPolicy.launchAdmitted sampleProfile notedImage () ∧
    (∀ image env, ¬ LaunchReady unestablishedStackModels image env) ∧
    (∀ image env, ¬ RunReady unestablishedStackModels image env) ∧
    ¬ DriverAttestedReplay unestablishedStackPolicy unestablishedStackModels answerImage notedImage := by
  have refuses : notedImage ≠ answerImage := by decide
  refine ⟨rfl, refuses, fun _ _ ⟨_, _, never, _⟩ => never, fun _ _ ⟨⟨_, _, never, _⟩, _⟩ => never, ?_⟩
  intro replay
  exact refuses ((replay.2.admission ()).mp rfl)

end Concrete.Certificate
