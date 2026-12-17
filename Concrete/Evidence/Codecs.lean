import Concrete.Evidence.Tree
import Concrete.Evidence.Digest
import Concrete.Evidence.Schema
import Concrete.Driver.Registry

/-!
# Canonical codecs of the evidence schema (R-0743 step 7d.4)

## One schema, one wire format, one digest route, one file form

* **Schema: `Concrete.Certificate`** (types in `Concrete.Evidence.Schema`). The pre-link
  certificate, the refusal certificate, the executable note and the receipt are the one evidence
  schema: the registered claim (`PreLinkCertificate.claim`, a `Driver.ClaimId`), the profile, the
  build identity, the digests of the exact backend output component by component (the LCB source
  function, job, trap table and runtime input; the two LLVM modules as written), the native
  handoff digests, the image binding (`ImageBinding`, R-0754), the refusal certificate
  (`RefusalCertificate`, at the recorded stage and profile) and the evidence graph whose nodes are
  the slots for per-pass witnesses (R-0582). There is no second receipt type.
* **Wire format: canonical trees** (`Concrete.Evidence.Tree`, over the two primitives of
  `Concrete.Evidence.Wire`, LEB128 numbers and byte strings). Every value evidence records or
  hashes is one `Canonical` instance's tree, decoded canonically (`Canonical.read_eq_some_iff`):
  the records (`Concrete.Evidence.Records`), the component types here, and the carriers
  (`Concrete.Evidence.Carriers`, ISS-0160). Each type has one instance and one encoding: a digest
  is a byte-string leaf of exactly its 32 bytes, a `List UInt8` is always a byte string (there is
  no `Canonical UInt8`), a `Lean.Name` is the list of its components, and no value is framed
  twice. A registration supplies only an evidence reader (`Certificate.ClaimEvidence`), never an
  encoder.
* **Digest route: `Concrete.Evidence.Digest`.** One digest type (32 bytes) and one hash,
  `Digest.sha`, the SHA-256 of the domain-separated preimage (`Artifact.digestInput`);
  it is partial (SHA-256 refuses messages of 2^61 bytes or more), and every check is the
  fail-closed equation `Digest.sha d payload = some recorded`. The checked terms compute it by
  `Digest.shaList`, a list-structured SHA-256 the kernel evaluates, proved equal
  (`Digest.shaList_eq`, from `Sha256.hashList_eq`). No registration supplies a hash. The native
  build's tool pins and its published `sha256sum` inventory (`Native.Policy`,
  `Native.Trace.inventory`) are a separate external format (raw hex SHA-256, no domain
  separation): inputs of the native runner, never compared with evidence digests.
* **File form: `Records.file`.** A record file is the magic `concrete-evidence` followed by the
  record's tree, and nothing else. The format version is the claim's (`ClaimId.format`), stored
  once; the checked terms refuse any other than the library's (`Records.format`). An untrusted
  file is decoded only through `Codec.readBounded Records.within`: the record limits
  (`recordLimits`, below) are checked first, by a scan that only refuses.

## Kernel replay: the checked terms and what they establish

`concrete verify` (`Concrete.Native.VerifyCommand`) reads local files only and asks the Lean
kernel to evaluate one closed Boolean term in the environment of the pinned library: for an LCB
receipt `Native.Verify.lcb`, whose replay is `Replay.check registry inputs = true`, and for an LLVM
receipt `Native.Verify.llvm`, whose replay is `Replay.checkLLVM`. `Replay.checkRefusal` checks a
refusal certificate; the CLI does not publish one. Owner decision 2026-12-09
(round-5 brief of this step): the kernel re-derives the registered output from the source and
compares digests, so what replay concludes of a re-derived output does not rest on
`P_lean_compiler`. Three things happen outside the term, and each enters it as a field of its
inputs (`Replay.BuildInputs` and `Replay.Inputs`, `Replay.LLVMBuildInputs`,
`Replay.RefusalBuildInputs`), never as an assumption of the term:

* **What the verifier asks for.** For a receipt, the slice, route and target of the build it
  verifies (`BuildInputs.slice`, `BuildInputs.route`, `BuildInputs.target`): the key the term
  selects and the target it compares are the verifier's, not the receipt's. For a refusal, the
  backend and target of the build (`RefusalBuildInputs.backend`, `RefusalBuildInputs.target`): a
  refusal names no slice or route, and the term checks that its recorded stage is the one they
  select (`Replay.StageSelected`).
* **What it read.** The loaded project (`Stages.Input`: the project's files and the entry file),
  the root manifest's bytes (`none` in single-file mode), the receipt or refusal file's bytes and,
  on the LCB path, the published `lcb_body.s` and `lcb_rt.s`, by the fixed names of the publication
  layout (`Native.Publication.SafeName`, never names taken from the receipt). That these are the
  build's is the file-reading clause of `P_lean_runtime` (`Replay.ReadsBuild`,
  `Replay.ReadsLLVMBuild`). Only the entry file is digested directly (`BuildIdentity.source`); the
  project's other files are not, and reach the receipt only through what the run derives from
  them (the BIR and the outputs, whose digests are checked).
* **Native file digests.** The files only the native tools produce (the objects, the pinned link
  inputs, the executable) are hashed by the verifier's compiled `Digest.sha`, and the term receives
  the digests (`Replay.NativeDigests`, `Replay.LLVMNativeDigests`). That they are `Digest.sha` of
  the build's files is `P_lean_runtime` with `P_lean_compiler` (`ReadsBuild`, `ReadsLLVMBuild`).
* **Replay environment** (`Replay.Environment`). A library cannot contain its own digest, so the
  compiler and specification digests, the replay commands and the execution-trust list are inputs.
  That they are the verifying library's is the catalog premise `P_replay_identity`, the hypothesis
  `Replay.IdentityOf` of the soundness theorems.

Inside `Replay.check`, in order:

1. **Decode** the receipt file within the record limits (`Records.receiptFile.readBounded
   Records.within`), and refuse a recorded target other than the verifier's before anything runs:
   the kernel does not evaluate the compatibility emitter, so assembling another target's output
   for the verified path would not reduce (measured in round 7 on a receipt recorded for
   `x86_64-linux` and replayed for `aarch64-macos`).
2. **Select** the claim at the verifier's key `(slice, .lcb, route)` and the LCB profile the
   recorded profile selects (`Driver.selectClaim`, `Premises.RegistryLCBProfile`): the recorded
   claim must be the key's registered claim.
3. **Run** the selected instance on the project, with the parse taken from the certified sparse
   engine (`Driver.KernelEval.carriersSparse`, the registered run by
   `KernelEval.carriers_of_sparse`; the registered parser is impractical in the kernel).
4. **Body.** On the verified path of the verifier's target (`aarch64-macos`) assemble the body
   (`Replay.kernelBody`); the published `lcb_body.s` must be exactly that assembly
   (`Replay.KernelBody`).
5. **Checks** (`Replay.Checks`): the envelope (`EnvelopeChecks`: the record format, the
   verifier's executable digest, the certificate digest of the certificate's canonical encoding,
   and the environment's replay commands and execution-trust list); `Attested` (a driver-attested
   image and no certificate evidence node other than the Slice 1 SSA-pass node: the format
   records no other per-build witness, so an image-validation binding or another certificate
   evidence node is refused rather than accepted unexamined); the evidence graph (`ReceiptGraphChecks`, decided by `GraphChecks.decidable`); the
   identity (`IdentityChecks`: the entry file's digest and path, and the environment's compiler
   and specification digests); the project (`ProjectMatches` against the manifest bytes); the
   production profile with its tool pins (`Certificate.ProductionProfile` at the LCB plan's roles,
   `Certificate.lcbRoles`: the production BIR slot bound, the profile's invocations
   exactly the pins', in order, and their roles exactly the plan's handoff roles, in order); the
   recorded target, which must be the verifier's; the lowering path of that target; the BIR digest
   of the run's carrier; the LCB inputs
   (`LCBInputsAt`: the pinned revision and compiler identity, the digests of the run's function,
   job, trap table and runtime input, the claim's evidence digest `Replay.claimEvidence` for the
   adapter and the profile, the digests of the published `lcb_body.s` and `lcb_rt.s`, and the
   native object digests); the native link-input digests in link order; and the recorded note
   digest, if any, against the digest of the expected executable note (`NoteDigestChecks`).
6. **Admission** (`Replay.Admits`): the SSA-pass nodes of the certificate's graph and of the
   receipt's are admitted against the selected run's fields (`Certificate.ssaFieldsOf`: at a Slice 1
   run whose SSA endpoints are the registered passes', `Certificate.registeredEndpoints`; none at
   every other run), by the same rule (`Certificate.SSAPassAdmitted`).

`Replay.checkLLVM` is the same without step 4, at the LLVM profile, with `LLVMChecks` (the two
modules the run renders, `LLVMInput.bytesAt`, by digest, and `ProductionProfile` at the LLVM plan's
roles, `Certificate.llvmRoles`). `Replay.checkRefusal` decodes
`Records.refusalFile`, replays the refusal at its recorded stage and profile
(`Replay.replayRefusal`, through `Driver.KernelEval.phasesSparse`, which makes `concrete build`'s
checks in its order: the source limits, the source phase, the target phase, LCB's body assembly; a
stack-policy refusal also from the manifest and the refused image's bytes, `RefusalInputs.image`), and
checks `RefusalChecks`:
the record format, the identity, an evidence graph that is exactly the one node of the replayed refusal
(`Replay.refusalGraph` of `Replay.refusalEvidence`), marked with what evaluates the replay at that stage
(`Certificate.RefusalStage.evidence`), the project, and that the
recorded stage is shared or is at the profile the verifier's backend and target select at the
project's effective SSA work limit and image stack budget (`Replay.StageSelected`).

**What passing establishes, exactly.**

* `Replay.sound`: the decoded receipt `r`, its selection `sel` at the verifier's key, `Attested r`,
  `ProductionProfile lcbRoles` of the recorded profile and pins, the recorded target equal to the
  verifier's, a BIR carrier and output of the selected run with
  `KernelBody` at the verifier's target, and, at every replay context with `IdentityOf`, every
  native build the verifier read (`ReadsBuild`), and every native tools and note format under
  which the certificate passes `PreLinkToolsMatch` and `NotePlaced`, `RegistryReceiptChecks` at
  that selection, run and build. The two hypotheses name the native tools and the note format, so
  they stay premises of the native handoff (`Native.lcb_handoffs`). The build's pinned revision
  and compiler identity are not hypotheses: `PreLinkToolsMatch` gives them through
  `Premises.RegistryLCBHandoffs`. The note's digest is not a hypothesis either: `NoteMatches` is
  `NoteDigest`, which the term checks, and `NotePlaced`, where the note sits in the executable.
* `Replay.soundLLVM`: the decoded receipt, its selection, `Attested r`, `ProductionProfile
  llvmRoles` of the recorded profile and pins, the verifier's target, `NoteDigest`, and a BIR
  carrier and output such that at every context with `IdentityOf` and every native build with
  `ReadsLLVMBuild`, `ReceiptEnvelope`, `ReceiptGraphChecks`, the admission of SSA-pass nodes in both
  graphs at the selected run (`ReceiptSSAPassAdmission`), and `RegistryLLVMPreLinkChecks` whenever
  the certificate's tool pins pass `ToolPinsMatch`.
* `Replay.soundRefusal`: the decoded certificate, `RegistryRefusalAt` at its recorded stage and
  refusal, on the verifier's input, manifest and image; `Certificate.BuildRefuses` of that refusal at
  the verifier's backend and target and the project's effective SSA work limit and image stack budget
  (it is what `concrete build` refuses before the stack policy, `Driver.buildRefusal`, or that is
  nothing and it is the stack policy's refusal of the verifier's image); its graph is `refusalGraph c.stage d`
  for its refusal evidence digest `d`, and at every context with `IdentityOf`, `RegistryRefusalChecks`
  for every evidence reader that reads `d` as that replayed refusal. The image is an input of the
  verifier (`none` for a refusal before the native jobs), compared with the recorded digest only: that
  the build's native jobs succeeded and linked that image is not part of the conclusion.

These are statements about the registered run, not about the source program. The source-level
theorems are `Driver.run_refines` (LCB) and `Driver.run_refines_llvm` (LLVM). Both are stated for
the production bundle (`Driver.production`) only, so they say nothing of a registry another
bundle builds. `Driver.run_refines_llvm` also takes `Premises.P_registered_print`: the catalog's
printer proposition `P_print` on every well-formed BIR the registered LLVM edge emits. It is a
premise of that theorem, and no replay term discharges it.

**What the kernel re-derives, and what stays trusted.** Re-derived from the source, so
independent of `P_lean_compiler`: the BIR carrier, the LCB function, job, trap table and runtime
input, the two LLVM modules, a refusal whose replay the kernel evaluates
(`Certificate.RefusalStage.kernelEvaluates`), and on the verified path the body assembly. Not
re-derived, because the kernel does not evaluate the pinned backend's code that produces them
(measured in round 5 on the answer program: the compatibility emitter's assembly on `x86_64-linux`
did not reduce, 15 s and 10 GB; the runtime lowering `Native.lowerRuntime` did not reduce after
132 s and 24 GB): the body on the compatibility path and `lcb_rt.s` on every target. The kernel
hashes the published files; that they are the backend's output rests on the native handoff
(`Premises.RegistryLCBHandoffs`, `Native.lcb_runtimeLowered`), established at build time under
`P_build_orchestration` and `P_lean_compiler`. The native objects, link inputs and executable rest
on `P_lean_runtime` and `P_lean_compiler` (compiled hashing), the replay environment on
`P_replay_identity`.

**Fields replay accepts without a check of its own.**

* The tool pins' binary digests (`PinnedInvocation.binary`): that each names the bytes the context
  resolves its invocation to is `ToolPinsMatch` (through `PreLinkToolsMatch` on LCB), a hypothesis
  of the soundness theorems (a premise of the native handoff). Everything else about the pins and
  invocations is checked (`ProductionProfile`: the invocations are the pins', their roles the plan's
  handoff roles in order, so no two pins name one invocation, `ProductionProfile.pins_unique`, and
  each handoff role is listed once, `ProductionProfile.lcb_invocations` for the roles
  `Premises.RegistryLCBHandoffs` reads and `ProductionProfile.llvm_invocations` on LLVM).
* The executable note's placement: where the note sits in the executable (`NotePlaced`, a
  hypothesis of `Replay.sound`, observed only by the native tools). The recorded note digest
  (`Receipt.note`) is checked against the expected note (`NoteDigestChecks`); the producer records
  no note.
* The loaded project's files other than the entry file (above).

Every other field is checked: the profile's target against the verifier's and by the lowering path,
its SSA work limit and image stack bound and the identity's manifest and language rules by
`ProjectMatches`, the
binding and the certificate graph by `Attested`, the receipt's graph, facts and open premises by
`ReceiptGraphChecks`, the claim by selection, the certificate digest by the envelope.

**Producer.** `Produce.lcbReceipt`, `Produce.llvmReceipt` and `Produce.refusal` record the
evidence of a build from the same inputs (record bytes excepted); the receipt producers also take
what a build chooses and records, the claim, the native profile and the resolved tool pins, which
the checks compare as recorded (`Produce`, header). `Produce.lcbReceipt_check`,
`Produce.llvmReceipt_check` and `Produce.refusal_check` prove that every record they return passes
its checked term on its own file encoding, for every input, and `Produce.lcbReceipt_registry`
gives the conclusion of `Replay.sound` for a produced receipt directly. `concrete build` calls
`Produce.lcbPublish` and `Produce.llvmReceipt` through `Native.Receipt` (`Receipt.files`);
`Produce.refusal` is not called by the CLI.

**Cost** (measured on the answer program, `LEAN_NUM_THREADS=4`, whole `lean` runs, library import
included). Round 6: the LCB producer and `Replay.check` on its receipt, evaluated by the kernel
(`decide +kernel`), about 51 s and 9.2 GB; the whole replay control file
(`ConcreteChecks/Evidence/Replay.lean`, the positive control and the negative controls) 198 s and
9.3 GB. Round 7: the LLVM producer and `Replay.checkLLVM` on `x86_64-linux`, 42.7 s and 6.8 GB; a
shared-stage refusal produced and checked, about 4 s; a target-stage refusal of a project with a
manifest, about 8.4 s. Round 8: the LCB controls take the body and the receipt from one run
(`Produce.lcbPublish`), and the replay control files are split so that each module is evaluated in
under 120 s: `ConcreteChecks/Evidence/Replay.lean` and its submodules 36 to 97 s, `ReplayLLVM.lean`
and its submodule about 86 s each. Their peak memory, 5.5 to 12 GB, is the kernel's evaluation of
one control (12 GB for the unchecked build's publication replayed for both routes, also when the
two replays are separate declarations), which splitting modules does not reduce. Round 9: the
kernel no longer evaluates the whole checked term on a receipt, which decodes the file and so forces
every recorded digest (reading the produced receipt alone took 19.7 s and 5.4 GB); the controls
evaluate small facts (a run, the record limits on a file, a receipt's own field checks, a failed
claim selection) and conclude through the terms' structural lemmas (`Replay.Checks.iff_fields`,
`Replay.check_refused`, `Replay.check_unselected` and their LLVM forms) and the producer's
specifications. Every module of `ConcreteChecks/Certificate` and `ConcreteChecks/Evidence` then
takes at most 55 s and 3.6 GiB (`ConcreteChecks/Certificate/Manifest.lean` 54.9 s,
`ConcreteChecks/Certificate/Substitution.lean` 3.58 GiB; the replay controls 0.5 to 33 s and 1.2
to 3.6 GiB), of which importing the replay fixtures is about 1.7 GB. SHA-256 of the certificate's canonical encoding (about 1.5 KB, computed by
the kernel) takes about 3.6 s by the list form against 138 s and 25 GB by the array form
`Sha256.hash`, which reads its padded input by index; `ByteArray` equality of the 733-byte body
takes 26 s against 0.3 s for the byte lists, so the terms compare lists. A receipt near the record
limits is far costlier: the limit scan alone of a receipt with `2 ^ 16 + 1` execution-trust
entries took 24.6 s and 7.6 GB, and the whole term on it did not finish in 147 s and 30 GB. So the
replay-level limit controls (`ConcreteChecks/Evidence/ReplayLimits.lean`) reduce the checked term on
each control receipt to the record limits on its file (the receipt the producer records from one run
and base record, evaluated once), and the kernel evaluates the limits on the width controls' files
and on the files of 64 and 65 nested nodes; what the count and length bounds decide of the receipts
with large execution-trust lists is proved from the base record's tree and the lists' lengths
(`Wire.Tree.within_encode`), and neither the checked term nor the limits are evaluated on those
files. Re-running the
compiler by reduction is Slice 0's method; per-pass witnesses (R-0582) replace it after Slice 0
without changing the schema (graph nodes) or this procedure (step 3 checks the witnesses instead).

**Projects with a manifest.** `Manifest.parse` recurses structurally on a fuel bound by the token
count, so `manifestSelection (some bytes)` reduces in the kernel, and the checked terms replay a
project with a manifest. The positive controls `ConcreteChecks/Evidence/Replay.lean` and
`ConcreteChecks/Evidence/ReplayRefusal.lean` replay one.

**Extensibility.** A registration (`Driver.ClaimRegistry`) is per library version: replay runs the
pinned library's pipeline, so a receipt is verified by the library that produced it (its compiler
identity). Within one library a key `(slice, backend, route)` has one claim. A new slice (the
Slice 1 SSA pass bundle of the parallel branch) registers its own keys, claims and codecs and
leaves Slice 0's untouched. A changed pass bundle for an existing key changes the compiler
identity and bumps that slice's evidence version (`Driver.slice0EvidenceVersion`), so receipts of
the old bundle are refused by selection rather than reinterpreted. A new schema field, a
non-driver-attested binding or a certificate evidence node is a new format with the checks that
read it: decoders are canonical and refuse what they do not know.

## Limits

`recordLimits` bounds a record file's tree: at most 1 MiB, numbers of at most ten LEB128 bytes
(below `2 ^ 70`: tags, counts and lengths included), at most `2 ^ 16` children per node, at most
64 nested nodes. `Tree.within` checks them before decoding, so decoding a hostile file within them
reads numbers of at most 70 bits, and the recursion of the reader and the re-encoding nests as
`Concrete.Evidence.Tree` ("Limits") accounts. The controls at each bound, accepted at the bound
and refused one past it, are in `ConcreteChecks/Evidence/Codecs.lean`, the byte bound at the
production 1 MiB. `ConcreteChecks/Evidence/ReplayLimits.lean` controls the limits on the checked
terms themselves. The width, count and byte controls are on `Replay.check`: each takes two produced
receipts that the guard-free term (`Replay.checkWith Records.receiptFile.read`) accepts, one at the
bound, which replay accepts, and one past it, which replay refuses (for bytes, the receipt whose file
is the magic and 1 MiB, and one a byte longer). A term that bypassed the guard would accept both, so
the controls fail. The byte bound is also stated for all three terms: each refuses every file
longer than the magic and 1 MiB. No receipt nests more than 22 nodes and no refusal certificate more
than 38 (`Records.receipt_depth`, `Records.refusalCertificate_depth`), so the depth bound refuses no
record a guard-free term accepts (`Records.within_receipt`, `Records.within_refusal`) and no control
can show it refusing a well-formed record. The depth controls are on the files of 64 and 65 nested
nodes: the file of 64 is within the limits and refused only by the typed decoders, and each of the
three terms refuses the file of 65, for every registry and input, by the limits, before any typed
decoding (`Replay.check_eq_within`, `Replay.checkLLVM_eq_within`, `Replay.checkRefusal_eq_within`).
The decided graph checks
(`OrderedGraph`, `HasDependencies`, `HasEvidence`) are cubic in the number of graph nodes in the
worst case (every node against every dependency against every node), so a hostile receipt within
the limits can make kernel replay slow, never accept more.
-/

namespace Concrete.Evidence.Codecs

open Wire Canonical
open Concrete.Interfaces

/-- The limits replay decodes a record within (`Records.within`): 1 MiB, numbers of at most ten
LEB128 bytes (below `2 ^ 70`), at most `2 ^ 16` children per node, and at most 64 nested nodes. -/
def recordLimits : Tree.Limits where
  bytes := 2 ^ 20
  width := 10
  count := 2 ^ 16
  depth := 64

/-! ## Component types

Each is a tree like every other value (`Concrete.Evidence.Tree`); none has a second encoding. -/

/-- A digest: `bytes` of exactly its 32 bytes; any other length is refused. -/
instance (d : DigestDomain) : Canonical (Digest d) :=
  ofEmbedding (β := List UInt8)
    (fun bs => if h : bs.length = digestWidth then
      some ⟨⟨bs.toArray⟩, by rw [ByteArray.size, List.size_toArray, h]⟩ else none)
    (fun g => g.bytes.data.toList)
    (fun g => by
      have h : g.bytes.data.toList.length = digestWidth := by rw [Array.length_toList]; exact g.size_eq
      simp only [h, ↓reduceDIte])

/-- A digest's tree is 34 bytes: the byte-string tag, its one-byte length and its 32 bytes. -/
theorem digest_tree_length {d : DigestDomain} (g : Digest d) : (Canonical.toTree g).encode.length = 34 := by
  show (Tree.bytes g.bytes.data.toList).encode.length = 34
  have size : g.bytes.data.toList.length = 32 := by
    rw [Array.length_toList]
    exact g.size_eq
  simp only [Tree.encode, Codec.bytes_encode, List.length_cons, List.length_append, size]
  rfl

/-- A slice, as its index below the number of slices. -/
instance : Canonical ConcreteSpec.StageInterface.Slice :=
  ofEmbedding (β := Nat) (fun n => if h : n < 22 then some ⟨⟨n, h⟩⟩ else none) (fun s => s.n.val)
    (fun s => by simp [s.n.isLt])

instance : Canonical BackendKind := ofEnum (·.ctorIdx) [.llvm, .lcb] (fun b => by cases b <;> rfl)
instance : Canonical Route := ofEnum (·.ctorIdx) [.checked, .unchecked] (fun r => by cases r <;> rfl)
instance : Canonical Backend.LCB.Target :=
  ofEnum (·.ctorIdx) [.x86_64Linux, .aarch64Linux, .aarch64Macos] (fun t => by cases t <;> rfl)

/-- An instance key: slice, backend, route. -/
instance : Canonical Driver.InstanceKey :=
  ofEquiv (β := ConcreteSpec.StageInterface.Slice × BackendKind × Route) (fun (s, b, r) => ⟨s, b, r⟩)
    (fun k => (k.slice, k.backend, k.route)) (fun _ => rfl)

/-- A claim: its format first (the one place a record stores its format version), then the key,
the root statement and the evidence version. -/
instance : Canonical Driver.ClaimId :=
  ofEquiv (β := Nat × Driver.InstanceKey × Lean.Name × Nat) (fun (f, k, s, e) => ⟨k, s, f, e⟩)
    (fun c => (c.format, c.key, c.statement, c.evidenceVersion)) (fun _ => rfl)

/-- A backend profile: backend, target, BIR slot bound, image stack bound, SSA work limit. -/
instance : Canonical Profile :=
  ofEquiv (β := BackendKind × Backend.LCB.Target × Nat × Nat × Nat)
    (fun (b, t, slots, stack, work) => ⟨b, t, slots, stack, work⟩)
    (fun p => (p.backend, p.backendTarget, p.maxBIRSlots, p.maxImageStackBytes, p.maxSSAWork))
    (fun _ => rfl)

/-- A language-rules version: major, then minor. -/
instance : Canonical ConcreteSpec.Project.LanguageRulesVersion :=
  ofEquiv (β := Nat × Nat) (fun (major, minor) => ⟨major, minor⟩) (fun v => (v.major, v.minor))
    (fun _ => rfl)

/-- A manifest identity: `absent` is `none`; a present manifest is `some` of its digest. -/
instance : Canonical Driver.Project.ManifestIdentity :=
  ofEquiv (β := Option (Digest .manifest)) (fun | none => .absent | some d => .present d)
    (fun | .absent => none | .present d => some d) (fun m => by cases m <;> rfl)

/-- A build identity: source, compiler and specification digests, source path, language-rules
version, manifest identity. -/
instance : Canonical Certificate.BuildIdentity :=
  ofEquiv (β := Digest .source × Digest .compiler × Digest .spec × String ×
      ConcreteSpec.Project.LanguageRulesVersion × Driver.Project.ManifestIdentity)
    (fun (source, compiler, spec, path, rules, manifest) => ⟨source, compiler, spec, path, rules, manifest⟩)
    (fun i => (i.source, i.compiler, i.spec, i.sourcePath, i.languageRules, i.manifest))
    (fun _ => rfl)

/-! ## The magic -/

/-- The magic every evidence record file starts with: the UTF-8 bytes of `concrete-evidence`. A
record file is the magic followed by the record's tree, with no length prefix and no version (the
claim's format is in the record). -/
def magic : List UInt8 := "concrete-evidence".toUTF8.data.toList

end Concrete.Evidence.Codecs

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- the limit controls unfold `recordLimits`, so its equation lemma is realized here.
#guard_msgs (drop info) in #print axioms Concrete.Evidence.Codecs.recordLimits.eq_1
