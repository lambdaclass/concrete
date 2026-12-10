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
  `Digest.sha`, the SHA-256 of the domain-separated preimage (`Artifact.Encoding.digestInput`);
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

`concrete verify` (not yet written: the CLI producer and verifier wait for the reseal) will read
local files only and ask the Lean kernel to evaluate one closed Boolean term in the environment of
the pinned library: `Replay.check registry inputs = true` for an LCB receipt, `Replay.checkLLVM`
for an LLVM receipt, `Replay.checkRefusal` for a refusal certificate. Owner decision 2026-12-09
(round-5 brief of this step): the kernel re-derives the registered output from the source and
compares digests, so what replay concludes of a re-derived output does not rest on
`P_lean_compiler`. Three things happen outside the term, and each enters it as a field of its
inputs (`Replay.BuildInputs` and `Replay.Inputs`, `Replay.LLVMBuildInputs`,
`Replay.RefusalBuildInputs`), never as an assumption of the term:

* **What the verifier asks for.** The slice and route of the claim it verifies
  (`BuildInputs.slice`, `BuildInputs.route`): the key the term selects is the verifier's, not the
  receipt's.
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
   Records.within`).
2. **Select** the claim at the verifier's key `(slice, .lcb, route)` and the LCB profile the
   recorded profile selects (`Driver.selectClaim`, `Premises.RegistryLCBProfile`): the recorded
   claim must be the key's registered claim.
3. **Run** the selected instance on the project, with the parse taken from the certified sparse
   engine (`Driver.KernelEval.carriersSparse`, the registered run by
   `KernelEval.carriers_of_sparse`; the registered parser is impractical in the kernel).
4. **Body.** On the verified path (`aarch64-macos`) assemble the body (`Replay.kernelBody`); the
   published `lcb_body.s` must be exactly that assembly (`Replay.KernelBody`).
5. **Checks** (`Replay.Checks`): the envelope (`EnvelopeChecks`: the record format, the
   verifier's executable digest, the certificate digest of the certificate's canonical encoding,
   and the environment's replay commands and execution-trust list); `Attested` (a driver-attested
   image and an empty certificate graph: the format records no per-build witness, so an
   image-validation binding or a certificate evidence node is refused rather than accepted
   unexamined); the evidence graph (`ReceiptGraphChecks`, decided by `GraphChecks.decidable`); the
   identity (`IdentityChecks`: the entry file's digest and path, and the environment's compiler
   and specification digests); the project (`ProjectMatches` against the manifest bytes); the
   lowering path of the recorded target; the BIR digest of the run's carrier; the LCB inputs
   (`LCBInputsAt`: the pinned revision and compiler identity, the digests of the run's function,
   job, trap table and runtime input, the claim's evidence digest `Replay.claimEvidence` for the
   adapter and the profile, the digests of the published `lcb_body.s` and `lcb_rt.s`, and the
   native object digests); and the native link-input digests in link order.

`Replay.checkLLVM` is the same without step 4, at the LLVM profile, with `LLVMChecks` (the two
modules the run renders, `LLVMInput.bytesAt`, by digest). `Replay.checkRefusal` decodes
`Records.refusalFile`, replays the refusal at its recorded stage and profile
(`Replay.replayRefusal`, through `Driver.KernelEval.phasesSparse`), and checks `RefusalChecks`:
the record format, the identity, an evidence graph that is exactly the one kernel-checked node of
the replayed refusal (`Replay.refusalGraph` of `Replay.refusalEvidence`), and the project.

**What passing establishes, exactly.**

* `Replay.sound`: the decoded receipt `r`, its selection `sel` at the verifier's key, `Attested r`,
  a BIR carrier and output of the selected run with `KernelBody`, and, at every replay context
  with `IdentityOf`, every native build the verifier read (`ReadsBuild`) with its pinned revision
  and compiler identity (`RevisionOf`, the native build's record), and every native tools and note
  format under which the certificate passes `PreLinkToolsMatch` and `NoteMatches`,
  `RegistryReceiptChecks` at that selection, run and build. The two hypotheses name the native
  tools and the note format, so they stay premises of the native handoff (`Native.lcb_handoffs`).
* `Replay.soundLLVM`: the decoded receipt, its selection, `Attested r`, and a BIR carrier and
  output such that at every context with `IdentityOf` and every native build with
  `ReadsLLVMBuild`, `ReceiptEnvelope`, `ReceiptGraphChecks`, and `RegistryLLVMPreLinkChecks`
  whenever the certificate's tool pins pass `ToolPinsMatch`.
* `Replay.soundRefusal`: the decoded certificate, `RegistryRefusalAt` at its recorded stage and
  refusal, its graph is `refusalGraph d` for its refusal evidence digest `d`, and at every context
  with `IdentityOf`, `RegistryRefusalChecks` for every evidence reader that reads `d` as that
  replayed refusal.

Then `Driver.run_refines` / `Driver.run_realizes_llvm` give the source-level claim of the run.

**What the kernel re-derives, and what stays trusted.** Re-derived from the source, so
independent of `P_lean_compiler`: the BIR carrier, the LCB function, job, trap table and runtime
input, the two LLVM modules, the refusal, and on the verified path the body assembly. Not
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

* `PreLinkCertificate.tools` and `Profile.tools`: the tool pins and invocations, checked only by
  `PreLinkToolsMatch` / `ToolPinsMatch`, hypotheses of the soundness theorems (premises of the
  native handoff).
* `Receipt.note`: the executable note's digest, checked only by `NoteMatches`, a hypothesis of
  `Replay.sound` (the producer records no note). `soundLLVM` concludes nothing about the note.
* `Profile.maxBIRSlots` and `Profile.maxImageStackBytes` (and, in a refusal's `.target` stage, the
  recorded profile's): the run is at the recorded values, and no policy bounds them; the image
  theorem's stack bound reads `maxImageStackBytes` under its own premises.
* The loaded project's files other than the entry file (above).

Every other field is checked: the profile's target by the selected profile and the lowering path,
its SSA work limit and the identity's manifest and language rules by `ProjectMatches`, the
binding and the certificate graph by `Attested`, the receipt's graph, facts and open premises by
`ReceiptGraphChecks`, the claim by selection, the certificate digest by the envelope.

**Producer.** `Produce.lcbReceipt`, `Produce.llvmReceipt` and `Produce.refusal` record the
evidence of a build from the same inputs (record bytes excepted); `Produce.lcbReceipt_check`,
`Produce.llvmReceipt_check` and `Produce.refusal_check` prove that every record they return passes
its checked term on its own file encoding, for every input, and `Produce.lcbReceipt_registry`
gives the conclusion of `Replay.sound` for a produced receipt directly. The CLI does not call them
yet.

**Cost** (measured in round 6 on the answer program, `LEAN_NUM_THREADS=4`, whole `lean` runs,
library import included). The producer and `Replay.check` on its receipt, evaluated by the kernel
(`decide +kernel`): about 51 s and 9.2 GB; the whole replay control file
(`ConcreteChecks/Evidence/Replay.lean`, the positive control and the negative controls) 198 s and
9.3 GB. SHA-256 of the certificate's canonical encoding (about 1.5 KB, computed by the kernel)
takes about 3.6 s by the list form against 138 s and 25 GB by the array form `Sha256.hash`, which
reads its padded input by index; `ByteArray` equality of the 733-byte body takes 26 s against
0.3 s for the byte lists, so the terms compare lists. Re-running the compiler by reduction is
Slice 0's method; per-pass witnesses (R-0582) replace it after Slice 0 without changing the schema
(graph nodes) or this procedure (step 3 checks the witnesses instead).

**Open: projects with a manifest.** `manifestSelection (some bytes)` does not reduce in the kernel
(`Manifest.parse` is well-founded recursion), so the kernel evaluates the checked terms only in
single-file mode (`manifest = none`). For a project with a manifest, the completeness theorems
(`Produce.lcbReceipt_check` and the others) and the soundness theorems still hold for every input,
but a kernel evaluation of the term would not reduce: a structural manifest parser is needed
before `concrete verify` can replay such a project.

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
and refused one past it, are in `ConcreteChecks/Evidence/Codecs.lean`. The decided graph checks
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
