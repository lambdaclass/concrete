import Concrete.Evidence.Tree
import Concrete.Evidence.Digest
import Concrete.Evidence.Schema
import Concrete.Driver.Registry

/-!
# Canonical codecs of the evidence schema (R-0743 step 7d.4)

## One schema, one codec family, one digest route, one envelope

Round 1 of this step added a second receipt (`Evidence.Receipt.Receipt`, with its own header,
output digest and published inventory) beside the certificate schema of `Concrete.Certificate`.
That duplication is resolved as follows, and nothing else may be added beside these:

* **Schema: `Concrete.Certificate`.** The pre-link certificate, the refusal certificate, the
  executable note and the receipt are the one evidence schema. It already carries what a receipt
  must: the registered claim (`PreLinkCertificate.claim`, a `Driver.ClaimId`), the profile, the
  build identity, the digests of the exact backend output, component by component (the LCB
  source function, job, trap table and runtime input; the two LLVM modules as written), the native
  handoff digests, the image binding the final-image checker fills (`ImageBinding.imageValidated`,
  R-0754, which adds no parallel interface), the refusal receipt (`RefusalCertificate`, at the
  recorded stage and profile) and the revocation graph whose obligations are the slots for
  per-pass witnesses (R-0582: one kernel-checked node per pass edge). The round-1 receipt type is
  removed: its output digest restated `BackendInputs`, and its free-form inventory of names
  restated the executable and module digests while admitting unsafe names.
* **Codec family: `Concrete.Evidence.Wire`.** Every byte string evidence records or hashes is a
  `Wire.Codec` encoding, decoded canonically (`Codec.read_eq_some_iff`). This module holds the
  codecs of the schema's component types. The carriers (BIR, LCB source function and job, trap
  table, LCB input, LLVM modules) are written as canonical trees (`Concrete.Evidence.Tree`) by the
  fixed codecs of `Concrete.Evidence.Carriers` (ISS-0160); every carrier digest hashes that
  encoding (`Wire.Canonical.payload`), and no registration supplies a carrier encoder.
  The four schema records are encoded by the fixed record codecs of `Concrete.Evidence.Records`,
  composed from the codecs here; a registration supplies only an evidence reader
  (`Certificate.ClaimEvidence`), never an encoder.
* **Digest route: `Concrete.Evidence.Digest`.** One digest type (32 bytes, `Digest.codec` with no
  length prefix) and one hash (`Digest.sha`, partial: SHA-256 refuses messages of 2^61 bytes or
  more). No registration supplies a hash; every check is the fail-closed equation
  `Digest.sha d payload = some recorded`, so a payload outside SHA-256's domain fails every check.
  The manifest identity uses the same route (`Driver.Project.ManifestIdentity.present`). The
  native build's tool pins and its published `sha256sum` inventory (`Native.Policy`,
  `Native.Trace.inventory`) are a separate external format, raw hex SHA-256 of the tool and output
  bytes with no domain separation: they are inputs of the native runner, not evidence digests,
  and replay never compares them with evidence digests; it checks the certificate's own `tool`,
  object and executable digests by this route.
* **Envelope: `envelope`.** A record file starts with the magic `concrete-evidence` and nothing
  else; the format version is the claim's (`ClaimId.format`), stored once, and replay's claim
  selection (`Driver.selectClaim`) refuses any format other than the registered codec's. The
  provisional record framing of `Concrete.Artifact.Encoding` (`RecordKind`, `encode`) is removed;
  its frames remain only inside the digest preimage.

## Kernel replay: the checked function and what it must check

`concrete verify` reads local files only (no network, no compiler, assembler or linker) and asks
the Lean kernel to evaluate one closed Boolean term, `Replay.check registry inputs = true`
(`Concrete.Evidence.Replay`), in the environment of the pinned Concrete library; the external
checkers re-check the exported roots. Three steps happen outside the term, and each enters it as
an explicit field of `Replay.Inputs`, never as an assumption of the checked function:

* **File bytes.** The verifier reads the receipt file, the source file and the root manifest (if
  any) and the published body assembly `lcb_body.s` (which the run determines) into the term as
  bytes, by the fixed names of the publication layout (`Native.Publication.SafeName`, never names
  taken from the receipt). That the bytes are the files' is the file-reading clause of
  `P_lean_runtime`.
* **Native file digests.** The files only the native tools produce (`lcb_rt.s`, the runtime
  lowering's output; `lcb_body.o`, `lcb_rt.o`; the pinned link inputs; the executable) are too
  large to hash by reduction. The verifier hashes them with the compiled `Digest.sha` (the
  streaming SHA-256, equal to the specification by `Sha256.hashStreaming_eq_hash`), and the term
  receives the digests (`Replay.NativeDigests`). That they are `Digest.sha` of the published bytes
  is `P_lean_runtime` with `P_lean_compiler`; `Replay.sound` takes it as the hypothesis
  `NativeDigests.Hashes` over the build. They bind the run only through the native handoffs
  (`Premises.RegistryLCBHandoffs`, the native premises) and the image binding (R-0754, ISS-0157).
* **Compiler and specification identity.** A library cannot contain its own digest, so the
  compiler and specification digests the receipt must record are inputs of the term
  (`Replay.Inputs.compiler`, `spec`), computed by the verifier from the pinned library's build
  identity bytes. That these are the identity of the library whose kernel checks the term is a
  premise of the replay environment, not of the term: `Replay.sound` takes it as the hypothesis
  that `Digest.sha .compiler ctx.compiler` and `Digest.sha .spec ctx.spec` are the inputs. It is
  to be registered in the premise catalog with `concrete verify` (obligation of the producer and
  verifier step).

Everything else happens inside `Replay.check`, and `Replay.sound` states exactly what passing it
establishes:

1. **Decode.** `Codec.readWithin receiptLimit` on the receipt bytes with the receipt file codec
   (`Records.receiptFile`). Sound by `Codec.readWithin_eq_some_iff`: the bytes are exactly the
   receipt's canonical encoding and within the limit.
2. **Select.** `Driver.selectClaim registry key p r.certificate.claim`, with the key's slice and
   route from the recorded claim, the LCB backend, and `p` the LCB profile the recorded profile
   selects (`Premises.RegistryLCBProfile`). Sound by `Driver.selectClaim_ok`.
3. **Run.** The selected instance's run at the recorded profile on the source
   (`Driver.carriersFor`), giving the BIR carrier and the backend output: `InstanceRunAt`, whose
   uniqueness (`InstanceRunAt.unique`) makes them the only carriers the receipt can bind; and the
   in-process body assembly of that output (`Backend.EmitLCB.assemble`).
4. **Identity and project.** The source digest and path against the source, the compiler and
   specification digests against the inputs, and `ProjectMatches` against the manifest bytes.
5. **Digests.** Every digest the kernel can recompute is checked by `Digest.sha` of the
   recomputed payload: the BIR carrier, the LCB function, job and trap table (canonical
   encodings), the runtime input, the body assembly, and the certificate's own canonical encoding
   (the receipt's certificate digest). The native file digests are compared with
   `Replay.NativeDigests`. The published `lcb_body.s` is compared byte for byte with the
   recomputed body assembly. (The published `lcb_rt.ssa` is not read: the runtime lowering's
   input in the native handoff is the output's own `runtimeInput`, whose digest is checked.)
6. **Envelope.** The claim's format is the library's record format, the lowering path is the LCB
   path of the recorded target, and the claim is the selection's.

`Replay.sound` concludes, from `Replay.check registry inputs = true` and the two hypotheses above,
the existence of the decoded receipt, its selection and the run's carriers with every conjunct of
`RegistryReceiptChecks` that does not name the native build's tools or note format:
`PreLinkEnvelope`, `InstanceRunAt`, `ProjectMatches`, the claim, and the format, executable and
certificate digests of `ReceiptEnvelope`. Still open, as obligations of the next round, stated
exactly: the replay commands and execution-trust list of `ReceiptEnvelope` (they are the replay
context's, an input like the identity); `ReceiptGraphChecks` (to be decided in the term);
`PreLinkToolsMatch` and `NoteMatches` (they name the native tools and the note format, so they
stay premises of the native handoff, `Native.lcb_handoffs`); the LLVM counterpart
(`SelectedLLVMPreLinkChecks`, whose module files the run determines and are compared byte for
byte); and the refusal counterpart (`RegistryRefusalChecks`, decoding `Records.refusalFile`).
Then `Driver.run_refines` / `Driver.run_realizes_llvm` give the source-level claim.

**Cost.** The kernel hashes only what it recomputes: the source, the manifest, the canonical
carrier and certificate encodings and the body assembly (SHA-256 evaluates at roughly 200 ms per
KiB in the kernel, ample for Slice 0 programs). Re-running the whole compiler by reduction is
Slice 0's method; per-pass witnesses (R-0582) replace it after Slice 0 without changing the schema
(graph nodes) or this procedure (step 3 checks the witnesses instead of re-running the passes).

**Extensibility.** A registration (`Driver.ClaimRegistry`) is per library version: replay runs the
pinned library's pipeline, so a receipt is verified by the library that produced it (its compiler
identity, step 4). Within one library a key `(slice, backend, route)` has one claim. A new slice
(the Slice 1 SSA pass bundle of the parallel branch) registers its own keys, claims and codecs and
leaves Slice 0's untouched. A changed pass bundle for an existing key changes the compiler
identity and bumps that slice's evidence version (`Driver.slice0EvidenceVersion`), so receipts of
the old bundle are refused by selection rather than reinterpreted. A new schema field is a new
format: decoders are canonical and refuse what they do not know.

## Limits

A receipt is decoded only below `receiptLimit` bytes (`Codec.readWithin`). That bounds every
count, length and integer the decoders accept: no list, byte string or text exceeds it and every
number is below `128 ^ receiptLimit`. It does not bound the decoders' cost tightly. **Open
(finding, agy round-2 item 4):** `Codec.natDecode` and `Codec.elements` are not tail-recursive, so
a hostile receipt within the limit can make compiled decoding nest up to `receiptLimit` frames and
build a number of up to `7 * receiptLimit` bits in quadratic time; there is no per-field width or
count limit and no control at such a bound. The decoder still accepts exactly the canonical
encodings (soundness is unaffected); the fix (accumulator-based `natDecode` and `elements`, and a
schema decision on bounded integer widths, which changes `Codec.nat`'s domain) is the next
round's.
-/

namespace Concrete.Evidence.Codecs

open Wire Codec
open Wire.Canonical (nameParts nameOfParts nameOfParts_nameParts nameParts_nameOfParts)
open Concrete.Interfaces

/-- The largest receipt replay decodes, in bytes: 1 MiB. -/
def receiptLimit : Nat := 2 ^ 20

/-! ## Component codecs -/

/-- A Lean name, as its components from the root (`Canonical.nameParts`): a string component is
tag `0`, a numeric one tag `1`. -/
def nameCodec : Codec Lean.Name :=
  (list (sum string nat)).map (fun parts => nameOfParts parts.reverse) (fun n => (nameParts n).reverse)
    (fun n => by rw [List.reverse_reverse, nameOfParts_nameParts])
    (fun parts => by rw [nameParts_nameOfParts, List.reverse_reverse])

/-- A slice, as its index below the number of slices. -/
def sliceCodec : Codec ConcreteSpec.StageInterface.Slice :=
  nat.ofPartial (fun n => if h : n < 22 then some ⟨⟨n, h⟩⟩ else none) (fun s => s.n.val)
    (fun s => by simp [s.n.isLt])
    (fun n s h => by
      split at h
      · cases h; rfl
      · cases h)

def backendCodec : Codec BackendKind :=
  enum [.llvm, .lcb] (fun b => by cases b <;> decide) (by decide)

def routeCodec : Codec Route :=
  enum [.checked, .unchecked] (fun r => by cases r <;> decide) (by decide)

def targetCodec : Codec Backend.LCB.Target :=
  enum [.x86_64Linux, .aarch64Linux, .aarch64Macos] (fun t => by cases t <;> decide) (by decide)

/-- An instance key: slice, backend, route. -/
def keyCodec : Codec Driver.InstanceKey :=
  (pair sliceCodec (pair backendCodec routeCodec)).map (fun (s, b, r) => ⟨s, b, r⟩)
    (fun k => (k.slice, k.backend, k.route)) (fun _ => rfl) (fun _ => rfl)

/-- A claim: its format first (the one place a record stores its format version), then the key,
the root statement and the evidence version. -/
def claimCodec : Codec Driver.ClaimId :=
  (pair nat (pair keyCodec (pair nameCodec nat))).map (fun (f, k, s, e) => ⟨k, s, f, e⟩)
    (fun c => (c.format, c.key, c.statement, c.evidenceVersion)) (fun _ => rfl) (fun _ => rfl)

/-- A backend profile: backend, target, BIR slot bound, image stack bound, SSA work limit. -/
def profileCodec : Codec Profile :=
  (pair backendCodec (pair targetCodec (pair nat (pair nat nat)))).map
    (fun (b, t, slots, stack, work) => ⟨b, t, slots, stack, work⟩)
    (fun p => (p.backend, p.backendTarget, p.maxBIRSlots, p.maxImageStackBytes, p.maxSSAWork))
    (fun _ => rfl) (fun _ => rfl)

/-- A language-rules version: major, then minor. -/
def languageRulesCodec : Codec ConcreteSpec.Project.LanguageRulesVersion :=
  (pair nat nat).map (fun (major, minor) => ⟨major, minor⟩) (fun v => (v.major, v.minor))
    (fun _ => rfl) (fun _ => rfl)

/-- A manifest identity: `absent` is tag `0`; a present manifest is tag `1`, then its 32-byte
digest. -/
def manifestCodec : Codec Driver.Project.ManifestIdentity :=
  (option (Digest.codec .manifest)).map (fun | none => .absent | some d => .present d)
    (fun | .absent => none | .present d => some d)
    (fun m => by cases m <;> rfl) (fun o => by cases o <;> rfl)

/-- A build identity: source, compiler and specification digests, source path, language-rules
version, manifest identity. -/
def identityCodec : Codec Certificate.BuildIdentity :=
  (pair (Digest.codec .source) (pair (Digest.codec .compiler) (pair (Digest.codec .spec)
    (pair string (pair languageRulesCodec manifestCodec))))).map
    (fun (source, compiler, spec, path, rules, manifest) => ⟨source, compiler, spec, path, rules, manifest⟩)
    (fun i => (i.source, i.compiler, i.spec, i.sourcePath, i.languageRules, i.manifest))
    (fun _ => rfl) (fun _ => rfl)

/-! ## The envelope -/

/-- The magic every evidence record file starts with: the UTF-8 bytes of `concrete-evidence`. -/
def magic : List UInt8 := "concrete-evidence".toUTF8.data.toList

/-- The envelope: exactly the magic, with no length prefix and no version (the claim's format
follows in the record). -/
def envelope : Codec Unit :=
  (fixed magic.length (by decide)).ofPartial
    (fun bs => if bs.val = magic then some () else none) (fun () => ⟨magic, rfl⟩)
    (fun () => by simp)
    (fun bs () h => by
      split at h
      · rename_i same; exact Subtype.ext same.symm
      · cases h)

end Concrete.Evidence.Codecs
