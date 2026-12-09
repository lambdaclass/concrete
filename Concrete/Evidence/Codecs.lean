import Concrete.Evidence.Wire
import Concrete.Evidence.Digest
import Concrete.Certificate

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
  codecs of the schema's component types. `Certificate.Codec`'s remaining encoder fields
  (`lcbFunction`, `lcbJob`, `sites`, `certificate`, `note`, `refusal`, and the claim's BIR encoder
  `ClaimCodec.bir`) are the places the canonical codecs fill: the carrier codecs are ISS-0160, and
  the record codecs of the four schema records compose the codecs here. When they land the fields
  become those fixed codecs and `Certificate.Codec` retires; no second encoder may be registered.
* **Digest route: `Concrete.Evidence.Digest`.** One digest type (32 bytes, `Digest.codec` with no
  length prefix) and one hash (`Digest.of`). `Certificate.Codec.hash`, a field any codec could
  fill, is removed; every check compares a recorded digest with `Digest.of` of the payload. The
  manifest identity uses the same route (`Driver.Project.ManifestIdentity.present`).
* **Envelope: `envelope`.** A record file starts with the magic `concrete-evidence` and nothing
  else; the format version is the claim's (`ClaimId.format`), stored once, and replay's claim
  selection (`Driver.selectClaim`) refuses any format other than the registered codec's. The
  provisional record framing of `Concrete.Artifact.Encoding` (`RecordKind`, `encode`) is removed;
  its frames remain only inside the digest preimage.

## Kernel replay: the checked function and what it must check

`concrete verify` reads local files only (no network, no compiler, assembler or linker) and asks
the Lean kernel to evaluate one closed Boolean term

  `Replay.check registry limits receiptBytes sourceBytes manifestBytes? files = true`

over the exact bytes it read, in the environment of the pinned Concrete library, and the external
checkers re-check the exported roots. Everything below happens inside `Replay.check`, so the only
unverified step is the verifier reading the named files' bytes into the term (named with the
publication clause of `P_lean_runtime`). Each check names the theorem that makes it sound; those
not yet proved are the obligations of round 3, stated exactly:

1. **Decode.** `Codec.readWithin receiptLimit` on `receiptBytes` with the receipt record codec.
   Sound by `Codec.readWithin_eq_some_iff`: the bytes are exactly the receipt's canonical
   encoding and within the limit. (Round 3: the record codec, composed from this module.)
2. **Select.** `Driver.selectClaim registry key p r.certificate.claim`, with `key` and `p` read from
   the decoded claim and profile (`Premises.RegistryLCBProfile`, `RegistryLLVMProfile`). Sound by
   `Driver.selectClaim_ok`: the instance, the claim (statement, format, evidence version) and the
   codec are the registration's, so the receipt's format is the codec's and its key's backend is
   the profile's.
3. **Identity.** `IdentityMatches` (source digest and path, compiler and specification digests of
   the pinned library the verifier runs in) and `ProjectMatches` (manifest identity, language-rules
   version and SSA work limit against the manifest bytes, through `Driver.Project.resolve`).
4. **Run.** The selected instance's run at the recorded profile on the source
   (`Driver.KernelEval.runSparse`, equal to the driver's run by `run_of_sparse`), giving the BIR
   carrier and the backend output: `InstanceRunAt`, whose uniqueness (`InstanceRunAt.unique`)
   makes them the only carriers the receipt can bind.
5. **Output digests.** `PreLinkEnvelope` / `RegistryLLVMPreLinkChecks`: the BIR digest and each
   backend-input digest against `Digest.of` of the canonical encoding of the recomputed carriers,
   each payload `Digest.Defined` (decided in the kernel). Sound by `Digest.of_eq`: a passing digest
   determines the recomputed payload up to `Sha256Collision` (`P_digest_binding`).
6. **Published files.** The published directory is read by the fixed names of the backend's
   publication layout (`Native.Publication.SafeName`, checked on every name), never by names taken
   from the receipt. A file the run determines is compared with the recomputed bytes, not with a
   recorded digest: `component.ll` and `launcher.ll` with `LLVMInput.bytesAt`, the LCB runtime input
   with `LCBInput.runtimeInput`. A file only the native tools produce (assemblies, objects, the
   executable) is compared with its recorded digest, and binds the run only through the image
   binding: `imageValidated` replays the final-image claim over the source program (R-0754,
   ISS-0157); `driverAttested` leaves the native premises open and `concrete facts` reports them.
7. **Profile.** The recorded BIR slot bound, image stack bound and SSA work limit: the slot bound
   by the run (`InstanceRunAt`), the work limit by `ProjectMatches`, the stack bound by the image
   binding only (`ImageClaim.provedStack`, `P_image_stack`), as `InstanceRunAt` documents.
8. **Graph and facts.** `ReceiptGraphChecks`; the facts are `factsFromEvidence` of the graph.

Soundness (round 3): `Replay.check … = true → SelectedReceiptChecks …` (and the LLVM and refusal
counterparts), then `Driver.run_refines` / `Driver.run_realizes_llvm` give the source-level claim.

**Cost.** The kernel hashes only what it recomputes or must bind: the source, the manifest and
the canonical carrier encodings (SHA-256 evaluates at roughly 200 ms per KiB in the kernel, ample
for Slice 0 programs). It never hashes an executable: the native files' digests are compared by
the verifier's compiled SHA-256, whose agreement with the kernel's definition is proved
(`Sha256.hashStreaming_eq_hash`, `hashChunks_eq_hash`) and whose execution is `P_lean_runtime`.
Re-running the whole compiler by reduction is Slice 0's method; per-pass witnesses (R-0582) replace
it after Slice 0 without changing the schema (graph nodes) or this procedure (step 4 checks the
witnesses instead of re-running the passes).

**Extensibility.** A registration (`Driver.ClaimRegistry`) is per library version: replay runs the
pinned library's pipeline, so a receipt is verified by the library that produced it (its compiler
identity, step 3). Within one library a key `(slice, backend, route)` has one claim. A new slice
(the Slice 1 SSA pass bundle of the parallel branch) registers its own keys, claims and codecs and
leaves Slice 0's untouched. A changed pass bundle for an existing key changes the compiler
identity and bumps that slice's evidence version (`Driver.slice0EvidenceVersion`), so receipts of
the old bundle are refused by selection rather than reinterpreted. A new schema field is a new
format: decoders are canonical and refuse what they do not know.

## Limits

A receipt is decoded only below `receiptLimit` bytes. From it follow every count, length and
integer limit the decoders apply (`Wire` header, "Explicit size limit"): no list, byte string or
text exceeds it, every number is below `128 ^ receiptLimit`, and decoder recursion depth is at
most the limit.
-/

namespace Concrete.Evidence.Codecs

open Wire Codec
open Concrete.Interfaces

/-- The largest receipt replay decodes, in bytes: 1 MiB. -/
def receiptLimit : Nat := 2 ^ 20

/-! ## Component codecs -/

/-- A Lean name, as its components from the root: a string component is tag `0`, a numeric one
tag `1`. -/
def nameParts : Lean.Name → List (String ⊕ Nat)
  | .anonymous => []
  | .str p s => .inl s :: nameParts p
  | .num p n => .inr n :: nameParts p

def nameOfParts : List (String ⊕ Nat) → Lean.Name
  | [] => .anonymous
  | .inl s :: parts => .str (nameOfParts parts) s
  | .inr n :: parts => .num (nameOfParts parts) n

theorem nameOfParts_nameParts (n : Lean.Name) : nameOfParts (nameParts n) = n := by
  induction n with
  | anonymous => rfl
  | str p s ih => simp only [nameParts, nameOfParts, ih]
  | num p k ih => simp only [nameParts, nameOfParts, ih]

theorem nameParts_nameOfParts (parts : List (String ⊕ Nat)) : nameParts (nameOfParts parts) = parts := by
  induction parts with
  | nil => rfl
  | cons part parts ih => cases part <;> simp only [nameOfParts, nameParts, ih]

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
