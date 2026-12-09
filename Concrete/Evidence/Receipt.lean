import Concrete.Evidence.Wire
import Concrete.Certificate

/-!
# Receipts: independently checkable evidence of a build (R-0743 step 7d.4)

A receipt is the record `concrete build` publishes next to its outputs so that anyone holding
the receipt, the source, the project manifest and the published directory can check, offline,
that the published build is an instance of the registered theorem, trusting the Lean kernel and
not the compiler that produced it. This module fixes the receipt's content, its canonical
encoding (`Receipt.codec`, over `Concrete.Evidence.Wire`) and what each recorded digest binds.
The replay check, its soundness theorem and `concrete verify` are the next rounds of step 7d.4
(plan at the end of this header).

## What a receipt binds

Every field is data that replay recomputes or compares. A receipt carries no proposition and no
proof: the claim it makes is fixed by the registry, never read from the receipt.

* `claim` (`Driver.ClaimId`): the registered key (slice, backend, route), the root statement the
  key's chain derives (`Driver.slice0Chain`), the receipt format and the evidence version. Replay
  selects the instance, the claim and its codec by exactly this identity (`Driver.selectClaim`),
  which refuses any other statement, format or evidence version. This is the extension point:
  a new slice, a changed pass bundle or a changed statement registers another claim, and receipts
  of the old one are refused rather than reinterpreted.
* `profile` (`Interfaces.Profile`): the full profile the target phase ran at: backend, target,
  BIR slot bound, image stack bound and SSA work limit. Replay requires it to name the key's
  backend (`Driver.ProfileFor`) and to be the production profile the manifest selects.
* `identity` (`Certificate.BuildIdentity`, shared with the pre-link and refusal certificates):
  the digest of the exact source bytes, the compiler and specification identities, the source
  path, the effective language-rules version and the manifest identity (`Driver.Project.resolve`).
* `output`: the digest of the canonical encoding of the registered run's output carrier
  (`Interfaces.BackendOutput`: the `LCBInput` or the two LLVM modules), by the claim's output
  codec (`OutputCodec`). `Receipt.BindsOutput` states the binding; `BindsOutput.unique` shows that
  it determines the output up to a SHA-256 collision, the residual premise `P_digest_binding`.
* `published` (`Inventory`): each file of the published build directory by name and digest,
  names strictly ascending by their UTF-8 bytes, so an inventory has one encoding.

Every digest is SHA-256 over the domain-separated preimage `Artifact.digestInput` (proved
injective in role, slot and payload), with one payload role per evidence domain (`domainRole`,
injective), slot 0, and the canonical encoding as payload. So a digest of one domain never
stands for a payload of another (`digestOf_eq`).

## Which theorem a receipt instantiates

For the Slice 0 LCB keys the claim's statement is `Premises.Slice0SourceToLCB`, and a receipt is
an instance of `Driver.run_refines`: if the registered run on the source succeeds at the
recorded profile with output `o`, the source lexes and parses to a program that `o` refines
(`Slice0EndToEnd.SourceLCBRefines`). For the LLVM keys the statement is
`Premises.RegistryLLVMRealizes` and the instance is `Driver.run_realizes_llvm`, under the printer
premise. The native image stays conditional on the catalog's named premises
(`Slice0EndToEnd.registered_lcb_image`) until the final-image checker (R-0754) supplies an
`imageValidated` binding.

## How `concrete verify` replays a receipt

`concrete verify RECEIPT SOURCE [MANIFEST] DIRECTORY` reads local files only; it has no network
access and runs no compiler, assembler or linker.

1. Decode the receipt with `Receipt.codec.read`. By `Codec.read_eq_some_iff` it accepts exactly
   the canonical encoding of a receipt: a byte string with an overlong number, an unknown tag,
   invalid UTF-8, an unsorted inventory or trailing bytes is refused.
2. Select the registered claim by the receipt's `ClaimId` and profile (`Driver.selectClaim`).
3. Kernel replay. The verifier states one proposition about the receipt and the bytes of the
   files it read, `check receipt source manifest files = true`, and has the Lean kernel check
   it by evaluation, in the environment of the pinned Concrete library. The check recomputes the
   source digest, resolves the manifest and compares its identity, version and SSA work limit,
   runs the registered pipeline at the recorded profile (`Driver.KernelEval.runSparse`, whose
   result is the driver's run by `run_of_sparse`; the kernel already evaluates it in the
   certificate controls), encodes the output canonically, and compares its digest and every
   published file's digest. A soundness theorem turns `check … = true` into the replay
   proposition, and the claim's theorem (`run_refines`) into the source-level statement. The
   verdict is the kernel's: the verifier's compiled code only reads bytes into the term.
4. What replay trusts: the Lean kernel (re-checkable by the external checkers over the exported
   roots), the verifier reading the exact bytes of the named files into the checked term (a named
   premise, as the publication clause of `P_lean_runtime` is for the producer), and
   `P_digest_binding` only for the published files, whose bytes replay hashes but does not
   interpret. The output is recomputed, never taken from the receipt.

## Plan of the step

* Round 1 (this module and `Concrete.Evidence.Wire`): the canonical codec library with its round
  trip, injectivity and canonicity theorems; the receipt type, its codec, its digest domains and
  output binding; controls for non-canonical encodings.
* Round 2 (ISS-0160): canonical output codecs for the registered carriers (LCB source function,
  LCB job, trap table, runtime input, `LCBInput`, the LLVM modules, the BIR carrier) replacing the
  `Repr` text in the certificate codec (`Certificate.Codec`), with substitution controls between
  registered programs that differ only in a type, a name or a layout.
* Round 3: the receipt producer in `concrete build`, the kernel replay check and its soundness,
  `concrete verify`, and the ISS-0157 receipt checks restated over the canonical codec.
* Round 4: facts generated from the selected claim and the premise catalog (`concrete facts`
  over a receipt), and the release qualification of verify on clean hosts.
-/

namespace Concrete.Evidence.Receipt

open Wire Codec
open Concrete.Interfaces

/-! ## Digest domains -/

/-- The payload role of each evidence digest domain. -/
def domainRole : Certificate.DigestDomain → Artifact.PayloadRole
  | .source => .source
  | .compiler => .compiler
  | .spec => .spec
  | .bir => .bir
  | .llvmModule => .llvmModule
  | .lcbFunction => .lcbSource
  | .lcbJob => .lcbJob
  | .siteTable => .siteTable
  | .runtimeInput => .runtime
  | .assembly => .assembly
  | .objectFile => .objectFile
  | .linkInput => .linkInput
  | .tool => .tool
  | .executable => .executable
  | .executableNote => .executableNote
  | .preLinkCertificate => .certificate
  | .refusalCertificate => .refusalCertificate
  | .evidence => .evidence
  | .receipt => .receipt
  | .backendOutput => .backendInput
  | .published => .published

/-- Distinct domains hash in distinct roles. -/
theorem domainRole_injective {d d' : Certificate.DigestDomain}
    (h : domainRole d = domainRole d') : d = d' := by
  cases d <;> cases d' <;> first | rfl | cases h

/-- The canonical digest of `payload` in domain `d`: SHA-256 of the preimage
`Artifact.digestInput (domainRole d) 0 payload`. `none` only when SHA-256 refuses the length. -/
def digestOf (d : Certificate.DigestDomain) (payload : ByteArray) : Option (Certificate.Digest d) :=
  (Artifact.digest (domainRole d) 0 payload).map fun digest => ⟨digest.bytes⟩

/-- Two distinct messages with the same SHA-256 value: what `P_digest_binding` assumes absent. -/
def Sha256Collision : Prop :=
  ∃ m m' value, m ≠ m' ∧ Artifact.Sha256.hash m = some value ∧ Artifact.Sha256.hash m' = some value

private theorem digestOf_hash {d : Certificate.DigestDomain} {payload : ByteArray}
    {digest : Certificate.Digest d} (h : digestOf d payload = some digest) :
    Artifact.Sha256.hash (Artifact.digestInput (domainRole d) 0 payload) = some digest.bytes := by
  unfold digestOf Artifact.digest at h
  rw [Artifact.Sha256.hashStreaming_eq_hash] at h
  cases hh : Artifact.Sha256.hash (Artifact.digestInput (domainRole d) 0 payload) with
  | none => rw [hh] at h; cases h
  | some value =>
    rw [hh, Option.bind_some] at h
    unfold Artifact.Digest.ofBytes at h
    split at h
    · cases h; rfl
    · cases h

/-- **Digest binding.** Equal digests, in any domains, come from the same domain and payload,
unless SHA-256 collides. -/
theorem digestOf_eq {d d' : Certificate.DigestDomain} {payload payload' : ByteArray}
    {digest : Certificate.Digest d} {digest' : Certificate.Digest d'}
    (h : digestOf d payload = some digest) (h' : digestOf d' payload' = some digest')
    (same : digest.bytes = digest'.bytes) :
    (d = d' ∧ payload = payload') ∨ Sha256Collision := by
  have hh := digestOf_hash h
  have hh' := digestOf_hash h'
  by_cases eq : Artifact.digestInput (domainRole d) 0 payload =
      Artifact.digestInput (domainRole d') 0 payload'
  · obtain ⟨roles, -, payloads⟩ := Artifact.digestInput_injective eq
    exact .inl ⟨domainRole_injective roles, payloads⟩
  · exact .inr ⟨_, _, _, eq, hh, same ▸ hh'⟩

/-! ## Codecs of the recorded types -/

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

/-- A claim: key, root statement, receipt format, evidence version. -/
def claimCodec : Codec Driver.ClaimId :=
  (pair keyCodec (pair nameCodec (pair nat nat))).map (fun (k, s, f, e) => ⟨k, s, f, e⟩)
    (fun c => (c.key, c.statement, c.format, c.evidenceVersion)) (fun _ => rfl) (fun _ => rfl)

/-- A profile: backend, target, BIR slot bound, image stack bound, SSA work limit. -/
def profileCodec : Codec Profile :=
  (pair backendCodec (pair targetCodec (pair nat (pair nat nat)))).map
    (fun (b, t, slots, stack, work) => ⟨b, t, slots, stack, work⟩)
    (fun p => (p.backend, p.backendTarget, p.maxBIRSlots, p.maxImageStackBytes, p.maxSSAWork))
    (fun _ => rfl) (fun _ => rfl)

/-- A digest of any domain, as its bytes. -/
def digestCodec (d : Certificate.DigestDomain) : Codec (Certificate.Digest d) :=
  byteArray.map (fun bytes => ⟨bytes⟩) (·.bytes) (fun _ => rfl) (fun _ => rfl)

/-- A language-rules version: major, then minor. -/
def languageRulesCodec : Codec ConcreteSpec.Project.LanguageRulesVersion :=
  (pair nat nat).map (fun (major, minor) => ⟨major, minor⟩) (fun v => (v.major, v.minor))
    (fun _ => rfl) (fun _ => rfl)

/-- A manifest identity: `absent` is tag `0`; a present manifest is tag `1`, then its digest. -/
def manifestCodec : Codec Driver.Project.ManifestIdentity :=
  (option byteArray).map (fun | none => .absent | some d => .present d)
    (fun | .absent => none | .present d => some d)
    (fun m => by cases m <;> rfl) (fun o => by cases o <;> rfl)

/-- A build identity: source, compiler and specification digests, source path, language-rules
version, manifest identity. -/
def identityCodec : Codec Certificate.BuildIdentity :=
  (pair (digestCodec .source) (pair (digestCodec .compiler) (pair (digestCodec .spec)
    (pair string (pair languageRulesCodec manifestCodec))))).map
    (fun (source, compiler, spec, path, rules, manifest) => ⟨source, compiler, spec, path, rules, manifest⟩)
    (fun i => (i.source, i.compiler, i.spec, i.sourcePath, i.languageRules, i.manifest))
    (fun _ => rfl) (fun _ => rfl)

/-! ## Published inventory -/

/-- A published file: its name in the build directory and the digest of its exact bytes. -/
structure PublishedFile where
  name : String
  digest : Certificate.Digest .published
  deriving DecidableEq

/-- Strict lexicographic order on byte strings. -/
def bytesLt : List UInt8 → List UInt8 → Bool
  | [], _ :: _ => true
  | _, [] => false
  | a :: as, b :: bs => a < b || (a == b && bytesLt as bs)

/-- Names strictly ascending by their UTF-8 bytes: no name twice, one order. -/
def ascending : List PublishedFile → Bool
  | a :: b :: rest => bytesLt a.name.toUTF8.data.toList b.name.toUTF8.data.toList && ascending (b :: rest)
  | _ => true

/-- A published inventory in its one canonical order. -/
abbrev Inventory := {files : List PublishedFile // ascending files = true}

def publishedFileCodec : Codec PublishedFile :=
  (pair string (digestCodec .published)).map (fun (n, d) => ⟨n, d⟩) (fun f => (f.name, f.digest))
    (fun _ => rfl) (fun _ => rfl)

/-- An inventory: the list of its files; the decoder refuses an unsorted list or a repeated name. -/
def inventoryCodec : Codec Inventory :=
  (list publishedFileCodec).ofPartial (fun files => if h : ascending files = true then some ⟨files, h⟩ else none)
    (·.val) (fun i => by simp [i.property])
    (fun files i h => by
      split at h
      · cases h; rfl
      · cases h)

/-! ## The receipt -/

/-- The receipt's wire format version. -/
def format : Nat := 1

/-- The receipt's magic: the UTF-8 bytes of `concrete-receipt`, as a byte string. -/
def magic : List UInt8 := "concrete-receipt".toUTF8.data.toList

/-- The receipt's header: the magic, then the format. The decoder accepts exactly this header. -/
def headerCodec : Codec Unit :=
  (pair bytes nat).ofPartial (fun h => if h = (magic, format) then some () else none)
    (fun () => (magic, format)) (fun () => by simp) (fun h () e => by
      split at e
      · rename_i same; exact same.symm
      · cases e)

/-- A receipt: the registered claim, the profile, the build identity, the output digest and the
published inventory (module header). -/
structure Receipt where
  claim : Driver.ClaimId
  profile : Profile
  identity : Certificate.BuildIdentity
  output : Certificate.Digest .backendOutput
  published : Inventory
  deriving DecidableEq

/-- The canonical encoding of a receipt: the header, then each field in order. -/
def Receipt.codec : Codec Receipt :=
  (pair headerCodec (pair claimCodec (pair profileCodec (pair identityCodec
    (pair (digestCodec .backendOutput) inventoryCodec))))).map
    (fun ((), claim, profile, identity, output, published) => ⟨claim, profile, identity, output, published⟩)
    (fun r => ((), r.claim, r.profile, r.identity, r.output, r.published))
    (fun _ => rfl) (fun _ => rfl)

/-- The receipt file's bytes. -/
def Receipt.bytes (r : Receipt) : ByteArray := ⟨(Receipt.codec.encode r).toArray⟩

/-- Read a receipt file: the receipt whose canonical encoding the bytes are, if any. -/
def Receipt.read (bytes : ByteArray) : Option Receipt := Receipt.codec.read bytes.data.toList

/-- **Receipt round trip.** -/
theorem Receipt.read_bytes (r : Receipt) : Receipt.read r.bytes = some r :=
  Receipt.codec.read_encode r

/-- **Receipt canonicity.** A file reads as a receipt exactly when it is that receipt's
encoding. -/
theorem Receipt.read_eq_some_iff {bytes : ByteArray} {r : Receipt} :
    Receipt.read bytes = some r ↔ bytes = r.bytes := by
  unfold Receipt.read Receipt.bytes
  rw [Codec.read_eq_some_iff]
  constructor
  · intro h
    cases bytes with
    | mk data => cases data; simp_all
  · rintro rfl; rfl

/-- **Receipt injectivity.** -/
theorem Receipt.bytes_injective {r r' : Receipt} (h : r.bytes = r'.bytes) : r = r' := by
  have := Receipt.read_bytes r
  rwa [h, Receipt.read_bytes, Option.some.injEq, eq_comm] at this

/-! ## Bindings -/

/-- A claim's output codec: the canonical encoding of the backend output carrier at every
profile (round 2 registers it with the claim). -/
abbrev OutputCodec := (profile : Profile) → Codec (BackendOutput profile)

/-- The canonical bytes of an output. -/
def outputBytes (codec : OutputCodec) {profile : Profile} (output : BackendOutput profile) :
    ByteArray :=
  ⟨((codec profile).encode output).toArray⟩

/-- **Output binding.** The receipt's output digest is the digest of the canonical encoding of
`output`, a carrier at the receipt's own profile. -/
def Receipt.BindsOutput (codec : OutputCodec) (r : Receipt) (output : BackendOutput r.profile) :
    Prop :=
  digestOf .backendOutput (outputBytes codec output) = some r.output

instance (codec : OutputCodec) (r : Receipt) (output : BackendOutput r.profile) :
    Decidable (r.BindsOutput codec output) :=
  inferInstanceAs (Decidable (_ = _))

/-- **The output digest determines the output.** Two outputs a receipt binds are equal, unless
SHA-256 collides (`P_digest_binding`). -/
theorem Receipt.BindsOutput.unique {codec : OutputCodec} {r : Receipt}
    {output output' : BackendOutput r.profile}
    (h : r.BindsOutput codec output) (h' : r.BindsOutput codec output') :
    output = output' ∨ Sha256Collision := by
  rcases digestOf_eq h h' rfl with ⟨-, same⟩ | collision
  · refine .inl ((codec r.profile).encode_injective ?_)
    have := congrArg (fun b : ByteArray => b.data.toList) same
    simpa [outputBytes] using this
  · exact .inr collision

/-- The receipt's source digest is the digest of the exact source bytes. -/
def Receipt.BindsSource (r : Receipt) (source : ByteArray) : Prop :=
  digestOf .source source = some r.identity.source

instance (r : Receipt) (source : ByteArray) : Decidable (r.BindsSource source) :=
  inferInstanceAs (Decidable (_ = _))

theorem Receipt.BindsSource.unique {r : Receipt} {source source' : ByteArray}
    (h : r.BindsSource source) (h' : r.BindsSource source') : source = source' ∨ Sha256Collision := by
  rcases digestOf_eq h h' rfl with ⟨-, same⟩ | collision
  · exact .inl same
  · exact .inr collision

/-- The published directory's files, by name and bytes, are the receipt's inventory: the same
names in the same order, each with the digest of its bytes. -/
def Receipt.BindsPublished (r : Receipt) (files : List (String × ByteArray)) : Prop :=
  r.published.val.length = files.length ∧
    ∀ pair ∈ r.published.val.zip files,
      pair.1.name = pair.2.1 ∧ digestOf .published pair.2.2 = some pair.1.digest

end Concrete.Evidence.Receipt
