import Concrete.Artifact.Encoding
import Concrete.Evidence.Wire

/-!
# Evidence digests: one digest type and one hash route (R-0743 step 7d.4)

Every digest the distributed evidence records (the certificates and the receipt of
`Concrete.Evidence.Schema`) is a `Digest d`: exactly 32 bytes, indexed by its domain `d`, and
computed by exactly one function, `Digest.sha`: SHA-256 (`Artifact.Sha256.hash`) over the
domain-separated preimage `Artifact.digestInput d.role 0 payload`, proved injective in role, slot
and payload (`Artifact.digestInput_injective`), with one payload role per domain
(`DigestDomain.role`, injective). There is no second digest type, no hash field a codec could fill
differently and no second preimage scheme inside the evidence records. (The native build's tool
pins and its published `sha256sum` inventory are a separate, external format: raw hex SHA-256 of
the tool and output bytes, `Native.Policy`, `Native.Build`; they are inputs of the native runner,
not evidence digests, and replay relates them to the evidence only through the certificate's own
`tool` and `executable` digests, which it checks by this route.)

**Fail closed.** SHA-256 is defined only below 2^61 bytes, so `Digest.sha` is partial (`Option`).
Every check is the equation `Digest.sha d payload = some recorded`: a payload outside SHA-256's
domain has no digest and is refused by every check; no value stands for a refused hash.
`Digest.defined_iff` characterizes the domain exactly (the preimage below 2^61 bytes, with the
32-byte output length `Sha256.hash_size`), and `Digest.defined_of_size` gives it for every payload
below 2^60 bytes, far above the evidence limits (`Codecs.receiptLimit`). The binding theorem
(`Digest.binding`) has two outcomes for two checked payloads with equal digests: the same domain
and payload, or a SHA-256 collision (`Sha256Collision`, the content of the catalog premise
`P_digest_binding`).

On the wire a digest is its 32 bytes with no length prefix (`Digest.codec`, over
`Wire.Codec.fixed`): a 0-, 31- or 33-byte digest is not a digest and is refused by decoding.
-/
namespace Concrete.Evidence

open Wire

/-- Domain tags of evidence digests. A domain names what the payload is; semantic
correspondence is established by evidence at the appropriate edge, never by a digest. -/
inductive DigestDomain where
  | source | compiler | spec | bir | llvmModule | lcbFunction | lcbJob | siteTable
  | runtimeInput | assembly | objectFile | linkInput | tool | executable | executableNote
  | preLinkCertificate | refusalCertificate | evidence | receipt
  /-- A project's root `Concrete.toml`, whose exact bytes a build identity records
  (`Driver.Project.ManifestIdentity`). -/
  | manifest
  deriving DecidableEq, Repr

/-- The payload role of each digest domain in the digest preimage. -/
def DigestDomain.role : DigestDomain → Artifact.PayloadRole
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
  | .manifest => .manifest

/-- Every digest domain, once. -/
def DigestDomain.all : List DigestDomain :=
  [.source, .compiler, .spec, .bir, .llvmModule, .lcbFunction, .lcbJob, .siteTable, .runtimeInput,
   .assembly, .objectFile, .linkInput, .tool, .executable, .executableNote, .preLinkCertificate,
   .refusalCertificate, .evidence, .receipt, .manifest]

theorem DigestDomain.mem_all (d : DigestDomain) : d ∈ DigestDomain.all := by
  cases d <;> decide

/-- Distinct domains hash in distinct roles. -/
theorem DigestDomain.role_injective {d d' : DigestDomain} (h : d.role = d'.role) : d = d' := by
  cases d <;> cases d' <;> first | rfl | cases h

/-- The width of every evidence digest, in bytes. -/
def digestWidth : Nat := 32

/-- A digest in domain `d`: exactly `digestWidth` bytes. -/
structure Digest (_domain : DigestDomain) where
  bytes : ByteArray
  size_eq : bytes.size = digestWidth

instance {d : DigestDomain} : DecidableEq (Digest d) := fun a b =>
  if h : a.bytes = b.bytes then
    .isTrue (by cases a; cases b; cases h; rfl)
  else .isFalse (fun e => h (e ▸ rfl))

/-- **The one evidence hash.** SHA-256 of `payload`'s preimage in domain `d`, or `none` when
SHA-256 refuses it (the streaming implementation, equal to the specification by
`Sha256.hashStreaming_eq_hash`). Every check is `Digest.sha d payload = some recorded`. -/
def Digest.sha (d : DigestDomain) (payload : ByteArray) : Option (Digest d) :=
  match Artifact.Sha256.hashStreaming (Artifact.digestInput d.role 0 payload) with
  | some value => if h : value.size = digestWidth then some ⟨value, h⟩ else none
  | none => none

/-- `payload` is within SHA-256's domain, so it has a digest in domain `d`. -/
def Digest.Defined (d : DigestDomain) (payload : ByteArray) : Prop :=
  (Digest.sha d payload).isSome = true

/-- Two distinct messages with the same SHA-256 value: what `P_digest_binding` assumes absent. -/
def Sha256Collision : Prop :=
  ∃ m m' value, m ≠ m' ∧ Artifact.Sha256.hash m = some value ∧ Artifact.Sha256.hash m' = some value

/-- `Digest.sha` is SHA-256 of the preimage, exactly. -/
theorem Digest.sha_eq_some {d : DigestDomain} {payload : ByteArray} {digest : Digest d} :
    Digest.sha d payload = some digest ↔
      Artifact.Sha256.hash (Artifact.digestInput d.role 0 payload) = some digest.bytes := by
  unfold Digest.sha
  rw [Artifact.Sha256.hashStreaming_eq_hash]
  cases hh : Artifact.Sha256.hash (Artifact.digestInput d.role 0 payload) with
  | none => simp
  | some value =>
    have size : value.size = digestWidth := Artifact.Sha256.hash_size hh
    simp only [size, ↓reduceDIte, Option.some.injEq]
    constructor
    · rintro rfl; rfl
    · intro same; cases digest; cases same; rfl

/-- **The domain of the evidence hash**: a payload has a digest exactly when its preimage is
below 2^61 bytes (SHA-256's message bound; every SHA-256 value is 32 bytes, `Sha256.hash_size`). -/
theorem Digest.defined_iff {d : DigestDomain} {payload : ByteArray} :
    Digest.Defined d payload ↔ (Artifact.digestInput d.role 0 payload).size < 2^61 := by
  rw [← Artifact.Sha256.hash_isSome_iff]
  unfold Digest.Defined
  cases hh : Artifact.Sha256.hash (Artifact.digestInput d.role 0 payload) with
  | none =>
    cases hs : Digest.sha d payload with
    | none => simp
    | some g => rw [Digest.sha_eq_some, hh] at hs; cases hs
  | some value =>
    have size : value.size = digestWidth := Artifact.Sha256.hash_size hh
    have : Digest.sha d payload = some ⟨value, size⟩ := Digest.sha_eq_some.mpr hh
    simp [this]

instance (d : DigestDomain) (payload : ByteArray) : Decidable (Digest.Defined d payload) :=
  decidable_of_iff _ Digest.defined_iff.symm

/-- Every payload below 2^60 bytes has a digest in every domain. -/
theorem Digest.defined_of_size {d : DigestDomain} {payload : ByteArray}
    (small : payload.size < 2^60) : Digest.Defined d payload :=
  Digest.defined_iff.mpr (Artifact.digestInput_size_lt d.role small)

/-- The digest of a payload SHA-256 accepts; a closed payload's definedness is decided by the kernel
from its size (`Digest.defined_of_size`), without hashing. Irreducible to the elaborator, so that checking an equation
between digests compares payloads instead of running SHA-256; the kernel evaluates it
(`decide +kernel`). -/
@[irreducible] def Digest.of (d : DigestDomain) (payload : ByteArray)
    (defined : Digest.Defined d payload := by exact Digest.defined_of_size (by decide +kernel)) :
    Digest d :=
  (Digest.sha d payload).get defined

/-- `Digest.of` depends on its payload only: the definedness proof is irrelevant. Proved by
`simp`, so the congruence lemma `simp` uses under `Digest.of` (`Digest.of.congr_simp`) is
realized and exported here, by its owner, rather than by the first module that simplifies under
`Digest.of` (`scripts/checks/compiler/import_fidelity.sh`). -/
theorem Digest.of_congr {d : DigestDomain} {payload payload' : ByteArray} (same : payload = payload')
    {defined : Digest.Defined d payload} {defined' : Digest.Defined d payload'} :
    Digest.of d payload defined = Digest.of d payload' defined' := by
  simp only [same]

/-- `Digest.of` is the hash's value: a recorded `Digest.of` passes the check. -/
theorem Digest.sha_of {d : DigestDomain} {payload : ByteArray} (defined : Digest.Defined d payload) :
    Digest.sha d payload = some (Digest.of d payload defined) := by
  unfold Digest.of
  exact (Option.some_get defined).symm

/-- **Digest binding.** Two checked payloads with equal digests, in any domains, are the same
domain and payload, unless SHA-256 collides. -/
theorem Digest.binding {d d' : DigestDomain} {payload payload' : ByteArray} {x : Digest d} {x' : Digest d'}
    (checked : Digest.sha d payload = some x) (checked' : Digest.sha d' payload' = some x')
    (same : x.bytes = x'.bytes) :
    (d = d' ∧ payload = payload') ∨ Sha256Collision := by
  have hh := Digest.sha_eq_some.mp checked
  have hh' := Digest.sha_eq_some.mp checked'
  by_cases eq : Artifact.digestInput d.role 0 payload = Artifact.digestInput d'.role 0 payload'
  · obtain ⟨roles, -, payloads⟩ := Artifact.digestInput_injective eq
    exact .inl ⟨DigestDomain.role_injective roles, payloads⟩
  · exact .inr ⟨_, _, _, eq, hh, same ▸ hh'⟩

/-- One recorded digest passes the checks of two distinct payloads in one domain only through a
SHA-256 collision: the form every substitution control takes. -/
theorem Digest.sha_ne {d : DigestDomain} {payload payload' : ByteArray} {x : Digest d}
    (differ : payload ≠ payload') (checked : Digest.sha d payload = some x)
    (checked' : Digest.sha d payload' = some x) : Sha256Collision := by
  rcases Digest.binding checked checked' rfl with ⟨-, eq⟩ | collision
  · exact absurd eq differ
  · exact collision

/-- A digest, as its 32 bytes with no length prefix. -/
def Digest.codec (d : DigestDomain) : Codec (Digest d) :=
  (Codec.fixed digestWidth (by decide)).map
    (fun bs => ⟨⟨bs.val.toArray⟩, by rw [ByteArray.size, List.size_toArray, bs.property]⟩)
    (fun g => ⟨g.bytes.data.toList, by rw [Array.length_toList]; exact g.size_eq⟩)
    (fun g => by cases g; rfl)
    (fun bs => by cases bs; rfl)

end Concrete.Evidence
