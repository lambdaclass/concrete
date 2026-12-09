import Concrete.Artifact.Encoding
import Concrete.Evidence.Wire

/-!
# Evidence digests: one digest type and one hash route (R-0743 step 7d.4)

Every digest distributed evidence records (the certificates and the receipt of
`Concrete.Certificate`) is a `Digest d`: exactly 32 bytes, indexed by its domain `d`, and computed
by exactly one function, `Digest.of`: SHA-256 (`Artifact.Sha256.hash`) over the domain-separated
preimage `Artifact.digestInput d.role 0 payload`, proved injective in role, slot and payload
(`Artifact.digestInput_injective`), with one payload role per domain (`DigestDomain.role`,
injective). There is no second digest type, no hash field a codec could fill differently and no
second preimage scheme: checks compare a recorded digest with `Digest.of` of the payload they
recompute or read.

`Digest.of` is total so that a check is an equation between digests, with the same form at the
producer and in replay. SHA-256 is defined only below 2^61 bytes; a payload it refuses gets the
all-zero digest (`Digest.refused`), and `Digest.Defined` says the payload is within SHA-256's
domain. The binding theorem (`Digest.of_eq`) therefore has three outcomes: the same domain and
payload, a SHA-256 collision (`Sha256Collision`, the content of the catalog premise
`P_digest_binding`), or a payload outside SHA-256's domain. Replay evaluates `Digest.Defined` on
every payload it hashes (it is decidable), so the last outcome never reaches a replayed claim;
the explicit evidence limits (`Concrete.Evidence.Limits`) are far below it.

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

/-- The digest a payload outside SHA-256's domain gets: thirty-two zero bytes. -/
def Digest.refused {d : DigestDomain} : Digest d := ⟨⟨Array.replicate 32 0⟩, rfl⟩

/-- SHA-256 of `payload`'s preimage in domain `d`, when SHA-256 accepts it with a 32-byte value
(the streaming implementation, equal to the specification by `Sha256.hashStreaming_eq_hash`). -/
def Digest.sha (d : DigestDomain) (payload : ByteArray) : Option (Digest d) :=
  match Artifact.Sha256.hashStreaming (Artifact.digestInput d.role 0 payload) with
  | some value => if h : value.size = digestWidth then some ⟨value, h⟩ else none
  | none => none

/-- **The one evidence hash.** The digest of `payload` in domain `d`. Irreducible to the
elaborator, so that checking an equation between digests compares payloads instead of running
SHA-256; the kernel evaluates it (`decide +kernel`). -/
@[irreducible] def Digest.of (d : DigestDomain) (payload : ByteArray) : Digest d :=
  (Digest.sha d payload).getD Digest.refused

/-- `payload` is within SHA-256's domain, so its digest is a SHA-256 value. -/
def Digest.Defined (d : DigestDomain) (payload : ByteArray) : Prop :=
  (Digest.sha d payload).isSome = true

instance (d : DigestDomain) (payload : ByteArray) : Decidable (Digest.Defined d payload) :=
  inferInstanceAs (Decidable (_ = _))

/-- Two distinct messages with the same SHA-256 value: what `P_digest_binding` assumes absent. -/
def Sha256Collision : Prop :=
  ∃ m m' value, m ≠ m' ∧ Artifact.Sha256.hash m = some value ∧ Artifact.Sha256.hash m' = some value

private theorem sha_hash {d : DigestDomain} {payload : ByteArray} {digest : Digest d}
    (h : Digest.sha d payload = some digest) :
    Artifact.Sha256.hash (Artifact.digestInput d.role 0 payload) = some digest.bytes := by
  unfold Digest.sha at h
  rw [Artifact.Sha256.hashStreaming_eq_hash] at h
  cases hh : Artifact.Sha256.hash (Artifact.digestInput d.role 0 payload) with
  | none => rw [hh] at h; cases h
  | some value =>
    rw [hh] at h
    by_cases hs : value.size = digestWidth
    · simp only [hs, ↓reduceDIte, Option.some.injEq] at h
      cases h
      rfl
    · simp only [hs, ↓reduceDIte, reduceCtorEq] at h

/-- A defined digest is the SHA-256 value. -/
theorem Digest.of_of_defined {d : DigestDomain} {payload : ByteArray}
    (defined : Digest.Defined d payload) : Digest.sha d payload = some (Digest.of d payload) := by
  unfold Digest.Defined at defined
  unfold Digest.of
  cases h : Digest.sha d payload with
  | none => rw [h] at defined; cases defined
  | some v => rfl

/-- **Digest binding.** Equal digests, in any domains, come from the same domain and payload,
unless SHA-256 collides or one payload is outside SHA-256's domain. -/
theorem Digest.of_eq {d d' : DigestDomain} {payload payload' : ByteArray}
    (same : (Digest.of d payload).bytes = (Digest.of d' payload').bytes) :
    (d = d' ∧ payload = payload') ∨ Sha256Collision ∨
      ¬ Digest.Defined d payload ∨ ¬ Digest.Defined d' payload' := by
  by_cases defined : Digest.Defined d payload
  · by_cases defined' : Digest.Defined d' payload'
    · have hh := sha_hash (Digest.of_of_defined defined)
      have hh' := sha_hash (Digest.of_of_defined defined')
      by_cases eq : Artifact.digestInput d.role 0 payload = Artifact.digestInput d'.role 0 payload'
      · obtain ⟨roles, -, payloads⟩ := Artifact.digestInput_injective eq
        exact .inl ⟨DigestDomain.role_injective roles, payloads⟩
      · exact .inr (.inl ⟨_, _, _, eq, hh, same ▸ hh'⟩)
    · exact .inr (.inr (.inr defined'))
  · exact .inr (.inr (.inl defined))

/-- The digests of `payload` and `payload'` in domain `d` may fail to tell them apart: SHA-256
collides, or one of them is outside SHA-256's domain. A substitution control concludes this
from a check accepting the substituted digest. -/
def Digest.Confusable (d : DigestDomain) (payload payload' : ByteArray) : Prop :=
  Sha256Collision ∨ ¬ Digest.Defined d payload ∨ ¬ Digest.Defined d payload'

/-- Digests of two distinct payloads in one domain are distinct, unless they are confusable:
the form every substitution control takes. -/
theorem Digest.of_ne {d : DigestDomain} {payload payload' : ByteArray} (differ : payload ≠ payload')
    (same : Digest.of d payload = Digest.of d payload') : Digest.Confusable d payload payload' := by
  rcases Digest.of_eq (congrArg Digest.bytes same) with ⟨-, eq⟩ | rest
  · exact absurd eq differ
  · exact rest

/-- A digest, as its 32 bytes with no length prefix. -/
def Digest.codec (d : DigestDomain) : Codec (Digest d) :=
  (Codec.fixed digestWidth (by decide)).map
    (fun bs => ⟨⟨bs.val.toArray⟩, by rw [ByteArray.size, List.size_toArray, bs.property]⟩)
    (fun g => ⟨g.bytes.data.toList, by rw [Array.length_toList]; exact g.size_eq⟩)
    (fun g => by cases g; rfl)
    (fun bs => by cases bs; rfl)

end Concrete.Evidence
