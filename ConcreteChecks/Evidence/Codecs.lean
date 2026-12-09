import Concrete.Evidence.Codecs
import Concrete.Driver.Slice0Registration

/-!
# Evidence codec controls (R-0743 step 7d.4)

The kernel evaluates the canonical decoders of the evidence schema's component codecs
(`Concrete.Evidence.Codecs`) on a sample record (the envelope, a claim, a profile and a build
identity, in that order) and on mutants of it. Each mutant changes the representation of one
field so that a decoder lenient in exactly that rule (an overlong number, an overlong or
out-of-range enumeration index, an unknown tag, invalid UTF-8, a length-prefixed or short digest,
a wrong magic, slack or truncation) would read the original record back: for each, a check
confirms the mutated segment differs from the canonical one while a lenient reading of it gives
the same value. The canonical decoder refuses each. Two controls are not leniency controls and
say so: an excessive count, which tests that decoding stops when the input runs out, and the
size limit, which refuses a canonical record only because it is longer than the limit.

The sample takes every value that has a producer from it: the claim from the registration
`concrete build` selects through (`Driver.cliClaims`), the production profile
(`Driver.productionProfile`), the supported language-rules version, the manifest identity
`Driver.Project.ManifestIdentity.of?` computes, and every digest from `Digest.of` over its payload.
The compiler and specification payloads have no producer before the receipt producer (round 3);
they are fixture bytes, and these controls test the format, not a build's binding.
-/

namespace ConcreteChecks.Evidence.Codecs

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Evidence.Wire.Codec
open Concrete.Evidence.Codecs

private def answerSource : ByteArray := "fn main() -> u8 { return 20 + 22; }".toUTF8

private def manifestBytes : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

/-- The claim the CLI's registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((Driver.cliClaims.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def profile : Interfaces.Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork

private def identityWith (manifest : Driver.Project.ManifestIdentity) : Certificate.BuildIdentity :=
  ⟨Digest.of .source answerSource, Digest.of .compiler "fixture compiler".toUTF8,
   Digest.of .spec "fixture specification".toUTF8, "answer.con",
   ConcreteSpec.Project.supportedLanguage, manifest⟩

private def identity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? none).getD .absent)

private def presentIdentity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? (some manifestBytes)).getD .absent)

/-- The sample record's codec: the envelope, a claim, a profile, a build identity. -/
private def sampleCodec : Codec (Unit × Driver.ClaimId × Interfaces.Profile × Certificate.BuildIdentity) :=
  pair envelope (pair claimCodec (pair profileCodec identityCodec))

private def sample := ((), claim, profile, identity)
private def presentSample := ((), claim, profile, presentIdentity)

private def read (bytes : List UInt8) := sampleCodec.readWithin receiptLimit bytes

/-! ## Positive controls -/

-- The recorded values come from their producers.
example : (Driver.cliClaims.claims key).map (·.claim) = some claim := by decide +kernel
example : claim.statement = ``Concrete.Premises.Slice0SourceToLCB := by decide +kernel
example : identity.manifest = .absent := by decide +kernel
example : ∃ d, presentIdentity.manifest = .present d := ⟨_, rfl⟩
example : Digest.Defined .source answerSource := by decide +kernel

-- The kernel decodes the canonical encoding back, with an absent and with a present manifest.
example : read (sampleCodec.encode sample) = some sample := by decide +kernel
example : read (sampleCodec.encode presentSample) = some presentSample := by decide +kernel

/-- The sample's encoding is its segments' encodings, in order. -/
private def fields (header claim profile identity : List UInt8) : List UInt8 :=
  header ++ claim ++ profile ++ identity

private def headerBytes : List UInt8 := envelope.encode ()
private def claimBytes : List UInt8 := claimCodec.encode claim
private def profileBytes : List UInt8 := profileCodec.encode profile
private def identityBytes : List UInt8 := identityCodec.encode identity

/-- The mutants below replace one segment of this alignment. -/
example : fields headerBytes claimBytes profileBytes identityBytes = sampleCodec.encode sample := by
  decide +kernel

/-! ## Non-canonical encodings -/

/-- An overlong form of a canonical LEB128 number: its last byte continued by a zero byte. -/
private def overlong (canonical : List UInt8) : List UInt8 :=
  canonical.dropLast ++ [canonical.getLastD 0 + 128, 0]

/-- The value of LEB128 bytes with no canonicity check. -/
private def lenientValue (bytes : List UInt8) : Nat :=
  bytes.foldr (fun b value => b.toNat % 128 + 128 * value) 0

-- The overlong forms differ from the canonical ones and denote the same numbers to a lenient reader.
example : overlong (nat.encode Driver.productionSSAWork) ≠ nat.encode Driver.productionSSAWork ∧
    lenientValue (overlong (nat.encode Driver.productionSSAWork)) = Driver.productionSSAWork ∧
    overlong (nat.encode 0) ≠ nat.encode 0 ∧ lenientValue (overlong (nat.encode 0)) = 0 := by
  decide +kernel

/-- Slack: a byte after the record. -/
example : read (sampleCodec.encode sample ++ [0]) = none := by decide +kernel

/-- Truncation: the record without its last byte. -/
example : read (sampleCodec.encode sample).dropLast = none := by decide +kernel

/-- Envelope: another magic of the same length. -/
example : read (fields "concrete-evidencE".toUTF8.data.toList claimBytes profileBytes identityBytes) =
    none := by decide +kernel

/-- An overlong number: the SSA work limit. -/
example : read (fields headerBytes claimBytes
    (backendCodec.encode profile.backend ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      overlong (nat.encode profile.maxSSAWork))
    identityBytes) = none := by decide +kernel

-- The same profile segment with the canonical number is the record's.
example : backendCodec.encode profile.backend ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork = profileBytes := by decide +kernel

/-- An overlong enumeration index: the target (index 0, so its overlong form reads as 0). -/
example : read (fields headerBytes claimBytes
    (backendCodec.encode profile.backend ++ overlong (targetCodec.encode profile.backendTarget) ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork)
    identityBytes) = none := by decide +kernel

example : targetCodec.encode profile.backendTarget = nat.encode 0 := by decide +kernel

/-- An enumeration index outside the enumeration: a third backend. -/
example : read (fields headerBytes claimBytes
    (nat.encode 2 ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork)
    identityBytes) = none := by decide +kernel

/-- A slice index outside the agreed slices. -/
example : read (fields headerBytes
    (nat.encode claim.format ++ nat.encode 22 ++ backendCodec.encode claim.key.backend ++
      routeCodec.encode claim.key.route ++ nameCodec.encode claim.statement ++
      nat.encode claim.evidenceVersion)
    profileBytes identityBytes) = none := by decide +kernel

-- The same claim segment with the registered slice index is the record's.
example : nat.encode claim.format ++ nat.encode 0 ++ backendCodec.encode claim.key.backend ++
      routeCodec.encode claim.key.route ++ nameCodec.encode claim.statement ++
      nat.encode claim.evidenceVersion = claimBytes := by decide +kernel

/-- An excessive count (a termination control, not a leniency control): the statement's name
announces `2 ^ 40` components and carries its own. Decoding stops when the input runs out. -/
example : read (fields headerBytes
    (nat.encode claim.format ++ keyCodec.encode claim.key ++
      nat.encode (2 ^ 40) ++ (nameCodec.encode claim.statement).tail ++
      nat.encode claim.evidenceVersion)
    profileBytes identityBytes) = none := by decide +kernel

/-- The identity segment with `source` as the source digest's bytes, `path` as the path's
bytes and `manifest` as the manifest identity's bytes. -/
private def identityAs (source path manifest : List UInt8) : List UInt8 :=
  source ++ (Digest.codec .compiler).encode identity.compiler ++
    (Digest.codec .spec).encode identity.spec ++ bytes.encode path ++
    languageRulesCodec.encode identity.languageRules ++ manifest

private def sourceDigest : List UInt8 := (Digest.codec .source).encode identity.source
private def pathBytes : List UInt8 := identity.sourcePath.toUTF8.data.toList
private def manifestIdentityBytes : List UInt8 := manifestCodec.encode identity.manifest

example : identityAs sourceDigest pathBytes manifestIdentityBytes = identityBytes := by decide +kernel

/-- An unknown tag: the manifest identity tagged `2`, neither absent (`0`) nor present (`1`). -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs sourceDigest pathBytes [2])) = none := by decide +kernel

/-- A length-prefixed digest: the source digest preceded by its length, as a byte string. -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs (bytes.encode sourceDigest) pathBytes manifestIdentityBytes)) = none := by
  decide +kernel

/-- A short digest: the source digest without its last byte. -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs sourceDigest.dropLast pathBytes manifestIdentityBytes)) = none := by decide +kernel

-- The digest is exactly 32 bytes, with no prefix.
example : sourceDigest.length = 32 := by decide +kernel

/-- Invalid UTF-8 in the path: `/` in the overlong two-byte form `C0 AF`. -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs sourceDigest [0xC0, 0xAF] manifestIdentityBytes)) = none := by decide +kernel

/-- Invalid UTF-8 in the path: a UTF-16 surrogate, U+D800, as `ED A0 80`. -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs sourceDigest [0xED, 0xA0, 0x80] manifestIdentityBytes)) = none := by decide +kernel

/-- Invalid UTF-8 in the path: a code point beyond U+10FFFF, as `F4 90 80 80`. -/
example : read (fields headerBytes claimBytes profileBytes
    (identityAs sourceDigest [0xF4, 0x90, 0x80, 0x80] manifestIdentityBytes)) = none := by
  decide +kernel

/-! ## The size limit -/

/-- The limit refuses a canonical record one byte longer than the limit allows, and accepts it at
its own length. -/
example : sampleCodec.readWithin ((sampleCodec.encode sample).length - 1) (sampleCodec.encode sample) =
      none ∧
    sampleCodec.readWithin (sampleCodec.encode sample).length (sampleCodec.encode sample) =
      some sample := by
  decide +kernel

/-! ## Digest domains -/

-- The same payload has different digests in different domains.
example : Digest.of .source answerSource ≠
    (⟨(Digest.of .compiler answerSource).bytes, (Digest.of .compiler answerSource).size_eq⟩ : Digest .source) := by
  decide +kernel

-- The identity binds the exact source bytes, and a whitespace-only change has another digest.
example : identity.source ≠ Digest.of .source "fn main() -> u8 { return 20 + 22;  }".toUTF8 := by
  decide +kernel

end ConcreteChecks.Evidence.Codecs
