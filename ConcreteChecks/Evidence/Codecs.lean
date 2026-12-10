import Concrete.Evidence.Records
import Concrete.Driver.Slice0Registration

/-!
# Evidence component controls (R-0743 step 7d.4)

The kernel reads back the canonical trees of the evidence schema's component types
(`Concrete.Evidence.Codecs`: a claim, a profile and a build identity) in a sample record file, read
as replay reads a record (`Codec.readBounded` within `Records.within`), and refuses mutants of it.
Each mutant changes the representation of one field so that a reader lenient in exactly that rule
(an overlong number, an overlong or out-of-range enumeration index, an unknown tag, a digest of
the wrong width or not written as bytes, invalid UTF-8, a wrong magic, slack or truncation) would
read the original value back; for the number mutants, the lenient LEB128 reader (`Codec.natRead`)
is shown to read the same number. The canonical decoder refuses each. The mutants are built from
the sample's own segments (`node`, `natLeaf`, `bytesLeaf`), and a control first checks that those
segments reassemble the sample's exact encoding.

The record limits (`Codecs.recordLimits`) are controlled at their own values for the width of a
number, the count of a node's children, the nesting of nodes and the length: a tree exactly at the
bound is accepted and one past it refused, and each refused tree is within every other bound. The
width and depth controls are evaluated by the kernel; the count and 1 MiB length controls are
proved from `Tree.within_encode` (what the scan decides of an encoded tree: its length and
`Tree.fits`), so the kernel never scans the large trees. Replay's own refusal past each
bound, of a receipt the guard-free term accepts, is `ConcreteChecks.Evidence.ReplayLimits`'s.

The sample takes every value that has a producer from it: the claim from the registration
`concrete build` selects through (`Driver.cliClaims`), the production profile
(`Driver.productionProfile`), the supported language-rules version, the manifest identity
`Driver.Project.ManifestIdentity.of?` computes, and the source digest from `Digest.of` over the
answer program. The compiler and specification digests are the replay environment's
(`P_replay_identity`) and are fixture bytes here: these controls test the format, not a build's
binding (`ConcreteChecks.Evidence.Replay` tests the producer's records).
-/

namespace ConcreteChecks.Evidence.Codecs

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Evidence.Wire.Codec

private def answerSource : ByteArray := "fn main() -> u8 { return 20 + 22; }".toUTF8

private def manifestBytes : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

/-- The claim the CLI's registration records for the checked LCB key. -/
private def claim : Driver.ClaimId :=
  ((Driver.cliClaims.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def profile : Interfaces.Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork

/-- A fixture digest of the replay environment: 32 copies of `b`. -/
private def fixture (d : DigestDomain) (b : UInt8) : Digest d := ⟨⟨(List.replicate 32 b).toArray⟩, rfl⟩

private def identityWith (manifest : Driver.Project.ManifestIdentity) : Certificate.BuildIdentity :=
  ⟨Digest.of .source answerSource, fixture .compiler 1, fixture .spec 2, "answer.con",
   ConcreteSpec.Project.supportedLanguage, manifest⟩

private def identity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? none).getD .absent)

private def presentIdentity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? (some manifestBytes)).getD .absent)

private abbrev Sample := Driver.ClaimId × Interfaces.Profile × Certificate.BuildIdentity

/-- The sample record file: the magic, then the tree of a claim, a profile and a build identity. -/
private def sampleFile : Codec Sample := Records.file (Canonical.codec Sample)

private def sample : Sample := (claim, profile, identity)
private def presentSample : Sample := (claim, profile, presentIdentity)

/-- Read as replay reads a record file. -/
private def read (bytes : List UInt8) : Option Sample := sampleFile.readBounded Records.within bytes

/-! ## Positive controls -/

-- The recorded values come from their producers.
example : (Driver.cliClaims.claims key).map (·.claim) = some claim := by decide +kernel
example : claim.statement = ``Concrete.Premises.Slice0SourceToLCB := by decide +kernel
example : identity.manifest = .absent := by decide +kernel
example : ∃ d, presentIdentity.manifest = .present d := ⟨_, rfl⟩

-- The kernel reads the canonical encoding back, with an absent and with a present manifest.
example : read (sampleFile.encode sample) = some sample := by decide +kernel
example : read (sampleFile.encode presentSample) = some presentSample := by decide +kernel

/-! ## Segments -/

/-- A `nat` leaf with the number's bytes `n`. -/
private def natLeaf (n : List UInt8) : List UInt8 := 0 :: n

/-- A `bytes` leaf. -/
private def bytesLeaf (bs : List UInt8) : List UInt8 := 1 :: bytes.encode bs

/-- A `node` with `tag` and the encoded children. -/
private def node (tag : Nat) (children : List (List UInt8)) : List UInt8 :=
  2 :: nat.encode tag ++ nat.encode children.length ++ children.flatten

/-- A pair. -/
private def pair (a b : List UInt8) : List UInt8 := node 0 [a, b]

private def file (claim profile identity : List UInt8) : List UInt8 :=
  Codecs.magic ++ pair claim (pair profile identity)

/-- The profile with `backend`, `target` and `work` as the bytes of those fields. -/
private def profileAs (backend target work : List UInt8) : List UInt8 :=
  pair backend (pair target (pair (natLeaf (nat.encode profile.maxBIRSlots))
    (pair (natLeaf (nat.encode profile.maxImageStackBytes)) work)))

/-- The claim with `slice` as the slice's bytes and `statement` as the root statement's. -/
private def claimAs (slice statement : List UInt8) : List UInt8 :=
  pair (natLeaf (nat.encode claim.format))
    (pair (pair slice (pair (natLeaf [1]) (natLeaf [0]))) (pair statement (natLeaf (nat.encode claim.evidenceVersion))))

/-- The identity with `source`, `path` and `manifest` as those fields' bytes. -/
private def identityAs (source path manifest : List UInt8) : List UInt8 :=
  pair source (pair (bytesLeaf (List.replicate 32 1)) (pair (bytesLeaf (List.replicate 32 2))
    (pair path (pair (pair (natLeaf [0]) (natLeaf [1])) manifest))))

private def claimBytes : List UInt8 := Canonical.encode claim
private def profileBytes : List UInt8 := Canonical.encode profile
private def identityBytes : List UInt8 := Canonical.encode identity
private def statementBytes : List UInt8 := Canonical.encode claim.statement
private def sourceBytes : List UInt8 := identity.source.bytes.data.toList
private def pathBytes : List UInt8 := bytesLeaf identity.sourcePath.toUTF8.data.toList
private def absentBytes : List UInt8 := node 0 []

/-- The segments reassemble the sample's exact encoding, so each mutant below changes one field. -/
example : file claimBytes profileBytes identityBytes = sampleFile.encode sample ∧
    profileAs (natLeaf [1]) (natLeaf [0]) (natLeaf (nat.encode profile.maxSSAWork)) = profileBytes ∧
    claimAs (natLeaf [0]) statementBytes = claimBytes ∧
    identityAs (bytesLeaf sourceBytes) pathBytes absentBytes = identityBytes := by
  decide +kernel

/-! ## Non-canonical encodings -/

/-- An overlong form of a canonical LEB128 number: its last byte continued by a zero byte. -/
private def overlong (canonical : List UInt8) : List UInt8 :=
  canonical.dropLast ++ [canonical.getLastD 0 + 128, 0]

-- The overlong forms differ from the canonical ones, and the lenient reader reads the same numbers.
example : overlong (nat.encode profile.maxSSAWork) ≠ nat.encode profile.maxSSAWork ∧
    natRead 0 1 10 (overlong (nat.encode profile.maxSSAWork)) = some (profile.maxSSAWork, []) ∧
    overlong (nat.encode 0) ≠ nat.encode 0 ∧ natRead 0 1 10 (overlong (nat.encode 0)) = some (0, []) := by
  decide +kernel

-- Slack, truncation, and another magic of the same length.
example : read (sampleFile.encode sample ++ [0]) = none ∧ read (sampleFile.encode sample).dropLast = none ∧
    read ("concrete-evidencE".toUTF8.data.toList ++ (sampleFile.encode sample).drop Codecs.magic.length) =
      none := by
  decide +kernel

-- An overlong number: the SSA work limit.
example : read (file claimBytes (profileAs (natLeaf [1]) (natLeaf [0])
    (natLeaf (overlong (nat.encode profile.maxSSAWork)))) identityBytes) = none := by decide +kernel

-- An overlong enumeration index: the target (index 0, so its overlong form reads as 0).
example : read (file claimBytes (profileAs (natLeaf [1]) (natLeaf (overlong [0]))
    (natLeaf (nat.encode profile.maxSSAWork))) identityBytes) = none := by decide +kernel

-- An enumeration index outside the enumeration: a third backend.
example : read (file claimBytes (profileAs (natLeaf [2]) (natLeaf [0])
    (natLeaf (nat.encode profile.maxSSAWork))) identityBytes) = none := by decide +kernel

-- A slice index outside the agreed slices.
example : read (file (claimAs (natLeaf [22]) statementBytes) profileBytes identityBytes) = none := by
  decide +kernel

-- An unknown tag: the manifest identity as `node 2`, neither absent (`node 0`) nor present (`node 1`).
example : read (file claimBytes profileBytes (identityAs (bytesLeaf sourceBytes) pathBytes (node 2 []))) =
    none := by decide +kernel

-- An unknown tree tag, `3`, in place of the manifest identity.
example : read (file claimBytes profileBytes (identityAs (bytesLeaf sourceBytes) pathBytes [3])) = none := by
  decide +kernel

-- A digest one byte short, one byte long, and as a list of numbers instead of a byte string.
example : read (file claimBytes profileBytes
      (identityAs (bytesLeaf sourceBytes.dropLast) pathBytes absentBytes)) = none ∧
    read (file claimBytes profileBytes
      (identityAs (bytesLeaf (sourceBytes ++ [0])) pathBytes absentBytes)) = none ∧
    read (file claimBytes profileBytes
      (identityAs (node 0 (sourceBytes.map fun b => natLeaf (nat.encode b.toNat))) pathBytes absentBytes)) =
      none := by
  decide +kernel

-- Invalid UTF-8 in the path: `/` overlong (`C0 AF`), a surrogate (`ED A0 80`), beyond U+10FFFF
-- (`F4 90 80 80`).
example : read (file claimBytes profileBytes (identityAs (bytesLeaf sourceBytes) (bytesLeaf [0xC0, 0xAF])
      absentBytes)) = none ∧
    read (file claimBytes profileBytes (identityAs (bytesLeaf sourceBytes) (bytesLeaf [0xED, 0xA0, 0x80])
      absentBytes)) = none ∧
    read (file claimBytes profileBytes (identityAs (bytesLeaf sourceBytes)
      (bytesLeaf [0xF4, 0x90, 0x80, 0x80]) absentBytes)) = none := by
  decide +kernel

-- An excessive count: the statement's name announces `2 ^ 40` components and carries its own. The
-- record limits refuse it (a count above `2 ^ 16`), and so does the reader alone, which stops when
-- the input runs out.
private def excessive : List UInt8 :=
  file (claimAs (natLeaf [0]) (2 :: nat.encode 0 ++ nat.encode (2 ^ 40) ++
    (statementBytes.drop (1 + (nat.encode 0).length + (nat.encode (Canonical.nameParts claim.statement).length).length))))
    profileBytes identityBytes

example : Records.within excessive = false ∧ sampleFile.read excessive = none := by decide +kernel

/-! ## The record limits -/

/-- A record file whose tree is `tree`. -/
private def raw (tree : List UInt8) : List UInt8 := Codecs.magic ++ tree

-- Width: a number of ten LEB128 bytes is within the limits, one of eleven is not.
example : (nat.encode (2 ^ 70 - 1)).length = 10 ∧ (nat.encode (2 ^ 70)).length = 11 ∧
    Records.within (raw (natLeaf (nat.encode (2 ^ 70 - 1)))) = true ∧
    Records.within (raw (natLeaf (nat.encode (2 ^ 70)))) = false := by decide +kernel

/-- `n` nested nodes, each with one child, around a number. -/
private def nested : Nat → List UInt8
  | 0 => natLeaf [0]
  | n + 1 => node 0 [nested n]

-- Depth: 64 nested nodes are within the limits, 65 are not.
example : Records.within (raw (nested 64)) = true ∧ Records.within (raw (nested 65)) = false := by
  decide +kernel

/-- A node with `n` number children. -/
private def wide (n : Nat) : Tree := .node 0 (List.replicate n (.nat 0))

/-- What the limits decide of a node with `n` number children, for `n` of three LEB128 bytes: its
count, read through `Tree.within_encode` rather than by scanning its encoding. -/
private theorem wide_within {n : Nat} (narrow : (natBytes n).length = 3) (small : n ≤ 2 ^ 16 + 1) :
    Records.within (raw (wide n).encode) = decide (n ≤ 2 ^ 16) := by
  have leaf : Tree.fits Codecs.recordLimits 1 (.nat 0) = true := by decide
  have zero : (natBytes 0).length = 1 := rfl
  have encoded : (wide n).encode.length = 5 + 2 * n := by
    have rep := Tree.encodeAll_replicate_length (.nat 0) n
    have leafLength : (Tree.nat 0).encode.length = 2 := rfl
    have tag : (nat.encode 0).length = 1 := rfl
    have count : (nat.encode (List.replicate n (Tree.nat 0)).length).length = 3 := by
      rw [List.length_replicate]
      exact narrow
    simp only [wide, Tree.encode, List.length_cons, List.length_append]
    rw [rep, leafLength, tag, count]
    omega
  unfold Records.within
  rw [raw, List.drop_left, Tree.within_encode, encoded]
  simp only [wide, Tree.fits, List.length_replicate, Nat.zero_add, Tree.fitsAll_replicate leaf,
    Bool.and_true, zero, narrow]
  simp only [Codecs.recordLimits]
  by_cases many : n ≤ 2 ^ 16
  · simp [many, show 5 + 2 * n ≤ 2 ^ 20 by omega]
  · simp [many]

-- Count: a node with `2 ^ 16` children is within the limits, one with `2 ^ 16 + 1` is not.
example : Records.within (raw (wide (2 ^ 16)).encode) = true ∧
    Records.within (raw (wide (2 ^ 16 + 1)).encode) = false := by
  have three : (natBytes (2 ^ 16)).length = 3 ∧ (natBytes (2 ^ 16 + 1)).length = 3 := by decide +kernel
  rw [wide_within three.1 (by omega), wide_within three.2 (by omega)]
  decide

/-- What the limits decide of a byte-string leaf of `n` bytes, for `n` of three LEB128 bytes: its
length, read through `Tree.within_encode` rather than by scanning its encoding. -/
private theorem bytes_within {bs : List UInt8} {n : Nat} (length : bs.length = n)
    (narrow : (natBytes n).length = 3) :
    Tree.within Codecs.recordLimits (Tree.bytes bs).encode = decide (n + 4 ≤ 2 ^ 20) := by
  have encoded : (Tree.bytes bs).encode.length = n + 4 := by
    simp only [Tree.encode, Codec.bytes_encode, List.length_cons, List.length_append, length, narrow]
    omega
  rw [Tree.within_encode, encoded]
  simp only [Tree.fits, length, narrow, Codecs.recordLimits]
  simp

-- Length: a byte-string leaf whose tree is exactly 1 MiB (a tag, three LEB128 length bytes and
-- `2 ^ 20 - 4` bytes) is within the limits, one a byte longer is not.
example : Tree.within Codecs.recordLimits (Tree.bytes (List.replicate (2 ^ 20 - 4) 0)).encode = true ∧
    Tree.within Codecs.recordLimits (Tree.bytes (List.replicate (2 ^ 20 - 3) 0)).encode = false := by
  have three : (natBytes (2 ^ 20 - 4)).length = 3 ∧ (natBytes (2 ^ 20 - 3)).length = 3 := by decide +kernel
  rw [bytes_within (List.length_replicate ..) three.1, bytes_within (List.length_replicate ..) three.2]
  decide

/-! ## Digest domains -/

-- The same payload has different digests in different domains.
example : Digest.of .source answerSource ≠
    (⟨(Digest.of .compiler answerSource).bytes, (Digest.of .compiler answerSource).size_eq⟩ : Digest .source) := by
  decide +kernel

-- The identity binds the exact source bytes, and a whitespace-only change has another digest.
example : identity.source ≠ Digest.of .source "fn main() -> u8 { return 20 + 22;  }".toUTF8 := by
  decide +kernel

end ConcreteChecks.Evidence.Codecs
