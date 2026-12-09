import Concrete.Evidence.Receipt
import Concrete.Driver.Slice0Registration

/-!
# Receipt codec controls (R-0743 step 7d.4, round 1)

The kernel evaluates the receipt decoder (`Receipt.read`) on the canonical encoding of a receipt
and on mutants of it. Each mutant changes the representation of one field so that a decoder
lenient in exactly that rule (an overlong number, an unknown tag, invalid UTF-8, an unsorted or
repeated inventory, an excessive count, a wrong header, slack or truncation) would read the
original receipt back; the canonical decoder refuses each.

The sample receipt takes every value that has a producer from it: the registered Slice 0 claim
(`Driver.slice0Claim`), the production profile (`Driver.productionProfile`), the supported
language-rules version, the manifest identity `Driver.Project.ManifestIdentity.of?` computes,
and every digest from `digestOf` over the fixture's bytes. The compiler and specification
identities and the output payload have no producer before round 3 (the receipt producer) and
round 2 (the canonical carrier codecs, ISS-0160): they are fixture bytes here, and these
controls test the format, not a build's binding.
-/

namespace ConcreteChecks.Evidence.Receipt

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Evidence.Wire.Codec
open Concrete.Evidence.Receipt

private def answerSource : ByteArray := "fn main() -> u8 { return 20 + 22; }".toUTF8

private def manifestBytes : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

private def digest (d : Certificate.DigestDomain) (payload : ByteArray) : Certificate.Digest d :=
  (digestOf d payload).getD ⟨ByteArray.empty⟩

private def claim : Driver.ClaimId :=
  Driver.slice0Claim format ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

private def profile : Interfaces.Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork

private def identityWith (manifest : Driver.Project.ManifestIdentity) : Certificate.BuildIdentity :=
  ⟨digest .source answerSource, digest .compiler "fixture compiler".toUTF8,
   digest .spec "fixture specification".toUTF8, "answer.con",
   ConcreteSpec.Project.supportedLanguage, manifest⟩

private def identity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? none).getD .absent)

private def presentIdentity : Certificate.BuildIdentity :=
  identityWith ((Driver.Project.ManifestIdentity.of? (some manifestBytes)).getD .absent)

private def linkFile : PublishedFile := ⟨"lcb.link.sha256", digest .published "inventory".toUTF8⟩
private def traceFile : PublishedFile := ⟨"lcb.trace", digest .published "trace".toUTF8⟩

private def inventory : Inventory := ⟨[linkFile, traceFile], rfl⟩

private def output : Certificate.Digest .backendOutput := digest .backendOutput "fixture output".toUTF8

private def sample : Receipt := ⟨claim, profile, identity, output, inventory⟩

private def presentSample : Receipt := ⟨claim, profile, presentIdentity, output, inventory⟩

/-! ## Positive controls -/

-- The recorded values come from their producers.
example : (digestOf .source answerSource).isSome = true := by decide +kernel
example : identity.manifest = .absent := by decide +kernel
example : ∃ d, presentIdentity.manifest = .present d := ⟨_, rfl⟩
example : claim.statement = ``Concrete.Premises.Slice0SourceToLCB := by decide +kernel

-- The kernel decodes the canonical encoding back to the receipt, absent and present manifest.
example : Receipt.read sample.bytes = some sample := by decide +kernel
example : Receipt.read presentSample.bytes = some presentSample := by decide +kernel

/-- The receipt's encoding is its header and its fields' encodings, in order. -/
private def fields (header claim profile identity output inventory : List UInt8) : ByteArray :=
  ⟨(header ++ claim ++ profile ++ identity ++ output ++ inventory).toArray⟩

private def headerBytes : List UInt8 := headerCodec.encode ()
private def claimBytes : List UInt8 := claimCodec.encode claim
private def profileBytes : List UInt8 := profileCodec.encode profile
private def identityBytes : List UInt8 := identityCodec.encode identity
private def outputBytes : List UInt8 := digestCodec .backendOutput |>.encode output
private def inventoryBytes : List UInt8 := inventoryCodec.encode inventory

/-- The mutants below replace one segment of this alignment. -/
example : fields headerBytes claimBytes profileBytes identityBytes outputBytes inventoryBytes =
    sample.bytes := by decide +kernel

/-! ## Non-canonical encodings -/

/-- An overlong form of a canonical LEB128 number: its last byte continued by a zero byte. A
lenient decoder reads the same number. -/
private def overlong (canonical : List UInt8) : List UInt8 :=
  canonical.dropLast ++ [canonical.getLastD 0 + 128, 0]

/-- The value of LEB128 bytes with no canonicity check. -/
private def lenientValue (bytes : List UInt8) : Nat :=
  bytes.foldr (fun b value => b.toNat % 128 + 128 * value) 0

-- The overlong forms differ from the canonical ones and denote the same numbers to a lenient reader.
example : overlong (nat.encode Driver.productionSSAWork) ≠ nat.encode Driver.productionSSAWork ∧
    lenientValue (overlong (nat.encode Driver.productionSSAWork)) = Driver.productionSSAWork ∧
    lenientValue (overlong (nat.encode 0)) = 0 := by
  decide +kernel

/-- Slack: a byte after the receipt. -/
example : Receipt.read ⟨(sample.bytes.data.toList ++ [0]).toArray⟩ = none := by decide +kernel

/-- Truncation: the receipt without its last byte. -/
example : Receipt.read ⟨sample.bytes.data.toList.dropLast.toArray⟩ = none := by decide +kernel

/-- Header: another magic. -/
example : Receipt.read (fields ((pair bytes nat).encode ("concrete-receipT".toUTF8.data.toList, format))
    claimBytes profileBytes identityBytes outputBytes inventoryBytes) = none := by decide +kernel

/-- Header: another format version. -/
example : Receipt.read (fields ((pair bytes nat).encode (magic, format + 1))
    claimBytes profileBytes identityBytes outputBytes inventoryBytes) = none := by decide +kernel

/-- An overlong number: the SSA work limit. -/
example : Receipt.read (fields headerBytes claimBytes
    (backendCodec.encode profile.backend ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      overlong (nat.encode profile.maxSSAWork))
    identityBytes outputBytes inventoryBytes) = none := by decide +kernel

-- The same profile segment with the canonical number is the receipt's.
example : backendCodec.encode profile.backend ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork = profileBytes := by decide +kernel

/-- An overlong enumeration index: the target. -/
example : Receipt.read (fields headerBytes claimBytes
    (backendCodec.encode profile.backend ++ overlong (targetCodec.encode profile.backendTarget) ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork)
    identityBytes outputBytes inventoryBytes) = none := by decide +kernel

/-- An enumeration index outside the enumeration: a third backend. -/
example : Receipt.read (fields headerBytes claimBytes
    (nat.encode 2 ++ targetCodec.encode profile.backendTarget ++
      nat.encode profile.maxBIRSlots ++ nat.encode profile.maxImageStackBytes ++
      nat.encode profile.maxSSAWork)
    identityBytes outputBytes inventoryBytes) = none := by decide +kernel

/-- A slice index outside the agreed slices. -/
example : Receipt.read (fields headerBytes
    (nat.encode 22 ++ backendCodec.encode claim.key.backend ++ routeCodec.encode claim.key.route ++
      nameCodec.encode claim.statement ++ nat.encode claim.format ++ nat.encode claim.evidenceVersion)
    profileBytes identityBytes outputBytes inventoryBytes) = none := by decide +kernel

-- The same claim segment with the registered slice index is the receipt's.
example : nat.encode 0 ++ backendCodec.encode claim.key.backend ++ routeCodec.encode claim.key.route ++
      nameCodec.encode claim.statement ++ nat.encode claim.format ++ nat.encode claim.evidenceVersion =
    claimBytes := by decide +kernel

/-- The identity segment with `manifest` as the manifest's bytes. -/
private def identityWithManifest (manifest : List UInt8) : List UInt8 :=
  (digestCodec .source).encode identity.source ++ (digestCodec .compiler).encode identity.compiler ++
    (digestCodec .spec).encode identity.spec ++ string.encode identity.sourcePath ++
    languageRulesCodec.encode identity.languageRules ++ manifest

example : identityWithManifest (manifestCodec.encode identity.manifest) = identityBytes := by
  decide +kernel

/-- An unknown tag: the manifest identity tagged `2`, neither absent (`0`) nor present (`1`). -/
example : Receipt.read (fields headerBytes claimBytes profileBytes (identityWithManifest [2])
    outputBytes inventoryBytes) = none := by decide +kernel

/-- Invalid UTF-8: the source path `/` in the overlong two-byte form `C0 AF`. -/
example : Receipt.read (fields headerBytes claimBytes profileBytes
    ((digestCodec .source).encode identity.source ++ (digestCodec .compiler).encode identity.compiler ++
      (digestCodec .spec).encode identity.spec ++ bytes.encode [0xC0, 0xAF] ++
      languageRulesCodec.encode identity.languageRules ++ manifestCodec.encode identity.manifest)
    outputBytes inventoryBytes) = none := by decide +kernel

-- The same segment with the path's own bytes is the receipt's.
example : (digestCodec .source).encode identity.source ++ (digestCodec .compiler).encode identity.compiler ++
      (digestCodec .spec).encode identity.spec ++ bytes.encode identity.sourcePath.toUTF8.data.toList ++
      languageRulesCodec.encode identity.languageRules ++ manifestCodec.encode identity.manifest =
    identityBytes := by decide +kernel

/-- An inventory written as the list `files`, whether or not it is canonical. -/
private def inventoryAs (files : List PublishedFile) : List UInt8 := (list publishedFileCodec).encode files

example : inventoryAs [linkFile, traceFile] = inventoryBytes := by decide +kernel

/-- An unsorted inventory: the same files in the other order. -/
example : Receipt.read (fields headerBytes claimBytes profileBytes identityBytes outputBytes
    (inventoryAs [traceFile, linkFile])) = none := by decide +kernel

/-- A repeated name. -/
example : Receipt.read (fields headerBytes claimBytes profileBytes identityBytes outputBytes
    (inventoryAs [linkFile, linkFile, traceFile])) = none := by decide +kernel

/-- An excessive count: `2 ^ 40` files announced, the same two present. The decoder stops when
the input runs out. -/
example : Receipt.read (fields headerBytes claimBytes profileBytes identityBytes outputBytes
    (nat.encode (2 ^ 40) ++ publishedFileCodec.encode linkFile ++ publishedFileCodec.encode traceFile)) =
    none := by decide +kernel

/-! ## Digest domains and bindings -/

-- The same payload has different digests in different domains.
example : (digestOf .source answerSource).map (·.bytes) ≠ (digestOf .published answerSource).map (·.bytes) := by
  decide +kernel

-- The receipt binds the exact source bytes, and refuses a whitespace-only change.
example : sample.BindsSource answerSource := by decide +kernel
example : ¬ sample.BindsSource "fn main() -> u8 { return 20 + 22;  }".toUTF8 := by decide +kernel

end ConcreteChecks.Evidence.Receipt
