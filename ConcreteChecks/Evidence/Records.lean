import ConcreteChecks.Evidence.Replay.Fixtures

/-!
# Record codec controls (R-0743 step 7d.4)

The kernel reads a receipt file and a refusal-certificate file back from their canonical
encodings, and refuses a wrong magic, a trailing byte, a truncation, a component digest of the
wrong width, a refusal whose path location breaks its invariant, and format `4`'s encodings of a
boolean manifest value and a `max-stack-bytes` value refusal. The claim is the one the
CLI's registration records (`Driver.cliClaims`) and the profile the production profile; every
digest is a 32-byte fixture (`ConcreteChecks.Evidence.fixture`) and the other payloads are
fixture bytes, so these controls test the format, not a build's binding (the producers' records are
`ConcreteChecks.Evidence.Replay`'s). A digest the kernel computes would make it hash every payload
each time a control compares the bytes: the receipt's round trip took 63 s and its trailing-byte
refusal 81 s with `Digest.of` digests (round 9).
-/

namespace ConcreteChecks.Evidence.Records

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Evidence.Records
open Concrete.Certificate Concrete.ImageTheorem

private abbrev key : Driver.InstanceKey := ConcreteChecks.Evidence.Replay.key .checked

private def claim : Driver.ClaimId :=
  ((Driver.cliClaims.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def identity : BuildIdentity :=
  ⟨fixture .source 1, fixture .compiler 2, fixture .spec 3, "answer.con", ConcreteSpec.Project.supportedLanguage,
   .absent⟩

private def tool : ToolInvocation := ⟨.linker, "ld", "fixture", ["-o", "answer"]⟩

private def certificate : PreLinkCertificate :=
  ⟨identity, ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes,
      Driver.productionSSAWork, [tool]⟩,
    .lcbCompatibility, fixture .bir 4,
    .lcb ⟨"revision", "compiler", fixture .lcbFunction 5, fixture .lcbJob 6, fixture .siteTable 7,
      fixture .runtimeInput 8, fixture .evidence 9, fixture .evidence 10, fixture .assembly 11,
      fixture .assembly 12, fixture .objectFile 13, fixture .objectFile 14⟩,
    [fixture .linkInput 15], [⟨tool, fixture .tool 16⟩],
    [⟨0, .frontend, .driverAttested, []⟩, ⟨1, .external .linker, .openPremise "P_linker", [0]⟩], claim,
    Driver.productionImageStackBytes⟩

/-- The format controls' receipt: the registered claim and fixture payloads (module header). -/
private def sampleReceipt : Receipt :=
  ⟨fixture .executable 17, none, certificate, fixture .preLinkCertificate 18, .driverAttested,
    [⟨0, .finalImage, .driverAttested, []⟩], [⟨.imageCorrespondence, .conditional, [0]⟩], [.linker],
    ["fixture"], []⟩

private def refusal : RefusalCertificate :=
  ⟨Records.format, identity, .target (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork) .birSlots,
    .backendResource "lcb" "slots" 9 8, []⟩

/-- The format controls' receipt file. -/
private def sampleFile : List UInt8 := receiptFile.encode sampleReceipt

-- The recorded claim comes from its producer.
example : (Driver.cliClaims.claims key).map (·.claim) = some claim := by decide +kernel

-- The kernel reads a receipt file and a refusal-certificate file back: what it reads re-encodes to
-- exactly the bytes it read.
example : (receiptFile.read sampleFile).map receiptFile.encode = some sampleFile := by decide +kernel
example : (refusalFile.read (refusalFile.encode refusal)).map refusalFile.encode =
    some (refusalFile.encode refusal) := by decide +kernel

-- The file starts with the magic, and the pre-link certificate with its claim: after the header of
-- the pair it heads (`node`, tag 0, two children), the claim's encoding.
example : sampleFile.take Codecs.magic.length = Codecs.magic := by decide +kernel
example : (Canonical.encode certificate).take (3 + (Canonical.encode claim).length) =
    [2, 0, 2] ++ Canonical.encode claim := by decide +kernel

-- A wrong magic, a trailing byte and a truncation are refused.
example : receiptFile.read (sampleFile.set 0 0x43) = none := by decide +kernel
example : receiptFile.read (sampleFile ++ [0]) = none := by decide +kernel
private theorem truncated : receiptFile.read sampleFile.dropLast = none := by decide +kernel

-- Replay refuses the truncated receipt file at its first step, decoding: the checked term returns
-- `false`, whatever the registry and the other inputs (`Replay.check_unread`).
example (registry : ClaimRegistry) (i : Replay.BuildInputs) :
    Replay.check registry ⟨i, sampleFile.dropLast⟩ = false :=
  Replay.check_unread truncated

-- A digest is a byte string of exactly 32 bytes: one byte short is refused.
example : (Canonical.codec (Digest .bir)).read (Canonical.encode (List.replicate 31 (0 : UInt8))) = none ∧
    ((Canonical.codec (Digest .bir)).read (Canonical.encode (fixture .bir 4))).isSome := by
  decide +kernel

-- An obligation index outside the fixed obligations (the reader's `getD` fallback would read it as
-- `.refusal`, index 7) is refused: index 9 re-encodes as 7. Index 8, the last fixed one, is the SSA
-- passes (added in a format `6`, kept in format `7`).
example : (Canonical.codec Obligation).read (Canonical.encode (Sum.inl 9 : Nat ⊕ ExternalPremise)) = none ∧
    (Canonical.codec Obligation).read (Canonical.encode (Sum.inl 7 : Nat ⊕ ExternalPremise)) =
      some .refusal ∧
    (Canonical.codec Obligation).read (Canonical.encode (Sum.inl 8 : Nat ⊕ ExternalPremise)) =
      some .ssaPasses := by decide +kernel

-- A path refusal whose location has its offset past its stop is refused.
example : (Canonical.codec (ConcreteSpec.Core.SourcePath.Location 4)).read
    (Canonical.encode ((1, 2, 3) : Nat × Nat × Nat)) = none := by decide +kernel

/-! ## Format `4`'s manifest values and schema refusals

Format `4` (`Records.format` before `5` and `6`) wrote a manifest value as an integer, a string, or the
index of a kind in `[float, boolean, offsetDateTime, localDateTime, localDate, localTime, array,
inlineTable]` (a boolean without its value), and a schema refusal as an unknown item or a value
refusal of the pin, the SSA work limit or `max-stack-bytes` (no clause-value refusal). Format `6`'s
decoder refuses format `4`'s encoding of a boolean value and of a `max-stack-bytes` float refusal,
and decodes its own encodings of the same values; format `4`'s refusal encoding differs from format
`6`'s. A record of format `4` is refused by its number too (`ConcreteChecks.Evidence.ReplayRefusal`). -/

open ConcreteSpec.Project.Manifest in
/-- Format `4`'s layout of a manifest value. -/
private abbrev FormatFourValue := Int ⊕ String ⊕ Nat

open ConcreteSpec.Project.Manifest in
/-- Format `4`'s layout of a schema refusal. -/
private abbrev FormatFourSchemaError :=
  (Item × ByteSpan) ⊕ (FormatFourValue × ByteSpan) ⊕ (FormatFourValue × ByteSpan) ⊕ (FormatFourValue × ByteSpan)

open ConcreteSpec.Project.Manifest in
example : (Canonical.codec Value).read (Canonical.encode (.inr (.inr 1) : FormatFourValue)) = none ∧
    (Canonical.codec Value).read (Canonical.encode (Value.boolean true)) = some (.boolean true) ∧
    (Canonical.codec SchemaError).read
      (Canonical.encode (.inr (.inr (.inr (.inr (.inr 0), ⟨25, 28⟩))) : FormatFourSchemaError)) = none ∧
    (Canonical.codec SchemaError).read (Canonical.encode (SchemaError.maxStackBytes .float ⟨25, 28⟩)) =
      some (.maxStackBytes .float ⟨25, 28⟩) ∧
    Canonical.encode (.inr (.inr (.inr (.inr (.inr 0), ⟨25, 28⟩))) : FormatFourSchemaError) ≠
      Canonical.encode (SchemaError.maxStackBytes .float ⟨25, 28⟩) := by
  decide +kernel

end ConcreteChecks.Evidence.Records
