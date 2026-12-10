import Concrete.Evidence.Records
import Concrete.Driver.Slice0Registration
import Concrete.Evidence.Replay

/-!
# Record codec controls (R-0743 step 7d.4)

The kernel reads a receipt file and a refusal-certificate file back from their canonical
encodings, and refuses a wrong magic, a trailing byte, a truncation, a component digest of the
wrong width and a refusal whose path location breaks its invariant. The claim is the one the
CLI's registration records (`Driver.cliClaims`), the profile the production profile, and every
digest `Digest.of` of its payload; the other payloads are fixture bytes, so these controls test
the format, not a build's binding (the producers' records are `ConcreteChecks.Evidence.Replay`'s).
-/

namespace ConcreteChecks.Evidence.Records

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Evidence.Records
open Concrete.Certificate Concrete.ImageTheorem

private def key : Driver.InstanceKey := ⟨ConcreteSpec.StageInterface.slice0, .lcb, .checked⟩

private def claim : Driver.ClaimId :=
  ((Driver.cliClaims.claims key).map (·.claim)).getD ⟨key, .anonymous, 0, 0⟩

private def identity : BuildIdentity :=
  ⟨Digest.of .source "fn main() -> u8 { return 20 + 22; }".toUTF8, Digest.of .compiler "fixture compiler".toUTF8,
   Digest.of .spec "fixture specification".toUTF8, "answer.con", ConcreteSpec.Project.supportedLanguage,
   .absent⟩

private def tool : ToolInvocation := ⟨.linker, "ld", "fixture", ["-o", "answer"]⟩

private def certificate : PreLinkCertificate :=
  ⟨identity, ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes,
      Driver.productionSSAWork, [tool]⟩,
    .lcbCompatibility, Digest.of .bir "fixture bir".toUTF8,
    .lcb ⟨"revision", "compiler", Digest.of .lcbFunction "f".toUTF8, Digest.of .lcbJob "j".toUTF8,
      Digest.of .siteTable "s".toUTF8, Digest.of .runtimeInput "r".toUTF8, Digest.of .evidence "adapter".toUTF8,
      Digest.of .evidence "profile".toUTF8,
      Digest.of .assembly "a".toUTF8, Digest.of .assembly "b".toUTF8, Digest.of .objectFile "o".toUTF8,
      Digest.of .objectFile "p".toUTF8⟩,
    [Digest.of .linkInput "o".toUTF8], [⟨tool, Digest.of .tool "ld".toUTF8⟩],
    [⟨0, .frontend, .driverAttested, []⟩, ⟨1, .external .linker, .openPremise "P_linker", [0]⟩], claim⟩

private def receipt : Receipt :=
  ⟨Digest.of .executable "fixture executable".toUTF8, none, certificate,
    Digest.of .preLinkCertificate (Canonical.payload certificate), .driverAttested,
    [⟨0, .finalImage, .driverAttested, []⟩], [⟨.imageCorrespondence, .conditional, [0]⟩], [.linker],
    ["fixture"], []⟩

private def refusal : RefusalCertificate :=
  ⟨Records.format, identity, .target (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork) .birSlots,
    .backendResource "lcb" "slots" 9 8, []⟩

private def bytes : List UInt8 := receiptFile.encode receipt

-- The recorded claim comes from its producer.
example : (Driver.cliClaims.claims key).map (·.claim) = some claim := by decide +kernel

-- The kernel reads a receipt file and a refusal-certificate file back: what it reads re-encodes to
-- exactly the bytes it read.
example : (receiptFile.read bytes).map receiptFile.encode = some bytes := by decide +kernel
example : (refusalFile.read (refusalFile.encode refusal)).map refusalFile.encode =
    some (refusalFile.encode refusal) := by decide +kernel

-- The file starts with the magic, and the pre-link certificate with its claim: after the header of
-- the pair it heads (`node`, tag 0, two children), the claim's encoding.
example : bytes.take Codecs.magic.length = Codecs.magic := by decide +kernel
example : (Canonical.encode certificate).take (3 + (Canonical.encode claim).length) =
    [2, 0, 2] ++ Canonical.encode claim := by decide +kernel

-- A wrong magic, a trailing byte and a truncation are refused.
example : receiptFile.read (bytes.set 0 0x43) = none := by decide +kernel
example : receiptFile.read (bytes ++ [0]) = none := by decide +kernel
example : receiptFile.read bytes.dropLast = none := by decide +kernel

-- Replay refuses a truncated receipt file at its first step, decoding: the checked term returns
-- `false` before selection, whatever the registry and the other inputs.
example : Replay.check (slice0Claims ⟨fun _ _ => True⟩)
    ⟨⟨key.slice, key.route, .x86_64Linux, ImageTheorem.Sanity.answerInput, none, ByteArray.empty, ByteArray.empty,
      ⟨identity.compiler, identity.spec, [], ["fixture"]⟩,
      ⟨Digest.of .objectFile "o".toUTF8, Digest.of .objectFile "p".toUTF8, [], receipt.executable⟩⟩,
      bytes.dropLast⟩ = false := by
  decide +kernel

-- A digest is a byte string of exactly 32 bytes: one byte short is refused.
example : (Canonical.codec (Digest .bir)).read (Canonical.encode (List.replicate 31 (0 : UInt8))) = none ∧
    ((Canonical.codec (Digest .bir)).read (Canonical.encode (Digest.of .bir "x".toUTF8))).isSome := by
  decide +kernel

-- An obligation index outside the fixed obligations (the reader's `getD` fallback would read it as
-- `.refusal`, index 7) is refused: index 8 re-encodes as 7.
example : (Canonical.codec Obligation).read (Canonical.encode (Sum.inl 8 : Nat ⊕ ExternalPremise)) = none ∧
    (Canonical.codec Obligation).read (Canonical.encode (Sum.inl 7 : Nat ⊕ ExternalPremise)) =
      some .refusal := by decide +kernel

-- A path refusal whose location has its offset past its stop is refused.
example : (Canonical.codec (ConcreteSpec.Core.SourcePath.Location 4)).read
    (Canonical.encode ((1, 2, 3) : Nat × Nat × Nat)) = none := by decide +kernel

end ConcreteChecks.Evidence.Records
