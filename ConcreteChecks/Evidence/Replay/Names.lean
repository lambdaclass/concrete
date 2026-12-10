import ConcreteChecks.Evidence.Records

/-!
# Kernel replay controls: name components in a record (R-0743 step 7d.4)

The canonical name codec's refusals (`ConcreteChecks.Evidence.Tree`), on the record path: the
format controls' receipt file (`ConcreteChecks.Evidence.Records.sampleFile`, whose claim is the
CLI's registered checked LCB claim) with the last component of its claim's statement
(`Concrete.Premises.Slice0SourceToLCB`) replaced by another encoding. A valid component of the same
length decodes, to the receipt naming the other statement, so the splice reaches the claim's name; a
component that is not valid UTF-8, and one tagged neither string nor number, are refused by the
receipt file's decoder, and the checked term refuses those files for every registry and input
(`Replay.check_unread`).

The receipt is the format controls' rather than the producer's: its digests are fixtures, so the
kernel decodes it in well under a second, where decoding the produced receipt's file forces every
SHA-256 the producer recorded (19.7 s and 5.4 GB for the decoding alone, measured in round 9).
-/

namespace ConcreteChecks.Evidence.Replay

open Concrete Concrete.Evidence Concrete.Evidence.Wire Concrete.Certificate Concrete.ImageTheorem

/-- `bytes` with its first occurrence of `old` replaced by `new`. -/
private def splice (old new : List UInt8) : List UInt8 → List UInt8
  | [] => []
  | b :: rest => if old.isPrefixOf (b :: rest) then new ++ (b :: rest).drop old.length else b :: splice old new rest

/-- The claim statement's last component, as the name codec writes it: a string component. -/
private def component : List UInt8 := Canonical.encode (Sum.inl "Slice0SourceToLCB" : String ⊕ Nat)

/-- The sample receipt's file with the claim statement's last component replaced by `new`. -/
private def renamed (new : List UInt8) : List UInt8 := splice component new ConcreteChecks.Evidence.Records.sampleFile

/-- A string component that is valid UTF-8, of the same length. -/
private def valid : List UInt8 := Canonical.encode (Sum.inl "Slice0SourceToLCX" : String ⊕ Nat)

/-- The component's string as bytes whose first two are not valid UTF-8 (`C0 AF`, an overlong
`/`), in a string component of the same length. -/
private def invalid : List UInt8 :=
  splice (Canonical.encode "Slice0SourceToLCB") (Canonical.encode (0xC0 :: 0xAF :: "ice0SourceToLCB".toUTF8.data.toList))
    component

/-- The component with its tag byte set to `2`: the codec tags a string component `0` and a number
component `1`. -/
private def untagged : List UInt8 := component.set 1 2

set_option maxRecDepth 100000

-- The tags: a string component's second byte is `0`, a number component's is `1`.
example : component.take 2 = [2, 0] ∧ (Canonical.encode (Sum.inr 5 : String ⊕ Nat)).take 2 = [2, 1] := by
  decide +kernel

-- A valid component decodes: the record read back names the other statement, and the receipt is
-- otherwise the sample one.
example : (Records.receiptFile.read (renamed valid)).map (·.certificate.claim.statement) =
      some `Concrete.Premises.Slice0SourceToLCX ∧
    (Records.receiptFile.read (renamed valid)).map
        (fun r => Canonical.encode { r with certificate :=
          { r.certificate with claim := ConcreteChecks.Evidence.Records.sampleReceipt.certificate.claim } }) =
      some (Canonical.encode ConcreteChecks.Evidence.Records.sampleReceipt) := by
  decide +kernel

private theorem invalid_unread : Records.receiptFile.read (renamed invalid) = none := by decide +kernel
private theorem untagged_unread : Records.receiptFile.read (renamed untagged) = none := by decide +kernel

-- A component that is not valid UTF-8 is refused by the receipt file's decoder, and the checked term
-- refuses the file, for every registry and input.
example (registry : ClaimRegistry) (i : Replay.BuildInputs) :
    Records.receiptFile.read (renamed invalid) = none ∧ Replay.check registry ⟨i, renamed invalid⟩ = false :=
  ⟨invalid_unread, Replay.check_unread invalid_unread⟩

-- A component tagged neither string nor number is refused by the receipt file's decoder, and the
-- checked term refuses the file, for every registry and input.
example (registry : ClaimRegistry) (i : Replay.BuildInputs) :
    Records.receiptFile.read (renamed untagged) = none ∧ Replay.check registry ⟨i, renamed untagged⟩ = false :=
  ⟨untagged_unread, Replay.check_unread untagged_unread⟩

end ConcreteChecks.Evidence.Replay
