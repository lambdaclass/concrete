import Concrete.Evidence.Wire

/-!
# Wire format controls (R-0743 step 7d.4, round 1)

For each primitive of the canonical wire format, the kernel decodes a canonical encoding back and
refuses a non-canonical byte string that a decoder lenient in that one rule would accept.
-/

namespace ConcreteChecks.Evidence.Wire

open Concrete.Evidence.Wire Codec

-- Numbers: one byte below 128, continuation bytes above; overlong forms refused.
example : nat.encode 0 = [0] ∧ nat.encode 127 = [127] ∧ nat.encode 128 = [0x80, 1] ∧
    nat.encode 300 = [0xac, 0x02] := by decide +kernel
example : nat.read [0xac, 0x02] = some 300 := by decide +kernel
example : nat.read [0x80, 0x00] = none ∧ nat.read [0xac, 0x82, 0x00] = none := by decide +kernel
-- A continuation byte with nothing after it, and an empty input.
example : nat.read [0x80] = none ∧ nat.read [] = none := by decide +kernel

-- Booleans, sums and options: tags 0 and 1 only.
example : bool.read [1] = some true ∧ bool.read [2] = none := by decide +kernel
example : (sum nat bool).read [1, 1] = some (.inr true) ∧ (sum nat bool).read [2, 1] = none := by
  decide +kernel
example : (option nat).read [0] = some none ∧ (option nat).read [1, 5] = some (some 5) ∧
    (option nat).read [2, 5] = none := by decide +kernel
-- `none` followed by slack.
example : (option nat).read [0, 5] = none := by decide +kernel

-- Text: valid UTF-8 only.
example : string.read [2, 0xC3, 0xA9] = some "é" := by decide +kernel
example : string.read [2, 0xC0, 0xAF] = none ∧ string.read [1, 0xFF] = none := by decide +kernel
-- A length beyond the input.
example : string.read [3, 0x61] = none := by decide +kernel

-- Text: a surrogate (ED A0 80), a scalar above U+10FFFF (F4 90 80 80) and a truncated sequence
-- (E2 82) are refused; a four-byte scalar is accepted.
example : string.read [3, 0xED, 0xA0, 0x80] = none ∧ string.read [4, 0xF4, 0x90, 0x80, 0x80] = none ∧
    string.read [2, 0xE2, 0x82] = none := by decide +kernel
example : string.read [4, 0xF0, 0x9F, 0x98, 0x80] = some (String.singleton (Char.ofNat 0x1F600)) := by decide +kernel

-- Text: the kernel decodes an 8 KiB name in linear time (`utf8Valid`, structural, and the bytes
-- themselves as the text), both one-byte and four-byte scalars, and the decoded text is forced:
-- its size, a comparison and a round trip through the encoder. (`String.length` is not used: it
-- decodes scalars by well-founded recursion, which the kernel does not evaluate efficiently.) It refuses the name when its last
-- byte is invalid.
example : (string.read (natBytes 8192 ++ List.replicate 8192 0x61)).map (·.utf8ByteSize) = some 8192 := by
  decide +kernel
example : (string.read (natBytes 8192 ++ List.replicate 8192 0x61)).map (· == "x") = some false := by
  decide +kernel
example : (string.read (natBytes 8192 ++ (List.replicate 2048 [0xF0, 0x9F, 0x98, 0x80]).flatten)).map
    (·.utf8ByteSize) = some 8192 := by
  decide +kernel
example : (string.read (natBytes 8192 ++ List.replicate 8192 0x61)).map string.encode =
    some (natBytes 8192 ++ List.replicate 8192 0x61) := by
  decide +kernel
example : string.read (natBytes 8192 ++ List.replicate 8191 0x61 ++ [0xFF]) = none := by decide +kernel

-- Bit vectors: values below the bound only.
example : (bitVec 8).read [0xff, 0x01] = some 255 ∧ (bitVec 8).read [0x80, 0x02] = none := by
  decide +kernel

-- Fixed width: exactly the width, no length prefix.
example : ((fixed 2 (by decide)).read [7, 9]).map (·.val) = some [7, 9] := by decide +kernel
example : (fixed 2 (by decide)).read [7] = none ∧ (fixed 2 (by decide)).read [7, 9, 0] = none := by
  decide +kernel

-- Lists: a count beyond the input stops when the input runs out.
example : (list nat).read [2, 1, 2] = some [1, 2] ∧ (list nat).read [0xff, 0xff, 0xff, 0x7f, 1] = none := by
  decide +kernel

end ConcreteChecks.Evidence.Wire
