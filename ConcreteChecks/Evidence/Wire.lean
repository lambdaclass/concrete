import Concrete.Evidence.Wire

/-!
# Wire primitive controls (R-0743 step 7d.4)

For each primitive of the canonical wire format (numbers, byte strings, text), the kernel decodes
a canonical encoding back and refuses a non-canonical byte string that a decoder lenient in that
one rule would accept. The LEB128 reader itself (`natRead`) is lenient; the controls show that the
codec refuses what the reader alone would read.
-/

namespace ConcreteChecks.Evidence.Wire

open Concrete.Evidence.Wire Codec

-- Numbers: one byte below 128, continuation bytes above.
example : nat.encode 0 = [0] ∧ nat.encode 127 = [127] ∧ nat.encode 128 = [0x80, 1] ∧
    nat.encode 300 = [0xac, 0x02] := by decide +kernel
example : nat.read [0xac, 0x02] = some 300 := by decide +kernel
-- Overlong forms: the lenient reader reads them as the same numbers, the codec refuses them.
example : natRead 0 1 2 [0x80, 0x00] = some (0, []) ∧ nat.read [0x80, 0x00] = none ∧
    natRead 0 1 3 [0xac, 0x82, 0x00] = some (300, []) ∧ nat.read [0xac, 0x82, 0x00] = none := by
  decide +kernel
-- A continuation byte with nothing after it, and an empty input.
example : nat.read [0x80] = none ∧ nat.read [] = none := by decide +kernel
-- The reader's fuel is a width bound: a two-byte number is not read within one byte.
example : natRead 0 1 1 [0xac, 0x02] = none ∧ natRead 0 1 2 [0xac, 0x02] = some (300, []) := by
  decide +kernel

-- Byte strings: the length, then the bytes; a length beyond the input is refused.
example : bytes.encode [7, 9] = [2, 7, 9] ∧ bytes.read [2, 7, 9] = some [7, 9] := by decide +kernel
example : bytes.read [3, 7, 9] = none ∧ bytes.read [2, 7, 9, 0] = none := by decide +kernel

-- Text: valid UTF-8 only.
example : utf8Decode [0xC3, 0xA9] = some "é" := by decide +kernel
example : utf8Decode [0xC0, 0xAF] = none ∧ utf8Decode [0xFF] = none := by decide +kernel

-- Text: a surrogate (ED A0 80), a scalar above U+10FFFF (F4 90 80 80) and a truncated sequence
-- (E2 82) are refused; a four-byte scalar is accepted.
example : utf8Decode [0xED, 0xA0, 0x80] = none ∧ utf8Decode [0xF4, 0x90, 0x80, 0x80] = none ∧
    utf8Decode [0xE2, 0x82] = none := by decide +kernel
example : utf8Decode [0xF0, 0x9F, 0x98, 0x80] = some (String.singleton (Char.ofNat 0x1F600)) := by
  decide +kernel

-- Text: the kernel decodes 8 KiB in linear time (`utf8Valid`, a loop, and the bytes themselves as
-- the text), both one-byte and four-byte scalars, and the decoded text is forced: its size, a
-- comparison and a round trip to bytes. (`String.length` is not used: it decodes scalars by
-- well-founded recursion, which the kernel does not evaluate efficiently.) It refuses the text when
-- its last byte is invalid.
example : (utf8Decode (List.replicate 8192 0x61)).map (·.utf8ByteSize) = some 8192 := by
  decide +kernel
example : (utf8Decode (List.replicate 8192 0x61)).map (· == "x") = some false := by
  decide +kernel
example : (utf8Decode (List.replicate 2048 [0xF0, 0x9F, 0x98, 0x80]).flatten).map (·.utf8ByteSize) =
    some 8192 := by
  decide +kernel
example : (utf8Decode (List.replicate 8192 0x61)).map (·.toUTF8.data.toList) =
    some (List.replicate 8192 0x61) := by
  decide +kernel
example : utf8Decode (List.replicate 8191 0x61 ++ [0xFF]) = none := by decide +kernel

end ConcreteChecks.Evidence.Wire
