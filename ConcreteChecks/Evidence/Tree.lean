import Concrete.Evidence.Tree

/-!
# Canonical tree controls (R-0743 step 7d.4, ISS-0160)

The kernel reads a canonical tree encoding back, and refuses byte strings that a reader lenient
in one rule would accept: an overlong number inside a tree, an unknown tree tag, a node with the
wrong number of children for its type, a trailing byte, and a tree whose value re-encodes
differently.
-/

namespace ConcreteChecks.Evidence.Tree

open Concrete.Evidence.Wire

-- Round trip through the kernel, for a nested composite.
example : (Canonical.codec (List (Nat × String))).read (Canonical.encode [(3, "ab"), (300, "é")]) =
    some [(3, "ab"), (300, "é")] := by decide +kernel

-- The exact bytes of a number, of `none` and of `some 7`.
example : Canonical.encode (5 : Nat) = [0, 5] ∧ Canonical.encode (none : Option Nat) = [2, 0, 0] ∧
    Canonical.encode (some 7 : Option Nat) = [2, 1, 1, 0, 7] := by decide +kernel

-- An overlong number inside a tree, an unknown tree tag and an empty input are refused.
example : (Canonical.codec Nat).read [0, 0x85, 0] = none ∧ (Canonical.codec Nat).read [3, 5] = none ∧
    (Canonical.codec Nat).read [] = none := by decide +kernel

-- `some` with two children, a trailing byte, and a Boolean out of range are refused.
example : (Canonical.codec (Option Nat)).read [2, 1, 2, 0, 7, 0, 7] = none ∧
    (Canonical.codec (Option Nat)).read [2, 1, 1, 0, 7, 0] = none ∧
    (Canonical.codec Bool).read [0, 2] = none := by decide +kernel

-- Invalid UTF-8 in text and a byte out of range are refused.
example : (Canonical.codec String).read [1, 1, 0xff] = none ∧
    (Canonical.codec UInt8).read [0, 0x80, 0x02] = none := by decide +kernel

-- A dependent pair writes its index: the same value at two indices has two encodings.
example : Canonical.encode (⟨8, 3⟩ : Σ w : Nat, BitVec w) ≠ Canonical.encode (⟨16, 3⟩ : Σ w : Nat, BitVec w) := by
  decide +kernel

end ConcreteChecks.Evidence.Tree
