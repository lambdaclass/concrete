import Concrete.Evidence.Tree

/-!
# Canonical tree controls (R-0743 step 7d.4, ISS-0160)

The kernel reads a canonical tree encoding back, and refuses byte strings that a reader lenient
in one rule would accept: an overlong number inside a tree, an unknown tree tag, a node with the
wrong number of children for its type, a trailing byte, and a tree whose value re-encodes
differently. The scan refuses a byte string that runs past the input. A byte string has exactly one encoding (there is no `Canonical UInt8`). The limits
(`Tree.within`) accept a tree exactly at each bound and refuse it one past the bound, for the
length, the width of a number, the count of a node's children and the nesting of nodes; each
negative control is within every other bound, so only its own bound refuses it.
-/

namespace ConcreteChecks.Evidence.Tree

open Concrete.Evidence.Wire

-- Round trip through the kernel, for a nested composite.
example : (Canonical.codec (List (Nat × String))).read (Canonical.encode [(3, "ab"), (300, "é")]) =
    some [(3, "ab"), (300, "é")] := by decide +kernel

-- The exact bytes of a number, of `none`, of `some 7` and of a byte string: a `List UInt8` is a
-- `bytes` leaf, not a list of numbers.
example : Canonical.encode (5 : Nat) = [0, 5] ∧ Canonical.encode (none : Option Nat) = [2, 0, 0] ∧
    Canonical.encode (some 7 : Option Nat) = [2, 1, 1, 0, 7] ∧
    Canonical.encode ([7, 9] : List UInt8) = 1 :: Codec.bytes.encode [7, 9] := by decide +kernel

-- An overlong number inside a tree, an unknown tree tag and an empty input are refused.
example : (Canonical.codec Nat).read [0, 0x85, 0] = none ∧ (Canonical.codec Nat).read [3, 5] = none ∧
    (Canonical.codec Nat).read [] = none := by decide +kernel

-- `some` with two children, a trailing byte, and a Boolean out of range are refused.
example : (Canonical.codec (Option Nat)).read [2, 1, 2, 0, 7, 0, 7] = none ∧
    (Canonical.codec (Option Nat)).read [2, 1, 1, 0, 7, 0] = none ∧
    (Canonical.codec Bool).read [0, 2] = none := by decide +kernel

-- Invalid UTF-8 in text is refused.
example : (Canonical.codec String).read [1, 1, 0xff] = none := by decide +kernel

-- A dependent pair writes its index: the same value at two indices has two encodings.
example : Canonical.encode (⟨8, "x"⟩ : Σ _ : Nat, String) ≠ Canonical.encode (⟨16, "x"⟩ : Σ _ : Nat, String) := by
  decide +kernel

-- A name: its components from the root, a string on the left and a number on the right.
example : (Canonical.codec Lean.Name).read (Canonical.encode `Concrete.Premises.Slice0SourceToLCB) =
    some `Concrete.Premises.Slice0SourceToLCB := by decide +kernel

-- A name component that is not valid UTF-8 (`C0 AF`) is refused, and so is a component tagged
-- neither string (`0`) nor number (`1`). The same refusals on the record path, in a produced receipt's
-- file: `ConcreteChecks.Evidence.Replay.Names`.
example : (Canonical.codec Lean.Name).read [2, 0, 1, 2, 0, 1, 1, 1, 0x61] = some `a ∧
    (Canonical.codec Lean.Name).read [2, 0, 1, 2, 0, 1, 1, 2, 0xC0, 0xAF] = none ∧
    (Canonical.codec Lean.Name).read [2, 0, 1, 2, 2, 1, 1, 1, 0x61] = none := by decide +kernel

/-! ## Limits -/

/-- Small limits, so that each bound is reached by a short tree. -/
private def limits : Tree.Limits := ⟨32, 2, 3, 2⟩

-- Width: a number of two LEB128 bytes is within width 2, one of three bytes is not.
example : Tree.within limits (Canonical.encode (16383 : Nat)) = true ∧
    Tree.within limits (Canonical.encode (16384 : Nat)) = false := by decide +kernel

-- Count: a node with three children is within count 3, one with four is not.
example : Tree.within limits (Canonical.encode [1, 2, 3]) = true ∧
    Tree.within limits (Canonical.encode [1, 2, 3, 4]) = false := by decide +kernel

-- Depth: two nested nodes are within depth 2, three are not.
example : Tree.within limits (Canonical.encode (some (some 0) : Option (Option Nat))) = true ∧
    Tree.within limits (Canonical.encode (some (some (some 0)) : Option (Option (Option Nat)))) = false := by
  decide +kernel

-- Length: a byte string whose tree is 32 bytes long is within 32 bytes, one of 33 is not.
example : (Canonical.encode (List.replicate 30 (0 : UInt8))).length = 32 ∧
    Tree.within limits (Canonical.encode (List.replicate 30 (0 : UInt8))) = true ∧
    Tree.within limits (Canonical.encode (List.replicate 31 (0 : UInt8))) = false := by decide +kernel

-- The scan refuses an unknown tag, an input that ends early and anything after the root.
example : Tree.within limits [3] = false ∧ Tree.within limits [2, 0, 1] = false ∧
    Tree.within limits [0, 5, 0] = false := by decide +kernel

-- A byte string that runs past the input: `[1, 5, 1]` declares five bytes and has one. The same
-- leaf with its five bytes is within every bound, so only the early end refuses it.
example : Tree.within limits [1, 5, 1] = false ∧ Tree.within limits [1, 5, 1, 2, 3, 4, 5] = true := by
  decide +kernel

end ConcreteChecks.Evidence.Tree
