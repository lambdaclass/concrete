import Concrete.NativeImage.Census.AArch64

/-!
# The instruction subset of premise `P_isa_aarch64`, by encoding fields (R-0746)

The encoding-field half of the premise stated in `Concrete.NativeImage.Arm64Fidelity`: which words
the premise covers (`inSubset`), decided by the census classifier (`Census.AArch64.classify`) and
the Arm Architecture Reference Manual's allocation rules alone.

**This module does not import the vendored model** (`vendor/deepmind-arm64`, the `Arm64`
library), directly or through another module, so nothing here can consult its decoder. The
differential generator (`ConcreteChecks.NativeImage.IsaGenerator`) builds on it under the same
rule. Both are rows of `scripts/checks/compiler/import_fidelity_isolated.tsv`, which the import
fidelity gate (`scripts/checks/compiler/import_fidelity.sh`, mode `isolated`) checks against each
module's import closure as Lean records it in the `.olean` files.
-/

namespace Concrete.NativeImage.Arm64Fidelity

open Concrete.NativeImage.Census.AArch64 (bits classify)

/-- The census class of a form name: its first word. -/
def formClass (form : String) : String := (form.splitOn " ").headD ""

/-- The classes of the process-model rules of `Arm64Svc.Step` (`svc #0`, UDF), with the other
exception-generating words: outside the premise. -/
def processClass (c : String) : Bool := c == "udf" || c == "exception"

/-- `N:NOT(imms)` of a logical-immediate word (`N` at bit 22, `imms` at bits 15..10); its highest
set bit is `DecodeBitMasks`'s `len`. -/
def bitmaskSelector (w : Nat) : Nat := 64 * bits w 22 22 + (63 - bits w 15 10)

/-- A logical-immediate word that the Arm Architecture Reference Manual's `DecodeBitMasks` (with
`immediate` true) does not leave UNDEFINED: not a 32-bit word (`sf = 0`) with `N = 1`;
`len = HighestSetBit(N:NOT(imms)) ≥ 1`; and `imms AND levels ≠ levels` for `levels = Ones(len)`. -/
def logicalImmAllocated (w : Nat) : Bool :=
  let len := Nat.log2 (bitmaskSelector w)
  !(bits w 31 31 == 0 && bits w 22 22 == 1) && 1 ≤ len && bits w 15 10 % 2 ^ len != 2 ^ len - 1

/-- A logical-immediate word whose `immr` (bits 21..16) has a bit at or above the element size
`2 ^ len` set: the architecture ignores those bits, the vendored decoder refuses the word. -/
def nonCanonicalRotation (w : Nat) : Bool :=
  bits w 21 16 / 2 ^ Nat.log2 (bitmaskSelector w) != 0

/-- **The encoding fields the premise requires** of a word of census class `c`: no reserved or
unallocated encoding the classifier itself does not refuse (Arm DDI 0487, C4.1), for the classes
the premise vets; `false` for every other class. -/
def allocated (c : String) (w : Nat) : Bool :=
  let sf := bits w 31 31
  match c with
  | "addsub.imm" | "adr" | "movewide" | "branch.imm" | "cbz" | "tbz" | "hint" => true
  -- `imm3 > 4` is reserved.
  | "addsub.ext" => bits w 12 10 ≤ 4
  -- `shift = 11` is reserved, and so is a 32-bit word with `imm6 ≥ 32`.
  | "addsub.shift" => bits w 23 22 != 3 && (sf == 1 || bits w 15 15 == 0)
  | "logical.shift" => sf == 1 || bits w 15 15 == 0
  | "logical.imm" => logicalImmAllocated w && !nonCanonicalRotation w
  -- `o1 = 1` is unallocated; `o0 = 1` is `BC.cond` (FEAT_HBC), not vetted.
  | "b.cond" => bits w 24 24 == 0 && bits w 4 4 == 0
  -- `S = 1` and `op2 ≥ 2` are unallocated.
  | "csel" => bits w 29 29 == 0 && bits w 11 11 == 0
  -- `br`, `blr` and `ret`, without pointer authentication.
  | "branch.reg" => bits w 24 21 ≤ 2 && bits w 20 16 == 31 && bits w 15 10 == 0 && bits w 4 0 == 0
  -- General-register forms; `opc = 11` with `size ≥ 10` is unallocated.
  | "ldst.uimm" => bits w 26 26 == 0 && !(bits w 23 22 == 3 && 2 ≤ bits w 31 30)
  | _ => false

/-- **The instruction subset the premise covers**: a word whose census form
(`Census.AArch64.classify`) is one of `forms`, whose class is not a process-model class
(`processClass`), and whose encoding fields `allocated` accepts. Encoding fields alone decide it:
the vendored decoder is not consulted. -/
def inSubset (forms : List String) (w : BitVec 32) : Bool :=
  match classify w.toNat with
  | none => false
  | some form =>
    forms.contains form && !processClass (formClass form) && allocated (formClass form) w.toNat

end Concrete.NativeImage.Arm64Fidelity
