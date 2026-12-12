import Concrete.NativeImage.Census.AArch64
import Concrete.NativeImage.Arm64Svc

/-!
# ISA-model fidelity of the vendored DeepMind AArch64 model (R-0746)

**Premise `P_isa_aarch64`** (`Concrete/PremiseCatalog.lean`). It is an assumption about a
processor, which no Lean term describes, so it is stated here in words and never proved:

> An AArch64 processor running a Linux process at EL0 executes every instruction word `w` for
> which `inSubset forms w` holds, where `forms` is the set of reachable encoding forms of the
> slice-0 corpus census (`tests/golden/native_image/census-aarch64-linux.txt`, the `form` rows
> with a nonzero reachable total), as the `inst` rule of the checker's machine step
> `Arm64Svc.Step` does with the vendored model: `Arm64.decode w = some i` with `inDomain i`, then
> `Arm64.execInstWithSvc Arm64.noSyscalls i`. They agree on the state components `observe`
> projects (`X0`–`X30`, `SP`, `PC`, `NZCV`) and on the memory bytes the instruction reads and
> writes, from every state in which the processor raises no data-access or fetch fault.

`inSubset` is decided by encoding fields alone (the census classifier `Census.AArch64.classify`
and `allocated`); it never asks the vendored decoder. The premise therefore includes the claim
that the vendored decoder decodes every word of the subset into the checked domain: a refusal is
a disagreement with the processor, not a word outside the subset.

What it does not cover:
- the `exception` and `udf` classes (`processClass`), so neither the `svc #0` rule nor the UDF
  rule of `Arm64Svc.Step` (Concrete's process model, whose fidelity to Linux is R-0754's
  process-model premise);
- logical immediates with a non-canonical rotation (`nonCanonicalRotation`: a bit of `immr` at or
  above the element size set). The architecture ignores those bits (`DecodeBitMasks` reads
  `immr AND levels`); the vendored decoder refuses the word (`Arm64.decodeBitMasksValid`). The
  exclusion records a known disagreement of the model, not a fidelity claim;
- the encoding classes `allocated` does not vet (it is `false` for them), hence every instruction
  outside the subset, the SIMD and floating-point registers, system registers and every other
  state component of `Arm64.State`;
- faults (the vendored evaluator stops with an `.Exception` status where Linux delivers a
  signal); concurrency, caches and timing.

R-0746 qualifies the premise by differential testing (tests, never counted as proofs): random
instruction vectors over this subset and the slice-0 corpus images are run on an aarch64-linux
processor and from the same images in the model, and the observations are compared
(`ConcreteChecks.NativeImage.IsaConformance`, `scripts/checks/compiler/isa_conformance.lean`).
Until `Concrete.ImageTheorem.nativeReference` registers an aarch64-linux machine (R-0754), no
theorem uses this model as a target's machine; once it does, this premise is the ISA half of
`P_isa` for that target.
-/

namespace Concrete.NativeImage.Arm64Fidelity

open Arm64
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

/-- The state components the premise covers, as the vendored model holds them. Memory is covered
byte by byte through `Arm64Svc.readable`, not in this record. -/
structure Observed where
  /-- `X0`–`X30`, in register order. -/
  x : List (BitVec 64)
  sp : BitVec 64
  pc : BitVec 64
  /-- `N`, `Z`, `C`, `V`, in that order. -/
  nzcv : Bool × Bool × Bool × Bool
  deriving DecidableEq, Repr

/-- The covered components of a vendored state. -/
def observe (s : State) : Observed where
  x := (List.range 31).map fun i => s.readReg64 (.gpr (BitVec.ofNat 5 i))
  sp := s.sp
  pc := s.pc
  nzcv := (s.pstate.n, s.pstate.z, s.pstate.c, s.pstate.v)

theorem observe_x_length (s : State) : (observe s).x.length = 31 := by simp [observe]

end Concrete.NativeImage.Arm64Fidelity
