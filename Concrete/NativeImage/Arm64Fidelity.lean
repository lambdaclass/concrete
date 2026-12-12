import Concrete.NativeImage.Census.AArch64
import Concrete.NativeImage.Arm64Svc

/-!
# ISA-model fidelity of the vendored DeepMind AArch64 model (R-0746)

**Premise `P_isa_aarch64`** (`Concrete/PremiseCatalog.lean`). It is an assumption about a
processor, which no Lean term describes, so it is stated here in words and never proved:

> An AArch64 processor running a Linux process at EL0 executes every instruction word `w` for
> which `inSubset forms w` holds, where `forms` is the set of reachable encoding forms of the
> slice-0 corpus census (`tests/golden/native_image/census-aarch64-linux.txt`, the `form` rows
> with a nonzero reachable total), as the checker's machine step `Arm64Svc.Step` does with the
> vendored model (`Arm64.decode`, then `Arm64.execInstWithSvc Arm64.noSyscalls`), on the state
> components `observe` projects (`X0`–`X30`, `SP`, `PC`, `NZCV`) and on the memory bytes the
> instruction reads and writes, from every state in which neither executes a data-access or
> fetch fault.

What it does not cover: the `svc #0` rule and the UDF rule of `Arm64Svc.Step` (those are
Concrete's process model, whose fidelity to Linux is R-0754's process-model premise);
instructions outside the subset (the SIMD and floating-point registers, system registers and
every other state component of `Arm64.State`); faults (the vendored evaluator stops with an
`.Exception` status where Linux delivers a signal); concurrency, caches and timing.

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
open Concrete.NativeImage.Arm64Svc

/-- **The instruction subset the premise covers**: a word whose census form (`Census.AArch64.classify`)
is one of `forms` and on which the machine step `Arm64Svc.Step` has a rule: a UDF word, or a word
the vendored decoder decodes to `svc #0` or to an instruction in the checked Linux domain. -/
def inSubset (forms : List String) (w : BitVec 32) : Bool :=
  match Census.AArch64.classify w.toNat with
  | none => false
  | some form =>
    forms.contains form && (udfWord w ||
      match Arm64.decode w with
      | some i => decide (i = svc0) || inDomain i
      | none => false)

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
