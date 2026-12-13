import Concrete.NativeImage.Arm64Fidelity.Subset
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
and `allocated`), in `Concrete.NativeImage.Arm64Fidelity.Subset`, a module whose import closure
holds no module of the vendored model (checked by the import fidelity gate), so it cannot ask the
vendored decoder. The premise therefore includes the claim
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
`Concrete.ImageTheorem.nativeReference` registers the aarch64-linux machine (R-0754,
`Concrete.NativeImage.Arm64ProcessLink.machine`, whose steps are `Arm64Process.step` over
`Arm64Svc.Step`), so this premise is the ISA half of `P_isa` for that target. The conformance
runs qualify it only on the vectors and corpus images they execute.
-/

namespace Concrete.NativeImage.Arm64Fidelity

open Arm64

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
