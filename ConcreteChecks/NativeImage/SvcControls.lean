import Concrete.NativeImage.Arm64Svc

/-!
# Controls for the aarch64-linux `svc #0` relation (R-0754)

Each control fails if exactly the property it names is lost from `Concrete.NativeImage.Syscall` or
`Concrete.NativeImage.Arm64Svc`:

- the two accepted numbers stay accepted, and on x86-64 the port's numbers are its own;
- `exit` (93) and `rt_sigprocmask` (135), both of which the committed musl-linked aarch64 images
  reach (`tests/golden/native_image/census-aarch64-linux.txt`), are refused on aarch64: adding
  either to `Syscall.decode` breaks exactly that control.

How much a `write` may deliver and what it returns are theorems for every input
(`Syscall.WriteOutcome.count_le`, `ret_failed_gt`, `Arm64Svc.write_step`), so they have no fixture
control here.
-/

namespace ConcreteChecks.NativeImage.SvcControls

open Concrete.NativeImage Concrete.NativeImage.Arm64Svc
open Arm64
open Arm64.Reg (x8)

theorem accepts_write : Syscall.decode .aarch64 64 1 0 0 = some (.write 1 0 0) := by decide
theorem accepts_exitGroup : Syscall.decode .aarch64 94 7 0 0 = some (.exitGroup 7) := by decide
theorem x86_numbers : Syscall.decode .x86_64 1 2 3 4 = some (.write 2 3 4) ∧
    Syscall.decode .x86_64 231 9 0 0 = some (.exitGroup 9) ∧ Syscall.decode .x86_64 64 1 0 0 = none := by
  decide

theorem refuses_exit (s : State) (h : s.readReg64 x8 = 93#64) : call s = none := by
  rw [call_none_iff, h]; decide

theorem refuses_rt_sigprocmask (s : State) (h : s.readReg64 x8 = 135#64) : call s = none := by
  rw [call_none_iff, h]; decide

end ConcreteChecks.NativeImage.SvcControls
