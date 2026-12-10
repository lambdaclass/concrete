import Concrete.NativeImage.Arm64Svc

/-!
# Controls for the aarch64-linux `svc #0` relation (R-0754)

Each control fails if exactly the property it names is lost from `Concrete.NativeImage.Syscall` or
`Concrete.NativeImage.Arm64Svc`:

- the two accepted numbers stay accepted, and on x86-64 the port's numbers are its own;
- `exit` (93) and `rt_sigprocmask` (135), both of which the musl-linked aarch64 images of rounds 2
  to 5 reached (the musl comparison builds still do), are refused on aarch64: adding either to
  `Syscall.decode` breaks exactly that control;
- the widths Linux reads: `x8 = 0x100000040` is `write` (the number is an `int`), and
  `x0 = 0x100000002` writes to fd 2 (the descriptor is an `unsigned int`), whose bytes therefore
  extend stderr (`wide_fd_stderr`); reading either register whole breaks exactly that control;
- `brk #1`, which the vendored evaluator turns into `.Exited 101`, has no machine step
  (`brk1_no_step`), and `udf #0` steps only to `SIGILL` (`udf0_sigill`).

How much a `write` may deliver and what it returns are theorems for every input
(`Syscall.WriteOutcome.count_le`, `ret_failed_gt`, `Arm64Svc.write_step`), so they have no fixture
control here.
-/

namespace ConcreteChecks.NativeImage.SvcControls

open Concrete.NativeImage Concrete.NativeImage.Arm64Svc
open Arm64
open Arm64.Reg (x0 x8)

theorem accepts_write : Syscall.decode .aarch64 64 1 0 0 = some (.write 1 0 0) := by decide
theorem accepts_exitGroup : Syscall.decode .aarch64 94 7 0 0 = some (.exitGroup 7) := by decide
theorem x86_numbers : Syscall.decode .x86_64 1 2 3 4 = some (.write 2 3 4) ∧
    Syscall.decode .x86_64 231 9 0 0 = some (.exitGroup 9) ∧ Syscall.decode .x86_64 64 1 0 0 = none := by
  decide

theorem refuses_exit (s : State) (h : s.readReg64 x8 = 93#64) : call s = none := by
  rw [call_none_iff, h]; decide

theorem refuses_rt_sigprocmask (s : State) (h : s.readReg64 x8 = 135#64) : call s = none := by
  rw [call_none_iff, h]; decide

/-- A number register with upper bits set still selects `write`. -/
theorem wide_nr_write (s : State) (h : s.readReg64 x8 = 0x100000040#64) :
    call s = some (.write (Syscall.low32 (s.readReg64 x0).toNat) (s.readReg64 .x1).toNat
      (s.readReg64 .x2).toNat) := by
  simp only [call, h]; rfl

/-- A descriptor register with upper bits set writes to the descriptor in its low 32 bits. -/
theorem wide_fd (s : State) (h8 : s.readReg64 x8 = 64#64) (h0 : s.readReg64 x0 = 0x100000002#64) :
    call s = some (.write 2 (s.readReg64 .x1).toNat (s.readReg64 .x2).toNat) := by
  simp only [call, h8, h0]; rfl

/-- **So its bytes extend stderr.** -/
theorem wide_fd_stderr (s : State) (h8 : s.readReg64 x8 = 64#64) (h0 : s.readReg64 x0 = 0x100000002#64)
    {page : Nat} {s' : State} (h : SvcStep page s s') :
    (∃ o bytes, s' = afterWrite s 2 bytes o ∧ s'.stderrBytes = s.stderrBytes ++ bytes.map (·.toBitVec)) ∨
      s' = s.setStatus (.Signaled (BitVec.ofNat 7 Syscall.sigpipe)) := by
  rcases write_step h (wide_fd s h8 h0) with ⟨o, bytes, -, -, -, -, rfl, -⟩ | e
  · exact .inl ⟨o, bytes, rfl, ((write_streams s 2 bytes o).2.1 rfl).1⟩
  · exact .inr e

/-- **`brk #1` has no machine step**, though the vendored evaluator alone exits 101 there. -/
theorem brk1_no_step {page : Nat} (s s' : State) (hf : fetch s = some 0xd4200020#32) :
    ¬ Step page s s' := fun h =>
  absurd (system_step (imm := 1#16) (h := true) hf (by decide +kernel) (by decide) h).1 (by decide)

/-- **`udf #0` kills the process with `SIGILL`**, and nothing else. -/
theorem udf0_sigill {page : Nat} (s : State) (run : s.status = .Running) (hf : fetch s = some 0#32) :
    Step page s (s.setStatus sigillStatus) ∧
      ∀ s', Step page s s' → s' = s.setStatus sigillStatus := by
  refine ⟨.undefined run hf rfl, fun s' h => ?_⟩
  cases h with
  | svc _ hf' hu => rw [hf] at hf'; cases hf'; cases hu
  | inst _ hf' hu => rw [hf] at hf'; cases hf'; cases hu
  | undefined => rfl

end ConcreteChecks.NativeImage.SvcControls
