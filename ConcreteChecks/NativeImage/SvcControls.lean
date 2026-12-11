import Concrete.NativeImage.Arm64Svc

/-!
# Controls for the aarch64-linux `svc #0` relation (R-0754)

These controls check fixed instances of `Concrete.NativeImage.Syscall` and
`Concrete.NativeImage.Arm64Svc`:

- `Syscall.decode` accepts the two numbers on aarch64 and the x86-64 port's numbers on x86-64;
- `exit` (93) and `rt_sigprocmask` (135), both of which the musl-linked aarch64 images of rounds 2
  to 5 reached (the musl comparison builds still do), are refused on aarch64: `call s = none` when
  `x8` holds either number;
- the widths: with `x8 = 0x100000040`, `call` decodes `write` (`wide_nr_write`: the number is
  truncated to 32 bits), and with `x8 = 64` and `x0 = 0x100000002`, it decodes a `write` to fd 2
  (`wide_fd`: the descriptor is truncated to 32 bits), so every `SvcStep` successor's trace extends
  the state's by bytes written to stderr (`wide_fd_stderr`);
- `brk #1`, which the vendored evaluator turns into `.Exited 101`, has no machine step
  (`brk1_no_step`), nor have `DC ZVA`, `MRS x0, DCZID_EL0`, `WFI` and `DMB ISH`
  (`systemWords_no_step`, for the listed encodings). That `NOP`, the allow-list's one entry,
  steps, and that a UDF word steps to `SIGILL`, are controlled on parsed executions instead (`RunControls.answer_nop_steps`,
  `RunControls.udf_patched_executes`, `RunControls.udf_patched_sigill`).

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

/-- With `x8 = 0x100000040` (bit 32 set above the `write` number 64), `call` decodes `write`: the
number is truncated to its low 32 bits. One fixed register value, not every upper-bit pattern. -/
theorem wide_nr_write (s : State) (h : s.readReg64 x8 = 0x100000040#64) :
    call s = some (.write (Syscall.low32 (s.readReg64 x0).toNat) (s.readReg64 .x1).toNat
      (s.readReg64 .x2).toNat) := by
  simp only [call, h]; rfl

/-- With `x8 = 64` and `x0 = 0x100000002` (bit 32 set above the descriptor 2), `call` decodes a
`write` call to fd 2: the descriptor is truncated to its low 32 bits. One fixed register value, not
every upper-bit pattern; this decodes the call and executes no write (`wide_fd_stderr` follows a
`SvcStep` from it). -/
theorem wide_fd (s : State) (h8 : s.readReg64 x8 = 64#64) (h0 : s.readReg64 x0 = 0x100000002#64) :
    call s = some (.write 2 (s.readReg64 .x1).toNat (s.readReg64 .x2).toNat) := by
  simp only [call, h8, h0]; rfl

/-- **So, for the same fixed `x8` and `x0`, every `SvcStep` successor's trace extends the state's
by bytes written to stderr**, whether the call returns or `SIGPIPE` kills the process after them. -/
theorem wide_fd_stderr (s : State) (h8 : s.readReg64 x8 = 64#64) (h0 : s.readReg64 x0 = 0x100000002#64)
    {page : Nat} {s' : State} (h : SvcStep page s s') :
    ∃ bytes : List UInt8, s'.trace = s.trace ++ bytes.map fun b => .writeByte .stderr b.toBitVec := by
  rcases write_step h (wide_fd s h8 h0) with ⟨_, bytes, -, -, -, -, -, ht⟩ | ⟨bytes, -, -, -, -, ht, -⟩ <;>
    exact ⟨bytes, ht⟩

/-- **`brk #1` has no machine step**, though the vendored evaluator alone exits 101 there. -/
theorem brk1_no_step {page : Nat} (s s' : State) (hf : fetch s = some 0xd4200020#32) :
    ¬ Step page s s' :=
  outside_no_step hf (i := .system true 1#16) (by decide +kernel) rfl (by decide) nofun

/-- The system instructions the vendored evaluator runs with semantics Linux and the CPU leave
open: `DC ZVA, x0` (64 bytes zeroed), `MRS x0, DCZID_EL0` (`x0 := 4`), `WFI` (a no-op) and
`DMB ISH` (a no-op), with their decoded forms. -/
def systemWords : List (BitVec 32 × Instr) :=
  [(0xd50b7420#32, .dcZva (.gpr 0#5)), (0xd53b00e0#32, .sysReg true 0x5807#15 (.gpr 0#5)),
   (0xd503207f#32, .hint 3#7), (0xd5033bbf#32, .barrier 0xb#4 5#3)]

/-- **None of them has a machine step**: each listed word decodes to its form, which is outside
`inDomain`, is not `svc #0` and is not a UDF form. -/
theorem systemWords_no_step {page : Nat} (s s' : State) :
    ∀ p ∈ systemWords, fetch s = some p.1 → ¬ Step page s s' := by
  intro p hp hf
  have hd : ∀ q ∈ systemWords, Arm64.decode q.1 = some q.2 ∧ inDomain q.2 = false ∧
      q.2 ≠ svc0 ∧ ∀ imm, q.2 ≠ .udf imm := by
    simp only [systemWords, List.mem_cons, List.not_mem_nil, or_false, forall_eq_or_imp, forall_eq]
    refine ⟨⟨by decide +kernel, rfl, by decide, nofun⟩, ⟨by decide +kernel, rfl, by decide, nofun⟩,
      ⟨by decide +kernel, rfl, by decide, nofun⟩, ⟨by decide +kernel, rfl, by decide, nofun⟩⟩
  obtain ⟨h1, h2, h3, h4⟩ := hd p hp
  exact outside_no_step hf h1 h2 h3 h4

end ConcreteChecks.NativeImage.SvcControls
