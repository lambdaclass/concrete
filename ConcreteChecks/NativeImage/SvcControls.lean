import Concrete.NativeImage.Arm64Run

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
  extend stderr, whether the call returns or `SIGPIPE` kills the process after them
  (`wide_fd_stderr`); reading either register whole breaks exactly that control;
- `brk #1`, which the vendored evaluator turns into `.Exited 101`, has no machine step
  (`brk1_no_step`), nor have `DC ZVA`, `MRS x0, DCZID_EL0`, `WFI` and `DMB ISH`
  (`systemWords_no_step`), while `NOP`, the allow-list's one entry, steps (`nop_steps`); and
  `udf #0` steps only to `SIGILL`, the step the executor `Arm64Run.next` takes (`udf0_sigill`).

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

/-- **So its bytes extend stderr**, whether the call returns or `SIGPIPE` kills the process after
them. -/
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

/-- **None of them has a machine step**: each decodes to its form, which the system-instruction class
holds and the allow-list does not. Adding any of them to the allow-list (or dropping its constructor
from `systemClass`) breaks exactly this control. -/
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

/-- **`NOP`, the allow-list's one entry, does step**, by the vendored evaluator: removing it from
`systemAllowed` breaks exactly this control. -/
theorem nop_steps {page : Nat} (s : State) (run : s.status = .Running)
    (hf : fetch s = some 0xd503201f#32) : Step page s s.advancePC :=
  .inst (i := .nop) run hf (by decide) (by decide +kernel) rfl

/-- **`udf #0` kills the process with `SIGILL`**, and nothing else: the executor takes that step
under every write policy, and every step of the relation is it. (Through the ELF reader, on a
patched image: `RunControls.udf_patched_sigill`.) -/
theorem udf0_sigill {page : Nat} (pol : Arm64Run.WritePolicy) (s : State) (run : s.status = .Running)
    (hf : fetch s = some 0#32) :
    Arm64Run.next page pol s = some (s.setStatus sigillStatus) ∧
      ∀ s', Step page s s' → s' = s.setStatus sigillStatus := by
  have hn : Arm64Run.next page pol s = some (s.setStatus sigillStatus) :=
    Arm64Run.next_udf run hf rfl
  refine ⟨hn, fun s' h => ?_⟩
  cases h with
  | svc _ hf' hu => rw [hf] at hf'; cases hf'; cases hu
  | inst _ hf' hu => rw [hf] at hf'; cases hf'; cases hu
  | undefined => rfl

end ConcreteChecks.NativeImage.SvcControls
