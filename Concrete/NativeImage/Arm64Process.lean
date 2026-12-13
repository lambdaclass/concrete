import Concrete.NativeImage.Arm64Sym
import Concrete.Contracts

/-!
# The aarch64-linux process (R-0754, milestone 2, step 5)

The process specification of `nativeReference .aarch64Linux`: what Linux does with the exact bytes
of a static executable, from `execve` to exit, as far as slice 0 observes it. It is written apart
from the final-image checker: it does not use the checker's ELF reader (`Elf64.parseWith`, the
loaded-byte rule `Segment.loadedByte`, `Headers.segmentAt`), its entry state (`LinuxEntry.cellAt`,
`entryState`, `Arm64Svc.ofEntry`) or its instruction reading (`Arm64Launch.Form`, `classify`). From
`Elf64` it uses only the record types `Segment` and `Headers` and the `Profile`'s page size. It
reuses the vendored ISA's step relation (`Arm64Svc.Step`: the vendored decoder and evaluator, with
the Linux system-call model of `Syscall` and `Arm64Svc.SvcStep`) and the Linux launch model of
`LinuxEntry` (the stack's provisioning and contents, `Admissible`). `Arm64ProcessLink` proves that
every execution of this process is an execution of the decoded machine the checker reasons about.

**Loading** (`initialState`), read from the file's bytes with this module's own little-endian
reader (`field`): the entry point (`e_entry`), the program-header table (`e_phoff`, `e_phnum`), and
the `PT_LOAD` rows in table order (`loads`). Linux v6.12's `load_elf_binary` maps each load's pages
in table order, a later mapping replacing an earlier one's pages (`MAP_FIXED`), so the byte at an
address comes from the last load whose pages hold it (`mapping`): the file bytes from the page that
holds `p_offset`, zero from `p_vaddr + p_filesz` to the end of the memory image when it is longer
than the file image (`padzero` and the anonymous pages), and zero throughout an anonymous mapping
(`p_filesz = 0`); the protection is `p_flags`' `PF_R`, `PF_W` and `PF_X` (`loadByte`, `loadPerm`).
`AT_PHDR` is `e_phoff - p_offset + p_vaddr` for the last load whose file range holds `e_phoff`, and
0 when none does (`phdrAddress`). The stack mapping and its contents, and the stack pointer, are
`LinuxEntry`'s for these header values (`launchHeaders`); the vDSO's bytes are the environment's.

**Steps** (`step`): the vendored machine's steps on the environment's page size; in an
environment whose stderr accepts writes (`Env.stderrReady`), every step also satisfies the launch
premise.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

**Observation** (`Result`, `trace`, `Safe`): the trace is the bytes written to fd 2. A process
that exits with code `c` and wrote nothing to stderr returns `exitStatus c`; one that exits after
writing a runtime trap line traps, with the kind and site the line renders (`Reads`). Nothing else
is a result, so a process killed by a signal, or exiting after writing anything else to stderr, has
none. A state is safe when it has no fault status (`Exception`), was not killed by `SIGILL` (a
permanently undefined word, among them `abort`'s `udf #0`), and wrote nothing to stdout.

The fidelity of this specification to Linux is the residual environment premise
`P_process_fidelity` of the premise catalog, distinct from `P_isa` (the vendored machine) and from
`P_loader` (the modeled linked-to-loaded refinement, which a claim over this process does not take).
-/

namespace Concrete.NativeImage.Arm64Process

open Arm64
open ConcreteSpec.Transition
open Concrete.NativeImage.Elf64 (Profile Segment Headers)
open Concrete.NativeImage.LinuxEntry (Launch)
open Concrete.NativeImage.Arm64Svc (Step SvcStep sigillStatus)
open Concrete.NativeImage.Arm64Run (StderrReady)

/-- **The launch environment**: the page-size profile, the launch's inputs (`LinuxEntry.Launch`),
the vDSO's bytes, and whether stderr accepts writes. -/
structure Env where
  profile : Profile
  launch : Launch
  vdso : BitVec 64 → BitVec 8
  stderrReady : Bool

/-! ## The file -/

/-- Byte `i` of the file, 0 past its end. -/
def byte (file : ByteArray) (i : Nat) : Nat := (file.data[i]?.getD 0).toNat

/-- The `n` little-endian bytes at `off`. -/
def field (file : ByteArray) (off : Nat) : Nat → Nat
  | 0 => 0
  | n + 1 => byte file off + 256 * field file (off + 1) n

/-- `e_entry`, `e_phoff` and `e_phnum`. -/
def entry (file : ByteArray) : Nat := field file 24 8
def phoff (file : ByteArray) : Nat := field file 32 8
def phnum (file : ByteArray) : Nat := field file 56 2

/-- The `PT_LOAD` rows (`p_type = 1`) of the `n` program headers at `off`, in table order. -/
def loadsFrom (file : ByteArray) (off : Nat) : Nat → List Segment
  | 0 => []
  | n + 1 =>
    if field file off 4 = 1 then
      ⟨field file (off + 16) 8, field file (off + 8) 8, field file (off + 32) 8,
        field file (off + 40) 8, field file (off + 4) 4, field file (off + 48) 8⟩ ::
          loadsFrom file (off + 56) n
    else loadsFrom file (off + 56) n

def loads (file : ByteArray) : List Segment := loadsFrom file (phoff file) (phnum file)

/-- `AT_PHDR`: from the last load whose file range holds `e_phoff`, 0 when none does. -/
def phdrAddress (file : ByteArray) : Nat :=
  (((loads file).reverse.find? fun s =>
      decide (s.fileOffset ≤ phoff file ∧ phoff file < s.fileOffset + s.fileSize)).map
    fun s => phoff file - s.fileOffset + s.address).getD 0

/-- The header values the launch model reads (`LinuxEntry.auxv`, `Admissible`): the entry point,
the table's address and size, and the loads. It reads no other row. -/
def launchHeaders (file : ByteArray) : Headers :=
  ⟨entry file, phoff file, phnum file, phdrAddress file, loads file, ⟨0, 0, 0, 0, 0, 0, 0⟩, none, none⟩

/-! ## The loaded memory -/

/-- The pages of a load: from the page of `p_vaddr` to the end of the page of its last byte. -/
def mapStart (page : Nat) (s : Segment) : Nat := s.address / page * page
def mapEnd (page : Nat) (s : Segment) : Nat := (s.address + s.memorySize + page - 1) / page * page

/-- The load whose pages hold `addr`: the last one in table order. -/
def mapping (page : Nat) (ls : List Segment) (addr : Nat) : Option Segment :=
  ls.reverse.find? fun s => decide (mapStart page s ≤ addr ∧ addr < mapEnd page s)

/-- The byte a load maps at `addr`: the file's pages from the page that holds `p_offset`, zeroed
from the end of the file image when the memory image is longer, all zero when anonymous. -/
def loadByte (file : ByteArray) (page : Nat) (s : Segment) (addr : Nat) : UInt8 :=
  let fromFile := file.data[s.fileOffset - s.address % page + (addr - mapStart page s)]?.getD 0
  if s.fileSize = 0 then 0
  else if addr < s.address + s.fileSize ∨ s.memorySize = s.fileSize then fromFile
  else 0

/-- `PF_R`, `PF_W` and `PF_X`. -/
def loadPerm (s : Segment) : Perm :=
  { r := s.flags / 4 % 2 == 1, w := s.flags / 2 % 2 == 1, x := s.flags % 2 == 1, lazyFree := false }

/-- The address space at the first instruction: the stack mapping, else the vDSO, else a load's
pages, else nothing. -/
def cell (file : ByteArray) (env : Env) (a : BitVec 64) : Option (Perm × BitVec 8) :=
  let p := env.profile
  let l := env.launch
  let h := launchHeaders file
  let addr := a.toNat
  if l.stackLow ≤ addr ∧ addr < l.stackTop then
    let sp := LinuxEntry.stackPointer .aarch64 p h l
    some ({ r := true, w := true, x := false, lazyFree := false },
      (if addr < sp then 0 else (LinuxEntry.stackBytes .aarch64 p h l).getD (addr - sp) 0).toBitVec)
  else if l.vdso.any (·.contains addr) then some (Perm.ro, env.vdso a)
  else (mapping p.pageSize (loads file) addr).map fun s =>
    (loadPerm s, (loadByte file p.pageSize s addr).toBitVec)

def memory (file : ByteArray) (env : Env) : Memory :=
  ⟨fun a => (cell file env a).map fun c => (some c.1, c.2)⟩

/-- **The state at the first instruction**: the program counter at `e_entry`, the stack pointer
where `create_elf_tables` leaves it, every other register zero. -/
def initialState (file : ByteArray) (env : Env) : State :=
  { pc := BitVec.ofNat 64 (entry file),
    sp := BitVec.ofNat 64 (LinuxEntry.stackPointer .aarch64 env.profile (launchHeaders file) env.launch),
    mem := memory file env }

/-- **The launches Linux admits for the file**: the environment's profile is an arm64 page-size
profile (`Elf64.arm64Profiles`), and the launch model admits its launch for the file's header values
(`LinuxEntry.Admissible`; among its conditions, the stack lies above every load's pages and a
present vDSO overlaps none, so the initial memory holds the loads' bytes at their pages). The
registered policy's launch admission (`ImageTheorem.aarch64LinuxPolicy`). The vDSO's bytes
(`Env.vdso`) and whether stderr accepts writes are not constrained. -/
def Admitted (file : ByteArray) (env : Env) : Prop :=
  env.profile ∈ Elf64.arm64Profiles ∧
    LinuxEntry.Admissible .aarch64 env.profile (launchHeaders file) env.launch

/-! ## Steps and observations -/

/-- A step of the process: a machine step, satisfying the stderr premise when stderr accepts
writes. -/
def step (env : Env) (s t : State) : Prop :=
  Step env.profile.pageSize s t ∧ (env.stderrReady = true → StderrReady env.profile.pageSize s t)

/-- The bytes written to stderr. -/
def stderr (s : State) : List UInt8 := s.stderrBytes.map fun b => UInt8.ofNat b.toNat

/-- **The observation a parent reads** from an exit status and the stderr bytes: a return when
stderr is empty, a trap at the kind and site whose line stderr holds when it is not. -/
def Reads (status : Nat) (bytes : List UInt8) : Observation → Prop
  | .returned st e => st.toNat = status ∧ bytes = [] ∧ e = ByteArray.empty
  | .trapped st kind site e => st.toNat = status ∧ bytes ≠ [] ∧ e.data.toList = bytes ∧
      e = (renderTrapLine kind site).toUTF8
  | .startupRefused .. | .resourceExhausted => False

instance (status : Nat) (bytes : List UInt8) (o : Observation) : Decidable (Reads status bytes o) := by
  cases o <;> unfold Reads <;> infer_instance

/-! ### The reading is a function

A trap line determines its kind and site: read from the right, the site number, the column and the
line are runs of decimal digits each ended by a character that is not one (`" (site "`, `:` and
`:`); read from the left after the fixed prefix, the kind's name has no space. What is left between
them is the path. So two observations read from the same status and bytes are equal
(`Reads.unique`). -/

/-- A list of characters satisfying `P`, followed by `c`, which does not, splits at `c`. -/
theorem split_at {P : Char → Prop} {c : Char} (hc : ¬ P c) :
    ∀ {a b r s : List Char}, (∀ x ∈ a, P x) → (∀ x ∈ b, P x) → a ++ c :: r = b ++ c :: s →
      a = b ∧ r = s
  | [], [], _, _, _, _, h => ⟨rfl, (List.cons.inj h).2⟩
  | [], y :: _, _, _, _, hb, h => absurd (hb y (List.mem_cons_self ..)) ((List.cons.inj h).1 ▸ hc)
  | x :: _, [], _, _, ha, _, h => absurd (ha x (List.mem_cons_self ..)) ((List.cons.inj h).1 ▸ hc)
  | x :: a, y :: b, _, _, ha, hb, h => by
    obtain ⟨hxy, h⟩ := List.cons.inj h
    obtain ⟨hab, hrs⟩ := split_at hc (fun z hz => ha z (List.mem_cons_of_mem _ hz))
      (fun z hz => hb z (List.mem_cons_of_mem _ hz)) h
    exact ⟨hxy ▸ hab ▸ rfl, hrs⟩

theorem digits_inj {m n : Nat} (h : Nat.toDigits 10 m = Nat.toDigits 10 n) : m = n := by
  have := congrArg (fun l => Nat.ofDigitChars 10 l 0) h
  simpa only [Nat.ofDigitChars_ten_toDigits] using this

theorem rev_digits (n : Nat) : ∀ x ∈ (Nat.toDigits 10 n).reverse, x.isDigit = true :=
  fun _ hx => Nat.isDigit_of_mem_toDigits (by decide) (by decide) (List.mem_reverse.mp hx)

theorem name_spaceless (k : ConcreteSpec.Core.TrapKind) : ∀ x ∈ k.name.toList, x ≠ ' ' := by
  cases k <;> decide

theorem name_inj {k k' : ConcreteSpec.Core.TrapKind} (h : k.name.toList = k'.name.toList) :
    k = k' := by
  cases k <;> cases k' <;> first | rfl | (exfalso; revert h; decide)

theorem renderTrapLine_toList (k : ConcreteSpec.Core.TrapKind) (s : DiagnosticSite) :
    (renderTrapLine k s).toList = "concrete: trap: ".toList ++ k.name.toList ++ " at ".toList ++
      s.location.path.toList ++ ':' :: Nat.toDigits 10 s.location.line ++ ':' ::
      Nat.toDigits 10 s.location.col ++ " (site ".toList ++ Nat.toDigits 10 s.id.id ++
      ")\n".toList := by
  simp [renderTrapLine, String.toList_append, Nat.toList_repr, toString]

/-- **A trap line determines its kind and site.** -/
theorem renderTrapLine_inj {k k' : ConcreteSpec.Core.TrapKind} {s s' : DiagnosticSite}
    (h : renderTrapLine k s = renderTrapLine k' s') : k = k' ∧ s = s' := by
  have hl := congrArg (fun t => (String.toList t).reverse) h
  simp only [renderTrapLine_toList, List.reverse_append, List.reverse_cons, List.append_assoc,
    List.cons_append, List.nil_append] at hl
  rw [show ")\n".toList.reverse = ['\n', ')'] by decide,
    show " (site ".toList.reverse = ' ' :: "etis( ".toList by decide] at hl
  simp only [List.cons_append, List.cons.injEq, true_and] at hl
  obtain ⟨hid, hl⟩ :=
    split_at (P := fun x => x.isDigit = true) (by decide) (rev_digits _) (rev_digits _) hl
  have hl := List.append_cancel_left hl
  obtain ⟨hcol, hl⟩ :=
    split_at (P := fun x => x.isDigit = true) (by decide) (rev_digits _) (rev_digits _) hl
  obtain ⟨hline, hl⟩ :=
    split_at (P := fun x => x.isDigit = true) (by decide) (rev_digits _) (rev_digits _) hl
  have hr := congrArg List.reverse hl
  simp only [List.reverse_append, List.reverse_reverse, List.append_assoc] at hr
  have hr := List.append_cancel_left hr
  rw [show " at ".toList = ' ' :: "at ".toList by decide] at hr
  simp only [List.cons_append] at hr
  obtain ⟨hname, hr⟩ :=
    split_at (P := fun x => x ≠ ' ') (by decide) (name_spaceless _) (name_spaceless _) hr
  have hpath := List.append_cancel_left hr
  obtain ⟨⟨i⟩, ⟨p, ln, c⟩⟩ := s
  obtain ⟨⟨i'⟩, ⟨p', ln', c'⟩⟩ := s'
  simp only at hid hcol hline hpath
  rw [List.reverse_inj] at hid hcol hline
  have := digits_inj hid; have := digits_inj hcol; have := digits_inj hline
  have := String.toList_inj.mp hpath
  have := name_inj hname
  subst_vars
  exact ⟨rfl, rfl⟩

/-- **The observation read from an exit status and stderr bytes is unique.** -/
theorem Reads.unique {status : Nat} {bytes : List UInt8} {o o' : Observation}
    (h : Reads status bytes o) (h' : Reads status bytes o') : o = o' := by
  cases o with
  | returned st e =>
    cases o' with
    | returned st' e' =>
      obtain ⟨hs, -, he⟩ := h
      obtain ⟨hs', -, he'⟩ := h'
      rw [UInt8.toNat_inj.mp (hs.trans hs'.symm), he, he']
    | trapped => exact absurd h.2.1 h'.2.1
    | startupRefused => exact h'.elim
    | resourceExhausted => exact h'.elim
  | trapped st k s e =>
    cases o' with
    | returned => exact absurd h'.2.1 h.2.1
    | trapped st' k' s' e' =>
      obtain ⟨hs, -, hb, he⟩ := h
      obtain ⟨hs', -, hb', he'⟩ := h'
      have hee : e = e' := ByteArray.ext (Array.toList_inj.mp (hb.trans hb'.symm))
      have hr : renderTrapLine k s = renderTrapLine k' s' :=
        String.toByteArray_inj.mp (by simpa only [String.toUTF8_eq_toByteArray] using he.symm.trans (hee ▸ he'))
      obtain ⟨rfl, rfl⟩ := renderTrapLine_inj hr
      rw [UInt8.toNat_inj.mp (hs.trans hs'.symm), hee]
    | startupRefused => exact h'.elim
    | resourceExhausted => exact h'.elim
  | startupRefused => exact h.elim
  | resourceExhausted => exact h.elim

/-- An exited state and the observation it reads as. -/
def Result (s : State) (o : Observation) : Prop :=
  ∃ c, s.status = .Exited c ∧ Reads (Syscall.exitStatus c.toNat) (stderr s) o

/-- No fault status, not killed by `SIGILL`, nothing on stdout. -/
def Safe (s : State) : Prop :=
  (∀ msg, s.status ≠ .Exception msg) ∧ s.status ≠ sigillStatus ∧ s.stdoutBytes = []

def trace (s : State) : List Event := (stderr s).map ProcessEvent.stderr

/-! ### The trace only grows -/

section TraceGrows

@[simp] private theorem trace_writeVReg128 (s : State) i v : (s.writeVReg128 i v).trace = s.trace := rfl
@[simp] private theorem trace_writeVReg64 (s : State) i v : (s.writeVReg64 i v).trace = s.trace := rfl
@[simp] private theorem trace_writeVReg32 (s : State) i v : (s.writeVReg32 i v).trace = s.trace := rfl
@[simp] private theorem trace_writeReg64 (s : State) r v : (s.writeReg64 r v).trace = s.trace := rfl
@[simp] private theorem trace_writeReg32 (s : State) r v : (s.writeReg32 r v).trace = s.trace := rfl
@[simp] private theorem trace_writeReg (s : State) w r v : (s.writeReg w r v).trace = s.trace := rfl
@[simp] private theorem trace_advancePC (s : State) : s.advancePC.trace = s.trace := rfl
@[simp] private theorem trace_orFpsr (s : State) v : (s.orFpsr v).trace = s.trace := rfl

private theorem trace_simdLoadRegs (sz : SimdMemSize) (m : Memory) :
    ∀ (k : Nat) (vt : BitVec 5) (ea : BitVec 64) (s : State),
      (simdLoadRegs sz m k vt ea s).trace = s.trace
  | 0, _, _, _ => rfl
  | k + 1, vt, ea, s => by rw [simdLoadRegs, trace_simdLoadRegs sz m k]; rfl

/-! The vendored evaluator writes no trace event outside `svc`, for the instructions whose
constructor index is in `[a, b)` (`trace_exec` covers the 91 constructors in 19 such ranges, each
small enough for the default heartbeat budget). -/
private theorem trace_exec_0 (i : Instr) (s : State) (h : 0 ≤ i.ctorIdx ∧ i.ctorIdx < 8) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, execLogicalImm, execAddSubImm] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_8 (i : Instr) (s : State) (h : 8 ≤ i.ctorIdx ∧ i.ctorIdx < 16) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_16 (i : Instr) (s : State) (h : 16 ≤ i.ctorIdx ∧ i.ctorIdx < 24) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, execLogicalShift, execAddSubShift, execAddSubExt] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_24 (i : Instr) (s : State) (h : 24 ≤ i.ctorIdx ∧ i.ctorIdx < 32) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, execCondCompare, execAddSubCarry] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_32 (i : Instr) (s : State) (h : 32 ≤ i.ctorIdx ∧ i.ctorIdx < 40) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, execLdr, execStr, execStp, execLdrLit, execLdp] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_40 (i : Instr) (s : State) (h : 40 ≤ i.ctorIdx ∧ i.ctorIdx < 48) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_48 (i : Instr) (s : State) (h : 48 ≤ i.ctorIdx ∧ i.ctorIdx < 56) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_56 (i : Instr) (s : State) (h : 56 ≤ i.ctorIdx ∧ i.ctorIdx < 58) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_58 (i : Instr) (s : State) (h : 58 ≤ i.ctorIdx ∧ i.ctorIdx < 60) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_60 (i : Instr) (s : State) (h : 60 ≤ i.ctorIdx ∧ i.ctorIdx < 62) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [trace_writeReg64, trace_advancePC, trace_simdLoadRegs]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_62 (i : Instr) (s : State) (h : 62 ≤ i.ctorIdx ∧ i.ctorIdx < 64) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_advancePC, trace_orFpsr, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_64 (i : Instr) (s : State) (h : 64 ≤ i.ctorIdx ∧ i.ctorIdx < 72) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_72 (i : Instr) (s : State) (h : 72 ≤ i.ctorIdx ∧ i.ctorIdx < 73) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, applySimdSatResult, applySimdResult] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_73 (i : Instr) (s : State) (h : 73 ≤ i.ctorIdx ∧ i.ctorIdx < 74) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeReg, trace_advancePC,
      ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_74 (i : Instr) (s : State) (h : 74 ≤ i.ctorIdx ∧ i.ctorIdx < 76) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, applySimdSatResult] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_advancePC]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_76 (i : Instr) (s : State) (h : 76 ≤ i.ctorIdx ∧ i.ctorIdx < 78) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_78 (i : Instr) (s : State) (h : 78 ≤ i.ctorIdx ∧ i.ctorIdx < 80) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_80 (i : Instr) (s : State) (h : 80 ≤ i.ctorIdx ∧ i.ctorIdx < 88) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc, applySimdResult] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

private theorem trace_exec_88 (i : Instr) (s : State) (h : 88 ≤ i.ctorIdx ∧ i.ctorIdx < 91) :
    (execInstWithSvc noSyscalls i s).trace = s.trace := by
  cases i <;> simp only [Instr.ctorIdx] at h <;> (try contradiction) <;> (try omega) <;>
    simp only [execInstWithSvc] <;>
    (repeat' (first | rfl | split)) <;>
    (try simp only [apply_ite State.trace, trace_writeVReg128, trace_writeVReg64, trace_writeVReg32,
      trace_writeReg64, trace_writeReg32, trace_writeReg, trace_advancePC, trace_orFpsr,
      trace_simdLoadRegs, ite_self]) <;>
    (repeat' (first | rfl | split)) <;>
    (try simp [apply_ite State.trace, apply_dite State.trace, trace_simdLoadRegs,
      applySimdSatResult, applySimdResult]) <;>
    (repeat' (first | rfl | split | simp_all))

/-- **The vendored evaluator writes no trace event** outside `svc`. -/
theorem trace_exec (i : Instr) (s : State) : (execInstWithSvc noSyscalls i s).trace = s.trace := by
  have bound : i.ctorIdx < 91 := by cases i <;> simp only [Instr.ctorIdx] <;> omega
  by_cases h8 : i.ctorIdx < 8
  · exact trace_exec_0 i s ⟨by omega, h8⟩
  by_cases h16 : i.ctorIdx < 16
  · exact trace_exec_8 i s ⟨by omega, h16⟩
  by_cases h24 : i.ctorIdx < 24
  · exact trace_exec_16 i s ⟨by omega, h24⟩
  by_cases h32 : i.ctorIdx < 32
  · exact trace_exec_24 i s ⟨by omega, h32⟩
  by_cases h40 : i.ctorIdx < 40
  · exact trace_exec_32 i s ⟨by omega, h40⟩
  by_cases h48 : i.ctorIdx < 48
  · exact trace_exec_40 i s ⟨by omega, h48⟩
  by_cases h56 : i.ctorIdx < 56
  · exact trace_exec_48 i s ⟨by omega, h56⟩
  by_cases h58 : i.ctorIdx < 58
  · exact trace_exec_56 i s ⟨by omega, h58⟩
  by_cases h60 : i.ctorIdx < 60
  · exact trace_exec_58 i s ⟨by omega, h60⟩
  by_cases h62 : i.ctorIdx < 62
  · exact trace_exec_60 i s ⟨by omega, h62⟩
  by_cases h64 : i.ctorIdx < 64
  · exact trace_exec_62 i s ⟨by omega, h64⟩
  by_cases h72 : i.ctorIdx < 72
  · exact trace_exec_64 i s ⟨by omega, h72⟩
  by_cases h73 : i.ctorIdx < 73
  · exact trace_exec_72 i s ⟨by omega, h73⟩
  by_cases h74 : i.ctorIdx < 74
  · exact trace_exec_73 i s ⟨by omega, h74⟩
  by_cases h76 : i.ctorIdx < 76
  · exact trace_exec_74 i s ⟨by omega, h76⟩
  by_cases h78 : i.ctorIdx < 78
  · exact trace_exec_76 i s ⟨by omega, h78⟩
  by_cases h80 : i.ctorIdx < 80
  · exact trace_exec_78 i s ⟨by omega, h80⟩
  by_cases h88 : i.ctorIdx < 88
  · exact trace_exec_80 i s ⟨by omega, h88⟩
  exact trace_exec_88 i s ⟨by omega, bound⟩

/-- A machine step appends to the trace. -/
theorem step_trace {page : Nat} {s t : State} (h : Step page s t) : ∃ evs, t.trace = s.trace ++ evs := by
  cases h with
  | svc _ _ _ _ hs =>
    cases hs with
    | write => exact ⟨_, rfl⟩
    | sigpipe => exact ⟨_, rfl⟩
    | exitGroup => exact ⟨[], (List.append_nil _).symm⟩
    | refuse => exact ⟨[], (List.append_nil _).symm⟩
  | inst => exact ⟨[], (trace_exec _ _).trans (List.append_nil _).symm⟩
  | undefined => exact ⟨[], (List.append_nil _).symm⟩

theorem stderr_grows {page : Nat} {s t : State} (h : Step page s t) : ∃ more, stderr s ++ more = stderr t := by
  obtain ⟨evs, he⟩ := step_trace h
  refine ⟨stderr { t with trace := evs }, ?_⟩
  simp only [stderr, State.stderrBytes, he, List.filterMap_append, List.map_append]

end TraceGrows

/-! ## The semantics -/

/-- The process's executions from `start a`, in the environment `envOf a`. -/
def semantics {A : Type} (start : A → State) (envOf : A → Env) : Semantics A where
  State := State
  initial a q := q = start a
  initialized a := ⟨start a, rfl⟩
  step a := step (envOf a)
  result _ := Result
  terminal _ q _ h q' hs := by
    obtain ⟨c, hc, -⟩ := h
    exact Arm64Run.not_step_of_stopped (by rw [hc]; nofun) hs.1
  safe _ := Safe
  trace _ := trace
  permitted _ := Contracts.runtimePermitted
  resultTrace _ q o h := by
    obtain ⟨c, -, hr⟩ := h
    have hs : stderrBytes (trace q) = stderr q := by
      unfold trace
      generalize stderr q = bytes
      induction bytes with
      | nil => rfl
      | cons b rest ih => simp only [List.map_cons, stderrBytes, List.filterMap_cons] at ih ⊢; rw [ih]
    rw [hs]
    cases o with
    | returned st e => obtain ⟨-, hb, he⟩ := hr; rw [hb, he]; rfl
    | trapped st kind site e => exact hr.2.2.1.symm
    | startupRefused => exact hr.elim
    | resourceExhausted => exact hr.elim
  traceGrows _ q q' h := by
    obtain ⟨more, hm⟩ := stderr_grows h.1
    exact ⟨more.map ProcessEvent.stderr, by simp only [trace, ← hm, List.map_append]⟩

/-- **The process specification**: the executions of the exact file in an environment. -/
def process : Semantics (ByteArray × Env) := semantics (fun a => initialState a.1 a.2) (·.2)

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.byte.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.cell.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.entry.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.field.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.field.eq_2
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.field.eq_def
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.loadPerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.loads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.loadsFrom.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.loadsFrom.eq_2
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.loadsFrom.eq_def
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.phnum.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Process.phoff.eq_1

end Concrete.NativeImage.Arm64Process
