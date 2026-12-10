import Concrete.NativeImage.Syscall
import Arm64.Trusted.ISA.Eval
import Arm64.Trusted.ISA.Decode

/-!
# `svc #0` on aarch64-linux, over the vendored DeepMind model (R-0754)

The vendored evaluator (`Arm64.execInstWithSvc`, `vendor/deepmind-arm64`) hands `svc #0` to a
handler `State → State`; this file supplies the handler as a relation, so the OS's choices stay
open: `SvcStep page s s'` holds when `s'` is a state Linux can leave after the `svc #0` at `s`, on
a profile with page size `page`. The call is read from the registers Linux reads (`x8` the number,
`x0`–`x2` the arguments; `Syscall.decode`), and:

- `write(fd, buf, count)`: an allowed outcome (`Syscall.WriteOutcome.Allowed`) delivers the bytes
  the process can read at `buf` (`readable`, `Syscall.Delivers`), appends one
  `TraceEvent.writeByte (OutputStream.ofFd fd)` per byte to the trace, puts the return word in
  `x0` and advances the program counter; nothing else changes (`write_frame`).
- `exit_group(code)`: the status becomes `.Exited x0`, as upstream's `execExit` records it; the
  status a parent observes is `Syscall.exitStatus` of it.
- any other number: the status becomes the vendored `noSyscalls` exception, so the process is
  refused, never continued (`refuse_status`).

`Step` places this relation in the machine: from a running state, fetch the 4-byte-aligned
executable word at the program counter, decode it with the vendored decoder, and run it with
`execInstWithSvc noSyscalls` unless it is `svc #0`, which takes `SvcStep`. A fetch that fails or a
word the decoder refuses has no successor here.

Linking to the process model of `LinuxEntry`: `Agrees` relates its entry state to a vendored
`State`, `ofEntry` builds one for every entry state (`ofEntry_agrees`), and for an accepted image and
an admissible launch the program counter and stack pointer are the entry state's
(`launch_pc_sp`) and the instruction the machine fetches at an aligned image address is the word the
ELF reader fetches from the file there (`fetch_image`).

Not modelled: signals, other threads, and what Linux does on a fetch fault, an undefined
instruction or `svc` with a nonzero immediate (Linux treats any immediate as a system call; the
vendored model raises an exception, which is stricter). Whether this relation admits every behavior
Linux has is the process-model fidelity premise R-0754 names.
-/

namespace Concrete.NativeImage.Arm64Svc

open Arm64
open Arm64.Reg (x0 x1 x2 x8)
open Concrete.NativeImage.Syscall (Call WriteOutcome Delivers)
open Concrete.NativeImage.LinuxEntry (EntryState Cell)

/-- `svc #0`, as the vendored decoder returns it. -/
def svc0 : Instr := .system false 0#16

/-- `svc #0` is the word `0xd4000001`. -/
theorem decode_svc0 : Arm64.decode 0xd4000001#32 = some svc0 := by decide +kernel

/-- The vendored evaluator hands `svc #0` to its handler, unchanged. -/
theorem execInstWithSvc_svc0 (h : State → State) (s : State) : execInstWithSvc h svc0 s = h s := rfl

/-- The call in `s`'s registers. -/
def call (s : State) : Option Call :=
  Syscall.decode .aarch64 (s.readReg64 x8).toNat (s.readReg64 x0).toNat (s.readReg64 x1).toNat
    (s.readReg64 x2).toNat

/-- The byte the process can read at `addr`: below `2^64`, mapped readable and not lazily freed
(`Memory.canRead`, the test every load of the vendored evaluator makes). -/
def readable (m : Memory) (addr : Nat) : Option UInt8 :=
  if addr < 2 ^ 64 ∧ m.canRead (BitVec.ofNat 64 addr) 1 = true then
    some (UInt8.ofBitVec (m.read8 (BitVec.ofNat 64 addr)))
  else none

/-- The trace events of a `write` to `fd` delivering `bytes`. -/
def writeEvents (fd : Nat) (bytes : List UInt8) : List TraceEvent :=
  bytes.map fun b => .writeByte (OutputStream.ofFd (BitVec.ofNat 64 fd)) b.toBitVec

/-- The state after a `write` that returns `o`, having delivered `bytes`. -/
def afterWrite (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) : State :=
  ((s.appendTrace (writeEvents fd bytes)).writeReg64 x0 (BitVec.ofNat 64 o.ret)).advancePC

/-- **The states Linux can leave after `svc #0`** at `s`, on a profile with page size `page`. -/
inductive SvcStep (page : Nat) : State → State → Prop where
  | write {s : State} {fd buf count : Nat} (hc : call s = some (.write fd buf count))
      (o : WriteOutcome) (ho : o.Allowed page count) (bytes : List UInt8)
      (hn : bytes.length = o.count) (hd : Delivers (readable s.mem) buf bytes) :
      SvcStep page s (afterWrite s fd bytes o)
  | exitGroup {s : State} {code : Nat} (hc : call s = some (.exitGroup code)) :
      SvcStep page s (s.setStatus (.Exited (s.readReg64 x0)))
  | refuse {s : State} (hc : call s = none) : SvcStep page s (noSyscalls s)

/-- The instruction word at the program counter: 4-byte aligned, all four bytes executable. -/
def fetch (s : State) : Option (BitVec 32) :=
  if s.pc.toNat % 4 = 0 ∧ s.mem.canExec s.pc 4 = true then some (s.mem.read32 s.pc) else none

/-- One machine step of a running process on a profile with page size `page`. -/
inductive Step (page : Nat) : State → State → Prop where
  | svc {s s' : State} {w : BitVec 32} (run : s.status = .Running) (hf : fetch s = some w)
      (hd : Arm64.decode w = some svc0) (h : SvcStep page s s') : Step page s s'
  | inst {s : State} {w : BitVec 32} {i : Instr} (run : s.status = .Running) (hf : fetch s = some w)
      (hd : Arm64.decode w = some i) (hi : i ≠ svc0) : Step page s (execInstWithSvc noSyscalls i s)

/-! ## The relation's properties -/

/-- **Every number other than `write`'s (64) and `exit_group`'s (94) is refused**: the step sets
the vendored model's exception status, and nothing else happens. -/
theorem refuse_status {page : Nat} {s s' : State} (h : SvcStep page s s') (hc : call s = none) :
    s' = noSyscalls s ∧ s'.status = .Exception "unmodeled syscall (svc)" := by
  cases h with
  | write hc' => rw [hc] at hc'; cases hc'
  | exitGroup hc' => rw [hc] at hc'; cases hc'
  | refuse => exact ⟨rfl, rfl⟩

theorem call_none_iff {s : State} :
    call s = none ↔ (s.readReg64 x8).toNat ≠ 64 ∧ (s.readReg64 x8).toNat ≠ 94 := by
  rw [call, Syscall.decode_none_iff]; rfl

/-- **The relation never blocks**: every `svc #0` has a successor (a `write` can always fail with
`EINTR`), so no run stops for lack of an OS choice. -/
theorem svcStep_total (page : Nat) (s : State) : ∃ s', SvcStep page s s' := by
  cases hc : call s with
  | none => exact ⟨_, .refuse hc⟩
  | some c =>
    cases c with
    | write fd buf count =>
      have hbuf : buf ≤ 2 ^ 64 := by
        have hd := hc; simp only [call] at hd
        obtain (⟨-, e⟩ | ⟨-, e⟩) := Syscall.decode_some_iff.mp hd
        · cases e; exact Nat.le_of_lt (s.readReg64 x1).isLt
        · cases e
      exact ⟨_, .write hc (.failed 4) (WriteOutcome.allowed_eintr page count) [] rfl
        (Syscall.delivers_nil _ hbuf)⟩
    | exitGroup code => exact ⟨_, .exitGroup hc⟩

/-- **What a `write` step does**: it read the call from the registers, the bytes delivered are
the buffer's as the process can read them, at most `count` of them, and the trace grows by
exactly their events. -/
theorem write_step {page : Nat} {s s' : State} {fd buf count : Nat} (h : SvcStep page s s')
    (hc : call s = some (.write fd buf count)) :
    ∃ o bytes, o.Allowed page count ∧ bytes.length = o.count ∧ bytes.length ≤ count ∧
      Delivers (readable s.mem) buf bytes ∧ s' = afterWrite s fd bytes o ∧
      s'.trace = s.trace ++ writeEvents fd bytes := by
  cases h with
  | write hc' o ho bytes hn hd =>
    rw [hc] at hc'; cases hc'
    exact ⟨o, bytes, ho, hn, hn ▸ WriteOutcome.count_le ho, hd, rfl, rfl⟩
  | exitGroup hc' => rw [hc] at hc'; cases hc'
  | refuse hc' => rw [hc] at hc'; cases hc'

/-! The proofs below about vendored definitions go by definitional unfolding (`rfl`, `delta`,
`exact` up to defeq) and never by `simp`/`rw`/`unfold` of a vendored definition: those would realize
the vendored modules' equation lemmas here, and the import-fidelity gate (ISS-0085) lets only a
definition's own module export them. -/

/-- `write` changes only the trace, `x0` and the program counter. -/
theorem write_frame (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) :
    let s' := afterWrite s fd bytes o
    s'.mem = s.mem ∧ s'.status = s.status ∧ s'.sp = s.sp ∧ s'.pc = s.pc + 4#64 ∧
      s'.readReg64 x0 = BitVec.ofNat 64 o.ret ∧
      ∀ r : Reg, r ≠ x0 → r ≠ .sp → s'.readReg64 r = s.readReg64 r := by
  refine ⟨rfl, rfl, rfl, rfl, rfl, ?_⟩
  intro r h0 hsp
  cases r with
  | gpr idx =>
    have hne : idx ≠ 0#5 := fun e => h0 (by rw [e])
    show (if idx == 31#5 then 0#64 else if idx = 0#5 then BitVec.ofNat 64 o.ret else s.regs.regs idx) =
      (if idx == 31#5 then 0#64 else s.regs.regs idx)
    simp only [hne, ↓reduceIte]
  | sp => exact absurd rfl hsp
  | xzr => rfl

/-- The trace of `s` with `evs` appended, as a state with only `evs` in its trace sees it. -/
private theorem stdoutBytes_append (s : State) (evs : List TraceEvent) :
    (s.appendTrace evs).stdoutBytes = s.stdoutBytes ++ ({ s with trace := evs } : State).stdoutBytes :=
  List.filterMap_append ..

private theorem stderrBytes_append (s : State) (evs : List TraceEvent) :
    (s.appendTrace evs).stderrBytes = s.stderrBytes ++ ({ s with trace := evs } : State).stderrBytes :=
  List.filterMap_append ..

/-- Byte events on stream `st`. -/
private def events (st : OutputStream) (bytes : List UInt8) : List TraceEvent :=
  bytes.map fun b => .writeByte st b.toBitVec

private theorem stdout_events (s : State) (bytes : List UInt8) :
    ({ s with trace := events .stdout bytes } : State).stdoutBytes = bytes.map (·.toBitVec) := by
  induction bytes with
  | nil => rfl
  | cons b bs ih => exact congrArg (List.cons b.toBitVec) ih

private theorem stderr_events (s : State) (bytes : List UInt8) :
    ({ s with trace := events .stderr bytes } : State).stderrBytes = bytes.map (·.toBitVec) := by
  induction bytes with
  | nil => rfl
  | cons b bs ih => exact congrArg (List.cons b.toBitVec) ih

private theorem stdout_events_other (s : State) (st : OutputStream) (h : st ≠ .stdout)
    (bytes : List UInt8) : ({ s with trace := events st bytes } : State).stdoutBytes = [] := by
  induction bytes with
  | nil => rfl
  | cons b bs ih =>
    cases st with
    | stdout => exact absurd rfl h
    | stderr => exact ih
    | fd _ => exact ih

private theorem stderr_events_other (s : State) (st : OutputStream) (h : st ≠ .stderr)
    (bytes : List UInt8) : ({ s with trace := events st bytes } : State).stderrBytes = [] := by
  induction bytes with
  | nil => rfl
  | cons b bs ih =>
    cases st with
    | stdout => exact ih
    | stderr => exact absurd rfl h
    | fd _ => exact ih

private theorem afterWrite_stdout (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) :
    (afterWrite s fd bytes o).stdoutBytes =
      s.stdoutBytes ++ ({ s with trace := events (OutputStream.ofFd (BitVec.ofNat 64 fd)) bytes } : State).stdoutBytes :=
  stdoutBytes_append s _

private theorem afterWrite_stderr (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) :
    (afterWrite s fd bytes o).stderrBytes =
      s.stderrBytes ++ ({ s with trace := events (OutputStream.ofFd (BitVec.ofNat 64 fd)) bytes } : State).stderrBytes :=
  stderrBytes_append s _

/-- **The observable output of a `write`**: delivered bytes to fd 1 extend stdout and leave stderr
unchanged, and the same for fd 2; a write to another descriptor changes neither. -/
theorem write_streams (s : State) (fd : Nat) (bytes : List UInt8) (o : WriteOutcome) :
    let s' := afterWrite s fd bytes o
    (fd = 1 → s'.stdoutBytes = s.stdoutBytes ++ bytes.map (·.toBitVec) ∧ s'.stderrBytes = s.stderrBytes) ∧
    (fd = 2 → s'.stderrBytes = s.stderrBytes ++ bytes.map (·.toBitVec) ∧ s'.stdoutBytes = s.stdoutBytes) ∧
    (fd % 2 ^ 64 ≠ 1 → fd % 2 ^ 64 ≠ 2 → s'.stdoutBytes = s.stdoutBytes ∧ s'.stderrBytes = s.stderrBytes) := by
  refine ⟨?_, ?_, ?_⟩
  · rintro rfl
    refine ⟨(afterWrite_stdout s 1 bytes o).trans ?_, (afterWrite_stderr s 1 bytes o).trans ?_⟩
    · exact congrArg (s.stdoutBytes ++ ·) (stdout_events s bytes)
    · exact (congrArg (s.stderrBytes ++ ·) (stderr_events_other s .stdout nofun bytes)).trans
        (List.append_nil _)
  · rintro rfl
    refine ⟨(afterWrite_stderr s 2 bytes o).trans ?_, (afterWrite_stdout s 2 bytes o).trans ?_⟩
    · exact congrArg (s.stderrBytes ++ ·) (stderr_events s bytes)
    · exact (congrArg (s.stdoutBytes ++ ·) (stdout_events_other s .stderr nofun bytes)).trans
        (List.append_nil _)
  · intro h1 h2
    have n1 : (BitVec.ofNat 64 fd == 1#64) = false := by
      simp only [beq_eq_false_iff_ne, ne_eq]; intro e
      exact h1 (by have := congrArg BitVec.toNat e; simpa using this)
    have n2 : (BitVec.ofNat 64 fd == 2#64) = false := by
      simp only [beq_eq_false_iff_ne, ne_eq]; intro e
      exact h2 (by have := congrArg BitVec.toNat e; simpa using this)
    have hfd : OutputStream.ofFd (BitVec.ofNat 64 fd) = .fd (BitVec.ofNat 64 fd) := by
      show (if (BitVec.ofNat 64 fd == 1#64) = true then OutputStream.stdout
        else if (BitVec.ofNat 64 fd == 2#64) = true then .stderr else .fd (BitVec.ofNat 64 fd)) = _
      simp only [n1, n2, Bool.false_eq_true, ↓reduceIte]
    refine ⟨(afterWrite_stdout s fd bytes o).trans ?_, (afterWrite_stderr s fd bytes o).trans ?_⟩
    · rw [hfd, stdout_events_other s (.fd _) nofun bytes, List.append_nil]
    · rw [hfd, stderr_events_other s (.fd _) nofun bytes, List.append_nil]

/-- **`exit_group` ends the run** with the code in `x0`; a parent observes it modulo 256. -/
theorem exit_step {page : Nat} {s s' : State} {code : Nat} (h : SvcStep page s s')
    (hc : call s = some (.exitGroup code)) :
    s' = s.setStatus (.Exited (s.readReg64 x0)) ∧ code = (s.readReg64 x0).toNat ∧
      s'.trace = s.trace := by
  cases h with
  | write hc' => rw [hc] at hc'; cases hc'
  | exitGroup hc' =>
    rw [hc] at hc'; cases hc'
    refine ⟨rfl, ?_, rfl⟩
    obtain (⟨-, e⟩ | ⟨-, e⟩) := Syscall.decode_some_iff.mp hc
    · cases e
    · cases e; rfl
  | refuse hc' => rw [hc] at hc'; cases hc'

/-- A step of the machine at `svc #0` is a `SvcStep`; any other instruction never reaches a
system-call handler, so it is the vendored evaluator's step with every `svc` refused. -/
theorem step_svc_iff {page : Nat} {s s' : State} {w : BitVec 32} (hf : fetch s = some w)
    (hd : Arm64.decode w = some svc0) : Step page s s' ↔ s.status = .Running ∧ SvcStep page s s' := by
  constructor
  · intro h
    cases h with
    | svc run _ _ h => exact ⟨run, h⟩
    | inst _ hf' hd' hi =>
      rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact absurd rfl hi
  · rintro ⟨run, h⟩; exact .svc run hf hd h

/-! ## Linking to the entry state -/

/-- A vendored memory cell agrees with an entry-state byte. Every mapped entry byte is readable
and not lazily freed; a vDSO byte is mapped readable and not writable, contents unconstrained. -/
def CellAgrees : Cell → Option (Option Perm × BitVec 8) → Prop
  | .unmapped, c => ∀ (p : Perm) (v : BitVec 8), c ≠ some (some p, v)
  | .data b w x, c => ∃ p : Perm, c = some (some p, b.toBitVec) ∧ p.r = true ∧ p.w = w ∧ p.x = x ∧
      p.lazyFree = false
  | .opaque, c => ∃ p : Perm, ∃ v, c = some (some p, v) ∧ p.r = true ∧ p.w = false ∧ p.lazyFree = false

/-- **A vendored state is at an entry state**: running, empty trace, the entry's program counter
and stack pointer, and every address's cell agreeing with the entry's. Every other register is
left free: the theorem about a run must hold whatever they hold. -/
structure Agrees (st : EntryState) (s : State) : Prop where
  pc : s.pc.toNat = st.pc
  sp : s.sp.toNat = st.sp
  status : s.status = .Running
  trace : s.trace = []
  cells : ∀ a : BitVec 64, CellAgrees (st.cell a.toNat) (s.mem.cells a)

/-- The permission of an entry byte. -/
def cellPerm (w x : Bool) : Perm := { r := true, w := w, x := x, lazyFree := false }

/-- The vendored memory of an entry state, with `vdso` choosing the vDSO's bytes. -/
def entryMemory (st : EntryState) (vdso : BitVec 64 → BitVec 8) : Memory :=
  ⟨fun a => match st.cell a.toNat with
    | .unmapped => none
    | .data b w x => some (some (cellPerm w x), b.toBitVec)
    | .opaque => some (some Perm.ro, vdso a)⟩

/-- A vendored state at an entry state, every other register zero. -/
def ofEntry (st : EntryState) (vdso : BitVec 64 → BitVec 8) : State :=
  { pc := BitVec.ofNat 64 st.pc, sp := BitVec.ofNat 64 st.sp, mem := entryMemory st vdso }

/-- **Every entry state has a vendored state at it** when its program counter and stack pointer
are 64-bit addresses, for every choice of the vDSO's bytes. -/
theorem ofEntry_agrees (st : EntryState) (vdso : BitVec 64 → BitVec 8) (hpc : st.pc < 2 ^ 64)
    (hsp : st.sp < 2 ^ 64) : Agrees st (ofEntry st vdso) where
  pc := by simp [ofEntry, Nat.mod_eq_of_lt hpc]
  sp := by simp [ofEntry, Nat.mod_eq_of_lt hsp]
  status := rfl
  trace := rfl
  cells a := by
    simp only [ofEntry, entryMemory]
    split <;> rename_i h <;> rw [h]
    · intro p v; simp
    · exact ⟨_, rfl, rfl, rfl, rfl, rfl⟩
    · exact ⟨_, _, rfl, rfl, rfl, rfl⟩

section ImageEntry

open Concrete.NativeImage.Elf64

variable {p : Profile} {bytes : ByteArray} {img : Image} {a : LinuxEntry.Arch} {l : LinuxEntry.Launch}

/-- **The entry state of an accepted image under an admissible launch has 64-bit program counter
and stack pointer**, so a vendored state agrees with it (`ofEntry_agrees`). -/
theorem launch_pc_sp (ok : parse p bytes = .ok img) (adm : LinuxEntry.Admissible a p img.headers l) :
    (LinuxEntry.launch img a l).pc < 2 ^ 64 ∧ (LinuxEntry.launch img a l).sp < 2 ^ 64 := by
  constructor
  · obtain ⟨s, hs, -, -, hi⟩ := parse_entry ok
    have hend := parse_pageEnd_lt ok s hs
    have hfile := (parse_segment_valid ok s hs).fileWithinMemory
    have hpage : s.address + s.memorySize ≤ s.pageEnd p.pageSize := Nat.le_add_right _ _
    show img.entry < 2 ^ 64
    omega
  · have := LinuxEntry.launch_sp ok adm
    have := adm.topBelowLimit
    have := (parse_profile ok).below64
    omega

/-- A code byte of an accepted image, at a state at its entry state: the machine reads the file's
byte there, and the byte is executable. -/
theorem codeByte_cell (ok : parse p bytes = .ok img) (adm : LinuxEntry.Admissible a p img.headers l)
    {s : State} (hs : Agrees (LinuxEntry.launch img a l) s) {addr : Nat} {b : UInt8}
    (hc : img.codeByte addr = some b) {v : BitVec 64} (hv : v.toNat = addr) :
    s.mem.read8 v = b.toBitVec ∧ (s.mem.perm v).x = true := by
  have ⟨hx, hb⟩ := codeByte_some hc
  obtain ⟨seg, hat, hcell⟩ := LinuxEntry.cell_of_byteAt ok adm hb
  have hxs : seg.executable = true := by rw [Image.executableAt_def, hat] at hx; simpa using hx
  have hag := hs.cells v
  rw [hv, hcell] at hag
  obtain ⟨q, hq, -, -, hqx, -⟩ := hag
  refine ⟨?_, ?_⟩
  · delta Memory.read8; rw [hq]
  · delta Memory.perm; rw [hq]; exact hqx.trans hxs

/-- **The word the machine fetches is the file's**: at a state at the entry state of an accepted
image under an admissible launch, where the program counter is 4-byte aligned and the ELF reader
fetches the four code bytes `b0 b1 b2 b3` there, `fetch` returns their little-endian word. -/
theorem fetch_image (ok : parse p bytes = .ok img) (adm : LinuxEntry.Admissible a p img.headers l)
    {s : State} (hs : Agrees (LinuxEntry.launch img a l) s) (hal : s.pc.toNat % 4 = 0)
    {b0 b1 b2 b3 : UInt8} (hf : img.fetch s.pc.toNat 4 = some [b0, b1, b2, b3]) :
    fetch s = some (b3.toBitVec ++ b2.toBitVec ++ b1.toBitVec ++ b0.toBitVec) := by
  obtain ⟨-, hk⟩ := fetch_some hf
  have c0 : img.codeByte (s.pc.toNat + 0) = some b0 := hk 0 (by decide)
  have c1 : img.codeByte (s.pc.toNat + 1) = some b1 := hk 1 (by decide)
  have c2 : img.codeByte (s.pc.toNat + 2) = some b2 := hk 2 (by decide)
  have c3 : img.codeByte (s.pc.toNat + 3) = some b3 := hk 3 (by decide)
  have hlt : s.pc.toNat + 3 < 2 ^ 64 := by
    obtain ⟨-, hb⟩ := codeByte_some c3
    rw [Image.byteAt_def] at hb
    cases hat : img.segmentAt (s.pc.toNat + 3) with
    | none => simp [hat] at hb
    | some seg =>
      have := LinuxEntry.lt_userLimit_of_segmentAt ok hat
      have := (parse_profile ok).below64
      omega
  have e1 : (s.pc + 1#64).toNat = s.pc.toNat + 1 := by rw [BitVec.toNat_add]; simp; omega
  have e2 : (s.pc + 1#64 + 1#64).toNat = s.pc.toNat + 2 := by rw [BitVec.toNat_add, e1]; simp; omega
  have e3 : (s.pc + 1#64 + 1#64 + 1#64).toNat = s.pc.toNat + 3 := by rw [BitVec.toNat_add, e2]; simp; omega
  have f2 : (s.pc + 2#64).toNat = s.pc.toNat + 2 := by rw [BitVec.toNat_add]; simp; omega
  have f3 : (s.pc + 3#64).toNat = s.pc.toNat + 3 := by rw [BitVec.toNat_add]; simp; omega
  have d0 := codeByte_cell ok adm hs c0 (v := s.pc) (by simp)
  have d0' := codeByte_cell ok adm hs c0 (v := s.pc + 0#64) (by simp)
  have d1 := codeByte_cell ok adm hs c1 e1
  have d2 := codeByte_cell ok adm hs c2 e2
  have d2' := codeByte_cell ok adm hs c2 f2
  have d3 := codeByte_cell ok adm hs c3 e3
  have d3' := codeByte_cell ok adm hs c3 f3
  have hx : s.mem.canExec s.pc 4 = ((s.mem.perm s.pc).x && ((s.mem.perm (s.pc + 1#64)).x &&
      ((s.mem.perm (s.pc + 1#64 + 1#64)).x && ((s.mem.perm (s.pc + 1#64 + 1#64 + 1#64)).x && true)))) :=
    rfl
  have hw : s.mem.read32 s.pc = s.mem.read8 (s.pc + 3#64) ++ s.mem.read8 (s.pc + 2#64) ++
      s.mem.read8 (s.pc + 1#64) ++ s.mem.read8 (s.pc + 0#64) := rfl
  rw [fetch, hx, d0.2, d1.2, d2.2, d3.2, hw, d0'.1, d1.1, d2'.1, d3'.1]
  simp only [hal, Bool.and_self, and_self, ↓reduceIte]

end ImageEntry

end Concrete.NativeImage.Arm64Svc
