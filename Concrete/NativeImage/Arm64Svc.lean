import Concrete.NativeImage.Syscall
import Arm64.Trusted.ISA.Eval
import Arm64.Trusted.ISA.Decode

/-!
# `svc #0` on aarch64-linux, over the vendored DeepMind model (R-0754)

The vendored evaluator (`Arm64.execInstWithSvc`, `vendor/deepmind-arm64`) hands `svc #0` to a
handler `State → State`; this file models the handler as a relation, so the OS's choices stay
open: `SvcStep page s s'` relates `s` to the modeled successors of the call decoded from `s`'s
registers, on a profile with page size `page`; it does not inspect the instruction, and `Step.svc`
applies it where a running state fetches a non-UDF word that decodes to `svc #0`. No theorem
relates it to Linux. Its fidelity obligation runs in one direction: every state Linux
can leave after an in-scope call is one the relation admits; the relation may admit more (an
over-approximation, such as a zero-byte success for a positive count; the premise is stated in
`Syscall`'s header). The call is read from the registers Linux reads, at the widths it
reads them (`x8`'s low 32 bits the number, `x0`–`x2` the arguments; `Syscall.decode`), and:

- `write(fd, buf, count)`: either an allowed return (`Syscall.WriteOutcome.Allowed`), which
  delivers the bytes the process can read at `buf` (`readable`, `Syscall.Delivers`), appends one
  `TraceEvent.writeByte (OutputStream.ofFd fd)` per byte to the trace, puts the return word in
  `x0` and advances the program counter (`afterWrite`; `write_frame` states the memory, status,
  stack pointer and other general registers unchanged); or the process is
  killed by `SIGPIPE` (`SvcStep.sigpipe`: status `.Signaled 13`) after delivering any readable
  prefix of the buffer of length at most both `count` and `MAX_RW_COUNT`, possibly empty. The rule
  has no premise on the descriptor or the signal's disposition, so it admits this outcome at every
  `write`. It is there for what Linux does for a pipe or socket whose last reader closes, when the
  signal has its default disposition: `pipe_write` can copy part of the buffer, wait for room, and
  then find no reader (`fs/pipe.c`, `pipe_write`).
- `exit_group(code)`: the status becomes `.Exited x0` (set directly; the vendored model has no exit
  handler of its own); the status a parent observes is `Syscall.exitStatus` of it.
- any other number: the status becomes the vendored `noSyscalls` exception, so the process is
  refused, never continued (`refuse_status`).

The relation makes no progress claim.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.

`Step` places this relation in the machine: from a running state, fetch the 4-byte-aligned
executable word at the program counter, then

- a word in the permanently undefined space `0x0000xxxx` (`UDF #imm16`, `udfWord`) kills the
  process with `SIGILL` (`Step.undefined`: status `.Signaled 4`), as Linux does;
- otherwise decode it with the vendored decoder; `svc #0` takes `SvcStep`, and any other
  instruction runs by `execInstWithSvc noSyscalls` only if it is in the checked Linux domain
  (`inDomain`): the whole system-instruction class (`systemClass`: exception generation, hints,
  barriers, system-register moves, `DC ZVA`, `UDF`) is outside it except the allow-list
  (`systemAllowed`: only `NOP`). So `brk` (which the vendored evaluator turns into `.Exited 101` or
  `.Halted`, where Linux delivers `SIGTRAP`), `svc #imm` with `imm ≠ 0`, `WFI`, `DC ZVA`
  (64 bytes in the vendored model, `4 << DCZID_EL0.BS` on the CPU), `MRS Xt, DCZID_EL0` and the
  barriers have no successor (`outside_no_step`); `hlt`, which the vendored decoder refuses, has
  none either. A vendored `udf` never runs on the vendored evaluator: it is in the system class,
  outside the domain. `Step` tests the UDF space before decoding, and `decode_udfWord` shows that a
  UDF word is either refused by the vendored decoder or decoded as `udf`; the decoder's only `udf`
  rule (in the definition of `Arm64.decode`) matches `0x0000xxxx` less `0`, a fact of that
  definition that no theorem here states.

A fetch that fails, a word the decoder refuses other than the UDF word `0` (which takes the
`SIGILL` step: `udfWord` is tested before decoding), and an instruction outside the domain other
than `svc #0` have no successor. Such a state is stuck: the checker's theorem must prove no run reaches one
(`docs/proposals/final-image-decoder-plan.md`, `RunsRefine`'s safety clause), so the relation never
gives such an instruction an outcome Linux does not have.

Linking to the process model of `LinuxEntry`: `Agrees` relates its entry state to a vendored
`State`, `ofEntry` builds one for every entry state whose program counter and stack pointer are
below `2^64` (`ofEntry_agrees`), and for an accepted image and an admissible launch the entry
state's program counter and stack pointer are below `2^64` (`launch_pc_sp`), and in every state whose memory agrees with the entry state's on the executable
bytes (`CodeAgrees`) the instruction the machine
fetches at an aligned image address is the word of the four executable bytes the ELF reader's loaded
image holds there (`fetch_image`). These are loaded bytes (`Image.fetch`, `Segment.loadedByte`), not
the file's bytes: past the end of the file, and past a segment's file size where it is less than its
memory size, the loaded image holds zero fill.

Not modelled: signals sent from outside the process; a signal a `write` itself generates other
than `SIGPIPE`, such as `SIGXFSZ` with its default disposition at the file's `RLIMIT_FSIZE` limit
(`SvcStep`'s only signal outcome at a `write` is `SvcStep.sigpipe`); a seccomp filter or a `ptrace`
tracer; other threads; a call that blocks forever (the relation has no waiting transition); what
Linux does on a fetch fault; what it does on a data-access fault (the vendored evaluator stops with
an `.Exception` status where Linux delivers `SIGSEGV` or `SIGBUS`); and `svc` with a nonzero
immediate (Linux treats any immediate as a system call; here it is outside the domain, which is
stricter). Whether this relation admits every behavior Linux has, apart from those, is the process-model fidelity premise R-0754 names.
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

/-- A delivered write, written out: `x0` holds the count. -/
theorem afterWrite_delivered (s : State) (fd : Nat) (bytes : List UInt8) (k : Nat) :
    afterWrite s fd bytes (.delivered k) =
      ((s.appendTrace (writeEvents fd bytes)).writeReg64 (.gpr 0#5) (BitVec.ofNat 64 k)).advancePC :=
  rfl

theorem writeEvents_nil (fd : Nat) : writeEvents fd [] = [] := rfl

theorem writeEvents_append (fd : Nat) (a b : List UInt8) :
    writeEvents fd (a ++ b) = writeEvents fd a ++ writeEvents fd b := by
  simp only [writeEvents, List.map_append]

/-- The status of a process killed by `SIGPIPE`. -/
def sigpipeStatus : ExecStatus := .Signaled (BitVec.ofNat 7 Syscall.sigpipe)

/-- The state after a `write` to `fd` killed by `SIGPIPE`, having delivered `bytes` first. -/
def killedAfter (s : State) (fd : Nat) (bytes : List UInt8) : State :=
  (s.appendTrace (writeEvents fd bytes)).setStatus sigpipeStatus

/-- **The modeled successors of the call in `s`'s registers** (`call s`), on a profile with page size
`page`. The relation does not inspect the instruction; `Step.svc` applies it at a non-UDF word that
decodes to `svc #0`. The fidelity premise in `Syscall`'s header asks that these include every state
Linux can leave after an in-scope call; they may include more (an over-approximation). -/
inductive SvcStep (page : Nat) : State → State → Prop where
  | write {s : State} {fd buf count : Nat} (hc : call s = some (.write fd buf count))
      (o : WriteOutcome) (ho : o.Allowed page count) (bytes : List UInt8)
      (hn : bytes.length = o.count) (hd : Delivers (readable s.mem) buf bytes) :
      SvcStep page s (afterWrite s fd bytes o)
  /-- The `write` does not return: it delivers any readable prefix of the buffer of length at most
  both `count` and `MAX_RW_COUNT`, possibly empty, then the process ends with status
  `.Signaled 13` (`SIGPIPE`). No premise on the descriptor or the signal's disposition: the model
  admits this outcome at every `write`; a closed pipe with default `SIGPIPE` handling motivates it. -/
  | sigpipe {s : State} {fd buf count : Nat} (hc : call s = some (.write fd buf count))
      (bytes : List UInt8) (hn : bytes.length ≤ count) (hmax : bytes.length ≤ Syscall.maxRwCount page)
      (hd : Delivers (readable s.mem) buf bytes) :
      SvcStep page s (killedAfter s fd bytes)
  | exitGroup {s : State} {code : Nat} (hc : call s = some (.exitGroup code)) :
      SvcStep page s (s.setStatus (.Exited (s.readReg64 x0)))
  | refuse {s : State} (hc : call s = none) : SvcStep page s (noSyscalls s)

/-- The instruction word at the program counter: 4-byte aligned, all four bytes executable. -/
def fetch (s : State) : Option (BitVec 32) :=
  if s.pc.toNat % 4 = 0 ∧ s.mem.canExec s.pc 4 = true then some (s.mem.read32 s.pc) else none

/-- A word in A64's permanently undefined space `0x0000xxxx` (`UDF #imm16`). -/
def udfWord (w : BitVec 32) : Bool := w.toNat < 2 ^ 16

/-- **The system-instruction class** of the vendored syntax: A64's "branches, exception generating
and system instructions" group less its branches, as far as the vendored decoder reads it.
Exception generation (`svc`, `brk`: `.system`, the only exception-generation rules in the definition
of `Arm64.decode`, which has none for `hlt`), hints (`.nop` is `HINT #0`; `.hint` every other, among them `WFI`, `WFE`, `YIELD`,
`SEV`, `PACIASP`, `BTI`), barriers and `CLREX` (`.barrier`), system-register moves (`MRS`, `MSR`:
`.sysReg`, among them `MRS Xt, DCZID_EL0`), `DC ZVA` (`.dcZva`), and the permanently undefined
`UDF` (`.udf`). Their vendored semantics fix what Linux and the CPU leave open (a `DC ZVA` block of
64 bytes and `DCZID_EL0 = 4`, `WFI` as a no-op, `brk #1` as `.Exited 101` and any other `brk`
as `.Halted`), so none runs on the vendored
evaluator unless the allow-list names it. -/
def systemClass : Instr → Bool
  | .nop | .hint _ | .barrier .. | .sysReg .. | .dcZva _ | .system .. | .udf _ => true
  | _ => false

/-- **The allow-list**: the system instructions run by the vendored evaluator. Only `NOP` (`HINT #0`,
which the vendored decoder reads as `.nop`): its vendored semantics (advance the program counter)
are the architecture's. The patched `answer` LCB control `RunControls.answer_nop_steps` exercises it
on a parsed image. `svc #0` is not
on it: it has its own rule (`Step.svc`), and so has a UDF word (`Step.undefined`). -/
def systemAllowed : Instr → Bool
  | .nop => true
  | _ => false

/-- **The checked Linux instruction domain**: the decoded instructions the machine runs with the
vendored evaluator. Every instruction of the system class is outside it except the allow-list's. -/
def inDomain (i : Instr) : Bool := !systemClass i || systemAllowed i

/-- The status of a process killed by `SIGILL`. -/
def sigillStatus : ExecStatus := .Signaled (BitVec.ofNat 7 Syscall.sigill)

/-- One machine step of a running process on a profile with page size `page`. -/
inductive Step (page : Nat) : State → State → Prop where
  | svc {s s' : State} {w : BitVec 32} (run : s.status = .Running) (hf : fetch s = some w)
      (hu : udfWord w = false) (hd : Arm64.decode w = some svc0) (h : SvcStep page s s') :
      Step page s s'
  | inst {s : State} {w : BitVec 32} {i : Instr} (run : s.status = .Running) (hf : fetch s = some w)
      (hu : udfWord w = false) (hd : Arm64.decode w = some i) (hdom : inDomain i = true) :
      Step page s (execInstWithSvc noSyscalls i s)
  /-- A permanently undefined word: Linux delivers `SIGILL`, which kills the process. -/
  | undefined {s : State} {w : BitVec 32} (run : s.status = .Running) (hf : fetch s = some w)
      (hu : udfWord w = true) : Step page s (s.setStatus sigillStatus)

/-! ## The relation's properties -/

/-- **Every number other than `write`'s (64) and `exit_group`'s (94) is refused**: the step sets
the vendored model's exception status, and nothing else happens. -/
theorem refuse_status {page : Nat} {s s' : State} (h : SvcStep page s s') (hc : call s = none) :
    s' = noSyscalls s ∧ s'.status = .Exception "unmodeled syscall (svc)" := by
  cases h with
  | write hc' => rw [hc] at hc'; cases hc'
  | sigpipe hc' => rw [hc] at hc'; cases hc'
  | exitGroup hc' => rw [hc] at hc'; cases hc'
  | refuse => exact ⟨rfl, rfl⟩

theorem call_none_iff {s : State} :
    call s = none ↔
      Syscall.low32 (s.readReg64 x8).toNat ≠ 64 ∧ Syscall.low32 (s.readReg64 x8).toNat ≠ 94 := by
  rw [call, Syscall.decode_none_iff]; rfl

/-- **What a `write` step does**: either it returns, having read the call from the registers,
delivered the buffer's bytes as the process can read them, at most `count` of them, and grown the
trace by exactly their events; or it delivers such a prefix, possibly empty, and `SIGPIPE` kills the
process. -/
theorem write_step {page : Nat} {s s' : State} {fd buf count : Nat} (h : SvcStep page s s')
    (hc : call s = some (.write fd buf count)) :
    (∃ o bytes, o.Allowed page count ∧ bytes.length = o.count ∧ bytes.length ≤ count ∧
      Delivers (readable s.mem) buf bytes ∧ s' = afterWrite s fd bytes o ∧
      s'.trace = s.trace ++ writeEvents fd bytes) ∨
    (∃ bytes, bytes.length ≤ count ∧ bytes.length ≤ Syscall.maxRwCount page ∧
      Delivers (readable s.mem) buf bytes ∧ s' = killedAfter s fd bytes ∧
      s'.trace = s.trace ++ writeEvents fd bytes ∧ s'.status = sigpipeStatus) := by
  cases h with
  | write hc' o ho bytes hn hd =>
    rw [hc] at hc'; cases hc'
    exact .inl ⟨o, bytes, ho, hn, hn ▸ WriteOutcome.count_le ho, hd, rfl, rfl⟩
  | sigpipe hc' bytes hn hmax hd =>
    rw [hc] at hc'; cases hc'
    exact .inr ⟨bytes, hn, hmax, hd, rfl, rfl, rfl⟩
  | exitGroup hc' => rw [hc] at hc'; cases hc'
  | refuse hc' => rw [hc] at hc'; cases hc'

/-- `write` keeps the memory, status and stack pointer, advances the program counter by 4, puts the
return word in `x0` and keeps every other general register. The statement says nothing of the
other fields of `State`; `afterWrite`'s definition changes only the trace besides these. -/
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

/-- **`exit_group` ends the run** with `x0` as the status; the call's code is its low 32 bits, and
a parent observes either modulo 256 (`exitStatus_low32`). -/
theorem exit_step {page : Nat} {s s' : State} {code : Nat} (h : SvcStep page s s')
    (hc : call s = some (.exitGroup code)) :
    s' = s.setStatus (.Exited (s.readReg64 x0)) ∧ code = Syscall.low32 (s.readReg64 x0).toNat ∧
      s'.trace = s.trace := by
  cases h with
  | write hc' => rw [hc] at hc'; cases hc'
  | sigpipe hc' => rw [hc] at hc'; cases hc'
  | exitGroup hc' =>
    rw [hc] at hc'; cases hc'
    refine ⟨rfl, ?_, rfl⟩
    obtain (⟨-, e⟩ | ⟨-, e⟩) := Syscall.decode_some_iff.mp hc
    · cases e
    · cases e; rfl
  | refuse hc' => rw [hc] at hc'; cases hc'

/-- A step of the machine at `svc #0` is a `SvcStep` from a running state, and conversely. -/
theorem step_svc_iff {page : Nat} {s s' : State} {w : BitVec 32} (hf : fetch s = some w)
    (hu : udfWord w = false) (hd : Arm64.decode w = some svc0) :
    Step page s s' ↔ s.status = .Running ∧ SvcStep page s s' := by
  constructor
  · intro h
    cases h with
    | svc run _ _ _ h => exact ⟨run, h⟩
    | inst _ hf' _ hd' hdom =>
      rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; cases hdom
    | undefined _ hf' hu' => rw [hf] at hf'; cases hf'; rw [hu] at hu'; cases hu'
  · rintro ⟨run, h⟩; exact .svc run hf hu hd h

private theorem beq_false_of_toNat_lt {w c : BitVec 32} (hw : w.toNat < 2 ^ 16)
    (hc : 2 ^ 16 ≤ c.toNat) : (w == c) = false := by
  rw [beq_eq_false_iff_ne]; intro e; rw [e] at hw; omega

/-- **A UDF word decodes to nothing or to a vendored `udf`**: the decoder's rules that come before its
`udf` rule (`NOP`, `svc`, `brk`, `HINT`) all need a bit above bit 15. So a word the decoder reads as
any other instruction is not a UDF word, and `Step.undefined` never applies to it. -/
theorem decode_udfWord {w : BitVec 32} (h : udfWord w = true) :
    Arm64.decode w = none ∨ ∃ imm, Arm64.decode w = some (.udf imm) := by
  by_cases h0 : w = 0#32
  · subst h0; left; decide +kernel
  · right
    have hlt : w.toNat < 2 ^ 16 := by simpa [udfWord] using h
    have hand : ∀ m : BitVec 32, (w &&& m).toNat < 2 ^ 16 := fun m => by
      rw [BitVec.toNat_and]; exact Nat.lt_of_le_of_lt Nat.and_le_left hlt
    have e1 := beq_false_of_toNat_lt (c := 0xd503201f#32) hlt (by decide)
    have e2 := beq_false_of_toNat_lt (c := 0xd4000001#32) (hand 0xffe0001f#32) (by decide)
    have e3 := beq_false_of_toNat_lt (c := 0xd4200000#32) (hand 0xffe0001f#32) (by decide)
    have e4 := beq_false_of_toNat_lt (c := 0xd503201f#32) (hand 0xfffff01f#32) (by decide)
    have e5 : ((w &&& 0xffff0000#32) == 0x00000000#32 && w != 0#32) = true := by
      simp only [Bool.and_eq_true, bne_iff_ne, ne_eq, h0, not_false_eq_true, and_true, beq_iff_eq]
      apply BitVec.eq_of_getLsbD_eq
      intro i hi
      rw [BitVec.getLsbD_and]
      by_cases h16 : i < 16
      · have : ∀ j : Fin 16, (0xffff0000#32).getLsbD j = false := by decide
        simp [this ⟨i, h16⟩]
      · have : w.getLsbD i = false := by
          rw [← BitVec.testBit_toNat]
          exact Nat.testBit_lt_two_pow
            (Nat.lt_of_lt_of_le hlt (Nat.pow_le_pow_right (by decide) (by omega)))
        simp [this]
    exact ⟨_, by rw [Arm64.decode]; simp only [e1, e2, e3, e4, e5]; rfl⟩

/-- **An instruction outside the domain has no step**: at a state whose fetched word the vendored
decoder reads as an instruction outside the checked Linux domain, other than `svc #0` (its own rule)
and a vendored `udf` (a UDF word: `SIGILL`), the machine has no step. So no `brk` exits (which the
vendored evaluator alone turns into `.Exited 101` or `.Halted`), and no `svc #imm` with
`imm ≠ 0`, `WFI`, `DC ZVA`, `MRS`, `MSR` or barrier runs. -/
theorem outside_no_step {page : Nat} {s s' : State} {w : BitVec 32} {i : Instr}
    (hf : fetch s = some w) (hd : Arm64.decode w = some i) (hdom : inDomain i = false)
    (hi : i ≠ svc0) (hu : ∀ imm, i ≠ .udf imm) : ¬ Step page s s' := by
  intro hs
  cases hs with
  | svc _ hf' _ hd' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; exact hi rfl
  | inst _ hf' _ hd' hdom' => rw [hf] at hf'; cases hf'; rw [hd] at hd'; cases hd'; rw [hdom] at hdom'; cases hdom'
  | undefined _ hf' hw =>
    rw [hf] at hf'; cases hf'
    rcases decode_udfWord hw with e | ⟨imm, e⟩ <;> rw [hd] at e <;> cases e
    exact hu imm rfl

/-! ## Linking to the entry state -/

/-- A vendored memory cell agrees with an entry-state byte. Every mapped entry byte is readable
and not lazily freed; a vDSO byte is mapped readable and not writable, contents unconstrained. -/
def CellAgrees : Cell → Option (Option Perm × BitVec 8) → Prop
  | .unmapped, c => ∀ (p : Perm) (v : BitVec 8), c ≠ some (some p, v)
  | .data b w x, c => ∃ p : Perm, c = some (some p, b.toBitVec) ∧ p.r = true ∧ p.w = w ∧ p.x = x ∧
      p.lazyFree = false
  | .opaque, c => ∃ p : Perm, ∃ v, c = some (some p, v) ∧ p.r = true ∧ p.w = false ∧ p.lazyFree = false

/-- The cell of a vendored memory at every 64-bit address agrees with the entry state's cell there. -/
def CellsAgree (st : EntryState) (m : Memory) : Prop :=
  ∀ a : BitVec 64, CellAgrees (st.cell a.toNat) (m.cells a)

/-- Every executable byte of the entry state agrees with the vendored memory's cell: what a fetch
reads (`fetch_image`) and no more. -/
def CodeAgrees (st : EntryState) (m : Memory) : Prop :=
  ∀ (a : BitVec 64) (b : UInt8) (w : Bool), st.cell a.toNat = .data b w true →
    CellAgrees (.data b w true) (m.cells a)

/-- **A vendored state is at an entry state**: running, empty trace, the entry's program counter
and stack pointer, and the cell at every 64-bit address agreeing with the entry's. Registers other
than the program counter and stack pointer are unconstrained. (The fixture run controls in
`ConcreteChecks.NativeImage.RunControls` start from the concrete `ofEntry` state, every other
register zero.) -/
structure Agrees (st : EntryState) (s : State) : Prop where
  pc : s.pc.toNat = st.pc
  sp : s.sp.toNat = st.sp
  status : s.status = .Running
  trace : s.trace = []
  cells : CellsAgree st s.mem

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

/-- A code byte of an accepted image, in a state whose memory agrees with its entry state's on the
executable bytes: the machine reads there the loaded byte `img.codeByte` returns (`Segment.loadedByte`:
the file's byte, or zero fill where the segment's pages have no file byte), and the byte is
executable. -/
theorem codeByte_cell (ok : parse p bytes = .ok img) (adm : LinuxEntry.Admissible a p img.headers l)
    {s : State} (hs : CodeAgrees (LinuxEntry.launch img a l) s.mem) {addr : Nat} {b : UInt8}
    (hc : img.codeByte addr = some b) {v : BitVec 64} (hv : v.toNat = addr) :
    s.mem.read8 v = b.toBitVec ∧ (s.mem.perm v).x = true := by
  have ⟨hx, hb⟩ := codeByte_some hc
  obtain ⟨seg, hat, hcell⟩ := LinuxEntry.cell_of_byteAt ok adm hb
  have hxs : seg.executable = true := by rw [Image.executableAt_def, hat] at hx; simpa using hx
  rw [hxs] at hcell
  obtain ⟨q, hq, -, -, hqx, -⟩ := hs v b seg.writable (hv ▸ hcell)
  refine ⟨?_, ?_⟩
  · delta Memory.read8; rw [hq]
  · delta Memory.perm; rw [hq]; exact hqx

/-- **The word the machine fetches is the loaded image's**: in a state whose memory agrees with the
entry state of an accepted image under an admissible launch on the executable bytes, where the
program counter is 4-byte aligned and the ELF reader's loaded image holds the four executable bytes
`b0 b1 b2 b3` there (`Image.fetch`), `fetch` returns their little-endian word. These are loaded
bytes, not file bytes: where the loaded image holds zero fill (`Segment.loadedByte`), so does the
word. -/
theorem fetch_image (ok : parse p bytes = .ok img) (adm : LinuxEntry.Admissible a p img.headers l)
    {s : State} (hs : CodeAgrees (LinuxEntry.launch img a l) s.mem) (hal : s.pc.toNat % 4 = 0)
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

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Svc.killedAfter.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Svc.sigpipeStatus.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Svc.cellPerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Svc.sigillStatus.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Arm64Svc.afterWrite.eq_1

end Concrete.NativeImage.Arm64Svc
