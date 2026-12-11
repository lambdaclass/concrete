import Concrete.NativeImage.LinuxEntry

/-!
# The Linux system calls of slice 0's checked images (R-0754)

The owner's [2026-12-10 decision](../../docs/decisions.md#decided-2026-12-10-libc-target) gives
slice 0's checked Linux images no libc: the Concrete-owned entry object (`Concrete.NativeEntry`)
makes two system calls, `exit_group` in `_start` and `_exit`, and `write` in its `write` stub. This file is the part of their model that does not depend on the ISA,
shared by every Linux architecture `LinuxEntry` knows (`Arch`); `Concrete.NativeImage.Arm64Svc`
binds it to AArch64's `svc #0`; no binding to x86-64's `syscall` exists yet.

- `decode` reads a raw call (the values of the number register and the first three argument
  registers, as natural numbers) as a `Call`: it keeps the low 32 bits of the number, of `write`'s
  descriptor and of `exit_group`'s code (Linux reads them as `int`, `unsigned int` and `int`), and
  passes `write`'s buffer and count through unchanged (`const char *`, `size_t`). Every other
  number is refused (`decode_none_iff`).
- `WriteOutcome.Allowed` is the model's set of `write(fd, buf, count)` outcomes: `k` bytes
  delivered, `k ≤ count` and `k ≤ MAX_RW_COUNT`, with `k = 0` admitted (a call that makes no
  progress is not excluded), or a failure `-errno` with `ErrnoValid errno` (`1 ≤ errno ≤ 4095`) and
  nothing delivered. That it contains every value Linux may return is part of the fidelity premise
  below, not a theorem; it also contains values Linux never returns. A short write, an
  interruption (`EINTR`), a full non-blocking pipe (`EAGAIN`), a closed reader with `SIGPIPE`
  ignored (`EPIPE`) and a bad descriptor (`EBADF`) are all in it; the model never chooses for the
  OS. A `write` can also not return: the process is killed by `SIGPIPE`
  (`sigpipe`) when the reader has closed and the signal has its default disposition, which the
  ISA binding models as its own outcome (`Arm64Svc.SvcStep.sigpipe`), which is not excluded here.
  The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
- `Delivers` is what delivering `k` bytes reads: the buffer's first `k` bytes as the process can
  read them, without wrapping past `2^64`.
- `exitStatus` is the status a parent observes after `exit_group(code)`: `code mod 256`.

Not modelled: a signal delivered from outside the process, at any instruction; a signal a `write`
itself generates other than `SIGPIPE`, such as `SIGXFSZ` with its default disposition when the
write starts at the file's `RLIMIT_FSIZE` limit (the ISA binding's only signal outcome at a `write`
is `SIGPIPE`); a seccomp filter or a `ptrace` tracer, which can make either call fail, kill the
process or change its arguments or result (`exit_group` has one outcome here, the exit); and a call
that blocks forever (the ISA binding has no waiting transition, so such a call is outside the
model's executions). Apart from those, that this model admits every outcome these two calls have
on Linux v6.12 for a single-threaded process (it admits some Linux never produces, such as `k = 0`
for a positive count on most files) is the process-model fidelity premise R-0754 names, not a
theorem.

Sources (tag `v6.12`): the generic system-call table `include/uapi/asm-generic/unistd.h`
(`__NR_write` 64, `__NR_exit_group` 94, used by arm64), x86-64's
`arch/x86/entry/syscalls/syscall_64.tbl` (`write` 1, `exit_group` 231); the number's width in
`arch/arm64/kernel/syscall.c` (`el0_svc_common(regs, regs->regs[8], ...)` takes `int scno`) and
`arch/x86/entry/common.c` (`do_syscall_64(regs, int nr)`); the arguments' widths in
`fs/read_write.c` (`SYSCALL_DEFINE3(write, unsigned int, fd, const char __user *, buf, size_t,
count)`) and `kernel/exit.c` (`SYSCALL_DEFINE1(exit_group, int, error_code)`), whose
`SYSCALL_DEFINE` wrappers convert each 64-bit register to the declared type; `MAX_RW_COUNT` in
`include/linux/fs.h` (`INT_MAX & PAGE_MASK`), `MAX_ERRNO` in `include/linux/err.h` (4095),
`do_group_exit`'s `(exit_code & 0xff) << 8` in `kernel/exit.c`, `EAGAIN` (11) and `EPIPE` (32) in
`include/uapi/asm-generic/errno-base.h`, and `SIGPIPE` (13) and `SIGILL`
(4) in `include/uapi/asm-generic/signal.h`.
-/

namespace Concrete.NativeImage.Syscall

open Concrete.NativeImage.LinuxEntry

/-- The calls a checked slice-0 image may make. The arguments are natural numbers; `decode`
reduces the descriptor and exit code to 32 bits and passes the buffer and count through. -/
inductive Call where
  | write (fd buf count : Nat)
  | exitGroup (code : Nat)
  deriving DecidableEq, Repr

/-- `__NR_write`. -/
def nrWrite : Arch → Nat
  | .aarch64 => 64
  | .x86_64 => 1

/-- `__NR_exit_group`. -/
def nrExitGroup : Arch → Nat
  | .aarch64 => 94
  | .x86_64 => 231

theorem nrWrite_ne_nrExitGroup (a : Arch) : nrWrite a ≠ nrExitGroup a := by
  cases a <;> decide

/-- The width of a C `int` or `unsigned int` argument: Linux reads the register's low 32 bits. -/
def low32 (v : Nat) : Nat := v % 2 ^ 32

/-- The call a raw system call makes, from the value of its number register `nr` and of its first
three argument registers. Linux reads the number and `write`'s descriptor and
`exit_group`'s code as 32-bit values (`low32`), and `write`'s buffer and count whole. Every number
other than `write`'s and `exit_group`'s is refused (`none`). -/
def decode (a : Arch) (nr a0 a1 a2 : Nat) : Option Call :=
  if low32 nr = nrWrite a then some (.write (low32 a0) a1 a2)
  else if low32 nr = nrExitGroup a then some (.exitGroup (low32 a0))
  else none

theorem decode_write (a : Arch) (a0 a1 a2 : Nat) :
    decode a (nrWrite a) a0 a1 a2 = some (.write (low32 a0) a1 a2) := by
  have : nrWrite a < 2 ^ 32 := by cases a <;> decide
  simp [decode, low32, Nat.mod_eq_of_lt this]

theorem decode_exitGroup (a : Arch) (a0 a1 a2 : Nat) :
    decode a (nrExitGroup a) a0 a1 a2 = some (.exitGroup (low32 a0)) := by
  have : nrExitGroup a < 2 ^ 32 := by cases a <;> decide
  simp [decode, low32, Nat.mod_eq_of_lt this, Ne.symm (nrWrite_ne_nrExitGroup a)]

/-- **Exactly two numbers are accepted**, read as 32-bit values: every other call is refused. -/
theorem decode_none_iff {a : Arch} {nr a0 a1 a2 : Nat} :
    decode a nr a0 a1 a2 = none ↔ low32 nr ≠ nrWrite a ∧ low32 nr ≠ nrExitGroup a := by
  unfold decode
  split
  · simp_all
  · split <;> simp_all

theorem decode_some_iff {a : Arch} {nr a0 a1 a2 : Nat} {c : Call} :
    decode a nr a0 a1 a2 = some c ↔
      (low32 nr = nrWrite a ∧ c = .write (low32 a0) a1 a2) ∨
        (low32 nr = nrExitGroup a ∧ c = .exitGroup (low32 a0)) := by
  have hne := nrWrite_ne_nrExitGroup a
  unfold decode
  by_cases h₁ : low32 nr = nrWrite a
  · rw [ite_eq_left h₁]; constructor
    · intro e; cases e; exact .inl ⟨h₁, rfl⟩
    · rintro (⟨-, rfl⟩ | ⟨e, -⟩)
      · rfl
      · exact absurd (h₁.symm.trans e) hne
  · rw [ite_eq_right h₁]
    by_cases h₂ : low32 nr = nrExitGroup a
    · rw [ite_eq_left h₂]; constructor
      · intro e; cases e; exact .inr ⟨h₂, rfl⟩
      · rintro (⟨e, -⟩ | ⟨-, rfl⟩)
        · exact absurd e h₁
        · rfl
    · rw [ite_eq_right h₂]; constructor
      · intro e; cases e
      · rintro (⟨e, -⟩ | ⟨e, -⟩)
        · exact absurd e h₁
        · exact absurd e h₂

/-- `MAX_RW_COUNT` for a page size: `INT_MAX & PAGE_MASK`. -/
def maxRwCount (page : Nat) : Nat := (2 ^ 31 - 1) / page * page

/-- `MAX_ERRNO`: a return word in `[2^64 - 4095, 2^64)` is `-errno`. -/
def maxErrno : Nat := 4095

/-- **The modeled errno range of a failing `write`**: `1 ≤ errno ≤ MAX_ERRNO`, so its return word
`2^64 - errno` lies in Linux's `-errno` range and is never `0`. The one statement of the rule: the
failure clause of `WriteOutcome.Allowed`, the executor's `.failed` policy (`Arm64Run.svcNext`) and
`Arm64Run.FailedWrite` all use it. -/
def ErrnoValid (errno : Nat) : Prop := 1 ≤ errno ∧ errno ≤ maxErrno

instance : DecidablePred ErrnoValid := fun _ => inferInstanceAs (Decidable (_ ∧ _))

/-- What a `write` call returns. -/
inductive WriteOutcome where
  /-- `k` bytes delivered, in order, from the start of the buffer. -/
  | delivered (k : Nat)
  /-- Failure with this `errno`; nothing delivered. -/
  | failed (errno : Nat)
  deriving DecidableEq, Repr

namespace WriteOutcome

/-- The outcomes the model admits for `write(fd, buf, count)` on a profile with this page size: a
delivered count at most `count` and `MAX_RW_COUNT`, or a failure with `ErrnoValid`. That these
include every outcome Linux allows is part of the module's fidelity premise, not a theorem; they
include more (such as `k = 0` for a positive count on most files). -/
def Allowed (page count : Nat) : WriteOutcome → Prop
  | .delivered k => k ≤ count ∧ k ≤ maxRwCount page
  | .failed errno => ErrnoValid errno

/-- The number of bytes delivered. -/
def count : WriteOutcome → Nat
  | .delivered k => k
  | .failed _ => 0

/-- The return word: the count, or `2^64 - errno` (`-errno` in 64-bit two's complement). For an
allowed outcome it is below `2^64` (`ret_lt`). -/
def ret : WriteOutcome → Nat
  | .delivered k => k
  | .failed errno => 2 ^ 64 - errno

theorem count_le {page n : Nat} {o : WriteOutcome} (h : o.Allowed page n) : o.count ≤ n := by
  cases o with
  | delivered k => exact h.1
  | failed => exact Nat.zero_le _

/-- The return word of an allowed outcome is below `2^64`. -/
theorem ret_lt {page n : Nat} {o : WriteOutcome} (h : o.Allowed page n) : o.ret < 2 ^ 64 := by
  cases o with
  | delivered k =>
    have := h.2; have : maxRwCount page ≤ 2 ^ 31 - 1 := Nat.div_mul_le_self _ _
    simp only [ret]; omega
  | failed e => have := h.1; simp only [ret]; omega

/-- An allowed failure's return word exceeds `MAX_RW_COUNT`, so it is never an allowed delivered
count and the caller can tell them apart. -/
theorem ret_failed_gt {page n e : Nat} (h : (WriteOutcome.failed e).Allowed page n) :
    maxRwCount page < (WriteOutcome.failed e).ret := by
  have := h.2; have : maxRwCount page ≤ 2 ^ 31 - 1 := Nat.div_mul_le_self _ _
  simp only [ret, maxErrno] at *; omega

end WriteOutcome

/-- `bytes` are the bytes at `buf`, `buf + 1`, …, each readable to the process (`get`), the last
below `2^64`. -/
def Delivers (get : Nat → Option UInt8) (buf : Nat) (bytes : List UInt8) : Prop :=
  buf + bytes.length ≤ 2 ^ 64 ∧ ∀ i (h : i < bytes.length), get (buf + i) = some bytes[i]

/-- For `buf ≤ 2^64`, delivering no bytes holds without any byte being readable. -/
theorem delivers_nil (get : Nat → Option UInt8) {buf : Nat} (h : buf ≤ 2 ^ 64) :
    Delivers get buf [] :=
  ⟨by simpa using h, fun _ h => absurd h (Nat.not_lt_zero _)⟩

/-- The bytes delivered are determined by the memory: two deliveries of the same length agree. -/
theorem delivers_unique {get : Nat → Option UInt8} {buf : Nat} {b₁ b₂ : List UInt8}
    (h₁ : Delivers get buf b₁) (h₂ : Delivers get buf b₂) (hl : b₁.length = b₂.length) : b₁ = b₂ := by
  apply List.ext_getElem hl
  intro i hi₁ hi₂
  have e₁ := h₁.2 i hi₁; have e₂ := h₂.2 i hi₂
  rw [e₁] at e₂; exact Option.some.inj e₂

/-- `SIGILL`, delivered for a permanently undefined instruction. -/
def sigill : Nat := 4

/-- `SIGPIPE`, delivered by a `write` to a pipe or socket whose reader has closed. -/
def sigpipe : Nat := 13

/-- `EPIPE`, returned instead when `SIGPIPE` is ignored or blocked. -/
def epipe : Nat := 32

/-- `EAGAIN`, returned by a `write` that cannot take a byte now: for example to a full pipe with
`O_NONBLOCK` set, even while its reader drains it, or to a socket whose `SO_SNDTIMEO` expires. -/
def eagain : Nat := 11

/-- The exit status a parent observes after `exit_group(code)` (`WEXITSTATUS`). -/
def exitStatus (code : Nat) : Nat := code % 256

theorem exitStatus_lt (code : Nat) : exitStatus code < 256 := Nat.mod_lt _ (by decide)

/-- `exit_group`'s 32-bit code and the whole register give the same status. -/
theorem exitStatus_low32 (code : Nat) : exitStatus (low32 code) = exitStatus code := by
  unfold exitStatus low32; omega

/-- A result word below 256 is its own exit status, as the no-libc entry passes it. -/
theorem exitStatus_of_lt {code : Nat} (h : code < 256) : exitStatus code = code := Nat.mod_eq_of_lt h

/-- On the page sizes the reader admits, `MAX_RW_COUNT` is `2^31 - page`: `0x7ffff000` for 4 KiB
pages. -/
theorem maxRwCount_wf {p : Elf64.Profile} (wf : p.WellFormed) :
    maxRwCount p.pageSize = 2 ^ 31 - p.pageSize := by
  rcases wf.pageSize with h | h | h <;> rw [h] <;> decide

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Syscall.WriteOutcome.count.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Syscall.WriteOutcome.count.eq_2

end Concrete.NativeImage.Syscall
