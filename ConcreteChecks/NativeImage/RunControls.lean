import Concrete.NativeImage.Arm64WriteAll
import Concrete.NativeImage.EntryWords
import ConcreteChecks.NativeImage.EntryControls
import ConcreteChecks.NativeImage.ElfControls

/-!
# Whole-image runs of the freestanding aarch64-linux images (R-0754)

For each committed freestanding image (`tests/golden/native_image/aarch64-linux/`, whole, as
`LEBytes`: the compiler's real output, checked against the files and a fresh build by
`scripts/checks/compiler/native_image_census.lean`), under a fixed fixture launch
(`EntryControls.armLaunch`) and fixed vDSO bytes (`vdso0`), the kernel evaluates:

1. the ELF reader parses the image (`Elf64.parseWith`, carried to the file by
   `Elf64.parse_ok_of_get`), and the launch is admissible for the headers it returns;
2. `LinuxEntry.entryState` gives the program counter, the stack pointer and the address space at
   entry, and `Arm64Svc.ofEntry` a vendored machine state with that program counter and stack
   pointer and memory built from that address space and the vDSO bytes (`Agrees` with it,
   `Arm64Svc.ofEntry_agrees`);
3. `Arm64Run.detRun` follows `Arm64Run.next` under `.full` from there while `Arm64Run.detAt` holds
   (every running state except one at a non-UDF `svc #0` issuing `write`): to a stopped state for
   `answer`, and for `trap` to the caller's `bl` to the runtime's `concrete_rt_write_all`, then one
   step through it.

For `trap`, the executions past that `bl` are covered by the symbolic loop lemmas, not evaluated.
`detRun` stops at the first state where the caller's `bl` into `write_all` is checked; the kernel
also checks `Arm64WriteAll.tailAt` (the `_exit` call at the return address), and the loop theorem
and `tailAt_sound` give `Arm64Run.AllReady` from the state the `bl` lands in.
The entry of `write_all` is the target of the `bl` that `Arm64WriteAll.callsWriteAll` checks, stated in its documentation.
The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.
Here the buffer's readability premise is `readBytes` evaluated on the reached state, and the
continuation premise is `tailAt_sound`'s. The checks take the image, the fixture launch and the
expected observations; `write_all`'s entry is not among them: the run decodes it from the checked
`bl`.

`runsQuiet_sound` and `runsThrough_sound` turn that evaluation into the statement `Runs`, for every
file whose bytes are the image's, about the executions from the entry state under the launch
premise (`Arm64Run.ReadyRun`); `Runs` and `Arm64Run.AllReady` state what is claimed.
The launch premise is `Arm64Run.StderrReady` (catalog id `P_stderr_exit`), stated only in its documentation.
The states of the deterministic stretch are what the composed executor `Arm64Run.next` computes
from the parsed image: the vendored evaluator for an instruction in `Arm64Svc.inDomain`, and
Concrete's own rules for a `svc #0` (`Arm64Run.svcNext`, which takes `answer`'s `exit_group`) and
for a UDF word; past the `bl`, `RunControls.returns` checks its goal on a constructed state, as its
documentation states.

Expected observations: `answer` (`tests/slice0/answer.con`) exits 42 with empty streams; `trap`
(`tests/slice0/trap.con`) writes `trapLine` to stderr, then exits 134. They are the observations
the Nix package check requires of the same images on hardware (`nix/QualifyPolicy.lean`, `smoke`).
The `answer` checks use `stops`, whose stretch steps only from states where `detAt` holds, so it
takes no step at a `svc #0` issuing `write`.

**Other outcomes of the trap's write, without the premise.** These controls run, from the parsed
image, a `trap` execution killed by `SIGPIPE` before any byte reaches stderr
(`trap_sigpipe_possible`) or after the first ten (`trap_sigpipe_prefix_possible`), and ones whose
first write returns `-EPIPE` (`trap_epipe_possible`) or `-EAGAIN` (`trap_eagain_possible`), after
which the runtime stops writing and exits 134 with stderr empty. These are particular runs: a
failed write after a delivered prefix also stops the loop and exits 134, with that prefix kept on
stderr, which no control here states. The two failed-write statements differ
(`epipe_ne_eagain`). A successful write of no bytes is not a failed write
(`delivered_zero_not_failed`: the `trap` LLVM image with `write_all`'s count load replaced by
`movz x2, #0`, run by the executor to that `write` and through it).
The write steps `Arm64Run.ShortWrite` and `Arm64Run.FailedWrite` are stated in their documentation.

**A short write under the premise, then the rest of the line.** For each `trap` image,
`trap_llvm_short_write_ready` and `trap_lcb_short_write_ready` give an execution under the premise
whose step at the trap's `write` returns 7 bytes, continued under the premise to exit 134 with the
whole line on stderr, evaluated by `via` under the policy `.upTo 7` (`via` refuses a policy outside
`WritePolicy.progress`, `via_refuses_failed`).
The step predicate of a `RunControls.ReadyVia` control is in its statement.
The premise restricted to full writes (`FullReady`) admits no such step (`fullReady_no_short`).

Scope (the general theorem is the plan's, `docs/proposals/final-image-decoder-plan.md`): one
launch, the fixed witness `EntryControls.armLaunch` of each fixture; one choice of the vDSO's
bytes (`vdso0`, all zero).

Negative controls, each isolating one comparison, one input or one rule of the relation:
- `wrong_code_refused`: the `answer` LCB check with 43 expected instead of 42;
- `stderr_byte_refused`: the `trap` LCB check with the line's final newline replaced by a space;
- `exit_stub_patched_refused`: the `trap` LLVM image with the `_exit` stub's `movz x8, #94`
  replaced by `movz x8, #93` (`exit`, which `SvcStep` refuses), the only word changed; the patched
  image still parses with an admissible launch (`patched_admitted`), and an execution under the
  premise writes the trap line and stops in the refused call's exception (`refusedStatus`, the
  status `noSyscalls` sets), which `Runs` excludes (`EveryReadyRun.stopped`);
- `brk_patched_refused`: the same image with `_exit`'s `svc #0` replaced by `brk #1`, which the
  vendored evaluator alone turns into `.Exited 101`; an execution under
  the premise reaches it running with no step (`Arm64Svc.inDomain`), which `Runs` excludes
  (`EveryReadyRun.progress`);
- `udf_patched_executes`, `udf_patched_sigill`: the same image with `_exit`'s `movz x8, #94`
  replaced by `udf #0`: the executor runs it from the parsed entry state under the premise, writes
  the trap line and steps from the fetched UDF word to a state with status `SIGILL` and the trap
  line on stderr (`Arm64Svc.Step.undefined`); and every stopped state an execution under the
  premise reaches has that status and stderr (`EveryReadyRun`).

Positive control of the allow-list: `answer_nop_steps`, the `answer` LCB image with a `b #4` on its
executed path replaced by `NOP` (the only word changed): an execution under the premise from the
parsed image reaches the `NOP`, the machine steps from it, and the run exits 42.
-/

namespace ConcreteChecks.NativeImage.RunControls

open Arm64
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run Concrete.NativeImage.Arm64Sym
open Concrete.NativeImage.Arm64WriteAll
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls

/-- The vDSO's bytes in the run's start state: zero at every address, a fixed model choice. -/
def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The fuel of a deterministic stretch: more steps than any here takes. -/
def fuel : Nat := 1000

/-- The bound claimed on the length of every execution. -/
def bound : Nat := 4000

/-- The page size of the profile the images are read with. -/
abbrev page : Nat := aarch64Linux.pageSize

/-- The kernel-evaluated check: the reader accepts `image`, `l` is admissible for its headers, and
`k` holds of the vendored state at the entry state. -/
def launched (image : LEBytes) (l : Launch) (k : State → Bool) : Bool :=
  match parseWith aarch64Linux image.length (readLEFrom image.get) with
  | .ok h => decide (Admissible .aarch64 aarch64Linux h l) &&
      k (ofEntry (entryState .aarch64 aarch64Linux h image.get l) vdso0)
  | .error _ => false

/-- What `launched` establishes, for every file whose bytes are the image's. -/
def Launched (image : LEBytes) (l : Launch) (P : State → Prop) : Prop :=
  ∀ bytes : ByteArray, (∀ i, bytes.data[i]? = image.get i) →
    ∃ img, parse aarch64Linux bytes = .ok img ∧ img.bytes = bytes ∧
      Admissible .aarch64 aarch64Linux img.headers l ∧
      Agrees (launch img .aarch64 l) (ofEntry (launch img .aarch64 l) vdso0) ∧
      P (ofEntry (launch img .aarch64 l) vdso0)

theorem launched_sound {image : LEBytes} {l : Launch} {k : State → Bool} {P : State → Prop}
    (hk : ∀ s, k s = true → P s) (decided : launched image l k = true) : Launched image l P := by
  intro bytes agree
  unfold launched at decided
  split at decided
  next h hp =>
    obtain ⟨h', ok, hp'⟩ := parse_ok_of_get (LEBytes.size_of_agree agree) (fun i _ => agree i)
      (by rw [hp]; rfl)
    rw [hp] at hp'
    cases hp'
    rw [Bool.and_eq_true, decide_eq_true_eq] at decided
    obtain ⟨adm, ran⟩ := decided
    have hlaunch : launch ⟨bytes, aarch64Linux, h⟩ .aarch64 l =
        entryState .aarch64 aarch64Linux h image.get l := by
      have hget : (⟨bytes, aarch64Linux, h⟩ : Image).get = image.get := funext agree
      simp only [launch, hget]
    obtain ⟨hpc, hsp⟩ := launch_pc_sp ok adm
    refine ⟨_, ok, rfl, adm, ofEntry_agrees _ _ hpc hsp, ?_⟩
    rw [hlaunch]
    exact hk _ ran
  next => cases decided

/-- The stopped state a run is expected to end in: exited with a status a parent observes as
`code`, having written exactly `stdout` and `stderr`. -/
def Exits (code : Nat) (stdout stderr : List UInt8) (u : State) : Prop :=
  ∃ c, u.status = .Exited c ∧ Syscall.exitStatus c.toNat = code ∧
    u.stdoutBytes = stdout.map (·.toBitVec) ∧ u.stderrBytes = stderr.map (·.toBitVec)

/-- `Exits`, decided. -/
def exits (code : Nat) (stdout stderr : List UInt8) (u : State) : Bool :=
  (match u.status with
   | .Exited c => Syscall.exitStatus c.toNat == code
   | _ => false) &&
    u.stdoutBytes == stdout.map (·.toBitVec) && u.stderrBytes == stderr.map (·.toBitVec)

theorem exits_sound {code : Nat} {stdout stderr : List UInt8} {u : State}
    (h : exits code stdout stderr u = true) : Exits code stdout stderr u := by
  unfold exits at h
  simp only [Bool.and_eq_true, beq_iff_eq] at h
  obtain ⟨⟨hs, hout⟩, herr⟩ := h
  split at hs
  · next c hc => exact ⟨c, hc, by simpa using hs, hout, herr⟩
  · cases hs

/-- `exits` reads only the status and the trace. -/
theorem exits_congr {code : Nat} {stdout stderr : List UInt8} {u v : State} (hs : u.status = v.status)
    (ht : u.trace = v.trace) : exits code stdout stderr u = exits code stdout stderr v := by
  unfold exits State.stdoutBytes State.stderrBytes; rw [hs, ht]

/-- A state with status `st`, having written exactly `stderr` to stderr (`st` may be `.Running`;
the controls apply it to stopped states). -/
def Ends (st : ExecStatus) (stderr : List UInt8) (u : State) : Prop :=
  u.status = st ∧ u.stderrBytes = stderr.map (·.toBitVec)

/-- `Ends`, decided. -/
def ends (st : ExecStatus) (stderr : List UInt8) (u : State) : Bool :=
  decide (u.status = st) && u.stderrBytes == stderr.map (·.toBitVec)

theorem ends_congr {st : ExecStatus} {stderr : List UInt8} {u v : State} (hs : u.status = v.status)
    (ht : u.trace = v.trace) : ends st stderr u = ends st stderr v := by
  unfold ends State.stderrBytes; rw [hs, ht]

theorem ends_sound {st : ExecStatus} {stderr : List UInt8} {u : State} (h : ends st stderr u = true) :
    Ends st stderr u := by
  simpa [ends, Ends] using h

/-- **Every execution under the launch premise**, from the vendored state `s₀` at the entry state:
each takes at most `bound` steps, a running state it reaches always has a step satisfying the
premise, every state it stops in satisfies `P`, and one execution stops. -/
def EveryReadyRun (P : State → Prop) (s₀ : State) : Prop :=
  AllReady page bound P s₀ ∧ ∃ n u, ReadyRun page n s₀ u ∧ u.status ≠ .Running

theorem everyReadyRun_of {P : State → Prop} {s₀ : State} (h : AllReady page bound P s₀) :
    EveryReadyRun P s₀ :=
  ⟨h, h.stops⟩

/-- A stopped state an execution under the premise reaches satisfies the claim. -/
theorem EveryReadyRun.stopped {P : State → Prop} {s₀ u : State} {n : Nat} (h : EveryReadyRun P s₀)
    (hr : ReadyRun page n s₀ u) (hs : u.status ≠ .Running) : P u :=
  (h.1 n u hr).2.2 hs

/-- A running state an execution under the premise reaches has a step. -/
theorem EveryReadyRun.progress {P : State → Prop} {s₀ u : State} {n : Nat} (h : EveryReadyRun P s₀)
    (hr : ReadyRun page n s₀ u) (hs : u.status = .Running) : ∃ v, Step page u v :=
  let ⟨v, hv, _⟩ := (h.1 n u hr).2.1 hs; ⟨v, hv⟩

/-! ## The checks -/

/-- **A run without a `write`, checked**: `detRun` follows `next page .full` from `s₀` through
states where `detAt` holds to a stopped state within `fuel` steps, that state satisfies `goal`, and
the step count is at most `bound`; `stops_sound` turns this into `AllReady page bound P s₀`. -/
def stops (goal : State → Bool) (s₀ : State) : Bool :=
  match detRun page (fun s => decide (s.status ≠ .Running)) fuel s₀ with
  | some (m, t) => goal t && decide (m ≤ bound)
  | none => false

theorem stops_sound {goal : State → Bool} {P : State → Prop} (hg : ∀ u, goal u = true → P u)
    {s₀ : State} (h : stops goal s₀ = true) : AllReady page bound P s₀ := by
  unfold stops at h
  split at h
  · next m t hd =>
    rw [Bool.and_eq_true, decide_eq_true_eq] at h
    obtain ⟨hstop, hall⟩ := detRun_sound hd
    have hs : t.status ≠ .Running := by simpa using hstop
    exact (hall (b := 0) (AllReady.stop hs (hg t h.1))).mono (by omega) (fun _ h => h)
  · cases h

/-- **A run through `write_all`, checked**: `detRun` computes from `s₀`, under `next page .full`,
a sequence of steps through states where `detAt` holds, each the only `Step` successor of its state
when that step is taken (`det_step`); executions from `s₀` need not take all of them (a `ReadyRun`
of zero steps is one). The sequence reaches, within `fuel` steps, a caller's `bl` whose step lands
where `writeAllCall` holds
(`callsWriteAll`: the code of `be`'s `write_all` and its `write` stub at the `bl`'s decoded target,
the stack frame, and the buffer's separation from that frame and its `MAX_RW_COUNT` bound), and
`tailAt` holds at its return address; separately, the buffer's `x1` bytes at `x0` are readable in
the state the `bl` lands in (`readBytes`, the premise `hb` of `Arm64WriteAll.writeAllCall_sound`,
which `callsWriteAll` does not check); `goal` holds of a constructed state, not of a state the run
reaches: the state the `bl` lands in (the entry of `write_all`) with those bytes appended to its
trace as writes to fd 2 and its status set to the tail's status for `code`; and the steps fit in
`bound`. `returns_sound` carries `goal` to the run's stopped states only through status and trace:
its premise `hg` asks that `P` hold of every state with the same status and trace as a state
satisfying `goal`, so a `goal` that reads registers, memory or the program counter checks the
constructed state, not the stopped one. The entry of `write_all` is the target of the `bl` the run
decodes, not an input. Uniqueness covers the steps of that sequence through the `bl` only: past it,
executions can differ (at a `write` to fd 2, `StderrReady` can admit more than one delivery count). -/
def returns (be : Backend) (tail : Tail) (code : Nat) (goal : State → Bool) (s₀ : State) : Bool :=
  match detRun page (callsWriteAll be page) fuel s₀ with
  | some (m, c) =>
    match next page .full c with
    | some s₁ =>
      tailAt tail (BitVec.ofNat 16 code) s₁.mem (s₁.readReg64 (.gpr 0x1e#5)) &&
      match readBytes s₁.mem (s₁.readReg64 (.gpr 0#5)).toNat (s₁.readReg64 (.gpr 1#5)).toNat with
      | some bytes =>
        goal ((s₁.appendTrace (writeEvents 2 bytes)).setStatus (tail.status (BitVec.ofNat 16 code))) &&
          decide (tail.cost + be.cost (s₁.readReg64 (.gpr 1#5)).toNat + (m + 1) ≤ bound)
      | none => false
    | none => false
  | none => false

theorem returns_sound {be : Backend} {tail : Tail} {code : Nat} {goal : State → Bool}
    {P : State → Prop} (hg : ∀ u v, u.status = v.status → u.trace = v.trace → goal v = true → P u)
    {s₀ : State} (h : returns be tail code goal s₀ = true) : AllReady page bound P s₀ := by
  unfold returns at h
  split at h
  · next m c hd =>
    split at h
    · next s₁ hn =>
      rw [Bool.and_eq_true] at h
      obtain ⟨ht, hr⟩ := h
      obtain ⟨hdet, t, hn', hw, -⟩ := callsWriteAll_step (detRun_sound hd).1
      rw [hn] at hn'; cases hn'
      split at hr
      · next bytes hb =>
        rw [Bool.and_eq_true, decide_eq_true_eq] at hr
        have h₁ := writeAllCall_sound (P := P) (bk := tail.cost) hw hb fun t hret =>
          (tailAt_sound ht hret).mono (Nat.le_refl _) fun u ⟨hs, htr⟩ => hg u _ hs htr hr.1
        obtain ⟨hstep, hready, huniq⟩ := det_step hdet hn
        have run : c.status = .Running := by
          unfold detAt at hdet; rw [Bool.and_eq_true, decide_eq_true_eq] at hdet; exact hdet.1
        have hc : AllReady page (tail.cost + be.cost (s₁.readReg64 (.gpr 1#5)).toNat + 1) P c :=
          AllReady.step run ⟨_, hstep, hready⟩ fun v hv _ => by rw [huniq v hv]; exact h₁
        exact ((detRun_sound hd).2 hc).mono (by omega) (fun _ h => h)
      · cases hr
    · cases h
  · cases h

/-- **What a run of `image` under launch `l` establishes**: `Launched` with `EveryReadyRun` at the
vendored entry state: executions under the premise take at most `bound` steps, a running state they
reach has a step under the premise, every stopped state they reach exited as `code` with exactly
`stdout` and `stderr` written, and one execution stops. -/
def Runs (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Prop :=
  Launched image l (EveryReadyRun (Exits code stdout stderr))

/-- The check behind `Runs` by `stops`: it holds only when `detRun` follows the run to a stopped
state without meeting a `write` (`detAt` is false there), so it is used for images whose fixture run
makes none. -/
def runsQuiet (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Bool :=
  launched image l (stops (exits code stdout stderr))

theorem runsQuiet_sound {image : LEBytes} {l : Launch} {code : Nat} {stdout stderr : List UInt8}
    (decided : runsQuiet image l code stdout stderr = true) : Runs image l code stdout stderr :=
  launched_sound (fun _ h => everyReadyRun_of (stops_sound (fun _ => exits_sound) h)) decided

/-- The check behind `Runs` for an image that writes its buffer through `be`'s `write_all` and then
exits. -/
def runsThrough (be : Backend) (image : LEBytes) (l : Launch) (code : Nat)
    (stdout stderr : List UInt8) : Bool :=
  launched image l (returns be .exit code (exits code stdout stderr))

theorem runsThrough_sound {be : Backend} {image : LEBytes} {l : Launch} {code : Nat}
    {stdout stderr : List UInt8} (decided : runsThrough be image l code stdout stderr = true) :
    Runs image l code stdout stderr :=
  launched_sound (fun _ h => everyReadyRun_of (returns_sound
    (fun _ _ hs ht hv => exits_sound ((exits_congr hs ht).trans hv)) h)) decided

/-- The trap fixture's diagnostic line, newline included. -/
def trapLine : List UInt8 :=
  "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n".toUTF8.toList

/-! ## The four images -/

theorem aarch64Linux_answer_lcb_runs : Runs aarch64Linux_answer_lcb (armLaunch answerName) 42 [] [] :=
  runsQuiet_sound (by decide +kernel)

theorem aarch64Linux_answer_llvm_runs :
    Runs aarch64Linux_answer_llvm (armLaunch answerName) 42 [] [] :=
  runsQuiet_sound (by decide +kernel)

theorem aarch64Linux_trap_lcb_runs : Runs aarch64Linux_trap_lcb (armLaunch trapName) 134 [] trapLine :=
  runsThrough_sound (be := .lcb) (by decide +kernel)

theorem aarch64Linux_trap_llvm_runs : Runs aarch64Linux_trap_llvm (armLaunch trapName) 134 [] trapLine :=
  runsThrough_sound (be := .llvm) (by decide +kernel)

/-- The exit codes are the statuses a parent observes (`Syscall.exitStatus`, code mod 256). -/
theorem exit_statuses : Syscall.exitStatus 42 = 42 ∧ Syscall.exitStatus 134 = 134 := ⟨rfl, rfl⟩

/-! ## One policy's run -/

/-- **Some execution stops in a state satisfying `P`**: from the entry state, a run of `Steps` (no
premise, no policy) to a stopped state satisfying `P`. -/
def Possible (image : LEBytes) (l : Launch) (P : State → Prop) : Prop :=
  Launched image l fun s₀ => ∃ u, Steps page s₀ u ∧ u.status ≠ .Running ∧ P u

/-- The check behind `Possible`, `ReadyPossible` and `ReadyStuck`: the first state within `bound`
steps of `pol` from the entry state that satisfies `stop` satisfies `goal`. -/
def possible (image : LEBytes) (l : Launch) (pol : WritePolicy) (stop goal : State → Bool) : Bool :=
  launched image l fun s₀ => (runTo page pol stop bound s₀).any goal

theorem possible_sound {image : LEBytes} {l : Launch} {pol : WritePolicy} {goal : State → Bool}
    {P : State → Prop} (hg : ∀ u, goal u = true → P u)
    (decided : possible image l pol stopped goal = true) : Possible image l P := by
  refine launched_sound (fun s₀ h => ?_) decided
  obtain ⟨u, hu, hgu⟩ := (Option.any_eq_true _ _).mp h
  obtain ⟨hs, hstop⟩ := runTo_steps hu
  exact ⟨u, hs, stopped_iff.mp hstop, hg u hgu⟩

/-- **An execution under the premise stops in a state satisfying `P`.** -/
def ReadyPossible (image : LEBytes) (l : Launch) (P : State → Prop) : Prop :=
  Launched image l fun s₀ => ∃ n u, ReadyRun page n s₀ u ∧ u.status ≠ .Running ∧ P u

theorem readyPossible_sound {image : LEBytes} {l : Launch} {goal : State → Bool} {P : State → Prop}
    (hg : ∀ u, goal u = true → P u) (decided : possible image l .full stopped goal = true) :
    ReadyPossible image l P := by
  refine launched_sound (fun s₀ h => ?_) decided
  obtain ⟨u, hu, hgu⟩ := (Option.any_eq_true _ _).mp h
  obtain ⟨n, hr, hstop⟩ := runTo_ready rfl hu
  exact ⟨n, u, hr, stopped_iff.mp hstop, hg u hgu⟩

/-- **An execution under the premise reaches a running state with no step.** -/
def ReadyStuck (image : LEBytes) (l : Launch) : Prop :=
  Launched image l fun s₀ => ∃ n u, ReadyRun page n s₀ u ∧ u.status = .Running ∧ ∀ v, ¬ Step page u v

theorem readyStuck_sound {image : LEBytes} {l : Launch}
    (decided : possible image l .full noStep (fun _ => true) = true) : ReadyStuck image l := by
  refine launched_sound (fun s₀ h => ?_) decided
  obtain ⟨u, hu, -⟩ := (Option.any_eq_true _ _).mp h
  obtain ⟨n, hr, hno⟩ := runTo_ready rfl hu
  have hrun := hno
  unfold noStep at hrun; rw [Bool.and_eq_true, decide_eq_true_eq] at hrun
  exact ⟨n, u, hr, hrun.1, noStep_sound hno⟩

/-- **An execution under the premise takes a step `E` and then stops in a state satisfying `P`**:
from the entry state, an execution under the premise to `s`, a step from `s` to `t` satisfying the
premise and `E`, and an execution under the premise from `t` to a stopped state satisfying `P`. -/
def ReadyVia (image : LEBytes) (l : Launch) (E : State → State → Prop) (P : State → Prop) : Prop :=
  Launched image l fun s₀ => ∃ n s t m u, ReadyRun page n s₀ s ∧ Step page s t ∧
    StderrReady page s t ∧ E s t ∧ ReadyRun page m t u ∧ u.status ≠ .Running ∧ P u

/-- The run behind `via` and `possibleVia`: under `pol`, the run from `s₀` reaches a state
satisfying `here` within `bound` steps, `next` steps from it, and the run from there stops in a state
satisfying `goal`. -/
def viaRun (pol : WritePolicy) (here goal : State → Bool) (s₀ : State) : Bool :=
  match runTo page pol here bound s₀ with
  | some s => match next page pol s with
    | some t => (runTo page pol stopped bound t).any goal
    | none => false
  | none => false

theorem viaRun_some {pol : WritePolicy} {here goal : State → Bool} {s₀ : State}
    (h : viaRun pol here goal s₀ = true) : ∃ s t u, runTo page pol here bound s₀ = some s ∧
      next page pol s = some t ∧ runTo page pol stopped bound t = some u ∧ goal u = true := by
  unfold viaRun at h
  split at h
  · next s hs =>
    split at h
    · next t ht =>
      obtain ⟨u, hu, hgu⟩ := (Option.any_eq_true _ _).mp h
      exact ⟨s, t, u, hs, ht, hu, hgu⟩
    · cases h
  · cases h

/-- The check behind `ReadyVia`: `pol.progress = true` (by `Arm64Run.next_ready`, every successor
`next` computes under such a policy satisfies the premise), and `viaRun` holds from the entry
state. -/
def via (image : LEBytes) (l : Launch) (pol : WritePolicy) (here goal : State → Bool) : Bool :=
  pol.progress && launched image l (viaRun pol here goal)

theorem via_sound {image : LEBytes} {l : Launch} {pol : WritePolicy} {here goal : State → Bool}
    {E : State → State → Prop} {P : State → Prop}
    (hE : ∀ s t, here s = true → next page pol s = some t → E s t) (hg : ∀ u, goal u = true → P u)
    (decided : via image l pol here goal = true) : ReadyVia image l E P := by
  unfold via at decided
  rw [Bool.and_eq_true] at decided
  obtain ⟨hp, decided⟩ := decided
  refine launched_sound (fun s₀ h => ?_) decided
  obtain ⟨s, t, u, hs, ht, hu, hgu⟩ := viaRun_some h
  obtain ⟨n, hr, hhere⟩ := runTo_ready hp hs
  obtain ⟨m, hr', hstop⟩ := runTo_ready hp hu
  exact ⟨n, s, t, m, u, hr, next_step ht, next_ready hp ht, hE s t hhere ht, hr',
    stopped_iff.mp hstop, hg u hgu⟩

/-- **A run takes a step `E` and then stops in a state satisfying `P`**, the premise not assumed:
from the entry state, a run to `s`, a step from `s` to `t` satisfying `E`, and a run from `t` to a
stopped state satisfying `P`. -/
def PossibleVia (image : LEBytes) (l : Launch) (E : State → State → Prop) (P : State → Prop) : Prop :=
  Launched image l fun s₀ => ∃ s t u, Steps page s₀ s ∧ Step page s t ∧ E s t ∧ Steps page t u ∧
    u.status ≠ .Running ∧ P u

/-- The check behind `PossibleVia`: `viaRun` from the entry state, under any policy. -/
def possibleVia (image : LEBytes) (l : Launch) (pol : WritePolicy) (here goal : State → Bool) : Bool :=
  launched image l (viaRun pol here goal)

theorem possibleVia_sound {image : LEBytes} {l : Launch} {pol : WritePolicy}
    {here goal : State → Bool} {E : State → State → Prop} {P : State → Prop}
    (hE : ∀ s t, here s = true → next page pol s = some t → E s t) (hg : ∀ u, goal u = true → P u)
    (decided : possibleVia image l pol here goal = true) : PossibleVia image l E P := by
  refine launched_sound (fun s₀ h => ?_) decided
  obtain ⟨s, t, u, hs, ht, hu, hgu⟩ := viaRun_some h
  obtain ⟨hss, hhere⟩ := runTo_steps hs
  obtain ⟨htu, hstop⟩ := runTo_steps hu
  exact ⟨s, t, u, hss, next_step ht, hE s t hhere ht, htu, stopped_iff.mp hstop, hg u hgu⟩

/-! ## Without the premise: the trap's other outcomes -/

/-- **Without the premise, `SIGPIPE` can kill the trap before its line reaches stderr.** -/
theorem trap_sigpipe_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Ends sigpipeStatus []) :=
  possible_sound (pol := .sigpipeAfter 0) (fun _ => ends_sound) (by decide +kernel)

/-- **Without the premise, `SIGPIPE` can kill the trap after part of its line.** -/
theorem trap_sigpipe_prefix_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Ends sigpipeStatus (trapLine.take 10)) :=
  possible_sound (pol := .sigpipeAfter 10) (fun _ => ends_sound) (by decide +kernel)

/-- A running state at `svc #0` making a `write` to fd 2. -/
def atWrite2 (s : State) : Bool := (write2At s).isSome

/-- **Without the premise, the trap's `write` can return `-EPIPE`** (`FailedWrite`: its return word
is `2^64 - 32`, `FailedWrite.ret`): in this execution the first write fails, after which the
runtime stops writing and exits 134 with stderr empty. -/
theorem trap_epipe_possible :
    PossibleVia aarch64Linux_trap_llvm (armLaunch trapName) (FailedWrite Syscall.epipe)
      (Exits 134 [] []) :=
  possibleVia_sound (pol := .failed Syscall.epipe) (here := atWrite2)
    (fun _ _ hs hn => next_failed hs hn) (fun _ => exits_sound) (by decide +kernel)

/-- **Without the premise, the trap's `write` can return `-EAGAIN`** (return word `2^64 - 11`), as
on a full pipe with `O_NONBLOCK` set or a socket whose `SO_SNDTIMEO` expires: in this execution the
first write fails, and the runtime then exits 134 with stderr empty. -/
theorem trap_eagain_possible :
    PossibleVia aarch64Linux_trap_llvm (armLaunch trapName) (FailedWrite Syscall.eagain)
      (Exits 134 [] []) :=
  possibleVia_sound (pol := .failed Syscall.eagain) (here := atWrite2)
    (fun _ _ hs hn => next_failed hs hn) (fun _ => exits_sound) (by decide +kernel)

/-- The two failed writes are distinct steps: no step returns both `-EPIPE` and `-EAGAIN`. -/
theorem epipe_ne_eagain {s t : State} (h₁ : FailedWrite Syscall.epipe s t)
    (h₂ : FailedWrite Syscall.eagain s t) : False := by
  exact absurd (h₁.ret.symm.trans h₂.ret) (by decide)

/-- **`via` refuses a policy outside `WritePolicy.progress`**: the run `trap_eagain_possible`
evaluates, checked by `via`, is refused, because `.failed` is not in `WritePolicy.progress`; removing
the `pol.progress` test from `via` makes this `true`. -/
theorem via_refuses_failed :
    via aarch64Linux_trap_llvm (armLaunch trapName) (.failed Syscall.eagain) atWrite2
      (exits 134 [] []) = false := by
  decide +kernel

/-! ## Under the premise: a short write, then the rest -/

/-- **A write returns 7 of the bytes it asked for, under the premise, and the loop delivers the
rest**: from the parsed `trap` LLVM image, an execution under the premise to a state at `svc #0`
making a `write` to fd 2 of more than 7 readable bytes, the step from it returning 7
(`ShortWrite 7`, a step satisfying `StderrReady`), and an execution under the premise from there to
exit 134 with the whole line on stderr. `fullReady_no_short` shows that no step satisfies both
`ShortWrite 7` and the premise restricted to full writes. -/
theorem trap_llvm_short_write_ready :
    ReadyVia aarch64Linux_trap_llvm (armLaunch trapName) (ShortWrite 7) (Exits 134 [] trapLine) :=
  via_sound (pol := .upTo 7) (here := shortAt 7) (fun _ _ hs hn => next_upTo_short hs hn)
    (fun _ => exits_sound) (by decide +kernel)

/-- The same for the `trap` LCB image. -/
theorem trap_lcb_short_write_ready :
    ReadyVia aarch64Linux_trap_lcb (armLaunch trapName) (ShortWrite 7) (Exits 134 [] trapLine) :=
  via_sound (pol := .upTo 7) (here := shortAt 7) (fun _ _ hs hn => next_upTo_short hs hn)
    (fun _ => exits_sound) (by decide +kernel)

/-- **The premise restricted to full writes** (a control, assumed by nothing): `StderrReady` with
the returned count fixed at `count`. -/
def FullReady (page : Nat) (s s' : State) : Prop :=
  ∀ w buf count, fetch s = some w → udfWord w = false → Arm64.decode w = some svc0 →
    call s = some (.write 2 buf count) → 0 < count → (readBytes s.mem buf count).isSome = true →
    ∃ bytes, count ≤ Syscall.maxRwCount page ∧ readBytes s.mem buf count = some bytes ∧
      s' = afterWrite s 2 bytes (.delivered count)

/-- `FullReady` restricts `StderrReady`. -/
theorem fullReady_ready {page : Nat} {s s' : State} (h : FullReady page s s') : StderrReady page s s' :=
  fun w buf count hf hu hd hc hpos hr =>
    let ⟨bytes, hmax, hb, he⟩ := h w buf count hf hu hd hc hpos hr
    ⟨count, bytes, hpos, Nat.le_refl _, hmax, hb, he⟩

/-- **Restricting the premise to full writes excludes every short write**: no step satisfies both
`FullReady` and `ShortWrite k`, for every page size, `k` and states, so with `FullReady` in place
of `StderrReady` at their step no execution meets the step clause of the short-write controls
above. -/
theorem fullReady_no_short {page k : Nat} {s t : State} (hf : FullReady page s t)
    (hs : ShortWrite k s t) : False := by
  have hret := hs.ret
  obtain ⟨w, buf, count, _, -, hw, hu, hd, hc, hr, _, hk, _, -⟩ := hs
  obtain ⟨_, hmax, _, rfl⟩ := hf w buf count hw hu hd hc (by omega) hr
  rw [(write_frame s 2 _ _).2.2.2.2.1] at hret
  have hlt : count < 2 ^ 64 :=
    Nat.lt_of_le_of_lt (Nat.le_trans hmax (Nat.div_mul_le_self _ _)) (by decide)
  have := congrArg BitVec.toNat hret
  simp only [BitVec.toNat_ofNat, Syscall.WriteOutcome.ret] at this
  rw [Nat.mod_eq_of_lt hlt, Nat.mod_eq_of_lt (by omega)] at this
  omega

/-! ## Negative controls -/

theorem wrong_code_refused :
    runsQuiet aarch64Linux_answer_lcb (armLaunch answerName) 43 [] [] = false := by
  decide +kernel

theorem stderr_byte_refused :
    runsThrough .lcb aarch64Linux_trap_lcb (armLaunch trapName) 134 []
      (trapLine.dropLast ++ [0x20]) = false := by
  decide +kernel

/-- File offset of the `_exit` stub's `movz x8, #94` in the `trap` LLVM image: the text is mapped
at `0x2102a8` from file offset `0x2a8`, and the census places `_exit`'s `svc #0` at `0x210518`
(`tests/golden/native_image/census-aarch64-linux.txt`). -/
def exitMovzOffset : Nat := 0x514

/-- File offset of the `_exit` stub's `svc #0`. -/
def exitSvcOffset : Nat := exitMovzOffset + 4

/-- The `trap` LLVM image with the word at `off` replaced by `w`. -/
def trapPatched (off w : Nat) : LEBytes := ElfControls.patch aarch64Linux_trap_llvm off 4 w

theorem exit_stub_words :
    readLEFrom aarch64Linux_trap_llvm.get exitMovzOffset 4 =
      Concrete.NativeEntry.movzX8 Concrete.NativeEntry.nrExitGroup ∧
    readLEFrom aarch64Linux_trap_llvm.get exitSvcOffset 4 = Concrete.NativeEntry.svc0 := by
  decide +kernel

/-- `brk #1`. -/
def brk1 : Nat := 0xd4200020

theorem patched_admitted :
    admits aarch64Linux .aarch64 (trapPatched exitMovzOffset (Concrete.NativeEntry.movzX8 93))
      (armLaunch trapName) = true ∧
    admits aarch64Linux .aarch64 (trapPatched exitSvcOffset brk1) (armLaunch trapName) = true ∧
    admits aarch64Linux .aarch64 (trapPatched exitMovzOffset Concrete.NativeEntry.udf0)
      (armLaunch trapName) = true := by
  decide +kernel

/-- The status the vendored `noSyscalls` sets at a refused system call (`Arm64Svc.SvcStep.refuse`). -/
def refusedStatus : ExecStatus := .Exception "unmodeled syscall (svc)"

theorem refusedStatus_eq (s : State) : (noSyscalls s).status = refusedStatus := rfl

/-- **The `exit` patch is refused**: an execution under the premise writes the trap line and stops
in the exception of the refused system call (`SvcStep.refuse`), which `Runs … 134 [] trapLine`
excludes (`EveryReadyRun.stopped`). -/
theorem exit_stub_patched_refused :
    ReadyPossible (trapPatched exitMovzOffset (Concrete.NativeEntry.movzX8 93)) (armLaunch trapName)
      (Ends refusedStatus trapLine) :=
  readyPossible_sound (fun _ => ends_sound) (by decide +kernel)

/-- **The `brk` patch is refused**: an execution under the premise reaches `brk #1` running with no
step, which `Runs` excludes (`EveryReadyRun.progress`). -/
theorem brk_patched_refused : ReadyStuck (trapPatched exitSvcOffset brk1) (armLaunch trapName) :=
  readyStuck_sound (by decide +kernel)

/-- A running state whose fetched word is a UDF word. -/
def atUdf (s : State) : Bool :=
  decide (s.status = .Running) && match fetch s with
    | some w => udfWord w
    | none => false

/-- **The `udf` patch, executed**: the executor `next` runs the patched image from its parsed entry
state under the premise, writes the trap line, and at the UDF word takes the step to `SIGILL`. So an
execution whose every step satisfies `StderrReady` can end in a signal: the premise excludes
`SIGPIPE` at a qualifying `write`, not a synchronous fault the image raises itself. -/
theorem udf_patched_executes :
    ReadyVia (trapPatched exitMovzOffset Concrete.NativeEntry.udf0) (armLaunch trapName)
      (fun s _ => ∃ w, fetch s = some w ∧ udfWord w = true) (Ends sigillStatus trapLine) :=
  via_sound (pol := .full) (here := atUdf)
    (fun s _ h _ => by
      unfold atUdf at h
      rw [Bool.and_eq_true] at h
      split at h
      · next w hf => exact ⟨w, hf, h.2⟩
      · simp at h)
    (fun _ => ends_sound) (by decide +kernel)

/-- **The `udf` patch**: from the fixture launch's entry state, executions under the premise take
at most `bound` steps, a running state they reach has a step under the premise, every stopped state
they reach has status `SIGILL` and the trap line on stderr, and one execution stops
(`EveryReadyRun`). -/
theorem udf_patched_sigill :
    Launched (trapPatched exitMovzOffset Concrete.NativeEntry.udf0) (armLaunch trapName)
      (EveryReadyRun (Ends sigillStatus trapLine)) :=
  launched_sound (k := returns .llvm .udf 134 (ends sigillStatus trapLine))
    (fun _ h => everyReadyRun_of (returns_sound
      (fun _ _ hs ht hv => ends_sound ((ends_congr hs ht).trans hv)) h)) (by decide +kernel)

/-! ## A `write` of no bytes, through the parsed image -/

/-- File offset of `write_all`'s `ldr x2, [sp, #0x10]` (the count it passes to `write`, offset
`0x2c` of `llvmBody`) in the `trap` LLVM image: `write_all` runs at `0x210388`, file offset
`0x388`. -/
def countLdrOffset : Nat := 0x3b4

/-- `movz x2, #0`. -/
def movzX2Zero : Nat := 0xd2800002

theorem count_ldr_word :
    readLEFrom aarch64Linux_trap_llvm.get countLdrOffset 4 = 0xf9400be2 ∧
    Arm64.decode (BitVec.ofNat 32 movzX2Zero) = some (.moveWide .W64 .MOVZ (.gpr 2#5) 0#16 0) := by
  decide +kernel

/-- A running state at `svc #0` making a `write` to fd 2 of no bytes. -/
def atZeroWrite2 (s : State) : Bool :=
  match write2At s with
  | some (_, count) => count == 0
  | none => false

/-- **Where `atZeroWrite2` holds, `s` is at a `write(2, buf, 0)`, and the step `next` takes under
`.full` delivers no bytes, returns `0`, and is not a failed write.** -/
theorem next_full_zero {s t : State} (hs : atZeroWrite2 s = true) (hn : next page .full s = some t) :
    (∃ buf, write2At s = some (buf, 0)) ∧ t = afterWrite s 2 [] (.delivered 0) ∧
      ∀ errno, ¬ FailedWrite errno s t := by
  unfold atZeroWrite2 at hs
  split at hs
  · next buf count hw =>
    obtain ⟨w, run, hf, hu, hd, hc⟩ := write2At_some hw
    have h0 : count = 0 := by simpa using hs
    subst h0
    rw [next_svc run hf hu hd] at hn
    unfold svcNext at hn
    rw [hc] at hn
    simp only [Nat.zero_le, ↓reduceIte, readBytes, Option.map_some, Option.some.injEq] at hn
    subst hn
    exact ⟨⟨buf, hw⟩, rfl, fun _ h => FailedWrite.not_delivered h⟩
  · cases hs

/-- **A successful write of no bytes, executed, is not a failed write**: the `trap` LLVM image with
`write_all`'s count load replaced by `movz x2, #0` (the only word changed) has an execution under
the premise from its parsed entry state to a state `s` at `write(2, buf, 0)` (`write2At`, the
step's first conjunct), whose step to `t` delivers nothing and returns `0` (`.delivered 0`), is
`FailedWrite errno` for no `errno` (`FailedWrite.not_delivered`), and is followed by an execution
under the premise exiting 134 with stderr empty. `via` evaluates it under the executor's `.full`
policy. Dropping `FailedWrite`'s bound (`Syscall.ErrnoValid`) makes the last conjunct false at
`errno = 0`, whose return word `2^64 - 0` is the word `0`. -/
theorem delivered_zero_not_failed :
    ReadyVia (trapPatched countLdrOffset movzX2Zero) (armLaunch trapName)
      (fun s t => (∃ buf, write2At s = some (buf, 0)) ∧ t = afterWrite s 2 [] (.delivered 0) ∧
        ∀ errno, ¬ FailedWrite errno s t)
      (Exits 134 [] []) :=
  via_sound (pol := .full) (here := atZeroWrite2) (fun _ _ hs hn => next_full_zero hs hn)
    (fun _ => exits_sound) (by decide +kernel)

/-! ## `NOP`, the allow-list's one entry, through the parsed image -/

/-- `NOP` (`HINT #0`). -/
def nopWord : BitVec 32 := 0xd503201f#32

/-- A running state whose fetched word is `NOP`. -/
def atNop (s : State) : Bool := decide (s.status = .Running) && fetch s == some nopWord

/-- File offset of a `b #4` (a branch to the next instruction) on the executed path of the `answer`
LCB image: the text is mapped at `0x210158` from file offset `0x158`, so it runs at `0x21015c`, in
the function `main` calls. The control patches this word, whose effect `NOP` has too, so that the
`NOP` lies on the path the run follows. -/
def answerB4Offset : Nat := 0x15c

theorem answer_b4_word : readLEFrom aarch64Linux_answer_lcb.get answerB4Offset 4 = 0x14000001 := by
  decide +kernel

/-- The `answer` LCB image with that `b #4` replaced by `NOP`, the only word changed. -/
def answerNopPatched : LEBytes :=
  ElfControls.patch aarch64Linux_answer_lcb answerB4Offset 4 nopWord.toNat

/-- **`NOP` steps**: an execution under the premise from the parsed patched `answer` LCB image
reaches the `NOP`, the machine steps from it (`Step.inst`, by the vendored evaluator), and the run
exits 42. Removing `NOP` from `Arm64Svc.systemAllowed` leaves that state with no step. -/
theorem answer_nop_steps :
    ReadyVia answerNopPatched (armLaunch answerName) (fun s _ => fetch s = some nopWord)
      (Exits 42 [] []) :=
  via_sound (pol := .full) (here := atNop)
    (fun _ _ h _ => by simp [atNop] at h; exact h.2) (fun _ => exits_sound) (by decide +kernel)

end ConcreteChecks.NativeImage.RunControls
