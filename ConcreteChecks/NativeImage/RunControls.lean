import Concrete.NativeImage.Arm64WriteAll
import Concrete.NativeImage.EntryWords
import ConcreteChecks.NativeImage.EntryControls
import ConcreteChecks.NativeImage.ElfControls

/-!
# Whole-image runs of the freestanding aarch64-linux images (R-0754)

For each committed freestanding image (`tests/golden/native_image/aarch64-linux/`, whole, as
`LEBytes`: the compiler's real output, checked against the files and a fresh build by
`scripts/checks/compiler/native_image_census.lean`), the kernel evaluates, from launch:

1. the ELF reader parses the image (`Elf64.parseWith`, carried to the file by
   `Elf64.parse_ok_of_get`), and the launch is admissible for the headers it returns;
2. `LinuxEntry.entryState` gives the address space and registers at entry, and `Arm64Svc.ofEntry`
   the vendored machine state there (`Agrees` with it, `Arm64Svc.ofEntry_agrees`);
3. `Arm64Run.detRun` follows the machine (`Arm64Svc.Step`: the vendored DeepMind step, `SvcStep`
   at `svc #0`, `SIGILL` at a UDF word, nothing outside the domain) from there while its step is
   determined, which it is everywhere but at a `write`: to the stopped state for `answer`, and to
   the entry of the runtime's `concrete_rt_write_all` for `trap`.

For `trap`, the rest is proved once for every schedule of short writes, not evaluated: at the state
`detRun` reaches, the kernel checks the conditions of `Arm64WriteAll.writeAllCall` (the code of
`write_all` and of the `write` stub, the stack frame, the buffer) and of `Arm64WriteAll.tailAt` (the
`_exit` call at the return address), and `writeAllCall_sound` and `tailAt_sound` give every
execution from there. The image is the only input: `detRun` stops at the first state where
`writeAllCall` holds, which is where the run's `bl` to `write_all` lands, so `write_all`'s address is
an output of the run, not a supplied constant.

`runsQuiet_sound` and `runsThrough_sound` turn that evaluation into the statement `Runs`, for every file whose bytes are the
image's: **every** execution from the entry state whose steps satisfy the launch premise
`Arm64Run.StderrReady` (`Arm64Run.ReadyRun`: every `write` of `n > 0` bytes to fd 2 returns some
`k`, `0 < k ≤ n`, delivering the first `k`) takes at most `bound` steps, is never stuck at a running
state, and stops only in the expected state; and one such execution stops (`AllReady.stops`).
Nothing in the trace is written by hand: the states are what the vendored evaluator computes from
the parsed image, and the loop's are what it computes on every state the loop can reach.

Expected observations: `answer` (`tests/slice0/answer.con`) exits 42 with empty streams; `trap`
(`tests/slice0/trap.con`) writes `trapLine` to stderr, then exits 134. They are the observations
the Nix package check requires of the same images on hardware (`nix/QualifyPolicy.lean`, `smoke`).
The `answer` images make no `write`, so for them the premise constrains nothing.

**The premise is all that excludes the other outcomes of the trap's write.** Without it, the
relation admits, and these controls run, a `trap` execution killed by `SIGPIPE` before any byte
reaches stderr (`trap_sigpipe_possible`) or after the first ten (`trap_sigpipe_prefix_possible`),
and ones whose write fails with `EPIPE` (`trap_epipe_possible`) or, as on a full pipe with
`O_NONBLOCK` set, `EAGAIN` (`trap_eagain_possible`), after which the runtime stops writing and exits
134 with stderr empty.

**Short writes are admitted by the premise, and the loop finishes the line.** For each `trap` image,
an execution under the premise from the parsed entry state in which the first `write` returns 7 of
its bytes (`Arm64Run.ShortWrite`, a step satisfying `StderrReady`), continued under the premise to
exit 134 with the whole line on stderr (`trap_llvm_short_write_ready`, `trap_lcb_short_write_ready`:
`ReadyVia`, evaluated by `via` under the policy `.upTo 7`). A premise that excluded short writes
would make both false.

Scope (the general theorem is the plan's, `docs/proposals/final-image-decoder-plan.md`): one
launch, the `setarch -R` launch of `EntryControls.armLaunch`; one choice of the vDSO's bytes
(`vdso0`, all zero; the run never reads them).

Negative controls, each isolating one comparison, one input or one rule of the relation:
- `wrong_code_refused`: the `answer` LCB check with 43 expected instead of 42;
- `stderr_byte_refused`: the `trap` LCB check with the line's final newline replaced by a space;
- `exit_stub_patched_refused`: the `trap` LLVM image with the `_exit` stub's `movz x8, #94`
  replaced by `movz x8, #93` (`exit`, which `SvcStep` refuses), the only word changed; the patched
  image still parses with an admissible launch (`patched_admitted`), and an execution under the
  premise writes the trap line and stops in the refused call's exception (`refusedStatus`, the
  status `noSyscalls` sets), which `Runs` excludes (`EveryReadyRun.stopped`);
- `brk_patched_refused`: the same image with `_exit`'s `svc #0` replaced by `brk #1`, which the
  vendored evaluator alone would turn into `.Exited 101` after the trap line; an execution under
  the premise reaches it running with no step (`Arm64Svc.inDomain`), which `Runs` excludes
  (`EveryReadyRun.progress`);
- `udf_patched_executes`, `udf_patched_sigill`: the same image with `_exit`'s `movz x8, #94`
  replaced by `udf #0`: the executor runs it from the parsed entry state under the premise, writes
  the trap line and steps at the UDF word to `SIGILL` (`Arm64Svc.Step.undefined`); and every
  execution does that.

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

/-- The vDSO's bytes in the run's start state (the machine never reads them here). -/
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

/-- A stopped state with status `st`, having written exactly `stderr` to stderr. -/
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

/-- **A run without a `write`, checked**: the only execution from `s₀` stops within `fuel` steps
in a state satisfying `goal`. -/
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

/-- **A run through `write_all`, checked**: the only execution from `s₀` reaches, within `fuel`
steps, a state where `writeAllCall` holds (the code of `be`'s `write_all` and its `write` stub at the
program counter, the stack frame and the buffer), and `tailAt` holds at its return address; the
state the tail stops in, with every byte of the buffer written, satisfies `goal`; and the steps fit
in `bound`. The entry of `write_all` is where the run's call to it lands, not an input. -/
def returns (be : Backend) (tail : Tail) (code : Nat) (goal : State → Bool) (s₀ : State) : Bool :=
  match detRun page (writeAllCall be page) fuel s₀ with
  | some (m, s₁) =>
      tailAt tail (BitVec.ofNat 16 code) s₁.mem (s₁.readReg64 (.gpr 0x1e#5)) &&
      match readBytes s₁.mem (s₁.readReg64 (.gpr 0#5)).toNat (s₁.readReg64 (.gpr 1#5)).toNat with
      | some bytes =>
        goal ((s₁.appendTrace (writeEvents 2 bytes)).setStatus (tail.status (BitVec.ofNat 16 code))) &&
          decide (tail.cost + be.cost (s₁.readReg64 (.gpr 1#5)).toNat + m ≤ bound)
      | none => false
  | none => false

theorem returns_sound {be : Backend} {tail : Tail} {code : Nat} {goal : State → Bool}
    {P : State → Prop} (hg : ∀ u v, u.status = v.status → u.trace = v.trace → goal v = true → P u)
    {s₀ : State} (h : returns be tail code goal s₀ = true) : AllReady page bound P s₀ := by
  unfold returns at h
  split at h
  · next m s₁ hd =>
    rw [Bool.and_eq_true] at h
    obtain ⟨ht, hr⟩ := h
    have hw := (detRun_sound hd).1
    split at hr
    · next bytes hb =>
      rw [Bool.and_eq_true, decide_eq_true_eq] at hr
      have := writeAllCall_sound (P := P) (bk := tail.cost) hw hb fun t hret =>
        (tailAt_sound ht hret).mono (Nat.le_refl _) fun u ⟨hs, htr⟩ => hg u _ hs htr hr.1
      exact ((detRun_sound hd).2 this).mono hr.2 (fun _ h => h)
    · cases hr
  · cases h

/-- **What a run of `image` under launch `l` establishes**: `Launched`, and every execution from the
entry state under the premise stops exited as `code` with exactly `stdout` and `stderr` written. -/
def Runs (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Prop :=
  Launched image l (EveryReadyRun (Exits code stdout stderr))

/-- The check behind `Runs` for an image that makes no `write`. -/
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

/-- **Some run stops in a state satisfying `P`**, under the policy's choice at every `write`. -/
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

/-- The check behind `ReadyVia`: under `pol`, the run from the entry state reaches a state
satisfying `here` within `bound` steps, `next` steps from it, and the run from there stops in a state
satisfying `goal`. -/
def via (image : LEBytes) (l : Launch) (pol : WritePolicy) (here : State → Bool) (goal : State → Bool) :
    Bool :=
  launched image l fun s₀ => match runTo page pol here bound s₀ with
    | some s => match next page pol s with
      | some t => (runTo page pol stopped bound t).any goal
      | none => false
    | none => false

theorem via_sound {image : LEBytes} {l : Launch} {pol : WritePolicy} {here goal : State → Bool}
    {E : State → State → Prop} {P : State → Prop} (hp : pol.progress = true)
    (hE : ∀ s t, here s = true → next page pol s = some t → E s t) (hg : ∀ u, goal u = true → P u)
    (decided : via image l pol here goal = true) : ReadyVia image l E P := by
  refine launched_sound (fun s₀ h => ?_) decided
  split at h
  · next s hs =>
    split at h
    · next t ht =>
      obtain ⟨u, hu, hgu⟩ := (Option.any_eq_true _ _).mp h
      obtain ⟨n, hr, hhere⟩ := runTo_ready hp hs
      obtain ⟨m, hr', hstop⟩ := runTo_ready hp hu
      exact ⟨n, s, t, m, u, hr, next_step ht, next_ready hp ht, hE s t hhere ht, hr',
        stopped_iff.mp hstop, hg u hgu⟩
    · cases h
  · cases h

/-! ## Without the premise: the trap's other outcomes -/

/-- **Without the premise, `SIGPIPE` can kill the trap before its line reaches stderr.** -/
theorem trap_sigpipe_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Ends sigpipeStatus []) :=
  possible_sound (pol := .sigpipeAfter 0) (fun _ => ends_sound) (by decide +kernel)

/-- **Without the premise, `SIGPIPE` can kill the trap after part of its line.** -/
theorem trap_sigpipe_prefix_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Ends sigpipeStatus (trapLine.take 10)) :=
  possible_sound (pol := .sigpipeAfter 10) (fun _ => ends_sound) (by decide +kernel)

/-- **Without the premise, a failed write (`EPIPE`) leaves stderr empty**, and the runtime still
exits 134. -/
theorem trap_epipe_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Exits 134 [] []) :=
  possible_sound (pol := .failed Syscall.epipe) (fun _ => exits_sound) (by decide +kernel)

/-- **Without the premise, a write to a full non-blocking pipe (`EAGAIN`) leaves stderr empty**, and
the runtime still exits 134. -/
theorem trap_eagain_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Exits 134 [] []) :=
  possible_sound (pol := .failed Syscall.eagain) (fun _ => exits_sound) (by decide +kernel)

/-! ## Under the premise: a short write, then the rest -/

/-- **A write returns fewer bytes than it asked for, under the premise, and the loop delivers the
rest**: an execution under the premise from the parsed `trap` LLVM image whose first `write` returns
7 of its bytes (`ShortWrite`), continued under the premise to exit 134 with the whole line on
stderr. A premise that excluded short writes would make it false. -/
theorem trap_llvm_short_write_ready :
    ReadyVia aarch64Linux_trap_llvm (armLaunch trapName) ShortWrite (Exits 134 [] trapLine) :=
  via_sound (pol := .upTo 7) (here := shortAt 7) rfl (fun _ _ hs hn => next_upTo_short hs hn)
    (fun _ => exits_sound) (by decide +kernel)

/-- The same for the `trap` LCB image. -/
theorem trap_lcb_short_write_ready :
    ReadyVia aarch64Linux_trap_lcb (armLaunch trapName) ShortWrite (Exits 134 [] trapLine) :=
  via_sound (pol := .upTo 7) (here := shortAt 7) rfl (fun _ _ hs hn => next_upTo_short hs hn)
    (fun _ => exits_sound) (by decide +kernel)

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
state under the premise, writes the trap line, and at the UDF word takes the step to `SIGILL`. -/
theorem udf_patched_executes :
    ReadyVia (trapPatched exitMovzOffset Concrete.NativeEntry.udf0) (armLaunch trapName)
      (fun s _ => ∃ w, fetch s = some w ∧ udfWord w = true) (Ends sigillStatus trapLine) :=
  via_sound (pol := .full) (here := atUdf) rfl
    (fun s _ h _ => by
      unfold atUdf at h
      rw [Bool.and_eq_true] at h
      split at h
      · next w hf => exact ⟨w, hf, h.2⟩
      · simp at h)
    (fun _ => ends_sound) (by decide +kernel)

/-- **The `udf` patch**: every execution writes the trap line, then is killed by `SIGILL`. -/
theorem udf_patched_sigill :
    Launched (trapPatched exitMovzOffset Concrete.NativeEntry.udf0) (armLaunch trapName)
      (EveryReadyRun (Ends sigillStatus trapLine)) :=
  launched_sound (k := returns .llvm .udf 134 (ends sigillStatus trapLine))
    (fun _ h => everyReadyRun_of (returns_sound
      (fun _ _ hs ht hv => ends_sound ((ends_congr hs ht).trans hv)) h)) (by decide +kernel)

/-! ## `NOP`, the allow-list's one entry, through the parsed image -/

/-- `NOP` (`HINT #0`). -/
def nopWord : BitVec 32 := 0xd503201f#32

/-- A running state whose fetched word is `NOP`. -/
def atNop (s : State) : Bool := decide (s.status = .Running) && fetch s == some nopWord

/-- File offset of a `b #4` (a branch to the next instruction) on the executed path of the `answer`
LCB image: the text is mapped at `0x210158` from file offset `0x158`, so it runs at `0x21015c`, in
the function `main` calls. None of the images executes its own `NOP` (alignment padding), so the
control patches this word, whose effect `NOP` has too. -/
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
  via_sound (pol := .full) (here := atNop) rfl
    (fun _ _ h _ => by simp [atNop] at h; exact h.2) (fun _ => exits_sound) (by decide +kernel)

end ConcreteChecks.NativeImage.RunControls
