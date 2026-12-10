import Concrete.NativeImage.Arm64Run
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
3. `Arm64Run.allRuns` follows the machine (`Arm64Svc.Step`: the vendored DeepMind step, `SvcStep`
   at `svc #0`, `SIGILL` at a UDF word, nothing outside the domain) from there, checking at every
   step that the launch premise `Arm64Run.StderrReady` leaves exactly one successor, and compares
   the state it stops in with the expected exit status and stdout and stderr bytes.

`runs_sound` turns that evaluation into the statement `Runs`, for every file whose bytes are the
image's: **every** execution from the entry state whose steps satisfy `StderrReady`
(`Arm64Run.ReadyRun`) takes at most `fuel` steps, is never stuck at a running state, and stops only
in the expected state; and one such execution stops (`Arm64Run.allRuns_sound`). Nothing in the
trace is written by hand: the states are what the vendored evaluator computes from the parsed image.

Expected observations: `answer` (`tests/slice0/answer.con`) exits 42 with empty streams; `trap`
(`tests/slice0/trap.con`) writes `trapLine` to stderr, then exits 134. They are the observations
the Nix package check requires of the same images on hardware (`nix/QualifyPolicy.lean`, `smoke`).
The `answer` images make no `write`, so for them the premise constrains nothing.

**The premise is all that excludes the other outcomes of the trap's write.** Without it, the
relation admits, and these controls run, a `trap` execution killed by `SIGPIPE` before any byte
reaches stderr (`trap_sigpipe_possible`) and one whose write fails with `EPIPE`, after which the
runtime stops writing and exits 134 with stderr empty (`trap_epipe_possible`).

Scope (the general theorem is the plan's, `docs/proposals/final-image-decoder-plan.md`): one
launch, the `setarch -R` launch of `EntryControls.armLaunch`; one choice of the vDSO's bytes
(`vdso0`, all zero; the run never reads them).

Kernel cost, measured 2026-12-10 (Lean's profiler, x86-64 Linux workstation,
`LEAN_NUM_THREADS=4`): 30.7 s of type checking for the whole module, at most about 8.7 s for one
theorem (the `trap` LCB runs, about 176 steps each). Every store adds one closure to the vendored
memory, which each later read walks, so the cost grows faster than the step count.

Negative controls, each isolating one comparison, one input or one rule of the relation:
- `wrong_code_refused`: the `answer` LCB run with 43 expected instead of 42;
- `stderr_byte_refused`: the `trap` LCB run with the line's final newline replaced by a space;
- `exit_stub_patched_refused`: the `trap` LLVM image with the `_exit` stub's `movz x8, #94`
  replaced by `movz x8, #93` (`exit`, which `SvcStep` refuses), the only word changed; the patched
  image still parses with an admissible launch (`exit_stub_patched_admitted`), so the run is what
  fails: it ends in the vendored model's exception;
- `brk_patched_refused`: the same image with `_exit`'s `svc #0` replaced by `brk #1`, which the
  vendored evaluator alone would turn into `.Exited 101` after the trap line; the machine has no
  step there (`Arm64Svc.inDomain`), so no execution exits 101;
- `udf_patched_sigill`: the same image with `_exit`'s `movz x8, #94` replaced by `udf #0`: every
  execution writes the trap line and is then killed by `SIGILL` (`Arm64Svc.Step.undefined`).
-/

namespace ConcreteChecks.NativeImage.RunControls

open Arm64
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls

/-- The vDSO's bytes in the run's start state (the machine never reads them here). -/
def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The runs' fuel: more steps than any of these runs takes. -/
def fuel : Nat := 1000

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

/-- **Every execution under the launch premise**, from the vendored state `s₀` at the entry state:
each takes at most `fuel` steps, a running state it reaches always has a step satisfying the
premise, every state it stops in satisfies `P`, and one execution stops. -/
def EveryReadyRun (P : State → Prop) (s₀ : State) : Prop :=
  (∀ n u, ReadyRun page n s₀ u → n ≤ fuel ∧
    (u.status = .Running → ∃ v, Step page u v ∧ StderrReady page u v) ∧
    (u.status ≠ .Running → P u)) ∧
  ∃ n u, ReadyRun page n s₀ u ∧ u.status ≠ .Running

theorem everyReadyRun_sound {goal : State → Bool} {P : State → Prop} (hg : ∀ u, goal u = true → P u)
    {s₀ : State} (h : allRuns page goal fuel s₀ = true) : EveryReadyRun P s₀ := by
  obtain ⟨hall, hex⟩ := allRuns_sound h
  exact ⟨fun n u hu => let ⟨a, b, c⟩ := hall n u hu; ⟨a, b, fun e => hg u (c e)⟩, hex⟩

/-- **What a run of `image` under launch `l` establishes**: `Launched`, and every execution from the
entry state under the premise stops exited as `code` with exactly `stdout` and `stderr` written. -/
def Runs (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Prop :=
  Launched image l (EveryReadyRun (Exits code stdout stderr))

/-- The check behind `Runs`. -/
def runs (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Bool :=
  launched image l (allRuns page (exits code stdout stderr) fuel)

theorem runs_sound {image : LEBytes} {l : Launch} {code : Nat} {stdout stderr : List UInt8}
    (decided : runs image l code stdout stderr = true) : Runs image l code stdout stderr :=
  launched_sound (fun _ h => everyReadyRun_sound (fun _ => exits_sound) h) decided

/-- The trap fixture's diagnostic line, newline included. -/
def trapLine : List UInt8 :=
  "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n".toUTF8.toList

/-! ## The four images -/

theorem aarch64Linux_answer_lcb_runs : Runs aarch64Linux_answer_lcb (armLaunch answerName) 42 [] [] :=
  runs_sound (by decide +kernel)

theorem aarch64Linux_answer_llvm_runs :
    Runs aarch64Linux_answer_llvm (armLaunch answerName) 42 [] [] :=
  runs_sound (by decide +kernel)

theorem aarch64Linux_trap_lcb_runs : Runs aarch64Linux_trap_lcb (armLaunch trapName) 134 [] trapLine :=
  runs_sound (by decide +kernel)

theorem aarch64Linux_trap_llvm_runs : Runs aarch64Linux_trap_llvm (armLaunch trapName) 134 [] trapLine :=
  runs_sound (by decide +kernel)

/-! ## Without the premise: the trap's other outcomes -/

/-- **Some run stops in a state satisfying `P`**, under the policy's choice at every `write`. -/
def Possible (image : LEBytes) (l : Launch) (P : State → Prop) : Prop :=
  Launched image l fun s₀ => ∃ u, Steps page s₀ u ∧ u.status ≠ .Running ∧ P u

/-- The check behind `Possible`. -/
def possible (image : LEBytes) (l : Launch) (pol : WritePolicy) (goal : State → Bool) : Bool :=
  launched image l fun s₀ => match run page pol fuel s₀ with
    | some u => goal u
    | none => false

theorem possible_sound {image : LEBytes} {l : Launch} {pol : WritePolicy} {goal : State → Bool}
    {P : State → Prop} (hg : ∀ u, goal u = true → P u) (decided : possible image l pol goal = true) :
    Possible image l P := by
  refine launched_sound (fun s₀ h => ?_) decided
  split at h
  · next u hu => obtain ⟨hs, hstop⟩ := run_steps hu; exact ⟨u, hs, hstop, hg u h⟩
  · cases h

/-- The status of a process killed by `SIGPIPE`. -/
def sigpipeStatus : ExecStatus := .Signaled (BitVec.ofNat 7 Syscall.sigpipe)

/-- **Without the premise, `SIGPIPE` can kill the trap before its line reaches stderr.** -/
theorem trap_sigpipe_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName)
      fun u => u.status = sigpipeStatus ∧ u.stderrBytes = [] :=
  possible_sound (pol := .sigpipe)
    (goal := fun u => decide (u.status = sigpipeStatus) && u.stderrBytes == [])
    (fun u h => by simpa using h) (by decide +kernel)

/-- **Without the premise, a failed write (`EPIPE`) leaves stderr empty**, and the runtime still
exits 134. -/
theorem trap_epipe_possible :
    Possible aarch64Linux_trap_llvm (armLaunch trapName) (Exits 134 [] []) :=
  possible_sound (pol := .failed Syscall.epipe) (fun _ => exits_sound) (by decide +kernel)

/-- The exit codes are the statuses a parent observes (`Syscall.exitStatus`, code mod 256). -/
theorem exit_statuses : Syscall.exitStatus 42 = 42 ∧ Syscall.exitStatus 134 = 134 := ⟨rfl, rfl⟩

/-! ## Negative controls -/

theorem wrong_code_refused : runs aarch64Linux_answer_lcb (armLaunch answerName) 43 [] [] = false := by
  decide +kernel

theorem stderr_byte_refused :
    runs aarch64Linux_trap_lcb (armLaunch trapName) 134 [] (trapLine.dropLast ++ [0x20]) = false := by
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

theorem exit_stub_patched_refused :
    runs (trapPatched exitMovzOffset (Concrete.NativeEntry.movzX8 93)) (armLaunch trapName) 134 []
      trapLine = false := by
  decide +kernel

theorem brk_patched_refused :
    runs (trapPatched exitSvcOffset brk1) (armLaunch trapName) 101 [] trapLine = false := by
  decide +kernel

theorem udf_patched_sigill :
    Launched (trapPatched exitMovzOffset Concrete.NativeEntry.udf0) (armLaunch trapName)
      (EveryReadyRun fun u => u.status = sigillStatus ∧ u.stderrBytes = trapLine.map (·.toBitVec)) :=
  launched_sound (k := allRuns page
      (fun u => decide (u.status = sigillStatus) && u.stderrBytes == trapLine.map (·.toBitVec)) fuel)
    (fun _ h => everyReadyRun_sound (fun u hu => by simpa using hu) h) (by decide +kernel)

end ConcreteChecks.NativeImage.RunControls
