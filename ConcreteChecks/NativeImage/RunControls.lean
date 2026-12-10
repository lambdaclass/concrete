import Concrete.NativeImage.Arm64Run
import Concrete.NativeImage.EntryWords
import ConcreteChecks.NativeImage.EntryControls
import ConcreteChecks.NativeImage.ElfControls

/-!
# Whole-image runs of the freestanding aarch64-linux images (R-0754, round 6)

For each committed freestanding image (`tests/golden/native_image/aarch64-linux/`, whole, as
`LEBytes`: the compiler's real output, checked against the files and a fresh build by
`scripts/checks/compiler/native_image_census.lean`), the kernel evaluates one run from launch:

1. the ELF reader parses the image (`Elf64.parseWith`, carried to the file by
   `Elf64.parse_ok_of_get`), and the launch is admissible for the headers it returns;
2. `LinuxEntry.entryState` gives the address space and registers at entry, and `Arm64Svc.ofEntry`
   the vendored machine state there (`Agrees` with it, `Arm64Svc.ofEntry_agrees`);
3. `Arm64Run.runToExit` runs the vendored DeepMind step with `SvcStep` at `svc #0` until the next
   instruction is `svc #0` making `exit_group`, and the kernel compares the code and the stdout and
   stderr bytes written so far with the expected ones.

`reaches_sound` turns that evaluation into the statement `Reaches`, for every file whose bytes are
the image's: the reached state is reachable by machine steps (`Arm64Run.Steps`,
`Arm64Run.runToExit_steps`), its registers make `exit_group(code)`, and the step that ends the
run is a machine step (`Arm64Run.atExit_step`). Nothing in the trace is written by hand: the
states are what the vendored evaluator computes from the parsed image.

Expected observations: `answer` (`tests/slice0/answer.con`) exits 42 with empty streams; `trap`
(`tests/slice0/trap.con`) writes `trapLine` to stderr, then exits 134. They are the observations
the Nix package check requires of the same images on hardware (`nix/QualifyPolicy.lean`, `smoke`).

Scope (the general theorem is the plan's, `docs/proposals/final-image-decoder-plan.md`, round 6):
one launch, the `setarch -R` launch of `EntryControls.armLaunch`; one choice of the vDSO's bytes
(`vdso0`, all zero; the run never reads them); and one run, the one where every `write` delivers
its whole buffer. `SvcStep` also allows short and failed writes, which these theorems do not cover.

Kernel cost, measured 2026-12-10 (Lean's profiler, x86-64 Linux workstation,
`LEAN_NUM_THREADS=4`): `answer` LLVM 17 steps, 0.15 s; `answer` LCB 41 steps, 0.7 s; `trap` LLVM
84 steps, 2.7 s; `trap` LCB 176 steps, 8.3 s; the whole module, controls included, about 21 s. The
cost grows faster than the step count: every store adds one closure to the vendored memory, which
each later read walks.

Negative controls, each isolating one comparison or one input:
- `wrong_code_refused`: the `answer` LCB run with 43 expected instead of 42;
- `stderr_byte_refused`: the `trap` LCB run with the line's final newline replaced by a space;
- `exit_stub_patched_refused`: the `trap` LLVM image with the `_exit` stub's `movz x8, #94`
  replaced by `movz x8, #93` (`exit`, which `SvcStep` refuses), the only word changed; the patched
  image still parses with an admissible launch (`exit_stub_patched_admitted`), so the run is what
  fails: it ends in the vendored model's exception and never reaches `exit_group`.
-/

namespace ConcreteChecks.NativeImage.RunControls

open Arm64
open Arm64.Reg (x0)
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Svc Concrete.NativeImage.Arm64Run
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls

/-- The vDSO's bytes in the run's start state (the machine never reads them here). -/
def vdso0 : BitVec 64 → BitVec 8 := fun _ => 0#8

/-- The run's fuel: more steps than any of these runs takes. -/
def fuel : Nat := 1000

/-- The kernel-evaluated check: the reader accepts `image`, `l` is admissible for its headers, and
the run from the entry state reaches `exit_group(code)` having written exactly `stdout` and
`stderr`. -/
def reaches (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Bool :=
  match parseWith aarch64Linux image.length (readLEFrom image.get) with
  | .ok h =>
    decide (Admissible .aarch64 aarch64Linux h l) &&
    match runToExit aarch64Linux.pageSize fuel
        (ofEntry (entryState .aarch64 aarch64Linux h image.get l) vdso0) with
    | some s =>
      atExit s == some code && s.stdoutBytes == stdout.map (·.toBitVec) &&
        s.stderrBytes == stderr.map (·.toBitVec)
    | none => false
  | .error _ => false

/-- **What a run of `image` under launch `l` establishes**: for every file whose bytes are the
image's, the reader accepts it, `l` is admissible, and from the vendored state at its entry state
the machine reaches a state whose next instruction makes `exit_group(code)`, by machine steps, with
exactly `stdout` and `stderr` written; the `exit_group` step from there is a machine step. -/
def Reaches (image : LEBytes) (l : Launch) (code : Nat) (stdout stderr : List UInt8) : Prop :=
  ∀ bytes : ByteArray, (∀ i, bytes.data[i]? = image.get i) →
    ∃ img, parse aarch64Linux bytes = .ok img ∧ img.bytes = bytes ∧
      Admissible .aarch64 aarch64Linux img.headers l ∧
      Agrees (launch img .aarch64 l) (ofEntry (launch img .aarch64 l) vdso0) ∧
      ∃ s, Steps aarch64Linux.pageSize (ofEntry (launch img .aarch64 l) vdso0) s ∧
        call s = some (.exitGroup code) ∧
        Step aarch64Linux.pageSize s (s.setStatus (.Exited (s.readReg64 x0))) ∧
        s.stdoutBytes = stdout.map (·.toBitVec) ∧ s.stderrBytes = stderr.map (·.toBitVec)

theorem reaches_sound {image : LEBytes} {l : Launch} {code : Nat} {stdout stderr : List UInt8}
    (decided : reaches image l code stdout stderr = true) : Reaches image l code stdout stderr := by
  intro bytes agree
  unfold reaches at decided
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
    split at ran
    next s hs =>
      simp only [Bool.and_eq_true, beq_iff_eq] at ran
      obtain ⟨⟨hexit, hout⟩, herr⟩ := ran
      obtain ⟨hc, -, hstep⟩ := atExit_step (page := aarch64Linux.pageSize) hexit
      exact ⟨s, runToExit_steps hs, hc, hstep, hout, herr⟩
    next => cases ran
  next => cases decided

/-- The trap fixture's diagnostic line, newline included. -/
def trapLine : List UInt8 :=
  "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n".toUTF8.toList

/-! ## The four images -/

theorem aarch64Linux_answer_lcb_exits :
    Reaches aarch64Linux_answer_lcb (armLaunch answerName) 42 [] [] :=
  reaches_sound (by decide +kernel)

theorem aarch64Linux_answer_llvm_exits :
    Reaches aarch64Linux_answer_llvm (armLaunch answerName) 42 [] [] :=
  reaches_sound (by decide +kernel)

theorem aarch64Linux_trap_lcb_exits :
    Reaches aarch64Linux_trap_lcb (armLaunch trapName) 134 [] trapLine :=
  reaches_sound (by decide +kernel)

theorem aarch64Linux_trap_llvm_exits :
    Reaches aarch64Linux_trap_llvm (armLaunch trapName) 134 [] trapLine :=
  reaches_sound (by decide +kernel)

/-- The exit codes are the statuses a parent observes (`Syscall.exitStatus`, code mod 256). -/
theorem exit_statuses : Syscall.exitStatus 42 = 42 ∧ Syscall.exitStatus 134 = 134 := ⟨rfl, rfl⟩

/-! ## Negative controls -/

theorem wrong_code_refused :
    reaches aarch64Linux_answer_lcb (armLaunch answerName) 43 [] [] = false := by
  decide +kernel

theorem stderr_byte_refused :
    reaches aarch64Linux_trap_lcb (armLaunch trapName) 134 []
      (trapLine.dropLast ++ [0x20]) = false := by
  decide +kernel

/-- File offset of the `_exit` stub's `movz x8, #94` in the `trap` LLVM image: the text is mapped
at `0x2102a8` from file offset `0x2a8`, and the census places `_exit`'s `svc #0` at `0x210518`
(`tests/golden/native_image/census-aarch64-linux.txt`). -/
def exitMovzOffset : Nat := 0x514

/-- The `trap` LLVM image with `_exit`'s `movz x8, #94` replaced by `movz x8, #93`. -/
def exitPatched : LEBytes :=
  ElfControls.patch aarch64Linux_trap_llvm exitMovzOffset 4 (Concrete.NativeEntry.movzX8 93)

theorem exit_stub_word :
    readLEFrom aarch64Linux_trap_llvm.get exitMovzOffset 4 =
      Concrete.NativeEntry.movzX8 Concrete.NativeEntry.nrExitGroup := by
  decide +kernel

theorem exit_stub_patched_admitted :
    admits aarch64Linux .aarch64 exitPatched (armLaunch trapName) = true := by
  decide +kernel

theorem exit_stub_patched_refused :
    reaches exitPatched (armLaunch trapName) 134 [] trapLine = false := by
  decide +kernel

end ConcreteChecks.NativeImage.RunControls
