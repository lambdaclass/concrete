import Concrete.NativeImage.LinuxEntry
import ConcreteChecks.NativeImage.Fixtures

/-!
# Linux entry-state controls on the real slice-0 images (R-0754)

Every control reads a committed fixture image, whole (`ConcreteChecks.NativeImage.Fixtures`, the
compiler's real output, checked against the image files and a fresh build by
`scripts/checks/compiler/native_image_census.lean`), through the reader (`Elf64.parseWith`, carried
to the file by `Elf64.parse_ok_of_get`), and decides admissibility of a launch for the headers the
reader returns (`decide +kernel`). Nothing about the image is written by hand.

Positive controls: each of the eight images has an admissible launch (`<image>_launches`), one of
two fixed launch witnesses (`x86Launch`, `armLaunch`) chosen to resemble a launch with address
randomization disabled: the stack top at `STACK_TOP`, one page of strings plus `stack_expand`'s
128 KiB, no `arch_align_stack` offset, the program's name as its only argument, one environment
string, a vDSO below the stack, and fixed auxiliary values and random bytes. They are model
witnesses, not records of an OS invocation. So the entry state the module's theorems describe is
inhabited for every witness image. For the x86-64 `answer` LCB image the linking theorems are
instantiated (`x86_64Linux_answer_lcb_entry`).

Negative controls modify one of those launches and decide that it is refused; the unmodified
launch is admitted by the positive control. The two overlap controls also decide that the
modified launch is admitted when the segment list is erased (`withoutSegments`), so a rule that
reads the segments refuses it: the stack placed over the segments (`Admissible.aboveSegments`, the
obligation the module adds to the kernel's rules) and the vDSO over the text pages. The others
are arm64 without a vDSO (with the x86-64 launch without one admitted), a stack top off its page,
15 random bytes, and the x86-64 image with the arm64 architecture.
-/

namespace ConcreteChecks.NativeImage.EntryControls

open Concrete.NativeImage.Elf64
open Concrete.NativeImage.LinuxEntry
open ConcreteChecks.NativeImage.Fixtures

/-- `l` is admissible for the headers the reader parses from `image` (`false` if it refuses it). -/
def admits (p : Profile) (a : Arch) (image : LEBytes) (l : Launch) : Bool :=
  match parseWith p image.length (readLEFrom image.get) with
  | .ok h => decide (Admissible a p h l)
  | .error _ => false

/-- The reader accepts the file whose bytes are `image`, and `l` is an admissible launch of it. -/
def Launches (p : Profile) (a : Arch) (image : LEBytes) (l : Launch) : Prop :=
  ∀ bytes : ByteArray, (∀ i, bytes.data[i]? = image.get i) →
    ∃ img, parse p bytes = .ok img ∧ img.bytes = bytes ∧ Admissible a p img.headers l

theorem launches {p : Profile} {a : Arch} {image : LEBytes} {l : Launch}
    (decided : admits p a image l = true) : Launches p a image l := by
  intro bytes agree
  unfold admits at decided
  split at decided
  next h hp =>
    obtain ⟨h', ok, hp'⟩ := parse_ok_of_get (LEBytes.size_of_agree agree) (fun i _ => agree i)
      (by rw [hp]; rfl)
    rw [hp] at hp'
    cases hp'
    exact ⟨_, ok, rfl, of_decide_eq_true decided⟩
  next => exact absurd decided (by simp)

/-! ## The launches -/

def answerName : List UInt8 := [0x61, 0x6e, 0x73, 0x77, 0x65, 0x72]
def trapName : List UInt8 := [0x74, 0x72, 0x61, 0x70]
/-- `LANG=C`. -/
def langC : List UInt8 := [0x4c, 0x41, 0x4e, 0x47, 0x3d, 0x43]

/-- The fixed x86-64 launch witness, modeled on `setarch -R ./<name>` with 4-level paging: stack
top at `STACK_TOP = 2^47 - 4096`, the default 8 MiB stack rlimit (so the mapping starts
`stack_expand` below the argument page), a vDSO below the stack, fixed values and random bytes. -/
def x86Launch (name : List UInt8) : Launch where
  argv := [name]
  envp := [langC]
  execfn := [0x2e, 0x2f] ++ name
  stackTop := 2 ^ 47 - 4096
  stackLow := 2 ^ 47 - 4096 - 0x21000
  rlimitStack := stkLim
  alignShift := 0
  random := List.replicate 16 0xa5
  hwcap := 0x178bfbff
  hwcap2 := 2
  uid := 1000
  euid := 1000
  gid := 100
  egid := 100
  secure := false
  minSigStackSize := 3632
  vdso := some ⟨0x7ffff7fc1000, 0x7ffff7fc5000, 0x7ffff7fc3000⟩
  rseq := true

/-- The fixed arm64 launch witness, modeled on `setarch -R ./<name>` with 48-bit addresses: stack
top at `STACK_TOP = 2^48`, the default 8 MiB stack rlimit (so the mapping starts `stack_expand`
below the argument page), a vDSO below the stack, fixed values and random bytes. -/
def armLaunch (name : List UInt8) : Launch where
  argv := [name]
  envp := [langC]
  execfn := [0x2e, 0x2f] ++ name
  stackTop := 2 ^ 48
  stackLow := 2 ^ 48 - 0x21000
  rlimitStack := stkLim
  alignShift := 0
  random := List.replicate 16 0x5a
  hwcap := 0xefffffff
  hwcap2 := 0x3ffff
  uid := 1000
  euid := 1000
  gid := 100
  egid := 100
  secure := false
  minSigStackSize := 4224
  vdso := some ⟨0xfffff7ffb000, 0xfffff7ffe000, 0xfffff7ffd000⟩
  rseq := true

/-! ## Positive controls -/

/-! Every witness image has an admissible launch, so its entry state is inhabited. -/

theorem x86_64Linux_answer_lcb_launches :
    Launches x86_64Linux .x86_64 x86_64Linux_answer_lcb (x86Launch answerName) := launches (by decide +kernel)
theorem x86_64Linux_answer_llvm_launches :
    Launches x86_64Linux .x86_64 x86_64Linux_answer_llvm (x86Launch answerName) := launches (by decide +kernel)
theorem x86_64Linux_trap_lcb_launches :
    Launches x86_64Linux .x86_64 x86_64Linux_trap_lcb (x86Launch trapName) := launches (by decide +kernel)
theorem x86_64Linux_trap_llvm_launches :
    Launches x86_64Linux .x86_64 x86_64Linux_trap_llvm (x86Launch trapName) := launches (by decide +kernel)
theorem aarch64Linux_answer_lcb_launches :
    Launches aarch64Linux .aarch64 aarch64Linux_answer_lcb (armLaunch answerName) := launches (by decide +kernel)
theorem aarch64Linux_answer_llvm_launches :
    Launches aarch64Linux .aarch64 aarch64Linux_answer_llvm (armLaunch answerName) := launches (by decide +kernel)
theorem aarch64Linux_trap_lcb_launches :
    Launches aarch64Linux .aarch64 aarch64Linux_trap_lcb (armLaunch trapName) := launches (by decide +kernel)
theorem aarch64Linux_trap_llvm_launches :
    Launches aarch64Linux .aarch64 aarch64Linux_trap_llvm (armLaunch trapName) := launches (by decide +kernel)

/-- The linking theorems on a real image: the x86-64 `answer` LCB image, under the launch witness
`x86Launch answerName`, starts at its entry point with `argc = 1` at the stack pointer, its
auxiliary vector carries the reader's `AT_PHDR`, `AT_PHNUM` and `AT_ENTRY`, the memory at
`AT_PHDR` holds the file's header table, and the stack lies above every segment. -/
theorem x86_64Linux_answer_lcb_entry (bytes : ByteArray)
    (agree : ∀ i, bytes.data[i]? = x86_64Linux_answer_lcb.get i) :
    ∃ img, parse x86_64Linux bytes = .ok img ∧
      (launch img .x86_64 (x86Launch answerName)).pc = img.entry ∧
      (launch img .x86_64 (x86Launch answerName)).word (launch img .x86_64 (x86Launch answerName)).sp =
        some 1 ∧
      (auxv .x86_64 x86_64Linux img.headers (x86Launch answerName)).lookup AT_PHDR =
        some (linuxPhdrAddr img.headers.phoff img.segments) ∧
      (auxv .x86_64 x86_64Linux img.headers (x86Launch answerName)).lookup AT_PHNUM =
        some img.headers.phnum ∧
      (auxv .x86_64 x86_64Linux img.headers (x86Launch answerName)).lookup AT_ENTRY = some img.entry ∧
      (∀ k, k < img.headers.phnum * 56 → ∃ hb : img.headers.phoff + k < bytes.size, ∃ w x,
        (launch img .x86_64 (x86Launch answerName)).cell (img.headers.phdrAddress + k) =
          .data bytes[img.headers.phoff + k] w x) ∧
      ∀ s ∈ img.segments, s.pageEnd x86_64Linux.pageSize ≤ (launch img .x86_64 (x86Launch answerName)).sp := by
  obtain ⟨img, ok, hb, adm⟩ := x86_64Linux_answer_lcb_launches bytes agree
  subst hb
  obtain ⟨hphdr, -, hphnum, -, hentry, -⟩ := auxv_lookup .x86_64 x86_64Linux img.headers (x86Launch answerName)
  refine ⟨img, ok, (cell_entry ok adm).1, ?_, ?_, hphnum, hentry, fun k hk => cell_phdr ok adm hk,
    (launch_sp ok adm).2.2.2⟩
  · rw [word_argc ok adm]; rfl
  · rw [hphdr, parse_phdrAddress ok]

/-! ## Negative controls -/

/-- Headers without segments: only `aboveSegments` and the vDSO's disjointness from segments read
the segment list, so a launch admitted with these but refused with the real headers is refused by
one of those two rules. -/
def withoutSegments (h : Headers) : Headers := { h with segments := [] }

def admitsWithoutSegments (p : Profile) (a : Arch) (image : LEBytes) (l : Launch) : Bool :=
  match parseWith p image.length (readLEFrom image.get) with
  | .ok h => decide (Admissible a p (withoutSegments h) l)
  | .error _ => false

/-- **The stack over the segments**: stack mapping `[0x200000, 0x221000)` under the x86-64 `answer`
LCB image's segments (no vDSO, so only `aboveSegments` reads them). -/
def stackOverSegments : Launch :=
  { x86Launch answerName with stackTop := 0x221000, stackLow := 0x200000, vdso := none }

theorem stack_over_segments_refused :
    admits x86_64Linux .x86_64 x86_64Linux_answer_lcb stackOverSegments = false ∧
    admitsWithoutSegments x86_64Linux .x86_64 x86_64Linux_answer_lcb stackOverSegments = true := by
  decide +kernel

/-- **The vDSO over the text pages** (`0x201000`-`0x203000`) of the x86-64 `answer` LCB image. -/
def vdsoOverText : Launch :=
  { x86Launch answerName with vdso := some ⟨0x201000, 0x203000, 0x201000⟩ }

theorem vdso_over_text_refused :
    admits x86_64Linux .x86_64 x86_64Linux_answer_lcb vdsoOverText = false ∧
    admitsWithoutSegments x86_64Linux .x86_64 x86_64Linux_answer_lcb vdsoOverText = true := by
  decide +kernel

/-- **The model requires a vDSO on arm64**: the arm64 launch without one is refused; the x86-64
launch without one is admitted. -/
theorem arm_without_vdso_refused :
    admits aarch64Linux .aarch64 aarch64Linux_answer_lcb { armLaunch answerName with vdso := none } =
      false ∧
    admits x86_64Linux .x86_64 x86_64Linux_answer_lcb { x86Launch answerName with vdso := none } =
      true := by
  decide +kernel

/-- A stack top one byte below its page boundary. -/
theorem stack_top_unaligned_refused :
    admits x86_64Linux .x86_64 x86_64Linux_answer_lcb { x86Launch answerName with stackTop := 2 ^ 47 - 4097 } =
      false := by
  decide +kernel

/-- A launch with 15 random bytes is refused (`Admissible.random` requires 16, the count the
kernel copies). -/
theorem random_count_refused :
    admits x86_64Linux .x86_64 x86_64Linux_answer_lcb
      { x86Launch answerName with random := List.replicate 15 0xa5 } = false := by
  decide +kernel

/-- The x86-64 image's admitted launch with the arm64 architecture is refused by `Arch.ofMachine`. -/
theorem arch_mismatch_refused :
    admits x86_64Linux .aarch64 x86_64Linux_answer_lcb (x86Launch answerName) = false := by
  decide +kernel

end ConcreteChecks.NativeImage.EntryControls
