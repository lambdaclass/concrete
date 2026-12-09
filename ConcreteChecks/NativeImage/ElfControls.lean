import Concrete.NativeImage.Elf64
import ConcreteChecks.NativeImage.Fixtures

/-!
# ELF64 reader controls on the real slice-0 images (R-0754, round 1)

Every control goes through the reader the checker uses (`Elf64.parseWith`, then
`Elf64.parse_ok_of_prefix` to the whole file) on the header prefix of a committed fixture image,
the compiler's real output (`ConcreteChecks.NativeImage.Fixtures`, which
`scripts/checks/compiler/native_image_census.lean` checks against the image files). The kernel
decides each parse (`decide +kernel`); nothing is assumed.

Positive controls: all eight images (both targets, both programs, both backends) are accepted for
their target, and for the accepted x86-64 `answer` LCB image the soundness lemmas give an
executable entry and W^X on every address.

Negative controls each change one field of the `answer` LCB image's header (or read it with the
other target's profile, or claim a smaller file) and require the exact refusal of that field's
rule, so each fails only because of the obligation it targets: malformed identification and
header fields, a header table outside the file, two `PT_LOAD` segments sharing a page, a writable
executable segment, a segment outside the file, `PT_INTERP`, a missing or unknown header, and an
entry point outside the executable segment's file bytes (one byte past its end; and in the
read-only segment). A boundary control accepts the entry at the segment's last file byte.
-/

namespace ConcreteChecks.NativeImage.ElfControls

open Concrete.NativeImage.Elf64
open ConcreteChecks.NativeImage.Fixtures

/-- The reader accepts every file of `size` bytes that starts with `header`. -/
def Accepts (p : Profile) (header : ByteArray) (size : Nat) : Prop :=
  ∀ bytes : ByteArray, bytes.size = size →
    (∀ i, i < header.size → bytes.data[i]? = header.data[i]?) →
    ∃ img, parse p bytes = .ok img ∧ img.bytes = bytes ∧ img.profile = p

theorem accepts {p : Profile} {header : ByteArray} {size : Nat}
    (hlen : max 64 (readLE header 32 8 + readLE header 56 2 * 56) ≤ header.size)
    (accepted : (parseWith p size (readLE header)).isOk = true) : Accepts p header size :=
  fun _ hsize agree =>
    have ⟨h, ok, _⟩ := parse_ok_of_prefix hsize hlen agree accepted
    ⟨⟨_, p, h⟩, ok, rfl, rfl⟩

/-! ## Positive controls: the eight committed images -/

theorem x86_64Linux_answer_lcb_accepted :
    Accepts x86_64Linux x86_64Linux_answer_lcb x86_64Linux_answer_lcbSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem x86_64Linux_answer_llvm_accepted :
    Accepts x86_64Linux x86_64Linux_answer_llvm x86_64Linux_answer_llvmSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem x86_64Linux_trap_lcb_accepted :
    Accepts x86_64Linux x86_64Linux_trap_lcb x86_64Linux_trap_lcbSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem x86_64Linux_trap_llvm_accepted :
    Accepts x86_64Linux x86_64Linux_trap_llvm x86_64Linux_trap_llvmSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem aarch64Linux_answer_lcb_accepted :
    Accepts aarch64Linux aarch64Linux_answer_lcb aarch64Linux_answer_lcbSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem aarch64Linux_answer_llvm_accepted :
    Accepts aarch64Linux aarch64Linux_answer_llvm aarch64Linux_answer_llvmSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem aarch64Linux_trap_lcb_accepted :
    Accepts aarch64Linux aarch64Linux_trap_lcb aarch64Linux_trap_lcbSize :=
  accepts (by decide +kernel) (by decide +kernel)

theorem aarch64Linux_trap_llvm_accepted :
    Accepts aarch64Linux aarch64Linux_trap_llvm aarch64Linux_trap_llvmSize :=
  accepts (by decide +kernel) (by decide +kernel)

/-- The soundness lemmas instantiated on a real image: the committed x86-64 `answer` LCB image's
entry is mapped executable, its segments are page-disjoint, and no address is writable and
executable. -/
theorem x86_64Linux_answer_lcb_sound (bytes : ByteArray)
    (hsize : bytes.size = x86_64Linux_answer_lcbSize)
    (agree : ∀ i, i < x86_64Linux_answer_lcb.size →
      bytes.data[i]? = x86_64Linux_answer_lcb.data[i]?) :
    ∃ img, parse x86_64Linux bytes = .ok img ∧ img.executableAt img.entry = true ∧
      img.segments.Pairwise (fun a b => a.pageEnd img.page ≤ b.pageStart img.page) ∧
      ∀ addr, ¬(img.writableAt addr = true ∧ img.executableAt addr = true) := by
  obtain ⟨img, ok, -⟩ := x86_64Linux_answer_lcb_accepted bytes hsize agree
  exact ⟨img, ok, entry_executable ok, parse_pairwise_disjoint ok, wxorx ok⟩

/-! ## Negative controls -/

/-- Write `v` little-endian into `n` bytes at `off`. -/
def patch (b : ByteArray) (off : Nat) : Nat → Nat → ByteArray
  | 0, _ => b
  | n + 1, v => patch (b.set! off (UInt8.ofNat (v % 256))) (off + 1) n (v / 256)

def refusal {α : Type} : Except Refusal α → Option Refusal
  | .error e => some e
  | .ok _ => none

/-- The image under test: x86-64 `answer`, LCB backend. Its program headers are, by row:
0 `PT_PHDR`, 1 `PT_LOAD` R at `0x200000` (file bytes `0x534`), 2 `PT_LOAD` R+X at `0x201540`
(file offset `0x540`, file bytes `0xbf5`), 3 and 4 `PT_LOAD` RW, 5 `PT_GNU_RELRO`,
6 `PT_GNU_STACK`. Row `i` starts at byte `64 + 56 * i`. -/
abbrev img := x86_64Linux_answer_lcb
abbrev size := x86_64Linux_answer_lcbSize

def check (header : ByteArray) (n : Nat := size) (p : Profile := x86_64Linux) : Option Refusal :=
  refusal (parseWith p n (readLE header))

/-- The control image's rows are as the comment above says, so each patch below hits the field it
names. -/
theorem layout :
    (rows (readLE img) 64 7).map (·.type) = [PT_PHDR, PT_LOAD, PT_LOAD, PT_LOAD, PT_LOAD,
      PT_GNU_RELRO, PT_GNU_STACK] ∧
    phdrAt (readLE img) (64 + 56 * 2) = ⟨PT_LOAD, 5, 0x540, 0x201540, 0xbf5, 0xbf5, 0x1000⟩ ∧
    readLE img 24 8 = 0x201540 := by
  decide +kernel

theorem accepted_unpatched : check img = none := by decide +kernel

theorem bad_magic : check (patch img 0 1 0) = some .badMagic := by decide +kernel
theorem elf32 : check (patch img 4 1 1) = some .notElf64 := by decide +kernel
theorem big_endian : check (patch img 5 1 2) = some .notLittleEndian := by decide +kernel
theorem shared_object : check (patch img 16 2 3) = some (.notExecutable 3) := by decide +kernel
theorem bad_phentsize : check (patch img 54 2 32) = some .badHeaderSize := by decide +kernel
theorem truncated_file : check img 63 = some .truncated := by decide +kernel
theorem table_outside_file : check img 400 = some .badProgramHeaderTable := by decide +kernel

/-- Each target's images are refused under the other target's profile. -/
theorem aarch64_image_as_x86 :
    check aarch64Linux_answer_lcb aarch64Linux_answer_lcbSize = some (.wrongMachine 183) := by
  decide +kernel
theorem x86_image_as_aarch64 : check img size aarch64Linux = some (.wrongMachine 62) := by
  decide +kernel

/-- The text segment moved down one page now shares the read-only segment's page `0x200000`
(still congruent and aligned, so only the overlap rule refuses it). -/
theorem overlapping_segments : check (patch img (64 + 56 * 2 + 16) 8 0x200540) = some (.overlap 0 1) := by
  decide +kernel

theorem writable_text : check (patch img (64 + 56 * 2 + 4) 4 7) =
    some (.badSegment 2 .writableExecutable) := by decide +kernel

/-- The last RW segment claims `0x2000` file bytes from offset `0x1140`, past the file's end. -/
theorem segment_outside_file :
    check (patch (patch img (64 + 56 * 4 + 32) 8 0x2000) (64 + 56 * 4 + 40) 8 0x2000) =
      some (.badSegment 4 .outOfFile) := by decide +kernel

theorem interpreter : check (patch img (64 + 56 * 6) 4 PT_INTERP) = some (.dynamicLinking 6) := by
  decide +kernel
theorem dynamic : check (patch img (64 + 56 * 6) 4 PT_DYNAMIC) = some (.dynamicLinking 6) := by
  decide +kernel
theorem no_stack_header : check (patch img (64 + 56 * 6) 4 PT_NULL) = some .missingStackHeader := by
  decide +kernel
theorem unknown_header : check (patch img (64 + 56 * 6) 4 0x60000000) =
    some (.unsupportedHeader 6 0x60000000) := by decide +kernel

/-- Entry one byte past the text segment's file bytes. -/
theorem entry_past_text : check (patch img 24 8 (0x201540 + 0xbf5)) =
    some (.entryNotExecutable (0x201540 + 0xbf5)) := by decide +kernel

/-- Entry in the read-only, non-executable segment. -/
theorem entry_in_rodata : check (patch img 24 8 0x200000) = some (.entryNotExecutable 0x200000) := by
  decide +kernel

/-- Boundary: the text segment's last file byte is an accepted entry. -/
theorem entry_last_text_byte : check (patch img 24 8 (0x201540 + 0xbf5 - 1)) = none := by
  decide +kernel

end ConcreteChecks.NativeImage.ElfControls
