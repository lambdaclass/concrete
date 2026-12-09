import Concrete.NativeImage.Elf64
import ConcreteChecks.NativeImage.Fixtures

/-!
# ELF64 reader controls on the real slice-0 images (R-0754)

Every control goes through the reader the checker uses (`Elf64.parseWith`, then
`Elf64.parse_ok_of_get` to the whole file) on the header prefix of a committed fixture image, the
compiler's real output (`ConcreteChecks.NativeImage.Fixtures`, which
`scripts/checks/compiler/native_image_census.lean` checks against the image files, which in turn
are checked against a fresh build of the current tree). The kernel decides each parse
(`decide +kernel`); nothing is assumed. Prefixes are `LEBytes` (one little-endian number), so the
kernel reads a byte with one big-number division instead of walking an array's list.

Positive controls: all eight images (both targets, both programs, both backends) are accepted for
their target, the four aarch64 images also for 16 and 64 KiB pages (they are linked for 64 KiB
pages), and for the accepted x86-64 `answer` LCB image the soundness lemmas give an executable
entry, W^X, the kernel's `AT_PHDR` and the header table's bytes in memory.

Negative controls each change one field of a real image's header (or read it with another
profile, or claim another file size) and require the exact refusal of that field's rule, so each
fails only because of the obligation it targets. The two reviewers' `AT_PHDR` reproducers are
replayed verbatim and refused.
-/

namespace ConcreteChecks.NativeImage.ElfControls

open Concrete.NativeImage.Elf64
open ConcreteChecks.NativeImage.Fixtures

/-- The reader accepts every file of `size` bytes that starts with `header`. -/
def Accepts (p : Profile) (header : LEBytes) (size : Nat) : Prop :=
  ∀ bytes : ByteArray, bytes.size = size →
    (∀ i, i < header.length → bytes.data[i]? = header.get i) →
    ∃ img, parse p bytes = .ok img ∧ img.bytes = bytes ∧ img.profile = p

theorem accepts {p : Profile} {header : LEBytes} {size : Nat}
    (hlen : max 64 (readLEFrom header.get 32 8 + readLEFrom header.get 56 2 * 56) ≤ header.length)
    (accepted : (parseWith p size (readLEFrom header.get)).isOk = true) : Accepts p header size :=
  fun _ hsize agree =>
    have ⟨h, ok, _⟩ := parse_ok_of_get hsize (fun i hi => agree i (by omega)) accepted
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

/-- The aarch64 images are linked for 64 KiB pages, so 16 and 64 KiB kernels accept them too. -/
theorem aarch64_images_accepted_16k_64k :
    Accepts aarch64Linux16k aarch64Linux_answer_lcb aarch64Linux_answer_lcbSize ∧
    Accepts aarch64Linux64k aarch64Linux_answer_lcb aarch64Linux_answer_lcbSize ∧
    Accepts aarch64Linux16k aarch64Linux_answer_llvm aarch64Linux_answer_llvmSize ∧
    Accepts aarch64Linux64k aarch64Linux_answer_llvm aarch64Linux_answer_llvmSize ∧
    Accepts aarch64Linux16k aarch64Linux_trap_lcb aarch64Linux_trap_lcbSize ∧
    Accepts aarch64Linux64k aarch64Linux_trap_lcb aarch64Linux_trap_lcbSize ∧
    Accepts aarch64Linux16k aarch64Linux_trap_llvm aarch64Linux_trap_llvmSize ∧
    Accepts aarch64Linux64k aarch64Linux_trap_llvm aarch64Linux_trap_llvmSize :=
  ⟨accepts (by decide +kernel) (by decide +kernel), accepts (by decide +kernel) (by decide +kernel),
    accepts (by decide +kernel) (by decide +kernel), accepts (by decide +kernel) (by decide +kernel),
    accepts (by decide +kernel) (by decide +kernel), accepts (by decide +kernel) (by decide +kernel),
    accepts (by decide +kernel) (by decide +kernel), accepts (by decide +kernel) (by decide +kernel)⟩

/-- The soundness lemmas instantiated on a real image: the committed x86-64 `answer` LCB image's
entry is mapped executable, its segments are page-disjoint, no address is writable and executable,
its `AT_PHDR` is the kernel's, and the memory there holds the file's header table. -/
theorem x86_64Linux_answer_lcb_sound (bytes : ByteArray)
    (hsize : bytes.size = x86_64Linux_answer_lcbSize)
    (agree : ∀ i, i < x86_64Linux_answer_lcb.length →
      bytes.data[i]? = x86_64Linux_answer_lcb.get i) :
    ∃ img, parse x86_64Linux bytes = .ok img ∧ img.executableAt img.entry = true ∧
      img.segments.Pairwise (fun a b => a.pageEnd img.page ≤ b.pageStart img.page) ∧
      (∀ addr, ¬(img.writableAt addr = true ∧ img.executableAt addr = true)) ∧
      img.headers.phdrAddress = linuxPhdrAddr img.headers.phoff img.segments ∧
      ∀ k, k < img.headers.phnum * 56 → ∃ hb : img.headers.phoff + k < bytes.size,
        img.byteAt (img.headers.phdrAddress + k) = some bytes[img.headers.phoff + k] := by
  obtain ⟨img, ok, hb, -⟩ := x86_64Linux_answer_lcb_accepted bytes hsize agree
  subst hb
  exact ⟨img, ok, entry_executable ok, parse_pairwise_disjoint ok, wxorx ok, parse_phdrAddress ok,
    fun k hk => (parse_phdr_bytes ok hk).elim fun hb h => ⟨hb, h.1⟩⟩

/-! ## Negative controls -/

/-- Write `v` little-endian into the `n` bytes at `off`. -/
def patch (b : LEBytes) (off n v : Nat) : LEBytes :=
  ⟨b.value - b.value / 256 ^ off % 256 ^ n * 256 ^ off + v % 256 ^ n * 256 ^ off, b.length⟩

def refusal {α : Type} : Except Refusal α → Option Refusal
  | .error e => some e
  | .ok _ => none

/-- The image under test: x86-64 `answer`, LCB backend. Its program headers are, by row:
0 `PT_PHDR`, 1 `PT_LOAD` R at `0x200000` (file offset 0, `0x534` bytes), 2 `PT_LOAD` R+X at
`0x201540` (file offset `0x540`, `0xbf5` bytes), 3 `PT_LOAD` RW at `0x203138` (file offset
`0x1138`, 8 file bytes, `0xec8` memory bytes), 4 `PT_LOAD` RW at `0x204140`, 5 `PT_GNU_RELRO`,
6 `PT_GNU_STACK`. Row `i` starts at byte `64 + 56 * i`; within a row, `p_type` is at 0, `p_flags`
at 4, `p_offset` at 8, `p_vaddr` at 16, `p_filesz` at 32, `p_memsz` at 40, `p_align` at 48. -/
abbrev img := x86_64Linux_answer_lcb
abbrev size := x86_64Linux_answer_lcbSize

def row (i : Nat) : Nat := 64 + 56 * i

def check (header : LEBytes) (n : Nat := size) (p : Profile := x86_64Linux) : Option Refusal :=
  refusal (parseWith p n (readLEFrom header.get))

def phdrAddress? (header : LEBytes) (n : Nat := size) (p : Profile := x86_64Linux) : Option Nat :=
  (parseWith p n (readLEFrom header.get)).toOption.map (·.phdrAddress)

/-- The control image's rows are as the comment above says, so each patch below hits the field it
names. -/
theorem layout :
    (rows (readLEFrom img.get) 64 7).map (·.type) = [PT_PHDR, PT_LOAD, PT_LOAD, PT_LOAD, PT_LOAD,
      PT_GNU_RELRO, PT_GNU_STACK] ∧
    phdrAt (readLEFrom img.get) (row 1) = ⟨PT_LOAD, 4, 0, 0x200000, 0x534, 0x534, 0x1000⟩ ∧
    phdrAt (readLEFrom img.get) (row 2) = ⟨PT_LOAD, 5, 0x540, 0x201540, 0xbf5, 0xbf5, 0x1000⟩ ∧
    phdrAt (readLEFrom img.get) (row 3) = ⟨PT_LOAD, 6, 0x1138, 0x203138, 8, 0xec8, 0x1000⟩ ∧
    readLEFrom img.get 24 8 = 0x201540 ∧ phdrAddress? img = some 0x200040 := by
  decide +kernel

theorem accepted_unpatched : check img = none := by decide +kernel

/-! ### Profile and ELF header -/

/-- agy round-1 reproducer A: a zero page size. -/
theorem zero_page_profile : check img size ⟨62, 0, 65536, 2 ^ 47 - 4096⟩ = some .badProfile := by
  decide +kernel
/-- agy round-1 reproducer B: a user limit past `2^64`. -/
theorem huge_limit_profile : check img size ⟨62, 4096, 65536, 2 ^ 65⟩ = some .badProfile := by
  decide +kernel
theorem first_page_mappable_profile : check img size ⟨62, 4096, 0, 2 ^ 47⟩ = some .badProfile := by
  decide +kernel

theorem bad_magic : check (patch img 0 1 0) = some .badMagic := by decide +kernel
theorem elf32 : check (patch img 4 1 1) = some .notElf64 := by decide +kernel
theorem big_endian : check (patch img 5 1 2) = some .notLittleEndian := by decide +kernel
theorem shared_object : check (patch img 16 2 3) = some (.notExecutable 3) := by decide +kernel
theorem bad_phentsize : check (patch img 54 2 32) = some .badHeaderSize := by decide +kernel
theorem truncated_file : check img 63 = some .truncated := by decide +kernel
theorem table_outside_file : check img 400 = some .badProgramHeaderTable := by decide +kernel

/-- `e_phnum` as `load_elf_phdrs` bounds it: 73 rows (4088 bytes) fit a 4 KiB page; 74 do not, and
neither does `PN_XNUM` (`0xffff`), in a file large enough to hold them. -/
theorem phnum_page_bound : check (patch img 56 2 74) (64 + 74 * 56) = some .badProgramHeaderTable := by
  decide +kernel
theorem phnum_pn_xnum : check (patch img 56 2 0xffff) (64 + 0xffff * 56) =
    some .badProgramHeaderTable := by decide +kernel
theorem phnum_zero : check (patch img 56 2 0) = some .badProgramHeaderTable := by decide +kernel
/-- The 64 KiB arm64 profile allows a table up to 65536 bytes; 1171 rows exceed it. -/
theorem phnum_65536_bound :
    check (patch aarch64Linux_answer_lcb 56 2 1171) (64 + 1171 * 56) aarch64Linux64k =
      some .badProgramHeaderTable := by decide +kernel

/-- Each target's images are refused under the other target's profile. -/
theorem aarch64_image_as_x86 :
    check aarch64Linux_answer_lcb aarch64Linux_answer_lcbSize = some (.wrongMachine 183) := by
  decide +kernel
theorem x86_image_as_aarch64 : check img size aarch64Linux = some (.wrongMachine 62) := by
  decide +kernel

/-! ### Segment rules -/

/-- The text segment moved down one page now shares the read-only segment's page `0x200000`
(still congruent and aligned, so only the overlap rule refuses it). -/
theorem overlapping_segments : check (patch img (row 2 + 16) 8 0x200540) = some (.overlap 0 1) := by
  decide +kernel

theorem writable_text : check (patch img (row 2 + 4) 4 7) =
    some (.badSegment 2 .writableExecutable) := by decide +kernel

/-- The last RW segment claims `0x2000` file bytes from offset `0x1140`, past the file's end. -/
theorem segment_outside_file :
    check (patch (patch img (row 4 + 32) 8 0x2000) (row 4 + 40) 8 0x2000) =
      some (.badSegment 4 .outOfFile) := by decide +kernel

theorem empty_segment : check (patch (patch img (row 1 + 32) 8 0) (row 1 + 40) 8 0) =
    some (.badSegment 1 .empty) := by decide +kernel
theorem file_exceeds_memory : check (patch img (row 3 + 32) 8 0xed0) =
    some (.badSegment 3 .fileExceedsMemory) := by decide +kernel
/-- The read-only segment moved to `0x1000`: below `vm.mmap_min_addr`. -/
theorem below_min_address : check (patch img (row 1 + 16) 8 0x1000) =
    some (.badSegment 1 .belowMinAddress) := by decide +kernel
/-- The last RW segment moved to the top page: it ends past `TASK_SIZE = 2^47 - 4096`. -/
theorem above_task_size : check (patch img (row 4 + 16) 8 (2 ^ 47 - 4096 + 0x140)) =
    some (.badSegment 4 .aboveUserLimit) := by decide +kernel
theorem incongruent_offset : check (patch img (row 2 + 8) 8 0x541) =
    some (.badSegment 2 .incongruent) := by decide +kernel
theorem unknown_flags : check (patch img (row 1 + 4) 4 12) = some (.badSegment 1 .unknownFlags) := by
  decide +kernel
theorem unreadable_segment : check (patch img (row 2 + 4) 4 1) = some (.badSegment 2 .unreadable) := by
  decide +kernel
/-- The read-only segment given BSS: its memory bytes past the file are never writable. -/
theorem read_only_bss : check (patch img (row 1 + 40) 8 0x600) = some (.badSegment 1 .readOnlyBss) := by
  decide +kernel
theorem non_power_alignment : check (patch img (row 2 + 48) 8 0x3000) =
    some (.badSegment 2 .badAlignment) := by decide +kernel

/-! ### Other headers -/

theorem interpreter : check (patch img (row 6) 4 PT_INTERP) = some (.dynamicLinking 6) := by
  decide +kernel
theorem dynamic : check (patch img (row 6) 4 PT_DYNAMIC) = some (.dynamicLinking 6) := by
  decide +kernel
theorem no_stack_header : check (patch img (row 6) 4 PT_NULL) = some .missingStackHeader := by
  decide +kernel
theorem executable_stack : check (patch img (row 6 + 4) 4 7) = some (.stackHeader 6) := by
  decide +kernel
theorem duplicate_stack : check (patch (patch img (row 5) 4 PT_GNU_STACK) (row 5 + 4) 4 6) =
    some (.duplicateHeader PT_GNU_STACK) := by decide +kernel
theorem unknown_header : check (patch img (row 6) 4 0x60000000) =
    some (.unsupportedHeader 6 0x60000000) := by decide +kernel
/-- `PT_GNU_PROPERTY` is refused: the arm64 kernel would parse it and may map code with BTI. -/
theorem gnu_property : check (patch img (row 5) 4 PT_GNU_PROPERTY) =
    some (.unsupportedHeader 5 PT_GNU_PROPERTY) := by decide +kernel

/-! ### Entry point -/

/-- Entry one byte past the text segment's file bytes. -/
theorem entry_past_text : check (patch img 24 8 (0x201540 + 0xbf5)) =
    some (.entryNotExecutable (0x201540 + 0xbf5)) := by decide +kernel

/-- Entry in the read-only, non-executable segment. -/
theorem entry_in_rodata : check (patch img 24 8 0x200000) = some (.entryNotExecutable 0x200000) := by
  decide +kernel

/-- Boundary: the text segment's last file byte is an accepted entry. -/
theorem entry_last_text_byte : check (patch img 24 8 (0x201540 + 0xbf5 - 1)) = none := by
  decide +kernel

/-! ### `AT_PHDR` and the mapped header table -/

/-- A row that is not the `PT_LOAD` holding the table: the `PT_GNU_RELRO` row turned into a
read-only load at `0x300000` from file offset 0, holding `filesz` file bytes. -/
def extraLoad (filesz : Nat) : LEBytes :=
  patch (patch (patch (patch (patch (patch (patch img (row 5) 4 PT_LOAD) (row 5 + 4) 4 4)
    (row 5 + 8) 8 0) (row 5 + 16) 8 0x300000) (row 5 + 32) 8 filesz) (row 5 + 40) 8 filesz)
    (row 5 + 48) 8 0x1000

/-- The kernel takes `AT_PHDR` from the **last** load whose file range contains `e_phoff`: with a
second load holding the whole table, `AT_PHDR` is its copy at `0x300040`, so the real image's
`PT_PHDR` (`0x200040`) no longer agrees... -/
theorem phdr_last_load_disagrees : check (extraLoad 0x200) = some .badPhdrHeader := by decide +kernel

/-- ...and with `PT_PHDR` moved to `0x300040` the image is accepted, with the kernel's `AT_PHDR`. -/
theorem phdr_last_load_accepted :
    phdrAddress? (patch (extraLoad 0x200) (row 0 + 16) 8 0x300040) = some 0x300040 := by
  decide +kernel

/-- Claude round-1 reproducer B1 on the real image: the last load containing `e_phoff` holds only
100 bytes of the 392-byte table. The kernel's `AT_PHDR` points there, so the image is refused. -/
theorem phdr_last_load_partial : check (extraLoad 100) = some .headerTableNotMapped := by
  decide +kernel

/-- The read-only segment cut to `0x100` file bytes: it still contains `e_phoff`, so the kernel
takes `AT_PHDR` from it, but it holds only part of the table. -/
theorem table_not_held : check (patch (patch img (row 1 + 32) 8 0x100) (row 1 + 40) 8 0x100) =
    some .headerTableNotMapped := by decide +kernel

theorem phdr_row_disagrees : check (patch img (row 0 + 16) 8 0x200041) = some .badPhdrHeader := by
  decide +kernel

/-- A synthetic header, built field by field (little-endian `v` in `n` bytes at `off`). -/
def put (acc : Nat) (off n v : Nat) : Nat := acc + v % 256 ^ n * 256 ^ off

/-- An x86-64 `ET_EXEC` header with `e_phoff = 64`, `phnum` rows and entry `entry`. -/
def ehdr (entry phnum : Nat) : Nat :=
  put (put (put (put (put (put (put (put (put (put (put (put 0 0 4 0x464c457f) 4 1 2) 5 1 1) 6 1 1)
    16 2 2) 18 2 62) 20 4 1) 24 8 entry) 32 8 64) 52 2 64) 54 2 56) 56 2 phnum

/-- Row `i` of a synthetic table. -/
def phdrRow (acc i type flags offset vaddr filesz memsz align : Nat) : Nat :=
  put (put (put (put (put (put (put acc (row i) 4 type) (row i + 4) 4 flags) (row i + 8) 8 offset)
    (row i + 16) 8 vaddr) (row i + 32) 8 filesz) (row i + 40) 8 memsz) (row i + 48) 8 align

/-- Claude round-1 reproducer B1, verbatim: A `PT_LOAD` R at `0x200000` (file 0..`0x200`, holds the
table at 64..288); B `PT_LOAD` R at `0x300000` (file 0..100, contains `e_phoff` only); C `PT_LOAD`
R+X at `0x401000`; `PT_GNU_STACK`. Linux's `AT_PHDR` is B's `0x300040`; round 1 accepted the image
with `0x200040`. -/
def claudeB1 : LEBytes :=
  ⟨phdrRow (phdrRow (phdrRow (phdrRow (ehdr 0x401000 4) 0 PT_LOAD 4 0 0x200000 0x200 0x200 0x1000)
    1 PT_LOAD 4 0 0x300000 100 100 0x1000) 2 PT_LOAD 5 0x1000 0x401000 0x100 0x100 0x1000)
    3 PT_GNU_STACK 6 0 0 0 0 0, 288⟩

theorem claude_b1_refused : check claudeB1 0x1200 = some .headerTableNotMapped := by decide +kernel

/-- agy round-1 reproducer 1, verbatim: row 0 `PT_LOAD` R at `0x200000` (file 0..`0x200`), row 1
`PT_LOAD` R+X at `0x201000` (file 0..`0x80`, contains `e_phoff` only), `PT_GNU_STACK`, `PT_NULL`,
entry `0x201000`, 512 bytes. -/
def agy1 : LEBytes :=
  ⟨phdrRow (phdrRow (phdrRow (ehdr 0x201000 4) 0 PT_LOAD 4 0 0x200000 0x200 0x200 0x1000)
    1 PT_LOAD 5 0 0x201000 0x80 0x80 0x1000) 2 PT_GNU_STACK 6 0 0 0 0 0, 288⟩

theorem agy_1_refused : check agy1 512 = some .headerTableNotMapped := by decide +kernel

/-! ### `PT_TLS` -/

/-- The `PT_GNU_RELRO` row turned into a `PT_TLS` row. The image's first RW load holds 8 file bytes
at `0x203138` (file `0x1138`). -/
def tls (offset vaddr filesz memsz align : Nat) : LEBytes :=
  patch (patch (patch (patch (patch (patch img (row 5) 4 PT_TLS) (row 5 + 8) 8 offset)
    (row 5 + 16) 8 vaddr) (row 5 + 32) 8 filesz) (row 5 + 40) 8 memsz) (row 5 + 48) 8 align

theorem tls_accepted : check (tls 0x1138 0x203138 8 0x40 8) = none := by decide +kernel
/-- The image extends past the load's file bytes. -/
theorem tls_past_load : check (tls 0x1138 0x203138 9 0x40 8) = some .badTls := by decide +kernel
/-- The image's address and file offset disagree with the load's. -/
theorem tls_wrong_offset : check (tls 0x1130 0x203138 8 0x40 8) = some .badTls := by decide +kernel
theorem tls_misaligned : check (tls 0x113c 0x20313c 4 0x40 8) = some .badTls := by decide +kernel
theorem tls_non_power_alignment : check (tls 0x1138 0x203138 8 0x40 24) = some .badTls := by
  decide +kernel
/-- More file bytes than memory bytes: refused by the row check every metadata row passes. -/
theorem tls_file_exceeds_memory : check (tls 0x1138 0x203138 8 4 8) = some (.metadataOutOfFile 5) := by
  decide +kernel
/-- agy round-1 reproducer 3: `p_vaddr = 2^64 - 1`, `p_memsz = 2^64 - 1`, `p_align = 3`. -/
theorem tls_agy_3 : check (tls 0 (2 ^ 64 - 1) 16 (2 ^ 64 - 1) 3) = some .badTls := by decide +kernel
/-- Sizes whose sum with the alignment passes `TASK_SIZE`. -/
theorem tls_overflow : check (tls 0x1138 0x203138 8 (2 ^ 47) 8) = some .badTls := by decide +kernel
/-- The `PT_PHDR` row turned into a second `PT_TLS` row. -/
theorem tls_duplicate : check (patch (tls 0x1138 0x203138 8 0x40 8) (row 0) 4 PT_TLS) =
    some (.duplicateHeader PT_TLS) := by decide +kernel

/-! ### aarch64 and page sizes -/

/-- The aarch64 `answer` LCB image: row 1 `PT_LOAD` R at `0x200000` (`0x5e8` bytes), row 2
`PT_LOAD` R+X at `0x2105f0` (file offset `0x5f0`), entry `0x2105f0`, alignment 64 KiB. -/
abbrev armImg := aarch64Linux_answer_lcb
abbrev armSize := aarch64Linux_answer_lcbSize

theorem arm_layout :
    phdrAt (readLEFrom armImg.get) (row 1) = ⟨PT_LOAD, 4, 0, 0x200000, 0x5e8, 0x5e8, 0x10000⟩ ∧
    phdrAt (readLEFrom armImg.get) (row 2) = ⟨PT_LOAD, 5, 0x5f0, 0x2105f0, 0x10d4, 0x10d4, 0x10000⟩ ∧
    readLEFrom armImg.get 24 8 = 0x2105f0 := by
  decide +kernel

/-- The text segment moved to `0x2005f0` (still congruent modulo 64 KiB) shares the read-only
segment's page under every page size. -/
theorem arm_overlap : check (patch armImg (row 2 + 16) 8 0x2005f0) armSize aarch64Linux =
    some (.overlap 0 1) := by decide +kernel

/-- Text (and entry) moved to `0x2015f0` with 4 KiB alignment: congruent with its file offset
modulo 4 KiB, so a 4 KiB kernel accepts it, but not modulo 16 or 64 KiB, which refuse it. -/
def armSmallPages : LEBytes :=
  patch (patch (patch armImg (row 2 + 16) 8 0x2015f0) (row 2 + 48) 8 0x1000) 24 8 0x2015f0

theorem arm_small_pages_4k : check armSmallPages armSize aarch64Linux = none := by decide +kernel
theorem arm_small_pages_16k : check armSmallPages armSize aarch64Linux16k =
    some (.badSegment 2 .incongruent) := by decide +kernel
theorem arm_small_pages_64k : check armSmallPages armSize aarch64Linux64k =
    some (.badSegment 2 .incongruent) := by decide +kernel

/-- The 64 KiB-aligned image's 64 KiB `p_align` must agree with the offsets: a misaligned offset
congruent modulo 4 KiB is refused by the alignment rule alone. -/
theorem arm_align_disagrees : check (patch (patch armImg (row 2 + 16) 8 0x2015f0) 24 8 0x2015f0)
    armSize aarch64Linux = some (.badSegment 2 .badAlignment) := by decide +kernel

theorem arm_writable_text : check (patch armImg (row 2 + 4) 4 7) armSize aarch64Linux =
    some (.badSegment 2 .writableExecutable) := by decide +kernel

theorem arm_entry_in_rodata : check (patch armImg 24 8 0x200000) armSize aarch64Linux =
    some (.entryNotExecutable 0x200000) := by decide +kernel

theorem arm_gnu_property : check (patch armImg (row 5) 4 PT_GNU_PROPERTY) armSize aarch64Linux =
    some (.unsupportedHeader 5 PT_GNU_PROPERTY) := by decide +kernel

end ConcreteChecks.NativeImage.ElfControls
