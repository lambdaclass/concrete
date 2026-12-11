import Concrete.NativeImage.Elf64
import ConcreteChecks.NativeImage.Fixtures

/-!
# ELF64 reader controls on the real slice-0 images (R-0754)

Every control evaluates the reader the checker uses (`Elf64.parseWith`) on one of three inputs: a
committed fixture image, the compiler's real output (`ConcreteChecks.NativeImage.Fixtures`, which
`scripts/checks/compiler/native_image_census.lean` checks against the image files; the images are
compared with a fresh build of the current tree by that script on a host that builds a census
target, and otherwise by each target's nix-package job, as `Concrete.NativeImage.Census` states);
such an image with header fields patched;
or, for the two reviewers' reproducers only (`claudeB1`, `agy1`), a synthetic header built from
field values (`ehdr`, `phdrRow`), not derived from any fixture's bytes. Some controls supply
another file size or profile. The positive controls carry the parse to any `ByteArray` holding
the image (`Accepts`, through `Elf64.parse_ok_of_get`). The kernel decides each parse
(`decide +kernel`); nothing is assumed. Images are `LEBytes` (one little-endian number), so the
kernel reads a byte with one big-number division instead of walking an array's list.

Positive controls: all eight images (both targets, both programs, both backends) are accepted for
their target, the four aarch64 images also for 16 and 64 KiB pages (they are linked for 64 KiB
pages), and for the accepted x86-64 `answer` LCB image the soundness lemmas give an executable
entry, W^X, the kernel's `AT_PHDR` and the header table's bytes in memory.

Negative controls other than the two reproducers patch a real image's header, or read it with
another profile or file size, and require the reader's exact verdict: the first refusal
`parseWith` reaches. A patch can change one field or several, in one row or across rows and
header fields read by different rules: `extraLoad` and `tls` rewrite a whole row, its type
included; `tls_duplicate` also changes row 0's type; `armSmallPages`, `arm_align_disagrees` and
the two overlap inputs move the text row and `e_entry` together. An exact first refusal does not
show that no later rule would also refuse the input; for the overlap controls
`overlap_isolated` checks that the later rules accept. The two reviewers'
`AT_PHDR` reproducers are replayed verbatim and refused.
-/

namespace ConcreteChecks.NativeImage.ElfControls

open Concrete.NativeImage.Elf64
open ConcreteChecks.NativeImage.Fixtures

/-- The reader accepts the file whose bytes are `image`. -/
def Accepts (p : Profile) (image : LEBytes) : Prop :=
  ∀ bytes : ByteArray, (∀ i, bytes.data[i]? = image.get i) →
    ∃ img, parse p bytes = .ok img ∧ img.bytes = bytes ∧ img.profile = p

theorem accepts {p : Profile} {image : LEBytes}
    (accepted : (parseWith p image.length (readLEFrom image.get)).isOk = true) : Accepts p image :=
  fun _ agree =>
    have ⟨h, ok, _⟩ := parse_ok_of_get (LEBytes.size_of_agree agree) (fun i _ => agree i) accepted
    ⟨⟨_, p, h⟩, ok, rfl, rfl⟩

/-! ## Positive controls: the eight committed images -/

theorem x86_64Linux_answer_lcb_accepted :
    Accepts x86_64Linux x86_64Linux_answer_lcb :=
  accepts (by decide +kernel)

theorem x86_64Linux_answer_llvm_accepted :
    Accepts x86_64Linux x86_64Linux_answer_llvm :=
  accepts (by decide +kernel)

theorem x86_64Linux_trap_lcb_accepted :
    Accepts x86_64Linux x86_64Linux_trap_lcb :=
  accepts (by decide +kernel)

theorem x86_64Linux_trap_llvm_accepted :
    Accepts x86_64Linux x86_64Linux_trap_llvm :=
  accepts (by decide +kernel)

theorem aarch64Linux_answer_lcb_accepted :
    Accepts aarch64Linux aarch64Linux_answer_lcb :=
  accepts (by decide +kernel)

theorem aarch64Linux_answer_llvm_accepted :
    Accepts aarch64Linux aarch64Linux_answer_llvm :=
  accepts (by decide +kernel)

theorem aarch64Linux_trap_lcb_accepted :
    Accepts aarch64Linux aarch64Linux_trap_lcb :=
  accepts (by decide +kernel)

theorem aarch64Linux_trap_llvm_accepted :
    Accepts aarch64Linux aarch64Linux_trap_llvm :=
  accepts (by decide +kernel)

/-- The reader accepts the four committed aarch64 images under the 16 and 64 KiB profiles too
(they are linked with 64 KiB alignment). -/
theorem aarch64_images_accepted_16k_64k :
    Accepts aarch64Linux16k aarch64Linux_answer_lcb ∧
    Accepts aarch64Linux64k aarch64Linux_answer_lcb ∧
    Accepts aarch64Linux16k aarch64Linux_answer_llvm ∧
    Accepts aarch64Linux64k aarch64Linux_answer_llvm ∧
    Accepts aarch64Linux16k aarch64Linux_trap_lcb ∧
    Accepts aarch64Linux64k aarch64Linux_trap_lcb ∧
    Accepts aarch64Linux16k aarch64Linux_trap_llvm ∧
    Accepts aarch64Linux64k aarch64Linux_trap_llvm :=
  ⟨accepts (by decide +kernel), accepts (by decide +kernel),
    accepts (by decide +kernel), accepts (by decide +kernel),
    accepts (by decide +kernel), accepts (by decide +kernel),
    accepts (by decide +kernel), accepts (by decide +kernel)⟩

/-- The soundness lemmas instantiated on a real image: the committed x86-64 `answer` LCB image's
entry is mapped executable, its segments are page-disjoint, no address is writable and executable,
its `AT_PHDR` is the kernel's, and the memory there holds the file's header table. -/
theorem x86_64Linux_answer_lcb_sound (bytes : ByteArray)
    (agree : ∀ i, bytes.data[i]? = x86_64Linux_answer_lcb.get i) :
    ∃ img, parse x86_64Linux bytes = .ok img ∧ img.executableAt img.entry = true ∧
      img.segments.Pairwise (fun a b => a.pageEnd img.page ≤ b.pageStart img.page) ∧
      (∀ addr, ¬(img.writableAt addr = true ∧ img.executableAt addr = true)) ∧
      img.headers.phdrAddress = linuxPhdrAddr img.headers.phoff img.segments ∧
      ∀ k, k < img.headers.phnum * 56 → ∃ hb : img.headers.phoff + k < bytes.size,
        img.byteAt (img.headers.phdrAddress + k) = some bytes[img.headers.phoff + k] := by
  obtain ⟨img, ok, hb, -⟩ := x86_64Linux_answer_lcb_accepted bytes agree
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
abbrev size := x86_64Linux_answer_lcb.length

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


/-- The rules `parseWith` applies after the overlap rule, evaluated with the reader's own functions
on `header`'s rows: the `PT_PHDR` and `PT_TLS` rows are single, an executable segment's file bytes
hold `e_entry`, the header table is mapped, the `PT_PHDR` row (if any) matches it, and every
`PT_TLS` row passes `tlsOk`. Since a control's verdict is the reader's first refusal, the rules
before the one it names accept; this checks the rules after the overlap rule for the overlap
controls. -/
def laterRulesAccept (header : LEBytes) (p : Profile) : Bool :=
  let field := readLEFrom header.get
  let phoff := field 32 8
  let phnum := field 56 2
  let rs := rows field phoff phnum
  let loads := rs.filterMap Phdr.load?
  match single? PT_PHDR rs, single? PT_TLS rs with
  | .ok phdrRow, .ok tls =>
    loads.any (fun s => s.executable && s.fileContains (field 24 8)) &&
      match headerTableAddress phoff (phnum * 56) loads with
      | some address => phdrRowOk phoff (phnum * 56) address phdrRow && tls.all (tlsOk p loads)
      | none => false
  | _, _ => false

/-- The x86-64 overlap control's input: the text row and `e_entry` moved down one page. -/
def overlapping : LEBytes := patch (patch img (row 2 + 16) 8 0x200540) 24 8 0x200540

/-! ### The controls as tables

Each control is a row: a header (a real image, patched, or a reviewer's synthetic reproducer),
the file size and profile the reader is given, and the exact verdict the reader must return
(`none`: accepted). One theorem per rule family decides its whole table with a flat
`List.all`, so the kernel walks the rows one after another and the file elaborates a handful of
kernel checks rather than one per row (Lean runs each `decide +kernel` theorem on its own thread,
with a 1 GiB stack reservation, and some 80 of them at once exceed a CI gate's 64 GiB address-space
cap, `scripts/checks/lib/limits.sh`). A row's `name` is only its label. -/

/-- A reader control: the reader, given `header`, `fileSize` and `profile`, returns `verdict`. -/
structure Control where
  name : String
  header : LEBytes
  fileSize : Nat := size
  profile : Profile := x86_64Linux
  verdict : Option Refusal

/-- The reader returns exactly the control's verdict. -/
def Control.holds (c : Control) : Bool := decide (check c.header c.fileSize c.profile = c.verdict)

/-! ### Profile and ELF header -/

def headerControls : List Control := [
  { name := "accepted_unpatched", header := img, verdict := none },
  -- agy round-1 reproducer A: a zero page size.
  { name := "zero_page_profile", header := img, profile := ⟨62, 0, 65536, 2 ^ 47 - 4096⟩,
    verdict := some .badProfile },
  -- agy round-1 reproducer B: a user limit past `2^64`.
  { name := "huge_limit_profile", header := img, profile := ⟨62, 4096, 65536, 2 ^ 65⟩,
    verdict := some .badProfile },
  { name := "first_page_mappable_profile", header := img, profile := ⟨62, 4096, 0, 2 ^ 47⟩,
    verdict := some .badProfile },
  { name := "bad_magic", header := patch img 0 1 0, verdict := some .badMagic },
  { name := "elf32", header := patch img 4 1 1, verdict := some .notElf64 },
  { name := "big_endian", header := patch img 5 1 2, verdict := some .notLittleEndian },
  { name := "shared_object", header := patch img 16 2 3, verdict := some (.notExecutable 3) },
  { name := "bad_phentsize", header := patch img 54 2 32, verdict := some .badHeaderSize },
  -- A precedence check: no program header table fits in a 63-byte file either, so the input
  -- also breaks the table bound; the size rule refuses first.
  { name := "truncated_file", header := img, fileSize := 63, verdict := some .truncated },
  { name := "table_outside_file", header := img, fileSize := 400,
    verdict := some .badProgramHeaderTable },
  -- `e_phnum` as `load_elf_phdrs` bounds it: 73 rows (4088 bytes) fit a 4 KiB page; 74 do not,
  -- and neither does `PN_XNUM` (`0xffff`), in a file large enough to hold them.
  { name := "phnum_page_bound", header := patch img 56 2 74, fileSize := 64 + 74 * 56,
    verdict := some .badProgramHeaderTable },
  { name := "phnum_pn_xnum", header := patch img 56 2 0xffff, fileSize := 64 + 0xffff * 56,
    verdict := some .badProgramHeaderTable },
  { name := "phnum_zero", header := patch img 56 2 0, verdict := some .badProgramHeaderTable },
  -- The 64 KiB arm64 profile allows a table up to 65536 bytes; 1171 rows exceed it.
  { name := "phnum_65536_bound", header := patch aarch64Linux_answer_lcb 56 2 1171,
    fileSize := 64 + 1171 * 56, profile := aarch64Linux64k,
    verdict := some .badProgramHeaderTable },
  -- Each target's images are refused under the other target's profile.
  { name := "aarch64_image_as_x86", header := aarch64Linux_answer_lcb,
    fileSize := aarch64Linux_answer_lcb.length, verdict := some (.wrongMachine 183) },
  { name := "x86_image_as_aarch64", header := img, profile := aarch64Linux,
    verdict := some (.wrongMachine 62) }]

theorem header_controls : headerControls.all Control.holds = true := by decide +kernel

/-! ### Segment rules -/

def segmentControls : List Control := [
  -- The text segment moved down one page now shares the read-only segment's page `0x200000`;
  -- `e_entry` moves with it, so the rules after the overlap rule accept (`overlap_isolated`).
  { name := "overlapping_segments", header := overlapping, verdict := some (.overlap 0 1) },
  { name := "writable_text", header := patch img (row 2 + 4) 4 7,
    verdict := some (.badSegment 2 .writableExecutable) },
  -- The last RW segment claims `0x2000` file bytes from offset `0x1140`, past the file's end.
  { name := "segment_outside_file",
    header := patch (patch img (row 4 + 32) 8 0x2000) (row 4 + 40) 8 0x2000,
    verdict := some (.badSegment 4 .outOfFile) },
  { name := "empty_segment", header := patch (patch img (row 1 + 32) 8 0) (row 1 + 40) 8 0,
    verdict := some (.badSegment 1 .empty) },
  { name := "file_exceeds_memory", header := patch img (row 3 + 32) 8 0xed0,
    verdict := some (.badSegment 3 .fileExceedsMemory) },
  -- The read-only segment moved to `0x1000`: below `vm.mmap_min_addr`.
  { name := "below_min_address", header := patch img (row 1 + 16) 8 0x1000,
    verdict := some (.badSegment 1 .belowMinAddress) },
  -- The last RW segment moved to the top page: it ends past `TASK_SIZE = 2^47 - 4096`.
  { name := "above_task_size", header := patch img (row 4 + 16) 8 (2 ^ 47 - 4096 + 0x140),
    verdict := some (.badSegment 4 .aboveUserLimit) },
  { name := "incongruent_offset", header := patch img (row 2 + 8) 8 0x541,
    verdict := some (.badSegment 2 .incongruent) },
  { name := "unknown_flags", header := patch img (row 1 + 4) 4 12,
    verdict := some (.badSegment 1 .unknownFlags) },
  { name := "unreadable_segment", header := patch img (row 2 + 4) 4 1,
    verdict := some (.badSegment 2 .unreadable) },
  -- The read-only segment given BSS: its memory bytes past the file are never writable.
  { name := "read_only_bss", header := patch img (row 1 + 40) 8 0x600,
    verdict := some (.badSegment 1 .readOnlyBss) },
  { name := "non_power_alignment", header := patch img (row 2 + 48) 8 0x3000,
    verdict := some (.badSegment 2 .badAlignment) }]

theorem segment_controls : segmentControls.all Control.holds = true := by decide +kernel

/-! ### Other headers and the entry point -/

def headerKindControls : List Control := [
  { name := "interpreter", header := patch img (row 6) 4 PT_INTERP,
    verdict := some (.dynamicLinking 6) },
  { name := "dynamic", header := patch img (row 6) 4 PT_DYNAMIC, verdict := some (.dynamicLinking 6) },
  { name := "no_stack_header", header := patch img (row 6) 4 PT_NULL,
    verdict := some .missingStackHeader },
  { name := "executable_stack", header := patch img (row 6 + 4) 4 7, verdict := some (.stackHeader 6) },
  { name := "duplicate_stack", header := patch (patch img (row 5) 4 PT_GNU_STACK) (row 5 + 4) 4 6,
    verdict := some (.duplicateHeader PT_GNU_STACK) },
  { name := "unknown_header", header := patch img (row 6) 4 0x60000000,
    verdict := some (.unsupportedHeader 6 0x60000000) },
  -- `PT_GNU_PROPERTY` is refused: the arm64 kernel would parse it and may map code with BTI.
  { name := "gnu_property", header := patch img (row 5) 4 PT_GNU_PROPERTY,
    verdict := some (.unsupportedHeader 5 PT_GNU_PROPERTY) },
  -- Entry one byte past the text segment's file bytes.
  { name := "entry_past_text", header := patch img 24 8 (0x201540 + 0xbf5),
    verdict := some (.entryNotExecutable (0x201540 + 0xbf5)) },
  -- Entry in the read-only, non-executable segment.
  { name := "entry_in_rodata", header := patch img 24 8 0x200000,
    verdict := some (.entryNotExecutable 0x200000) },
  -- Boundary: the text segment's last file byte is an accepted entry.
  { name := "entry_last_text_byte", header := patch img 24 8 (0x201540 + 0xbf5 - 1),
    verdict := none }]

theorem header_kind_controls : headerKindControls.all Control.holds = true := by decide +kernel

/-! ### `AT_PHDR` and the mapped header table -/

/-- The `PT_GNU_RELRO` row (row 5) turned into a read-only `PT_LOAD` of `filesz` file and memory
bytes from file offset 0 at `0x300000`. It is the last load whose file range contains `e_phoff`
(64) when `filesz > 64`, so `phdrLoad?` selects it. -/
def extraLoad (filesz : Nat) : LEBytes :=
  patch (patch (patch (patch (patch (patch (patch img (row 5) 4 PT_LOAD) (row 5 + 4) 4 4)
    (row 5 + 8) 8 0) (row 5 + 16) 8 0x300000) (row 5 + 32) 8 filesz) (row 5 + 40) 8 filesz)
    (row 5 + 48) 8 0x1000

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
table at 64..288); B `PT_LOAD` R at `0x300000` (file 0..100, contains `e_phoff` and only part of the table); C `PT_LOAD`
R+X at `0x401000`; `PT_GNU_STACK`. Linux's `AT_PHDR` is B's `0x300040`; round 1 accepted the image
with `0x200040`. -/
def claudeB1 : LEBytes :=
  ⟨phdrRow (phdrRow (phdrRow (phdrRow (ehdr 0x401000 4) 0 PT_LOAD 4 0 0x200000 0x200 0x200 0x1000)
    1 PT_LOAD 4 0 0x300000 100 100 0x1000) 2 PT_LOAD 5 0x1000 0x401000 0x100 0x100 0x1000)
    3 PT_GNU_STACK 6 0 0 0 0 0, 288⟩

/-- agy round-1 reproducer 1, verbatim: row 0 `PT_LOAD` R at `0x200000` (file 0..`0x200`), row 1
`PT_LOAD` R+X at `0x201000` (file 0..`0x80`, contains `e_phoff` and only part of the table), `PT_GNU_STACK`, `PT_NULL`,
entry `0x201000`, 512 bytes. -/
def agy1 : LEBytes :=
  ⟨phdrRow (phdrRow (phdrRow (ehdr 0x201000 4) 0 PT_LOAD 4 0 0x200000 0x200 0x200 0x1000)
    1 PT_LOAD 5 0 0x201000 0x80 0x80 0x1000) 2 PT_GNU_STACK 6 0 0 0 0 0, 288⟩

def phdrControls : List Control := [
  -- The kernel takes `AT_PHDR` from the **last** load whose file range contains `e_phoff`: with a
  -- second load holding the whole table, `AT_PHDR` is its copy at `0x300040`, so the real image's
  -- `PT_PHDR` (`0x200040`) no longer agrees (`phdr_last_load_accepted` below moves it).
  { name := "phdr_last_load_disagrees", header := extraLoad 0x200, verdict := some .badPhdrHeader },
  -- Claude round-1 reproducer B1 on the real image: the last load containing `e_phoff` holds file
  -- bytes 0..100, so only the first 36 bytes of the 392-byte table. The kernel's `AT_PHDR` points
  -- there, so the image is refused.
  { name := "phdr_last_load_partial", header := extraLoad 100,
    verdict := some .headerTableNotMapped },
  -- The read-only segment cut to `0x100` file bytes: it still contains `e_phoff`, so the kernel
  -- takes `AT_PHDR` from it, but it holds only part of the table.
  { name := "table_not_held", header := patch (patch img (row 1 + 32) 8 0x100) (row 1 + 40) 8 0x100,
    verdict := some .headerTableNotMapped },
  { name := "phdr_row_disagrees", header := patch img (row 0 + 16) 8 0x200041,
    verdict := some .badPhdrHeader },
  { name := "claude_b1_refused", header := claudeB1, fileSize := 0x1200,
    verdict := some .headerTableNotMapped },
  { name := "agy_1_refused", header := agy1, fileSize := 512, verdict := some .headerTableNotMapped }]

theorem phdr_controls : phdrControls.all Control.holds = true := by decide +kernel

/-- With `PT_PHDR` moved to the second load's copy at `0x300040` the image is accepted, with the
kernel's `AT_PHDR`. -/
theorem phdr_last_load_accepted :
    phdrAddress? (patch (extraLoad 0x200) (row 0 + 16) 8 0x300040) = some 0x300040 := by
  decide +kernel

/-! ### `PT_TLS` -/

/-- The `PT_GNU_RELRO` row turned into a `PT_TLS` row. The image's first RW load holds 8 file bytes
at `0x203138` (file `0x1138`). -/
def tls (offset vaddr filesz memsz align : Nat) : LEBytes :=
  patch (patch (patch (patch (patch (patch img (row 5) 4 PT_TLS) (row 5 + 8) 8 offset)
    (row 5 + 16) 8 vaddr) (row 5 + 32) 8 filesz) (row 5 + 40) 8 memsz) (row 5 + 48) 8 align

def tlsControls : List Control := [
  { name := "tls_accepted", header := tls 0x1138 0x203138 8 0x40 8, verdict := none },
  -- The image extends past the load's file bytes.
  { name := "tls_past_load", header := tls 0x1138 0x203138 9 0x40 8, verdict := some .badTls },
  -- The image's address and file offset disagree with the load's.
  { name := "tls_wrong_offset", header := tls 0x1130 0x203138 8 0x40 8, verdict := some .badTls },
  { name := "tls_misaligned", header := tls 0x113c 0x20313c 4 0x40 8, verdict := some .badTls },
  { name := "tls_non_power_alignment", header := tls 0x1138 0x203138 8 0x40 24,
    verdict := some .badTls },
  -- More file bytes than memory bytes: refused by the row check every metadata row passes.
  { name := "tls_file_exceeds_memory", header := tls 0x1138 0x203138 8 4 8,
    verdict := some (.metadataOutOfFile 5) },
  -- agy round-1 reproducer 3: `p_vaddr = 2^64 - 1`, `p_memsz = 2^64 - 1`, `p_align = 3`.
  { name := "tls_agy_3", header := tls 0 (2 ^ 64 - 1) 16 (2 ^ 64 - 1) 3, verdict := some .badTls },
  -- Sizes whose sum with the alignment passes `TASK_SIZE`.
  { name := "tls_overflow", header := tls 0x1138 0x203138 8 (2 ^ 47) 8, verdict := some .badTls },
  -- The `PT_PHDR` row turned into a second `PT_TLS` row.
  { name := "tls_duplicate", header := patch (tls 0x1138 0x203138 8 0x40 8) (row 0) 4 PT_TLS,
    verdict := some (.duplicateHeader PT_TLS) }]

theorem tls_controls : tlsControls.all Control.holds = true := by decide +kernel

/-! ### aarch64 and page sizes -/

/-- The aarch64 `answer` LCB image (freestanding): row 1 `PT_LOAD` R at `0x200000` (`0x158` bytes),
row 2 `PT_LOAD` R+X at `0x210158` (file offset `0x158`, `0x1e4` bytes), entry `0x210310` (the entry
object's `_start`, `0x1b8` into the text), alignment 64 KiB; row 4 is `PT_GNU_STACK`. -/
abbrev armImg := aarch64Linux_answer_lcb
abbrev armSize := aarch64Linux_answer_lcb.length

theorem arm_layout :
    phdrAt (readLEFrom armImg.get) (row 1) = ⟨PT_LOAD, 4, 0, 0x200000, 0x158, 0x158, 0x10000⟩ ∧
    phdrAt (readLEFrom armImg.get) (row 2) = ⟨PT_LOAD, 5, 0x158, 0x210158, 0x1e4, 0x1e4, 0x10000⟩ ∧
    phdrAt (readLEFrom armImg.get) (row 4) = ⟨PT_GNU_STACK, 6, 0, 0, 0, 0, 0⟩ ∧
    readLEFrom armImg.get 24 8 = 0x210310 := by
  decide +kernel

/-- Text moved to `0x201158` (entry with it, to `0x201310`) with 4 KiB alignment: congruent with its
file offset modulo 4 KiB but not modulo 16 or 64 KiB, so the reader accepts it under the 4 KiB
profile and refuses it as incongruent under the 16 and 64 KiB profiles (`armControls`). -/
def armSmallPages : LEBytes :=
  patch (patch (patch armImg (row 2 + 16) 8 0x201158) (row 2 + 48) 8 0x1000) 24 8 0x201310

/-- The aarch64 overlap control's input: the text row and `e_entry` moved down 64 KiB. -/
def armOverlapping : LEBytes :=
  patch (patch armImg (row 2 + 16) 8 0x200158) 24 8 0x200310

/-- **Only the overlap rule refuses the overlap inputs**: the reader's first refusal on each is the
overlap (`segment_controls`, `arm_controls`), so the rules before it accept, and the rules after it
accept by this check. Moving the text row alone, `e_entry` left in place, leaves the entry outside
every executable segment's file bytes, so the entry rule would refuse that input too. -/
theorem overlap_isolated :
    laterRulesAccept overlapping x86_64Linux = true ∧
    laterRulesAccept armOverlapping aarch64Linux = true ∧
    laterRulesAccept (patch img (row 2 + 16) 8 0x200540) x86_64Linux = false ∧
    laterRulesAccept (patch armImg (row 2 + 16) 8 0x200158) aarch64Linux = false := by
  decide +kernel

def armControls : List Control := [
  -- The text segment moved to `0x200158` (still congruent modulo 64 KiB) shares the read-only
  -- segment's page under every page size; `e_entry` moves with it, so the rules after the overlap
  -- rule accept (`overlap_isolated`).
  { name := "arm_overlap", header := armOverlapping, fileSize := armSize,
    profile := aarch64Linux, verdict := some (.overlap 0 1) },
  { name := "arm_small_pages_4k", header := armSmallPages, fileSize := armSize,
    profile := aarch64Linux, verdict := none },
  { name := "arm_small_pages_16k", header := armSmallPages, fileSize := armSize,
    profile := aarch64Linux16k, verdict := some (.badSegment 2 .incongruent) },
  { name := "arm_small_pages_64k", header := armSmallPages, fileSize := armSize,
    profile := aarch64Linux64k, verdict := some (.badSegment 2 .incongruent) },
  -- The 64 KiB-aligned image's 64 KiB `p_align` must agree with the offsets: a misaligned offset
  -- congruent modulo 4 KiB is refused by the alignment rule alone.
  { name := "arm_align_disagrees",
    header := patch (patch armImg (row 2 + 16) 8 0x201158) 24 8 0x201310, fileSize := armSize,
    profile := aarch64Linux, verdict := some (.badSegment 2 .badAlignment) },
  { name := "arm_writable_text", header := patch armImg (row 2 + 4) 4 7, fileSize := armSize,
    profile := aarch64Linux, verdict := some (.badSegment 2 .writableExecutable) },
  { name := "arm_entry_in_rodata", header := patch armImg 24 8 0x200000, fileSize := armSize,
    profile := aarch64Linux, verdict := some (.entryNotExecutable 0x200000) },
  { name := "arm_gnu_property", header := patch armImg (row 4) 4 PT_GNU_PROPERTY,
    fileSize := armSize, profile := aarch64Linux,
    verdict := some (.unsupportedHeader 4 PT_GNU_PROPERTY) }]

theorem arm_controls : armControls.all Control.holds = true := by decide +kernel

end ConcreteChecks.NativeImage.ElfControls
