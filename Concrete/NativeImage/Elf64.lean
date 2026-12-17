/-
Portions of this file are adapted from NoCompiler (https://github.com/h5i-dev/NoCompiler), commit
3b788e97279253f0fe925c74255aa281d9b0831c, file lean/NoCompiler/Deployment/ELF.lean, licensed under
the Apache License, Version 2.0 (see LICENSE and NOTICE). Modified by the Concrete authors: the
reader is target-independent (profile parameter, checked by the reader, no RV64 imports, no fixed
instruction width at the entry), refusals are typed, PT_LOAD segments must be page-disjoint and
above the profile's lowest mappable address, PT_TLS is validated and recorded, PT_GNU_PROPERTY is
refused, the remaining ELF64 header fields are checked, and the soundness lemmas below are new.
-/

/-!
# ELF64 little-endian reader for static Linux executables (R-0754)

The final-image checker reads the published executable itself. This module turns its bytes into
the section-free view a Linux loader maps: the program headers, the `PT_LOAD` segments, the entry
point, the `AT_PHDR` address and the loaded memory image. Sections, symbols and relocations are
never read. Everything here is pure, total and structurally recursive; flag and alignment tests use
division, remainder and powers of two, never `Nat.testBit` or `&&&` (whose definitions go through
`Nat.bitwise` and well-founded recursion), and every `match` the parse runs lists all constructors
(Lean compiles a fallback arm to a guard on `Nat.hasNotBit`, which is `Nat.land`). So the
definitions of a parse and of the loaded image (`parseWith`, `parse`, `LEBytes.get`,
`Image.byteAt`, `Image.fetch`) reach no well-founded recursion, and any kernel can replay a parse.

## The modeled loader

Linux v6.12, `fs/binfmt_elf.c`, `load_elf_binary` and `load_elf_phdrs`, for an `ET_EXEC` image
without `PT_INTERP`; line numbers below are that file's at tag `v6.12`. The profile fixes the
architecture's parameters: `elf_check_arch` (`e_machine`), `ELF_MIN_ALIGN` (the page size),
`TASK_SIZE` (the user limit) and `vm.mmap_min_addr` (the lowest mappable address).

Accepted images, under a profile satisfying `Profile.WellFormed` (`checkHeader` refuses any image
under another with `.badProfile`): at least 64 bytes, the ELF magic, ELF64, little-endian,
`e_ident[EI_VERSION] = 1`, `ET_EXEC`, the profile's `e_machine`, `e_version = 1`,
`e_ehsize = 64` and `e_phentsize = 56`, a program-header table inside the file whose size
`56 * e_phnum` is nonzero and at most `min 65536 ELF_MIN_ALIGN` (`load_elf_phdrs`, lines
517-524), starting at or after offset 64 (`checkHeader`, in that order). Program headers: at least one `PT_LOAD`, each satisfying `Segment.Valid`
(nonempty in memory, `p_filesz ≤ p_memsz`, file bytes inside the file, `p_flags` below 8, readable,
writable if it has BSS, never writable and executable at once, `p_vaddr ≡ p_offset` modulo the
page size, `alignOk` for `p_align`, mapped at or above the lowest mappable address and ending at or
below `TASK_SIZE`, lines 1205-1207), in ascending order and page-disjoint (no two share a page);
`PT_GNU_STACK` exactly once and read-write; `PT_PHDR` at most once, agreeing with the mapped header
table; `PT_TLS` at most once, satisfying `tlsOk`; `PT_PHDR`, `PT_TLS`, `PT_NOTE`, `PT_GNU_EH_FRAME`
and `PT_GNU_RELRO` rows satisfying `metadataInFile` (inside the file, `p_filesz ≤ p_memsz`);
`PT_NULL` rows, which are ignored. Any other header refuses the image, in particular `PT_INTERP`, `PT_DYNAMIC` and `PT_GNU_PROPERTY` (on arm64 the
kernel parses that note and may map code with BTI, lines 979-981; the reader does not model it).
The entry point lies in the file-backed bytes of an executable segment; its alignment and decoding
belong to the target's ISA.

`AT_PHDR` is computed exactly as the kernel does (lines 1187-1192): the last `PT_LOAD`, in file
order, whose file range contains `e_phoff`, plus the distance of `e_phoff` into it
(`linuxPhdrAddr`). The reader then requires that load's file bytes to hold the whole table, so the
memory at `AT_PHDR` holds the table the reader parsed (`parse_phdr_bytes`).

The loaded image follows the v6.12 `elf_load` page rules NoCompiler's loader model encodes: a
segment maps whole pages (`Segment.loadedByte`). For a segment with file bytes (`p_filesz ≠ 0`),
a byte of its pages reads the file at the corresponding offset (`p_offset` minus the distance of
`p_vaddr` into its page, plus the distance from the first page's start), or zero where the file
has no byte at that offset; this covers the first page before `p_vaddr` and, without BSS, the last
page after the segment. With BSS, every byte at or past the end of the file-backed bytes reads
zero. A segment without file bytes reads zero on every page it maps. Because segments are page-disjoint, the order in which a loader
maps them does not matter (`segmentAt_eq_some_iff`).

## Where the reader and the kernel still differ

The reader refuses images the kernel runs: other `e_ident` checks (the kernel checks only the
magic), `e_version` and `e_ehsize` (unchecked), `e_phoff` below 64 (the kernel reads the table from
any offset, even inside the ELF header; the reader requires it past the header), `ET_DYN`,
interpreters, `PT_GNU_PROPERTY`, unknown header types, a missing `PT_GNU_STACK` (the kernel then
uses the architecture's default stack permissions) or an executable stack, a second
`PT_GNU_STACK`, `PT_PHDR` or `PT_TLS` row, a `PT_PHDR` row that
disagrees with `AT_PHDR` and a `PT_TLS` row that breaks `tlsOk` (the kernel reads neither), a
metadata row outside the file or with `p_filesz > p_memsz`, `p_flags` bits other than R, W and X (the kernel ignores them),
empty loads, overlapping or page-sharing or out-of-order loads, writable-and-executable or
unreadable or read-only-BSS loads, a `p_align` other than 0, 1 or a power of two, or
`p_vaddr ≢ p_offset (mod p_align)`, a header table not held whole by one load, and an entry outside
the executable file bytes.

The reader accepts images a particular kernel can still refuse or load differently. These are the
remaining cases, each a property of the kernel's configuration or run-time state rather than of
the file:
- `vm.mmap_min_addr` set above the profile's `minAddress` (65536) refuses low segments.
- `TASK_SIZE` below the profile's `userLimit`: x86-64 with 4-level paging is `2^47 - 4096`
  (`task_size_max`, arch/x86/include/asm/page_64_types.h:61); 5-level paging only raises it.
  arm64 is `2^vabits_actual`: the profiles assume a kernel built with `VA_BITS ≥ 48` (the v6.12
  default is 52, and `vabits_actual` is 48 on hardware without LVA); kernels configured for 36,
  39, 42 or 47 bits refuse segments above that.
- The stack is mapped before the segments (`setup_arg_pages`, line 1014) at a randomized
  `STACK_TOP`, below `TASK_SIZE`. A first `PT_LOAD` that overlaps it is refused
  (`MAP_FIXED_NOREPLACE`, line 1058); a later one replaces those stack pages (`MAP_FIXED`, line
  1048). The entry-state model (`LinuxEntry.Admissible.aboveSegments`) admits only launches whose
  stack lies above every segment's `pageEnd`.
- Mapping can fail for lack of memory or address space (`elf_load`, `vm_brk_flags`).
- On arm64, a kernel with 16 or 64 KiB pages is a separate profile (`aarch64Linux16k`,
  `aarch64Linux64k`); an image accepted for 4 KiB pages can be refused there (incongruent offsets,
  shared pages).
-/

namespace Concrete.NativeImage.Elf64

/-! ## Little-endian fields -/

/-- `n` little-endian bytes at `offset` through a byte accessor (missing bytes read as 0; the
parser only reads ranges it has checked are in the file). -/
def readLEFrom (get : Nat → Option UInt8) (offset : Nat) : Nat → Nat
  | 0 => 0
  | n + 1 => ((get offset).getD 0).toNat + 256 * readLEFrom get (offset + 1) n

/-- `n` little-endian bytes of a file at `offset`. -/
def readLE (bytes : ByteArray) : Nat → Nat → Nat :=
  readLEFrom (fun i => bytes.data[i]?)

theorem readLE_eq_of_get {bytes : ByteArray} {get : Nat → Option UInt8} {off count : Nat}
    (agree : ∀ i, off ≤ i → i < off + count → bytes.data[i]? = get i) :
    readLE bytes off count = readLEFrom get off count := by
  unfold readLE
  induction count generalizing off with
  | zero => rfl
  | succ count ih =>
    simp only [readLEFrom, agree off (Nat.le_refl _) (by omega),
      ih (off := off + 1) (fun i lo hi => agree i (by omega) (by omega))]

theorem readLEFrom_congr {f g : Nat → Option UInt8} {off count : Nat}
    (agree : ∀ i, off ≤ i → i < off + count → f i = g i) :
    readLEFrom f off count = readLEFrom g off count := by
  induction count generalizing off with
  | zero => rfl
  | succ count ih =>
    simp only [readLEFrom, agree off (Nat.le_refl _) (by omega),
      ih (off := off + 1) (fun i lo hi => agree i (by omega) (by omega))]

theorem readLE_congr {a b : ByteArray} {off count : Nat}
    (agree : ∀ i, off ≤ i → i < off + count → a.data[i]? = b.data[i]?) :
    readLE a off count = readLE b off count :=
  readLE_eq_of_get agree

/-! ## Byte strings as little-endian numbers

A kernel reduces `ByteArray` indexing through the array's list, one cell at a time, so replaying a
parse over an array literal costs time quadratic in its length. `LEBytes` holds the same bytes as
one little-endian number: byte `i` is `value / 256^i % 256`, which a kernel with big-number
arithmetic evaluates directly. `LEBytes.get_ofByteArray` ties it to the array. -/

/-- `length` bytes, byte `i` being `value / 256 ^ i % 256`. -/
structure LEBytes where
  value : Nat
  length : Nat
  deriving DecidableEq, Repr

def LEBytes.get (b : LEBytes) (i : Nat) : Option UInt8 :=
  if i < b.length then some (UInt8.ofNat (b.value / 256 ^ i % 256)) else none

/-- The little-endian number of a list of bytes. -/
def leValue : List UInt8 → Nat
  | [] => 0
  | x :: rest => x.toNat + 256 * leValue rest

def LEBytes.ofList (l : List UInt8) : LEBytes := ⟨leValue l, l.length⟩

def LEBytes.ofByteArray (b : ByteArray) : LEBytes := LEBytes.ofList b.data.toList

/-- Bytes given as little-endian 48-byte chunks, lowest first: the value is
`chunks[0] + 2^384 * chunks[1] + 2^768 * chunks[2] + ...`. Generated fixtures write whole images
this way, one chunk per line. -/
def LEBytes.ofChunks (chunks : List Nat) (length : Nat) : LEBytes :=
  ⟨chunks.foldr (fun c acc => c + 2 ^ 384 * acc) 0, length⟩

theorem leValue_div (l : List UInt8) (i : Nat) (hi : i < l.length) :
    leValue l / 256 ^ i % 256 = (l[i]'hi).toNat := by
  induction l generalizing i with
  | nil => exact absurd hi (Nat.not_lt_zero _)
  | cons x rest ih =>
    have hx := x.toNat_lt
    cases i with
    | zero => simp [leValue]
    | succ i =>
      simp only [leValue, List.getElem_cons_succ]
      rw [Nat.pow_succ, Nat.mul_comm (256 ^ i) 256, ← Nat.div_div_eq_div_mul,
        show (x.toNat + 256 * leValue rest) / 256 = leValue rest by omega]
      exact ih i (by simp at hi; omega)

theorem LEBytes.get_ofList (l : List UInt8) (i : Nat) : (LEBytes.ofList l).get i = l[i]? := by
  unfold LEBytes.get LEBytes.ofList
  split
  · next hi =>
    simp only at hi
    rw [leValue_div l i hi, List.getElem?_eq_getElem hi]
    simp
  · next hi =>
    simp only [Nat.not_lt] at hi
    exact (List.getElem?_eq_none hi).symm

/-- The number reads the array's bytes. -/
theorem LEBytes.get_ofByteArray (b : ByteArray) (i : Nat) :
    (LEBytes.ofByteArray b).get i = b.data[i]? := by
  unfold LEBytes.ofByteArray
  rw [LEBytes.get_ofList, Array.getElem?_toList]

/-- A file that reads byte for byte as an `LEBytes` has its length. -/
theorem LEBytes.size_of_agree {b : LEBytes} {bytes : ByteArray}
    (agree : ∀ i, bytes.data[i]? = b.get i) : bytes.size = b.length := by
  have lt_iff : ∀ i, i < bytes.size ↔ i < b.length := fun i => by
    have h := agree i
    unfold LEBytes.get at h
    constructor
    · intro hi
      rw [Array.getElem?_eq_getElem (by simpa using hi)] at h
      split at h
      · assumption
      · exact absurd h (by simp)
    · intro hi
      simp only [hi, ite_true] at h
      rcases Nat.lt_or_ge i bytes.size with hs | hs
      · exact hs
      · rw [Array.getElem?_eq_none (by simpa using hs)] at h
        exact absurd h (by simp)
  rcases Nat.lt_trichotomy bytes.size b.length with h | h | h
  · exact absurd ((lt_iff _).mpr h) (Nat.lt_irrefl _)
  · exact h
  · exact absurd ((lt_iff _).mp h) (Nat.lt_irrefl _)

/-! ## Powers of two, without bitwise operations -/

/-- `n` is a power of two below `2^64` (every 64-bit field's power of two). -/
def isPow2 (n : Nat) : Bool := (List.range 64).any fun k => 2 ^ k == n

theorem isPow2_iff {n : Nat} : isPow2 n = true ↔ ∃ k, k < 64 ∧ n = 2 ^ k := by
  simp only [isPow2, List.any_eq_true, List.mem_range, beq_iff_eq]
  exact ⟨fun ⟨k, hk, h⟩ => ⟨k, hk, h.symm⟩, fun ⟨k, hk, h⟩ => ⟨k, hk, h.symm⟩⟩

/-! ## Target profile -/

/-- What the reader needs from a target: its `e_machine`, the page size of the modeled Linux
loader (`ELF_MIN_ALIGN`), the lowest address a segment may map (`vm.mmap_min_addr`) and the
exclusive upper bound of user addresses (`TASK_SIZE`). -/
structure Profile where
  machine : Nat
  pageSize : Nat
  minAddress : Nat
  userLimit : Nat
  deriving DecidableEq, Repr

/-- A well-formed profile: a page size of 4, 16 or 64 KiB, a lowest mappable address of at least
one page, both bounds page-aligned, the lowest mappable address below the user limit and the user
limit below `2^64`. The reader checks it
(`parse_profile`), so for an accepted image the premise of theorems that take it
(`LinuxEntry.layout`, `Syscall.maxRwCount_wf`) is discharged from the parse. -/
structure Profile.WellFormed (p : Profile) : Prop where
  pageSize : p.pageSize = 4096 ∨ p.pageSize = 16384 ∨ p.pageSize = 65536
  firstPageUnmapped : p.pageSize ≤ p.minAddress
  minAligned : p.minAddress % p.pageSize = 0
  limitAligned : p.userLimit % p.pageSize = 0
  nonempty : p.minAddress < p.userLimit
  below64 : p.userLimit < 2 ^ 64

instance (p : Profile) : Decidable p.WellFormed :=
  if h : (p.pageSize = 4096 ∨ p.pageSize = 16384 ∨ p.pageSize = 65536) ∧ p.pageSize ≤ p.minAddress ∧
      p.minAddress % p.pageSize = 0 ∧ p.userLimit % p.pageSize = 0 ∧ p.minAddress < p.userLimit ∧
      p.userLimit < 2 ^ 64 then
    isTrue ⟨h.1, h.2.1, h.2.2.1, h.2.2.2.1, h.2.2.2.2.1, h.2.2.2.2.2⟩
  else
    isFalse fun w => h ⟨w.pageSize, w.firstPageUnmapped, w.minAligned, w.limitAligned, w.nonempty,
      w.below64⟩

/-- `EM_X86_64`, 4 KiB pages, `vm.mmap_min_addr = 65536`, `TASK_SIZE = 2^47 - 4096` (4-level
paging, `task_size_max`). -/
def x86_64Linux : Profile := ⟨62, 4096, 65536, 2 ^ 47 - 4096⟩

/-- `EM_AARCH64`, 4 KiB pages, `vm.mmap_min_addr = 65536`, `TASK_SIZE = 2^48` (`VA_BITS ≥ 48`).
The committed aarch64 fixtures are accepted under this profile and under the 16 and 64 KiB ones
(`ElfControls.aarch64_images_accepted_16k_64k`). -/
def aarch64Linux : Profile := ⟨183, 4096, 65536, 2 ^ 48⟩

/-- An arm64 kernel with 16 KiB pages. -/
def aarch64Linux16k : Profile := ⟨183, 16384, 65536, 2 ^ 48⟩

/-- An arm64 kernel with 64 KiB pages. -/
def aarch64Linux64k : Profile := ⟨183, 65536, 65536, 2 ^ 48⟩

/-- The arm64 profiles, 4, 16 and 64 KiB pages: the final-image checker accepts an image under all
three, and the aarch64-linux reference decodes and admits launches under them. -/
def arm64Profiles : List Profile := [aarch64Linux, aarch64Linux16k, aarch64Linux64k]

/-! ## Program headers and segments -/

/-- One 56-byte `Elf64_Phdr`, in the fields the reader uses (`p_paddr` is ignored). -/
structure Phdr where
  type : Nat
  flags : Nat
  offset : Nat
  vaddr : Nat
  filesz : Nat
  memsz : Nat
  align : Nat
  deriving DecidableEq, Repr

/-- The program header at file offset `base`. -/
def phdrAt (field : Nat → Nat → Nat) (base : Nat) : Phdr :=
  ⟨field base 4, field (base + 4) 4, field (base + 8) 8, field (base + 16) 8, field (base + 32) 8,
    field (base + 40) 8, field (base + 48) 8⟩

/-- The `count` program headers of the table at `offset`, in file order. -/
def rows (field : Nat → Nat → Nat) (offset : Nat) : Nat → List Phdr
  | 0 => []
  | n + 1 => phdrAt field offset :: rows field (offset + 56) n

def PT_NULL : Nat := 0
def PT_LOAD : Nat := 1
def PT_DYNAMIC : Nat := 2
def PT_INTERP : Nat := 3
def PT_NOTE : Nat := 4
def PT_PHDR : Nat := 6
def PT_TLS : Nat := 7
def PT_GNU_EH_FRAME : Nat := 0x6474e550
def PT_GNU_STACK : Nat := 0x6474e551
def PT_GNU_RELRO : Nat := 0x6474e552
def PT_GNU_PROPERTY : Nat := 0x6474e553

/-- A `PT_LOAD` mapping. -/
structure Segment where
  address : Nat
  fileOffset : Nat
  fileSize : Nat
  memorySize : Nat
  flags : Nat
  align : Nat
  deriving DecidableEq, Repr

/-- The segment a `PT_LOAD` row describes. -/
def Phdr.toSegment (h : Phdr) : Segment := ⟨h.vaddr, h.offset, h.filesz, h.memsz, h.flags, h.align⟩

/-- The segment of a `PT_LOAD` row, `none` for every other row. -/
def Phdr.load? (h : Phdr) : Option Segment :=
  if h.type = PT_LOAD then some h.toSegment else none

namespace Segment

def endAddress (s : Segment) : Nat := s.address + s.memorySize

def pageStart (s : Segment) (page : Nat) : Nat := s.address - s.address % page

def pageEnd (s : Segment) (page : Nat) : Nat :=
  s.endAddress + (page - s.endAddress % page) % page

/-- `PF_R`, `PF_W` and `PF_X` (bits 2, 1 and 0 of `p_flags`). -/
def readable (s : Segment) : Bool := s.flags / 4 % 2 == 1
def writable (s : Segment) : Bool := s.flags / 2 % 2 == 1
def executable (s : Segment) : Bool := s.flags % 2 == 1

/-- The pages the segment maps contain `addr`. -/
def pagesContain (s : Segment) (page addr : Nat) : Bool :=
  decide (s.pageStart page ≤ addr ∧ addr < s.pageEnd page)

/-- `addr` is one of the segment's file-backed bytes. -/
def fileContains (s : Segment) (addr : Nat) : Bool :=
  decide (s.address ≤ addr ∧ addr < s.address + s.fileSize)

/-- `p_align` is 0, 1 or a power of two that `p_vaddr` and `p_offset` agree modulo. -/
def alignOk (s : Segment) : Bool :=
  decide (s.align ≤ 1) || (isPow2 s.align && s.address % s.align == s.fileOffset % s.align)

/-- The segment rules, as one decidable proposition. -/
structure Valid (p : Profile) (size : Nat) (s : Segment) : Prop where
  nonempty : 0 < s.memorySize
  fileWithinMemory : s.fileSize ≤ s.memorySize
  inFile : s.fileOffset + s.fileSize ≤ size
  aboveMinAddress : p.minAddress ≤ s.pageStart p.pageSize
  belowLimit : s.pageEnd p.pageSize ≤ p.userLimit
  congruent : s.address % p.pageSize = s.fileOffset % p.pageSize
  flagsKnown : s.flags < 8
  readable : s.readable = true
  bssWritable : s.fileSize = s.memorySize ∨ s.writable = true
  wxorx : ¬(s.writable = true ∧ s.executable = true)
  aligned : s.alignOk = true

instance (p : Profile) (size : Nat) (s : Segment) : Decidable (Valid p size s) :=
  if h : 0 < s.memorySize ∧ s.fileSize ≤ s.memorySize ∧ s.fileOffset + s.fileSize ≤ size ∧
      p.minAddress ≤ s.pageStart p.pageSize ∧ s.pageEnd p.pageSize ≤ p.userLimit ∧
      s.address % p.pageSize = s.fileOffset % p.pageSize ∧ s.flags < 8 ∧ s.readable = true ∧
      (s.fileSize = s.memorySize ∨ s.writable = true) ∧ ¬(s.writable = true ∧ s.executable = true) ∧
      s.alignOk = true then
    isTrue ⟨h.1, h.2.1, h.2.2.1, h.2.2.2.1, h.2.2.2.2.1, h.2.2.2.2.2.1, h.2.2.2.2.2.2.1,
      h.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.2.2⟩
  else
    isFalse fun v => h ⟨v.nonempty, v.fileWithinMemory, v.inFile, v.aboveMinAddress, v.belowLimit,
      v.congruent, v.flagsKnown, v.readable, v.bssWritable, v.wxorx, v.aligned⟩

end Segment

/-- Which segment rule a refused `PT_LOAD` breaks first (diagnostic only). -/
inductive SegmentFault where
  | empty | fileExceedsMemory | outOfFile | belowMinAddress | aboveUserLimit | incongruent
  | unknownFlags | unreadable | readOnlyBss | writableExecutable | badAlignment
  deriving DecidableEq, Repr

def Segment.fault (p : Profile) (size : Nat) (s : Segment) : SegmentFault :=
  if s.memorySize = 0 then .empty
  else if s.memorySize < s.fileSize then .fileExceedsMemory
  else if size < s.fileOffset + s.fileSize then .outOfFile
  else if s.pageStart p.pageSize < p.minAddress then .belowMinAddress
  else if p.userLimit < s.pageEnd p.pageSize then .aboveUserLimit
  else if s.address % p.pageSize ≠ s.fileOffset % p.pageSize then .incongruent
  else if 8 ≤ s.flags then .unknownFlags
  else if !s.readable then .unreadable
  else if s.fileSize ≠ s.memorySize ∧ !s.writable then .readOnlyBss
  else if s.writable ∧ s.executable then .writableExecutable
  else .badAlignment

/-! ## Refusals -/

/-- Why the reader refuses an image. Row diagnostics index program-header rows from 0 in file
order; `overlap` indexes the list of `PT_LOAD` rows from 0 and names two consecutive entries. -/
inductive Refusal where
  | badProfile
  | truncated
  | badMagic
  | notElf64
  | notLittleEndian
  | badIdentVersion
  | notExecutable (type : Nat)
  | wrongMachine (machine : Nat)
  | badVersion
  | badHeaderSize
  | badProgramHeaderTable
  | dynamicLinking (index : Nat)
  | unsupportedHeader (index type : Nat)
  | metadataOutOfFile (index : Nat)
  | badSegment (index : Nat) (fault : SegmentFault)
  | stackHeader (index : Nat)
  | duplicateHeader (type : Nat)
  | missingStackHeader
  | noLoadSegment
  | overlap (first second : Nat)
  | entryNotExecutable (entry : Nat)
  | headerTableNotMapped
  | badPhdrHeader
  | badTls
  deriving DecidableEq, Repr

/-! ## The parsed image -/

/-- The loader-relevant metadata of an accepted image, independent of its payload bytes.
`segments` are the `PT_LOAD` rows in file order; `phdrAddress` is the kernel's `AT_PHDR`;
`stack`, `phdrRow` and `tls` are the `PT_GNU_STACK`, `PT_PHDR` and `PT_TLS` rows. -/
structure Headers where
  entry : Nat
  phoff : Nat
  phnum : Nat
  phdrAddress : Nat
  segments : List Segment
  stack : Phdr
  phdrRow : Option Phdr
  tls : Option Phdr
  deriving DecidableEq, Repr

/-- A metadata row that maps nothing must lie in the file and describe no more file bytes than
memory bytes. -/
def metadataInFile (size : Nat) (h : Phdr) : Bool :=
  decide (h.offset + h.filesz ≤ size ∧ h.filesz ≤ h.memsz)

/-- Check one row, at index `i`: a `PT_LOAD` must be a valid segment, every other row must be of
an accepted type and well-formed. -/
def checkRow (p : Profile) (size i : Nat) (h : Phdr) : Except Refusal Unit :=
  if h.type = PT_LOAD then
    if Segment.Valid p size h.toSegment then .ok () else .error (.badSegment i (h.toSegment.fault p size))
  else if h.type = PT_NULL then .ok ()
  else if h.type = PT_DYNAMIC ∨ h.type = PT_INTERP then .error (.dynamicLinking i)
  else if h.type = PT_GNU_STACK then
    if h.flags = 6 then .ok () else .error (.stackHeader i)
  else if h.type = PT_PHDR ∨ h.type = PT_TLS ∨ h.type = PT_NOTE ∨ h.type = PT_GNU_EH_FRAME ∨
      h.type = PT_GNU_RELRO then
    if metadataInFile size h then .ok () else .error (.metadataOutOfFile i)
  else .error (.unsupportedHeader i h.type)

/-- Check the rows from index `i` on. Structural on the row list. -/
def scan (p : Profile) (size : Nat) : Nat → List Phdr → Except Refusal Unit
  | _, [] => .ok ()
  | i, h :: rest =>
    match checkRow p size i h with
    | .ok () => scan p size (i + 1) rest
    | .error e => .error e

/-- The row of type `ty`, if there is exactly one; a second one is refused. -/
def single? (ty : Nat) (rs : List Phdr) : Except Refusal (Option Phdr) :=
  match rs.filter (fun h => h.type == ty) with
  | [] => .ok none
  | [h] => .ok (some h)
  | _ :: _ :: _ => .error (.duplicateHeader ty)

/-- Consecutive loads are page-disjoint and ascending; returns the first offending pair (as
indices into the load list). -/
def firstOverlap (page : Nat) : Nat → List Segment → Option (Nat × Nat)
  | i, a :: b :: rest =>
    if a.pageEnd page ≤ b.pageStart page then firstOverlap page (i + 1) (b :: rest)
    else some (i, i + 1)
  | _, [] => none
  | _, [_] => none

/-- The load's file range contains `off`: the kernel's test for the load that maps the header
table (`p_offset <= e_phoff && e_phoff < p_offset + p_filesz`). -/
def Segment.holdsOffset (s : Segment) (off : Nat) : Bool :=
  decide (s.fileOffset ≤ off ∧ off < s.fileOffset + s.fileSize)

/-- **`AT_PHDR` as Linux v6.12 computes it** (`load_elf_binary`, fs/binfmt_elf.c:1187-1192): over
the `PT_LOAD` rows in file order, with no early exit, every load whose file range contains
`e_phoff` sets `phdr_addr = e_phoff - p_offset + p_vaddr`; it starts at 0, and the load bias of an
`ET_EXEC` image is 0. -/
def linuxPhdrAddr (phoff : Nat) (loads : List Segment) : Nat :=
  loads.foldl (fun acc s => if s.holdsOffset phoff then phoff - s.fileOffset + s.address else acc) 0

/-- The load the kernel's `AT_PHDR` comes from: the last one whose file range contains `phoff`. -/
def phdrLoad? (phoff : Nat) (loads : List Segment) : Option Segment :=
  loads.foldl (fun acc s => if s.holdsOffset phoff then some s else acc) none

/-- Where the header table is mapped: the kernel's `AT_PHDR`, provided the load it comes from holds
the whole table in its file bytes. -/
def headerTableAddress (phoff tableSize : Nat) (loads : List Segment) : Option Nat :=
  match phdrLoad? phoff loads with
  | some s =>
    if phoff + tableSize ≤ s.fileOffset + s.fileSize then some (phoff - s.fileOffset + s.address)
    else none
  | none => none

/-- A `PT_PHDR` row, if present, describes exactly the mapped header table. -/
def phdrRowOk (phoff tableSize address : Nat) : Option Phdr → Bool
  | none => true
  | some h => h.offset == phoff && h.vaddr == address && h.filesz == tableSize && h.memsz == tableSize

/-- The load's file bytes hold the `PT_TLS` initialization image at the same distance from
`p_offset` as from `p_vaddr`. -/
def Segment.holdsImage (s : Segment) (t : Phdr) : Bool :=
  decide (s.fileOffset ≤ t.offset ∧ s.address ≤ t.vaddr ∧
    t.offset - s.fileOffset = t.vaddr - s.address ∧ t.vaddr + t.filesz ≤ s.address + s.fileSize)

/-- The `PT_TLS` rules: its image lies in a load's file bytes, it describes no more file bytes than
memory bytes, its alignment is 0, 1 or a power of two that its address meets, and its size plus
alignment is at most the user limit (so the start-up code's size arithmetic cannot wrap). -/
def tlsOk (p : Profile) (loads : List Segment) (t : Phdr) : Bool :=
  decide (t.filesz ≤ t.memsz ∧ t.memsz + t.align ≤ p.userLimit) &&
    (decide (t.align ≤ 1) || (isPow2 t.align && t.vaddr % t.align == 0)) &&
    loads.any (·.holdsImage t)

/-- The ELF header checks, in order. -/
def checkHeader (p : Profile) (size : Nat) (field : Nat → Nat → Nat) : Except Refusal Unit :=
  if ¬p.WellFormed then .error .badProfile
  else if size < 64 then .error .truncated
  else if field 0 4 ≠ 0x464c457f then .error .badMagic
  else if field 4 1 ≠ 2 then .error .notElf64
  else if field 5 1 ≠ 1 then .error .notLittleEndian
  else if field 6 1 ≠ 1 then .error .badIdentVersion
  else if field 16 2 ≠ 2 then .error (.notExecutable (field 16 2))
  else if field 18 2 ≠ p.machine then .error (.wrongMachine (field 18 2))
  else if field 20 4 ≠ 1 then .error .badVersion
  else if field 52 2 ≠ 64 ∨ field 54 2 ≠ 56 then .error .badHeaderSize
  -- e_phoff = field 32 8, e_phnum = field 56 2. load_elf_phdrs (lines 522-524) refuses
  -- size == 0 || size > 65536 || size > ELF_MIN_ALIGN for size = 56 * e_phnum, and reads the
  -- table from the file.
  else if field 56 2 = 0 ∨ 65536 < field 56 2 * 56 ∨ p.pageSize < field 56 2 * 56 ∨
      field 32 8 < 64 ∨ size < field 32 8 + field 56 2 * 56 then
    .error .badProgramHeaderTable
  else .ok ()

/-- The reader's rules in order, with the overlap rule applied when `overlapRule` holds. The reader
is `parseWith`, which applies every rule (`overlapRule := true`); the ELF controls evaluate this
same body without the overlap rule to show that no other rule refuses an overlap control's input
(`ConcreteChecks.NativeImage.ElfControls.overlap_isolated`). -/
def parseUnder (overlapRule : Bool) (p : Profile) (size : Nat) (field : Nat → Nat → Nat) :
    Except Refusal Headers := do
  checkHeader p size field
  let phoff := field 32 8
  let phnum := field 56 2
  let entry := field 24 8
  let rs := rows field phoff phnum
  scan p size 0 rs
  let loads := rs.filterMap Phdr.load?
  let stack ← match ← single? PT_GNU_STACK rs with
    | some stack => pure stack
    | none => throw .missingStackHeader
  let phdrRow ← single? PT_PHDR rs
  let tls ← single? PT_TLS rs
  if loads.isEmpty then throw .noLoadSegment
  if overlapRule then
    match firstOverlap p.pageSize 0 loads with
    | some (i, j) => throw (.overlap i j)
    | none => pure ()
  if !loads.any (fun s => s.executable && s.fileContains entry) then
    throw (.entryNotExecutable entry)
  let address ← match headerTableAddress phoff (phnum * 56) loads with
    | some address => pure address
    | none => throw .headerTableNotMapped
  if !phdrRowOk phoff (phnum * 56) address phdrRow then throw .badPhdrHeader
  if !tls.all (tlsOk p loads) then throw .badTls
  return ⟨entry, phoff, phnum, address, loads, stack, phdrRow, tls⟩

/-- Parse a static ELF64 executable from its size and a little-endian reader. Only the ELF header
and the program-header table are read. -/
def parseWith (p : Profile) (size : Nat) (field : Nat → Nat → Nat) : Except Refusal Headers :=
  parseUnder true p size field

/-- A file's bytes, a profile and parsed headers. The structure carries no proof of acceptance;
`parse` returns one only when `parseWith` accepts the bytes under the profile. -/
structure Image where
  bytes : ByteArray
  profile : Profile
  headers : Headers

/-- Parse an image, retaining its bytes for the load map. -/
def parse (p : Profile) (bytes : ByteArray) : Except Refusal Image :=
  (parseWith p bytes.size (readLE bytes)).map fun h => ⟨bytes, p, h⟩

/-! ## The loaded memory image

The load map is defined over the accepted headers and any byte source `get` (the file's byte at
each offset, `none` past its end), so the same definitions read a `ByteArray` (`Image.get`) or a
compact `LEBytes` (`ConcreteChecks.NativeImage.Fixtures`); `Image.get_eq_of_agree` moves facts
between the two. -/

/-- The byte a mapped segment holds at `addr` (Linux page rules, see the module comment). -/
def Segment.loadedByte (s : Segment) (get : Nat → Option UInt8) (page addr : Nat) : UInt8 :=
  let offset := s.fileOffset - s.address % page + (addr - s.pageStart page)
  if s.fileSize ≠ 0 ∧ (s.fileSize = s.memorySize ∨ offset < s.fileOffset + s.fileSize) then
    (get offset).getD 0
  else 0

namespace Headers

/-- The first segment, in list order, whose pages contain `addr`, if any. For the headers of a
successful parse it is the only one (`segmentAt_eq_some_iff`). -/
def segmentAt (h : Headers) (page addr : Nat) : Option Segment :=
  h.segments.find? (fun s => s.pagesContain page addr)

/-- The loaded memory image: the byte at each mapped address, `none` where nothing is mapped. -/
def byteAt (h : Headers) (page : Nat) (get : Nat → Option UInt8) (addr : Nat) : Option UInt8 :=
  (h.segmentAt page addr).map fun s => s.loadedByte get page addr

def executableAt (h : Headers) (page addr : Nat) : Bool := (h.segmentAt page addr).any Segment.executable

/-- The byte an instruction fetch at `addr` reads: the loaded byte, where the address is mapped
executable. -/
def codeByte (h : Headers) (page : Nat) (get : Nat → Option UInt8) (addr : Nat) : Option UInt8 :=
  if h.executableAt page addr then h.byteAt page get addr else none

/-- The `n` bytes an instruction fetch at `addr` reads, if all are mapped executable. -/
def fetch (h : Headers) (page : Nat) (get : Nat → Option UInt8) (addr : Nat) : Nat → Option (List UInt8)
  | 0 => some []
  | n + 1 => do
    let b ← h.codeByte page get addr
    let rest ← h.fetch page get (addr + 1) n
    pure (b :: rest)

end Headers

namespace Image

def segments (img : Image) : List Segment := img.headers.segments
def entry (img : Image) : Nat := img.headers.entry
def page (img : Image) : Nat := img.profile.pageSize

/-- The file's byte at an offset. -/
def get (img : Image) (i : Nat) : Option UInt8 := img.bytes.data[i]?

def segmentAt (img : Image) (addr : Nat) : Option Segment := img.headers.segmentAt img.page addr
def byteAt (img : Image) (addr : Nat) : Option UInt8 := img.headers.byteAt img.page img.get addr

def readableAt (img : Image) (addr : Nat) : Bool := (img.segmentAt addr).any Segment.readable
def writableAt (img : Image) (addr : Nat) : Bool := (img.segmentAt addr).any Segment.writable
def executableAt (img : Image) (addr : Nat) : Bool := img.headers.executableAt img.page addr

def codeByte (img : Image) (addr : Nat) : Option UInt8 := img.headers.codeByte img.page img.get addr
def fetch (img : Image) (addr n : Nat) : Option (List UInt8) := img.headers.fetch img.page img.get addr n

theorem segmentAt_def (img : Image) (addr : Nat) :
    img.segmentAt addr = img.segments.find? (fun s => s.pagesContain img.page addr) := rfl

theorem byteAt_def (img : Image) (addr : Nat) :
    img.byteAt addr = (img.segmentAt addr).map fun s => s.loadedByte img.get img.page addr := rfl

theorem executableAt_def (img : Image) (addr : Nat) :
    img.executableAt addr = (img.segmentAt addr).any Segment.executable := rfl

theorem codeByte_def (img : Image) (addr : Nat) :
    img.codeByte addr = if img.executableAt addr then img.byteAt addr else none := rfl

theorem fetch_zero (img : Image) (addr : Nat) : img.fetch addr 0 = some [] := rfl

theorem fetch_succ (img : Image) (addr n : Nat) :
    img.fetch addr (n + 1) = (do
      let b ← img.codeByte addr
      let rest ← img.fetch (addr + 1) n
      pure (b :: rest)) := rfl

/-- Any byte source that agrees with the file gives the same load map and the same fetches. -/
theorem get_eq_of_agree {img : Image} {get : Nat → Option UInt8}
    (agree : ∀ i, img.bytes.data[i]? = get i) : img.get = get :=
  funext agree

end Image

/-! ## Soundness -/

section Soundness

variable {p : Profile} {size : Nat} {field : Nat → Nat → Nat}

/-- What the header checks establish. -/
structure HeaderFacts (p : Profile) (size : Nat) (field : Nat → Nat → Nat) : Prop where
  profile : p.WellFormed
  machine : field 18 2 = p.machine
  phnumPos : 0 < field 56 2
  tableBound : field 56 2 * 56 ≤ 65536 ∧ field 56 2 * 56 ≤ p.pageSize
  tableInFile : 64 ≤ field 32 8 ∧ field 32 8 + field 56 2 * 56 ≤ size

theorem checkHeader_ok (ok : checkHeader p size field = .ok ()) : HeaderFacts p size field := by
  unfold checkHeader at ok
  repeat' (split at ok <;> try contradiction)
  rename_i hwf _ _ _ _ _ _ hm _ _ htab
  exact ⟨Decidable.of_not_not hwf, by omega, by omega, ⟨by omega, by omega⟩, ⟨by omega, by omega⟩⟩

/-- What a row check establishes. -/
theorem checkRow_ok {i : Nat} {h : Phdr} (ok : checkRow p size i h = .ok ()) :
    (h.type = PT_LOAD → Segment.Valid p size h.toSegment) ∧
      (h.type = PT_GNU_STACK → h.flags = 6) := by
  unfold checkRow at ok
  constructor
  · intro hl
    simp only [hl, ↓reduceIte] at ok
    split at ok
    · assumption
    · contradiction
  · intro hs
    simp only [hs, PT_GNU_STACK, PT_LOAD, PT_NULL, PT_DYNAMIC, PT_INTERP] at ok
    simp only [Nat.reduceEqDiff, ↓reduceIte, or_self] at ok
    split at ok
    · assumption
    · contradiction

/-- The type of a row the row check accepts: no `PT_INTERP`, `PT_DYNAMIC`, `PT_GNU_PROPERTY` or
other type. -/
theorem checkRow_type {i : Nat} {h : Phdr} (ok : checkRow p size i h = .ok ()) :
    h.type = PT_NULL ∨ h.type = PT_LOAD ∨ h.type = PT_GNU_STACK ∨ h.type = PT_PHDR ∨
      h.type = PT_TLS ∨ h.type = PT_NOTE ∨ h.type = PT_GNU_EH_FRAME ∨ h.type = PT_GNU_RELRO := by
  unfold checkRow at ok
  by_cases hl : h.type = PT_LOAD
  · exact .inr (.inl hl)
  by_cases hn : h.type = PT_NULL
  · exact .inl hn
  by_cases hd : h.type = PT_DYNAMIC ∨ h.type = PT_INTERP
  · simp [hl, hn, hd] at ok
  by_cases hs : h.type = PT_GNU_STACK
  · exact .inr (.inr (.inl hs))
  by_cases hm : h.type = PT_PHDR ∨ h.type = PT_TLS ∨ h.type = PT_NOTE ∨ h.type = PT_GNU_EH_FRAME ∨
      h.type = PT_GNU_RELRO
  · exact .inr (.inr (.inr hm))
  · simp [hl, hn, hd, hs, hm] at ok

/-- Every row of a table the scan accepts passes the row check. -/
theorem scan_rows {i : Nat} {hs : List Phdr} (ok : scan p size i hs = .ok ()) :
    ∀ h ∈ hs, ∃ j, checkRow p size j h = .ok () := by
  induction hs generalizing i with
  | nil => simp
  | cons h rest ih =>
    unfold scan at ok
    split at ok
    · next hrow =>
      intro r hr
      rcases List.mem_cons.mp hr with rfl | hr
      · exact ⟨i, hrow⟩
      · exact ih ok r hr
    · contradiction

theorem scan_ok {i : Nat} {hs : List Phdr} (ok : scan p size i hs = .ok ()) :
    ∀ h ∈ hs, (h.type = PT_LOAD → Segment.Valid p size h.toSegment) ∧
      (h.type = PT_GNU_STACK → h.flags = 6) := fun h hh =>
  (scan_rows ok h hh).elim fun _ hrow => checkRow_ok hrow

theorem single?_some {ty : Nat} {rs : List Phdr} {h : Phdr} (ok : single? ty rs = .ok (some h)) :
    h ∈ rs ∧ h.type = ty ∧ ∀ r ∈ rs, r.type = ty → r = h := by
  unfold single? at ok
  split at ok
  · simp at ok
  · next h' hf =>
    cases ok
    have hm : h ∈ rs.filter (fun r => r.type == ty) := by rw [hf]; exact List.mem_singleton_self _
    simp only [List.mem_filter, beq_iff_eq] at hm
    refine ⟨hm.1, hm.2, fun r hr ht => ?_⟩
    have : r ∈ rs.filter (fun r => r.type == ty) := List.mem_filter.mpr ⟨hr, by simp [ht]⟩
    rw [hf] at this
    exact List.mem_singleton.mp this
  · contradiction

theorem single?_none {ty : Nat} {rs : List Phdr} (ok : single? ty rs = .ok none) :
    ∀ r ∈ rs, r.type ≠ ty := by
  unfold single? at ok
  split at ok
  · next hf =>
    intro r hr ht
    have : r ∈ rs.filter (fun r => r.type == ty) := List.mem_filter.mpr ⟨hr, by simp [ht]⟩
    rw [hf] at this
    exact List.not_mem_nil this
  · simp at ok
  · contradiction

/-- Everything the parse of an accepted image establishes, as equations on the reader's own
functions; the lemmas below turn each into a statement about the image. -/
structure ParseFacts (p : Profile) (size : Nat) (field : Nat → Nat → Nat) (h : Headers) : Prop where
  header : HeaderFacts p size field
  entry : h.entry = field 24 8
  phoff : h.phoff = field 32 8
  phnum : h.phnum = field 56 2
  scan : scan p size 0 (rows field (field 32 8) (field 56 2)) = .ok ()
  segments : h.segments = (rows field (field 32 8) (field 56 2)).filterMap Phdr.load?
  stack : single? PT_GNU_STACK (rows field (field 32 8) (field 56 2)) = .ok (some h.stack)
  phdrRow : single? PT_PHDR (rows field (field 32 8) (field 56 2)) = .ok h.phdrRow
  tls : single? PT_TLS (rows field (field 32 8) (field 56 2)) = .ok h.tls
  overlap : firstOverlap p.pageSize 0 h.segments = none
  entryExecutable : h.segments.any (fun s => s.executable && s.fileContains h.entry) = true
  table : headerTableAddress h.phoff (h.phnum * 56) h.segments = some h.phdrAddress
  phdrRowOk : phdrRowOk h.phoff (h.phnum * 56) h.phdrAddress h.phdrRow = true
  tlsOk : h.tls.all (tlsOk p h.segments) = true

theorem parseWith_facts {h : Headers} (ok : parseWith p size field = .ok h) :
    ParseFacts p size field h := by
  unfold parseWith parseUnder at ok
  simp only [bind, Except.bind, pure, Except.pure, ite_true] at ok
  split at ok
  · contradiction
  · next u hhead =>
    cases u
    split at ok
    · contradiction
    · next u hscan =>
      cases u
      split at ok
      · contradiction
      · next stack? hstack =>
        split at ok
        · next stack =>
          split at ok
          · contradiction
          · next phdrRow hphdr =>
            split at ok
            · contradiction
            · next tls htls =>
              repeat' (split at ok <;> try contradiction)
              all_goals
                cases ok
                refine ⟨checkHeader_ok hhead, rfl, rfl, rfl, hscan, rfl, hstack, hphdr, htls,
                  ?_, ?_, ?_, ?_, ?_⟩ <;> simp_all
        · simp at ok

/-- The segments of an accepted image are the `PT_LOAD` rows of its header table, in file order. -/
theorem parseWith_segments {h : Headers} (ok : parseWith p size field = .ok h) :
    h.segments = (rows field (field 32 8) (field 56 2)).filterMap Phdr.load? :=
  (parseWith_facts ok).segments

theorem parseWith_valid {h : Headers} (ok : parseWith p size field = .ok h) :
    ∀ s ∈ h.segments, Segment.Valid p size s := by
  have f := parseWith_facts ok
  intro s hs
  rw [f.segments, List.mem_filterMap] at hs
  obtain ⟨r, hr, hl⟩ := hs
  unfold Phdr.load? at hl
  split at hl
  · next ht =>
    cases hl
    exact ((scan_ok f.scan r hr).1 ht)
  · contradiction

theorem pageStart_le_pageEnd (s : Segment) (page : Nat) : s.pageStart page ≤ s.pageEnd page := by
  unfold Segment.pageStart Segment.pageEnd Segment.endAddress
  have := Nat.mod_le s.address page
  omega

theorem Segment.pagesContain_of_mem {s : Segment} {page addr : Nat} (lo : s.address ≤ addr)
    (hi : addr < s.endAddress) : s.pagesContain page addr = true := by
  have := Nat.mod_le s.address page
  have h1 : s.address - s.address % page ≤ addr := by omega
  have h2 : addr < s.endAddress + (page - s.endAddress % page) % page :=
    Nat.lt_of_lt_of_le hi (Nat.le_add_right _ _)
  simp [Segment.pagesContain, Segment.pageStart, Segment.pageEnd, h1, h2]

theorem firstOverlap_none_pairwise {page i : Nat} {loads : List Segment}
    (h : firstOverlap page i loads = none) :
    loads.Pairwise (fun a b => a.pageEnd page ≤ b.pageStart page) := by
  induction loads generalizing i with
  | nil => exact .nil
  | cons a rest ih =>
    cases rest with
    | nil => exact List.pairwise_singleton _ _
    | cons b rest' =>
      simp only [firstOverlap] at h
      split at h
      · next hab =>
        have tail := ih h
        refine List.Pairwise.cons ?_ tail
        intro c hc
        rcases List.mem_cons.mp hc with rfl | hc
        · exact hab
        · have hbc := List.rel_of_pairwise_cons tail hc
          have := pageStart_le_pageEnd b page
          omega
      · contradiction

/-- **Overlapping segments are rejected**: the loads of an accepted image are ascending and no two
share a page. -/
theorem parseWith_pairwise_disjoint {h : Headers} (ok : parseWith p size field = .ok h) :
    h.segments.Pairwise (fun a b => a.pageEnd p.pageSize ≤ b.pageStart p.pageSize) :=
  firstOverlap_none_pairwise (parseWith_facts ok).overlap

/-- **The entry point lies in the file-backed bytes of an executable segment.** -/
theorem parseWith_entry {h : Headers} (ok : parseWith p size field = .ok h) :
    ∃ s ∈ h.segments, s.executable = true ∧ s.address ≤ h.entry ∧ h.entry < s.address + s.fileSize := by
  obtain ⟨s, hm, hx⟩ := List.any_eq_true.mp (parseWith_facts ok).entryExecutable
  simp only [Bool.and_eq_true, Segment.fileContains, decide_eq_true_eq] at hx
  exact ⟨s, hm, hx.1, hx.2.1, hx.2.2⟩

/-! ### `AT_PHDR` -/

/-- The kernel's `AT_PHDR` is the address of the load `phdrLoad?` selects plus the distance of
`phoff` into its file range (`phoff - p_offset + p_vaddr`), and 0 when no load is selected. -/
theorem linuxPhdrAddr_eq (phoff : Nat) (loads : List Segment) :
    linuxPhdrAddr phoff loads =
      ((phdrLoad? phoff loads).map fun s => phoff - s.fileOffset + s.address).getD 0 := by
  unfold linuxPhdrAddr phdrLoad?
  suffices ∀ (accA : Nat) (accS : Option Segment),
      accA = (accS.map fun s => phoff - s.fileOffset + s.address).getD 0 →
      loads.foldl (fun acc s => if s.holdsOffset phoff then phoff - s.fileOffset + s.address else acc) accA =
        ((loads.foldl (fun acc s => if s.holdsOffset phoff then some s else acc) accS).map
          fun s => phoff - s.fileOffset + s.address).getD 0 from this 0 none rfl
  induction loads with
  | nil => intro accA accS h; exact h
  | cons a rest ih =>
    intro accA accS h
    simp only [List.foldl_cons]
    apply ih
    split <;> simp_all

theorem phdrLoad?_mem {phoff : Nat} {loads : List Segment} {s : Segment}
    (h : phdrLoad? phoff loads = some s) : s ∈ loads ∧ s.holdsOffset phoff = true := by
  unfold phdrLoad? at h
  suffices ∀ (acc : Option Segment), (∀ t, acc = some t → t ∈ loads ∧ t.holdsOffset phoff = true) →
      ∀ l : List Segment, (∀ t ∈ l, t ∈ loads) →
      ∀ t, l.foldl (fun acc s => if s.holdsOffset phoff then some s else acc) acc = some t →
        t ∈ loads ∧ t.holdsOffset phoff = true from
    this none (by simp) loads (fun _ h => h) s h
  intro acc hacc l
  induction l generalizing acc with
  | nil => intro _ t ht; exact hacc t ht
  | cons a rest ih =>
    intro hsub t ht
    simp only [List.foldl_cons] at ht
    refine ih _ ?_ (fun u hu => hsub u (List.mem_cons_of_mem _ hu)) t ht
    intro u hu
    split at hu
    · next hh => cases hu; exact ⟨hsub _ (List.mem_cons_self ..), hh⟩
    · exact hacc u hu

theorem headerTableAddress_some {phoff tableSize : Nat} {loads : List Segment} {a : Nat}
    (h : headerTableAddress phoff tableSize loads = some a) :
    a = linuxPhdrAddr phoff loads ∧ ∃ s ∈ loads, s.fileOffset ≤ phoff ∧
      phoff + tableSize ≤ s.fileOffset + s.fileSize ∧ a = phoff - s.fileOffset + s.address := by
  unfold headerTableAddress at h
  split at h
  · next s hs =>
    split at h
    · next hin =>
      cases h
      have ⟨hm, ho⟩ := phdrLoad?_mem hs
      simp only [Segment.holdsOffset, decide_eq_true_eq] at ho
      exact ⟨by rw [linuxPhdrAddr_eq, hs]; rfl, s, hm, ho.1, hin, rfl⟩
    · contradiction
  · contradiction

/-- The reader's `AT_PHDR` is the kernel's. -/
theorem parseWith_phdrAddress {h : Headers} (ok : parseWith p size field = .ok h) :
    h.phdrAddress = linuxPhdrAddr h.phoff h.segments :=
  (headerTableAddress_some (parseWith_facts ok).table).1

/-- The parse reads only the ELF header and the program-header table: two readers that agree on
that prefix give the same result. Kernel proofs use it to replay a parse from the header bytes and
the file size, without reducing the payload. -/
theorem parseWith_congr {f g : Nat → Nat → Nat}
    (agree : ∀ i n, i + n ≤ max 64 (g 32 8 + g 56 2 * 56) → f i n = g i n) :
    parseWith p size f = parseWith p size g := by
  have fixed (i n : Nat) (hn : i + n ≤ 64) : f i n = g i n :=
    agree i n (Nat.le_trans hn (Nat.le_max_left ..))
  have hrows : ∀ off count, g 32 8 ≤ off → off + count * 56 ≤ g 32 8 + g 56 2 * 56 →
      rows f off count = rows g off count := by
    intro off count lo hi
    induction count generalizing off with
    | zero => rfl
    | succ count ih =>
      have row (k n : Nat) (hk : k + n ≤ 56) : f (off + k) n = g (off + k) n :=
        agree _ _ (Nat.le_trans (by omega) (Nat.le_max_right ..))
      have hrow : phdrAt f off = phdrAt g off := by
        simp only [phdrAt]
        rw [show off = off + 0 from rfl, row 0 4 (by decide), row 4 4 (by decide),
          row 8 8 (by decide), row 16 8 (by decide), row 32 8 (by decide), row 40 8 (by decide),
          row 48 8 (by decide)]
      simp only [rows, hrow, ih (off + 56) (by omega) (by omega)]
  have table := hrows (g 32 8) (g 56 2) (Nat.le_refl _) (Nat.le_refl _)
  unfold parseWith parseUnder checkHeader
  simp only [fixed 32 8 (by decide), fixed 56 2 (by decide), fixed 24 8 (by decide),
    fixed 0 4 (by decide), fixed 4 1 (by decide), fixed 5 1 (by decide), fixed 6 1 (by decide),
    fixed 16 2 (by decide), fixed 18 2 (by decide), fixed 20 4 (by decide),
    fixed 52 2 (by decide), fixed 54 2 (by decide), table]

/-- A file that has a given size and agrees with a byte accessor on the header prefix parses as
that accessor does. Kernel proofs pass an accessor the kernel evaluates cheaply (for instance one
reading a little-endian number, `ConcreteChecks.NativeImage.ElfControls`). -/
theorem parse_of_get {bytes : ByteArray} {get : Nat → Option UInt8} {n : Nat} {h : Headers}
    (hsize : bytes.size = n)
    (agree : ∀ i, i < max 64 (readLEFrom get 32 8 + readLEFrom get 56 2 * 56) →
      bytes.data[i]? = get i)
    (parsed : parseWith p n (readLEFrom get) = .ok h) :
    parse p bytes = .ok ⟨bytes, p, h⟩ := by
  have fields : ∀ i k, i + k ≤ max 64 (readLEFrom get 32 8 + readLEFrom get 56 2 * 56) →
      readLE bytes i k = readLEFrom get i k :=
    fun i k hk => readLE_eq_of_get fun j _ hj => agree j (by omega)
  simp only [parse, hsize, parseWith_congr fields, parsed]
  rfl

/-- An accepted header prefix gives an accepted image for every file of that size that starts with
it: the kernel decides the prefix's parse, and this lemma carries it to the whole file. -/
theorem parse_ok_of_get {bytes : ByteArray} {get : Nat → Option UInt8} {n : Nat}
    (hsize : bytes.size = n)
    (agree : ∀ i, i < max 64 (readLEFrom get 32 8 + readLEFrom get 56 2 * 56) →
      bytes.data[i]? = get i)
    (accepted : (parseWith p n (readLEFrom get)).isOk = true) :
    ∃ h, parse p bytes = .ok ⟨bytes, p, h⟩ ∧ parseWith p n (readLEFrom get) = .ok h := by
  cases hp : parseWith p n (readLEFrom get) with
  | error e => simp [hp, Except.isOk, Except.toBool] at accepted
  | ok h => exact ⟨h, parse_of_get hsize agree hp, rfl⟩

end Soundness

section ImageLemmas

variable {p : Profile} {bytes : ByteArray} {img : Image}

theorem parse_headers (ok : parse p bytes = .ok img) :
    parseWith p bytes.size (readLE bytes) = .ok img.headers ∧ img.bytes = bytes ∧ img.profile = p := by
  unfold parse at ok
  cases hp : parseWith p bytes.size (readLE bytes) with
  | error e => simp [hp, Except.map] at ok
  | ok h =>
    simp only [hp, Except.map, Except.ok.injEq] at ok
    subst ok
    exact ⟨rfl, rfl, rfl⟩

/-- The rows of an accepted image's program-header table. -/
abbrev tableRows (bytes : ByteArray) : List Phdr :=
  rows (readLE bytes) (readLE bytes 32 8) (readLE bytes 56 2)

theorem parse_facts (ok : parse p bytes = .ok img) :
    ParseFacts p bytes.size (readLE bytes) img.headers :=
  parseWith_facts (parse_headers ok).1

/-- **The profile an image was accepted for is well formed**, so every address the reader accepts
is below `2^64` (`parse_pageEnd_lt`). -/
theorem parse_profile (ok : parse p bytes = .ok img) : p.WellFormed :=
  (parse_facts ok).header.profile

/-- **The header table of an accepted image** is nonempty, at most 65536 bytes and one profile
page (the bounds of `load_elf_phdrs`), and inside the file. -/
theorem parse_phnum (ok : parse p bytes = .ok img) :
    0 < img.headers.phnum ∧ img.headers.phnum * 56 ≤ 65536 ∧ img.headers.phnum * 56 ≤ p.pageSize ∧
      img.headers.phoff + img.headers.phnum * 56 ≤ bytes.size := by
  have f := parse_facts ok
  rw [f.phnum, f.phoff]
  exact ⟨f.header.phnumPos, f.header.tableBound.1, f.header.tableBound.2, f.header.tableInFile.2⟩

/-- **Parsed segments are exactly the file's `PT_LOAD` rows.** -/
theorem parse_segments (ok : parse p bytes = .ok img) :
    img.segments = (tableRows bytes).filterMap Phdr.load? :=
  parseWith_segments (parse_headers ok).1

/-- Each segment of an accepted image satisfies the segment rules; in particular its file bytes
`[p_offset, p_offset + p_filesz)` lie in the file. -/
theorem parse_segment_valid (ok : parse p bytes = .ok img) :
    ∀ s ∈ img.segments, Segment.Valid p bytes.size s :=
  parseWith_valid (parse_headers ok).1

/-- Every mapped page of an accepted image is below `2^64`. -/
theorem parse_pageEnd_lt (ok : parse p bytes = .ok img) :
    ∀ s ∈ img.segments, s.pageEnd p.pageSize < 2 ^ 64 := fun s hs =>
  Nat.lt_of_le_of_lt (parse_segment_valid ok s hs).belowLimit (parse_profile ok).below64

theorem parse_pairwise_disjoint (ok : parse p bytes = .ok img) :
    img.segments.Pairwise (fun a b => a.pageEnd img.page ≤ b.pageStart img.page) := by
  have ⟨h, _, hp⟩ := parse_headers ok
  simp only [Image.page, hp]
  exact parseWith_pairwise_disjoint h

theorem parse_entry (ok : parse p bytes = .ok img) :
    ∃ s ∈ img.segments, s.executable = true ∧ s.address ≤ img.entry ∧
      img.entry < s.address + s.fileSize :=
  parseWith_entry (parse_headers ok).1

/-- **The `PT_GNU_STACK` row** is the table's only one, and it asks for a read-write stack. -/
theorem parse_stack (ok : parse p bytes = .ok img) :
    img.headers.stack ∈ tableRows bytes ∧ img.headers.stack.type = PT_GNU_STACK ∧
      img.headers.stack.flags = 6 ∧
      ∀ r ∈ tableRows bytes, r.type = PT_GNU_STACK → r = img.headers.stack := by
  have f := parse_facts ok
  have ⟨hm, ht, hu⟩ := single?_some f.stack
  exact ⟨hm, ht, (scan_ok f.scan _ hm).2 ht, hu⟩

/-- **The image is static and has no property note**: every row of its table is of a type the
reader accepts, so none is `PT_INTERP`, `PT_DYNAMIC` or `PT_GNU_PROPERTY`. -/
theorem parse_row_types (ok : parse p bytes = .ok img) :
    ∀ r ∈ tableRows bytes, r.type = PT_NULL ∨ r.type = PT_LOAD ∨ r.type = PT_GNU_STACK ∨
      r.type = PT_PHDR ∨ r.type = PT_TLS ∨ r.type = PT_NOTE ∨ r.type = PT_GNU_EH_FRAME ∨
      r.type = PT_GNU_RELRO := fun r hr =>
  (scan_rows (parse_facts ok).scan r hr).elim fun _ hrow => checkRow_type hrow

/-- **The `PT_PHDR` row**, if the table has one, is its only one and describes exactly the mapped
header table; otherwise the table has none. -/
theorem parse_phdrRow (ok : parse p bytes = .ok img) :
    (∀ r ∈ tableRows bytes, r.type = PT_PHDR → img.headers.phdrRow = some r) ∧
    ∀ r, img.headers.phdrRow = some r →
      r ∈ tableRows bytes ∧ r.type = PT_PHDR ∧ r.offset = img.headers.phoff ∧
        r.vaddr = img.headers.phdrAddress ∧ r.filesz = img.headers.phnum * 56 ∧
        r.memsz = img.headers.phnum * 56 := by
  have f := parse_facts ok
  have hok := f.phdrRowOk
  constructor
  · intro r hr ht
    cases hrow : img.headers.phdrRow with
    | none => exact absurd ht (single?_none (hrow ▸ f.phdrRow) r hr)
    | some r' =>
      have ⟨_, _, hu⟩ := single?_some (hrow ▸ f.phdrRow)
      rw [hu r hr ht]
  · intro r hrow
    have ⟨hm, ht, _⟩ := single?_some (hrow ▸ f.phdrRow)
    rw [hrow] at hok
    simp only [phdrRowOk, Bool.and_eq_true, beq_iff_eq] at hok
    exact ⟨hm, ht, hok.1.1.1, hok.1.1.2, hok.1.2, hok.2⟩

theorem eq_of_pairwise_disjoint {page addr : Nat} :
    ∀ {l : List Segment}, l.Pairwise (fun a b => a.pageEnd page ≤ b.pageStart page) →
      ∀ {s t : Segment}, s ∈ l → t ∈ l → s.pagesContain page addr = true →
        t.pagesContain page addr = true → s = t
  | [], _, _, _, hs, _, _, _ => absurd hs List.not_mem_nil
  | a :: rest, hp, s, t, hs, ht, cs, ct => by
    have ⟨ha, hr⟩ := List.pairwise_cons.mp hp
    rcases List.mem_cons.mp hs with rfl | hs' <;> rcases List.mem_cons.mp ht with rfl | ht'
    · rfl
    · have := ha t ht'
      simp only [Segment.pagesContain, decide_eq_true_eq] at cs ct
      omega
    · have := ha s hs'
      simp only [Segment.pagesContain, decide_eq_true_eq] at cs ct
      omega
    · exact eq_of_pairwise_disjoint hr hs' ht' cs ct

/-- **The load map is a function of the address**: the segment found at an address is the unique
segment whose pages contain it, whatever order a loader maps them in. -/
theorem segmentAt_eq_some_iff (ok : parse p bytes = .ok img) {addr : Nat} {s : Segment} :
    img.segmentAt addr = some s ↔ s ∈ img.segments ∧ s.pagesContain img.page addr = true := by
  rw [Image.segmentAt_def]
  constructor
  · intro h
    have hc := List.find?_some h
    exact ⟨List.mem_of_find?_eq_some h, hc⟩
  · intro ⟨hm, hc⟩
    cases hf : img.segments.find? (fun t => t.pagesContain img.page addr) with
    | none =>
      have := List.find?_eq_none.mp hf s hm
      simp [hc] at this
    | some t =>
      have htc := List.find?_some hf
      exact congrArg some (eq_of_pairwise_disjoint (parse_pairwise_disjoint ok)
        (List.mem_of_find?_eq_some hf) hm htc hc)

theorem byteAt_eq_none_iff {addr : Nat} :
    img.byteAt addr = none ↔ ∀ s ∈ img.segments, s.pagesContain img.page addr = false := by
  simp only [Image.byteAt_def, Option.map_eq_none_iff, Image.segmentAt_def, List.find?_eq_none]
  constructor
  · intro h s hs
    simpa using h s hs
  · intro h s hs
    simp [h s hs]

/-- **The loaded bytes of a segment are its file bytes**: an address in the file-backed part of a
segment holds the file byte at the same distance from `p_offset`. -/
theorem byteAt_file (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    {addr : Nat} (lo : s.address ≤ addr) (hi : addr < s.address + s.fileSize) :
    ∃ hb : s.fileOffset + (addr - s.address) < bytes.size,
      img.byteAt addr = some bytes[s.fileOffset + (addr - s.address)] := by
  have v := parse_segment_valid ok s hs
  have ⟨_, hbytes, hprof⟩ := parse_headers ok
  have hpage : img.page = p.pageSize := by simp [Image.page, hprof]
  have hin : s.fileOffset + (addr - s.address) < bytes.size := by have := v.inFile; omega
  refine ⟨hin, ?_⟩
  have hcontains : s.pagesContain img.page addr = true :=
    Segment.pagesContain_of_mem lo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
  have hat := (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩
  have hmod : s.address % p.pageSize ≤ s.fileOffset := by
    rw [v.congruent]; exact Nat.mod_le _ _
  have hle : s.address % p.pageSize ≤ s.address := Nat.mod_le _ _
  have hoff : s.fileOffset - s.address % p.pageSize + (addr - s.pageStart p.pageSize) =
      s.fileOffset + (addr - s.address) := by
    unfold Segment.pageStart; omega
  simp only [Image.byteAt_def, hat, Option.map_some, Segment.loadedByte, hpage, hoff, Image.get, hbytes]
  have hne : s.fileSize ≠ 0 := by omega
  have hlt : s.fileOffset + (addr - s.address) < s.fileOffset + s.fileSize := by omega
  simp [hne, hlt, hin, ByteArray.getElem_eq_getElem_data]

/-- With BSS, every byte of a segment's pages past its file bytes reads zero, up to the end of its
last page (the kernel's `padzero` and the anonymous pages `vm_brk_flags` maps). -/
theorem byteAt_bss_page (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    (bss : s.fileSize < s.memorySize) {addr : Nat} (lo : s.address + s.fileSize ≤ addr)
    (hi : addr < s.pageEnd p.pageSize) :
    img.byteAt addr = some 0 := by
  have v := parse_segment_valid ok s hs
  have ⟨_, _, hprof⟩ := parse_headers ok
  have hpage : img.page = p.pageSize := by simp [Image.page, hprof]
  have hcontains : s.pagesContain img.page addr = true := by
    simp only [Segment.pagesContain, hpage, Segment.pageStart, decide_eq_true_eq]
    have := Nat.mod_le s.address p.pageSize
    omega
  have hat := (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩
  have hmod : s.address % p.pageSize ≤ s.fileOffset := by
    rw [v.congruent]; exact Nat.mod_le _ _
  have hle : s.address % p.pageSize ≤ s.address := Nat.mod_le _ _
  simp only [Image.byteAt_def, hat, Option.map_some, Segment.loadedByte, hpage, Option.some.injEq]
  have hoff : ¬(s.fileOffset - s.address % p.pageSize + (addr - s.pageStart p.pageSize) <
      s.fileOffset + s.fileSize) := by
    unfold Segment.pageStart; omega
  have hsz : s.fileSize ≠ s.memorySize := by omega
  simp [hoff, hsz]

/-- Past the file bytes, up to `p_memsz`, a segment holds zeros (BSS). -/
theorem byteAt_bss (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    {addr : Nat} (lo : s.address + s.fileSize ≤ addr) (hi : addr < s.address + s.memorySize) :
    img.byteAt addr = some 0 :=
  byteAt_bss_page ok hs (by omega) lo
    (Nat.lt_of_lt_of_le hi (by unfold Segment.pageEnd Segment.endAddress; omega))

/-- **The memory at `AT_PHDR` holds the program-header table the reader parsed**: each of its
`56 * e_phnum` bytes is the file byte at the same distance from `e_phoff`, and is readable. -/
theorem parse_phdr_bytes (ok : parse p bytes = .ok img) {k : Nat} (hk : k < img.headers.phnum * 56) :
    ∃ hb : img.headers.phoff + k < bytes.size,
      img.byteAt (img.headers.phdrAddress + k) = some bytes[img.headers.phoff + k] ∧
        img.readableAt (img.headers.phdrAddress + k) = true := by
  have f := parse_facts ok
  obtain ⟨-, s, hs, lo, hi, ha⟩ := headerTableAddress_some f.table
  have v := parse_segment_valid ok s hs
  have hlo : s.address ≤ img.headers.phdrAddress + k := by omega
  have hhi : img.headers.phdrAddress + k < s.address + s.fileSize := by omega
  obtain ⟨hb, hbyte⟩ := byteAt_file ok hs hlo hhi
  have hidx : s.fileOffset + (img.headers.phdrAddress + k - s.address) = img.headers.phoff + k := by
    omega
  have hcontains : s.pagesContain img.page (img.headers.phdrAddress + k) = true :=
    Segment.pagesContain_of_mem hlo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
  refine ⟨hidx ▸ hb, ?_, ?_⟩
  · rw [hbyte]; congr 1; simp only [hidx]
  · simp [Image.readableAt, (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩, v.readable]

/-- The reader's `AT_PHDR` is the kernel's (`linuxPhdrAddr`, Linux v6.12). -/
theorem parse_phdrAddress (ok : parse p bytes = .ok img) :
    img.headers.phdrAddress = linuxPhdrAddr img.headers.phoff img.segments :=
  parseWith_phdrAddress (parse_headers ok).1

/-- Every `PT_TLS` row of the table is the one the reader records; so with none recorded, the
table has none. -/
theorem parse_tls_row (ok : parse p bytes = .ok img) :
    ∀ r ∈ tableRows bytes, r.type = PT_TLS → img.headers.tls = some r := by
  have f := parse_facts ok
  intro r hr ht
  cases htls : img.headers.tls with
  | none => exact absurd ht (single?_none (htls ▸ f.tls) r hr)
  | some t =>
    have ⟨_, _, hu⟩ := single?_some (htls ▸ f.tls)
    rw [hu r hr ht]

/-- **The `PT_TLS` row**, if any, is the table's only one; its initialization image is loaded from
the file at `p_vaddr`, readable; its alignment is 0, 1 or a power of two that `p_vaddr` meets; and
its sizes cannot overflow 64 bits. -/
theorem parse_tls (ok : parse p bytes = .ok img) {t : Phdr} (ht : img.headers.tls = some t) :
    t ∈ tableRows bytes ∧ t.type = PT_TLS ∧ (∀ r ∈ tableRows bytes, r.type = PT_TLS → r = t) ∧
      t.filesz ≤ t.memsz ∧ t.memsz + t.align < 2 ^ 64 ∧
      (t.align ≤ 1 ∨ (∃ k, k < 64 ∧ t.align = 2 ^ k) ∧ t.vaddr % t.align = 0) ∧
      ∀ k, k < t.filesz → ∃ hb : t.offset + k < bytes.size,
        img.byteAt (t.vaddr + k) = some bytes[t.offset + k] ∧
          img.readableAt (t.vaddr + k) = true := by
  have f := parse_facts ok
  have ⟨hm, hty, hu⟩ := single?_some (ht ▸ f.tls)
  have hok := f.tlsOk
  rw [ht] at hok
  simp only [Option.all_some, tlsOk, Bool.and_eq_true, decide_eq_true_eq, Bool.or_eq_true,
    beq_iff_eq, List.any_eq_true, Segment.holdsImage] at hok
  obtain ⟨⟨⟨hsz, hlim⟩, halign⟩, s, hs, ⟨hfo, hva, hdist, hend⟩⟩ := hok
  have below := (parse_profile ok).below64
  refine ⟨hm, hty, hu, hsz, by omega, ?_, ?_⟩
  · rcases halign with h | ⟨h2, hmod⟩
    · exact .inl h
    · exact .inr ⟨isPow2_iff.mp h2, hmod⟩
  · intro k hk
    have v := parse_segment_valid ok s hs
    have hlo : s.address ≤ t.vaddr + k := by omega
    obtain ⟨hb, hbyte⟩ := byteAt_file ok hs (addr := t.vaddr + k) hlo (by omega)
    have hidx : s.fileOffset + (t.vaddr + k - s.address) = t.offset + k := by omega
    have hcontains : s.pagesContain img.page (t.vaddr + k) = true :=
      Segment.pagesContain_of_mem hlo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
    exact ⟨hidx ▸ hb, by rw [hbyte]; congr 1; simp only [hidx],
      by simp [Image.readableAt, (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩, v.readable]⟩

/-- The entry address is mapped executable. -/
theorem entry_executable (ok : parse p bytes = .ok img) : img.executableAt img.entry = true := by
  obtain ⟨s, hs, hx, lo, hi⟩ := parse_entry ok
  have v := parse_segment_valid ok s hs
  have hcontains : s.pagesContain img.page img.entry = true :=
    Segment.pagesContain_of_mem lo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
  simp [Image.executableAt_def, (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩, hx]

/-- No mapped address is both writable and executable. -/
theorem wxorx (ok : parse p bytes = .ok img) (addr : Nat) :
    ¬(img.writableAt addr = true ∧ img.executableAt addr = true) := by
  intro ⟨hw, hx⟩
  rw [Image.executableAt_def] at hx
  unfold Image.writableAt at hw
  cases hat : img.segmentAt addr with
  | none => simp [hat] at hw
  | some s =>
    simp only [hat, Option.any_some] at hw hx
    have hs := ((segmentAt_eq_some_iff ok).mp hat).1
    exact (parse_segment_valid ok s hs).wxorx ⟨hw, hx⟩

/-! ### Instruction fetch -/

/-- **A fetch from an executable segment's file bytes reads the file**: the byte at `addr` is the
file byte at the same distance from `p_offset`. -/
theorem codeByte_file (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    (hx : s.executable = true) {addr : Nat} (lo : s.address ≤ addr) (hi : addr < s.address + s.fileSize) :
    ∃ hb : s.fileOffset + (addr - s.address) < bytes.size,
      img.codeByte addr = some bytes[s.fileOffset + (addr - s.address)] := by
  obtain ⟨hb, hbyte⟩ := byteAt_file ok hs lo hi
  have v := parse_segment_valid ok s hs
  have hcontains : s.pagesContain img.page addr = true :=
    Segment.pagesContain_of_mem lo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
  have hexec : img.executableAt addr = true := by
    simp [Image.executableAt_def, (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩, hx]
  exact ⟨hb, by simp [Image.codeByte_def, hexec, hbyte]⟩

/-- A fetched byte is a loaded byte at an executable address. -/
theorem codeByte_some {addr : Nat} {b : UInt8} (h : img.codeByte addr = some b) :
    img.executableAt addr = true ∧ img.byteAt addr = some b := by
  rw [Image.codeByte_def] at h
  split at h
  · exact ⟨by assumption, h⟩
  · contradiction

/-- A successful fetch reads each byte at its address. -/
theorem fetch_some {addr n : Nat} {l : List UInt8} (h : img.fetch addr n = some l) :
    l.length = n ∧ ∀ k, k < n → img.codeByte (addr + k) = l[k]? := by
  induction n generalizing addr l with
  | zero => simp only [Image.fetch_zero, Option.some.injEq] at h; subst h; simp
  | succ n ih =>
    simp only [Image.fetch_succ, bind, Option.bind] at h
    cases hb : img.codeByte addr with
    | none => simp [hb] at h
    | some b =>
      cases hr : img.fetch (addr + 1) n with
      | none => simp [hb, hr] at h
      | some rest =>
        simp only [hb, hr, pure, Option.some.injEq] at h
        subst h
        have ⟨hlen, hget⟩ := ih hr
        refine ⟨by simp [hlen], fun k hk => ?_⟩
        cases k with
        | zero => simpa using hb
        | succ k =>
          have := hget k (by omega)
          rw [show addr + (k + 1) = addr + 1 + k by omega, this]
          rfl

/-- **Instruction bytes are bound to the image**: `n` bytes fetched inside an executable segment's
file bytes are the file's bytes from the same distance into `p_offset`. -/
theorem fetch_file (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    (hx : s.executable = true) {addr n : Nat} (lo : s.address ≤ addr)
    (hi : addr + n ≤ s.address + s.fileSize) :
    ∃ l, img.fetch addr n = some l ∧ l.length = n ∧
      ∀ k, k < n → l[k]? = bytes.data[s.fileOffset + (addr - s.address) + k]? := by
  induction n generalizing addr with
  | zero => exact ⟨[], rfl, rfl, fun k hk => absurd hk (Nat.not_lt_zero _)⟩
  | succ n ih =>
    obtain ⟨hb, hbyte⟩ := codeByte_file ok hs hx lo (by omega)
    obtain ⟨rest, hrest, hlen, hget⟩ := ih (addr := addr + 1) (by omega) (by omega)
    refine ⟨bytes[s.fileOffset + (addr - s.address)] :: rest, ?_, by simp [hlen], ?_⟩
    · simp [Image.fetch_succ, hbyte, hrest]
    · intro k hk
      cases k with
      | zero => simp [ByteArray.getElem_eq_getElem_data]
      | succ k =>
        rw [List.getElem?_cons_succ, hget k (by omega)]
        congr 1
        omega

/-- The entry's first byte is fetched from the file. -/
theorem entry_fetch (ok : parse p bytes = .ok img) :
    ∃ s ∈ img.segments, ∃ hb : s.fileOffset + (img.entry - s.address) < bytes.size,
      img.codeByte img.entry = some bytes[s.fileOffset + (img.entry - s.address)] := by
  obtain ⟨s, hs, hx, lo, hi⟩ := parse_entry ok
  exact ⟨s, hs, codeByte_file ok hs hx lo hi⟩

end ImageLemmas

/-! Equation owner lines (import fidelity, `scripts/checks/compiler/import_fidelity.sh`). -/
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Elf64.Phdr.toSegment.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Elf64.Segment.executable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Elf64.Segment.writable.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Elf64.readLE.eq_1
#guard_msgs (drop info) in #print axioms Concrete.NativeImage.Elf64.arm64Profiles.eq_1

end Concrete.NativeImage.Elf64
