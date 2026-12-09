/-
Portions of this file are adapted from NoCompiler (https://github.com/h5i-dev/NoCompiler), commit
3b788e97279253f0fe925c74255aa281d9b0831c, file lean/NoCompiler/Deployment/ELF.lean, licensed under
the Apache License, Version 2.0 (see LICENSE and NOTICE). Modified by the Concrete authors: the
reader is target-independent (profile parameter, no RV64 imports, no fixed instruction width at the
entry), refusals are typed, PT_LOAD segments must be page-disjoint, PT_TLS is recorded, the
remaining ELF64 header fields are checked, and the soundness lemmas below are new.
-/

/-!
# ELF64 little-endian reader for static Linux executables (R-0754, round 1)

The final-image checker reads the published executable itself. This module turns its bytes into
the section-free view a Linux loader maps: the program headers, the `PT_LOAD` segments, the entry
point and the loaded memory image. Sections, symbols and relocations are never read. Everything
here is pure, total and structurally recursive (no fuel, no well-founded recursion), so the kernel
can replay it.

Accepted images: ELF64, little-endian, version 1, `ET_EXEC`, the profile's `e_machine`, with a
program-header table of 56-byte entries inside the file. Program headers: `PT_LOAD` segments that
are readable, never writable and executable at once, file-backed inside the file, with
`p_vaddr ≡ p_offset` modulo the page size, above the first page and below the user limit, in
ascending order and page-disjoint (no two share a page); `PT_GNU_STACK` exactly once and
read-write; `PT_PHDR` at most once and agreeing with the mapped header table; `PT_TLS` at most
once, recorded for the start-up model; `PT_NOTE`, `PT_GNU_EH_FRAME`, `PT_GNU_RELRO` and
`PT_GNU_PROPERTY` inside the file. Any other header refuses the image, in particular `PT_INTERP`
and `PT_DYNAMIC`. The entry point lies in the file-backed bytes of an executable segment; its
alignment and decoding belong to the target's ISA.

The loaded image follows the Linux v6.12 `binfmt_elf` page rules NoCompiler's loader model
encodes: a segment maps whole pages, the bytes of its first page before `p_vaddr` and (without
BSS) of its last page after the segment come from the file, and with BSS the rest of the last
file-backed page and every later page read zero. Because segments are page-disjoint, the order
in which a loader maps them does not matter (`segmentAt_eq_some_iff`).

Soundness lemmas (all for `parse p bytes = .ok img`): `parse_segments` (the segments are exactly
the `PT_LOAD` rows decoded from the file's program-header table, in order), `parse_segment_valid`
(each is inside the file and satisfies the segment rules), `parse_pairwise_disjoint` (overlaps are
rejected), `segmentAt_eq_some_iff` and `byteAt_eq_none_iff` (the load map is a function of the
address, independent of mapping order), `byteAt_file` and `byteAt_bss` (the loaded bytes of a
segment are its file bytes, then zeros), and `parse_entry` (the entry lies in an executable
segment's file bytes). `parseWith_congr` lets kernel proofs replay the parse from the header
prefix and the file size alone.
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

theorem readLE_congr {a b : ByteArray} {off count : Nat}
    (agree : ∀ i, off ≤ i → i < off + count → a.data[i]? = b.data[i]?) :
    readLE a off count = readLE b off count :=
  readLE_eq_of_get agree

/-! ## Target profile -/

/-- What the reader needs from a target: its `e_machine`, the page size of the modeled Linux
loader and the exclusive upper bound of user addresses. -/
structure Profile where
  machine : Nat
  pageSize : Nat
  userLimit : Nat
  deriving DecidableEq, Repr

/-- `EM_X86_64`, 4 KiB pages, 47-bit user addresses. -/
def x86_64Linux : Profile := ⟨62, 4096, 2 ^ 47⟩

/-- `EM_AARCH64`, 4 KiB pages, 48-bit user addresses. Images linked for 64 KiB maximum pages
also satisfy the 4 KiB rules; a 16 or 64 KiB kernel is a separate profile. -/
def aarch64Linux : Profile := ⟨183, 4096, 2 ^ 48⟩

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

def readable (s : Segment) : Bool := s.flags.testBit 2
def writable (s : Segment) : Bool := s.flags.testBit 1
def executable (s : Segment) : Bool := s.flags.testBit 0

/-- The pages the segment maps contain `addr`. -/
def pagesContain (s : Segment) (page addr : Nat) : Bool :=
  decide (s.pageStart page ≤ addr ∧ addr < s.pageEnd page)

/-- `addr` is one of the segment's file-backed bytes. -/
def fileContains (s : Segment) (addr : Nat) : Bool :=
  decide (s.address ≤ addr ∧ addr < s.address + s.fileSize)

/-- `p_align` is 0, 1 or a power of two that `p_vaddr` and `p_offset` agree modulo. -/
def alignOk (s : Segment) : Bool :=
  decide (s.align ≤ 1) || (s.align &&& (s.align - 1) == 0 && s.address % s.align == s.fileOffset % s.align)

/-- The segment rules, as one decidable proposition. -/
structure Valid (p : Profile) (size : Nat) (s : Segment) : Prop where
  nonempty : 0 < s.memorySize
  fileWithinMemory : s.fileSize ≤ s.memorySize
  inFile : s.fileOffset + s.fileSize ≤ size
  aboveFirstPage : p.pageSize ≤ s.address
  belowLimit : s.pageEnd p.pageSize ≤ p.userLimit
  congruent : s.address % p.pageSize = s.fileOffset % p.pageSize
  flagsKnown : s.flags < 8
  readable : s.readable = true
  bssWritable : s.fileSize = s.memorySize ∨ s.writable = true
  wxorx : ¬(s.writable = true ∧ s.executable = true)
  aligned : s.alignOk = true

instance (p : Profile) (size : Nat) (s : Segment) : Decidable (Valid p size s) :=
  if h : 0 < s.memorySize ∧ s.fileSize ≤ s.memorySize ∧ s.fileOffset + s.fileSize ≤ size ∧
      p.pageSize ≤ s.address ∧ s.pageEnd p.pageSize ≤ p.userLimit ∧
      s.address % p.pageSize = s.fileOffset % p.pageSize ∧ s.flags < 8 ∧ s.readable = true ∧
      (s.fileSize = s.memorySize ∨ s.writable = true) ∧ ¬(s.writable = true ∧ s.executable = true) ∧
      s.alignOk = true then
    isTrue ⟨h.1, h.2.1, h.2.2.1, h.2.2.2.1, h.2.2.2.2.1, h.2.2.2.2.2.1, h.2.2.2.2.2.2.1,
      h.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.2.1, h.2.2.2.2.2.2.2.2.2.2⟩
  else
    isFalse fun v => h ⟨v.nonempty, v.fileWithinMemory, v.inFile, v.aboveFirstPage, v.belowLimit,
      v.congruent, v.flagsKnown, v.readable, v.bssWritable, v.wxorx, v.aligned⟩

end Segment

/-- Which segment rule a refused `PT_LOAD` breaks first (diagnostic only). -/
inductive SegmentFault where
  | empty | fileExceedsMemory | outOfFile | firstPage | aboveUserLimit | incongruent
  | unknownFlags | unreadable | readOnlyBss | writableExecutable | badAlignment
  deriving DecidableEq, Repr

def Segment.fault (p : Profile) (size : Nat) (s : Segment) : SegmentFault :=
  if s.memorySize = 0 then .empty
  else if s.memorySize < s.fileSize then .fileExceedsMemory
  else if size < s.fileOffset + s.fileSize then .outOfFile
  else if s.address < p.pageSize then .firstPage
  else if p.userLimit < s.pageEnd p.pageSize then .aboveUserLimit
  else if s.address % p.pageSize ≠ s.fileOffset % p.pageSize then .incongruent
  else if 8 ≤ s.flags then .unknownFlags
  else if !s.readable then .unreadable
  else if s.fileSize ≠ s.memorySize ∧ !s.writable then .readOnlyBss
  else if s.writable ∧ s.executable then .writableExecutable
  else .badAlignment

/-! ## Refusals -/

/-- Why the reader refuses an image. Indices count program-header rows from 0 in file order;
`overlap` names two consecutive `PT_LOAD` rows. -/
inductive Refusal where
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
  | duplicateHeader (index : Nat)
  | missingStackHeader
  | noLoadSegment
  | overlap (first second : Nat)
  | entryNotExecutable (entry : Nat)
  | headerTableNotMapped
  | badPhdrHeader
  deriving DecidableEq, Repr

/-! ## The parsed image -/

/-- The loader-relevant metadata of an accepted image, independent of its payload bytes.
`segments` are the `PT_LOAD` rows in file order; `phdrAddress` is where the header table is mapped
(`AT_PHDR`); `tls` is the `PT_TLS` row, if any. -/
structure Headers where
  entry : Nat
  phoff : Nat
  phnum : Nat
  phdrAddress : Nat
  segments : List Segment
  tls : Option Phdr
  deriving DecidableEq, Repr

/-- What the row scan collects: the loads in order and the `PT_GNU_STACK`, `PT_PHDR` and `PT_TLS`
rows seen. -/
structure Scan where
  loads : List Segment
  stack : Bool
  phdr : Option Phdr
  tls : Option Phdr
  deriving DecidableEq, Repr

/-- A metadata row that maps nothing must lie in the file and describe no more file bytes than
memory bytes. -/
def metadataInFile (size : Nat) (h : Phdr) : Bool :=
  decide (h.offset + h.filesz ≤ size ∧ h.filesz ≤ h.memsz)

/-- Check one row that is not a `PT_LOAD`, at index `i`. It never touches the loads. -/
def scanOther (size : Nat) (i : Nat) (acc : Scan) (h : Phdr) : Except Refusal Scan :=
  if h.type = PT_NULL then .ok acc
  else if h.type = PT_DYNAMIC ∨ h.type = PT_INTERP then .error (.dynamicLinking i)
  else if h.type = PT_GNU_STACK then
    if acc.stack then .error (.duplicateHeader i)
    else if h.flags = 6 then .ok { acc with stack := true }
    else .error (.stackHeader i)
  else if h.type = PT_PHDR then
    if acc.phdr.isSome then .error (.duplicateHeader i)
    else .ok { acc with phdr := some h }
  else if h.type = PT_TLS then
    if acc.tls.isSome then .error (.duplicateHeader i)
    else if metadataInFile size h then .ok { acc with tls := some h }
    else .error (.metadataOutOfFile i)
  else if h.type = PT_NOTE ∨ h.type = PT_GNU_EH_FRAME ∨ h.type = PT_GNU_RELRO ∨
      h.type = PT_GNU_PROPERTY then
    if metadataInFile size h then .ok acc
    else .error (.metadataOutOfFile i)
  else .error (.unsupportedHeader i h.type)

/-- Check the rows from index `i` on, collecting into `acc`. Structural on the row list. -/
def scan (p : Profile) (size : Nat) : Nat → Scan → List Phdr → Except Refusal Scan
  | _, acc, [] => .ok acc
  | i, acc, h :: rest =>
    if h.type = PT_LOAD then
      if Segment.Valid p size h.toSegment then
        scan p size (i + 1) { acc with loads := acc.loads ++ [h.toSegment] } rest
      else .error (.badSegment i (h.toSegment.fault p size))
    else match scanOther size i acc h with
      | .ok acc' => scan p size (i + 1) acc' rest
      | .error e => .error e

/-- Consecutive loads are page-disjoint and ascending; returns the first offending pair (as
indices into the load list). -/
def firstOverlap (page : Nat) : Nat → List Segment → Option (Nat × Nat)
  | i, a :: b :: rest =>
    if a.pageEnd page ≤ b.pageStart page then firstOverlap page (i + 1) (b :: rest)
    else some (i, i + 1)
  | _, _ => none

/-- Where the header table is mapped: the unique load whose file bytes hold the whole table. -/
def headerTableAddress (phoff tableSize : Nat) (loads : List Segment) : Option Nat :=
  match loads.filter (fun s => decide (s.fileOffset ≤ phoff ∧ phoff + tableSize ≤ s.fileOffset + s.fileSize)) with
  | [s] => some (s.address + (phoff - s.fileOffset))
  | _ => none

/-- A `PT_PHDR` row, if present, describes exactly the mapped header table. -/
def phdrRowOk (phoff tableSize address : Nat) : Option Phdr → Bool
  | none => true
  | some h => h.offset == phoff && h.vaddr == address && h.filesz == tableSize && h.memsz == tableSize

/-- The ELF header checks, in order. -/
def checkHeader (p : Profile) (size : Nat) (field : Nat → Nat → Nat) : Except Refusal Unit := do
  if size < 64 then throw .truncated
  if field 0 4 ≠ 0x464c457f then throw .badMagic
  if field 4 1 ≠ 2 then throw .notElf64
  if field 5 1 ≠ 1 then throw .notLittleEndian
  if field 6 1 ≠ 1 then throw .badIdentVersion
  if field 16 2 ≠ 2 then throw (.notExecutable (field 16 2))
  if field 18 2 ≠ p.machine then throw (.wrongMachine (field 18 2))
  if field 20 4 ≠ 1 then throw .badVersion
  if field 52 2 ≠ 64 ∨ field 54 2 ≠ 56 then throw .badHeaderSize
  let phoff := field 32 8
  let phnum := field 56 2
  if phnum = 0 ∨ phoff < 64 ∨ size < phoff + phnum * 56 then throw .badProgramHeaderTable

/-- Parse a static ELF64 executable from its size and a little-endian reader. Only the ELF header
and the program-header table are read. -/
def parseWith (p : Profile) (size : Nat) (field : Nat → Nat → Nat) : Except Refusal Headers := do
  checkHeader p size field
  let phoff := field 32 8
  let phnum := field 56 2
  let entry := field 24 8
  let found ← scan p size 0 ⟨[], false, none, none⟩ (rows field phoff phnum)
  if !found.stack then throw .missingStackHeader
  if found.loads.isEmpty then throw .noLoadSegment
  match firstOverlap p.pageSize 0 found.loads with
  | some (i, j) => throw (.overlap i j)
  | none => pure ()
  if !found.loads.any (fun s => s.executable && s.fileContains entry) then
    throw (.entryNotExecutable entry)
  let some address := headerTableAddress phoff (phnum * 56) found.loads
    | throw .headerTableNotMapped
  if !phdrRowOk phoff (phnum * 56) address found.phdr then throw .badPhdrHeader
  return ⟨entry, phoff, phnum, address, found.loads, found.tls⟩

/-- An accepted image: its bytes, the profile it was read for and its headers. -/
structure Image where
  bytes : ByteArray
  profile : Profile
  headers : Headers

/-- Parse an image, retaining its bytes for the load map. -/
def parse (p : Profile) (bytes : ByteArray) : Except Refusal Image :=
  (parseWith p bytes.size (readLE bytes)).map fun h => ⟨bytes, p, h⟩

/-! ## The loaded memory image -/

namespace Image

def segments (img : Image) : List Segment := img.headers.segments
def entry (img : Image) : Nat := img.headers.entry
def page (img : Image) : Nat := img.profile.pageSize

/-- The segment whose pages contain `addr`. -/
def segmentAt (img : Image) (addr : Nat) : Option Segment :=
  img.segments.find? (fun s => s.pagesContain img.page addr)

/-- The byte a mapped segment holds at `addr` (Linux page rules, see the module comment). -/
def Segment.loadedByte (bytes : ByteArray) (page : Nat) (s : Segment) (addr : Nat) : UInt8 :=
  let offset := s.fileOffset - s.address % page + (addr - s.pageStart page)
  if s.fileSize ≠ 0 ∧ (s.fileSize = s.memorySize ∨ offset < s.fileOffset + s.fileSize) then
    bytes.data[offset]?.getD 0
  else 0

/-- The loaded memory image: the byte at each mapped address, `none` where nothing is mapped. -/
def byteAt (img : Image) (addr : Nat) : Option UInt8 :=
  (img.segmentAt addr).map fun s => Segment.loadedByte img.bytes img.page s addr

def readableAt (img : Image) (addr : Nat) : Bool := (img.segmentAt addr).any Segment.readable
def writableAt (img : Image) (addr : Nat) : Bool := (img.segmentAt addr).any Segment.writable
def executableAt (img : Image) (addr : Nat) : Bool := (img.segmentAt addr).any Segment.executable

end Image

/-! ## Soundness -/

section Soundness

variable {p : Profile} {size : Nat} {field : Nat → Nat → Nat}

theorem scanOther_loads {size i : Nat} {acc acc' : Scan} {h : Phdr}
    (ok : scanOther size i acc h = .ok acc') : acc'.loads = acc.loads := by
  unfold scanOther at ok
  repeat' (split at ok)
  all_goals first | contradiction | (cases ok; rfl)

/-- What a successful scan establishes about its loads. -/
theorem scan_loads {i : Nat} {acc out : Scan} {hs : List Phdr}
    (ok : scan p size i acc hs = .ok out) :
    out.loads = acc.loads ++ hs.filterMap Phdr.load? ∧
      ∀ s ∈ hs.filterMap Phdr.load?, Segment.Valid p size s := by
  induction hs generalizing i acc with
  | nil =>
    simp only [scan, Except.ok.injEq] at ok
    subst ok
    simp
  | cons h rest ih =>
    unfold scan at ok
    by_cases hl : h.type = PT_LOAD
    · simp only [hl, ↓reduceIte] at ok
      by_cases hv : Segment.Valid p size h.toSegment
      · simp only [hv, ↓reduceIte] at ok
        have ⟨e, v⟩ := ih ok
        have hload : h.load? = some h.toSegment := by simp [Phdr.load?, hl]
        refine ⟨by simp [e, hload], ?_⟩
        intro s hs'
        simp only [List.filterMap_cons, hload, List.mem_cons] at hs'
        rcases hs' with rfl | hs'
        · exact hv
        · exact v s hs'
      · simp [hv] at ok
    · have hload : h.load? = none := by simp [Phdr.load?, hl]
      simp only [hl, ↓reduceIte] at ok
      simp only [List.filterMap_cons, hload]
      split at ok
      · next acc' hacc =>
        have ⟨e, v⟩ := ih ok
        exact ⟨by rw [e, scanOther_loads hacc], v⟩
      · contradiction

/-- The header table of an accepted image, and its scan. -/
theorem parseWith_scan {h : Headers} (ok : parseWith p size field = .ok h) :
    ∃ found, scan p size 0 ⟨[], false, none, none⟩ (rows field (field 32 8) (field 56 2)) = .ok found ∧
      h.segments = found.loads ∧ h.entry = field 24 8 ∧ h.phoff = field 32 8 ∧
      h.phnum = field 56 2 ∧ firstOverlap p.pageSize 0 found.loads = none ∧
      found.loads.any (fun s => s.executable && s.fileContains (field 24 8)) = true := by
  unfold parseWith at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  · split at ok
    · contradiction
    · next found hf =>
      refine ⟨found, hf, ?_⟩
      simp only [pure, Except.pure] at ok
      repeat' (split at ok <;> try contradiction)
      all_goals (cases ok; simp_all)

/-- **Parsed segments are exactly the file's `PT_LOAD` rows**, decoded from the program-header
table at `e_phoff`, in file order. -/
theorem parseWith_segments {h : Headers} (ok : parseWith p size field = .ok h) :
    h.segments = (rows field (field 32 8) (field 56 2)).filterMap Phdr.load? := by
  obtain ⟨found, hf, hs, -⟩ := parseWith_scan ok
  rw [hs, (scan_loads hf).1]
  rfl

theorem parseWith_valid {h : Headers} (ok : parseWith p size field = .ok h) :
    ∀ s ∈ h.segments, Segment.Valid p size s := by
  obtain ⟨found, hf, hs, -⟩ := parseWith_scan ok
  rw [hs, (scan_loads hf).1]
  exact (scan_loads hf).2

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
    h.segments.Pairwise (fun a b => a.pageEnd p.pageSize ≤ b.pageStart p.pageSize) := by
  obtain ⟨found, -, hs, -, -, -, hov, -⟩ := parseWith_scan ok
  rw [hs]
  exact firstOverlap_none_pairwise hov

/-- **The entry point lies in the file-backed bytes of an executable segment.** -/
theorem parseWith_entry {h : Headers} (ok : parseWith p size field = .ok h) :
    ∃ s ∈ h.segments, s.executable = true ∧ s.address ≤ h.entry ∧ h.entry < s.address + s.fileSize := by
  obtain ⟨found, -, hs, he, -, -, -, hany⟩ := parseWith_scan ok
  obtain ⟨s, hm, hx⟩ := List.any_eq_true.mp hany
  simp only [Bool.and_eq_true, Segment.fileContains, decide_eq_true_eq] at hx
  exact ⟨s, hs ▸ hm, hx.1, he ▸ hx.2.1, he ▸ hx.2.2⟩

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
  unfold parseWith checkHeader
  simp only [fixed 32 8 (by decide), fixed 56 2 (by decide), fixed 24 8 (by decide),
    fixed 0 4 (by decide), fixed 4 1 (by decide), fixed 5 1 (by decide), fixed 6 1 (by decide),
    fixed 16 2 (by decide), fixed 18 2 (by decide), fixed 20 4 (by decide),
    fixed 52 2 (by decide), fixed 54 2 (by decide), table]

/-- A file that has a given size and agrees with a header prefix parses as that prefix does. -/
theorem parse_of_prefix {bytes header : ByteArray} {n : Nat} {h : Headers}
    (hsize : bytes.size = n)
    (agree : ∀ i, i < max 64 (readLE header 32 8 + readLE header 56 2 * 56) →
      bytes.data[i]? = header.data[i]?)
    (parsed : parseWith p n (readLE header) = .ok h) :
    parse p bytes = .ok ⟨bytes, p, h⟩ := by
  have fields : ∀ i k, i + k ≤ max 64 (readLE header 32 8 + readLE header 56 2 * 56) →
      readLE bytes i k = readLE header i k :=
    fun i k hk => readLE_congr fun j _ hj => agree j (by omega)
  simp only [parse, hsize, parseWith_congr fields, parsed]
  rfl

/-- An accepted header prefix gives an accepted image for every file of that size that starts with
it: the kernel decides the prefix's parse, and this lemma carries it to the whole file. -/
theorem parse_ok_of_prefix {bytes header : ByteArray} {n : Nat}
    (hsize : bytes.size = n)
    (hlen : max 64 (readLE header 32 8 + readLE header 56 2 * 56) ≤ header.size)
    (agree : ∀ i, i < header.size → bytes.data[i]? = header.data[i]?)
    (accepted : (parseWith p n (readLE header)).isOk = true) :
    ∃ h, parse p bytes = .ok ⟨bytes, p, h⟩ ∧ parseWith p n (readLE header) = .ok h := by
  cases hp : parseWith p n (readLE header) with
  | error e => simp [hp, Except.isOk, Except.toBool] at accepted
  | ok h =>
    exact ⟨h, parse_of_prefix hsize (fun i hi => agree i (by omega)) hp, rfl⟩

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

/-- **Parsed segments are exactly the file's `PT_LOAD` rows.** -/
theorem parse_segments (ok : parse p bytes = .ok img) :
    img.segments = (rows (readLE bytes) (readLE bytes 32 8) (readLE bytes 56 2)).filterMap Phdr.load? :=
  parseWith_segments (parse_headers ok).1

/-- Each segment of an accepted image satisfies the segment rules; in particular its file bytes
`[p_offset, p_offset + p_filesz)` lie in the file. -/
theorem parse_segment_valid (ok : parse p bytes = .ok img) :
    ∀ s ∈ img.segments, Segment.Valid p bytes.size s :=
  parseWith_valid (parse_headers ok).1

theorem parse_pairwise_disjoint (ok : parse p bytes = .ok img) :
    img.segments.Pairwise (fun a b => a.pageEnd img.page ≤ b.pageStart img.page) := by
  have ⟨h, _, hp⟩ := parse_headers ok
  simp only [Image.page, hp]
  exact parseWith_pairwise_disjoint h

theorem parse_entry (ok : parse p bytes = .ok img) :
    ∃ s ∈ img.segments, s.executable = true ∧ s.address ≤ img.entry ∧
      img.entry < s.address + s.fileSize :=
  parseWith_entry (parse_headers ok).1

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
  unfold Image.segmentAt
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
  simp only [Image.byteAt, Option.map_eq_none_iff, Image.segmentAt, List.find?_eq_none]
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
  simp only [Image.byteAt, hat, Option.map_some, Image.Segment.loadedByte, hpage, hoff, hbytes]
  have hne : s.fileSize ≠ 0 := by omega
  have hlt : s.fileOffset + (addr - s.address) < s.fileOffset + s.fileSize := by omega
  simp [hne, hlt, hin, ByteArray.getElem_eq_getElem_data]

/-- Past the file bytes, up to `p_memsz`, a segment holds zeros (BSS). -/
theorem byteAt_bss (ok : parse p bytes = .ok img) {s : Segment} (hs : s ∈ img.segments)
    {addr : Nat} (lo : s.address + s.fileSize ≤ addr) (hi : addr < s.address + s.memorySize) :
    img.byteAt addr = some 0 := by
  have v := parse_segment_valid ok s hs
  have ⟨_, _, hprof⟩ := parse_headers ok
  have hpage : img.page = p.pageSize := by simp [Image.page, hprof]
  have hcontains : s.pagesContain img.page addr = true :=
    Segment.pagesContain_of_mem (by omega) (by unfold Segment.endAddress; omega)
  have hat := (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩
  have hmod : s.address % p.pageSize ≤ s.fileOffset := by
    rw [v.congruent]; exact Nat.mod_le _ _
  have hle : s.address % p.pageSize ≤ s.address := Nat.mod_le _ _
  simp only [Image.byteAt, hat, Option.map_some, Image.Segment.loadedByte, hpage, Option.some.injEq]
  have hoff : ¬(s.fileOffset - s.address % p.pageSize + (addr - s.pageStart p.pageSize) <
      s.fileOffset + s.fileSize) := by
    unfold Segment.pageStart; omega
  have hsz : s.fileSize ≠ s.memorySize := by omega
  simp [hoff, hsz]

/-- The entry address is mapped executable and holds the file byte at its offset. -/
theorem entry_executable (ok : parse p bytes = .ok img) : img.executableAt img.entry = true := by
  obtain ⟨s, hs, hx, lo, hi⟩ := parse_entry ok
  have v := parse_segment_valid ok s hs
  have ⟨_, _, hprof⟩ := parse_headers ok
  have hcontains : s.pagesContain img.page img.entry = true :=
    Segment.pagesContain_of_mem lo (by unfold Segment.endAddress; have := v.fileWithinMemory; omega)
  simp [Image.executableAt, (segmentAt_eq_some_iff ok).mpr ⟨hs, hcontains⟩, hx]

/-- No mapped address is both writable and executable. -/
theorem wxorx (ok : parse p bytes = .ok img) (addr : Nat) :
    ¬(img.writableAt addr = true ∧ img.executableAt addr = true) := by
  intro ⟨hw, hx⟩
  unfold Image.writableAt Image.executableAt at *
  cases hat : img.segmentAt addr with
  | none => simp [hat] at hw
  | some s =>
    simp only [hat, Option.any_some] at hw hx
    have hs := ((segmentAt_eq_some_iff ok).mp hat).1
    exact (parse_segment_valid ok s hs).wxorx ⟨hw, hx⟩

end ImageLemmas

end Concrete.NativeImage.Elf64
