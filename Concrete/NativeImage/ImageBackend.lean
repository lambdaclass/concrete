import Concrete.NativeImage.Arm64Check
import Concrete.Interfaces.Carriers

/-!
# The backend an aarch64-linux image's code shows (R-0754, milestone 3, part C)

`imageBackend` reads a backend off an image's bytes, from no label, by the code of the runtime's
`concrete_rt_write_all`: the image checker compares it with one fixed table for each backend
(`Arm64WriteAll.llvmBody`, `lcbBody`) and one for the `write` stub (`writeStub`). `writeAllCode M be B` says the memory
`M` holds that code of `be` at `B`: the whole body, and the `write` stub at the target of its `bl`.
`Holds image be` says that code is at some address, any address, of the image as the loader maps it
under one of the arm64 profiles `check` runs under (4, 16 and 64 KiB pages). `imageBackend image` is
the one backend the image holds in that sense; `none` if it holds neither or both, or if the reader
refuses it under every profile. `imageBackend_iff` states exactly that.

**The addresses searched.** The loader maps whole pages, so an executable segment's pages also hold
the file's bytes before `p_vaddr` and from `p_vaddr + p_filesz` on, and they run like its own: the
segment's own file range `[p_vaddr, p_vaddr + p_filesz)` is too small an interval.
`codeAddresses` are the word-aligned addresses, in the pages of an executable segment, below the one
where the file ends (`mem_codeAddresses`, an equivalence); from there on the pages hold zeros, which
are no instruction. `decodedAt_mem`: every address of the loaded image where an instruction decodes
is one of them, so every place a `write_all` is at is (`writeAllCode_mem`).

It is a fact about the code the image holds, reached by a
run or not. It does not say that every image a backend builds holds that backend's code (the
committed images do, `ConcreteChecks.NativeImage.CertificateFileControls`; an image that does not is
refused, not mislabelled), nor which program wrote the bytes. An image assembled by hand from one
backend's code with the other's `write_all` planted in place of its own reads as the other.
-/

namespace Concrete.NativeImage.ImageBackend

open Arm64
open Concrete.NativeImage.Elf64
open Concrete.NativeImage.Arm64Check (imageMemory)
open Concrete.NativeImage.Arm64Launch (segCell segmentAt_mem)
open Concrete.NativeImage.Arm64Svc (entryMemory udfWord)
open Concrete.NativeImage.Arm64Sym (codeAt codeWord decodedAt)
open Concrete.NativeImage.Arm64WriteAll (Backend blAt writeStub)

/-- The pipeline's backend with this `write_all`. -/
def kindOf : Backend → Interfaces.BackendKind
  | .llvm => .llvm
  | .lcb => .lcb

/-- **The code of `be`'s `write_all` at `B`**: its whole body, and the `write` stub at the target of
its `bl`. -/
def writeAllCode (M : Memory) (be : Backend) (B : BitVec 64) : Bool :=
  match blAt M (B + BitVec.ofNat 64 be.blOff) with
  | some wr => codeAt M B (be.body wr) && codeAt M (B + BitVec.ofNat 64 be.blOff + wr) writeStub
  | none => false

/-- **The addresses searched**: the word-aligned addresses, in the pages of each executable segment
under `p`, below the address where a file of `size` bytes ends in them (`mem_codeAddresses`). -/
def codeAddresses (p : Profile) (size : Nat) (h : Headers) : List (BitVec 64) :=
  (h.segments.filter (·.executable)).flatMap fun s =>
    let first := (s.pageStart p.pageSize + 3) / 4
    let last := (min (s.pageEnd p.pageSize) (s.address + (size - s.fileOffset)) + 3) / 4
    (List.range (last - first)).map fun i => BitVec.ofNat 64 (4 * (first + i))

/-- Under some arm64 profile that accepts the image, a code address holds `be`'s `write_all`. -/
def holds (image : LEBytes) (be : Backend) : Bool :=
  arm64Profiles.any fun p =>
    match parseWith p image.length (readLEFrom image.get) with
    | .ok h => (codeAddresses p image.length h).any (writeAllCode (imageMemory p h image.get) be)
    | .error _ => false

/-- **The backend the image's code shows**: the one whose `write_all` it holds. -/
def imageBackend (image : LEBytes) : Option Interfaces.BackendKind :=
  match holds image .llvm, holds image .lcb with
  | true, false => some .llvm
  | false, true => some .lcb
  | _, _ => none

variable {p : Profile} {image : LEBytes} {h : Headers}

/-- **`codeAddresses` is exactly its interval**, for an image the reader accepts: the word-aligned
addresses in the pages of an executable segment below where the file ends. -/
theorem mem_codeAddresses (ok : parseWith p image.length (readLEFrom image.get) = .ok h) {B : BitVec 64} :
    B ∈ codeAddresses p image.length h ↔
      B.toNat % 4 = 0 ∧ ∃ s ∈ h.segments, s.executable = true ∧ s.pagesContain p.pageSize B.toNat = true ∧
        B.toNat < s.address + (image.length - s.fileOffset) := by
  simp only [codeAddresses, List.mem_flatMap, List.mem_filter, List.mem_map, List.mem_range,
    Segment.pagesContain, decide_eq_true_eq]
  constructor
  · rintro ⟨s, ⟨hs, hx⟩, i, hi, rfl⟩
    have := (parseWith_valid ok s hs).belowLimit
    have := (parseWith_facts ok).header.profile.below64
    have bound : 4 * ((s.pageStart p.pageSize + 3) / 4 + i) < 2 ^ 64 := by omega
    rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt bound]
    exact ⟨by omega, s, hs, hx, by omega, by omega⟩
  · rintro ⟨aligned, s, hs, hx, hp, hf⟩
    refine ⟨s, ⟨hs, hx⟩, B.toNat / 4 - (s.pageStart p.pageSize + 3) / 4, by omega, ?_⟩
    apply BitVec.eq_of_toNat_eq
    have := B.isLt
    rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega)]
    omega

/-- An executable byte of the image's memory is in an executable segment's pages and is the byte
that segment loads. -/
theorem exec_cell {get : Nat → Option UInt8} {a : BitVec 64}
    (hx : ((imageMemory p h get).perm a).x = true) :
    ∃ s ∈ h.segments, s.executable = true ∧ s.pagesContain p.pageSize a.toNat = true ∧
      (imageMemory p h get).read8 a = (s.loadedByte get p.pageSize a.toNat).toBitVec := by
  delta imageMemory at hx ⊢
  simp only [entryMemory, Memory.perm, Memory.read8, segCell] at hx ⊢
  cases hs : h.segmentAt p.pageSize a.toNat with
  | none => simp [hs] at hx
  | some s =>
    rw [hs] at hx
    have hm := segmentAt_mem hs
    exact ⟨s, hm.1, hx, by simpa [Segment.pagesContain] using hm.2, by simp⟩

/-- Past the file's end an executable segment loads zeros. -/
theorem loadedByte_past {s : Segment} {addr : Nat} (v : Segment.Valid p image.length s)
    (past : s.address + (image.length - s.fileOffset) ≤ addr) :
    s.loadedByte image.get p.pageSize addr = 0 := by
  have hmod : s.address % p.pageSize ≤ s.fileOffset := v.congruent ▸ Nat.mod_le _ _
  have := Nat.mod_le s.address p.pageSize
  have := v.inFile
  have none : image.get (s.fileOffset - s.address % p.pageSize + (addr - s.pageStart p.pageSize)) = none := by
    delta LEBytes.get
    rw [ite_eq_right (by unfold Segment.pageStart; omega)]
  simp [Segment.loadedByte, none]

/-- A word-aligned address's four bytes are in one page. -/
theorem pagesContain_add {s : Segment} (wf : p.WellFormed) {a i : Nat} (aligned : a % 4 = 0) (hi : i < 4)
    (inPages : s.pagesContain p.pageSize a = true) : s.pagesContain p.pageSize (a + i) = true := by
  simp only [Segment.pagesContain, decide_eq_true_eq] at inPages ⊢
  unfold Segment.pageEnd at inPages ⊢
  rcases wf.pageSize with e | e | e <;> rw [e] at inPages ⊢ <;> omega

/-- **No instruction is missed**: an address of the loaded image where an instruction decodes is a
code address. -/
theorem decodedAt_mem (ok : parseWith p image.length (readLEFrom image.get) = .ok h) {B : BitVec 64} {i : Instr}
    (d : decodedAt (imageMemory p h image.get) B = some i) : B ∈ codeAddresses p image.length h := by
  unfold decodedAt codeWord at d
  split at d
  case h_2 => cases d
  case h_1 w hw =>
  split at hw
  case isFalse => cases hw
  case isTrue hc =>
  obtain ⟨aligned, ex⟩ := hc
  cases hw
  simp only [Memory.canExec, Memory.allPerm, Bool.and_eq_true, and_true] at ex
  obtain ⟨s, hs, hx, hp, -⟩ := exec_cell ex.1
  refine (mem_codeAddresses ok).mpr ⟨aligned, s, hs, hx, hp, ?_⟩
  apply Decidable.byContradiction
  intro past
  have wf := (parseWith_facts ok).header.profile
  have zero (i : Nat) (hi : i < 4) (ex : ((imageMemory p h image.get).perm (B + BitVec.ofNat 64 i)).x = true) :
      (imageMemory p h image.get).read8 (B + BitVec.ofNat 64 i) = 0#8 := by
    obtain ⟨t, ht, -, hpt, hb⟩ := exec_cell ex
    have := hp
    simp only [Segment.pagesContain, decide_eq_true_eq] at this
    have := (parseWith_valid ok s hs).belowLimit
    have := wf.below64
    have nowrap : (B + BitVec.ofNat 64 i).toNat = B.toNat + i := by
      have := pagesContain_add wf aligned hi hp
      simp only [Segment.pagesContain, decide_eq_true_eq] at this
      rw [BitVec.toNat_add, BitVec.toNat_ofNat]; omega
    rw [nowrap] at hpt hb
    have hps := pagesContain_add wf aligned hi hp
    cases eq_of_pairwise_disjoint (parseWith_pairwise_disjoint ok) hs ht hps hpt
    rw [hb, loadedByte_past (parseWith_valid ok s hs) (by omega)]; rfl
  have z0 := zero 0 (by omega) (by simpa using ex.1)
  have z1 := zero 1 (by omega) ex.2.1
  have z2 := zero 2 (by omega) (by simpa [BitVec.add_assoc] using ex.2.2.1)
  have z3 := zero 3 (by omega) (by simpa [BitVec.add_assoc] using ex.2.2.2)
  have word : (imageMemory p h image.get).read32 B = 0#32 := by
    unfold Memory.read32
    simp only [z0, z1, z2, z3]
    rfl
  rw [word] at d
  simp [udfWord] at d

/-- **Every place `be`'s `write_all` is at is a code address.** -/
theorem writeAllCode_mem (ok : parseWith p image.length (readLEFrom image.get) = .ok h) {be : Backend}
    {B : BitVec 64} (c : writeAllCode (imageMemory p h image.get) be B = true) :
    B ∈ codeAddresses p image.length h := by
  unfold writeAllCode at c
  split at c
  · next wr _ =>
    have := (Bool.and_eq_true _ _ ▸ c).1
    cases be <;> exact decodedAt_mem ok (by simpa using Arm64Sym.codeAt_lookup (off := 0) this rfl)
  · cases c

/-- **The image holds `be`'s `write_all`**: at some address of the image loaded under an arm64
profile that accepts it. -/
def Holds (image : LEBytes) (be : Backend) : Prop :=
  ∃ p ∈ arm64Profiles, ∃ h, parseWith p image.length (readLEFrom image.get) = .ok h ∧
    ∃ B, writeAllCode (imageMemory p h image.get) be B = true

/-- The search decides `Holds`. -/
theorem holds_iff {be : Backend} : holds image be = true ↔ Holds image be := by
  simp only [holds, Holds, List.any_eq_true]
  refine exists_congr fun p => and_congr_right fun _ => ?_
  cases hp : parseWith p image.length (readLEFrom image.get) with
  | error e => simp
  | ok h =>
    simp only [List.any_eq_true, Except.ok.injEq, exists_eq_left']
    exact ⟨fun ⟨B, _, c⟩ => ⟨B, c⟩, fun ⟨B, c⟩ => ⟨B, writeAllCode_mem hp c, c⟩⟩

/-- **What `imageBackend` finds**: the image holds a backend's `write_all`, at any address, exactly
when it is the backend found. -/
theorem imageBackend_iff {kind : Interfaces.BackendKind} :
    imageBackend image = some kind ↔ ∀ be, Holds image be ↔ kindOf be = kind := by
  simp only [← holds_iff]
  unfold imageBackend
  constructor
  · intro e be
    split at e <;> cases e <;> cases be <;> simp_all [kindOf]
  · intro e
    have l : holds image .llvm = decide (kind = .llvm) := by
      rw [Bool.eq_iff_iff, e .llvm]; cases kind <;> decide
    have c : holds image .lcb = decide (kind = .lcb) := by
      rw [Bool.eq_iff_iff, e .lcb]; cases kind <;> decide
    rw [l, c]
    cases kind <;> rfl

end Concrete.NativeImage.ImageBackend
