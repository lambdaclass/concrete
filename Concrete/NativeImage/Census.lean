import Std.Data.HashMap.Lemmas
import Concrete.NativeImage.Elf64
import Concrete.NativeImage.Census.X86_64
import Concrete.NativeImage.Census.AArch64

/-!
# The opcode census (R-0754)

Before any ISA model is written, the census fixes the instruction subset by data: for each
slice-0 fixture image, the encoding forms that occur in its code, with their counts, in two scopes.

- **Swept**: the file-backed interval of every executable `PT_LOAD` segment, decoded by a linear
  sweep at the census decoder's instruction boundaries. It is an inventory, not a proved bound on
  executed code: the reader's fetch also reads loaded bytes outside that interval (page padding),
  and linear-sweep boundaries are not shown to be execution boundaries.
- **Reachable**: the closure from the entry point and the data-word roots below under the
  census's successor edges (fall through, direct jumps, branches and calls, `Insn.successors`),
  also following the code constants of the instructions it reaches: the
  addresses the reachable code computes from its encoding (`rip`-relative operands, absolute
  immediates, `adr`, `adrp` + `add`) and every 8-byte-aligned word of the loaded file bytes, where
  one of them is an instruction's address. Indirect jumps and calls are listed, and their targets
  are assumed to be among those constants; a return's target is assumed to be the instruction after
  a call, which the closure follows from every call (`Insn.successors`). Both are what the
  checker's ISA model must establish (it will compute reachability from the semantics). An
  address the closure follows (the entry, a fall-through, a direct target) that is not a swept
  instruction address is reported as stray, and the census check fails on it.

The census reads code only through the proved reader's instruction fetch (`Image.codeByte`,
restricted to a segment's file bytes, `codeGet`), so the bytes it decodes are the loaded image's
(`codeGet_file`). An image the reader refuses has no census. For each reachable system call it
records a candidate call number found by a bounded backward scan (`syscallNumber`) along adjacent
fall-through instructions, stopping at a recorded join, a clobber of the number register (`rax`,
`x8`, by the decoder's heuristic `NumberEffect`) or a missing predecessor, and `unknown` when the
scan finds no constant assignment.

Census tooling: no theorem trusts the decoders. `scripts/checks/compiler/native_image_census.lean`
renders the census, compares it with the committed goldens under `tests/golden/native_image/`,
cross-checks the decoders against `llvm-objdump`, and, on a host that builds a census target,
checks the committed images against a fresh build of the current tree (on other hosts it skips that
step, and each target's nix-package job builds and compares its images).
-/

namespace Concrete.NativeImage.Census
open Elf64

/-- The checked targets the census covers. -/
inductive Target where
  | x86_64Linux | aarch64Linux
  deriving DecidableEq, Repr

def Target.name : Target → String
  | .x86_64Linux => "x86_64-linux"
  | .aarch64Linux => "aarch64-linux"

def Target.profile : Target → Profile
  | .x86_64Linux => Elf64.x86_64Linux
  | .aarch64Linux => Elf64.aarch64Linux

/-- The instructions of `[lo, hi)` read through `get`. -/
def Target.insns (t : Target) (get : Nat → Option Nat) (lo hi : Nat) : List Insn :=
  match t with
  | .x86_64Linux => X86_64.insns get lo hi
  | .aarch64Linux => AArch64.insns get lo hi

/-! ## The bytes the census decodes -/

/-- The census's byte reader for segment `s`: the image's instruction fetch, restricted to the
segment's file bytes. -/
def codeGet (img : Image) (s : Segment) (a : Nat) : Option Nat :=
  if s.address ≤ a ∧ a < s.address + s.fileSize then (img.codeByte a).map UInt8.toNat else none

/-- **The census decodes the loaded image**: inside an executable segment's file bytes, the byte it
reads is the file byte the loader maps there. -/
theorem codeGet_file {p : Profile} {bytes : ByteArray} {img : Image} (ok : parse p bytes = .ok img)
    {s : Segment} (hs : s ∈ img.segments) (hx : s.executable = true) {a : Nat}
    (lo : s.address ≤ a) (hi : a < s.address + s.fileSize) :
    ∃ hb : s.fileOffset + (a - s.address) < bytes.size,
      codeGet img s a = some bytes[s.fileOffset + (a - s.address)].toNat := by
  obtain ⟨hb, h⟩ := codeByte_file ok hs hx lo hi
  exact ⟨hb, by simp [codeGet, lo, hi, h]⟩

/-- Outside the segment's file bytes the census reads nothing. -/
theorem codeGet_outside {img : Image} {s : Segment} {a : Nat}
    (h : ¬(s.address ≤ a ∧ a < s.address + s.fileSize)) : codeGet img s a = none := by
  simp [codeGet, h]

/-! ## Reachability -/

/-- The successors of an instruction under direct control flow. -/
def Insn.successors (i : Insn) : List Nat :=
  match i.flow with
  | .next | .syscall | .indirectCall => [i.next]
  | .jump t => [t]
  | .branch t | .call t => [t, i.next]
  | .indirectJump | .ret | .stop => []

/-- The instruction falls through to the next one. -/
def Insn.fallsThrough (i : Insn) : Bool :=
  match i.flow with
  | .next | .syscall | .indirectCall | .branch _ | .call _ => true
  | _ => false

/-- A set of addresses. Compiler sources may import `Std.Data.HashMap.Lemmas` from the toolchain's
`Std` and no other `Std` module (`scripts/proofs/lean_lex.py`, `compiler_header`), so a set is a
map to `Unit`. -/
abbrev AddrSet := Std.HashMap Nat Unit

/-- Closure of `work` under `Insn.successors` and the code constants that are instruction
addresses, at most `fuel` steps. Returns the reached instruction addresses, the dequeued addresses
missing from `byAddr` (stray: the entry, a fall-through or a direct target that is not a swept
instruction address), and the work left when the fuel ran out (empty when the closure is
complete). -/
def closure (byAddr : Std.HashMap Nat Insn) :
    Nat → List Nat → AddrSet → List Nat → AddrSet × List Nat × List Nat
  | 0, work, seen, stray => (seen, stray, work)
  | _ + 1, [], seen, stray => (seen, stray, [])
  | fuel + 1, a :: work, seen, stray =>
    if seen.contains a then closure byAddr fuel work seen stray
    else match byAddr[a]? with
      | none => closure byAddr fuel work seen (a :: stray)
      | some i =>
        let consts := i.constants.filter byAddr.contains
        closure byAddr fuel (i.successors ++ consts ++ work) (seen.insert a ()) stray

/-- A candidate number for the system call at position `k` of a segment's instructions: a scan of
at most `fuel` steps back along adjacent instructions that fall through, stopping with `none` at an
address in `joins` (the entry, the roots and the direct targets `census` records; indirect targets
are assumed to be among the roots), at a missing or non-adjacent predecessor or at an instruction
whose `NumberEffect` is `clobbers`, and with `some v` at one whose effect is `sets v`. -/
def syscallNumber (insns : Array Insn) (joins : AddrSet) : Nat → Nat → Option Nat
  | 0, _ => none
  | fuel + 1, k =>
    match k, insns[k]? with
    | 0, _ => none
    | _, none => none
    | j + 1, some at_ =>
      if joins.contains at_.address then none
      else match insns[j]? with
        | none => none
        | some prev =>
          if !prev.fallsThrough || prev.next != at_.address then none
          else match prev.number with
            | .sets v => some v
            | .clobbers => none
            | .keeps => syscallNumber insns joins fuel j

/-- One executable segment's instructions. -/
structure Code where
  segment : Segment
  insns : List Insn

/-- What reachability found. -/
structure Reach where
  /-- Addresses of the reachable instructions. -/
  reachable : AddrSet
  /-- The number of distinct addresses among the data words that are instruction addresses and the
  reachable instructions' code constants that are instruction addresses (the entry is counted when
  it is one of them). -/
  roots : Nat
  /-- Addresses the closure followed that are not swept instruction addresses. -/
  stray : List Nat
  /-- Work left when the closure's bound ran out (empty: the closure is complete). -/
  incomplete : List Nat
  /-- Reachable indirect jumps and calls. -/
  indirect : List Insn
  /-- Reachable system calls and their candidate numbers (`syscallNumber`; `none`: unknown). -/
  syscalls : List (Nat × Option Nat)

/-- The census of an accepted image. -/
structure ImageCensus where
  headers : Headers
  code : List Code
  reach : Reach

def ImageCensus.insns (c : ImageCensus) : List Insn := c.code.flatMap (·.insns)

def ImageCensus.forms (c : ImageCensus) : List String := c.insns.map (·.form)

def ImageCensus.reachableInsns (c : ImageCensus) : List Insn :=
  c.insns.filter fun i => c.reach.reachable.contains i.address

/-- Little-endian `n` bytes of the loaded image at `a`. -/
def loadedLE (img : Image) (a : Nat) : Nat → Option Nat
  | 0 => some 0
  | n + 1 => do
    let b ← img.byteAt a
    let rest ← loadedLE img (a + 1) (n)
    pure (b.toNat + 256 * rest)

/-- The 8-byte-aligned words of every segment's file bytes, as loaded. -/
def dataWords (img : Image) : List Nat :=
  img.segments.flatMap fun s =>
    let first := (s.address + 7) / 8 * 8
    let count := (s.address + s.fileSize - first) / 8
    (List.range count).filterMap fun k => loadedLE img (first + 8 * k) 8

/-- Census an image through the reader; a refused image yields the reader's refusal. -/
def census (t : Target) (bytes : ByteArray) : Except Refusal ImageCensus := do
  let img ← parse t.profile bytes
  let code := (img.segments.filter (·.executable)).map fun s =>
    ⟨s, t.insns (codeGet img s) s.address (s.address + s.fileSize)⟩
  let all := code.flatMap (·.insns)
  let byAddr : Std.HashMap Nat Insn := all.foldl (fun m i => m.insert i.address i) {}
  let dataRoots := (dataWords img).filter byAddr.contains
  -- Constants are followed during the closure from reachable instructions only; the bound counts
  -- every address the closure can push.
  let fuel := 1 + dataRoots.length + all.foldl (fun n i => n + 2 + i.constants.length) 0
  let (reachable, stray, incomplete) := closure byAddr fuel (img.entry :: dataRoots) {} []
  let reachList := all.filter fun i => reachable.contains i.address
  let constRoots := reachList.flatMap fun i => i.constants.filter byAddr.contains
  let targets := reachList.flatMap fun i =>
    match i.flow with | .jump t | .branch t | .call t => [t] | _ => []
  let joins : AddrSet :=
    (img.entry :: dataRoots ++ constRoots ++ targets).foldl (fun s a => s.insert a ()) {}
  let syscalls := code.flatMap fun c =>
    let arr := c.insns.toArray
    (List.range arr.size).filterMap fun k =>
      match arr[k]? with
      | some i =>
        if i.flow == .syscall && reachable.contains i.address then
          some (i.address, syscallNumber arr joins (k + 1) k)
        else none
      | none => none
  let indirect := reachList.filter fun i => i.flow == .indirectJump || i.flow == .indirectCall
  let roots := ((dataRoots ++ constRoots).foldl (fun s a => s.insert a ()) ({} : AddrSet)).size
  return ⟨img.headers, code, ⟨reachable, roots, stray.reverse, incomplete, indirect, syscalls⟩⟩

/-! ## Rendering -/

/-- `a < b` on strings, by code point, structurally. -/
def strLt : List Char → List Char → Bool
  | [], _ :: _ => true
  | _, [] => false
  | a :: as, b :: bs => if a.val < b.val then true else if a = b then strLt as bs else false

/-- Insert one occurrence of `key` into a list of counts kept in ascending key order. -/
def bump (key : String) : List (String × Nat) → List (String × Nat)
  | [] => [(key, 1)]
  | (k, n) :: rest =>
    if key == k then (k, n + 1) :: rest
    else if strLt key.toList k.toList then (key, 1) :: (k, n) :: rest
    else (k, n) :: bump key rest

/-- Distinct forms and their counts, in ascending order of the form's text. -/
def tally (forms : List String) : List (String × Nat) :=
  forms.foldl (fun acc f => bump f acc) []

def hex (n : Nat) : String := "0x" ++ String.ofList (Nat.toDigits 16 n)

/-- The program-header summary line of a segment. -/
def Segment.render (s : Segment) : String :=
  let r := if s.readable then "R" else "-"
  let w := if s.writable then "W" else "-"
  let x := if s.executable then "X" else "-"
  s!"load {r}{w}{x} vaddr={hex s.address} offset={hex s.fileOffset} filesz={hex s.fileSize} memsz={hex s.memorySize} align={hex s.align}"

end Concrete.NativeImage.Census
