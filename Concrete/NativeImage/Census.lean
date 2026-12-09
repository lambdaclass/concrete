import Concrete.NativeImage.Elf64
import Concrete.NativeImage.Census.X86_64
import Concrete.NativeImage.Census.AArch64

/-!
# The M1 opcode census (R-0754)

Before any ISA model is written, the census fixes the instruction subset by data: for each
slice-0 fixture image, the encoding forms that occur in the bytes the checker must cover, with
their counts. Those bytes are every file-backed byte of every executable `PT_LOAD` segment the ELF
reader accepts (`Elf64.parse`). That over-approximates the code reachable from the entry point,
which needs the ISA model to compute, so the subset the census fixes is an upper bound on what the
model must cover for these images.

The census reads the image through the proved reader only: an image the reader refuses has no
census. `scripts/checks/compiler/native_image_census.lean` renders it and compares it with the
committed goldens under `tests/golden/native_image/`.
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

/-- The forms of one executable range of the file, `[lo, hi)`. -/
def Target.forms (t : Target) (bytes : ByteArray) (lo hi : Nat) : List String :=
  match t with
  | .x86_64Linux => X86_64.forms bytes lo hi
  | .aarch64Linux => AArch64.forms bytes lo hi

/-- One executable segment's place in the image and its instruction forms in address order. -/
structure Code where
  address : Nat
  fileOffset : Nat
  size : Nat
  forms : List String

/-- The census of an accepted image: its headers and the code of its executable segments. -/
structure ImageCensus where
  headers : Headers
  code : List Code

/-- Census an image through the reader; a refused image yields the reader's refusal. -/
def census (t : Target) (bytes : ByteArray) : Except Refusal ImageCensus := do
  let img ← parse t.profile bytes
  let code := (img.segments.filter (·.executable)).map fun s =>
    ⟨s.address, s.fileOffset, s.fileSize, t.forms bytes s.fileOffset (s.fileOffset + s.fileSize)⟩
  return ⟨img.headers, code⟩

/-- Insert one occurrence of `key` into a list of counts kept in ascending key order. -/
def bump (key : String) : List (String × Nat) → List (String × Nat)
  | [] => [(key, 1)]
  | (k, n) :: rest =>
    if key = k then (k, n + 1) :: rest
    else if key < k then (key, 1) :: (k, n) :: rest
    else (k, n) :: bump key rest

/-- Distinct forms and their counts, in ascending order of the form's text. -/
def tally (forms : List String) : List (String × Nat) :=
  forms.foldl (fun acc f => bump f acc) []

def ImageCensus.forms (c : ImageCensus) : List String := c.code.flatMap (·.forms)

def hex (n : Nat) : String := "0x" ++ String.ofList (Nat.toDigits 16 n)

/-- The program-header summary line of a segment. -/
def Segment.render (s : Segment) : String :=
  let r := if s.readable then "R" else "-"
  let w := if s.writable then "W" else "-"
  let x := if s.executable then "X" else "-"
  s!"load {r}{w}{x} vaddr={hex s.address} offset={hex s.fileOffset} filesz={hex s.fileSize} memsz={hex s.memorySize} align={hex s.align}"

end Concrete.NativeImage.Census
