import Concrete.NativeImage.Arm64Check
import Concrete.Interfaces.Carriers

/-!
# The backend an aarch64-linux image's code shows (R-0754, milestone 3, part C)

`imageBackend` reads a backend off an image's bytes, from no label, by the code of the runtime's
`concrete_rt_write_all`: the image checker compares it with one fixed table for each backend
(`Arm64WriteAll.llvmBody`, `lcbBody`) and one for the `write` stub (`writeStub`). `writeAllCode M be B` says the memory
`M` holds that code of `be` at `B`: the whole body, and the `write` stub at the target of its `bl`.
`codeAddresses` are the word-aligned addresses of the file bytes of the image's executable segments.
`imageBackend image` is the one backend whose code is at one of them, the image loaded under the
4 KiB profile; `none` if the reader refuses the image or neither backend's code, or both, are there.

`imageBackend_iff` states exactly that. It is a fact about the code the image holds, reached by a
run or not. It does not say that every image a backend builds holds that backend's code (the
committed images do, `ConcreteChecks.NativeImage.CertificateFileControls`; an image that does not is
refused, not mislabelled), nor which program wrote the bytes. An image assembled by hand from one
backend's code with the other's `write_all` planted in place of its own reads as the other.
-/

namespace Concrete.NativeImage.ImageBackend

open Arm64
open Concrete.NativeImage.Elf64 (LEBytes Headers parseWith readLEFrom aarch64Linux)
open Concrete.NativeImage.Arm64Check (imageMemory)
open Concrete.NativeImage.Arm64Sym (codeAt)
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

/-- The word-aligned addresses of the file bytes of the executable segments. -/
def codeAddresses (h : Headers) : List (BitVec 64) :=
  (h.segments.filter (·.executable)).flatMap fun s =>
    (List.range (s.fileSize / 4)).map fun i => BitVec.ofNat 64 ((s.address + 3) / 4 * 4 + 4 * i)

/-- Some code address of the image holds `be`'s `write_all`. -/
def holds (h : Headers) (get : Nat → Option UInt8) (be : Backend) : Bool :=
  (codeAddresses h).any (writeAllCode (imageMemory aarch64Linux h get) be)

/-- **The backend the image's code shows**: the one whose `write_all` it holds. -/
def imageBackend (image : LEBytes) : Option Interfaces.BackendKind :=
  match parseWith aarch64Linux image.length (readLEFrom image.get) with
  | .ok h =>
    match holds h image.get .llvm, holds h image.get .lcb with
    | true, false => some .llvm
    | false, true => some .lcb
    | _, _ => none
  | .error _ => none

/-- **What `imageBackend` finds**: the reader accepts the image, and a backend's `write_all` is at
one of the image's code addresses exactly when it is the backend found. -/
theorem imageBackend_iff {image : LEBytes} {kind : Interfaces.BackendKind} :
    imageBackend image = some kind ↔
      ∃ h, parseWith aarch64Linux image.length (readLEFrom image.get) = .ok h ∧
        ∀ be, (∃ B ∈ codeAddresses h, writeAllCode (imageMemory aarch64Linux h image.get) be B = true) ↔
          kindOf be = kind := by
  have any (h : Headers) (be : Backend) : (∃ B ∈ codeAddresses h,
      writeAllCode (imageMemory aarch64Linux h image.get) be B = true) ↔ holds h image.get be = true := by
    simp [holds, List.any_eq_true]
  simp only [any]
  unfold imageBackend
  split
  · next h parsed =>
    constructor
    · intro e
      refine ⟨h, parsed, fun be => ?_⟩
      split at e <;> cases e <;> cases be <;> simp_all [kindOf]
    · rintro ⟨h', parsed', e⟩
      cases parsed.symm.trans parsed'
      have l : holds h image.get .llvm = decide (kind = .llvm) := by
        rw [Bool.eq_iff_iff, e .llvm]; cases kind <;> decide
      have c : holds h image.get .lcb = decide (kind = .lcb) := by
        rw [Bool.eq_iff_iff, e .lcb]; cases kind <;> decide
      rw [l, c]
      cases kind <;> rfl
  · next refused =>
    refine ⟨fun e => (by cases e), ?_⟩
    rintro ⟨h', parsed', -⟩
    cases refused.symm.trans parsed'

end Concrete.NativeImage.ImageBackend
