import Concrete.NativeImage.CertificateFile
import ConcreteChecks.NativeImage.ImageClaims

/-!
# The detached image certificate on the committed aarch64-linux images (R-0754, milestone 3, part C)

Every text below is the writer's output (`CertificateFile.issue` for the driver's certificates,
`CertificateFile.write` under the binding `bindingOf` computes for a transfer), or that output
with one edit, and every verdict is the verifier's (`CertificateFile.verify`) on the committed
images (`tests/golden/native_image/aarch64-linux/`, `Fixtures`), with the sources of
`tests/slice0/answer.con` (built by the checked route) and `trap.con` (built by the unchecked
route), in single-file mode (`project absent`).

**Accepted** (`*_verified`): for each of the four images, `issue` writes the certificate the image's
bytes determine (`CheckWitnesses.*_derived`, accepted by `check`, `CheckWitnesses.*_checked`), and
`verify` accepts that text with that certificate (`verify_issue`). `transfer_verified`: the `answer`
LLVM image's certificate naming the `answer` LCB image and its certificate file is accepted with
those files.

**Refused**, each changing one thing in an accepted text or input, and refused for that reason
(kernel evaluation of `verify`):
- `flipped_byte_refused`: the `answer` LCB image with one runtime byte changed (the low byte of the
  `svc #0` of its `exit_group` call) is refused at its digest (`.binding .image`);
- `reordered_row_refused`: rows 0 and 1 swapped (`.order 0`); `reordered_renumbered_refused`: the
  certificate with those rows swapped, written by the writer, passes the reader and `check`
  refuses it (`.check`);
- `missing_row_refused`: row 1's line deleted (`.count`); `missing_renumbered_refused`: the
  certificate without row 1, written by the writer, is refused by `check`;
- `other_source_refused`, `other_project_refused`, `other_route_refused`, `other_backend_refused`,
  `other_target_refused`, `other_profiles_refused`: the `answer` LCB certificate written for the
  `trap` source, for a project with a manifest, for the unchecked route, for the LLVM backend, for
  x86_64-linux, and for the 4 KiB profile alone, each refused at that binding field;
- `other_lcb_image_refused`: the `answer` LLVM certificate naming the `trap` LCB image is refused
  at `.binding .lcbImage` when verified with the `answer` LCB image and its certificate file;
  `lcb_backend_transfer_refused`: a transfer for an LCB image (`.transferBackend`);
- reader refusals: a leading zero (`.noncanonical`), a version 2 (`.version`), an instruction that
  is not a form (`system true 0x0`, `.form 3`), a row repeating an address (`.duplicate`), an
  extra line (`.count`), bytes after the last newline (`.text`).
-/

namespace ConcreteChecks.NativeImage.CertificateFileControls

open Concrete Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.CertificateText
open Concrete.NativeImage.CertificateFile
open Concrete.NativeImage.Arm64Check (Certificate check certificateOf)
open ConcreteChecks.NativeImage.Fixtures
open ConcreteChecks.NativeImage.CheckWitnesses
open ConcreteChecks.NativeImage.ImageClaims (answerText trapText)

/-! ## Claims and texts -/

def answerSource : List UInt8 := answerText.toUTF8.data.toList
def trapSource : List UInt8 := trapText.toUTF8.data.toList

def answerClaim (backend : Interfaces.BackendKind) : Claim := ⟨backend, .checked, answerSource, .absent⟩
def trapClaim (backend : Interfaces.BackendKind) : Claim := ⟨backend, .unchecked, trapSource, .absent⟩

/-- The writer's output for an image, a claim, a transfer and a certificate, under the binding the
inputs determine, with `edit` applied to the binding (the identity for a faithful certificate). -/
def writeFor (image : LEBytes) (c : Claim) (t : Option Transfer) (cert : Certificate)
    (edit : Binding → Binding := id) : Bytes :=
  match bindingOf image c t with
  | some b => write ⟨edit b, cert⟩
  | none => []

/-- A text with its lines edited by `g`. -/
def relines (g : List (List Bytes) → List (List Bytes)) (text : Bytes) : Bytes :=
  match lines text with
  | some ls => render (g ls)
  | none => []

/-- Line `n` (from 0) replaced by `l`. -/
def setLine (n : Nat) (l : List Bytes) (ls : List (List Bytes)) : List (List Bytes) := ls.set n l

/-- Lines `m` and `n` (from 0) swapped. -/
def swapLines {α : Type} (m n : Nat) (ls : List α) : List α :=
  match ls[m]?, ls[n]? with
  | some a, some b => (ls.set m b).set n a
  | _, _ => ls

/-! ## Accepted -/

theorem issued {image : LEBytes} {c : Claim} {cert : Certificate} (derived : certificateOf image = some cert)
    (ok : check image cert = true) (defined : (bindingOf image c none).isSome = true) :
    issue image c = some (writeFor image c none cert) ∧
      verify image c none (writeFor image c none cert) = .ok cert := by
  obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp defined
  have : issue image c = some (writeFor image c none cert) := by
    simp [issue, derived, ok, hb, writeFor]
  obtain ⟨cert', hc, hv⟩ := verify_issue this
  rw [derived] at hc
  cases hc
  exact ⟨this, hv⟩

/-- The texts `issue` writes. -/
def answerLcbText : Bytes := writeFor aarch64Linux_answer_lcb (answerClaim .lcb) none answerLcbCert
def answerLlvmText : Bytes := writeFor aarch64Linux_answer_llvm (answerClaim .llvm) none answerLlvmCert
def trapLcbText : Bytes := writeFor aarch64Linux_trap_lcb (trapClaim .lcb) none trapLcbCert
def trapLlvmText : Bytes := writeFor aarch64Linux_trap_llvm (trapClaim .llvm) none trapLlvmCert

theorem answerLcb_verified :
    issue aarch64Linux_answer_lcb (answerClaim .lcb) = some answerLcbText ∧
      verify aarch64Linux_answer_lcb (answerClaim .lcb) none answerLcbText = .ok answerLcbCert :=
  issued answerLcb_derived answerLcb_checked (by decide +kernel)
theorem answerLlvm_verified :
    issue aarch64Linux_answer_llvm (answerClaim .llvm) = some answerLlvmText ∧
      verify aarch64Linux_answer_llvm (answerClaim .llvm) none answerLlvmText = .ok answerLlvmCert :=
  issued answerLlvm_derived answerLlvm_checked (by decide +kernel)
theorem trapLcb_verified :
    issue aarch64Linux_trap_lcb (trapClaim .lcb) = some trapLcbText ∧
      verify aarch64Linux_trap_lcb (trapClaim .lcb) none trapLcbText = .ok trapLcbCert :=
  issued trapLcb_derived trapLcb_checked (by decide +kernel)
theorem trapLlvm_verified :
    issue aarch64Linux_trap_llvm (trapClaim .llvm) = some trapLlvmText ∧
      verify aarch64Linux_trap_llvm (trapClaim .llvm) none trapLlvmText = .ok trapLlvmCert :=
  issued trapLlvm_derived trapLlvm_checked (by decide +kernel)

/-- The transfer naming the `answer` LCB image and its certificate file. -/
def answerTransfer : Option Transfer := transferOf aarch64Linux_answer_lcb answerLcbText

/-- The `answer` LLVM certificate, naming the `answer` LCB image and its certificate file. -/
def answerLlvmTransferText : Bytes :=
  writeFor aarch64Linux_answer_llvm (answerClaim .llvm) answerTransfer answerLlvmCert

theorem transfer_verified :
    verify aarch64Linux_answer_llvm (answerClaim .llvm) (some (aarch64Linux_answer_lcb, answerLcbText))
      answerLlvmTransferText = .ok answerLlvmCert := by
  obtain ⟨t, ht⟩ := Option.isSome_iff_exists.mp (show answerTransfer.isSome = true by decide +kernel)
  obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp
    (show (bindingOf aarch64Linux_answer_llvm (answerClaim .llvm) (some t)).isSome = true by
      rw [← ht]; decide +kernel)
  have text : answerLlvmTransferText = write ⟨b, answerLlvmCert⟩ := by
    unfold answerLlvmTransferText writeFor
    rw [ht, hb]; rfl
  have lcb : verifyWith aarch64Linux_answer_lcb { answerClaim .llvm with backend := .lcb } none answerLcbText =
      .ok answerLcbCert := answerLcb_verified.2
  have ht' : transferOf aarch64Linux_answer_lcb answerLcbText = some t := ht
  have llvm : (answerClaim .llvm).backend = .llvm := rfl
  rw [text]
  simp only [verify, llvm, ne_eq, not_true_eq_false, ite_false, ht', verifyWith_write hb answerLlvm_checked, lcb]

/-! ## Refused: the image -/

/-- The file offset of the `svc #0` of the `answer` LCB image's `exit_group` call (`0x210318`). -/
def svcOffset : Nat := 0x318

theorem svc_byte : aarch64Linux_answer_lcb.get svcOffset = some 1 := by decide +kernel

/-- The `answer` LCB image with the low byte of that `svc #0` cleared. -/
def flipped : LEBytes := ElfControls.patch aarch64Linux_answer_lcb svcOffset 1 0

theorem flipped_byte_refused :
    verify flipped (answerClaim .lcb) none answerLcbText = .error (.binding .image) := by decide +kernel

/-! ## Refused: the rows -/

theorem reordered_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (swapLines 15 16) answerLcbText) =
      .error (.order 0) := by decide +kernel

/-- The `answer` LCB certificate with rows 0 and 1 swapped. -/
def reorderedCert : Certificate :=
  { answerLcbCert with code := swapLines 0 1 answerLcbCert.code }

theorem reordered_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) none reorderedCert) = .error .check := by
  decide +kernel

theorem missing_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (·.eraseIdx 16) answerLcbText) =
      .error .count := by decide +kernel

theorem missing_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) none
        { answerLcbCert with code := answerLcbCert.code.eraseIdx 1 }) = .error .check := by
  decide +kernel

/-! ## Refused: the binding -/

theorem other_source_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with source := trapSource } none answerLcbCert) =
      .error (.binding .source) := by decide +kernel

/-- The identity of a project whose root manifest is `[package]`. -/
def otherProject : Driver.Project.ManifestIdentity :=
  (Driver.Project.ManifestIdentity.of? (some ⟨(ascii "[package]\n").toArray⟩)).getD .absent

theorem otherProject_present : otherProject ≠ .absent := by decide +kernel

theorem other_project_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with project := otherProject } none answerLcbCert) =
      .error (.binding .project) := by decide +kernel

theorem other_route_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with route := .unchecked } none answerLcbCert) =
      .error (.binding .route) := by decide +kernel

theorem other_backend_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .llvm) none answerLcbCert) =
      .error (.binding .backend) := by decide +kernel

theorem other_target_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) none answerLcbCert
        fun b => { b with target := .x86_64Linux }) = .error (.binding .target) := by decide +kernel

theorem other_profiles_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) none answerLcbCert
        fun b => { b with profiles := [4096] }) = .error (.binding .profiles) := by decide +kernel

/-- A transfer naming the `trap` LCB image with the `answer` LCB certificate file. -/
def otherTransfer : Option Transfer :=
  (transferOf aarch64Linux_trap_lcb answerLcbText)

theorem other_lcb_image_refused :
    verify aarch64Linux_answer_llvm (answerClaim .llvm) (some (aarch64Linux_answer_lcb, answerLcbText))
      (writeFor aarch64Linux_answer_llvm (answerClaim .llvm) otherTransfer answerLlvmCert) =
      .error (.binding .lcbImage) := by decide +kernel

theorem lcb_backend_transfer_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) (some (aarch64Linux_answer_lcb, answerLcbText))
      answerLcbText = .error .transferBackend := by decide +kernel

/-! ## Refused: the reader -/

theorem leading_zero_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 11 [kwWindow, ascii "064"]) answerLcbText) = .error .noncanonical := by decide +kernel

theorem version_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 0 [kwVersion, ascii "2"]) answerLcbText) = .error .version := by decide +kernel

/-- Row `i` of the `answer` LCB certificate. -/
def answerRow (i : Nat) : Nat × Arm64Launch.Form := answerLcbCode.getD i (0, .nop)

theorem unknown_form_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 18 [kwRow, ascii "3", hexNat (answerRow 3).1, ascii "system", ascii "true",
        ascii "0x0"]) answerLcbText) = .error (.form 3) := by decide +kernel

theorem duplicate_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 16 (kwRow :: ascii "1" :: hexNat (answerRow 0).1 :: formSyntax (answerRow 1).2))
        answerLcbText) = .error (.duplicate (answerRow 0).1) := by decide +kernel

theorem extra_line_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (· ++ [[kwRow]]) answerLcbText) =
      .error .count := by decide +kernel

theorem trailing_data_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (answerLcbText ++ ascii "x") = .error .text := by
  decide +kernel

end ConcreteChecks.NativeImage.CertificateFileControls
