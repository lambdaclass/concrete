import Concrete.NativeImage.CertificateFile
import ConcreteChecks.NativeImage.ImageClaims

/-!
# The detached image certificate on the committed aarch64-linux images (R-0754, milestone 3, part C)

Every text below is the writer's output (`CertificateFile.issue` for the driver's certificates,
`CertificateFile.write` under the binding `bindingOf` computes, possibly with one binding field
edited), or that output with one line edited, and every verdict is the verifier's
(`CertificateFile.verify`) or the driver's writer's (`issue`) on the committed images
(`tests/golden/native_image/aarch64-linux/`, `Fixtures`), with the sources `tests/slice0/answer.con`
(built by the checked route) and `trap.con` (built by the unchecked route) loaded as
`ImageClaims.answerInput` and `trapInput`, in single-file mode (`project absent`).

**Accepted** (`*_verified`): for each of the four images, `issue` writes the certificate the image's
bytes determine (`CheckWitnesses.*_derived`, accepted by `check`, `CheckWitnesses.*_checked`), whose
observation reads as the source semantics' observation of the program the registered frontend
reads from the image's source (`ImageClaims.answer_reads`, `trap_reads`), and `verify` accepts that
text with that certificate.

**Refused**, each changing one thing in an accepted text or input, and refused for that reason:
- `answer_under_trap_refused`: the `answer` LCB image claimed as the `trap` source's: `issue`
  refuses it and `verify` refuses the writer's output of its certificate under that claim, both at
  the source claim (`.observation`: `ImageClaims.answer_not_trap`), though `check` accepts the
  image with the certificate and the binding is the one the claim determines;
- `flipped_byte_refused`: the `answer` LCB image with ELF identification padding byte 9 changed,
  which `check` still accepts with the certificate (`flipped_checked`), is refused at its digest
  (`.binding .image`);
- `reordered_row_refused`: rows 0 and 1 swapped (`.order 0`); `reordered_renumbered_refused`: the
  certificate with those rows swapped, written by the writer, passes the reader and `check`
  refuses it (`.check`);
- `missing_row_refused`: row 1's line deleted (`.count`); `missing_renumbered_refused`: the
  certificate without row 1, written by the writer, is refused by `check`;
- `other_source_refused`: the certificate written for the `trap` source's bytes at the `answer`
  path (`.binding .source`); `other_path_refused`: the `trap` LCB certificate verified with the
  `trap` source's bytes loaded at another path (`.binding .path`); `other_project_refused`: written
  for a project whose root manifest the resolver admits (`otherProject_admitted`,
  `.binding .project`); `other_route_refused`, `other_backend_refused`, `other_target_refused`,
  `other_profiles_refused`: written for the unchecked route, the LLVM backend, x86_64-linux and
  the 4 KiB profile alone, each refused at that binding field;
- transfers (`verify_transfer`): `transfer_refused`, the `answer` LLVM certificate naming the
  `answer` LCB image and its certificate file, verified with those files; `other_lcb_image_refused`,
  the `answer` LLVM certificate naming the `trap` LCB image, verified with the `trap` LCB image and
  its certificate file; both refused because a transfer needs the equivalence proof (`.transfer`).
  `transfer_fields_refused`: the first text verified without the LCB files is refused at
  `.binding .lcbImage`;
- reader refusals: a leading zero (`.noncanonical`), a version 2 (`.version`), an instruction that
  is not a form (`system true 0x0`, `.form 3`), a row repeating an address (`.duplicate`), an
  extra line (`.count`), bytes after the last newline (`.text`).
-/

namespace ConcreteChecks.NativeImage.CertificateFileControls

open Concrete Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.CertificateText
open Concrete.NativeImage.CertificateFile
open Concrete.NativeImage.Arm64Check (Certificate check certificateOf)
open Concrete.Certificate (frontend sourceObservation)
open ConcreteChecks.NativeImage.Fixtures
open ConcreteChecks.NativeImage.CheckWitnesses
open ConcreteChecks.NativeImage.ImageClaims (answerText trapText answerInput trapInput answerProgram
  trapProgram answerObservation trapObservation answer_reads trap_reads answer_not_trap)

/-! ## Claims and texts -/

def answerClaim (backend : Interfaces.BackendKind) : Claim := ⟨backend, .checked, answerInput, .absent⟩
def trapClaim (backend : Interfaces.BackendKind) : Claim := ⟨backend, .unchecked, trapInput, .absent⟩

/-- The writer's output for an image, a claim and a certificate, under the binding the inputs
determine, with `edit` applied to the binding (the identity for a faithful certificate). -/
def writeFor (image : LEBytes) (c : Claim) (cert : Certificate) (edit : Binding → Binding := id) : Bytes :=
  match bindingOf image c with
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

/-! ## The sources -/

theorem answer_frontend : frontend answerInput = some answerProgram := by
  unfold answerProgram; exact (Option.some_get _).symm
theorem trap_frontend : frontend trapInput = some trapProgram := by
  unfold trapProgram; exact (Option.some_get _).symm

theorem answer_observation : sourceObservation answerInput.project answerProgram = some answerObservation := by
  unfold answerObservation; exact (Option.some_get _).symm
theorem trap_observation : sourceObservation trapInput.project trapProgram = some trapObservation := by
  unfold trapObservation; exact (Option.some_get _).symm

/-- The `answer` certificates' observation (`answerObs`) is the `answer` source's and not the
`trap` source's; the `trap` certificates' (`trapObs`) is the `trap` source's. -/
theorem answer_sourceReads {cert : Certificate} (h : cert.observation = answerObs) :
    ImageReplay.sourceReads answerInput answerProgram cert = true := by
  rw [ImageReplay.sourceReads_eq answer_observation, h]; exact decide_eq_true answer_reads
theorem trap_sourceReads {cert : Certificate} (h : cert.observation = trapObs) :
    ImageReplay.sourceReads trapInput trapProgram cert = true := by
  rw [ImageReplay.sourceReads_eq trap_observation, h]; exact decide_eq_true trap_reads
theorem answer_not_trap_sourceReads {cert : Certificate} (h : cert.observation = answerObs) :
    ImageReplay.sourceReads trapInput trapProgram cert = false := by
  rw [ImageReplay.sourceReads_eq trap_observation, h]; exact decide_eq_false answer_not_trap

/-! ## Accepted -/

/-- The verdicts of `issue` and of `verify` on its output, for an image whose bytes determine a
certificate `check` accepts, under a claim whose source the frontend reads. -/
theorem issued {image : LEBytes} {c : Claim} {cert : Certificate} {program : ConcreteSpec.Surface0.Program}
    (derived : certificateOf image = some cert) (ok : check image cert = true)
    (defined : (bindingOf image c).isSome = true) (read : frontend c.input = some program) :
    (ImageReplay.sourceReads c.input program cert = true →
      issue image c = .ok (writeFor image c cert) ∧ verify image c none (writeFor image c cert) = .ok cert) ∧
    (ImageReplay.sourceReads c.input program cert = false →
      issue image c = .error .observation ∧ verify image c none (writeFor image c cert) = .error .observation) := by
  obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp defined
  have checks := certificateChecks_eq ok read
  have text : writeFor image c cert = write ⟨b, cert⟩ := by simp [writeFor, hb]
  refine ⟨fun reads => ?_, fun reads => ?_⟩ <;> rw [reads] at checks <;>
    simp only [ite_true, ite_false, Bool.false_eq_true] at checks <;>
    exact ⟨by rw [issue_eq derived hb, checks]; simp [Except.map, text],
      by rw [text, verify_write hb ok, checks]; rfl⟩

/-- The texts `issue` writes. -/
def answerLcbText : Bytes := writeFor aarch64Linux_answer_lcb (answerClaim .lcb) answerLcbCert
def answerLlvmText : Bytes := writeFor aarch64Linux_answer_llvm (answerClaim .llvm) answerLlvmCert
def trapLcbText : Bytes := writeFor aarch64Linux_trap_lcb (trapClaim .lcb) trapLcbCert
def trapLlvmText : Bytes := writeFor aarch64Linux_trap_llvm (trapClaim .llvm) trapLlvmCert

theorem answerLcb_verified :
    issue aarch64Linux_answer_lcb (answerClaim .lcb) = .ok answerLcbText ∧
      verify aarch64Linux_answer_lcb (answerClaim .lcb) none answerLcbText = .ok answerLcbCert :=
  (issued answerLcb_derived answerLcb_checked (by decide +kernel) answer_frontend).1 (answer_sourceReads rfl)
theorem answerLlvm_verified :
    issue aarch64Linux_answer_llvm (answerClaim .llvm) = .ok answerLlvmText ∧
      verify aarch64Linux_answer_llvm (answerClaim .llvm) none answerLlvmText = .ok answerLlvmCert :=
  (issued answerLlvm_derived answerLlvm_checked (by decide +kernel) answer_frontend).1 (answer_sourceReads rfl)
theorem trapLcb_verified :
    issue aarch64Linux_trap_lcb (trapClaim .lcb) = .ok trapLcbText ∧
      verify aarch64Linux_trap_lcb (trapClaim .lcb) none trapLcbText = .ok trapLcbCert :=
  (issued trapLcb_derived trapLcb_checked (by decide +kernel) trap_frontend).1 (trap_sourceReads rfl)
theorem trapLlvm_verified :
    issue aarch64Linux_trap_llvm (trapClaim .llvm) = .ok trapLlvmText ∧
      verify aarch64Linux_trap_llvm (trapClaim .llvm) none trapLlvmText = .ok trapLlvmCert :=
  (issued trapLlvm_derived trapLlvm_checked (by decide +kernel) trap_frontend).1 (trap_sourceReads rfl)

/-! ## Refused: the source claim -/

/-- The `answer` LCB certificate written under the `trap` source's claim. -/
def answerUnderTrapText : Bytes := writeFor aarch64Linux_answer_lcb (trapClaim .lcb) answerLcbCert

theorem answer_under_trap_refused :
    issue aarch64Linux_answer_lcb (trapClaim .lcb) = .error .observation ∧
      verify aarch64Linux_answer_lcb (trapClaim .lcb) none answerUnderTrapText = .error .observation :=
  (issued answerLcb_derived answerLcb_checked (by decide +kernel) trap_frontend).2
    (answer_not_trap_sourceReads rfl)

/-! ## Refused: the image -/

/-- ELF identification padding byte 9 of the `answer` LCB image, which no reader of the image
interprets. -/
def paddingOffset : Nat := 9

theorem padding_byte : aarch64Linux_answer_lcb.get paddingOffset = some 0 := by decide +kernel

/-- The `answer` LCB image with that padding byte set to 1. -/
def flipped : LEBytes := ElfControls.patch aarch64Linux_answer_lcb paddingOffset 1 1

/-- `check` still accepts the flipped image with the `answer` LCB certificate: only the digest
refuses it. -/
theorem flipped_checked : check flipped answerLcbCert = true := by decide +kernel

theorem flipped_byte_refused :
    verify flipped (answerClaim .lcb) none answerLcbText = .error (.binding .image) := by decide +kernel

/-! ## Refused: the rows (the first row is line 16, from 0) -/

theorem reordered_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (swapLines 16 17) answerLcbText) =
      .error (.order 0) := by decide +kernel

/-- The `answer` LCB certificate with rows 0 and 1 swapped. -/
def reorderedCert : Certificate :=
  { answerLcbCert with code := swapLines 0 1 answerLcbCert.code }

theorem reordered_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) reorderedCert) = .error .check := by
  decide +kernel

theorem missing_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (·.eraseIdx 17) answerLcbText) =
      .error .count := by decide +kernel

theorem missing_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb)
        { answerLcbCert with code := answerLcbCert.code.eraseIdx 1 }) = .error .check := by
  decide +kernel

/-! ## Refused: the binding -/

/-- The `trap` source's bytes loaded at the `answer` source's path. -/
@[irreducible] def trapBytesAtAnswerPath : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_source_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with input := trapBytesAtAnswerPath } answerLcbCert) =
      .error (.binding .source) := by decide +kernel

/-- The `trap` source's bytes loaded at another path. -/
@[irreducible] def trapElsewhere : Stages.Input :=
  (Stages.Input.load "tests/slice0/elsewhere/trap.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_path_refused :
    verify aarch64Linux_trap_lcb { trapClaim .lcb with input := trapElsewhere } none trapLcbText =
      .error (.binding .path) := by decide +kernel

/-- A root manifest the resolver admits. -/
def otherManifest : ByteArray := "language-rules-version = \"0.1\"\n".toUTF8

/-- The identity of the project with that root manifest. -/
def otherProject : Driver.Project.ManifestIdentity :=
  match Driver.Project.resolve (some otherManifest) with
  | .ok r => r.identity
  | .error _ => .absent

/-- The resolver admits the manifest, and its identity is not single-file mode's. -/
theorem otherProject_admitted :
    (Driver.Project.resolve (some otherManifest)).toOption.map (·.identity) = some otherProject ∧
      otherProject ≠ .absent := by decide +kernel

theorem other_project_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with project := otherProject } answerLcbCert) =
      .error (.binding .project) := by decide +kernel

theorem other_route_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim .lcb with route := .unchecked } answerLcbCert) =
      .error (.binding .route) := by decide +kernel

theorem other_backend_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .llvm) answerLcbCert) =
      .error (.binding .backend) := by decide +kernel

theorem other_target_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) answerLcbCert
        fun b => { b with target := .x86_64Linux }) = .error (.binding .target) := by decide +kernel

theorem other_profiles_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim .lcb) answerLcbCert
        fun b => { b with profiles := [4096] }) = .error (.binding .profiles) := by decide +kernel

/-! ## Refused: transfers -/

/-- The transfer naming an LCB image and the bytes of its certificate file. -/
def transferTo (lcbImage : LEBytes) (lcbText : Bytes) : Option Transfer := do
  pure ⟨← imageDigest lcbImage, ← Evidence.Digest.shaList .evidence lcbText⟩

/-- The `answer` LLVM certificate naming an LCB image and its certificate file. -/
def answerLlvmNaming (lcbImage : LEBytes) (lcbText : Bytes) : Bytes :=
  writeFor aarch64Linux_answer_llvm (answerClaim .llvm) answerLlvmCert
    fun b => { b with transfer := transferTo lcbImage lcbText }

theorem transfer_refused :
    verify aarch64Linux_answer_llvm (answerClaim .llvm) (some (aarch64Linux_answer_lcb, answerLcbText))
      (answerLlvmNaming aarch64Linux_answer_lcb answerLcbText) = .error .transfer :=
  verify_transfer ..

theorem other_lcb_image_refused :
    verify aarch64Linux_answer_llvm (answerClaim .llvm) (some (aarch64Linux_trap_lcb, trapLcbText))
      (answerLlvmNaming aarch64Linux_trap_lcb trapLcbText) = .error .transfer :=
  verify_transfer ..

theorem transfer_fields_refused :
    verify aarch64Linux_answer_llvm (answerClaim .llvm) none
      (answerLlvmNaming aarch64Linux_answer_lcb answerLcbText) = .error (.binding .lcbImage) := by
  decide +kernel

/-! ## Refused: the reader -/

theorem leading_zero_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 12 [kwWindow, ascii "064"]) answerLcbText) = .error .noncanonical := by decide +kernel

theorem version_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 0 [kwVersion, ascii "2"]) answerLcbText) = .error .version := by decide +kernel

/-- Row `i` of the `answer` LCB certificate. -/
def answerRow (i : Nat) : Nat × Arm64Launch.Form := answerLcbCode.getD i (0, .nop)

theorem unknown_form_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 19 [kwRow, ascii "3", hexNat (answerRow 3).1, ascii "system", ascii "true",
        ascii "0x0"]) answerLcbText) = .error (.form 3) := by decide +kernel

theorem duplicate_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none
      (relines (setLine 17 (kwRow :: ascii "1" :: hexNat (answerRow 0).1 :: formSyntax (answerRow 1).2))
        answerLcbText) = .error (.duplicate (answerRow 0).1) := by decide +kernel

theorem extra_line_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (relines (· ++ [[kwRow]]) answerLcbText) =
      .error .count := by decide +kernel

theorem trailing_data_refused :
    verify aarch64Linux_answer_lcb (answerClaim .lcb) none (answerLcbText ++ ascii "x") = .error .text := by
  decide +kernel

end ConcreteChecks.NativeImage.CertificateFileControls
