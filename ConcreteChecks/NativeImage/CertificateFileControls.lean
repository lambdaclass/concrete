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
`ImageClaims.answerInput` and `trapInput`, in single-file mode (`project absent`). Each claim's
inventory is the publication's line for the image under a backend's image name
(`inventoryFor`: `NativePolicy.inventoryLine` of the image's SHA-256, the line the inventory
`concrete build` publishes lists, `Native.inventory_lists`); the verifier derives the backend from
the image's code (`ImageBackend.imageBackend`, the `*_backend` theorems), requires the inventory to
name it, and binds the `checked` route.

**Accepted** (`*_verified`): for each of the four images, `issue` writes the certificate the image's
bytes determine (`CheckWitnesses.*_derived`, accepted by `check`, `CheckWitnesses.*_checked`), whose
observation reads as the source semantics' observation of the program the registered frontend
reads from the image's source (`ImageClaims.answer_reads`, `trap_reads`), and `verify` accepts that
text with that certificate.

**Refused**, each for the reason named. An entry says what it changes of an accepted image, claim
(source, project, inventory) and text; a line of the binding the change rewrites changes with it, and
where more than one thing changes, or another check would refuse the input too, the entry says so:
- `answer_under_trap_refused`: the source claimed, and the text's source digest and path with it:
  the `answer` LCB image claimed as the `trap` source's: `issue` refuses it and `verify` refuses the
  writer's output of its certificate under that claim, both at the source claim (`.observation`:
  `ImageClaims.answer_not_trap`), though `check` accepts the image with the certificate and the
  binding is the one the claim determines;
- `flipped_byte_refused`: the `answer` LCB image with ELF identification padding byte 9 changed,
  which `check` still accepts with the certificate (`flipped_checked`), and the inventory, which
  lists the changed image, with the text unchanged: both its digests differ from the text's, and it
  is refused at the image's (`.binding .image`); `unlisted_refused`: the original image and text
  with that inventory, which does not list the image (`.inventory`; its digest differs too);
- `reordered_row_refused`: rows 0 and 1 swapped (`.order 0`); `reordered_renumbered_refused`: the
  certificate with those rows swapped, written by the writer, passes the reader and `check` refuses
  it (`.check`);
- `missing_row_refused`: row 1's line deleted (`.count`); `missing_renumbered_refused`: the
  certificate without row 1, written by the writer, is refused by `check`;
- `other_source_refused`: the certificate written for the `trap` source's bytes at the `answer` path
  (`.binding .source`); `other_path_refused`: the `trap` LCB certificate verified with the `trap`
  source's bytes loaded at another path (`.binding .path`); `other_project_refused`: written for a
  project whose root manifest the resolver admits (`otherProject_admitted`, `.binding .project`); in
  each the binding's fields of that input alone change; `other_route_refused`,
  `other_backend_refused`, `other_target_refused`, `other_profiles_refused`: written with the
  binding's route `unchecked`, backend LLVM, x86_64-linux and the 4 KiB profile alone, each refused
  at that binding field;
- the backend labels, each against the backend the image's code shows: `answer_relabelled_refused`
  and `trap_relabelled_refused`, the round 3 review's counterexamples: an LCB image with its
  inventory naming it `llvm.exe` and the certificate issued before that comparison existed, whose
  `backend llvm` and `inventory` lines agree with that inventory (for `trap` its ending is `writeAll
  lcb 0x86`), refused by `issue` and by `verify` (`.mislabelled`); `answer_only_label` and
  `trap_only_label`: every other check passes, so only that comparison refuses them.
  `renamed_image_refused`, the faithful `answer` LCB certificate with that inventory
  (`.mislabelled`; the inventory's digest differs from the text's too); `relabelled_refused`, the
  round 2 review's probe, the certificate labelled `backend llvm` and `route unchecked` with its
  faithful inventory (`.binding .backend`); `other_ending_refused`, the `trap` LCB certificate with
  its ending at LLVM's `write_all` (`.ending`, before `check`, which would refuse it too);
  `unrecognized_refused`, the `answer` LCB image with one byte of its `write_all`, which its run
  never reaches, changed, and the inventory listing it, with the text unchanged: `check` accepts it
  (`unrecognized_checked`), but its code is neither backend's (`.backend`, before the two digests,
  which differ too);
- `both_bodies_refused`, the round 4 review's counterexample: the `answer` LCB image with LLVM's
  `write_all` and `write` stub, from the `answer` LLVM image, written into the part of the file its
  executable segment's page maps, and the segment's two sizes raised so that its file range ends one
  byte into that body (`both_bodies_held`: both bodies are in it, LLVM's first instruction not
  within the file range). The inventory lists it and the text is the writer's under its digests:
  `issue` and `verify` refuse it (`.backend`), and every other check passes
  (`both_bodies_only_backend`);
- the inventory: `both_names_refused`, an inventory listing the image under both names
  (`.inventory`; its digest differs from the text's too); `other_inventory_refused`, its inventory
  with one more line, which still lists it as `lcb.exe` (`.binding .inventory`);
- transfers (`verify_transfer`): `transfer_refused`, the `answer` LLVM certificate naming the
  `answer` LCB image and its certificate file, verified with those files; `other_lcb_image_refused`,
  the `answer` LLVM certificate naming the `trap` LCB image, verified with the `trap` LCB image and
  its certificate file; both refused because a transfer needs the equivalence proof (`.transfer`).
  `transfer_fields_refused`: the first text verified without the LCB files is refused at
  `.binding .lcbImage`;
- reader refusals: a leading zero (`.noncanonical`), a version 2 (`.version`), an instruction that
  is not a form (`system true 0x0`, `.form 3`), a row repeating an address (`.duplicate`), an extra
  line (`.count`), bytes after the last newline (`.text`).
-/

namespace ConcreteChecks.NativeImage.CertificateFileControls

open Concrete Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.CertificateText
open Concrete.NativeImage.CertificateFile
open Concrete.NativeImage.ImageBackend (imageBackend writeAllCode)
open Concrete.NativeImage.Arm64Check (Certificate check certificateOf)
open Concrete.Certificate (frontend sourceObservation)
open ConcreteChecks.NativeImage.Fixtures
open ConcreteChecks.NativeImage.CheckWitnesses
open ConcreteChecks.NativeImage.ImageClaims (answerText trapText answerInput trapInput answerProgram
  trapProgram answerObservation trapObservation answer_reads trap_reads answer_not_trap)

/-! ## Claims and texts -/

/-- The publication's inventory line for an image under a backend's image name: the line
`NativePolicy.inventoryLine` renders for the image's SHA-256 (`listedDigest`), which the published
inventory of a build whose run wrote the image under that name lists (`Native.inventory_lists`). -/
def inventoryFor (image : LEBytes) (backend : Interfaces.BackendKind) : Bytes :=
  match listedDigest image with
  | some d => inventoryLineOf d backend
  | none => []

/-- The `answer` (`trap`) source's claim for an image, with the inventory listing it under a
backend's image name. -/
def answerClaim (image : LEBytes) (backend : Interfaces.BackendKind) : Claim :=
  ⟨answerInput, .absent, inventoryFor image backend⟩
def trapClaim (image : LEBytes) (backend : Interfaces.BackendKind) : Claim :=
  ⟨trapInput, .absent, inventoryFor image backend⟩

/-- The writer's output for an image, a claim and a certificate, under the binding the inputs
determine, with `edit` applied to the binding (the identity for a faithful certificate). -/
def writeFor (image : LEBytes) (c : Claim) (cert : Certificate) (edit : Binding → Binding := id) : Bytes :=
  match bindingOf image c with
  | .ok b => write ⟨edit b, cert⟩
  | .error _ => []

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

/-! ## The backends the images' code shows -/

theorem answerLcb_backend : imageBackend aarch64Linux_answer_lcb = some .lcb := by decide +kernel
theorem answerLlvm_backend : imageBackend aarch64Linux_answer_llvm = some .llvm := by decide +kernel
theorem trapLcb_backend : imageBackend aarch64Linux_trap_lcb = some .lcb := by decide +kernel
theorem trapLlvm_backend : imageBackend aarch64Linux_trap_llvm = some .llvm := by decide +kernel

/-! ## Accepted -/

/-- The verdicts of `issue` and of `verify` on its output, for an image whose bytes determine a
certificate `check` accepts, whose ending is at the `write_all` of the backend the image's code
shows, under a claim whose source the frontend reads. -/
theorem issued {image : LEBytes} {c : Claim} {cert : Certificate} {program : ConcreteSpec.Surface0.Program}
    {backend : Interfaces.BackendKind} (shown : imageBackend image = some backend)
    (agrees : endingAgrees backend cert.ending = true) (derived : certificateOf image = some cert) (ok : check image cert = true)
    (defined : (bindingOf image c).toOption.isSome = true) (read : frontend c.input = some program) :
    (ImageReplay.sourceReads c.input program cert = true →
      issue image c = .ok (writeFor image c cert) ∧ verify image c none (writeFor image c cert) = .ok cert) ∧
    (ImageReplay.sourceReads c.input program cert = false →
      issue image c = .error .observation ∧ verify image c none (writeFor image c cert) = .error .observation) := by
  cases hbo : bindingOf image c with
  | error e => simp [hbo, Except.toOption] at defined
  | ok b =>
  have hb := hbo
  have same : b.backend = backend := Option.some.inj ((bindingOf_ok hb).2.2.1.symm.trans shown)
  have checks := certificateChecks_eq (same ▸ agrees) ok read
  have text : writeFor image c cert = write ⟨b, cert⟩ := by simp [writeFor, hb]
  refine ⟨fun reads => ?_, fun reads => ?_⟩ <;> rw [reads] at checks <;>
    simp only [ite_true, ite_false, Bool.false_eq_true] at checks <;>
    exact ⟨by rw [issue_eq derived hb, checks]; simp [Except.map, text],
      by rw [text, verify_write hb ok, checks]; rfl⟩

/-- The texts `issue` writes. -/
def answerLcbText : Bytes := writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
def answerLlvmText : Bytes := writeFor aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) answerLlvmCert
def trapLcbText : Bytes := writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) trapLcbCert
def trapLlvmText : Bytes := writeFor aarch64Linux_trap_llvm (trapClaim aarch64Linux_trap_llvm .llvm) trapLlvmCert

theorem answerLcb_verified :
    issue aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) = .ok answerLcbText ∧
      verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none answerLcbText = .ok answerLcbCert :=
  (issued answerLcb_backend rfl answerLcb_derived answerLcb_checked (by decide +kernel) answer_frontend).1 (answer_sourceReads rfl)
theorem answerLlvm_verified :
    issue aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) = .ok answerLlvmText ∧
      verify aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) none answerLlvmText = .ok answerLlvmCert :=
  (issued answerLlvm_backend rfl answerLlvm_derived answerLlvm_checked (by decide +kernel) answer_frontend).1 (answer_sourceReads rfl)
theorem trapLcb_verified :
    issue aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) = .ok trapLcbText ∧
      verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) none trapLcbText = .ok trapLcbCert :=
  (issued trapLcb_backend rfl trapLcb_derived trapLcb_checked (by decide +kernel) trap_frontend).1 (trap_sourceReads rfl)
theorem trapLlvm_verified :
    issue aarch64Linux_trap_llvm (trapClaim aarch64Linux_trap_llvm .llvm) = .ok trapLlvmText ∧
      verify aarch64Linux_trap_llvm (trapClaim aarch64Linux_trap_llvm .llvm) none trapLlvmText = .ok trapLlvmCert :=
  (issued trapLlvm_backend rfl trapLlvm_derived trapLlvm_checked (by decide +kernel) trap_frontend).1 (trap_sourceReads rfl)

/-! ## Refused: the source claim -/

/-- The `answer` LCB certificate written under the `trap` source's claim. -/
def answerUnderTrapText : Bytes := writeFor aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) answerLcbCert

theorem answer_under_trap_refused :
    issue aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) = .error .observation ∧
      verify aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) none answerUnderTrapText = .error .observation :=
  (issued answerLcb_backend rfl answerLcb_derived answerLcb_checked (by decide +kernel) trap_frontend).2
    (answer_not_trap_sourceReads rfl)

/-! ## Refused: the image -/

/-- ELF identification padding byte 9 of the `answer` LCB image, which no reader of the image
interprets. -/
def paddingOffset : Nat := 9

theorem padding_byte : aarch64Linux_answer_lcb.get paddingOffset = some 0 := by decide +kernel

/-- The `answer` LCB image with that padding byte set to 1. -/
def flipped : LEBytes := ElfControls.patch aarch64Linux_answer_lcb paddingOffset 1 1

/-- `check` still accepts the flipped image with the `answer` LCB certificate: its changed
digests, the image's and its inventory's, refuse it, the image's first. -/
theorem flipped_checked : check flipped answerLcbCert = true := by decide +kernel

theorem flipped_byte_refused :
    verify flipped (answerClaim flipped .lcb) none answerLcbText = .error (.binding .image) := by
  decide +kernel

/-- The original image with the inventory of the flipped image's build, which does not list it. -/
theorem unlisted_refused :
    verify aarch64Linux_answer_lcb (answerClaim flipped .lcb) none answerLcbText = .error .inventory := by
  decide +kernel

/-! ## Refused: the rows (the first row is line 17, from 0) -/

theorem reordered_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (swapLines 17 18) answerLcbText) =
      .error (.order 0) := by decide +kernel

/-- The `answer` LCB certificate with rows 0 and 1 swapped. -/
def reorderedCert : Certificate :=
  { answerLcbCert with code := swapLines 0 1 answerLcbCert.code }

theorem reordered_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) reorderedCert) = .error .check := by
  decide +kernel

theorem missing_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (·.eraseIdx 18) answerLcbText) =
      .error .count := by decide +kernel

theorem missing_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb)
        { answerLcbCert with code := answerLcbCert.code.eraseIdx 1 }) = .error .check := by
  decide +kernel

/-! ## Refused: the binding -/

/-- The `trap` source's bytes loaded at the `answer` source's path. -/
@[irreducible] def trapBytesAtAnswerPath : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_source_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim aarch64Linux_answer_lcb .lcb with input := trapBytesAtAnswerPath } answerLcbCert) =
      .error (.binding .source) := by decide +kernel

/-- The `trap` source's bytes loaded at another path. -/
@[irreducible] def trapElsewhere : Stages.Input :=
  (Stages.Input.load "tests/slice0/elsewhere/trap.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_path_refused :
    verify aarch64Linux_trap_lcb ⟨trapElsewhere, .absent, inventoryFor aarch64Linux_trap_lcb .lcb⟩ none trapLcbText =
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
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim aarch64Linux_answer_lcb .lcb with project := otherProject } answerLcbCert) =
      .error (.binding .project) := by decide +kernel

theorem other_route_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with route := .unchecked }) = .error (.binding .route) := by decide +kernel

theorem other_backend_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with backend := .llvm }) = .error (.binding .backend) := by decide +kernel

/-- **The relabelled certificate** (the probe of the round 2 review): the `answer` LCB certificate
labelled `backend llvm` and `route unchecked`, verified with the inventory of its build, is refused
at the backend, which the verifier derives from the image's code. -/
theorem relabelled_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with backend := .llvm, route := .unchecked }) = .error (.binding .backend) := by
  decide +kernel

/-- The `answer` LCB certificate verified with an inventory naming the image `llvm.exe`: the
image's code shows LCB. -/
theorem renamed_image_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) none answerLcbText =
      .error .mislabelled := by decide +kernel

/-- **The relabelling of the round 3 review**: the binding `b` with the label `backend llvm` and the
digest of the inventory naming the image `llvm.exe`. -/
def relabel (image : LEBytes) (b : Binding) : Binding :=
  { b with
    backend := .llvm
    inventory := (Evidence.Digest.shaList .inventory (inventoryFor image .llvm)).getD b.inventory }

/-- `issue` and `verify` refuse what `bindingOf` refuses, for the same reason. -/
theorem binding_refused {image : LEBytes} {c : Claim} {cert : Certificate} {e : CertificateFile.Refusal}
    (derived : certificateOf image = some cert) (h : bindingOf image c = .error e) (text : Bytes) :
    issue image c = .error e ∧ verify image c none text = .error e := by
  simp [issue, derived, h, verify, verifyWith]

/-- **The `answer` LCB image labelled `llvm`** by its inventory and its certificate. -/
theorem answer_relabelled_refused :
    issue aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) = .error .mislabelled ∧
      verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) none
        (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
          (relabel aarch64Linux_answer_lcb)) = .error .mislabelled :=
  binding_refused answerLcb_derived (by decide +kernel) _

/-- **The `trap` LCB image labelled `llvm`** by its inventory and its certificate, whose ending is
`writeAll lcb 0x86`. -/
theorem trap_relabelled_refused :
    issue aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .llvm) = .error .mislabelled ∧
      verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .llvm) none
        (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) trapLcbCert
          (relabel aarch64Linux_trap_lcb)) = .error .mislabelled :=
  binding_refused trapLcb_derived (by decide +kernel) _

/-- Everything `verify` checks of a relabelled text but the label against the image's code: the
inventory names LLVM for the image, the text reads as the certificate under the relabelled binding,
and the certificate passes `certificateChecks`. -/
theorem relabelled_otherwise {image : LEBytes} {c : Claim} {cert : Certificate}
    {program : ConcreteSpec.Surface0.Program} (defined : (bindingOf image c).toOption.isSome = true)
    (agrees : endingAgrees .lcb cert.ending = true) (ok : check image cert = true)
    (read : frontend c.input = some program) (reads : ImageReplay.sourceReads c.input program cert = true) :
    ∃ b, bindingOf image c = .ok b ∧
      CertificateFile.read (relabel image b) (writeFor image c cert (relabel image)) = .ok cert ∧
      certificateChecks image .lcb c.input cert = .ok () := by
  cases hb : bindingOf image c with
  | error e => simp [hb, Except.toOption] at defined
  | ok b =>
    refine ⟨b, rfl, ?_, by simp [certificateChecks_eq agrees ok read, reads]⟩
    simp only [writeFor, hb]
    exact read_write_of_check _ ok

/-- **Only the label refuses the `answer` counterexample**: its inventory names LLVM, and every
check but the label's against the image's code passes. -/
theorem answer_only_label :
    listedBackend aarch64Linux_answer_lcb (inventoryFor aarch64Linux_answer_lcb .llvm) = some .llvm ∧
      ∃ b, bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) = .ok b ∧
        CertificateFile.read (relabel aarch64Linux_answer_lcb b)
          (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
            (relabel aarch64Linux_answer_lcb)) = .ok answerLcbCert ∧
        certificateChecks aarch64Linux_answer_lcb .lcb answerInput answerLcbCert = .ok () :=
  ⟨by decide +kernel, relabelled_otherwise (c := answerClaim aarch64Linux_answer_lcb .lcb)
    (by decide +kernel) rfl answerLcb_checked answer_frontend (answer_sourceReads rfl)⟩

/-- **Only the label refuses the `trap` counterexample.** -/
theorem trap_only_label :
    listedBackend aarch64Linux_trap_lcb (inventoryFor aarch64Linux_trap_lcb .llvm) = some .llvm ∧
      ∃ b, bindingOf aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) = .ok b ∧
        CertificateFile.read (relabel aarch64Linux_trap_lcb b)
          (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) trapLcbCert
            (relabel aarch64Linux_trap_lcb)) = .ok trapLcbCert ∧
        certificateChecks aarch64Linux_trap_lcb .lcb trapInput trapLcbCert = .ok () :=
  ⟨by decide +kernel, relabelled_otherwise (c := trapClaim aarch64Linux_trap_lcb .lcb)
    (by decide +kernel) rfl trapLcb_checked trap_frontend (trap_sourceReads rfl)⟩

/-- The `trap` LCB certificate with its ending at LLVM's `write_all`. -/
def otherEndingCert : Certificate := { trapLcbCert with ending := .writeAll .llvm 0x86 }

/-- It is refused at its ending under the `trap` LCB image's faithful binding. -/
theorem other_ending_refused :
    verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) none
      (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) otherEndingCert) =
      .error .ending := by decide +kernel

/-- The `answer` LCB image with the first byte of its `write_all` (address `0x2101ac`, file offset
`0x1ac`) changed. -/
def unrecognized : LEBytes := ElfControls.patch aarch64Linux_answer_lcb 0x1ac 1 0

/-- `check` still accepts it: the `answer` run never reaches `write_all`. -/
theorem unrecognized_checked : check unrecognized answerLcbCert = true := by decide +kernel

theorem unrecognized_refused :
    verify unrecognized (answerClaim unrecognized .lcb) none answerLcbText = .error .backend := by
  decide +kernel

/-- **The image of the round 4 review**: the `answer` LCB image with LLVM's `write_all` and `write`
stub (`0xd8` bytes at file offset `0x1b4` of the `answer` LLVM image) written at file offset `0x400`,
and the file and memory sizes of its executable segment (at offsets 208 and 216, the header table's
third row) set to `0x2a9`. The segment starts at address `0x210158` and file offset `0x158`, so its
file range ends at `0x210401`, one byte into LLVM's body at `0x210400`; its page maps the rest. -/
def bothBodies : LEBytes :=
  ElfControls.patch (ElfControls.patch
    (ElfControls.patch aarch64Linux_answer_lcb 0x400 0xd8 (aarch64Linux_answer_llvm.value / 256 ^ 0x1b4))
    208 8 0x2a9) 216 8 0x2a9

/-- Both backends' `write_all` are in it, LLVM's at an address whose instruction runs past the
executable segments' file ranges. -/
theorem both_bodies_held :
    (match parseWith aarch64Linux bothBodies.length (readLEFrom bothBodies.get) with
      | .ok h =>
        let M := Arm64Check.imageMemory aarch64Linux h bothBodies.get
        writeAllCode M .lcb 0x2101ac && writeAllCode M .llvm 0x210400 &&
          h.segments.all fun s => !(s.executable && s.fileContains 0x210403)
      | .error _ => false) = true := by decide +kernel

theorem bothBodies_derived : certificateOf bothBodies = some answerLcbCert := by decide +kernel
theorem bothBodies_checked : check bothBodies answerLcbCert = true := by decide +kernel

/-- The `answer` LCB binding with the digests of another image and of the inventory listing that
image as `lcb.exe`. -/
def rebind (image : LEBytes) (b : Binding) : Binding :=
  { b with
    image := (imageDigest image).getD b.image
    inventory := (Evidence.Digest.shaList .inventory (inventoryFor image .lcb)).getD b.inventory }

/-- The text a verifier that took it for an LCB image would accept. -/
def bothBodiesText : Bytes :=
  writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert (rebind bothBodies)

/-- **An image holding both backends' `write_all` is refused**, by `issue` and by `verify`. -/
theorem both_bodies_refused :
    issue bothBodies (answerClaim bothBodies .lcb) = .error .backend ∧
      verify bothBodies (answerClaim bothBodies .lcb) none bothBodiesText = .error .backend :=
  binding_refused bothBodies_derived (by decide +kernel) _

theorem answerLcb_bound :
    (bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb)).toOption.isSome = true := by
  decide +kernel
theorem bothBodies_digest : (imageDigest bothBodies).isSome = true := by decide +kernel
theorem bothBodies_inventory :
    (Evidence.Digest.shaList .inventory (inventoryFor bothBodies .lcb)).isSome = true := by decide +kernel
theorem bothBodies_listed : listedBackend bothBodies (inventoryFor bothBodies .lcb) = some .lcb := by
  decide +kernel

/-- **Only the backend refuses it**: its digests are defined, its inventory names it as LCB's, and
the text reads as its certificate under the binding of its digests, which passes
`certificateChecks` for LCB. -/
theorem both_bodies_only_backend :
    listedBackend bothBodies (inventoryFor bothBodies .lcb) = some .lcb ∧
      ∃ b, bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) = .ok b ∧
        imageDigest bothBodies = some (rebind bothBodies b).image ∧
        Evidence.Digest.shaList .inventory (inventoryFor bothBodies .lcb) = some (rebind bothBodies b).inventory ∧
        CertificateFile.read (rebind bothBodies b) bothBodiesText = .ok answerLcbCert ∧
        certificateChecks bothBodies .lcb answerInput answerLcbCert = .ok () := by
  refine ⟨bothBodies_listed, ?_⟩
  have defined := answerLcb_bound
  cases hb : bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) with
  | error e => simp [hb, Except.toOption] at defined
  | ok b =>
    obtain ⟨d, hd⟩ := Option.isSome_iff_exists.mp bothBodies_digest
    obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp bothBodies_inventory
    refine ⟨b, rfl, by simp [rebind, hd], by simp [rebind, hv], ?_,
      by simp [certificateChecks_eq (backend := .lcb) rfl bothBodies_checked answer_frontend,
        answer_sourceReads (cert := answerLcbCert) rfl]⟩
    simp only [bothBodiesText, writeFor, hb]
    exact read_write_of_check _ bothBodies_checked

/-- An inventory listing the image under both image names names no backend. -/
theorem both_names_refused :
    verify aarch64Linux_answer_lcb
      ⟨answerInput, .absent, inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_answer_lcb .llvm⟩
      none answerLcbText = .error .inventory := by decide +kernel

/-- An inventory that still lists the image as `lcb.exe`, with one more line: another inventory,
refused at its digest. -/
theorem other_inventory_refused :
    verify aarch64Linux_answer_lcb
      ⟨answerInput, .absent, inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_trap_lcb .lcb⟩
      none answerLcbText = .error (.binding .inventory) := by decide +kernel

theorem other_target_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with target := .x86_64Linux }) = .error (.binding .target) := by decide +kernel

theorem other_profiles_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with profiles := [4096] }) = .error (.binding .profiles) := by decide +kernel

/-! ## Refused: transfers -/

/-- The transfer naming an LCB image and the bytes of its certificate file. -/
def transferTo (lcbImage : LEBytes) (lcbText : Bytes) : Option Transfer := do
  pure ⟨← imageDigest lcbImage, ← Evidence.Digest.shaList .evidence lcbText⟩

/-- The `answer` LLVM certificate naming an LCB image and its certificate file. -/
def answerLlvmNaming (lcbImage : LEBytes) (lcbText : Bytes) : Bytes :=
  writeFor aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) answerLlvmCert
    fun b => { b with transfer := transferTo lcbImage lcbText }

theorem transfer_refused :
    verify aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) (some (aarch64Linux_answer_lcb, answerLcbText))
      (answerLlvmNaming aarch64Linux_answer_lcb answerLcbText) = .error .transfer :=
  verify_transfer ..

theorem other_lcb_image_refused :
    verify aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) (some (aarch64Linux_trap_lcb, trapLcbText))
      (answerLlvmNaming aarch64Linux_trap_lcb trapLcbText) = .error .transfer :=
  verify_transfer ..

theorem transfer_fields_refused :
    verify aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) none
      (answerLlvmNaming aarch64Linux_answer_lcb answerLcbText) = .error (.binding .lcbImage) := by
  decide +kernel

/-! ## Refused: the reader -/

theorem leading_zero_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 13 [kwWindow, ascii "064"]) answerLcbText) = .error .noncanonical := by decide +kernel

theorem version_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 0 [kwVersion, ascii "2"]) answerLcbText) = .error .version := by decide +kernel

/-- Row `i` of the `answer` LCB certificate. -/
def answerRow (i : Nat) : Nat × Arm64Launch.Form := answerLcbCode.getD i (0, .nop)

theorem unknown_form_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 20 [kwRow, ascii "3", hexNat (answerRow 3).1, ascii "system", ascii "true",
        ascii "0x0"]) answerLcbText) = .error (.form 3) := by decide +kernel

theorem duplicate_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 18 (kwRow :: ascii "1" :: hexNat (answerRow 0).1 :: formSyntax (answerRow 1).2))
        answerLcbText) = .error (.duplicate (answerRow 0).1) := by decide +kernel

theorem extra_line_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (· ++ [[kwRow]]) answerLcbText) =
      .error .count := by decide +kernel

theorem trailing_data_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (answerLcbText ++ ascii "x") = .error .text := by
  decide +kernel

end ConcreteChecks.NativeImage.CertificateFileControls
