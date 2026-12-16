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
name it, and binds the claim's route, the one that built the image.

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
  is refused at the image's (`.binding .image`); `flipped_digest_refused`: that image and inventory with
  the text the writer gives for them, which `verify` accepts, and that text with only its image digest
  changed to the unflipped image's (`.binding .image`); `unlisted_refused`: the original image and text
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
  `unchecked_as_checked_refused` (the `trap` LCB certificate, issued for the unchecked build, where the
  checked route is claimed, `.binding .route`), `other_backend_refused`, `other_target_refused`, `other_profiles_refused`: written with the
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
- reader refusals: a leading zero (`.noncanonical`), a version 1 (`.version`), an instruction that
  is not a form (`system true 0x0`, `.form 3`), a row repeating an address (`.duplicate`), an extra
  line (`.count`), bytes after the last newline (`.text`).

**Cost.** This module is in the default build, so every CI job that builds the default targets checks
it. Evaluating each verdict whole repeated an image's digests and backend search in every theorem:
20 min 35 s and 12.2 GB peak RSS for this file (one `lean` process, 2026-12-15). The kernel now
evaluates each of them once per image ("Shared kernel computations") and the verdicts follow from
those theorems and the reader's round trip (`parse_write`): 2 min 40 s and 5.1 GB on the same host. A
new control should rewrite with the shared theorems, not apply `decide +kernel` to a whole `verify`.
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
  ⟨.checked, answerInput, .absent, inventoryFor image backend⟩
def trapClaim (image : LEBytes) (backend : Interfaces.BackendKind) : Claim :=
  ⟨.unchecked, trapInput, .absent, inventoryFor image backend⟩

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

/-! ## Shared kernel computations

An image's backend search and its two SHA-256 digests are nearly all the work of a verdict. The kernel
evaluates each once per image, in the theorems here and above, and the verdicts below rewrite with
them. As with `CheckWitnesses`' certificates, a digest is a pinned literal equal to the computed one
by a kernel evaluation, because the kernel would recompute an unevaluated digest at every use. -/

/-- The 32 bytes of a SHA-256 value written as a number, most significant first. -/
def bytes32 (n : Nat) : Bytes := (List.range 32).map fun i => UInt8.ofNat (n / 256 ^ (31 - i))

/-- A raw SHA-256 value, and an evidence digest, of those bytes. -/
def rawSha (n : Nat) : ByteArray := ⟨(bytes32 n).toArray⟩
def digestLit {d : Evidence.DigestDomain} (n : Nat) : Evidence.Digest d :=
  ⟨rawSha n, by
    delta Evidence.digestWidth; simp [rawSha, bytes32, ByteArray.size]⟩

theorem listed_of {image : LEBytes} {n : Nat}
    (h : (listedDigest image).map (·.data.toList) = some (bytes32 n)) : listedDigest image = some (rawSha n) := by
  obtain ⟨d, hd, e⟩ := Option.map_eq_some_iff.mp h
  rw [hd, rawSha, ← e]

/-- The raw SHA-256 of the images: for the committed ones, the digest `Fixtures` names. -/
theorem answerLcb_listed : listedDigest aarch64Linux_answer_lcb =
    some (rawSha 0xb1dd8c78225015107f64908db0551d3b7ada47db15f37bec9a53446c57c416d4) := listed_of (by decide +kernel)
theorem answerLlvm_listed : listedDigest aarch64Linux_answer_llvm =
    some (rawSha 0x062f68671ffa5e3b8da458b945ec7ce40b2ebd1e9727b90f3a725453809fdabe) := listed_of (by decide +kernel)
theorem trapLcb_listed : listedDigest aarch64Linux_trap_lcb =
    some (rawSha 0x435c474301e6d42b86e4e38aaddd8b030a5c52edcfb616fba89ac780e29a1cfd) := listed_of (by decide +kernel)
theorem trapLlvm_listed : listedDigest aarch64Linux_trap_llvm =
    some (rawSha 0xc0e02aedd516d17a9360f91a050c583b4d3b32006011b721bc0a09a5d79e40e0) := listed_of (by decide +kernel)

theorem inventoryFor_eq {image : LEBytes} {d : ByteArray} (listed : listedDigest image = some d)
    (backend : Interfaces.BackendKind) : inventoryFor image backend = inventoryLineOf d backend := by
  simp [inventoryFor, listed]

/-- `listedBackend` of an image with that SHA-256. -/
def namedBackend (d : ByteArray) (inventory : Bytes) : Option Interfaces.BackendKind :=
  match decide (Lists inventory (inventoryLineOf d .llvm)), decide (Lists inventory (inventoryLineOf d .lcb)) with
  | true, false => some .llvm
  | false, true => some .lcb
  | _, _ => none

theorem listedBackend_eq {image : LEBytes} {d : ByteArray} (listed : listedDigest image = some d)
    (inventory : Bytes) : listedBackend image inventory = namedBackend d inventory := by
  delta listedBackend; rw [listed]; rfl

/-! The lemmas below take a claim's fields, not the claim: a projection of `answerClaim …` against the
field's value makes the kernel evaluate the value, a digest. -/

/-- The digests of a claim's inputs are defined. -/
def Digested (image : LEBytes) (input : Stages.Input) (inventory : Bytes) : Prop :=
  (imageDigest image).isSome = true ∧ (Evidence.Digest.shaList .inventory inventory).isSome = true ∧
    (Evidence.Digest.shaList .source input.source.data.toList).isSome = true

theorem digested_of {image : LEBytes} {d : ByteArray} {input : Stages.Input} {backend : Interfaces.BackendKind}
    (listed : listedDigest image = some d) {other : LEBytes} (hi : (imageDigest other).isSome = true)
    (hv : (Evidence.Digest.shaList .inventory (inventoryLineOf d backend)).isSome = true)
    (hs : (Evidence.Digest.shaList .source input.source.data.toList).isSome = true) :
    Digested other input (inventoryFor image backend) :=
  ⟨hi, by rw [inventoryFor_eq listed]; exact hv, hs⟩

/-- `bindingOf` on digested inputs, by the backend the image's code shows and the one the inventory
names. -/
theorem bindingOf_ok_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input} {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {backend : Interfaces.BackendKind}
    {i : Evidence.Digest .executable} {v : Evidence.Digest .inventory} {s : Evidence.Digest .source}
    (hi : imageDigest image = some i) (hv : Evidence.Digest.shaList .inventory inventory = some v)
    (hs : Evidence.Digest.shaList .source input.source.data.toList = some s)
    (shown : imageBackend image = some backend) (named : listedBackend image inventory = some backend) :
    bindingOf image ⟨route, input, project, inventory⟩ = .ok ⟨i, .aarch64Linux, checkedProfiles, backend, v, route, s,
      input.path.toUTF8.data.toList, project, none⟩ := by
  delta bindingOf; simp [hi, hv, hs, shown, named]

theorem bound_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input} {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {backend : Interfaces.BackendKind} (digested : Digested image input inventory)
    (shown : imageBackend image = some backend) (named : listedBackend image inventory = some backend) :
    (bindingOf image ⟨route, input, project, inventory⟩).toOption.isSome = true := by
  obtain ⟨hi, hv, hs⟩ := digested
  obtain ⟨_, hi⟩ := Option.isSome_iff_exists.mp hi
  obtain ⟨_, hv⟩ := Option.isSome_iff_exists.mp hv
  obtain ⟨_, hs⟩ := Option.isSome_iff_exists.mp hs
  rw [bindingOf_ok_of hi hv hs shown named]; rfl

theorem binding_of_bound {image : LEBytes} {c : Claim} (bound : (bindingOf image c).toOption.isSome = true) :
    ∃ b, bindingOf image c = .ok b := by
  cases hb : bindingOf image c with
  | error e => simp [hb, Except.toOption] at bound
  | ok b => exact ⟨b, rfl⟩

theorem unshown_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input} {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} (digested : Digested image input inventory)
    (shown : imageBackend image = none) : bindingOf image ⟨route, input, project, inventory⟩ = .error .backend := by
  obtain ⟨hi, hv, hs⟩ := digested
  obtain ⟨_, hi⟩ := Option.isSome_iff_exists.mp hi
  obtain ⟨_, hv⟩ := Option.isSome_iff_exists.mp hv
  obtain ⟨_, hs⟩ := Option.isSome_iff_exists.mp hs
  delta bindingOf; simp [hi, hv, hs, shown]

theorem unnamed_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input} {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {backend : Interfaces.BackendKind} (digested : Digested image input inventory)
    (shown : imageBackend image = some backend) (named : listedBackend image inventory = none) :
    bindingOf image ⟨route, input, project, inventory⟩ = .error .inventory := by
  obtain ⟨hi, hv, hs⟩ := digested
  obtain ⟨_, hi⟩ := Option.isSome_iff_exists.mp hi
  obtain ⟨_, hv⟩ := Option.isSome_iff_exists.mp hv
  obtain ⟨_, hs⟩ := Option.isSome_iff_exists.mp hs
  delta bindingOf; simp [hi, hv, hs, shown, named]

theorem mislabelled_of {image : LEBytes} {route : Interfaces.Route} {input : Stages.Input} {project : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {backend named : Interfaces.BackendKind}
    (digested : Digested image input inventory) (shown : imageBackend image = some backend)
    (names : listedBackend image inventory = some named) (other : named ≠ backend) :
    bindingOf image ⟨route, input, project, inventory⟩ = .error .mislabelled := by
  obtain ⟨hi, hv, hs⟩ := digested
  obtain ⟨_, hi⟩ := Option.isSome_iff_exists.mp hi
  obtain ⟨_, hv⟩ := Option.isSome_iff_exists.mp hv
  obtain ⟨_, hs⟩ := Option.isSome_iff_exists.mp hs
  delta bindingOf; simp [hi, hv, hs, shown, names, other]

/-- The binding of the same image and inventory under another source and project. -/
theorem bindingOf_retarget {image : LEBytes} {route : Interfaces.Route} {input₀ input : Stages.Input} {project₀ : Driver.Project.ManifestIdentity}
    {inventory : Bytes} {b : Binding} (hb : bindingOf image ⟨route, input₀, project₀, inventory⟩ = .ok b)
    {s : Evidence.Digest .source}
    (hs : Evidence.Digest.shaList .source input.source.data.toList = some s)
    (project : Driver.Project.ManifestIdentity) :
    bindingOf image ⟨route, input, project, inventory⟩ =
      .ok { b with source := s, path := input.path.toUTF8.data.toList, project := project } := by
  delta bindingOf at hb ⊢
  rw [hs]
  split at hb
  · rename_i hi hv _
    rw [hi, hv]
    dsimp only
    split at hb
    · cases hb
    · cases hb
    · split at hb
      · rename_i shown named same; cases hb; rw [shown, named]; exact ite_eq_left same
      · cases hb
  · cases hb

/-- The binding of the same image, inventory, source and project on another route. -/
theorem bindingOf_reroute {image : LEBytes} {c : Claim} {b : Binding} (hb : bindingOf image c = .ok b)
    (route : Interfaces.Route) : bindingOf image { c with route } = .ok { b with route } := by
  delta bindingOf at hb ⊢
  dsimp only at hb ⊢
  split at hb
  · split at hb
    · cases hb
    · cases hb
    · split at hb
      · cases hb; exact ite_eq_left ‹_›
      · cases hb
  · cases hb

theorem writeFor_eq {image : LEBytes} {c : Claim} {b : Binding} (hb : bindingOf image c = .ok b)
    (cert : Certificate) (edit : Binding → Binding) : writeFor image c cert edit = write ⟨edit b, cert⟩ := by
  simp [writeFor, hb]

/-- `verify` refuses what `read` refuses under the binding. -/
theorem read_refused {image : LEBytes} {c : Claim} {b : Binding} {text : Bytes} {e : CertificateFile.Refusal}
    (hb : bindingOf image c = .ok b) (h : CertificateFile.read b text = .error e) :
    verify image c none text = .error e := by
  simp [verify, verifyWith, hb, h]

/-! A field that differs after equal ones. -/

theorem mismatch_image {e b : Binding} (h : e.image ≠ b.image) : mismatch e b = some .image := by
  simp [mismatch, h]
theorem mismatch_inventory (b : Binding) {v : Evidence.Digest .inventory} (h : v ≠ b.inventory) :
    mismatch { b with inventory := v } b = some .inventory := by simp [mismatch, h]
theorem mismatch_source (b : Binding) {s : Evidence.Digest .source} {path : List UInt8}
    {project : Driver.Project.ManifestIdentity} (h : b.source ≠ s) :
    mismatch b { b with source := s, path, project } = some .source := by simp [mismatch, h]
theorem mismatch_path (b : Binding) {path path' : List UInt8} (h : path ≠ path') :
    mismatch { b with path } { b with path := path' } = some .path := by simp [mismatch, h]
theorem mismatch_transfer (b : Binding) (t : Transfer) (h : b.transfer = none) :
    mismatch b { b with transfer := some t } = some .lcbImage := by simp [mismatch, h]

/-- The writer's output of a certificate with distinct addresses under another binding is refused at
the first field that differs. -/
theorem field_refused {image : LEBytes} {c : Claim} {b other : Binding} {cert : Certificate} {f : BindingField}
    (hb : bindingOf image c = .ok b) (nd : (cert.code.map Prod.fst).Nodup) (m : mismatch b other = some f) :
    verify image c none (write ⟨other, cert⟩) = .error (.binding f) :=
  read_refused hb (by simp [CertificateFile.read, parse_write ⟨other, cert⟩ nd, m])

/-- The writer's output of a certificate with distinct addresses under the binding the inputs
determine: the verdict of `certificateChecks`. -/
theorem verify_writeFor {image : LEBytes} {c : Claim} {b : Binding} {cert : Certificate}
    (hb : bindingOf image c = .ok b) (nd : (cert.code.map Prod.fst).Nodup) :
    verify image c none (writeFor image c cert) =
      (certificateChecks image b.backend c.input cert).map fun () => cert := by
  rw [writeFor_eq hb]
  simp only [id, verify, verifyWith, hb, read_write b nd]
  cases certificateChecks image b.backend c.input cert <;> rfl

/-- `verify` refuses what `bindingOf` refuses, for the same reason. -/
theorem verify_refused {image : LEBytes} {c : Claim} {e : CertificateFile.Refusal}
    (h : bindingOf image c = .error e) (text : Bytes) : verify image c none text = .error e := by
  simp [verify, verifyWith, h]

/-- `issue` and `verify` refuse what `bindingOf` refuses, for the same reason. -/
theorem binding_refused {image : LEBytes} {c : Claim} {cert : Certificate} {e : CertificateFile.Refusal}
    (derived : certificateOf image = some cert) (h : bindingOf image c = .error e) (text : Bytes) :
    issue image c = .error e ∧ verify image c none text = .error e := by
  exact ⟨by simp [issue, derived, h], verify_refused h text⟩

theorem except_map_error {ε α β : Type} (e : ε) (f : α → β) : (Except.error e).map f = .error e := rfl

/-- `certificateChecks` on a certificate whose ending is another backend's. -/
theorem certificateChecks_ending {image : LEBytes} {backend : Interfaces.BackendKind} {input : Stages.Input}
    {cert : Certificate} (no : endingAgrees backend cert.ending = false) :
    certificateChecks image backend input cert = .error .ending := by
  simp [certificateChecks, no]

/-- `certificateChecks` on a certificate `check` refuses, whose ending is the backend's. -/
theorem certificateChecks_unchecked {image : LEBytes} {backend : Interfaces.BackendKind} {input : Stages.Input}
    {cert : Certificate} (agrees : endingAgrees backend cert.ending = true) (no : check image cert = false) :
    certificateChecks image backend input cert = .error .check := by
  simp [certificateChecks, agrees, no]

-- The elaborator compares the claims below by their arguments instead of evaluating them; the kernel
-- ignores this.
attribute [local irreducible] inventoryFor listedDigest imageDigest imageBackend Evidence.Digest.shaList certificateOf

theorem answerLcb_named (backend : Interfaces.BackendKind) :
    listedBackend aarch64Linux_answer_lcb (inventoryFor aarch64Linux_answer_lcb backend) = some backend := by
  rw [listedBackend_eq answerLcb_listed, inventoryFor_eq answerLcb_listed]; cases backend <;> decide +kernel
theorem answerLlvm_named :
    listedBackend aarch64Linux_answer_llvm (inventoryFor aarch64Linux_answer_llvm .llvm) = some .llvm := by
  rw [listedBackend_eq answerLlvm_listed, inventoryFor_eq answerLlvm_listed]; decide +kernel
theorem trapLcb_named (backend : Interfaces.BackendKind) :
    listedBackend aarch64Linux_trap_lcb (inventoryFor aarch64Linux_trap_lcb backend) = some backend := by
  rw [listedBackend_eq trapLcb_listed, inventoryFor_eq trapLcb_listed]; cases backend <;> decide +kernel
theorem trapLlvm_named :
    listedBackend aarch64Linux_trap_llvm (inventoryFor aarch64Linux_trap_llvm .llvm) = some .llvm := by
  rw [listedBackend_eq trapLlvm_listed, inventoryFor_eq trapLlvm_listed]; decide +kernel

/-- The binding of the `answer` LCB image under its faithful claim. -/
def answerLcbBinding : Binding where
  image := digestLit 0x90a0d3bb6dc68527d3a717de4164cc24e65878095bd4eef46f931d9b0b248662
  target := .aarch64Linux
  profiles := checkedProfiles
  backend := .lcb
  inventory := digestLit 0xa6c638fe3f666a1e6caba4acec0799129ec20bd6a6bbab216fd8d1551a0d08df
  route := .checked
  source := digestLit 0x429dee2c694d30378ed6962e585f08188ddd51c5ee9e0fcdac82797ff3f91143
  path := "tests/slice0/answer.con".toUTF8.data.toList
  project := .absent
  transfer := none

theorem answer_source :
    Evidence.Digest.shaList .source answerInput.source.data.toList = some answerLcbBinding.source := by
  decide +kernel

theorem answerLcb_imageDigest : imageDigest aarch64Linux_answer_lcb = some answerLcbBinding.image := by decide +kernel
theorem answerLcb_path : answerInput.path.toUTF8.data.toList = answerLcbBinding.path := by decide +kernel

theorem answerLcb_binding :
    bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) = .ok answerLcbBinding := by
  have hb := bindingOf_ok_of (route := .checked) (project := .absent)
    (v := answerLcbBinding.inventory) answerLcb_imageDigest
    (show Evidence.Digest.shaList .inventory (inventoryFor aarch64Linux_answer_lcb .lcb) = _ by
      rw [inventoryFor_eq answerLcb_listed]; decide +kernel)
    answer_source answerLcb_backend (answerLcb_named .lcb)
  exact hb.trans (congrArg (fun path => Except.ok { answerLcbBinding with path }) answerLcb_path)

theorem answerLcb_nodup : (answerLcbCert.code.map Prod.fst).Nodup := Arm64Check.check_nodup answerLcb_checked

theorem answerLcb_bound :
    (bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb)).toOption.isSome = true := by
  rw [answerLcb_binding]; rfl
theorem answerLlvm_digested :
    Digested aarch64Linux_answer_llvm answerInput (inventoryFor aarch64Linux_answer_llvm .llvm) :=
  digested_of answerLlvm_listed (by decide +kernel) (by decide +kernel) (by decide +kernel)
theorem trapLcb_bound :
    (bindingOf aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb)).toOption.isSome = true :=
  bound_of (digested_of trapLcb_listed (by decide +kernel) (by decide +kernel) (by decide +kernel))
    trapLcb_backend (trapLcb_named .lcb)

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
  (issued answerLcb_backend rfl answerLcb_derived answerLcb_checked answerLcb_bound answer_frontend).1 (answer_sourceReads rfl)
theorem answerLlvm_verified :
    issue aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) = .ok answerLlvmText ∧
      verify aarch64Linux_answer_llvm (answerClaim aarch64Linux_answer_llvm .llvm) none answerLlvmText = .ok answerLlvmCert :=
  (issued answerLlvm_backend rfl answerLlvm_derived answerLlvm_checked
    (bound_of answerLlvm_digested answerLlvm_backend answerLlvm_named) answer_frontend).1 (answer_sourceReads rfl)
theorem trapLcb_verified :
    issue aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) = .ok trapLcbText ∧
      verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) none trapLcbText = .ok trapLcbCert :=
  (issued trapLcb_backend rfl trapLcb_derived trapLcb_checked trapLcb_bound trap_frontend).1 (trap_sourceReads rfl)
theorem trapLlvm_verified :
    issue aarch64Linux_trap_llvm (trapClaim aarch64Linux_trap_llvm .llvm) = .ok trapLlvmText ∧
      verify aarch64Linux_trap_llvm (trapClaim aarch64Linux_trap_llvm .llvm) none trapLlvmText = .ok trapLlvmCert :=
  (issued trapLlvm_backend rfl trapLlvm_derived trapLlvm_checked
    (bound_of (digested_of trapLlvm_listed (by decide +kernel) (by decide +kernel) (by decide +kernel))
      trapLlvm_backend trapLlvm_named)
    trap_frontend).1 (trap_sourceReads rfl)

/-! ## Refused: the source claim -/

/-- The `answer` LCB certificate written under the `trap` source's claim. -/
def answerUnderTrapText : Bytes := writeFor aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) answerLcbCert

theorem answer_under_trap_refused :
    issue aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) = .error .observation ∧
      verify aarch64Linux_answer_lcb (trapClaim aarch64Linux_answer_lcb .lcb) none answerUnderTrapText = .error .observation :=
  (issued answerLcb_backend rfl answerLcb_derived answerLcb_checked
    (bound_of (digested_of answerLcb_listed (by decide +kernel) (by decide +kernel) (by decide +kernel))
      answerLcb_backend (answerLcb_named .lcb))
    trap_frontend).2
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

theorem flipped_listed : listedDigest flipped =
    some (rawSha 0x5489452f887ecd6415c68a0206d461f2341ced516415da5388f320281b6016b6) := listed_of (by decide +kernel)
theorem flipped_backend : imageBackend flipped = some .lcb := by decide +kernel
theorem flipped_digest : (imageDigest flipped).isSome = true ∧ imageDigest flipped ≠ some answerLcbBinding.image := by
  decide +kernel

/-- The binding the flipped image and its build's inventory determine: its image digest is not the
`answer` LCB image's. -/
theorem flipped_binding :
    ∃ b, bindingOf flipped (answerClaim flipped .lcb) = .ok b ∧ b.backend = .lcb ∧
      b.image ≠ answerLcbBinding.image := by
  obtain ⟨i, hi⟩ := Option.isSome_iff_exists.mp flipped_digest.1
  obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp
    (show (Evidence.Digest.shaList .inventory (inventoryFor flipped .lcb)).isSome = true by
      rw [inventoryFor_eq flipped_listed]; decide +kernel)
  have named : listedBackend flipped (inventoryFor flipped .lcb) = some .lcb := by
    rw [listedBackend_eq flipped_listed, inventoryFor_eq flipped_listed]; decide +kernel
  exact ⟨_, bindingOf_ok_of hi hv answer_source flipped_backend named, rfl, fun e => flipped_digest.2 (e ▸ hi)⟩

theorem flipped_byte_refused :
    verify flipped (answerClaim flipped .lcb) none answerLcbText = .error (.binding .image) := by
  obtain ⟨b, bound, -, other⟩ := flipped_binding
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact field_refused bound answerLcb_nodup (mismatch_image other)

/-- **Only the image digest**: `verify` accepts the flipped image with the `answer` LCB certificate
written for it, and refuses the same text with the image digest of the image before the flip. -/
theorem flipped_digest_refused :
    verify flipped (answerClaim flipped .lcb) none
        (writeFor flipped (answerClaim flipped .lcb) answerLcbCert) = .ok answerLcbCert ∧
      verify flipped (answerClaim flipped .lcb) none
        (writeFor flipped (answerClaim flipped .lcb) answerLcbCert
          fun b => { b with image := answerLcbBinding.image }) = .error (.binding .image) := by
  obtain ⟨b, bound, backend, other⟩ := flipped_binding
  refine ⟨?_, ?_⟩
  · have checks : certificateChecks flipped .lcb (answerClaim flipped .lcb).input answerLcbCert = .ok () :=
      (certificateChecks_eq rfl flipped_checked answer_frontend).trans (by rw [answer_sourceReads rfl]; rfl)
    rw [verify_writeFor bound answerLcb_nodup, backend, checks]
    rfl
  · rw [writeFor_eq bound]
    exact field_refused bound answerLcb_nodup (mismatch_image other)

/-- The original image with the inventory of the flipped image's build, which does not list it. -/
theorem unlisted_refused :
    verify aarch64Linux_answer_lcb (answerClaim flipped .lcb) none answerLcbText = .error .inventory := by
  refine verify_refused (unnamed_of ?_ answerLcb_backend ?_) _
  · exact digested_of flipped_listed (by decide +kernel) (by decide +kernel) (by decide +kernel)
  · rw [listedBackend_eq answerLcb_listed, inventoryFor_eq flipped_listed]; decide +kernel

/-! ## Refused: the rows (the first row is line 17, from 0) -/

theorem reordered_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (swapLines 17 18) answerLcbText) =
      .error (.order 0) := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

/-- The `answer` LCB certificate with rows 0 and 1 swapped. -/
def reorderedCert : Certificate :=
  { answerLcbCert with code := swapLines 0 1 answerLcbCert.code }

theorem reordered_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) reorderedCert) = .error .check := by
  rw [verify_writeFor answerLcb_binding (by decide +kernel), certificateChecks_unchecked rfl (by decide +kernel)]
  rfl

theorem missing_row_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (·.eraseIdx 18) answerLcbText) =
      .error .count := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

theorem missing_renumbered_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb)
        { answerLcbCert with code := answerLcbCert.code.eraseIdx 1 }) = .error .check := by
  rw [verify_writeFor answerLcb_binding (by decide +kernel), certificateChecks_unchecked rfl (by decide +kernel)]
  rfl

/-! ## Refused: the binding -/

/-- The `trap` source's bytes loaded at the `answer` source's path. -/
@[irreducible] def trapBytesAtAnswerPath : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_source_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb { answerClaim aarch64Linux_answer_lcb .lcb with input := trapBytesAtAnswerPath } answerLcbCert) =
      .error (.binding .source) := by
  have digested : (Evidence.Digest.shaList .source trapBytesAtAnswerPath.source.data.toList).isSome = true ∧
      Evidence.Digest.shaList .source trapBytesAtAnswerPath.source.data.toList ≠ some answerLcbBinding.source := by
    decide +kernel
  obtain ⟨s, hs⟩ := Option.isSome_iff_exists.mp digested.1
  have other : answerLcbBinding.source ≠ s := fun e => digested.2 (e ▸ hs)
  have text := writeFor_eq (bindingOf_retarget answerLcb_binding hs .absent) answerLcbCert id
  exact (congrArg _ text).trans (field_refused answerLcb_binding answerLcb_nodup (mismatch_source _ other))

/-- The `trap` source's bytes loaded at another path. -/
@[irreducible] def trapElsewhere : Stages.Input :=
  (Stages.Input.load "tests/slice0/elsewhere/trap.con" trapText.toUTF8).toOption.get (by decide +kernel)

theorem other_path_refused :
    verify aarch64Linux_trap_lcb ⟨.unchecked, trapElsewhere, .absent, inventoryFor aarch64Linux_trap_lcb .lcb⟩ none trapLcbText =
      .error (.binding .path) := by
  have same : trapElsewhere.source.data.toList = trapInput.source.data.toList := by decide +kernel
  have other : trapElsewhere.path.toUTF8.data.toList ≠ trapInput.path.toUTF8.data.toList := by decide +kernel
  obtain ⟨s, hs⟩ := Option.isSome_iff_exists.mp
    (show (Evidence.Digest.shaList .source trapInput.source.data.toList).isSome = true by decide +kernel)
  obtain ⟨b, hb⟩ := binding_of_bound trapLcb_bound
  have text : trapLcbText = _ := writeFor_eq (bindingOf_retarget hb hs .absent) trapLcbCert id
  rw [text]
  exact field_refused (bindingOf_retarget hb (same ▸ hs) .absent) (Arm64Check.check_nodup trapLcb_checked)
    (mismatch_path { b with source := s, project := .absent } other)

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
      .error (.binding .project) := by
  have text := writeFor_eq (bindingOf_retarget answerLcb_binding answer_source otherProject) answerLcbCert id
  exact (congrArg _ text).trans (field_refused answerLcb_binding answerLcb_nodup (by decide +kernel))

theorem other_route_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with route := .unchecked }) = .error (.binding .route) := by
  rw [writeFor_eq answerLcb_binding]
  exact field_refused answerLcb_binding answerLcb_nodup (by decide +kernel)

/-- **Route substitution**: the certificate issued for the unchecked build of `trap` is refused where
the checked route is claimed, and every other field of the claim is its own. -/
theorem unchecked_as_checked_refused :
    verify aarch64Linux_trap_lcb { trapClaim aarch64Linux_trap_lcb .lcb with route := .checked } none trapLcbText =
      .error (.binding .route) := by
  obtain ⟨b, hb⟩ := binding_of_bound trapLcb_bound
  have route : b.route = .unchecked := (bindingOf_ok hb).1
  have claimed := bindingOf_reroute hb .checked
  rw [show trapLcbText = _ from writeFor_eq hb trapLcbCert id]
  exact field_refused claimed (Arm64Check.check_nodup trapLcb_checked) (by simp [mismatch, route])

theorem other_backend_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with backend := .llvm }) = .error (.binding .backend) := by
  rw [writeFor_eq answerLcb_binding]
  exact field_refused answerLcb_binding answerLcb_nodup (by decide +kernel)

/-- **The relabelled certificate** (the probe of the round 2 review): the `answer` LCB certificate
labelled `backend llvm` and `route unchecked`, verified with the inventory of its build, is refused
at the backend, which the verifier derives from the image's code. -/
theorem relabelled_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with backend := .llvm, route := .unchecked }) = .error (.binding .backend) := by
  rw [writeFor_eq answerLcb_binding]
  exact field_refused answerLcb_binding answerLcb_nodup (by decide +kernel)

theorem answerLcb_mislabelled :
    bindingOf aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) = .error .mislabelled :=
  mislabelled_of (digested_of answerLcb_listed (by decide +kernel) (by decide +kernel) (by decide +kernel))
    answerLcb_backend (answerLcb_named .llvm) (by decide)

/-- The `answer` LCB certificate verified with an inventory naming the image `llvm.exe`: the
image's code shows LCB. -/
theorem renamed_image_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) none answerLcbText =
      .error .mislabelled := by
  exact verify_refused answerLcb_mislabelled _

/-- **The relabelling of the round 3 review**: the binding `b` with the label `backend llvm` and the
digest of the inventory naming the image `llvm.exe`. -/
def relabel (image : LEBytes) (b : Binding) : Binding :=
  { b with
    backend := .llvm
    inventory := (Evidence.Digest.shaList .inventory (inventoryFor image .llvm)).getD b.inventory }

/-- **The `answer` LCB image labelled `llvm`** by its inventory and its certificate. -/
theorem answer_relabelled_refused :
    issue aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) = .error .mislabelled ∧
      verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .llvm) none
        (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
          (relabel aarch64Linux_answer_lcb)) = .error .mislabelled :=
  binding_refused answerLcb_derived answerLcb_mislabelled _

/-- **The `trap` LCB image labelled `llvm`** by its inventory and its certificate, whose ending is
`writeAll lcb 0x86`. -/
theorem trap_relabelled_refused :
    issue aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .llvm) = .error .mislabelled ∧
      verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .llvm) none
        (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) trapLcbCert
          (relabel aarch64Linux_trap_lcb)) = .error .mislabelled :=
  binding_refused trapLcb_derived (mislabelled_of
    (digested_of trapLcb_listed (by decide +kernel) (by decide +kernel) (by decide +kernel)) trapLcb_backend
    (trapLcb_named .llvm) (by decide)) _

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
  ⟨answerLcb_named .llvm, relabelled_otherwise (c := answerClaim aarch64Linux_answer_lcb .lcb)
    answerLcb_bound rfl answerLcb_checked answer_frontend (answer_sourceReads rfl)⟩

/-- **Only the label refuses the `trap` counterexample.** -/
theorem trap_only_label :
    listedBackend aarch64Linux_trap_lcb (inventoryFor aarch64Linux_trap_lcb .llvm) = some .llvm ∧
      ∃ b, bindingOf aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) = .ok b ∧
        CertificateFile.read (relabel aarch64Linux_trap_lcb b)
          (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) trapLcbCert
            (relabel aarch64Linux_trap_lcb)) = .ok trapLcbCert ∧
        certificateChecks aarch64Linux_trap_lcb .lcb trapInput trapLcbCert = .ok () :=
  ⟨trapLcb_named .llvm, relabelled_otherwise (c := trapClaim aarch64Linux_trap_lcb .lcb)
    trapLcb_bound rfl trapLcb_checked trap_frontend (trap_sourceReads rfl)⟩

/-- The `trap` LCB certificate with its ending at LLVM's `write_all`. -/
def otherEndingCert : Certificate := { trapLcbCert with ending := .writeAll .llvm 0x86 }

/-- It is refused at its ending under the `trap` LCB image's faithful binding. -/
theorem other_ending_refused :
    verify aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) none
      (writeFor aarch64Linux_trap_lcb (trapClaim aarch64Linux_trap_lcb .lcb) otherEndingCert) =
      .error .ending := by
  obtain ⟨b, hb⟩ := binding_of_bound trapLcb_bound
  have shown : b.backend = .lcb := Option.some.inj ((bindingOf_ok hb).2.2.1.symm.trans trapLcb_backend)
  rw [verify_writeFor (cert := otherEndingCert) hb (show (trapLcbCert.code.map Prod.fst).Nodup from
    Arm64Check.check_nodup trapLcb_checked), shown, certificateChecks_ending (by decide)]
  exact except_map_error _ _

/-- The `answer` LCB image with the first byte of its `write_all` (address `0x2101ac`, file offset
`0x1ac`) changed. -/
def unrecognized : LEBytes := ElfControls.patch aarch64Linux_answer_lcb 0x1ac 1 0

/-- `check` still accepts it: the `answer` run never reaches `write_all`. -/
theorem unrecognized_checked : check unrecognized answerLcbCert = true := by decide +kernel

theorem unrecognized_listed : listedDigest unrecognized =
    some (rawSha 0x72942708ea1630e1060ad0c312eb55782714eef45bcea9afb114e9e9de19fa94) := listed_of (by decide +kernel)

theorem unrecognized_refused :
    verify unrecognized (answerClaim unrecognized .lcb) none answerLcbText = .error .backend := by
  have refused := unshown_of (image := unrecognized) (route := .checked) (input := answerInput) (project := .absent)
    (inventory := inventoryFor unrecognized .lcb)
    (digested_of unrecognized_listed (by decide +kernel) (by decide +kernel) (by decide +kernel)) (by decide +kernel)
  exact verify_refused refused _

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
theorem bothBodies_sha : listedDigest bothBodies =
    some (rawSha 0x04cd8ceb524ae6367003af905276bc2e795413aed0c2e5cca77ebd2ff7af74fb) := listed_of (by decide +kernel)
theorem bothBodies_checked : check bothBodies answerLcbCert = true := by decide +kernel

/-- The `answer` LCB binding with the digests of another image and of the inventory listing that
image as `lcb.exe`. -/
def rebind (image : LEBytes) (b : Binding) : Binding :=
  { b with
    image := (imageDigest image).getD b.image
    inventory := (Evidence.Digest.shaList .inventory (inventoryFor image .lcb)).getD b.inventory }

theorem rebind_image (image : LEBytes) (b : Binding) :
    (rebind image b).image = (imageDigest image).getD b.image := rfl
theorem rebind_inventory (image : LEBytes) (b : Binding) : (rebind image b).inventory =
    (Evidence.Digest.shaList .inventory (inventoryFor image .lcb)).getD b.inventory := rfl

/-- The text a verifier that took it for an LCB image would accept. -/
def bothBodiesText : Bytes :=
  writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert (rebind bothBodies)

/-- **An image holding both backends' `write_all` is refused**, by `issue` and by `verify`. -/
theorem both_bodies_refused :
    issue bothBodies (answerClaim bothBodies .lcb) = .error .backend ∧
      verify bothBodies (answerClaim bothBodies .lcb) none bothBodiesText = .error .backend :=
  binding_refused bothBodies_derived (unshown_of
    (digested_of bothBodies_sha (by decide +kernel) (by decide +kernel) (by decide +kernel)) (by decide +kernel)) _

theorem bothBodies_digest : (imageDigest bothBodies).isSome = true := by decide +kernel
theorem bothBodies_inventory :
    (Evidence.Digest.shaList .inventory (inventoryFor bothBodies .lcb)).isSome = true := by
  rw [inventoryFor_eq bothBodies_sha]; decide +kernel
theorem bothBodies_listed : listedBackend bothBodies (inventoryFor bothBodies .lcb) = some .lcb := by
  rw [listedBackend_eq bothBodies_sha, inventoryFor_eq bothBodies_sha]; decide +kernel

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
  obtain ⟨d, hd⟩ := Option.isSome_iff_exists.mp bothBodies_digest
  obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp bothBodies_inventory
  refine ⟨answerLcbBinding, answerLcb_binding, by rw [rebind_image, hd]; rfl, by rw [rebind_inventory, hv]; rfl, ?_,
    by simp [certificateChecks_eq (backend := .lcb) rfl bothBodies_checked answer_frontend,
      answer_sourceReads (cert := answerLcbCert) rfl]⟩
  rw [bothBodiesText, writeFor_eq answerLcb_binding]
  exact read_write_of_check _ bothBodies_checked

/-- An inventory listing the image under both image names names no backend. -/
theorem both_names_refused :
    verify aarch64Linux_answer_lcb
      ⟨.checked, answerInput, .absent, inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_answer_lcb .llvm⟩
      none answerLcbText = .error .inventory := by
  refine verify_refused (unnamed_of ?_ answerLcb_backend ?_) _
  · exact ⟨by decide +kernel, by
      rw [inventoryFor_eq answerLcb_listed, inventoryFor_eq answerLcb_listed]; decide +kernel, by decide +kernel⟩
  · rw [listedBackend_eq answerLcb_listed, inventoryFor_eq answerLcb_listed, inventoryFor_eq answerLcb_listed]
    decide +kernel

/-- An inventory that still lists the image as `lcb.exe`, with one more line: another inventory,
refused at its digest. -/
theorem other_inventory_refused :
    verify aarch64Linux_answer_lcb
      ⟨.checked, answerInput, .absent, inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_trap_lcb .lcb⟩
      none answerLcbText = .error (.binding .inventory) := by
  have digested : (Evidence.Digest.shaList .inventory
        (inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_trap_lcb .lcb)).isSome = true ∧
      Evidence.Digest.shaList .inventory
        (inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_trap_lcb .lcb) ≠
          some answerLcbBinding.inventory := by
    rw [inventoryFor_eq answerLcb_listed, inventoryFor_eq trapLcb_listed]; decide +kernel
  obtain ⟨v, hv⟩ := Option.isSome_iff_exists.mp digested.1
  have other : v ≠ answerLcbBinding.inventory := fun e => digested.2 (e ▸ hv)
  have named : listedBackend aarch64Linux_answer_lcb
      (inventoryFor aarch64Linux_answer_lcb .lcb ++ inventoryFor aarch64Linux_trap_lcb .lcb) = some .lcb := by
    rw [listedBackend_eq answerLcb_listed, inventoryFor_eq answerLcb_listed, inventoryFor_eq trapLcb_listed]
    decide +kernel
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  refine field_refused (bindingOf_ok_of answerLcb_imageDigest hv answer_source answerLcb_backend named) answerLcb_nodup ?_
  exact (congrArg (fun path => mismatch { answerLcbBinding with inventory := v, path } answerLcbBinding)
    answerLcb_path).trans (mismatch_inventory _ other)

theorem other_target_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with target := .x86_64Linux }) = .error (.binding .target) := by
  rw [writeFor_eq answerLcb_binding]
  exact field_refused answerLcb_binding answerLcb_nodup (by decide +kernel)

theorem other_profiles_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (writeFor aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) answerLcbCert
        fun b => { b with profiles := [4096] }) = .error (.binding .profiles) := by
  rw [writeFor_eq answerLcb_binding]
  exact field_refused answerLcb_binding answerLcb_nodup (by decide +kernel)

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
  obtain ⟨t, ht⟩ : ∃ t, transferTo aarch64Linux_answer_lcb answerLcbText = some t := by
    refine Option.isSome_iff_exists.mp ?_
    rw [answerLcbText, writeFor_eq answerLcb_binding]
    decide +kernel
  obtain ⟨hi, hv, hs⟩ := answerLlvm_digested
  obtain ⟨_, hi⟩ := Option.isSome_iff_exists.mp hi
  obtain ⟨_, hv⟩ := Option.isSome_iff_exists.mp hv
  obtain ⟨_, hs⟩ := Option.isSome_iff_exists.mp hs
  have hb := bindingOf_ok_of (route := .checked) (project := .absent) hi hv hs answerLlvm_backend answerLlvm_named
  rw [answerLlvmNaming, writeFor_eq (c := answerClaim aarch64Linux_answer_llvm .llvm) hb, ht]
  exact field_refused hb (Arm64Check.check_nodup answerLlvm_checked) (mismatch_transfer _ t rfl)

/-! ## Refused: the reader -/

theorem leading_zero_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 13 [kwWindow, ascii "064"]) answerLcbText) = .error .noncanonical := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

theorem version_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 0 [kwVersion, ascii "1"]) answerLcbText) = .error .version := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

/-- Row `i` of the `answer` LCB certificate. -/
def answerRow (i : Nat) : Nat × Arm64Launch.Form := answerLcbCode.getD i (0, .nop)

theorem unknown_form_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 20 [kwRow, ascii "3", hexNat (answerRow 3).1, ascii "system", ascii "true",
        ascii "0x0"]) answerLcbText) = .error (.form 3) := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

theorem duplicate_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none
      (relines (setLine 18 (kwRow :: ascii "1" :: hexNat (answerRow 0).1 :: formSyntax (answerRow 1).2))
        answerLcbText) = .error (.duplicate (answerRow 0).1) := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

theorem extra_line_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (relines (· ++ [[kwRow]]) answerLcbText) =
      .error .count := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

theorem trailing_data_refused :
    verify aarch64Linux_answer_lcb (answerClaim aarch64Linux_answer_lcb .lcb) none (answerLcbText ++ ascii "x") = .error .text := by
  rw [answerLcbText, writeFor_eq answerLcb_binding]
  exact read_refused answerLcb_binding (by decide +kernel)

end ConcreteChecks.NativeImage.CertificateFileControls
