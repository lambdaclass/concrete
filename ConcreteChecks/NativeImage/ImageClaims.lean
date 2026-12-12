import Concrete.NativeImage.Arm64Claim
import Concrete.NativeImage.Receipt
import ConcreteChecks.NativeImage.CheckWitnesses

/-!
# The image claims of the four checked aarch64-linux images (R-0754, milestone 2, step 5)

`nativeReference .aarch64Linux` is the registered reference (`registered`). For each committed image
(`answer` and `trap`, LCB and LLVM; `tests/golden/native_image/aarch64-linux/`, as bytes through
`Arm64Claim.bytesOf`), the kernel shows `ImageClaim.conditionalStack.proposition` under the
aarch64-linux policy with any intermediate views, on every profile whose image stack bound covers
the certificate's window (`answerLcb_claim`, `answerLlvm_claim`, `trapLcb_claim`, `trapLlvm_claim`),
and in particular on the production profile, whose bound is `Driver.productionImageStackBytes`
(8 MiB; `production_claims`):

- the source is the exact text of `tests/slice0/answer.con` or `tests/slice0/trap.con`, loaded at
  that path (`Stages.Input.load`), lexed by the registered lexer and parsed by the certified sparse
  engine the registered parser runs (`Parse.KernelEval.parserEntry_run_of_sparse`), and decoded to
  its surface program (`Elab.surfaceProgram`) (`answerProgram`, `trapProgram`);
- its observation is the one the Slice 0 source semantics gives that program in that project
  (`Slice0Source.observe` of its final state, computed by the kernel; `answer_observes`,
  `trap_observes`), and the certificate's expected observation reads as it (`answer_reads`,
  `trap_reads`): for `trap.con`, the overflow at `tests/slice0/trap.con:4:14` with the structural
  diagnostic slot 2 that both trap images print;
- `RunReadyAt` at the certificate's window is inhabited: the fixture launch
  (`LaunchWitness.launchFor`) on each arm64 profile, with stderr ready, is ready (`answerLcb_ready`
  and the three others, from `CheckWitnesses.InhabitedAll`). The claim is stated at the image's
  stack demand (`Arm64Check.stackDemand`), which is that certificate's window: the certificate is the
  one the bytes determine (`CheckWitnesses.answerLcb_derived` and the three others), and the kernel
  evaluates each file's demand (`answerLcb_stackDemand` and the three others). Readiness asks Linux for the demand, not for the profile's 8 MiB bound,
  which no launch's initial stack mapping provides; the bound only bounds the demand.

Through the registry: each claim replays through `nativeReference` on the production profile
(`production_replays`, `ImageClaim.Replays`), so an image-validated receipt binding of each image
replays (`production_bindings`, `Certificate.ImageBindingReplays`, over the program the registered
frontend reads: `answer_source`, `trap_source`), and each transports to the composed theorem's
image step (`production_sourceImage`, `Premises.SourceImageObservations`). A claim discharges the
decoded-process image premises (`ImagePremises.decoder`, `decodedExecution`, `decodedLiveness`;
`answerLcb_decodedPremises`).

**Controls.**
- `answerLcb_window_pos`: `check` accepts no certificate for the `answer` LCB image at a zero window:
  one would make the starved launch (`CheckWitnesses.starvedLaunch`), which is admitted and
  provisions no stack below the stack pointer, run safely, but it faults
  (`CheckWitnesses.starved_faults`). So its demand is positive (`answerLcb_demand_pos`) whatever
  value the kernel computes for it.
- `provedStack_refused`: the proved-stack claim fails for these models: the starved launch does
  not provide the positive demand (`provedStack_unavailable`). Stack provisioning stays the residual
  premise `P_stack_provision`.
- `P_image_stack` at the demand (`ImageStackAdequate`): it holds under a policy admitting only the
  launches that provision the certificate's window (`provisioned_stackAdequate`); the registered
  policy, which differs from it only in launch admission (it also admits the launches that do not
  provision the window, the starved one among them), refutes it
  (`starved_stackInadequate`); and so does a policy that differs from it only in a stack judgment
  that holds of a zero demand alone (`zeroProvisioning_stackInadequate`).
- `suppressed_readiness_refused`, `suppressed_admission_refused`: models that suppress readiness
  (stderr and exit never available) or launch admission refute the claim, which needs a ready launch.
- `answer_not_trap`: the `answer` certificate's observation does not read as the `trap` source's, so
  neither image claims the other program.
- `otherTarget_refused`: no claim replays on an x86_64-linux profile, which has no reference.

**O-IW at the image, not vacuous.** The kernel computes each image's call of its `concrete_body`
symbol and return site (`answerLcb_callSite` and the three others) and, for the two LCB images, the
diagnostic table their return handler dispatches (`answerLcb_linkedTable`, none;
`trapLcb_linkedTable`, its four lines) from their bytes. For those two images, whose O-IW
milestone 3 proves, the reachability conjunct (`Arm64Claim.Reaches`, a return from the body into
the site) holds under the registered policy (`answerLcb_site_reached`, `trapLcb_site_reached`). It
is false under a model that admits no launch (`suppressed_unreached`) and for an image without a
stack demand (`undemanded_unreached`); the invariant `Arm64Claim.ReturnWords` fails for a table too
short for a word the `trap` image returns (`trapLcb_returnWords_tight`). The table's refusals are
`ConcreteChecks.NativeImage.TableControls`.
-/

namespace ConcreteChecks.NativeImage.ImageClaims

open Concrete Concrete.ImageTheorem
open Concrete.Certificate (ImageClaim)
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Check (Certificate)
open Concrete.NativeImage.Arm64Process (Env Reads)
open Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.Arm64Svc (ofEntry)
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls
open ConcreteChecks.NativeImage.CheckWitnesses
open Concrete.NativeImage.LaunchWitness (launchFor provisioned vdso0)
open Concrete.NativeImage.Receipt (productionProfile)
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The registry's aarch64-linux entry: the aarch64-linux reference under the aarch64-linux policy. -/
theorem registered : nativeReference .aarch64Linux = some ⟨_, aarch64LinuxReference .aarch64Linux rfl,
    aarch64LinuxPolicy⟩ :=
  rfl

/-! ## The sources -/

/-- `tests/slice0/answer.con`, byte for byte. -/
def answerText : String := "fn main() -> u8 { return 20 + 22; }\n"

/-- `tests/slice0/trap.con`, byte for byte. -/
def trapText : String :=
  "fn main() -> u8 {\n    let a: u8 = 100 + 50;\n    let b: u8 = 106;\n    return a + b + (a + b);\n}\n"

@[irreducible] def answerInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con" answerText.toUTF8).toOption.get (by decide +kernel)
@[irreducible] def trapInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/trap.con" trapText.toUTF8).toOption.get (by decide +kernel)

@[irreducible] def answerProgram : ConcreteSpec.Surface0.Program := (Certificate.frontend answerInput).get (by decide +kernel)
@[irreducible] def trapProgram : ConcreteSpec.Surface0.Program := (Certificate.frontend trapInput).get (by decide +kernel)

@[irreducible] def answerObservation : ConcreteSpec.Transition.Observation :=
  (Certificate.sourceObservation answerInput.project answerProgram).get (by decide +kernel)
@[irreducible] def trapObservation : ConcreteSpec.Transition.Observation :=
  (Certificate.sourceObservation trapInput.project trapProgram).get (by decide +kernel)

theorem answer_observes :
    ConcreteSpec.Slice0Source.Execution.observes (answerInput.project, answerProgram) answerObservation := by
  unfold answerObservation; exact Certificate.observes_of _
theorem trap_observes :
    ConcreteSpec.Slice0Source.Execution.observes (trapInput.project, trapProgram) trapObservation := by
  unfold trapObservation; exact Certificate.observes_of _

/-- The certificates' expected observations read as the source's. -/
theorem answer_reads : Reads answerObs.status answerObs.stderr answerObservation := by decide +kernel
theorem trap_reads : Reads trapObs.status trapObs.stderr trapObservation := by decide +kernel

/-! ## Ready launches -/

def answerLcbFile : ByteArray := bytesOf aarch64Linux_answer_lcb
def answerLlvmFile : ByteArray := bytesOf aarch64Linux_answer_llvm
def trapLcbFile : ByteArray := bytesOf aarch64Linux_trap_lcb
def trapLlvmFile : ByteArray := bytesOf aarch64Linux_trap_llvm

theorem answerLcbFile_eq : answerLcbFile = bytesOf aarch64Linux_answer_lcb := rfl
theorem trapLcbFile_eq : trapLcbFile = bytesOf aarch64Linux_trap_lcb := rfl

/-- The fixture launch on each arm64 profile, with stderr ready, is ready at the certificate's window:
its admission and provisioning are `CheckWitnesses.InhabitedAll`'s. -/
theorem ready_of {bytes : LEBytes} {cert : Certificate} {name : List UInt8}
    (hi : InhabitedAll bytes cert name) {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles,
      RunReadyAt (aarch64LinuxPolicy.models views) (bytesOf bytes)
        ⟨p, launchFor p name, vdso0, true⟩ cert.window := by
  intro p hp
  obtain ⟨h, hparse, adm, prov, -⟩ := hi p hp
  exact runReady_of_parsed (bytesOf_agree bytes) hparse views hp rfl adm prov

theorem answerLcb_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) answerLcbFile
      ⟨p, launchFor p answerName, vdso0, true⟩ answerLcbCert.window :=
  ready_of answerLcb_inhabited views
theorem answerLlvm_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) answerLlvmFile
      ⟨p, launchFor p answerName, vdso0, true⟩ answerLlvmCert.window :=
  ready_of answerLlvm_inhabited views
theorem trapLcb_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) trapLcbFile
      ⟨p, launchFor p trapName, vdso0, true⟩ trapLcbCert.window :=
  ready_of trapLcb_inhabited views
theorem trapLlvm_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) trapLlvmFile
      ⟨p, launchFor p trapName, vdso0, true⟩ trapLlvmCert.window :=
  ready_of trapLlvm_inhabited views

/-! ## The demands

Each file's stack demand (`Arm64Check.stackDemand`, the registered reference's), evaluated by the
kernel on the bytes it reads (`Arm64Check.stackDemand_of_agree`, `CheckWitnesses.answerLcb_demand`
and the three others), and by compiled code on the files themselves (`#eval`). -/

theorem answerLcb_stackDemand : Arm64Check.stackDemand answerLcbFile = some 64 :=
  (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans answerLcb_demand
theorem answerLlvm_stackDemand : Arm64Check.stackDemand answerLlvmFile = some 32 :=
  (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans answerLlvm_demand
theorem trapLcb_stackDemand : Arm64Check.stackDemand trapLcbFile = some 400 :=
  (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans trapLcb_demand
theorem trapLlvm_stackDemand : Arm64Check.stackDemand trapLlvmFile = some 96 :=
  (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans trapLlvm_demand

/-- info: [some 64, some 32, some 400, some 96] -/
#guard_msgs in
#eval [answerLcbFile, answerLlvmFile, trapLcbFile, trapLlvmFile].map Arm64Check.stackDemand

/-! ## The claims -/

section Claims

variable {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)

theorem answerLcb_claim (window : answerLcbCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLcbFile :=
  imageClaim answerLcb_derived answerLcb_checked (bytesOf_agree _) views window answer_observes answer_reads
    ⟨_, answerLcb_ready views _ (List.mem_cons_self ..)⟩

theorem answerLlvm_claim (window : answerLlvmCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLlvmFile :=
  imageClaim answerLlvm_derived answerLlvm_checked (bytesOf_agree _) views window answer_observes answer_reads
    ⟨_, answerLlvm_ready views _ (List.mem_cons_self ..)⟩

theorem trapLcb_claim (window : trapLcbCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) trapInput.project
      trapProgram trapLcbFile :=
  imageClaim trapLcb_derived trapLcb_checked (bytesOf_agree _) views window trap_observes trap_reads
    ⟨_, trapLcb_ready views _ (List.mem_cons_self ..)⟩

theorem trapLlvm_claim (window : trapLlvmCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) trapInput.project
      trapProgram trapLlvmFile :=
  imageClaim trapLlvm_derived trapLlvm_checked (bytesOf_agree _) views window trap_observes trap_reads
    ⟨_, trapLlvm_ready views _ (List.mem_cons_self ..)⟩

end Claims

/-- **All four claims on the production profile.** -/
theorem production_claims (views : Models productionProfile rfl) :
    let n := aarch64LinuxPolicy.models views
    ImageClaim.conditionalStack.proposition n answerInput.project answerProgram answerLcbFile ∧
    ImageClaim.conditionalStack.proposition n answerInput.project answerProgram answerLlvmFile ∧
    ImageClaim.conditionalStack.proposition n trapInput.project trapProgram trapLcbFile ∧
    ImageClaim.conditionalStack.proposition n trapInput.project trapProgram trapLlvmFile :=
  ⟨answerLcb_claim views (by decide), answerLlvm_claim views (by decide),
    trapLcb_claim views (by decide), trapLlvm_claim views (by decide)⟩

/-- **The claims replay through the registry** (`ImageClaim.Replays`, the replay an
image-validated receipt binding performs): on the production profile the registry's aarch64-linux
entry is found and each claim holds under its policy with any views. -/
theorem production_replays :
    ImageClaim.conditionalStack.Replays nativeReference productionProfile answerInput.project
      answerProgram answerLcbFile ∧
    ImageClaim.conditionalStack.Replays nativeReference productionProfile answerInput.project
      answerProgram answerLlvmFile ∧
    ImageClaim.conditionalStack.Replays nativeReference productionProfile trapInput.project
      trapProgram trapLcbFile ∧
    ImageClaim.conditionalStack.Replays nativeReference productionProfile trapInput.project
      trapProgram trapLlvmFile :=
  ⟨⟨_, registered, fun views => (production_claims views).1⟩,
   ⟨_, registered, fun views => (production_claims views).2.1⟩,
   ⟨_, registered, fun views => (production_claims views).2.2.1⟩,
   ⟨_, registered, fun views => (production_claims views).2.2.2⟩⟩

/-- **The image step for the four images**: each replayed claim transports to the source-to-image
correspondence of the composed theorem's image step (`Premises.SourceImageObservations`) under the
registered aarch64-linux reference and policy. -/
theorem production_sourceImage (views : Models productionProfile rfl) :
    let n := aarch64LinuxPolicy.models views
    Premises.SourceImageObservations n answerInput.project answerProgram answerLcbFile ∧
    Premises.SourceImageObservations n answerInput.project answerProgram answerLlvmFile ∧
    Premises.SourceImageObservations n trapInput.project trapProgram trapLcbFile ∧
    Premises.SourceImageObservations n trapInput.project trapProgram trapLlvmFile :=
  have claims := production_claims views
  ⟨sourceImage views claims.1, sourceImage views claims.2.1, sourceImage views claims.2.2.1,
    sourceImage views claims.2.2.2⟩

/-- **The decoded-process image premises of the `answer` LCB image** (`ImagePremises.decoder`,
`decodedExecution` and `decodedLiveness` under the registered reference and policy), from its claim
(`Arm64Claim.decodedPremises`). The other three images are the same application to their claims. -/
theorem answerLcb_decodedPremises (views : Models productionProfile rfl) :
    let n := aarch64LinuxPolicy.models views
    let platform := aarch64LinuxReference productionProfile.target rfl
    (∀ env, LaunchReady n answerLcbFile env →
      (∃ decoded, platform.decode answerLcbFile = some decoded) ∧
      Contracts.PrefixSafety platform.decodedProcess n.process (answerLcbFile, env)
        (answerLcbFile, env)) ∧
    (∀ env, RunReady n answerLcbFile env →
      Contracts.MaximalRefinement platform.decodedProcess n.process (answerLcbFile, env)
        (answerLcbFile, env)) ∧
    (∀ env, RunReady n answerLcbFile env →
      (∃ o, platform.decodedProcess.observes (answerLcbFile, env) o) →
      ∃ o, n.process.observes (answerLcbFile, env) o) :=
  decodedPremises views (production_claims views).1

/-- The registered frontend reads `answerProgram` and `trapProgram` from their inputs
(`Certificate.SourceProgram`, the program an image-validated receipt's replay is over;
`Certificate.sourceProgram_of_frontend`). -/
theorem answer_source : Certificate.SourceProgram answerInput answerProgram :=
  Certificate.sourceProgram_of_frontend (by unfold answerProgram; exact Option.some_get _ |>.symm)
theorem trap_source : Certificate.SourceProgram trapInput trapProgram :=
  Certificate.sourceProgram_of_frontend (by unfold trapProgram; exact Option.some_get _ |>.symm)

/-- **An image-validated receipt binding replays** (`Certificate.ImageBindingReplays`, the
conjunct `ValidatedReceiptChecks` adds) for each of the four images on the production profile
through the production registry, for every evidence reader that at the binding's digest accepts
the propositions that hold (as a sound evidence reader does: the replayed claims hold). -/
theorem production_bindings (read : Evidence.Digest .evidence → Prop → Prop) (d : Evidence.Digest .evidence)
    (evidence : ∀ p : Prop, p → read d p) :
    Certificate.ImageBindingReplays read nativeReference slice0 answerInput productionProfile answerLcbFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays read nativeReference slice0 answerInput productionProfile answerLlvmFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays read nativeReference slice0 trapInput productionProfile trapLcbFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays read nativeReference slice0 trapInput productionProfile trapLlvmFile
      (.imageValidated .conditionalStack d) :=
  ⟨⟨rfl, _, answer_source, production_replays.1, evidence _ production_replays.1⟩,
   ⟨rfl, _, answer_source, production_replays.2.1, evidence _ production_replays.2.1⟩,
   ⟨rfl, _, trap_source, production_replays.2.2.1, evidence _ production_replays.2.2.1⟩,
   ⟨rfl, _, trap_source, production_replays.2.2.2, evidence _ production_replays.2.2.2⟩⟩

/-! ## Controls -/

/-- **No claim on another target**: the registry has no reference for x86_64-linux, so no image
claim replays on a profile of that target, whatever its proposition. -/
theorem otherTarget_refused (claim : ImageClaim) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (exe : ByteArray) :
    ¬ claim.Replays nativeReference { productionProfile with target := .x86_64Linux } project program
      exe :=
  fun ⟨_, registered, _⟩ => by cases registered

/-- **The proved-stack claim is unavailable**: an admitted launch (the starved one) provisions no
stack below the stack pointer, so no positive demand is provided by every admitted launch. -/
theorem provedStack_unavailable {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)
    {stack : Nat} (positive : 0 < stack) :
    ¬ ∀ env, (aarch64LinuxPolicy.models views).launchAdmitted answerLcbFile env →
      (aarch64LinuxPolicy.models views).stackAdequate answerLcbFile env stack := by
  intro hall
  have hs := starved_launch
  split at hs
  · next h hparse =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, decide_eq_true_eq,
      decide_eq_false_iff_not] at hs
    have hpol := policy_parsed (bytesOf_agree aarch64Linux_answer_lcb)
      (env := ⟨aarch64Linux, starvedLaunch, vdso0, true⟩) hparse views
    have adequate := (hpol.2 _).mp (hall _ (hpol.1.mpr ⟨List.mem_cons_self .., hs.1.1⟩))
    apply hs.2
    have := hs.1.1.provisioned
    unfold StackProvision at adequate ⊢
    dsimp only at adequate ⊢
    omega
  · cases hs

/-- **A fixture launch starts where the process does**: for a file the checker accepts, the entry
state `RunControls.Launched` runs from is the process's initial state at that launch on the 4 KiB
profile (`Arm64ProcessLink.covered`). -/
theorem launched_initial {bytes : LEBytes} {cert : Certificate}
    (ok : Arm64Check.check bytes cert = true) {file : ByteArray}
    (agree : ∀ i, file.data[i]? = bytes.get i) {img : Elf64.Image}
    (himg : parse aarch64Linux file = .ok img) (l : Launch) (ready : Bool) :
    ofEntry (launch img .aarch64 l) vdso0 =
      Arm64Process.initialState file ⟨aarch64Linux, l, vdso0, ready⟩ := by
  obtain ⟨h, hparse, -⟩ := Arm64Check.check_sound bytes cert ok aarch64Linux (List.mem_cons_self ..)
  have hfile : parseWith aarch64Linux file.size (readLE file) = .ok h := by
    rw [LEBytes.size_of_agree agree, readLE_agree agree, hparse]
  rw [Arm64ProcessLink.covered (List.mem_cons_self ..) (decode_of_check ok agree)]
  unfold parse at himg
  rw [hfile] at himg
  have same : (⟨file, aarch64Linux, h⟩ : Elf64.Image) = img := Except.ok.inj himg
  subst same
  rw [decode_of_check ok agree]
  show _ = match parseWith aarch64Linux file.size (readLE file) with
    | .ok h => _ | .error _ => _
  rw [hfile]
  rfl

/-- **The `answer` LCB image needs stack**: `check` accepts no certificate for it at a zero window.
One would make every admitted launch that provides no stack run as the certificate claims
(`Arm64Claim.runs`), safely; but the starved launch is admitted, provides no stack below the stack
pointer, and an execution of it under the launch premise faults at the first store below the stack
pointer (`CheckWitnesses.starved_faults`). -/
theorem answerLcb_window_pos {cert : Certificate}
    (ok : Arm64Check.check aarch64Linux_answer_lcb cert = true) : 0 < cert.window := by
  have agree : ∀ i, answerLcbFile.data[i]? = aarch64Linux_answer_lcb.get i := bytesOf_agree _
  apply Nat.pos_of_ne_zero
  intro hw
  have hs := starved_launch
  split at hs
  · next h hparse =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, decide_eq_true_eq,
      decide_eq_false_iff_not] at hs
    let env : Env := ⟨aarch64Linux, starvedLaunch, vdso0, true⟩
    have hfile : parseWith aarch64Linux answerLcbFile.size (readLE answerLcbFile) = .ok h := by
      unfold answerLcbFile
      rw [LEBytes.size_of_agree (bytesOf_agree _), readLE_agree (bytesOf_agree _), hparse]
    have hH := Arm64ProcessLink.launchHeaders_eq hfile
    have adm : Admissible .aarch64 env.profile (Arm64Process.launchHeaders answerLcbFile)
        env.launch := by
      rw [hH]
      exact Arm64ProcessLink.admissible_iff.mpr hs.1.1
    have prov : StackProvision .aarch64 env.profile (Arm64Process.launchHeaders answerLcbFile)
        env.launch cert.window := by
      rw [hH, hw]
      have := hs.1.1.provisioned
      show mappingLow .aarch64 aarch64Linux h starvedLaunch + 0 ≤
        stackPointer .aarch64 aarch64Linux h starvedLaunch
      omega
    have hr := runs ok agree (env := env) (List.mem_cons_self ..) adm prov
    obtain ⟨img, himg, -, -, -, n, u, hrun, -, ⟨msg, hmsg⟩, -⟩ :=
      starved_faults answerLcbFile (bytesOf_agree _)
    have hstart : ofEntry (launch img .aarch64 starvedLaunch) vdso0 =
        Arm64ProcessLink.decodedInitial (Arm64ProcessLink.decode answerLcbFile, env) :=
      (launched_initial ok agree himg _ true).trans
        (Arm64ProcessLink.covered (List.mem_cons_self ..) (decode_of_check ok agree))
    rw [hstart] at hrun
    exact (safe_of_runs hr (steps_machine (ready_steps hrun))).1 msg hmsg
  · cases hs

/-- **The `answer` LCB image's demand is positive**: it is a window `check` accepts
(`Arm64Check.stackDemand_spec`, `answerLcb_window_pos`). -/
theorem answerLcb_demand_pos {k : Nat} (demand : Arm64Check.stackDemand answerLcbFile = some k) :
    0 < k := by
  obtain ⟨cert, -, ok, rfl⟩ := Arm64Check.stackDemand_spec (bytesOf_agree _) demand
  exact answerLcb_window_pos ok

/-- **The proved-stack claim fails for the checked `answer` image**: its demand is positive
(`answerLcb_demand_pos`) and the starved launch is admitted without providing it
(`provedStack_unavailable`). -/
theorem provedStack_refused {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageClaim.provedStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLcbFile := by
  rintro ⟨_, stack, demand, -, -, -, all⟩
  exact provedStack_unavailable views (answerLcb_demand_pos demand) all

/-! ### `P_image_stack` at the image's demand

`ImageStackAdequate` is stated at the image's stack demand, which the checker determines from the
image bytes (`TargetReference.stackDemand`), so neither a starved launch nor a policy that
provisions nothing can satisfy it for an image that needs stack. The three policies below differ
from each other in one judgment each. -/

/-- The aarch64-linux policy admitting only the launches that provision `bytes` below the stack
pointer. -/
def provisioningPolicy (bytes : Nat) : ExecutionPolicy Env :=
  { aarch64LinuxPolicy with
    launchAdmitted := fun profile file env => aarch64LinuxPolicy.launchAdmitted profile file env ∧
      aarch64LinuxPolicy.stackAdequate profile file env bytes }

/-- `provisioningPolicy` at the `answer` LCB certificate's window, whose launches provide no stack:
its stack judgment holds only of a zero demand. -/
def zeroProvisioningPolicy : ExecutionPolicy Env :=
  { provisioningPolicy answerLcbCert.window with stackAdequate := fun _ _ _ stack => stack = 0 }

/-- **Positive**: when every admitted launch provisions the certificate's window, the `answer` LCB
image's stack is adequate (`ImageStackAdequate`) on the production profile: the window is its
demand (`answerLcb_stackDemand`). -/
theorem provisioned_stackAdequate (views : Models productionProfile rfl) :
    ImageStackAdequate ((provisioningPolicy answerLcbCert.window).models views) answerLcbFile :=
  ⟨_, answerLcb_stackDemand, by decide, fun _ admitted => admitted.2⟩

/-- **A starved launch refutes `ImageStackAdequate`**: the registered policy admits the starved
launch, which provisions no stack, and the image's demand is positive. The policy differs from
`provisioningPolicy` only in launch admission. -/
theorem starved_stackInadequate {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageStackAdequate (aarch64LinuxPolicy.models views) answerLcbFile :=
  fun ⟨_, demand, _, all⟩ => provedStack_unavailable views (answerLcb_demand_pos demand) all

/-- **A policy that provisions no stack cannot satisfy `ImageStackAdequate`**: it admits the fixture
launch, and its stack judgment holds only of a zero demand, which the image's positive demand is
not. The policy differs from `provisioningPolicy` only in its stack judgment. -/
theorem zeroProvisioning_stackInadequate (views : Models productionProfile rfl) :
    ¬ ImageStackAdequate (zeroProvisioningPolicy.models views) answerLcbFile := by
  rintro ⟨stack, demand, -, all⟩
  have ready := answerLcb_ready views aarch64Linux
    (List.mem_cons_self ..)
  have zero : stack = 0 := all _ ⟨ready.1.2, ready.1.1⟩
  exact Nat.ne_of_gt (answerLcb_demand_pos demand) zero

/-- **A model that suppresses readiness refutes the claim.** -/
theorem suppressed_readiness_refused {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageClaim.conditionalStack.proposition
      ({ aarch64LinuxPolicy.models views with stderrAndExitAvailable := fun _ _ => False } : Models profile aarch64)
      answerInput.project answerProgram answerLcbFile :=
  fun ⟨_, _, _, _, ⟨_, _, _, never⟩, _⟩ => never

/-- **A model that suppresses launch admission refutes the claim.** -/
theorem suppressed_admission_refused {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageClaim.conditionalStack.proposition
      ({ aarch64LinuxPolicy.models views with launchAdmitted := fun _ _ => False } : Models profile aarch64)
      answerInput.project answerProgram answerLcbFile :=
  fun ⟨_, _, _, _, ⟨_, ⟨_, never⟩, _⟩, _⟩ => never

/-- **The `answer` certificate does not read as the `trap` source's observation.** -/
theorem answer_not_trap : ¬ Reads answerObs.status answerObs.stderr trapObservation := by
  decide +kernel

/-! ## O-IW at the image: the call, the table and the returns

The call site `ImageReturnWords` is stated at is computed from each image's bytes: `main`'s first
call, which must call the image's placed `concrete_body` symbol, and the address after it
(`Arm64Claim.callSite`; the kernel evaluates it on the bytes each file reads,
`Arm64Claim.callSite_of_agree`). The table is the one the image's return handler dispatches
(`Arm64Claim.linkedTable`, `linkedTable_of_agree`). For the two LCB images, whose O-IW milestone 3
proves, the reachability conjunct (`Arm64Claim.Reaches`) holds under the registered policy: an
execution of the fixture launch, run-ready at the image's demand, under the launch premise
(`Arm64Run.runTo_ready` on the kernel-evaluated run) reaches a running state at which the executor's
step is a return from `concrete_body` into the site (`Arm64Claim.bodyReturnAt`, `bodyReturn_of`).
A model that admits no launch, and an image without a stack demand, have no run-ready launch, so the
conjunct is false for them. `Arm64Claim.ReturnWords` is about the returns executions make: the
`trap` LCB image returns `257` there, so a one-line table refutes it. -/

/-- A semantics that never steps and observes nothing. -/
def inert (A : Type) : ConcreteSpec.Transition.Semantics A where
  State := Unit
  initial _ _ := True
  initialized _ := ⟨(), trivial⟩
  step _ _ _ := False
  result _ _ _ := False
  terminal _ _ _ h := h.elim
  safe _ _ := True
  trace _ _ := []
  permitted _ _ := True
  resultTrace _ _ _ h := h.elim
  traceGrows _ _ _ h := h.elim

/-- Models of the aarch64-linux reference on `profile` with inert intermediate views. A replayed
claim holds under the registered policy with every views (`ImageClaim.Replays`), these among them;
its proposition reads only the reference and the policy's judgments. -/
def anyViews (profile : ImageTheorem.Profile) (aarch64 : profile.target = .aarch64Linux) :
    Models profile aarch64 where
  llvmModule := inert _
  llvmWellFormed _ := True
  lcbBodyAssembly := inert _
  lcbAssembly := inert _
  objectOperands := inert _
  objects := inert _
  linked := inert _
  loaded := inert _
  runtime := inert _
  stackAdequate _ _ _ := True
  launchAdmitted _ _ := True
  osLive _ _ := True
  stderrAndExitAvailable _ _ := True

/-- At `p`, a return from `body` into `ret` whose next state satisfies `word`. -/
def returnsAt (body : ElfSymbols.Symbol) (ret : BitVec 64) (word : Arm64.State → Bool)
    (p : Arm64.State) : Bool :=
  match bodyReturnAt RunControls.page body ret p with
  | some q => word q
  | none => false

/-- **A run-ready launch of a checked image returns from `body` into `ret`** under the registered
policy, with a next state that satisfies `word`, from a kernel-evaluated run of the fixture launch
on the 4 KiB profile to a state where the executor's step is that return. -/
theorem returned_of {bytes : LEBytes} {cert : Certificate} {name : List UInt8}
    {body : ElfSymbols.Symbol} {ret : BitVec 64} {word : Arm64.State → Bool}
    (ok : Arm64Check.check bytes cert = true) (hi : InhabitedAll bytes cert name)
    (demand : Arm64Check.demand bytes = some cert.window)
    (decided : RunControls.launched bytes (launchFor aarch64Linux name)
      (fun s₀ => (Arm64Run.runTo RunControls.page .full (returnsAt body ret word) RunControls.bound
        s₀).isSome) = true)
    (views : Models productionProfile rfl) :
    ∃ env, RunReady (aarch64LinuxPolicy.models views) (bytesOf bytes) env ∧ ∃ p q,
      Arm64Process.process.finite (bytesOf bytes, env) p ∧ BodyReturn env.profile.pageSize body ret p q ∧
        word q = true := by
  have reached := RunControls.launched_sound (P := fun s₀ => ∃ n u,
      Arm64Run.ReadyRun RunControls.page n s₀ u ∧ returnsAt body ret word u = true) (fun s₀ h => by
    obtain ⟨u, hu⟩ := Option.isSome_iff_exists.mp h
    exact (fun ⟨n, hr, hs⟩ => ⟨n, u, hr, hs⟩) (Arm64Run.runTo_ready rfl hu)) decided
  obtain ⟨img, himg, -, -, -, n, u, hr, hs⟩ := reached (bytesOf bytes) (bytesOf_agree _)
  unfold returnsAt at hs
  split at hs
  · next q hq =>
    exact ⟨_, (runReady_iff ((Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans demand)).mpr
        (ready_of hi views aarch64Linux (List.mem_cons_self ..)), u, q,
      ⟨_, launched_initial ok (bytesOf_agree _) himg _ true, ready_steps hr⟩, bodyReturn_of hq, hs⟩
  · cases hs

/-- **A run-ready launch of a checked image reaches a return from `body` into `ret`**
(`Arm64Claim.Reaches`). -/
theorem reached_of {bytes : LEBytes} {cert : Certificate} {name : List UInt8}
    {body : ElfSymbols.Symbol} {ret : BitVec 64}
    (ok : Arm64Check.check bytes cert = true) (hi : InhabitedAll bytes cert name)
    (demand : Arm64Check.demand bytes = some cert.window)
    (decided : RunControls.launched bytes (launchFor aarch64Linux name)
      (fun s₀ => (Arm64Run.runTo RunControls.page .full (returnsAt body ret fun _ => true)
        RunControls.bound s₀).isSome) = true)
    (views : Models productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) (bytesOf bytes) body ret :=
  have ⟨env, ready, p, q, finite, returns, _⟩ := returned_of ok hi demand decided views
  ⟨env, ready, p, q, finite, returns⟩

/-- The `concrete_body` symbols of the four images: name, section index, value and size, as
`callSite` reads them (`*_callSite`). -/
def bodyAt (shndx value size : Nat) : ElfSymbols.Symbol := ⟨bodySymbol.toUTF8.toList, shndx, value, size⟩

def answerLcbBody : ElfSymbols.Symbol := bodyAt 1 2163032 84
def answerLlvmBody : ElfSymbols.Symbol := bodyAt 3 2163112 12
def trapLcbBody : ElfSymbols.Symbol := bodyAt 1 2163032 756
def trapLlvmBody : ElfSymbols.Symbol := bodyAt 3 2163368 224

theorem answerLcb_callSite : callSite answerLcbFile = some (answerLcbBody, 2163356#64) :=
  (callSite_of_agree (bytesOf_agree _)).trans (by decide +kernel)
theorem answerLlvm_callSite : callSite answerLlvmFile = some (answerLlvmBody, 2163256#64) :=
  (callSite_of_agree (bytesOf_agree _)).trans (by decide +kernel)
theorem trapLcb_callSite : callSite trapLcbFile = some (trapLcbBody, 2164028#64) :=
  (callSite_of_agree (bytesOf_agree _)).trans (by decide +kernel)
theorem trapLlvm_callSite : callSite trapLlvmFile = some (trapLlvmBody, 2163724#64) :=
  (callSite_of_agree (bytesOf_agree _)).trans (by decide +kernel)

/-- The `trap` source's diagnostic lines, in site order (the overflowing additions at sites 0, 2, 3
and 4 of `tests/slice0/trap.con`). -/
def trapDiagnostics : List String :=
  ["concrete: trap: overflow at tests/slice0/trap.con:2:21 (site 0)\n",
   "concrete: trap: overflow at tests/slice0/trap.con:4:14 (site 2)\n",
   "concrete: trap: overflow at tests/slice0/trap.con:4:23 (site 3)\n",
   "concrete: trap: overflow at tests/slice0/trap.con:4:18 (site 4)\n"]

/-- The `answer` LCB image's handler sends `256` to the invalid-word arm: its table is empty. -/
theorem answerLcb_linkedTable : linkedTable answerLcbFile = some [] :=
  (linkedTable_of_agree (bytesOf_agree _)).trans (by decide +kernel)
/-- The `trap` LCB image's handler writes the four lines of `site0` to `site3` for `256` to `259`
and sends `260` to the invalid-word arm. -/
theorem trapLcb_linkedTable : linkedTable trapLcbFile = some (tableLines trapDiagnostics) :=
  (linkedTable_of_agree (bytesOf_agree _)).trans (by decide +kernel)

/-- **The `answer` LCB image returns from `concrete_body` into its site** under the registered
policy. -/
theorem answerLcb_site_reached (views : Models productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) answerLcbFile answerLcbBody 2163356#64 :=
  reached_of answerLcb_checked answerLcb_inhabited answerLcb_demand (by decide +kernel) views

/-- **The `trap` LCB image returns from `concrete_body` into its site** under the registered
policy. -/
theorem trapLcb_site_reached (views : Models productionProfile rfl) :
    Reaches (aarch64LinuxPolicy.models views) trapLcbFile trapLcbBody 2164028#64 :=
  reached_of trapLcb_checked trapLcb_inhabited trapLcb_demand (by decide +kernel) views

/-- **Control: `ReturnWords` is about the returns executions make, and its admission premise is not
vacuous.** An execution of the `trap` LCB image, from a launch the registered policy admits
(`Arm64Process.Admitted`, from the launch's readiness), returns `257` from `concrete_body` into its
site, so the invariant fails for a one-line table (it holds for the image's four-line table only if
every return's word indexes it). -/
theorem trapLcb_returnWords_tight : ¬ ReturnWords trapLcbFile trapLcbBody 2164028#64 1 := by
  intro words
  obtain ⟨env, ⟨⟨_, _, _, admitted⟩, _⟩, p, q, ⟨start, initial, steps⟩, returns, w⟩ :=
    returned_of (body := trapLcbBody) (ret := 2164028#64) (word := fun q => returnWord q == 257)
      trapLcb_checked trapLcb_inhabited trapLcb_demand
      (by decide +kernel) (anyViews productionProfile rfl)
  cases initial
  have bound := words env admitted p q (steps_machine steps) returns
  rw [beq_iff_eq.mp w] at bound
  omega

/-- **Control: a model that admits no launch reaches nothing.** -/
theorem suppressed_unreached {profile : Concrete.ImageTheorem.Profile}
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) (file : ByteArray)
    (body : ElfSymbols.Symbol) (ret : BitVec 64) :
    ¬ Reaches ({ aarch64LinuxPolicy.models views with launchAdmitted := fun _ _ => False } :
      Models profile aarch64) file body ret :=
  fun ⟨_, ⟨⟨_, _, _, never⟩, _⟩, _⟩ => never

/-- **Control: an image without a stack demand reaches nothing** under the registered policy: the
planted-`svc` image (`CheckWitnesses.svc_no_demand`) has no run-ready launch. -/
theorem undemanded_unreached (views : Models productionProfile rfl) (body : ElfSymbols.Symbol)
    (ret : BitVec 64) :
    ¬ Reaches (aarch64LinuxPolicy.models views) (bytesOf CheckWitnesses.svcImage) body ret := by
  rintro ⟨_, ⟨⟨_, demand, _⟩, _⟩, _⟩
  rw [show (aarch64LinuxReference productionProfile.target rfl).stackDemand
      (bytesOf CheckWitnesses.svcImage) = Arm64Check.stackDemand (bytesOf CheckWitnesses.svcImage) from rfl,
    (Arm64Check.stackDemand_of_agree (bytesOf_agree _)).trans CheckWitnesses.svc_no_demand] at demand
  cases demand

end ConcreteChecks.NativeImage.ImageClaims
