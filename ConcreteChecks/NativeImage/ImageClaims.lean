import Concrete.NativeImage.Arm64Claim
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
  (`CheckWitnesses.launchFor`) on each arm64 profile, with stderr ready, is ready (`answerLcb_ready`
  and the three others, from `CheckWitnesses.InhabitedAll`). Readiness asks Linux for the window,
  not for the profile's 8 MiB bound, which no launch's initial stack mapping provides.

Through the registry: each claim replays through `nativeReference` on the production profile
(`production_replays`, `ImageClaim.Replays`), so an image-validated receipt binding of each image
replays (`production_bindings`, `Certificate.ImageBindingReplays`, over the program the registered
frontend reads: `answer_source`, `trap_source`), and each transports to the composed theorem's
image step (`production_sourceImage`, `Premises.SourceImageObservations`).

**Controls.**
- `provedStack_refused`: the proved-stack claim fails for these models. The starved launch
  (`CheckWitnesses.starvedLaunch`) is admitted and provisions no stack below the stack pointer, so
  no positive demand is provided by every admitted launch (`provedStack_unavailable`), and at a
  zero demand that launch faults (`zeroDemand_incorrect`). Stack provisioning stays the residual
  premise `P_stack_provision`.
- `suppressed_readiness_refused`, `suppressed_admission_refused`: models that suppress readiness
  (stderr and exit never available) or launch admission refute the claim, which needs a ready launch.
- `answer_not_trap`: the `answer` certificate's observation does not read as the `trap` source's, so
  neither image claims the other program.
- `otherTarget_refused`: no claim replays on an x86_64-linux profile, which has no reference.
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
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The registry's aarch64-linux entry: the aarch64-linux reference under the aarch64-linux policy. -/
theorem registered : nativeReference .aarch64Linux = some ⟨_, aarch64LinuxReference .aarch64Linux rfl,
    aarch64LinuxPolicy, aarch64LinuxPolicy_stackMonotone⟩ :=
  rfl

/-! ## The sources -/

/-- The surface program the registered frontend reads from a loaded input: the registered lexer's
token stream, the certified sparse engine's parse (the registered parser's,
`Parse.KernelEval.parserEntry_run_of_sparse`) and its decoded surface program. -/
def frontend (input : Stages.Input) : Option ConcreteSpec.Surface0.Program := do
  let stream ← (Lex.lexStream input.stageSource).toOption
  let ast ← (Parse.KernelEval.runEarlySparse stream.parserView).2.bind (·.toOption)
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => Elab.surfaceProgram tree
  | .inr _ => none

/-- The Slice 0 source semantics' observation of a program in a project: that of its final state. -/
def sourceObservation (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) : Option ConcreteSpec.Transition.Observation :=
  ConcreteSpec.Slice0Source.observe (project, program)
    (.done (ConcreteSpec.Slice0Source.eval program))

/-- `tests/slice0/answer.con`, byte for byte. -/
def answerText : String := "fn main() -> u8 { return 20 + 22; }\n"

/-- `tests/slice0/trap.con`, byte for byte. -/
def trapText : String :=
  "fn main() -> u8 {\n    let a: u8 = 100 + 50;\n    let b: u8 = 106;\n    return a + b + (a + b);\n}\n"

@[irreducible] def answerInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/answer.con" answerText.toUTF8).toOption.get (by decide +kernel)
@[irreducible] def trapInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/trap.con" trapText.toUTF8).toOption.get (by decide +kernel)

@[irreducible] def answerProgram : ConcreteSpec.Surface0.Program := (frontend answerInput).get (by decide +kernel)
@[irreducible] def trapProgram : ConcreteSpec.Surface0.Program := (frontend trapInput).get (by decide +kernel)

@[irreducible] def answerObservation : ConcreteSpec.Transition.Observation :=
  (sourceObservation answerInput.project answerProgram).get (by decide +kernel)
@[irreducible] def trapObservation : ConcreteSpec.Transition.Observation :=
  (sourceObservation trapInput.project trapProgram).get (by decide +kernel)

theorem observes_of {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {program : ConcreteSpec.Surface0.Program} (h : (sourceObservation project program).isSome) :
    ConcreteSpec.Slice0Source.Execution.observes (project, program)
      ((sourceObservation project program).get h) :=
  ConcreteSpec.Slice0Source.observes_iff.mpr (Option.some_get h).symm

theorem answer_observes :
    ConcreteSpec.Slice0Source.Execution.observes (answerInput.project, answerProgram) answerObservation := by
  unfold answerObservation; exact observes_of _
theorem trap_observes :
    ConcreteSpec.Slice0Source.Execution.observes (trapInput.project, trapProgram) trapObservation := by
  unfold trapObservation; exact observes_of _

/-- The certificates' expected observations read as the source's. -/
theorem answer_reads : Reads answerObs.status answerObs.stderr answerObservation := by decide +kernel
theorem trap_reads : Reads trapObs.status trapObs.stderr trapObservation := by decide +kernel

/-! ## Ready launches -/

def answerLcbFile : ByteArray := bytesOf aarch64Linux_answer_lcb
def answerLlvmFile : ByteArray := bytesOf aarch64Linux_answer_llvm
def trapLcbFile : ByteArray := bytesOf aarch64Linux_trap_lcb
def trapLlvmFile : ByteArray := bytesOf aarch64Linux_trap_llvm

/-- The fixture launch on each arm64 profile, with stderr ready, is ready at the certificate's window:
its admission and provisioning are `CheckWitnesses.InhabitedAll`'s. -/
theorem ready_of {bytes : LEBytes} {cert : Certificate} {name : List UInt8}
    (hi : InhabitedAll bytes cert name) {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles,
      RunReadyAt (aarch64LinuxPolicy.models views) (bytesOf bytes)
        ⟨p, launchFor p name, RunControls.vdso0, true⟩ cert.window := by
  intro p hp
  obtain ⟨h, hparse, adm, prov, -⟩ := hi p hp
  exact runReady_of_parsed (bytesOf_agree bytes) hparse views hp rfl adm prov

theorem answerLcb_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) answerLcbFile
      ⟨p, launchFor p answerName, RunControls.vdso0, true⟩ answerLcbCert.window :=
  ready_of answerLcb_inhabited views
theorem answerLlvm_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) answerLlvmFile
      ⟨p, launchFor p answerName, RunControls.vdso0, true⟩ answerLlvmCert.window :=
  ready_of answerLlvm_inhabited views
theorem trapLcb_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) trapLcbFile
      ⟨p, launchFor p trapName, RunControls.vdso0, true⟩ trapLcbCert.window :=
  ready_of trapLcb_inhabited views
theorem trapLlvm_ready {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ∀ p ∈ arm64Profiles, RunReadyAt (aarch64LinuxPolicy.models views) trapLlvmFile
      ⟨p, launchFor p trapName, RunControls.vdso0, true⟩ trapLlvmCert.window :=
  ready_of trapLlvm_inhabited views

/-! ## The claims -/

section Claims

variable {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64)

theorem answerLcb_claim (window : answerLcbCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLcbFile :=
  imageClaim answerLcb_checked (bytesOf_agree _) views window answer_observes answer_reads
    ⟨_, answerLcb_ready views _ (List.mem_cons_self ..)⟩

theorem answerLlvm_claim (window : answerLlvmCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLlvmFile :=
  imageClaim answerLlvm_checked (bytesOf_agree _) views window answer_observes answer_reads
    ⟨_, answerLlvm_ready views _ (List.mem_cons_self ..)⟩

theorem trapLcb_claim (window : trapLcbCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) trapInput.project
      trapProgram trapLcbFile :=
  imageClaim trapLcb_checked (bytesOf_agree _) views window trap_observes trap_reads
    ⟨_, trapLcb_ready views _ (List.mem_cons_self ..)⟩

theorem trapLlvm_claim (window : trapLlvmCert.window ≤ profile.maxImageStackBytes) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) trapInput.project
      trapProgram trapLlvmFile :=
  imageClaim trapLlvm_checked (bytesOf_agree _) views window trap_observes trap_reads
    ⟨_, trapLlvm_ready views _ (List.mem_cons_self ..)⟩

end Claims

/-- The production image profile on aarch64-linux: `concrete build`'s image stack bound
(`Driver.productionImageStackBytes`, 8 MiB), BIR slot bound and default SSA work limit. The tool
invocations do not enter the claim. -/
def productionProfile : Concrete.ImageTheorem.Profile :=
  ⟨.aarch64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork, []⟩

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

/-- The registered frontend reads `answerProgram` and `trapProgram` from their inputs
(`Certificate.SourceProgram`, the program an image-validated receipt's replay is over): the sparse
engine's parse is the registered parser's (`Parse.KernelEval.parserEntry_run_of_sparse`). -/
theorem sourceProgram_of_frontend {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    (h : frontend input = some program) : Certificate.SourceProgram input program := by
  unfold frontend at h
  obtain ⟨stream, lexed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨ast, parsed, h⟩ := Option.bind_eq_some_iff.mp h
  obtain ⟨res, hres, hast⟩ := Option.bind_eq_some_iff.mp parsed
  have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice0) hres
  cases res with
  | error _ => cases hast
  | ok _ =>
    cases hast
    cases hlex : Lex.lexStream input.stageSource with
    | error _ => rw [hlex] at lexed; cases lexed
    | ok _ =>
      rw [hlex] at lexed
      cases lexed
      split at h
      · next tree shape => exact ⟨stream, _, tree, hlex, entry, shape, h⟩
      · cases h

theorem answer_source : Certificate.SourceProgram answerInput answerProgram :=
  sourceProgram_of_frontend (by unfold answerProgram; exact Option.some_get _ |>.symm)
theorem trap_source : Certificate.SourceProgram trapInput trapProgram :=
  sourceProgram_of_frontend (by unfold trapProgram; exact Option.some_get _ |>.symm)

/-- **An image-validated receipt binding replays** (`Certificate.ImageBindingReplays`, the
conjunct `RegistryReceiptChecks` adds) for each of the four images on the production profile
through the production registry, for every codec whose evidence check accepts the claim's
replay at the binding's digest. -/
theorem production_bindings (codec : Certificate.Codec) (d : Certificate.Digest .evidence)
    (evidence : ∀ p, codec.evidence d p) :
    Certificate.ImageBindingReplays codec nativeReference answerInput productionProfile answerLcbFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays codec nativeReference answerInput productionProfile answerLlvmFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays codec nativeReference trapInput productionProfile trapLcbFile
      (.imageValidated .conditionalStack d) ∧
    Certificate.ImageBindingReplays codec nativeReference trapInput productionProfile trapLlvmFile
      (.imageValidated .conditionalStack d) :=
  ⟨⟨_, answer_source, production_replays.1, evidence _⟩,
   ⟨_, answer_source, production_replays.2.1, evidence _⟩,
   ⟨_, trap_source, production_replays.2.2.1, evidence _⟩,
   ⟨_, trap_source, production_replays.2.2.2, evidence _⟩⟩

/-! ## Controls -/

/-- **No claim on another target**: the registry has no reference for x86_64-linux, so no image
claim replays on a profile of that target, whatever its proposition. -/
theorem otherTarget_refused (claim : ImageClaim) (project : ConcreteSpec.Core.SourcePathSpan.Project)
    (program : ConcreteSpec.Surface0.Program) (exe : ByteArray) :
    ¬ claim.Replays nativeReference { productionProfile with target := .x86_64Linux } project program
      exe :=
  fun ⟨_, registered, _⟩ => by cases registered

/-- **The proved-stack claim is unavailable**: an admitted launch (the starved one) provisions no
stack below the stack pointer, so no positive demand is provided by every admitted launch; and at a
zero demand the image is not correct (`zeroDemand_incorrect`). -/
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
      (env := ⟨aarch64Linux, starvedLaunch, RunControls.vdso0, true⟩) hparse views
    have adequate := (hpol.2 _).mp (hall _ (hpol.1.mpr ⟨List.mem_cons_self .., hs.1.1⟩))
    apply hs.2
    have := hs.1.1.provisioned
    unfold StackProvision at adequate ⊢
    dsimp only at adequate ⊢
    omega
  · cases hs

/-- **No image claim at a zero stack demand**: the starved launch is admitted and provides it, and
an execution of it under the launch premise faults at the first store below the stack pointer
(`CheckWitnesses.starved_faults`), so the image is not correct at that demand. -/
theorem zeroDemand_incorrect {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageCorrect (aarch64LinuxPolicy.models views) ConcreteSpec.Slice0Source.Execution
      (answerInput.project, answerProgram) answerLcbFile 0 := by
  rintro ⟨prefixes, -, -⟩
  have hs := starved_launch
  split at hs
  · next h hparse =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, decide_eq_true_eq,
      decide_eq_false_iff_not] at hs
    let env : Env := ⟨aarch64Linux, starvedLaunch, RunControls.vdso0, true⟩
    have hpol := policy_parsed (bytesOf_agree aarch64Linux_answer_lcb) (env := env) hparse views
    have ready : LaunchReadyAt (aarch64LinuxPolicy.models views) answerLcbFile env 0 := by
      refine ⟨(hpol.2 0).mpr ?_, hpol.1.mpr ⟨List.mem_cons_self .., hs.1.1⟩⟩
      have := hs.1.1.provisioned
      show mappingLow .aarch64 aarch64Linux h starvedLaunch + 0 ≤
        stackPointer .aarch64 aarch64Linux h starvedLaunch
      omega
    obtain ⟨img, himg, hbytes, -, -, n, u, hrun, -, ⟨msg, hmsg⟩, -⟩ :=
      starved_faults answerLcbFile (bytesOf_agree _)
    have hfile : parseWith aarch64Linux answerLcbFile.size (readLE answerLcbFile) = .ok h := by
      unfold answerLcbFile
      rw [LEBytes.size_of_agree (bytesOf_agree _), readLE_agree (bytesOf_agree _), hparse]
    have hstart : ofEntry (launch img .aarch64 starvedLaunch) RunControls.vdso0 =
        Arm64Process.initialState answerLcbFile env := by
      unfold parse at himg
      rw [hfile] at himg
      have same : (⟨answerLcbFile, aarch64Linux, h⟩ : Elf64.Image) = img := Except.ok.inj himg
      subst same
      exact (Arm64ProcessLink.initial_eq (env := env) hfile).symm
    rw [hstart] at hrun
    have finite : Arm64Process.process.finite (answerLcbFile, env) u :=
      ⟨_, rfl, ready_steps hrun⟩
    exact (prefixes env ready u finite).1.1 msg hmsg
  · cases hs

/-- **The proved-stack claim fails for the checked `answer` image.** -/
theorem provedStack_refused {profile : Concrete.ImageTheorem.Profile} {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    ¬ ImageClaim.provedStack.proposition (aarch64LinuxPolicy.models views) answerInput.project
      answerProgram answerLcbFile := by
  rintro ⟨_, _, stack, -, -, correct, all⟩
  rcases Nat.eq_zero_or_pos stack with rfl | positive
  · exact zeroDemand_incorrect views correct
  · exact provedStack_unavailable views positive all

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

end ConcreteChecks.NativeImage.ImageClaims
