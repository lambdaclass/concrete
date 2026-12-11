import Concrete.NativeImage.Arm64Claim
import ConcreteChecks.NativeImage.CheckWitnesses

/-!
# The image claims of the checked aarch64-linux `answer` images (R-0754, milestone 2, step 5)

`nativeReference .aarch64Linux` is the registered reference (`registered`). For the committed
`answer` images (LCB and LLVM; `tests/golden/native_image/aarch64-linux/`, as bytes through
`Arm64Claim.bytesOf`), the kernel shows `ImageClaim.conditionalStack.proposition` under the
aarch64-linux policy with any intermediate views (`answerLcb_claim`, `answerLlvm_claim`), on every
profile whose image stack bound covers the certificate's window and is at most `launchBound`:

- the source is `tests/slice0/answer.con`'s registered frontend output (`ImageTheorem.Sanity.answerCore`),
  and its observation is the registered evaluator's (`ImageTheorem.Sanity.answerObserves`: returns
  42, empty stderr), which the checker's expected observation reads as (`answer_reads`);
- `RunReady` is inhabited: the fixture launch (`CheckWitnesses.launchFor`) on each arm64 profile,
  with stderr ready, is ready (`answerLcb_ready`, `answerLlvm_ready`).

**Controls.**
- `provedStack_unavailable`: the proved-stack claim's stack proposition fails for these models: the
  starved launch (`CheckWitnesses.starvedLaunch`) is admitted and provisions no stack below the
  stack pointer. Stack provisioning stays the residual premise `P_stack_provision`.
- `suppressed_readiness_refused`, `suppressed_admission_refused`: models that suppress readiness
  (stderr and exit never available) or launch admission refute the claim, which needs a ready launch.
-/

namespace ConcreteChecks.NativeImage.ImageClaims

open Concrete.ImageTheorem Concrete.ImageTheorem.Sanity
open Concrete.Certificate (ImageClaim)
open Concrete.NativeImage Concrete.NativeImage.Elf64 Concrete.NativeImage.LinuxEntry
open Concrete.NativeImage.Arm64Check (arm64Profiles)
open Concrete.NativeImage.Arm64Process (Env Reads)
open Concrete.NativeImage.Arm64Claim
open ConcreteChecks.NativeImage.Fixtures ConcreteChecks.NativeImage.EntryControls
open ConcreteChecks.NativeImage.CheckWitnesses

/-- The registry's aarch64-linux entry. -/
theorem registered : nativeReference .aarch64Linux = some ⟨_, aarch64LinuxReference .aarch64Linux⟩ :=
  rfl

def answerLcbFile : ByteArray := bytesOf aarch64Linux_answer_lcb
def answerLlvmFile : ByteArray := bytesOf aarch64Linux_answer_llvm

/-! ## Ready launches -/

/-- The stack the fixture launches provision below the stack pointer on every arm64 profile. -/
def launchBound : Nat := 65536

/-- Under every arm64 profile the fixture launch is admissible for the parsed headers and
provisions `launchBound` bytes. -/
def readyAll (bytes : LEBytes) (name : List UInt8) : Bool :=
  arm64Profiles.all fun p =>
    match parseWith p bytes.length (readLEFrom bytes.get) with
    | .ok h => decide (Admissible .aarch64 p h (launchFor p name)) &&
        decide (StackProvision .aarch64 p h (launchFor p name) launchBound)
    | .error _ => false

theorem ready_of {bytes : LEBytes} {name : List UInt8} (hb : readyAll bytes name = true)
    {profile : Concrete.ImageTheorem.Profile} (views : Models profile) (hmax : profile.maxImageStackBytes ≤ launchBound) :
    ∀ p ∈ Arm64ProcessLink.profiles,
      RunReady (aarch64LinuxPolicy.models views) (bytesOf bytes) ⟨p, launchFor p name, RunControls.vdso0, true⟩ := by
  intro p hp
  have hc := List.all_eq_true.mp hb p hp
  split at hc
  · next h hparse =>
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hc
    refine runReady_of_parsed (bytesOf_agree bytes) hparse views hp rfl hc.1 ?_
    have := hc.2
    unfold StackProvision at this ⊢
    dsimp only at this ⊢
    omega
  · cases hc

theorem answerLcb_ready : readyAll aarch64Linux_answer_lcb answerName = true := by decide +kernel
theorem answerLlvm_ready : readyAll aarch64Linux_answer_llvm answerName = true := by decide +kernel

/-! ## The claims -/

/-- The checker's expected observation of `answer` reads as the registered evaluator's. -/
theorem answer_reads : Reads answerObs.status answerObs.stderr exit42 := ⟨rfl, rfl, rfl⟩

theorem answer_unique : ∀ o, Reads answerObs.status answerObs.stderr o → o = exit42 :=
  fun _ h => (reads_returned (by decide)).mp h

theorem answerLcb_claim {profile : Concrete.ImageTheorem.Profile} (views : Models profile)
    (hmax : answerLcbCert.window ≤ profile.maxImageStackBytes ∧ profile.maxImageStackBytes ≤ launchBound) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.path answerCore
      answerLcbFile :=
  imageClaim answerLcb_checked (bytesOf_agree _) views hmax.1 answerObserves answer_reads answer_unique
    ⟨_, ready_of answerLcb_ready views hmax.2 _ (List.mem_cons_self ..)⟩

theorem answerLlvm_claim {profile : Concrete.ImageTheorem.Profile} (views : Models profile)
    (hmax : answerLlvmCert.window ≤ profile.maxImageStackBytes ∧ profile.maxImageStackBytes ≤ launchBound) :
    ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) answerInput.path answerCore
      answerLlvmFile :=
  imageClaim answerLlvm_checked (bytesOf_agree _) views hmax.1 answerObserves answer_reads answer_unique
    ⟨_, ready_of answerLlvm_ready views hmax.2 _ (List.mem_cons_self ..)⟩

/-! ## Controls -/

/-- **The proved-stack claim is unavailable**: an admitted launch (the starved one) provisions less
than any positive bound. -/
theorem provedStack_unavailable {profile : Concrete.ImageTheorem.Profile} (views : Models profile)
    (hmax : answerLcbCert.window ≤ profile.maxImageStackBytes) :
    ¬ ImageStackAdequate (aarch64LinuxPolicy.models views) answerLcbFile := by
  intro hall
  have hs := starved_launch
  split at hs
  · next h hparse =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, decide_eq_true_eq,
      decide_eq_false_iff_not] at hs
    have hpol := policy_parsed (bytesOf_agree aarch64Linux_answer_lcb)
      (env := ⟨aarch64Linux, starvedLaunch, RunControls.vdso0, true⟩) hparse views
    have adequate := (hpol.2 _).mp
      (hall _ (hpol.1.mpr ⟨List.mem_cons_self .., hs.1.1⟩))
    apply hs.2
    unfold StackProvision at adequate ⊢
    dsimp only at adequate ⊢
    omega
  · cases hs

/-- **A model that suppresses readiness refutes the claim.** -/
theorem suppressed_readiness_refused {profile : Concrete.ImageTheorem.Profile} (views : Models profile) :
    ¬ ImageClaim.conditionalStack.proposition
      ({ aarch64LinuxPolicy.models views with stderrAndExitAvailable := fun _ _ => False } : Models profile)
      answerInput.path answerCore answerLcbFile :=
  fun ⟨_, ⟨_, _, _, never⟩, _⟩ => never

/-- **A model that suppresses launch admission refutes the claim.** -/
theorem suppressed_admission_refused {profile : Concrete.ImageTheorem.Profile} (views : Models profile) :
    ¬ ImageClaim.conditionalStack.proposition
      ({ aarch64LinuxPolicy.models views with launchAdmitted := fun _ _ => False } : Models profile)
      answerInput.path answerCore answerLcbFile :=
  fun ⟨_, ⟨_, ⟨_, never⟩, _⟩, _⟩ => never

end ConcreteChecks.NativeImage.ImageClaims
