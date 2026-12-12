import Concrete.Theorem
import Concrete.NativeImage.Arm64ProcessLink
import Concrete.NativeImage.Arm64Check

/-!
# The verifier's native reference registry

`nativeReference` registers, per target, the process semantics and decoder native image claims are
stated over and the execution policy they are stated under; R-0754 registers aarch64-linux, the
process specification of `Concrete.NativeImage.Arm64Process` under `aarch64LinuxPolicy`. The registry is kept out of `Concrete.Theorem` so the compiler's executable, which imports
the native vocabulary, does not link the vendored machine model.
-/

namespace Concrete.ImageTheorem

open Backend LeanCompilerBackend.Verified

/-- **The aarch64-linux reference** (R-0754): the process is the separate process specification
`NativeImage.Arm64Process.process` (its own reader, loading rule and initial state, the vendored ISA
step relation, Linux's observable behaviour); the decoder is the final-image checker's ELF reader
under every arm64 profile, and the machine starts at the checker's entry state. The stack demand is
the final-image checker's (`NativeImage.Arm64Check.stackDemand`, an executable function of the
exact image bytes): the window of the certificate the checker computes from the bytes
(`Arm64Check.certificateOf`), when `Arm64Check.check` accepts it (`Arm64Check.demand_spec`). `NativeImage.Arm64ProcessLink.covered` proves the process starts where the decoded
machine does, for every decoded image and environment on an arm64 profile, so the two satisfy the
same refinement contracts (`Arm64ProcessLink.prefixSafety_iff`, `maximalRefinement_iff`). It exists only at the
aarch64-linux target (`_aarch64`): a profile of another target has no aarch64 reference, and so no
aarch64 image claim. -/
noncomputable def aarch64LinuxReference (target : LCB.Target) (_aarch64 : target = .aarch64Linux) :
    TargetReference NativeImage.Arm64Process.Env target where
  process := NativeImage.Arm64Process.process
  Image := ByteArray
  decode := NativeImage.Arm64ProcessLink.decode
  machine := NativeImage.Arm64ProcessLink.machine
  stackDemand := NativeImage.Arm64Check.stackDemand


/-- **The aarch64-linux execution policy.** Stack adequacy at a byte bound is Linux's provisioning
of that many bytes below the entry stack pointer (`LinuxEntry.StackProvision`, catalog premise
`P_stack_provision`); a launch is admitted on an arm64 profile when the launch model admits it for
the image's header values (`LinuxEntry.Admissible`); stderr and exit are available when the
environment's stderr accepts writes (the process's steps then satisfy `P_stderr_exit`'s premise).
The process model has no scheduler: that the operating system runs the process is `P_live`, so
liveness holds of every launch in the model. -/
def aarch64LinuxPolicy : ExecutionPolicy NativeImage.Arm64Process.Env where
  stackAdequate _ file env bytes :=
    NativeImage.LinuxEntry.StackProvision .aarch64 env.profile
      (NativeImage.Arm64Process.launchHeaders file) env.launch bytes
  launchAdmitted _ file env := env.profile ∈ NativeImage.Elf64.arm64Profiles ∧
    NativeImage.LinuxEntry.Admissible .aarch64 env.profile
      (NativeImage.Arm64Process.launchHeaders file) env.launch
  osLive _ _ _ := True
  stderrAndExitAvailable _ _ env := env.stderrReady = true

/-- Provisioning a stack demand provisions every smaller one. -/
theorem aarch64LinuxPolicy_stackMonotone (profile : Profile) (image : ByteArray)
    (env : NativeImage.Arm64Process.Env) {stack stack' : Nat} (le : stack ≤ stack')
    (adequate : aarch64LinuxPolicy.stackAdequate profile image env stack') :
    aarch64LinuxPolicy.stackAdequate profile image env stack := by
  unfold aarch64LinuxPolicy NativeImage.LinuxEntry.StackProvision at *
  omega

/-- Verifier-owned native references. R-0754 registers aarch64-linux, the first checked target:
its reference (`aarch64LinuxReference`) and execution policy (`aarch64LinuxPolicy`); R-0505
supplies x86_64-linux and aarch64-macos. Native image claims are unavailable on a target with no
reference, even where the assembly emitter supports it. -/
noncomputable def nativeReference : NativeReferenceRegistry :=
  fun target => match target with
  | .x86_64Linux => none
  | .aarch64Linux => some ⟨_, aarch64LinuxReference .aarch64Linux rfl, aarch64LinuxPolicy⟩
  | .aarch64Macos => none

end Concrete.ImageTheorem
