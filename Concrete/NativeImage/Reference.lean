import Concrete.Theorem
import Concrete.NativeImage.Arm64ProcessLink

/-!
# The verifier's native reference registry

`nativeReference` registers, per target, the process semantics and decoder native image claims are
stated over; R-0754 registers aarch64-linux, the process specification of
`Concrete.NativeImage.Arm64Process`. `aarch64LinuxPolicy` gives that target's launch and run
judgments. The registry is kept out of `Concrete.Theorem` so the compiler's executable, which imports
the native vocabulary, does not link the vendored machine model.
-/

namespace Concrete.ImageTheorem

open Backend LeanCompilerBackend.Verified

/-- **The aarch64-linux reference** (R-0754): the process is the separate process specification
`NativeImage.Arm64Process.process` (its own reader, loading rule and initial state, the vendored ISA
step relation, Linux's observable behaviour); the decoder is the final-image checker's ELF reader
under every arm64 profile, and the machine starts at the checker's entry state.
`NativeImage.Arm64ProcessLink.covered` proves the process starts where the decoded machine does,
for every decoded image and environment on an arm64 profile. -/
def aarch64LinuxReference (target : LCB.Target) : TargetReference NativeImage.Arm64Process.Env target where
  process := NativeImage.Arm64Process.process
  Image := ByteArray
  decode := NativeImage.Arm64ProcessLink.decode
  machine := NativeImage.Arm64ProcessLink.machine

/-- Verifier-owned native references. R-0754 registers aarch64-linux, the first checked target
(`aarch64LinuxReference`); R-0505 supplies x86_64-linux and aarch64-macos. Native image claims are
unavailable on a target with no reference, even where the assembly emitter supports it. -/
def nativeReference : NativeReferenceRegistry :=
  fun target => match target with
  | .x86_64Linux => none
  | .aarch64Linux => some ⟨_, aarch64LinuxReference .aarch64Linux⟩
  | .aarch64Macos => none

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
  launchAdmitted _ file env := env.profile ∈ NativeImage.Arm64ProcessLink.profiles ∧
    NativeImage.LinuxEntry.Admissible .aarch64 env.profile
      (NativeImage.Arm64Process.launchHeaders file) env.launch
  osLive _ _ _ := True
  stderrAndExitAvailable _ _ env := env.stderrReady = true

end Concrete.ImageTheorem
