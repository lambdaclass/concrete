import Concrete.NativeImage.Arm64Claim
import Concrete.NativeImage.LaunchWitness

/-!
# Deciding an image-validated binding's replay (R-0754, milestone 2)

`replayCheck` decides, from an image's exact bytes and a loaded input, everything the replay of a
conditional-stack image-validated binding through the verifier's reference registry
(`Certificate.ImageBindingReplays` over `ImageTheorem.nativeReference`) needs on an aarch64-linux
profile:

- the certificate the image's bytes determine (`Arm64Check.certificateOf`) exists and `check`
  accepts it, and its window is within the profile's image stack bound;
- the registered frontend reads a program from the input (`Certificate.frontend`), the source
  semantics observes something of it (`Certificate.sourceObservation`), and the certificate's
  expected observation reads as that observation (`Arm64Process.Reads`);
- the reference launch (`referenceLaunch`, the fixed arm64 launch witness on the 4 KiB profile) is
  admissible for the image and provisions the certificate's window (`provisioned`), so a launch is
  run-ready at the image's demand.

`replayCheck_sound` turns its acceptance into the replay, for every evidence reader that
accepts what holds, through `Arm64Claim.imageClaim`. The receipt checker
(`Concrete.NativeImage.Receipt.issue`) runs it on the image a traced build links.
-/

namespace Concrete.NativeImage.ImageReplay

open Concrete.ImageTheorem Concrete.Certificate
open Concrete.NativeImage.Elf64 (LEBytes Profile parseWith readLEFrom arm64Profiles aarch64Linux)
open Concrete.NativeImage.LinuxEntry (Launch Admissible StackProvision stkLim stackExpand)
open Concrete.NativeImage.Arm64Check (Certificate certificateOf check)
open Concrete.NativeImage.Arm64Claim
open Concrete.NativeImage.LaunchWitness (launchFor vdso0 provisioned)

/-- The program name of the reference launch, `image`. -/
def referenceName : List UInt8 := [0x69, 0x6d, 0x61, 0x67, 0x65]

/-- The reference launch: the fixture launch on the 4 KiB profile. -/
def referenceLaunch : Launch := launchFor aarch64Linux referenceName

/-- A launch admissible for the parsed headers and provisioning the window is run-ready at it. -/
theorem ready_of_provisioned {file : ByteArray} {bytes : LEBytes} (agree : ∀ i, file.data[i]? = bytes.get i)
    {cert : Certificate} {p : Elf64.Profile} (hp : p ∈ arm64Profiles) {l : Launch}
    (hl : provisioned p bytes cert l = true) {profile : ImageTheorem.Profile}
    {aarch64 : profile.target = .aarch64Linux} (views : Models profile aarch64) :
    RunReadyAt (aarch64LinuxPolicy.models views) file ⟨p, l, vdso0, true⟩ cert.window := by
  unfold provisioned at hl
  split at hl
  · next h hparse =>
    simp only [Bool.and_eq_true, decide_eq_true_eq] at hl
    exact runReady_of_parsed agree hparse views hp rfl hl.1 hl.2
  · cases hl

/-! ## The replay check -/

/-- **The certificate's observation is the source's**: the source semantics observes something of
the input's program (`sourceObservation`) and the certificate's expected observation reads as it
(`Arm64Process.Reads`). The detached certificate's verifier (`CertificateFile.verify`) decides it
too. -/
def sourceReads (input : Stages.Input) (program : ConcreteSpec.Surface0.Program) (cert : Certificate) :
    Bool :=
  match sourceObservation input.project program with
  | some o => decide (Arm64Process.Reads cert.observation.status cert.observation.stderr o)
  | none => false

/-- What `sourceReads` accepts: the source semantics observes `o` of the program, and the
certificate's expected observation reads as `o`. -/
theorem sourceReads_sound {input : Stages.Input} {program : ConcreteSpec.Surface0.Program}
    {cert : Certificate} (h : sourceReads input program cert = true) :
    ∃ o, sourceObservation input.project program = some o ∧
      ConcreteSpec.Slice0Source.Execution.observes (input.project, program) o ∧
      Arm64Process.Reads cert.observation.status cert.observation.stderr o := by
  unfold sourceReads at h
  split at h
  · next o hobs =>
    have obs : ConcreteSpec.Slice0Source.Execution.observes (input.project, program) o := by
      have := observes_of (project := input.project) (program := program) (by rw [hobs]; rfl)
      simpa [hobs] using this
    exact ⟨o, hobs, obs, of_decide_eq_true h⟩
  · cases h

/-- `sourceReads` where the source semantics observes `o`: whether the certificate's expected
observation reads as `o`. -/
theorem sourceReads_eq {input : Stages.Input} {program : ConcreteSpec.Surface0.Program} {cert : Certificate}
    {o : ConcreteSpec.Transition.Observation} (h : sourceObservation input.project program = some o) :
    sourceReads input program cert =
      decide (Arm64Process.Reads cert.observation.status cert.observation.stderr o) := by
  simp [sourceReads, h]

/-- The checks of the image with bytes `bytes`, its certificate `cert` and the input's program. -/
def claimChecks (budget : Nat) (input : Stages.Input) (bytes : LEBytes) (cert : Certificate)
    (program : ConcreteSpec.Surface0.Program) : Bool :=
  check bytes cert && decide (cert.window ≤ budget) && sourceReads input program cert &&
    provisioned aarch64Linux bytes cert referenceLaunch

/-- The claim checks of an image `check` accepts with its certificate, whose window is within the
bound and whose reference launch is provisioned, are whether the certificate's observation reads as
the source's. -/
theorem claimChecks_eq {budget : Nat} {input : Stages.Input} {bytes : LEBytes} {cert : Certificate}
    {program : ConcreteSpec.Surface0.Program} {o : ConcreteSpec.Transition.Observation}
    (ok : check bytes cert = true) (window : cert.window ≤ budget)
    (observed : sourceObservation input.project program = some o)
    (launch : provisioned aarch64Linux bytes cert referenceLaunch = true) :
    claimChecks budget input bytes cert program =
      decide (Arm64Process.Reads cert.observation.status cert.observation.stderr o) := by
  simp [claimChecks, sourceReads, ok, window, observed, launch]

/-- **Decide the conditional-stack replay** of the image with bytes `bytes` for `input`'s program on
`profile`: an aarch64-linux profile, the certificate the bytes determine, the program the
registered frontend reads, and `claimChecks`. -/
def replayCheckOn (profile : ImageTheorem.Profile) (input : Stages.Input) (bytes : LEBytes) : Bool :=
  decide (profile.target = .aarch64Linux) &&
    match certificateOf bytes, frontend input with
    | some cert, some program => claimChecks profile.maxImageStackBytes input bytes cert program
    | _, _ => false

/-- The replay check of an image file (`replayCheckOn`). -/
def replayCheck (profile : ImageTheorem.Profile) (input : Stages.Input) (file : ByteArray) : Bool :=
  replayCheckOn profile input (LEBytes.ofByteArray file)

/-- The image of a file whose bytes agree with `bytes` has their length and reader. -/
theorem ofByteArray_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    (LEBytes.ofByteArray file).length = bytes.length ∧ (LEBytes.ofByteArray file).get = bytes.get :=
  ⟨by rw [← LEBytes.size_of_agree agree, ← LEBytes.size_of_agree fun i =>
      (LEBytes.get_ofByteArray file i).symm],
    funext fun i => (LEBytes.get_ofByteArray file i).trans (agree i)⟩

/-- The certificate a file's bytes determine is the one `bytes` determine when they agree. -/
theorem certificateOf_of_agree {file : ByteArray} {bytes : LEBytes}
    (agree : ∀ i, file.data[i]? = bytes.get i) :
    certificateOf (LEBytes.ofByteArray file) = certificateOf bytes := by
  obtain ⟨hlen, hget⟩ := ofByteArray_of_agree agree
  unfold certificateOf
  rw [hlen, hget]

/-- `replayCheck` with the certificate and program the bytes and the input determine. -/
theorem replayCheck_eq {profile : ImageTheorem.Profile} {input : Stages.Input} {file : ByteArray}
    {bytes : LEBytes} (agree : ∀ i, file.data[i]? = bytes.get i) {cert : Certificate}
    {program : ConcreteSpec.Surface0.Program} (aarch64 : profile.target = .aarch64Linux)
    (derived : certificateOf bytes = some cert) (read : frontend input = some program) :
    replayCheck profile input file = claimChecks profile.maxImageStackBytes input bytes cert program := by
  obtain ⟨hlen, hget⟩ := ofByteArray_of_agree agree
  have hc := certificateOf_of_agree agree
  have hk : claimChecks profile.maxImageStackBytes input (LEBytes.ofByteArray file) cert program =
      claimChecks profile.maxImageStackBytes input bytes cert program := by
    unfold claimChecks check provisioned
    rw [hlen, hget]
  unfold replayCheck replayCheckOn
  simp only [hc, derived, read, aarch64, decide_true, Bool.true_and]
  exact hk

/-- An accepted replay check is at an aarch64-linux profile. -/
theorem replayCheck_target {profile : ImageTheorem.Profile} {input : Stages.Input} {file : ByteArray}
    (accepted : replayCheck profile input file = true) : profile.target = .aarch64Linux := by
  unfold replayCheck replayCheckOn at accepted
  simp only [Bool.and_eq_true, decide_eq_true_eq] at accepted
  exact accepted.1

/-- An accepted replay check is of an image whose bytes determine a certificate whose window the
reference launch provisions. -/
theorem replayCheck_provisioned {profile : ImageTheorem.Profile} {input : Stages.Input} {file : ByteArray}
    (accepted : replayCheck profile input file = true) :
    ∃ cert, certificateOf (LEBytes.ofByteArray file) = some cert ∧
      provisioned aarch64Linux (LEBytes.ofByteArray file) cert referenceLaunch = true := by
  unfold replayCheck replayCheckOn at accepted
  simp only [Bool.and_eq_true] at accepted
  replace accepted := accepted.2
  split at accepted
  · next cert _ derived _ =>
    simp only [claimChecks, Bool.and_eq_true] at accepted
    exact ⟨cert, derived, accepted.2⟩
  · cases accepted

/-- **The claim replays where the replay check accepts**: the registered frontend reads a source program
of the input, and the conditional-stack claim of the image for it replays through the verifier's
reference registry. -/
theorem replayCheck_replays {profile : ImageTheorem.Profile} {input : Stages.Input} {file : ByteArray}
    (accepted : replayCheck profile input file = true) :
    ∃ program, SourceProgram input program ∧
      ImageClaim.conditionalStack.Replays nativeReference profile input.project program file := by
  have agree : ∀ i, file.data[i]? = (LEBytes.ofByteArray file).get i :=
    fun i => (LEBytes.get_ofByteArray file i).symm
  unfold replayCheck replayCheckOn at accepted
  simp only [Bool.and_eq_true, decide_eq_true_eq] at accepted
  obtain ⟨aarch64, accepted⟩ := accepted
  split at accepted
  · next cert program derived read =>
    unfold claimChecks at accepted
    simp only [Bool.and_eq_true, decide_eq_true_eq] at accepted
    obtain ⟨⟨⟨ok, window⟩, observed⟩, ready⟩ := accepted
    obtain ⟨o, -, obs, observed⟩ := sourceReads_sound observed
    have claim : ∀ views : Models profile aarch64,
        ImageClaim.conditionalStack.proposition (aarch64LinuxPolicy.models views) input.project
          program file := fun views =>
      imageClaim derived ok agree views window obs observed
        ⟨_, ready_of_provisioned agree (List.mem_cons_self ..) ready views⟩
    refine ⟨program, sourceProgram_of_frontend read, ?_⟩
    obtain ⟨target, slots, stack, work, tools⟩ := profile
    cases aarch64
    exact ⟨_, rfl, claim⟩
  · cases accepted

/-- **The replay check is sound.** If `replayCheck` accepts the image for the input on a profile,
the input's conditional-stack image-validated binding replays over the image through the verifier's
reference registry, under every evidence reader that accepts what holds. -/
theorem replayCheck_sound {profile : ImageTheorem.Profile} {input : Stages.Input} {file : ByteArray}
    (accepted : replayCheck profile input file = true) {read : Evidence.Digest .evidence → Prop → Prop}
    {d : Evidence.Digest .evidence} (reader : ∀ p : Prop, p → read d p) :
    ImageBindingReplays read nativeReference ConcreteSpec.StageInterface.slice0 input profile file
      (.imageValidated .conditionalStack d) :=
  have ⟨program, source, replays⟩ := replayCheck_replays accepted
  ⟨rfl, program, source, replays, reader _ replays⟩

end Concrete.NativeImage.ImageReplay
