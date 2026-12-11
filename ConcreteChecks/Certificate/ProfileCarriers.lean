import ConcreteChecks.Certificate.Profiles
import ConcreteChecks.Certificate.CarriersSubstitution

/-!
# Certificate controls: ProfileCarriers

Controls of `Concrete.Certificate`: profile binding of LLVM pre-link certificates. The registered
checked LLVM runs of `return 20 + 22` and `return 20 + 21` and the unchecked run of the overflow
program at the production profile, and the checked run of `return 20 + 22` at the one-slot
profile, are evaluated in the kernel. The production certificate passes at the shared selection;
BIR carrier and content substitutions are refused; a certificate whose recorded target alone or
slot bound alone changes is refused; and the one-slot certificate passes at its own profile and
is refused when it records the zero-slot profile.

It uses the helpers of `Carriers` only, and imports `CarriersSubstitution` so that its LLVM pair
evaluation (`answerPairLLVM`, about 3.8 GiB peak) and the LCB pair evaluations there never build
at the same time.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Profile binding of pre-link certificates

A pre-link check states the carriers at the profile its certificate records and requires them to
be the selected run's there (`InstanceRunAt`). The run binds each recorded field only as it reads
it: the recorded target selects the run's emitter, so a target that disagrees with the run is
refused; the BIR slot bound is a lower bound the run enforces, so a recorded bound below the
program's frame is refused (the run refuses there) while any bound the frame fits passes with the
same run (the one-slot certificate below); and the run does not read the image stack bound. The
pre-link checks instead require the recorded image stack bound to be the production allowance,
`Driver.productionImageStackBytes` (8 MiB, the OS provisioning), and `registeredLLVMPreLinkChecks`
holds at every native profile recording that allowance. The stack budget is bound with its
enforcement at the image step (`Premises.Slice0LCBImage`, ISS-0157). The witnesses are the LLVM
invocations of `return 20 + 22` at the production profile, at a slot bound of one and at a slot
bound of zero (which the registered target phase refuses, `answerNoSlot`). Each control changes
only the certificate's recorded profile. -/

/-- A target phase that refuses at `profile` leaves the checked route there without carriers. -/
theorem no_carriers_of_refusal {profile : Interfaces.Profile} {input : Stages.Input}
    {admitted : ConcreteSpec.StageInterface.Admitted
      (ConcreteSpec.StageInterface.sliceLanguage ConcreteSpec.StageInterface.slice0)}
    {stage : Driver.TargetStage} {failure : Driver.Failure}
    (source : Driver.sourcePhase input.stageSource = .ok admitted)
    (staged : Driver.stagedAfterAdmission (Driver.production profile) admitted = .error (stage, failure))
    (c : Driver.Carriers ConcreteSpec.StageInterface.slice0 profile) :
    Driver.carriers (Driver.production profile) .checked input.stageSource ≠ .ok c := by
  intro ran
  have front : Driver.front (Driver.production profile) input.stageSource = .ok admitted := by
    unfold Driver.sourcePhase Driver.sourcePhaseOf at source
    change (Driver.front (Driver.production (Driver.productionProfile .lcb .x86_64Linux
      Driver.productionSSAWork)) input.stageSource).mapError _ = _ at source
    rw [Driver.front_production profile (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork)]
    revert source
    cases Driver.front (Driver.production (Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork)) input.stageSource with
    | error _ => intro source; cases source
    | ok _ => intro source; cases source; rfl
  rw [Driver.carriers_checked, front] at ran
  have after : (Driver.afterAdmissionCarriers (Driver.production profile) admitted).map
      Driver.Carriers.output = .ok c.output := by
    change Driver.afterAdmissionCarriers _ admitted = .ok c at ran
    rw [ran]; rfl
  rw [Driver.afterAdmissionCarriers_output, ← Driver.stagedAfterAdmission_mapError, staged] at after
  cases after

/-- The native profile that selects the LLVM production profile at the production SSA budget,
with the test tools. -/
abbrev nativeProduction : Profile :=
  ⟨.x86_64Linux, Driver.productionBIRSlots, Driver.productionImageStackBytes, Driver.productionSSAWork,
    sampleProfile.tools⟩

/-- That profile with a BIR frame-slot bound of zero. -/
private abbrev nativeNoSlot : Profile := { nativeProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
private abbrev nativeOneSlot : Profile := { nativeProduction with maxBIRSlots := 1 }

/-- That profile targeting aarch64 macOS. -/
private abbrev nativeMacos : Profile := { nativeProduction with target := .aarch64Macos }

example : Premises.RegistryLLVMProfile nativeProduction = llvmProduction := rfl
example : Premises.RegistryLLVMProfile nativeNoSlot = llvmNoSlot := rfl
example : Premises.RegistryLLVMProfile nativeOneSlot = llvmOneSlot := rfl

/-- The registered checked LLVM runs of `return 20 + 22` and `return 20 + 21` at the production
profile: both BIR trap tables empty, and kernel-evaluable BIR prefixes of equal size that
differ. -/
theorem answerPairLLVM :
    ∃ a b, Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource = .ok b ∧
      (a.bir.sites.size == 0 && b.bir.sites.size == 0 &&
        (birPrefix a.bir).size == (birPrefix b.bir).size && decide (birPrefix a.bir ≠ birPrefix b.bir)) = true :=
  carriers_of_eval₂ (by decide +kernel)

/-- The registered unchecked LLVM run of the overflow program there: one trap-table entry. -/
private theorem overflowLLVMCarriers :
    ∃ c, Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource = .ok c ∧
      (c.bir.sites.size == 1) = true :=
  carriers_of_eval (by decide +kernel)

/-- The registered checked LLVM run of `return 20 + 22` at the one-slot profile succeeds. -/
private theorem answerOneSlotCarriers :
    ∃ c, Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c ∧
      true = true :=
  carriers_of_eval (test := fun _ => true) (by decide +kernel)

/-- The certificate of the registered answer run at the production profile passes at the shared
selection: the kernel-evaluated run's BIR carrier and its ordered module bytes
(`LLVMInput.bytesAt`) bind to the selected claim and codec. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction,
    SelectedLLVMPreLinkChecks testClaims .checked testContext
    answerInput none (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, testSelection .llvm, rfl,
    registeredLLVMPreLinkChecks nativeProduction answerInput projectMatches_standalone ran⟩

/-- **BIR carrier substitution (LLVM).** The certificate of the registered answer run that records
the BIR digest of the registered overflow run's BIR carrier is refused. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource =
      .ok overflow) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput answer.bir answer.output registeredLLVMBuild with
        bir := testCodec.hash .bir (testClaimCodec.bir overflow.bir) }
      answer.bir answer.output registeredLLVMBuild := by
  intro h
  obtain ⟨a, _, ranA, _, sizesA⟩ := answerPairLLVM
  obtain ⟨o, ranO, sizeO⟩ := overflowLLVMCarriers
  cases carriers_unique ran ranA
  cases carriers_unique ranOverflow ranO
  simp only [Bool.and_eq_true, beq_iff_eq] at sizesA sizeO
  exact trapTableBytes_ne _ _ sizesA.1.1.1 sizeO (congrArg Digest.bytes h.2.2.2.1)

/-- **BIR content substitution (LLVM).** The certificate of the registered answer run that
records the BIR digest of the registered run of `return 20 + 21`, whose trap table is identical
(both empty), is refused, so a BIR encoder that records only the trap table, or only its entry
count, fails this control. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource =
      .ok other) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput answer.bir answer.output registeredLLVMBuild with
        bir := testCodec.hash .bir (testClaimCodec.bir other.bir) }
      answer.bir answer.output registeredLLVMBuild := by
  intro h
  obtain ⟨a, b, ranA, ranB, test⟩ := answerPairLLVM
  cases carriers_unique ran ranA
  cases carriers_unique ranOther ranB
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨_, sizes⟩, differ⟩ := test
  exact bir_ne sizes differ (congrArg Digest.bytes h.2.2.2.1).symm

/-- The LLVM module header for a target, as `LLVMInput.bytesAt` renders it. -/
private def llvmHeader (target : Backend.LCB.Target) : String :=
  let profile : Interfaces.Profile := ⟨.llvm, target, 0, 0, 0⟩
  s!"target datalayout = \"{profile.llvmDataLayout}\"\ntarget triple = \"{profile.llvmTriple}\"\n"

/-- The module bytes at a profile are its target's header followed by the rendered module. -/
private theorem bytesAt_header {profile : Interfaces.Profile} (output : Interfaces.LLVMInput profile)
    (role : Interfaces.LLVMRole) :
    output.bytesAt role = (llvmHeader profile.backendTarget ++
      Backend.LLVM.render (output.moduleAt role).items).toUTF8 := rfl

/-- Byte strings that begin with two strings and agree agree on any common prefix of both. -/
private theorem toUTF8_prefix {s t rest rest' : String} {k : Nat}
    (same : (s ++ rest).toUTF8 = (t ++ rest').toUTF8) (hs : k ≤ s.toUTF8.size) (ht : k ≤ t.toUTF8.size) :
    s.toUTF8.extract 0 k = t.toUTF8.extract 0 k := by
  have prefixes := congrArg (·.extract 0 k) same
  simp only [String.toUTF8_eq_toByteArray, String.toByteArray_append, ByteArray.extract_append] at prefixes
  simp only [String.toUTF8_eq_toByteArray] at hs ht ⊢
  simpa only [Nat.sub_eq_zero_of_le hs, Nat.sub_eq_zero_of_le ht, Nat.zero_sub, ByteArray.extract_same,
    ByteArray.append_empty] using prefixes

/-- Module bytes rendered for x86-64 Linux are never module bytes rendered for aarch64 macOS:
their data layouts differ in the object format (`e-m:e` against `e-m:o`). -/
private theorem bytesAt_x86_ne_macos {p q : Interfaces.Profile} (x86 : p.backendTarget = .x86_64Linux)
    (macos : q.backendTarget = .aarch64Macos) (output : Interfaces.LLVMInput p)
    (output' : Interfaces.LLVMInput q) (role role' : Interfaces.LLVMRole) :
    output.bytesAt role ≠ output'.bytesAt role' := by
  intro same
  rw [bytesAt_header, bytesAt_header, x86, macos] at same
  have prefixes := toUTF8_prefix (k := 26) same (by decide +kernel) (by decide +kernel)
  exact absurd prefixes (by decide +kernel)

/-- Profile only, the target alone: the certificate of a registered LLVM run at the production
profile with only its recorded target changed to aarch64 macOS is refused, for every BIR
carrier and output at the profile it then selects: its module digests are of bytes
rendered for x86-64 Linux. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile nativeProduction)}
    (_ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile nativeProduction))
      .checked input.stageSource = .ok c)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile nativeMacos))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile nativeMacos)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate nativeProduction input c.bir c.output registeredLLVMBuild with
        profile := nativeMacos } bir output registeredLLVMBuild :=
  fun h => bytesAt_x86_ne_macos rfl rfl c.output output .component .component
    (congrArg Digest.bytes h.2.2.2.2.1.1)

/-- Profile only, the slot bound alone: the certificate of the registered answer run at the
production profile with only its recorded slot bound changed to zero is refused for every BIR
carrier and output, because the registered run at the zero-slot profile refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (_ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild with
        profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged run ran

/-- The certificate of the registered one-slot answer run at the one-slot profile passes. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext
    answerInput none (registeredLLVMCertificate nativeOneSlot answerInput c.bir c.output registeredLLVMBuild)
    c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerOneSlotCarriers
  ⟨c, registeredLLVMPreLinkChecks nativeOneSlot answerInput projectMatches_standalone ran⟩

/-- **The one-slot output with a zero-slot certificate.** The certificate of the registered
answer run at the one-slot profile, with its recorded profile the zero-slot profile that the
registered driver refuses, is refused for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot}
    (_ran : Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeOneSlot answerInput c.bir c.output registeredLLVMBuild with
        profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged run ran

end ConcreteChecks.Certificate
