import ConcreteChecks.Certificate.Fixtures

/-!
# Controls of the LLVM pre-link checks (R-0743 step 7d.4)

The controls of `RegistryLLVMPreLinkChecks` (described in `ConcreteChecks.Certificate.Receipt`). Every
certificate is the producer's (`llvmCertificateOf`, through `Evidence.Produce.llvmCertificate`) of
the test LLVM build, named by its shape (`llvmShape`, which `llvmCertificateOf_spec` gives every such
certificate), or that certificate with one field changed; no control takes a digest equation from
its caller.
-/

namespace Concrete.Certificate

open ImageTheorem
open ImageTheorem.Sanity
open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Concrete.Evidence.Wire.Canonical (payload payload_injective payload_ne_of)
open Controls

open Interfaces in
/-- **The LLVM pre-link witness, closed.** On the answer program at the production profile the
kernel evaluates the registered checked run and the producer's certificate of it, which passes the
LLVM pre-link checks at the shared selection: the run's BIR carrier and its ordered module bytes
(`LLVMInput.bytesAt`) bind to the selected claim and codec. Nothing is assumed of the run or of a
digest, so `llvmChecksAt` is not vacuous. -/
example : ∃ (run : Run (Premises.RegistryLLVMProfile nativeProduction))
    (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs) (pins : List PinnedInvocation) (stack : Nat),
    run.route = .checked ∧ run.input = answerInput ∧
    llvmCertificateOf nativeProduction run = some (llvmShape nativeProduction run.route id b inputs pins stack) ∧
    SelectedLLVMPreLinkChecks testClaims run.route testContext run.input none
      (llvmShape nativeProduction run.route id b inputs pins stack) run.carriers.bir run.carriers.output
      registeredLLVMBuild := by
  obtain ⟨run, id, b, inputs, pins, stack, route, input, certified⟩ := llvmCertified_of_eval (profile := nativeProduction)
    (route := .checked) (input := answerInput) (manifest := none) (by decide +kernel)
  exact ⟨run, id, b, inputs, pins, stack, route, input, certified, testSelection .llvm run.route,
    by cases run.route <;> rfl, llvmChecksAt nativeProduction run rfl rfl certified⟩

/-! #### Shared claim and codec selection

The certificate's recorded claim and profile select the instance and the codec from the
registration (`Driver.selectClaim`). The checked Slice 0 LLVM claim selects the build's instance and
the registered codec (the carriers' canonical encoding); a claim in another format, at another evidence version, for another statement or
key, a profile of the other backend and an unregistered slice are refused at selection, and a
certificate recording such a claim fails the selected checks. -/

-- The registered LLVM claim selects the checked LLVM instance and the registered codec.
example (native : ImageTheorem.Profile) :
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
      (testClaim .llvm .checked) = .ok (testSelection .llvm .checked) := rfl

-- Another format, evidence version, statement or key is refused at selection, by the claim check:
-- the registered claim (the baseline above) is selected at the same key, registry and profile.
example (native : ImageTheorem.Profile) :
    let refused : Except Concrete.Refusal (ClaimSelection (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩) :=
      .error (.internal "the claim, format or evidence version is not the key's registered claim")
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm .checked with format := Evidence.Records.format + 1 } = refused ∧
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm .checked with evidenceVersion := Driver.slice0EvidenceVersion + 1 } = refused ∧
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm .checked with statement := (testClaim .lcb .checked).statement } = refused ∧
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (testClaim .lcb .checked) = refused ∧
    Driver.selectClaim testClaims (testKey .llvm .checked) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (Driver.slice0Claim Evidence.Records.format ⟨ConcreteSpec.StageInterface.slice0, .llvm, .unchecked⟩) =
      refused :=
  ⟨rfl, rfl, rfl, rfl, rfl⟩

-- A profile of the other backend is no full profile of the key's backend; a slice without a
-- registered instance is refused by the instance selection; and a registration whose claim is not
-- in its codec's format is refused by the well-formedness check, at the baseline's key, profile
-- and claim.
example (native : ImageTheorem.Profile) :
    Driver.ProfileFor.select? (testKey .llvm .checked).backend (Premises.RegistryLCBProfile native) = none ∧
    Driver.selectClaim testClaims ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩
        ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm .checked with key := ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩ } =
      .error (.internal "no registered instance for slice 1") ∧
    Driver.selectClaim { testClaims with format := fun _ => Evidence.Records.format + 1 } (testKey .llvm .checked)
        ⟨Premises.RegistryLLVMProfile native, rfl⟩ (testClaim .llvm .checked) =
      .error (.internal "the key's registered claim is not of its key and its codec's format") :=
  ⟨rfl, rfl, rfl⟩

open Interfaces in
/-- **Positive LLVM pre-link replay at the shared selection.** For every native profile, registered
run and manifest that selects the profile's limit, at a profile whose image stack budget is the
production one, the producer's certificate's claim and profile select the build's instance and the
registered codec, and pass the checks. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {manifest : Option ByteArray} (work : (manifestSelection manifest).map (·.2.2.1) = some native.maxSSAWork)
    (stackFixed : native.maxImageStackBytes = Driver.productionImageStackBytes)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run manifest = some (llvmShape native run.route id b inputs pins stack)) :
    SelectedLLVMPreLinkChecks testClaims run.route testContext run.input manifest
      (llvmShape native run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild :=
  ⟨testSelection .llvm run.route, by cases run.route <;> rfl, llvmChecksAt native run work stackFixed certified⟩

/-- The producer's certificate recording the registered claim at another evidence version is
refused at the shared selection of its run's route, for every registered run. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack)) :
    ¬ SelectedLLVMPreLinkChecks testClaims run.route testContext run.input none
      { llvmShape native run.route id b inputs pins stack with
        claim := { testClaim .llvm run.route with evidenceVersion := Driver.slice0EvidenceVersion + 1 } }
      run.carriers.bir run.carriers.output registeredLLVMBuild := by
  rcases run with ⟨_ | _, input, carriers, ran⟩ <;> rintro ⟨_, selected, _⟩ <;> cases selected

/-- At a selection, the producer's certificate recording another claim than the selected one is
refused. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      { llvmShape native run.route id b inputs pins stack with claim := testClaim .lcb .checked } run.carriers.bir
      run.carriers.output registeredLLVMBuild :=
  fun h => by cases h.2.2.2.2.2.2.2.2.2.1

/-! #### LLVM input digests

Each control records, in the producer's certificate, a digest other than the one the producer
records (any other), which the checks refuse because they recompute the producer's; the swap control
records the producer's digests in each other's place, which passes only if SHA-256 collides. -/

/-- The certificate with its LLVM inputs changed by `f`. -/
private abbrev llvmChange (f : LLVMInputs → LLVMInputs) (c : PreLinkCertificate) : PreLinkCertificate :=
  { c with inputs := match c.inputs with
    | .llvm i => .llvm (f i)
    | other => other }

/-- A certificate that differs from the producer's only in its BIR digest is refused. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack))
    (x : Digest .bir) (other : x ≠ b) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      { llvmShape native run.route id b inputs pins stack with bir := x } run.carriers.bir run.carriers.output registeredLLVMBuild :=
  fun h => other (Option.some.inj (h.2.2.2.1.symm.trans (llvmShape_sha certified).1))

/-- A certificate that differs from the producer's only in its component-module digest is refused. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack))
    (x : Digest .llvmModule) (other : x ≠ inputs.componentModule) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmChange ({ · with componentModule := x }) (llvmShape native run.route id b inputs pins stack)) run.carriers.bir run.carriers.output
      registeredLLVMBuild :=
  fun h => other (Option.some.inj (h.2.2.2.2.1.1.symm.trans (llvmShape_sha certified).2.1))

/-- A certificate that differs from the producer's only in its launcher-module digest is refused. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack))
    (x : Digest .llvmModule) (other : x ≠ inputs.launcherModule) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmChange ({ · with launcherModule := x }) (llvmShape native run.route id b inputs pins stack)) run.carriers.bir run.carriers.output
      registeredLLVMBuild :=
  fun h => other (Option.some.inj (h.2.2.2.2.1.2.1.symm.trans (llvmShape_sha certified).2.2.1))

/-- A certificate that differs from the producer's only in its component-object digest is refused:
the producer records the verifier's digest of the build's component object. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack))
    (x : Digest .objectFile) (other : x ≠ inputs.componentObject) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmChange ({ · with componentObject := x }) (llvmShape native run.route id b inputs pins stack)) run.carriers.bir run.carriers.output
      registeredLLVMBuild := by
  intro h
  obtain ⟨-, -, -, object, -⟩ := llvmShape_sha certified
  have read : Digest.sha .objectFile registeredLLVMBuild.componentObject = some inputs.componentObject := by
    rw [object]; exact (llvmInputs_reads run native.target none).1
  exact other (Option.some.inj (h.2.2.2.2.1.2.2.1.symm.trans read))

/-- A certificate that differs from the producer's only in its launcher-object digest is refused. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack))
    (x : Digest .objectFile) (other : x ≠ inputs.launcherObject) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmChange ({ · with launcherObject := x }) (llvmShape native run.route id b inputs pins stack)) run.carriers.bir run.carriers.output
      registeredLLVMBuild := by
  intro h
  obtain ⟨-, -, -, -, object, -⟩ := llvmShape_sha certified
  have read : Digest.sha .objectFile registeredLLVMBuild.launcherObject = some inputs.launcherObject := by
    rw [object]; exact (llvmInputs_reads run native.target none).2.1
  exact other (Option.some.inj (h.2.2.2.2.1.2.2.2.symm.trans read))

/-- Swapping the producer's two module digests is refused whenever the output's two modules differ,
unless SHA-256 collides: the launcher digest the producer records is then the component module's
too. -/
example (native : ImageTheorem.Profile) (run : Run (Premises.RegistryLLVMProfile native))
    (differ : run.carriers.output.bytesAt .component ≠ run.carriers.output.bytesAt .launcher)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run = some (llvmShape native run.route id b inputs pins stack)) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmChange (fun i => { i with componentModule := i.launcherModule, launcherModule := i.componentModule })
        (llvmShape native run.route id b inputs pins stack)) run.carriers.bir run.carriers.output registeredLLVMBuild →
      Sha256Collision :=
  fun h => Digest.sha_ne differ h.2.2.2.2.1.1 (llvmShape_sha certified).2.2.1

open Evidence.Wire.Canonical (encode) in
/-- The registered checked LLVM runs of `return 20 + 22` and `return 20 + 21` at the production
profile: the first's BIR trap table empty, the two equal, and BIR instruction parts that
differ. -/
private theorem answerPairLLVM :
    ∃ a b, Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok a ∧
      Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource = .ok b ∧
      a.bir.sites.size = 0 ∧ payload a.bir.sites = payload b.bir.sites ∧
      payload a.bir.functions ≠ payload b.bir.functions := by
  obtain ⟨a, b, ranA, ranB, test⟩ := carriers_of_eval₂ (profile := llvmProduction) (route := .checked)
    (route' := .checked) (input := answerInput) (input' := answerOtherInput)
    (test := fun a b => a.bir.sites.size == 0 && decide (encode a.bir.sites = encode b.bir.sites) &&
      decide (encode a.bir.functions ≠ encode b.bir.functions))
    (by decide +kernel)
  simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at test
  obtain ⟨⟨size, sites⟩, functions⟩ := test
  exact ⟨a, b, ranA, ranB, size, payload_eq sites, payload_ne functions⟩

/-- The registered unchecked LLVM run of the overflow program there: one trap-table entry. -/
private theorem overflowLLVMCarriers :
    ∃ c, Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource = .ok c ∧
      (c.bir.sites.size == 1) = true :=
  Driver.KernelEval.carriers_of_test (test := fun c => c.bir.sites.size == 1) (by decide +kernel)

/-- **BIR carrier substitution (LLVM).** The producer's certificate of the registered answer run,
recording the producer's BIR digest of the registered overflow run's BIR carrier, is refused unless
SHA-256 collides. -/
example {answer overflow : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOverflow : Driver.carriers (Driver.production llvmProduction) .unchecked overflowInput.stageSource =
      .ok overflow)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeProduction ⟨.checked, answerInput, answer, ran⟩ =
      some (llvmShape nativeProduction .checked id b inputs pins stack))
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LLVMInputs} {stack' : Nat} {pins' : List PinnedInvocation}
    (certifiedOverflow : llvmCertificateOf nativeProduction ⟨.unchecked, overflowInput, overflow, ranOverflow⟩ =
      some (llvmShape nativeProduction .unchecked id' b' inputs' pins' stack')) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm .checked) testContext answerInput none
      { llvmShape nativeProduction .checked id b inputs pins stack with bir := b' } answer.bir answer.output
        registeredLLVMBuild →
      Sha256Collision := by
  intro h
  obtain ⟨a, _, ranA, _, sizeA, -⟩ := answerPairLLVM
  obtain ⟨o, ranO, sizeO⟩ := overflowLLVMCarriers
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOverflow ranO
  simp only [beq_iff_eq] at sizeO
  exact Digest.sha_ne (payload_ne_of (·.sites) (sites_payload_ne (by simp only; omega)))
    (llvmShape_sha certifiedOverflow).1 h.2.2.2.1

/-- **BIR content substitution (LLVM).** The producer's certificate of the registered answer run,
recording the producer's BIR digest of the registered run of `return 20 + 21`, whose trap table is
identical (both empty), is refused unless SHA-256 collides, so a BIR encoder that records only the
trap table, or only its entry count, fails this control. -/
example {answer other : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok answer)
    (ranOther : Driver.carriers (Driver.production llvmProduction) .checked answerOtherInput.stageSource =
      .ok other)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeProduction ⟨.checked, answerInput, answer, ran⟩ =
      some (llvmShape nativeProduction .checked id b inputs pins stack))
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LLVMInputs} {stack' : Nat} {pins' : List PinnedInvocation}
    (certifiedOther : llvmCertificateOf nativeProduction ⟨.checked, answerOtherInput, other, ranOther⟩ =
      some (llvmShape nativeProduction .checked id' b' inputs' pins' stack')) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm .checked) testContext answerInput none
      { llvmShape nativeProduction .checked id b inputs pins stack with bir := b' } answer.bir answer.output
        registeredLLVMBuild →
      Sha256Collision := by
  intro h
  obtain ⟨a, b, ranA, ranB, -, -, functions⟩ := answerPairLLVM
  obtain rfl := carriers_unique ran ranA
  obtain rfl := carriers_unique ranOther ranB
  exact Digest.sha_ne (payload_ne_of (·.functions) (Ne.symm functions)) (llvmShape_sha certifiedOther).1
    h.2.2.2.1

/-! #### Profile binding of pre-link certificates

A pre-link check states the carriers at the profile its certificate records and requires them to
be the selected run's there (`InstanceRunAt`). That binds each recorded field only as the run
reads it: the recorded target selects the run's emitter, so a target that disagrees with the run
is refused; the BIR slot bound is a lower bound the run enforces, so a recorded bound below the
program's frame is refused (the run refuses there) while any bound the frame fits passes with the
same run (the one-slot certificate below); and the run does not read the image stack bound. The
pre-link checks instead require the recorded image stack bound to be the production allowance,
`Driver.productionImageStackBytes` (8 MiB, the OS provisioning), and `llvmChecksAt` holds at every
native profile recording that allowance. The stack budget is bound with its
enforcement at the image step (`Premises.Slice0LCBImage`, ISS-0157). The witnesses are the LLVM
invocations of `return 20 + 22` at the production profile, at a slot bound of one and at a slot
bound of zero (which the registered target phase refuses, `answerNoSlot`). Each control changes
only the certificate's recorded profile. -/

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

/-- **Profile only, the target alone.** The producer's certificate of an LLVM output at the
production profile, with only its recorded target changed to aarch64 macOS, is refused for every BIR
carrier and output at the profile it then records, unless SHA-256 collides: its module digests are
the producer's, of bytes rendered for x86-64 Linux. -/
example (run : Run (Premises.RegistryLLVMProfile nativeProduction))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf nativeProduction run = some (llvmShape nativeProduction run.route id b inputs pins stack))
    (bir : RegistryBIR (Premises.RegistryLLVMProfile nativeMacos))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile nativeMacos)) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      { llvmShape nativeProduction run.route id b inputs pins stack with profile := nativeMacos } bir output
      registeredLLVMBuild → Sha256Collision :=
  fun h => Digest.sha_ne (bytesAt_x86_ne_macos rfl rfl run.carriers.output output .component .component)
    (llvmShape_sha certified).2.1 h.2.2.2.2.1.1

/-- **Profile only, the slot bound alone.** The producer's certificate of a registered answer run at
the production profile, with only its recorded slot bound changed to zero, is refused for every BIR
carrier and output, because the registered run at the zero-slot profile refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    (ran : Driver.carriers (Driver.production llvmProduction) .checked answerInput.stageSource = .ok c)
    {cert : PreLinkCertificate} (_certified : llvmCertificateOf nativeProduction ⟨.checked, answerInput, c, ran⟩ = some cert)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm .checked) testContext answerInput none
      { cert with profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨other, ranOther, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged other ranOther

/-- The producer's certificate of the registered one-slot answer run at the one-slot profile
passes, run and certificate evaluated by the kernel. -/
example : ∃ (run : Run (Premises.RegistryLLVMProfile nativeOneSlot))
    (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs) (pins : List PinnedInvocation) (stack : Nat),
    run.route = .checked ∧ run.input = answerInput ∧
    llvmCertificateOf nativeOneSlot run = some (llvmShape nativeOneSlot run.route id b inputs pins stack) ∧
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmShape nativeOneSlot run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild := by
  obtain ⟨run, id, b, inputs, pins, stack, route, input, certified⟩ := llvmCertified_of_eval (profile := nativeOneSlot)
    (route := .checked) (input := answerInput) (manifest := none) (by decide +kernel)
  exact ⟨run, id, b, inputs, pins, stack, route, input, certified, llvmChecksAt nativeOneSlot run rfl rfl certified⟩

/-- **The one-slot output with a zero-slot certificate.** The producer's certificate of the
registered answer run at the one-slot profile, with its recorded profile the zero-slot profile that
the registered driver refuses, is refused for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmOneSlot}
    (ran : Driver.carriers (Driver.production llvmOneSlot) .checked answerInput.stageSource = .ok c)
    {cert : PreLinkCertificate} (_certified : llvmCertificateOf nativeOneSlot ⟨.checked, answerInput, c, ran⟩ = some cert)
    (bir : RegistryBIR llvmNoSlot) (output : Interfaces.LLVMInput llvmNoSlot) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm .checked) testContext answerInput none
      { cert with profile := nativeNoSlot } bir output registeredLLVMBuild := by
  intro h
  obtain ⟨other, ranOther, _⟩ := h.2.2.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerNoSlot
  exact no_carriers_of_refusal source staged other ranOther

/-! #### Manifest identity, language-rules version and SSA work limit binding

A certificate records the replayed project's manifest identity (`BuildIdentity.manifest`), its
effective language-rules version (`BuildIdentity.languageRules`) and its SSA work limit
(`Profile.maxSSAWork`), and the replay binds all three to the replayed project's root manifest
through the compiler's own resolver (`ProjectMatches`, `Driver.Project.resolve`). The limit controls
use one tick above the default, which also admits `return 20 + 22`, so each refusal below comes
from the binding alone: at that limit the registered run succeeds and, with a manifest selecting
it, the certificate passes. The version controls change only the recorded version of a
certificate that passes, and the identity controls only the manifest's bytes or their presence.
Each control records the identity of the manifest it is replayed against unless the identity is
what it changes. -/

/-- The identity, version and `[policy] max-stack-bytes` budget the producer's LLVM certificate
records are the ones the manifest it is produced against selects. -/
private theorem selected_identity {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {work policy : Nat}
    (resolved : ProjectMatches manifest identity version work policy) {native : ImageTheorem.Profile}
    {run : Run (Premises.RegistryLLVMProfile native)}
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf native run manifest = some (llvmShape native run.route id b inputs pins stack)) :
    id.manifest = identity ∧ id.languageRules = version ∧ stack = policy := by
  obtain ⟨w, stack', id', b', inputs', pins', -, selected, -, -, -, same⟩ := llvmCertificateOf_spec certified
  simp only [llvmShape, PreLinkCertificate.mk.injEq, BackendInputs.llvm.injEq, true_and] at same
  obtain ⟨rfl, -, -, -, rfl⟩ := same
  have same := Option.some.inj (resolved.symm.trans selected)
  exact ⟨(congrArg (·.1) same).symm, (congrArg (·.2.1) same).symm, (congrArg (·.2.2.2) same).symm⟩

/-- At the raised limit, the producer's certificate produced against a manifest that selects it
passes, run and certificate evaluated by the kernel. -/
example : ∃ (run : Run (Premises.RegistryLLVMProfile nativeRaised))
    (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs) (pins : List PinnedInvocation) (stack : Nat),
    run.route = .checked ∧ run.input = answerInput ∧
    llvmCertificateOf nativeRaised run raisedManifest = some (llvmShape nativeRaised run.route id b inputs pins stack) ∧
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input raisedManifest
      (llvmShape nativeRaised run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild := by
  obtain ⟨run, id, b, inputs, pins, stack, route, input, certified⟩ := llvmCertified_of_eval (profile := nativeRaised)
    (route := .checked) (input := answerInput) (manifest := raisedManifest) (by decide +kernel)
  have selected : manifestSelection raisedManifest = _ := raisedManifest_project
  exact ⟨run, id, b, inputs, pins, stack, route, input, certified,
    llvmChecksAt nativeRaised run (by rw [selected]; rfl) rfl certified⟩

/-- **Recorded limit only.** The producer's certificate of every registered run at the raised limit,
produced in single-file mode, is refused there, with the default limit (the closed witness above
shows the answer program's run there passes against a manifest selecting the raised limit). -/
example (run : Run llvmRaised)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeRaised run = some (llvmShape nativeRaised run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmShape nativeRaised run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (limit_ne (Nat.ne_of_lt (Nat.lt_succ_self _))) h.2.2.2.2.2.2.2.2.1

/-- **Manifest limit only.** The producer's certificate of every registered run at the production
profile, produced against the raising manifest, is refused against it, although that run passes
against the default (`llvmChecksAt`). -/
example (run : Run llvmProduction)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeProduction run raisedManifest = some (llvmShape nativeProduction run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input raisedManifest
      (llvmShape nativeProduction run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild :=
  fun h => raisedManifest_project.ne (limit_ne (Nat.succ_ne_self _)) h.2.2.2.2.2.2.2.2.1

/-- **Missing or unsupported pin.** The producer's certificate that passes against the raising
manifest is refused when that manifest lacks its pin or pins version 0.2, even recording that
manifest's identity: the resolver refuses both. -/
example (run : Run llvmRaised)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeRaised run raisedManifest = some (llvmShape nativeRaised run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input unpinnedRaised
      { llvmShape nativeRaised run.route id b inputs pins stack with identity := { id with manifest := recorded unpinnedRaised } }
      run.carriers.bir run.carriers.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input unsupportedRaised
      { llvmShape nativeRaised run.route id b inputs pins stack with identity := { id with manifest := recorded unsupportedRaised } }
      run.carriers.bir run.carriers.output registeredLLVMBuild :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2.2.2.2.1⟩

/-- **Recorded version only.** The producer's certificate of every registered run at the production
profile, which passes in single-file mode (`llvmChecksAt`), is refused there once it records version
0.2, although the run still exists at the recorded profile. -/
example (run : Run llvmProduction)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeProduction run = some (llvmShape nativeProduction run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      { llvmShape nativeProduction run.route id b inputs pins stack with identity := { id with languageRules := ⟨0, 2⟩ } }
      run.carriers.bir run.carriers.output registeredLLVMBuild :=
  fun h => absurd h.2.2.2.2.2.2.2.2.1 (projectMatches_standalone.ne fun same =>
    (by decide : ConcreteSpec.Project.supportedLanguage ≠ ⟨0, 2⟩) (congrArg (·.2.1) same))

/-! The identity controls produce a registered run's certificate at the production
profile against the pin-only manifest `pinnedOnly` or in single-file mode, and replay it against
`pinnedOnly`, its copy `spacedOnly` with one space before the line break, and single-file mode. All
three select version 0.1 and the default limit, so only the recorded manifest identity tells them
apart. -/

/-- The producer's certificate produced against the pin-only manifest passes against that manifest,
run and certificate evaluated by the kernel. -/
example : ∃ (run : Run (Premises.RegistryLLVMProfile nativeProduction))
    (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs) (pins : List PinnedInvocation) (stack : Nat),
    run.route = .checked ∧ run.input = answerInput ∧
    llvmCertificateOf nativeProduction run pinnedOnly = some (llvmShape nativeProduction run.route id b inputs pins stack) ∧
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input pinnedOnly
      (llvmShape nativeProduction run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild := by
  obtain ⟨run, id, b, inputs, pins, stack, route, input, certified⟩ := llvmCertified_of_eval (profile := nativeProduction)
    (route := .checked) (input := answerInput) (manifest := pinnedOnly) (by decide +kernel)
  have selected : manifestSelection pinnedOnly = _ := pinnedOnly_project
  exact ⟨run, id, b, inputs, pins, stack, route, input, certified,
    llvmChecksAt nativeProduction run (by rw [selected]; rfl) rfl certified⟩

/-- **Manifest bytes only, absence only and tampered digest.** For every registered run, the
producer's certificate produced against the pin-only manifest is refused against the
whitespace-only variant, which selects the same version and limit, and in single-file mode; with its
recorded identity replaced by the tampered digest it is refused against the pin-only manifest; and
the certificate produced in single-file mode is refused against the pin-only manifest: absence is
bound. -/
example (run : Run llvmProduction)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (certified : llvmCertificateOf nativeProduction run pinnedOnly =
      some (llvmShape nativeProduction run.route id b inputs pins stack))
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LLVMInputs} {stack' : Nat} {pins' : List PinnedInvocation}
    (certifiedAbsent : llvmCertificateOf nativeProduction run =
      some (llvmShape nativeProduction run.route id' b' inputs' pins' stack')) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input spacedOnly
      (llvmShape nativeProduction run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      (llvmShape nativeProduction run.route id b inputs pins stack) run.carriers.bir run.carriers.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input pinnedOnly
      { llvmShape nativeProduction run.route id b inputs pins stack with identity := { id with manifest := tamperedDigest } }
      run.carriers.bir run.carriers.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input pinnedOnly
      (llvmShape nativeProduction run.route id' b' inputs' pins' stack') run.carriers.bir run.carriers.output registeredLLVMBuild := by
  have pinned := (selected_identity pinnedOnly_project certified).1
  have absent := (selected_identity projectMatches_standalone certifiedAbsent).1
  refine ⟨fun h => ?_, fun h => ?_, fun h => ?_, fun h => ?_⟩
  · exact absurd h.2.2.2.2.2.2.2.2.1
      (spacedOnly_project.ne fun same => pinnedOnly_ne_spaced ((congrArg Prod.fst same).trans pinned).symm)
  · exact absurd h.2.2.2.2.2.2.2.2.1
      (projectMatches_standalone.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans pinned).symm)
  · exact absurd h.2.2.2.2.2.2.2.2.1
      (pinnedOnly_project.ne fun same => pinnedOnly_ne_tampered (congrArg Prod.fst same))
  · exact absurd h.2.2.2.2.2.2.2.2.1
      (pinnedOnly_project.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans absent))

/-! #### `[policy] max-stack-bytes` budget and the production image stack bound

The producer's certificate records the `[policy] max-stack-bytes` budget the manifest it is produced
against selects (`policyMaxStackBytes`, `llvmCertificateOf_spec`), and the pre-link checks bind it
through `ProjectMatches`; whatever the budget, they require the recorded image stack bound to be the
production allowance, so `P_image_stack` is never instantiated with the user's budget
(docs/decisions.md#amendment-2026-12-06-stack-budget). The positive witness is produced against the
custom-stack manifest (`customStackManifest`, a 4096-byte budget); each negative control changes
only the recorded budget, or only the recorded image stack bound, of a certificate of that form. -/

/-- The production native profile with its image stack bound set to the user's 4096-byte budget. -/
private abbrev nativeUserStack : Profile := { nativeProduction with maxImageStackBytes := 4096 }

/-- The producer's certificate produced against the custom-stack manifest records its 4096-byte
budget and passes against that manifest, run and certificate evaluated by the kernel. -/
example : ∃ (run : Run (Premises.RegistryLLVMProfile nativeProduction))
    (id : BuildIdentity) (b : Digest .bir) (inputs : LLVMInputs) (pins : List PinnedInvocation),
    run.route = .checked ∧ run.input = answerInput ∧
    llvmCertificateOf nativeProduction run customStackManifest =
      some (llvmShape nativeProduction run.route id b inputs pins 4096) ∧
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input customStackManifest
      (llvmShape nativeProduction run.route id b inputs pins 4096) run.carriers.bir run.carriers.output
      registeredLLVMBuild := by
  obtain ⟨run, id, b, inputs, pins, stack, route, input, certified⟩ := llvmCertified_of_eval
    (profile := nativeProduction) (route := .checked) (input := answerInput) (manifest := customStackManifest)
    (by decide +kernel)
  obtain ⟨-, -, rfl⟩ := selected_identity customStackManifest_project certified
  have selected : manifestSelection customStackManifest = _ := customStackManifest_project
  exact ⟨run, id, b, inputs, pins, route, input, certified,
    llvmChecksAt nativeProduction run (by rw [selected]; rfl) rfl certified⟩

/-- **Recorded budget only.** For every registered run, the producer's certificate produced in
single-file mode, with only its recorded budget changed to 4096 bytes, is refused in single-file
mode; the one produced against the custom-stack manifest, with only its recorded budget changed to
the 8 MiB default, is refused against that manifest. -/
example (run : Run llvmProduction)
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeProduction run = some (llvmShape nativeProduction run.route id b inputs pins stack))
    {id' : BuildIdentity} {b' : Digest .bir} {inputs' : LLVMInputs} {stack' : Nat} {pins' : List PinnedInvocation}
    (_certifiedCustom : llvmCertificateOf nativeProduction run customStackManifest =
      some (llvmShape nativeProduction run.route id' b' inputs' pins' stack')) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input none
      { llvmShape nativeProduction run.route id b inputs pins stack with policyMaxStackBytes := 4096 }
      run.carriers.bir run.carriers.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input customStackManifest
      { llvmShape nativeProduction run.route id' b' inputs' pins' stack' with
        policyMaxStackBytes := Driver.productionImageStackBytes }
      run.carriers.bir run.carriers.output registeredLLVMBuild :=
  ⟨fun h => projectMatches_standalone.ne (stack_ne (by decide : Driver.productionImageStackBytes ≠ 4096))
    h.2.2.2.2.2.2.2.2.1,
   fun h => customStackManifest_project.ne (stack_ne (by decide : (4096 : Nat) ≠ Driver.productionImageStackBytes))
    h.2.2.2.2.2.2.2.2.1⟩

/-- **Recorded image stack bound only.** For every registered run at the profile whose image stack
bound is the user's 4096-byte budget, the producer's certificate produced against the custom-stack
manifest is refused against that manifest: the recorded image stack bound is not the production
allowance. -/
example (run : Run (Premises.RegistryLLVMProfile nativeUserStack))
    {id : BuildIdentity} {b : Digest .bir} {inputs : LLVMInputs} {stack : Nat} {pins : List PinnedInvocation}
    (_certified : llvmCertificateOf nativeUserStack run customStackManifest =
      some (llvmShape nativeUserStack run.route id b inputs pins stack)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm run.route) testContext run.input customStackManifest
      (llvmShape nativeUserStack run.route id b inputs pins stack) run.carriers.bir run.carriers.output
      registeredLLVMBuild :=
  fun h => (by decide : (4096 : Nat) ≠ Driver.productionImageStackBytes) h.2.2.2.2.2.2.2.2.2.2

end Concrete.Certificate
