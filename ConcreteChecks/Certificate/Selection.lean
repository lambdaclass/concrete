import ConcreteChecks.Certificate.Receipt

/-!
# Certificate controls: Selection

Controls of `Concrete.Certificate`: LLVM pre-link checks of a registered LLVM output and build,
the shared claim and codec selection, and registered refusal certificates.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! LLVM pre-link controls: the certificate of a registered LLVM output and build passes
`RegistryLLVMPreLinkChecks`; changing any one of its four LLVM input digests is refused. -/

/-- A test build of a registered LLVM output: two objects, their ordered link inputs and the
linked image. -/
def registeredLLVMBuild : Premises.RegistryLLVMBuild :=
  ⟨⟨#[1]⟩, ⟨#[2]⟩, [⟨#[1]⟩, ⟨#[2]⟩], answerImage⟩

/-- The pre-link certificate at the native profile `native` of a registered LLVM output and
build: the test certificate with that profile and its tools pinned under the test resolver, the
input's identity, the module digests of the output's exact bytes (`LLVMInput.bytesAt`), the
build's object and link-input digests. -/
def registeredLLVMCertificate (native : ImageTheorem.Profile) {profile : Interfaces.Profile}
    (input : Stages.Input) (bir : RegistryBIR profile) (output : Interfaces.LLVMInput profile)
    (build : Premises.RegistryLLVMBuild) (manifest : Driver.Project.ManifestIdentity := .absent)
    (policyStack : Nat := Driver.productionImageStackBytes) :
    PreLinkCertificate :=
  { testPreLink with
    profile := native
    tools := native.tools.map fun pin => ⟨pin, ⟨pin.tool.toUTF8⟩⟩
    identity := ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
      testCodec.hash .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩
    bir := testCodec.hash .bir (testClaimCodec.bir bir)
    inputs := .llvm ⟨testCodec.hash .llvmModule (output.bytesAt .component),
      testCodec.hash .llvmModule (output.bytesAt .launcher), testEvidence,
      testCodec.hash .objectFile build.componentObject, testCodec.hash .objectFile build.launcherObject⟩
    orderedLinkInputs := build.linkInputs.map (testCodec.hash .linkInput)
    policyMaxStackBytes := policyStack }

open Interfaces in
/-- **Positive LLVM pre-link witness at the registered boundary.** For every native profile whose
`maxImageStackBytes` stays at `Driver.productionImageStackBytes` (8 MiB OS provisioning), every
project manifest that resolves to the recorded identity, version, SSA work limit and
`policyMaxStackBytes`, and every successful registered checked run on the LLVM profile it selects,
the certificate passes the LLVM pre-link checks against the test context. -/
theorem registeredLLVMPreLinkChecks (native : ImageTheorem.Profile) (input : Stages.Input)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {policyStack : Nat}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage
      native.maxSSAWork policyStack)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile native)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile native))
      .checked input.stageSource = .ok c)
    (osStack : native.maxImageStackBytes = Driver.productionImageStackBytes := by rfl) :
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input manifest
      (registeredLLVMCertificate native input c.bir c.output registeredLLVMBuild identity policyStack)
      c.bir c.output registeredLLVMBuild := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, ⟨?_, ?_⟩, rfl, ⟨c, ran, rfl, rfl⟩,
    project, rfl, osStack⟩
  · change List.map _ (List.map _ native.tools) = native.tools
    rw [List.map_map]
    exact List.map_id _
  · intro pin member
    obtain ⟨invocation, _, rfl⟩ := List.mem_map.mp member
    exact ⟨invocation.tool.toUTF8, rfl, rfl⟩

/-! #### Shared claim and codec selection

The certificate's recorded claim and profile select the instance and the codec from the
registration (`Driver.selectClaim`). The checked Slice 0 LLVM claim selects the build's instance and the
test codec; a claim in another format, at another evidence version, for another statement or
key, a profile of the other backend and an unregistered slice are refused at selection, and a
certificate recording such a claim fails the selected checks. -/

-- The registered LLVM claim selects the checked LLVM instance and the registered codec.
example (native : ImageTheorem.Profile) :
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
      (testClaim .llvm) = .ok (testSelection .llvm) := rfl

-- Another format, evidence version, statement or key is refused at selection, by the claim check:
-- the registered claim (the baseline above) is selected at the same key, registry and profile.
example (native : ImageTheorem.Profile) :
    let refused : Except Concrete.Refusal (ClaimSelection (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩) :=
      .error (.internal "the claim, format or evidence version is not the key's registered claim")
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with format := testCodec.version + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with statement := (testClaim .lcb).statement } = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (testClaim .lcb) = refused ∧
    Driver.selectClaim testClaims (checkedKey .llvm) ⟨Premises.RegistryLLVMProfile native, rfl⟩
        (Driver.slice0Claim testCodec.version ⟨ConcreteSpec.StageInterface.slice0, .llvm, .unchecked⟩) =
      refused :=
  ⟨rfl, rfl, rfl, rfl, rfl⟩

-- A profile of the other backend is no full profile of the key's backend; a slice without a
-- registered instance is refused by the instance selection; and a registration whose claim is not
-- in its codec's format is refused by the well-formedness check, at the baseline's key, profile
-- and claim.
example (native : ImageTheorem.Profile) :
    Driver.ProfileFor.select? (checkedKey .llvm).backend (Premises.RegistryLCBProfile native) = none ∧
    Driver.selectClaim testClaims ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩
        ⟨Premises.RegistryLLVMProfile native, rfl⟩
        { testClaim .llvm with key := ⟨⟨⟨1, by decide⟩⟩, .llvm, .checked⟩ } =
      .error (.internal "no registered instance for slice 1") ∧
    Driver.selectClaim { testClaims with format := fun c => c.codec.version + 1 } (checkedKey .llvm)
        ⟨Premises.RegistryLLVMProfile native, rfl⟩ (testClaim .llvm) =
      .error (.internal "the key's registered claim is not of its key and its codec's format") :=
  ⟨rfl, rfl, rfl⟩

open Interfaces in
/-- **Positive LLVM pre-link replay at the shared selection.** The registered certificate's claim
and profile select the build's instance and the registered codec, and pass the checks. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {policyStack : Nat}
    (project : ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage
      native.maxSSAWork policyStack)
    (osStack : native.maxImageStackBytes = Driver.productionImageStackBytes)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLLVMProfile native)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLLVMProfile native))
      .checked input.stageSource = .ok c) :
    SelectedLLVMPreLinkChecks testClaims .checked testContext input manifest
      (registeredLLVMCertificate native input c.bir c.output registeredLLVMBuild identity policyStack)
      c.bir c.output registeredLLVMBuild :=
  ⟨testSelection .llvm, rfl, registeredLLVMPreLinkChecks native input project ran osStack⟩

/-- A certificate recording the registered claim at another evidence version is refused at the
shared selection, whatever its other fields. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ SelectedLLVMPreLinkChecks testClaims .checked testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        claim := { testClaim .llvm with evidenceVersion := Driver.slice0EvidenceVersion + 1 } }
      bir output registeredLLVMBuild := by
  rintro ⟨_, selected, _⟩
  cases selected

/-- At a selection, a certificate recording another claim than the selected one is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        claim := testClaim .lcb }
      bir output registeredLLVMBuild :=
  fun h => by cases h.2.2.2.2.2.2.2.2.2.1

/-- The LLVM pre-link check of the registered certificate with its LLVM inputs changed by `f`. -/
private abbrev llvmChecksWith (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native))
    (f : LLVMInputs → LLVMInputs) : Prop :=
  RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
    { registeredLLVMCertificate native input bir output registeredLLVMBuild with
      inputs := match (registeredLLVMCertificate native input bir output registeredLLVMBuild).inputs with
        | .llvm i => .llvm (f i)
        | other => other }
    bir output registeredLLVMBuild

/-- An LLVM certificate whose BIR digest is not that of the run's BIR carrier is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext input none
      { registeredLLVMCertificate native input bir output registeredLLVMBuild with
        bir := ⟨testClaimCodec.bir bir ++ ⟨#[0]⟩⟩ } bir output registeredLLVMBuild :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.1)

/-- A component-module digest of other bytes than the output's component module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with componentModule := ⟨output.bytesAt .component ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.1)

/-- A launcher-module digest of other bytes than the output's launcher module is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with launcherModule := ⟨output.bytesAt .launcher ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.1)

/-- A component-object digest of other bytes than the build's component object is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with componentObject := ⟨registeredLLVMBuild.componentObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.2.1)

/-- A launcher-object digest of other bytes than the build's launcher object is refused. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native)) :
    ¬ llvmChecksWith native input bir output
      ({ · with launcherObject := ⟨registeredLLVMBuild.launcherObject ++ ⟨#[0]⟩⟩ }) :=
  fun h => append_byte_ne _ (congrArg Digest.bytes h.2.2.2.2.1.2.2.2)

/-- Swapping the two module digests is refused whenever the output's two modules differ. -/
example (native : ImageTheorem.Profile) (input : Stages.Input)
    (bir : RegistryBIR (Premises.RegistryLLVMProfile native))
    (output : Interfaces.LLVMInput (Premises.RegistryLLVMProfile native))
    (differ : output.bytesAt .component ≠ output.bytesAt .launcher) :
    ¬ llvmChecksWith native input bir output
      (fun i => { i with componentModule := i.launcherModule, launcherModule := i.componentModule }) :=
  fun h => differ (congrArg Digest.bytes h.2.2.2.2.1.1).symm

/-- The refusal certificate of `input` refusing with `refusal` at `stage`. -/
def refusalCertificate (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal)
    (manifest : Driver.Project.ManifestIdentity := .absent) : RefusalCertificate :=
  ⟨testCodec.version, ⟨testCodec.hash .source input.source, testCodec.hash .compiler testContext.compiler,
    testCodec.hash .spec testContext.spec, input.path,
      ConcreteSpec.Project.supportedLanguage, manifest⟩, stage, refusal,
    [⟨0, .refusal, .kernelChecked testEvidence, []⟩]⟩

private theorem singleRefusalOrdered :
    OrderedGraph [(⟨0, .refusal, .kernelChecked testEvidence, []⟩ : EvidenceNode)] := by
  refine ⟨by decide, by decide, ?_⟩
  intro node member
  rcases List.mem_singleton.mp member with rfl
  exact ⟨List.nodup_nil, fun _ h => by cases h⟩

/-- **Positive refusal witness at the registered boundary.** A refusal that replays at a stage
and profile, against a project manifest that resolves to a manifest identity, the supported
language-rules version and the stage's SSA work limit, gives a certificate recording them that
passes the registered refusal checks. -/
theorem registeredRefusalChecks (input : Stages.Input) {manifest : Option ByteArray}
    {identity : Driver.Project.ManifestIdentity}
    {stage : RefusalStage} {refusal : Refusal} (replayed : RegistryRefusalAt input stage refusal)
    (project : stage.ProjectMatches manifest identity ConcreteSpec.Project.supportedLanguage) :
    RegistryRefusalChecks testCodec testContext input manifest
      (refusalCertificate input stage refusal identity) := by
  refine ⟨rfl, ⟨rfl, rfl, rfl, rfl⟩, singleRefusalOrdered,
    ⟨testEvidence, ⟨_, List.Mem.head _, rfl, rfl⟩, ⟨replayed, trivial⟩⟩, ?_, project⟩
  intro node member
  rcases List.mem_singleton.mp member with rfl
  rfl


/-- Every refusal of `concrete build` on a project, at the effective SSA work limit and resolved
`[policy] max-stack-bytes` budget its root manifest resolves to (`Driver.Project.resolve`, as the
CLI runs it), has a certificate, recording the manifest identity and version that resolution gives
and a stage that build selects, that passes the registered refusal checks against that manifest. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    {manifest : Option ByteArray} {resolution : Driver.Project.Resolution}
    (resolved : Driver.Project.resolve manifest = .ok resolution) {refusal : Refusal}
    (refused : Driver.build backend target (Driver.ssaWorkOf resolution.settings) input.stageSource =
      .error refusal) :
    ∃ stage, stage.Selects backend target (Driver.ssaWorkOf resolution.settings)
        (Driver.imageStackBytesOf resolution.settings) ∧
      RegistryRefusalChecks testCodec testContext input manifest
        (refusalCertificate input stage refusal resolution.identity) := by
  have project : ProjectMatches manifest resolution.identity ConcreteSpec.Project.supportedLanguage
      (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings) := by
    unfold ProjectMatches manifestSelection
    rw [resolved, ← Driver.Project.resolve_supported resolved]
    rfl
  obtain ⟨stage, selected, replayed⟩ :=
    RegistryRefusalAt.of_build (Driver.imageStackBytesOf resolution.settings) refused
  exact ⟨stage, selected, registeredRefusalChecks input replayed (selected.projectMatches project)⟩

/-- A refusal certificate naming another refusal than the replayed one at the same stage is
refused. -/
example (input : Stages.Input) {stage : RefusalStage} {refusal other : Refusal}
    (replayed : RegistryRefusalAt input stage refusal) (differs : other ≠ refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none (refusalCertificate input stage other) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨same, _⟩⟩, _⟩
  cases stage with
  | shared =>
    change Driver.sourcePhase _ = _ at same replayed
    rw [replayed] at same
    exact differs (Except.error.inj same).symm
  | target profile stage _ =>
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    obtain ⟨admitted', failure', source', staged', rendered'⟩ := same
    rw [source] at source'; cases source'
    rw [staged] at staged'; cases staged'
    exact differs (rendered'.symm.trans rendered)

/-- Another refusal-certificate schema version is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none
      { refusalCertificate input stage refusal with schemaVersion := testCodec.version + 1 } :=
  fun h => Nat.succ_ne_self _ h.1

/-- A refusal certificate naming another compiler digest than the context's is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext input none
      { refusalCertificate input stage refusal with
        identity := { (refusalCertificate input stage refusal).identity with
          compiler := ⟨"other compiler".toUTF8⟩ } } :=
  fun h => (by decide : "other compiler".toUTF8 ≠ "test compiler".toUTF8) (congrArg Digest.bytes h.2.1.2.2.1)

end ConcreteChecks.Certificate
