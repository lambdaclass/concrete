import ConcreteChecks.Certificate.Fixtures

/-!
# Controls of the refusal checks (R-0743 step 7d.4)

The controls of `RegistryRefusalChecks` (described in `ConcreteChecks.Certificate.Receipt`). Every refusal
certificate is the producer's (`refusalOf`, through `Evidence.Produce.refusalRecord`) of the test
build at the stage and refusal it is given, or that certificate with one field changed; the stage,
refusal, identity and graph it records are read off the producer's specification
(`refusalOf_spec`). No control takes a digest equation from its caller.
-/

namespace Concrete.Certificate

open ImageTheorem
open ImageTheorem.Sanity
open Concrete.Evidence (Digest DigestDomain Sha256Collision)
open Controls

/-- A refusal certificate of the test build that passes replays the stage and refusal it was
produced for. -/
private theorem replayed_of {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    {produced_against manifest : Option ByteArray} {c : RefusalCertificate}
    (produced : refusalOf input stage refusal produced_against = some c)
    (h : RegistryRefusalChecks testEvidenceReader.evidence testContext input manifest none c) :
    RegistryRefusalAt input manifest none stage refusal := by
  obtain ⟨-, -, -, rfl, rfl, -⟩ := refusalOf_spec produced
  obtain ⟨_, _, _, ⟨_, _, ⟨replayed, _⟩⟩, _⟩ := h
  exact replayed

/-- The stage a refusal certificate of the test build records is the one it was produced for. -/
private theorem refusalOf_stage {input : Stages.Input} {stage : RefusalStage} {refusal : Refusal}
    {manifest : Option ByteArray} {c : RefusalCertificate} (produced : refusalOf input stage refusal manifest = some c) :
    c.stage = stage := by
  obtain ⟨_, _, _, recorded, -⟩ := refusalOf_spec produced
  exact recorded

/-- The project binding of a certificate is that of its recorded stage. -/
private theorem project_at {stage : RefusalStage} {c : RefusalCertificate} (recorded : c.stage = stage)
    {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion}
    (h : c.stage.ProjectMatches manifest identity version) : stage.ProjectMatches manifest identity version :=
  recorded ▸ h

/-- The identity and version a refusal certificate of the test build records are the ones the
manifest it is produced against selects. -/
private theorem identity_of {manifest : Option ByteArray} {identity : Driver.Project.ManifestIdentity}
    {version : ConcreteSpec.Project.LanguageRulesVersion} {work stack : Nat}
    (resolved : ProjectMatches manifest identity version work stack) {input : Stages.Input} {stage : RefusalStage}
    {refusal : Refusal} {c : RefusalCertificate} (produced : refusalOf input stage refusal manifest = some c) :
    c.identity.manifest = identity ∧ c.identity.languageRules = version ∧ c.stage = stage := by
  obtain ⟨_, _, selected, recorded, -⟩ := refusalOf_spec produced
  have same := Option.some.inj (resolved.symm.trans selected)
  exact ⟨(congrArg (·.1) same).symm, (congrArg (·.2.1) same).symm, recorded⟩

/-- **Every refusal `concrete build` makes before the assembly is replayed at a stage that build selects.** For
every refusal of the source limits, and every refusal of `Driver.build` when there is none, on a project, at the effective SSA work limit and image stack budget its
root manifest resolves to (`Driver.Project.resolve`, as the CLI runs it), there is a stage that build selects at which the
refusal replays, and every refusal certificate the producer records for it at that stage, against
that manifest, passes the registered refusal checks against that manifest. That the producer
returns a certificate at all (SHA-256 of the source and of the replayed refusal's encoding is
defined) is not stated here; the closed controls below evaluate it on their inputs. -/
example (input : Stages.Input) (backend : Interfaces.BackendKind) (target : Backend.LCB.Target)
    {manifest : Option ByteArray} {resolution : Driver.Project.Resolution}
    (resolved : Driver.Project.resolve manifest = .ok resolution) {refusal : Refusal}
    (refused : Driver.earlyRefusal input = some refusal ∨ Driver.earlyRefusal input = none ∧
      Driver.build backend target (Driver.ssaWorkOf resolution.settings)
        (Driver.imageStackBytesOf resolution.settings) input.stageSource = .error refusal) :
    ∃ stage, stage.Selects backend target (Driver.ssaWorkOf resolution.settings)
        (Driver.imageStackBytesOf resolution.settings) ∧
      RegistryRefusalAt input manifest none stage refusal ∧
      ∀ c, refusalOf input stage refusal manifest backend target = some c →
      RegistryRefusalChecks testEvidenceReader.evidence testContext input manifest none c := by
  have project : ProjectMatches manifest resolution.identity ConcreteSpec.Project.supportedLanguage
      (Driver.ssaWorkOf resolution.settings) (Driver.imageStackBytesOf resolution.settings) := by
    unfold ProjectMatches manifestSelection
    rw [resolved, ← Driver.Project.resolve_supported resolved]
    rfl
  obtain ⟨stage, selected, replayed⟩ := RegistryRefusalAt.of_build refused
  refine ⟨stage, selected, replayed, fun _ produced => refusalChecksAt input produced replayed ?_⟩
  cases stage with
  | shared => trivial
  | target profile _ | stack profile _ =>
    cases selected
    have selection : manifestSelection manifest = _ := project
    change (manifestSelection manifest).map (·.2.2) = some _
    rw [selection]
    rfl

/-- A refusal certificate the producer records for another refusal than the replayed one at the
same stage is refused. -/
example (input : Stages.Input) {stage : RefusalStage} {refusal other : Refusal}
    (replayed : RegistryRefusalAt input none none stage refusal) (differs : other ≠ refusal) {c : RefusalCertificate}
    (produced : refusalOf input stage other = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none none c := by
  intro h
  have same := replayed_of produced h
  cases stage with
  | shared =>
    change Driver.sourceStage _ = _ at same replayed
    rw [replayed] at same
    exact differs (Except.error.inj same).symm
  | target profile stage =>
    obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed
    obtain ⟨admitted', failure', source', staged', rendered'⟩ := same
    rw [source] at source'; cases source'
    rw [staged] at staged'; cases staged'
    exact differs (rendered'.symm.trans rendered)
  | stack profile digest =>
    exact differs (Option.some.inj (same.2.2.symm.trans replayed.2.2))

/-- The producer's refusal certificate with another schema version is refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) {c : RefusalCertificate}
    (_produced : refusalOf input stage refusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none none
      { c with schemaVersion := Evidence.Records.format + 1 } :=
  fun h => Nat.succ_ne_self _ h.1

/-- The producer's refusal certificate naming another compiler digest than the context's is
refused. -/
example (input : Stages.Input) (stage : RefusalStage) (refusal : Refusal) {c : RefusalCertificate}
    (_produced : refusalOf input stage refusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext input none none
      { c with identity := { c.identity with compiler := Digest.of .compiler "other compiler".toUTF8 } } :=
  fun h => otherCompiler_ne h.2.1.2.2.1

/-! #### Stage and profile binding

The witness is the LLVM invocation whose BIR frame-slot bound is zero: `return 20 + 22` needs one
slot, so the registered target phase at that profile refuses at BIR construction with
`backendResource "LLVM" "BIR slots" 1 0`. Each control keeps that refusal and changes only the
recorded stage or only the recorded profile. -/

/-- At the zero-slot LCB profile it refuses at the same stage, naming the LCB backend. -/
private theorem answerLCBNoSlot :
    ∃ admitted failure, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production lcbNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal lcbNoSlot.backend = .backendResource "LCB" "BIR slots" 1 0 :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- At the LLVM production profile the target phase succeeds. -/
private theorem answerLLVMProduction :
    ∃ admitted output, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmProduction) admitted = .ok output :=
  let ⟨admitted, output, source, ran, _⟩ := Driver.KernelEval.target_ok_of_sparse (assembly := none) (by decide +kernel)
  ⟨admitted, output, source, ran⟩

/-- At the one-slot LLVM profile the target phase succeeds. -/
private theorem answerOneSlot :
    ∃ admitted output, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmOneSlot) admitted = .ok output :=
  let ⟨admitted, output, source, ran, _⟩ := Driver.KernelEval.target_ok_of_sparse (assembly := none) (by decide +kernel)
  ⟨admitted, output, source, ran⟩

/-- The producer's certificate of the zero-slot LLVM invocation's refusal at BIR construction
passes, the certificate evaluated by the kernel. -/
example : ∃ c, refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal = some c ∧
    RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := by
  have evaluated : (refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal).isSome = true := by
    decide +kernel
  obtain ⟨c, produced⟩ := Option.isSome_iff_exists.mp evaluated
  exact ⟨c, produced, refusalChecksAt answerInput produced answerNoSlot rfl⟩

/-- A target-phase replay at a profile where the target phase succeeds fails. -/
private theorem target_ok_not_replayed {profile : Interfaces.Profile} {stage : Driver.TargetStage}
    {refusal : Refusal}
    (ok : ∃ admitted output, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production profile) admitted = .ok output)
    {c : RefusalCertificate} (produced : refusalOf answerInput (.target profile stage) refusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := by
  intro h
  obtain ⟨admitted, _, source, staged, _⟩ := replayed_of produced h
  obtain ⟨admitted', output, source', staged'⟩ := ok
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'

/-- Stage only: the producer's certificate of the same refusal and profile at another target-phase
stage is refused. -/
example (stage : Driver.TargetStage) (other : stage ≠ .birSlots) {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmNoSlot stage) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := by
  intro h
  obtain ⟨admitted, _, source, staged, _⟩ := replayed_of produced h
  obtain ⟨admitted', _, source', staged', _⟩ := answerNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  exact other rfl

/-- Stage only: the producer's certificate of the same refusal at the source phase is refused (the
source phase succeeds). -/
example {c : RefusalCertificate} (produced : refusalOf answerInput .shared slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := by
  intro h
  have replayed := replayed_of produced h
  obtain ⟨_, _, source, _⟩ := answerNoSlot
  change Driver.sourceStage _ = _ at replayed
  rw [source] at replayed; cases replayed

/-- Profile only: the producer's certificate of the same refusal and stage at the LLVM production
profile is refused. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmProduction .birSlots) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c :=
  target_ok_not_replayed answerLLVMProduction produced

/-- Profile only, the resource limit alone: the producer's certificate of the same refusal and stage
at the LLVM profile whose slot bound is one instead of zero is refused. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmOneSlot .birSlots) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c :=
  target_ok_not_replayed answerOneSlot produced

/-- Profile only, the backend alone: the producer's certificate of the same refusal and stage at the
zero-slot LCB profile is refused (that profile's refusal names LCB). -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target lcbNoSlot .birSlots) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := by
  intro h
  obtain ⟨admitted, failure, source, staged, rendered⟩ := replayed_of produced h
  obtain ⟨admitted', failure', source', staged', rendered'⟩ := answerLCBNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  have same := rendered'.symm.trans rendered
  exact absurd same (by decide)

/-! #### Project binding of refusal certificates

The producer's refusal certificate records the manifest identity and version the root manifest it
is produced against selects; a target stage records its profile's limits. Each control
produces the certificate against one manifest and replays it against another, or changes only the
recorded identity or version. -/

/-- The zero-slot LLVM profile at the raised limit, where `return 20 + 22` refuses at BIR
construction with the same refusal. -/
private abbrev llvmRaisedNoSlot : Interfaces.Profile := { llvmRaised with maxBIRSlots := 0 }

private theorem answerRaisedNoSlot :
    ∃ admitted failure, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmRaisedNoSlot) admitted =
        .error (.birSlots, failure) ∧
      failure.toRefusal llvmRaisedNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- The producer's refusal certificate at the raised limit, produced against a manifest that
selects it, passes against it, the certificate evaluated by the kernel. -/
example : ∃ c, refusalOf answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal raisedManifest = some c ∧
    RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput raisedManifest none c := by
  have evaluated :
      (refusalOf answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal raisedManifest).isSome = true := by
    decide +kernel
  obtain ⟨c, produced⟩ := Option.isSome_iff_exists.mp evaluated
  have selected : manifestSelection raisedManifest = _ := raisedManifest_project
  exact ⟨c, produced, refusalChecksAt answerInput produced answerRaisedNoSlot (by
    change (manifestSelection raisedManifest).map (·.2.2) = _; rw [selected]; rfl)⟩

/-- **Recorded limit only (refusal).** That refusal produced in single-file mode is refused there,
although it replays at the recorded profile. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c := fun h =>
  projectMatches_standalone.ne (limit_ne (Nat.ne_of_lt (Nat.lt_succ_self _)))
    (project_at (refusalOf_stage produced) h.2.2.2.2.2)

/-- **Manifest limit only (refusal).** The default-limit refusal produced against the raising
manifest is refused against it. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal raisedManifest = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput raisedManifest none c := fun h =>
  raisedManifest_project.ne (limit_ne (Nat.succ_ne_self _))
    (project_at (refusalOf_stage produced) h.2.2.2.2.2)

/-- **Missing or unsupported pin (refusal).** The refusal certificate that passes against the
raising manifest is refused when that manifest lacks its pin or pins version 0.2, even recording
that manifest's identity. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal raisedManifest = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput unpinnedRaised none
      { c with identity := { c.identity with manifest := recorded unpinnedRaised } } ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput unsupportedRaised none
      { c with identity := { c.identity with manifest := recorded unsupportedRaised } } :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused (project_at (refusalOf_stage produced) h.2.2.2.2.2),
   fun h => ProjectMatches.refused unsupportedRaised_refused
    (project_at (refusalOf_stage produced) h.2.2.2.2.2)⟩

/-- **Recorded version only (refusal).** The zero-slot refusal certificate, which passes in
single-file mode, is refused there once it records version 0.2. -/
example {c : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal = some c) :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none
      { c with identity := { c.identity with languageRules := ⟨0, 2⟩ } } := fun h =>
  absurd (project_at (refusalOf_stage produced) h.2.2.2.2.2) (projectMatches_standalone.ne fun same =>
    (by decide : ConcreteSpec.Project.supportedLanguage ≠ ⟨0, 2⟩) (congrArg (·.2.1) same))

/-- **Manifest bytes only, swaps and tampered digest (target-stage refusal).** The zero-slot refusal
certificate produced against the pin-only manifest passes against it (evaluated by the kernel); for
every such certificate, it is refused against the whitespace-only variant and in single-file mode,
and with its recorded identity replaced by the tampered digest against the pin-only manifest; the
one produced in single-file mode is refused against the pin-only manifest. -/
example : ∃ c, refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal pinnedOnly = some c ∧
    RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly none c := by
  have evaluated : (refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal pinnedOnly).isSome = true := by
    decide +kernel
  obtain ⟨c, produced⟩ := Option.isSome_iff_exists.mp evaluated
  have selected : manifestSelection pinnedOnly = _ := pinnedOnly_project
  exact ⟨c, produced, refusalChecksAt answerInput produced answerNoSlot (by
    change (manifestSelection pinnedOnly).map (·.2.2) = _; rw [selected]; rfl)⟩

example {c c' : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal pinnedOnly = some c)
    (producedAbsent : refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal = some c') :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput spacedOnly none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly none
      { c with identity := { c.identity with manifest := tamperedDigest } } ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput pinnedOnly none c' := by
  obtain ⟨pinned, -, stage⟩ := identity_of pinnedOnly_project produced
  obtain ⟨absent, -, stage'⟩ := identity_of projectMatches_standalone producedAbsent
  refine ⟨fun h => ?_, fun h => ?_, fun h => ?_, fun h => ?_⟩
  · exact absurd (project_at stage h.2.2.2.2.2)
      (spacedOnly_project.ne fun same => pinnedOnly_ne_spaced ((congrArg Prod.fst same).trans pinned).symm)
  · exact absurd (project_at stage h.2.2.2.2.2)
      (projectMatches_standalone.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans pinned).symm)
  · exact absurd (project_at stage h.2.2.2.2.2)
      (pinnedOnly_project.ne fun same => pinnedOnly_ne_tampered (congrArg Prod.fst same))
  · exact absurd (project_at stage' h.2.2.2.2.2)
      (pinnedOnly_project.ne fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans absent))

/-! #### The image stack budget (target-stage refusal)

The profile a target stage records has the project's image stack budget, which the refusal checks bind
through `ProjectMatches`. The certificates at the two budgets below pass against the project they are
produced for and are refused against the other's. -/

/-- The zero-slot LLVM profile at a 4096-byte image stack budget, where `return 20 + 22` refuses at BIR
construction with the same refusal. -/
private abbrev llvmUserStackNoSlot : Interfaces.Profile := { llvmNoSlot with maxImageStackBytes := 4096 }

private theorem answerUserStackNoSlot :
    ∃ admitted failure, Driver.sourceStage answerInput = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmUserStackNoSlot) admitted =
        .error (.birSlots, failure) ∧
      failure.toRefusal llvmUserStackNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- The producer's zero-slot refusal certificate at the custom-stack manifest's 4096-byte budget,
produced against that manifest, passes against it, the certificate evaluated by the kernel. -/
example : ∃ c, refusalOf answerInput (.target llvmUserStackNoSlot .birSlots) slotRefusal customStackManifest = some c ∧
    RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput customStackManifest none c := by
  have evaluated :
      (refusalOf answerInput (.target llvmUserStackNoSlot .birSlots) slotRefusal customStackManifest).isSome = true := by
    decide +kernel
  obtain ⟨c, produced⟩ := Option.isSome_iff_exists.mp evaluated
  have selected : manifestSelection customStackManifest = _ := customStackManifest_project
  exact ⟨c, produced, refusalChecksAt answerInput produced answerUserStackNoSlot (by
    change (manifestSelection customStackManifest).map (·.2.2) = _; rw [selected]; rfl)⟩

/-- **Recorded budget only (refusal).** The zero-slot refusal certificate at the 4096-byte budget is
refused in single-file mode, and the one at the 8 MiB default, produced against the custom-stack
manifest, is refused against it. -/
example {c c' : RefusalCertificate}
    (produced : refusalOf answerInput (.target llvmUserStackNoSlot .birSlots) slotRefusal = some c)
    (producedCustom : refusalOf answerInput (.target llvmNoSlot .birSlots) slotRefusal customStackManifest = some c') :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput none none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext answerInput customStackManifest none c' :=
  ⟨fun h => projectMatches_standalone.ne (stack_ne (by decide : Driver.productionImageStackBytes ≠ 4096))
      (project_at (refusalOf_stage produced) h.2.2.2.2.2),
   fun h => customStackManifest_project.ne (stack_ne (by decide : (4096 : Nat) ≠ Driver.productionImageStackBytes))
      (project_at (refusalOf_stage producedCustom) h.2.2.2.2.2)⟩

/-! A source-phase refusal: the CLI resolves the manifest before the source phase
(`Driver.Project.checkInvocation` in `Main.lean`), so a source-phase refusal certificate is bound
to a manifest the resolver accepts, and its identity, like every other. The refused program uses
an unknown local, refused by the registered source phase, whose refusal the kernel evaluates from
the certified sparse engine (`Driver.KernelEval.source_refusal_of_sparse`). -/

/-- A program the registered source phase refuses. -/
private def unknownLocalInput : Stages.Input :=
  (Stages.Input.load "tests/slice0/unknown.con"
    r#"fn main() -> u8 {
return x;
}
"#.toUTF8).toOption.get (by rfl)

/-- A shared-stage refusal certificate binds only the identity and version its project resolves to. -/
private theorem sharedProjectMatches_ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion} {limit stack : Nat}
    (resolved : ProjectMatches manifest identity version limit stack)
    (differs : (identity, version) ≠ (recordedIdentity, recordedVersion)) :
    ¬ RefusalStage.ProjectMatches manifest recordedIdentity recordedVersion .shared := by
  intro h
  change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = _ at h
  rw [resolved] at h
  exact differs (Option.some.inj h)

/-- The registered source phase refuses the unknown-local program, and the producer records a
certificate of that refusal against the pin-only manifest, both evaluated by the kernel. -/
private theorem unknownLocalProduced : ∃ refusal c, Driver.sourceStage unknownLocalInput = .error refusal ∧
    refusalOf unknownLocalInput .shared refusal pinnedOnly = some c := by
  have evaluated : (match Driver.KernelEval.phasesSparse llvmProduction unknownLocalInput with
      | some (.error refusal) => (refusalOf unknownLocalInput .shared refusal pinnedOnly).isSome
      | _ => false) = true := by decide +kernel
  split at evaluated
  · next refusal source =>
    obtain ⟨c, produced⟩ := Option.isSome_iff_exists.mp evaluated
    exact ⟨refusal, c, Driver.KernelEval.source_refusal_of_sparse source, produced⟩
  · cases evaluated

/-- **Source-phase refusal.** The producer's certificate of the source-phase refusal, produced
against the pin-only manifest, passes against that manifest; it is refused against the
whitespace-only variant, and against that manifest with only its pin removed or changed to 0.2,
even recording that manifest's identity, because the CLI fails at resolving the invocation before
the source phase runs. -/
example : ∃ refusal c, refusalOf unknownLocalInput .shared refusal pinnedOnly = some c ∧
    RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput spacedOnly none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput unpinnedOnly none
      { c with identity := { c.identity with manifest := recorded unpinnedOnly } } ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput unsupportedOnly none
      { c with identity := { c.identity with manifest := recorded unsupportedOnly } } := by
  obtain ⟨refusal, c, source, produced⟩ := unknownLocalProduced
  obtain ⟨pinned, version, stage⟩ := identity_of pinnedOnly_project produced
  refine ⟨refusal, c, produced, refusalChecksAt unknownLocalInput produced source trivial, ?_, ?_, ?_⟩
  · intro h
    exact sharedProjectMatches_ne spacedOnly_project
      (fun same => pinnedOnly_ne_spaced ((congrArg Prod.fst same).trans pinned).symm)
      (project_at stage h.2.2.2.2.2)
  · intro h
    have bound := project_at stage h.2.2.2.2.2
    change (manifestSelection unpinnedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unpinnedOnly_refused] at bound
    cases bound
  · intro h
    have bound := project_at stage h.2.2.2.2.2
    change (manifestSelection unsupportedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unsupportedOnly_refused] at bound
    cases bound

/-- **Tampered digest, project and single-file swaps and recorded version (shared source-phase
refusal).** For every refusal, the producer's certificate of it at the source phase, produced
against the pin-only manifest, is refused against that manifest once its recorded identity is the
tampered digest, and, unchanged, in single-file mode; the one produced in single-file mode is
refused against the pin-only manifest, and once it records version 0.2, in single-file mode. -/
example (refusal : Refusal) {c c' : RefusalCertificate}
    (produced : refusalOf unknownLocalInput .shared refusal pinnedOnly = some c)
    (producedAbsent : refusalOf unknownLocalInput .shared refusal = some c') :
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly none
      { c with identity := { c.identity with manifest := tamperedDigest } } ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput none none c ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput pinnedOnly none c' ∧
    ¬ RegistryRefusalChecks testEvidenceReader.evidence testContext unknownLocalInput none none
      { c' with identity := { c'.identity with languageRules := ⟨0, 2⟩ } } := by
  obtain ⟨pinned, -, stage⟩ := identity_of pinnedOnly_project produced
  obtain ⟨absent, version, stage'⟩ := identity_of projectMatches_standalone producedAbsent
  refine ⟨fun h => ?_, fun h => ?_, fun h => ?_, fun h => ?_⟩
  · exact sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_tampered (congrArg Prod.fst same)) (project_at stage h.2.2.2.2.2)
  · exact sharedProjectMatches_ne projectMatches_standalone
      (fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans pinned).symm) (project_at stage h.2.2.2.2.2)
  · exact sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_absent ((congrArg Prod.fst same).trans absent)) (project_at stage' h.2.2.2.2.2)
  · exact sharedProjectMatches_ne projectMatches_standalone
      (fun same => (by decide : ConcreteSpec.Project.supportedLanguage ≠ ⟨0, 2⟩) (congrArg Prod.snd same))
      (project_at stage' h.2.2.2.2.2)

end Concrete.Certificate
