import ConcreteChecks.Certificate.ProfileCarriers
import ConcreteChecks.Certificate.Manifest

/-!
# Certificate controls: ManifestReplay

Controls of `Concrete.Certificate`: the manifest identity, language-rules version, SSA work limit
and image stack budget a certificate records, replayed against the project's manifest on the
registered LLVM and LCB pre-link, receipt and refusal paths.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-- The native and LLVM production profiles at the raised limit. -/
private abbrev nativeRaised : Profile := { nativeProduction with maxSSAWork := Driver.productionSSAWork + 1 }
private abbrev llvmRaised : Interfaces.Profile := { llvmProduction with maxSSAWork := Driver.productionSSAWork + 1 }

example : Premises.RegistryLLVMProfile nativeRaised = llvmRaised := rfl

/-- The registered checked LLVM run of `return 20 + 22` at the raised limit succeeds. -/
private theorem answerRaisedCarriers :
    ∃ c, Driver.carriers (Driver.production llvmRaised) .checked answerInput.stageSource = .ok c ∧
      true = true :=
  carriers_of_eval (test := fun _ => true) (by decide +kernel)

/-- At the raised limit, against a manifest that selects it, the certificate passes. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, ran, _⟩ := answerRaisedCarriers
  ⟨c, registeredLLVMPreLinkChecks nativeRaised answerInput raisedManifest_project ran⟩

/-- **Recorded limit only.** The same certificate recording single-file mode's absent manifest,
replayed against single-file mode with the default limit, is refused although both limits admit the
program. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild)
      c.bir c.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1)
    (recordedStack := Driver.productionImageStackBytes) (by decide)
    h.2.2.2.2.2.2.2.2.1

/-- **Manifest limit only.** The certificate of the registered answer run at the production profile,
recording the raising manifest's identity, replayed against the raising manifest is refused,
although that run passes against the default. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput raisedManifest
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded raisedManifest))
      c.bir c.output registeredLLVMBuild :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2.2.2.2.1

/-- **Missing or unsupported pin.** The certificate that passes against the raising manifest is
refused when that manifest lacks its pin or pins version 0.2, even recording that manifest's
identity: the resolver refuses both. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmRaised} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unpinnedRaised
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded unpinnedRaised))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput unsupportedRaised
      (registeredLLVMCertificate nativeRaised answerInput c.bir c.output registeredLLVMBuild
        (recorded unsupportedRaised))
      c.bir c.output registeredLLVMBuild :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2.2.2.2.1⟩

/-- **Recorded version only.** The certificate of the registered answer run at the production
profile, which passes in single-file mode, is refused there once it records version 0.2, although
the program still compiles at the recorded profile. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      { registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild with
        identity := { (registeredLLVMCertificate nativeProduction answerInput c.bir c.output
          registeredLLVMBuild).identity with languageRules := ⟨0, 2⟩ } }
      c.bir c.output registeredLLVMBuild :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork)
    (recordedStack := Driver.productionImageStackBytes) (by decide) h.2.2.2.2.2.2.2.2.1

/-! The identity controls replay the registered answer run's certificate at the production profile
against the pin-only manifest `pinnedOnly`, its copy `spacedOnly` with one space before the line
break, and single-file mode. All three select version 0.1 and the default limit, so only the
recorded manifest identity tells them apart. -/

/-- The pin-only manifest and its whitespace-only variant. -/
private def pinnedOnly : Option ByteArray := pinned ""
private def spacedOnly : Option ByteArray := some "language-rules-version = \"0.1\" \n".toUTF8

private theorem pinnedOnly_project :
    ProjectMatches pinnedOnly (recorded pinnedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)

private theorem spacedOnly_project :
    ProjectMatches spacedOnly (recorded spacedOnly) ConcreteSpec.Project.supportedLanguage
      Driver.productionSSAWork :=
  projectMatches_of (ticks := none) (stack := none) (by cbv) (by decide +kernel)

/-- The pin-only manifest with only its pin changed: removed (the empty manifest), or requesting
the unsupported version 0.2. Read past the pin gate, both would select the default limit, so the
pin gate alone refuses them. -/
private def unpinnedOnly : Option ByteArray := some "".toUTF8
private def unsupportedOnly : Option ByteArray := some "language-rules-version = \"0.2\"\n".toUTF8

private theorem unpinnedOnly_refused : manifestSelection unpinnedOnly = none := by cbv
private theorem unsupportedOnly_refused : manifestSelection unsupportedOnly = none := by cbv

/-- The two manifests' identities differ from each other and from the absent marker. -/
private theorem pinnedOnly_ne_spaced : recorded pinnedOnly ≠ recorded spacedOnly := by decide +kernel
private theorem pinnedOnly_ne_absent : recorded pinnedOnly ≠ .absent := by decide +kernel

/-- The certificate recording the pin-only manifest's identity passes against that manifest. -/
example : ∃ c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction,
    RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  let ⟨c, _, ran, _, _⟩ := answerPairLLVM
  ⟨c, registeredLLVMPreLinkChecks nativeProduction answerInput pinnedOnly_project ran⟩

/-- **Manifest bytes only.** That certificate is refused against the whitespace-only variant, which
selects the same version and limit: a different manifest. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput spacedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild :=
  fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
    h.2.2.2.2.2.2.2.2.1

/-- **Absence only.** It is refused in single-file mode, and the single-file certificate, recording
the absent manifest, is refused against the pin-only manifest: absence is bound. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        (recorded pinnedOnly))
      c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild)
      c.bir c.output registeredLLVMBuild :=
  ⟨fun h => projectMatches_standalone.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm)
    h.2.2.2.2.2.2.2.2.1,
   fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
    h.2.2.2.2.2.2.2.2.1⟩

/-- The zero-slot LLVM profile at the raised limit, where `return 20 + 22` refuses at BIR
construction with the same refusal. -/
private abbrev llvmRaisedNoSlot : Interfaces.Profile := { llvmRaised with maxBIRSlots := 0 }

private theorem answerRaisedNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmRaisedNoSlot) admitted =
        .error (.birSlots, failure) ∧
      failure.toRefusal llvmRaisedNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- A refusal recorded at the raised limit passes against a manifest that selects it. -/
example : RegistryRefusalChecks testCodec testContext answerInput raisedManifest
    (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
      (recorded raisedManifest)) :=
  registeredRefusalChecks answerInput answerRaisedNoSlot ⟨raisedManifest_project, rfl⟩

/-- **Recorded limit only (refusal).** Recording the absent manifest and replayed against
single-file mode it is refused, although the refusal replays at the recorded profile. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal) :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1) (by decide)
    h.2.2.2.2.2.1

/-- **Manifest limit only (refusal).** The default-limit refusal certificate, recording the raising
manifest's identity, replayed against the raising manifest is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput raisedManifest
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded raisedManifest)) :=
  fun h => raisedManifest_project.ne (recordedIdentity := recorded raisedManifest)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork) (fun same => by simp at same) h.2.2.2.2.2.1

/-- **Missing or unsupported pin (refusal).** The refusal certificate that passes against the
raising manifest is refused when that manifest lacks its pin or pins version 0.2. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput unpinnedRaised
      (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unpinnedRaised)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput unsupportedRaised
      (refusalCertificate answerInput (.target llvmRaisedNoSlot .birSlots) slotRefusal
        (recorded unsupportedRaised)) :=
  ⟨fun h => ProjectMatches.refused unpinnedRaised_refused h.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedRaised_refused h.2.2.2.2.2.1⟩

/-- **Recorded version only (refusal).** The zero-slot refusal certificate, which passes in
single-file mode, is refused there once it records version 0.2. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    { refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal with
      identity := { (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal).identity
        with languageRules := ⟨0, 2⟩ } } :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork) (by decide) h.2.2.2.2.2.1

/-- **Manifest bytes only (refusal).** The zero-slot refusal certificate recording the pin-only
manifest's identity passes against it and is refused against its whitespace-only variant. -/
example : RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput spacedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) :=
  ⟨registeredRefusalChecks answerInput answerNoSlot ⟨pinnedOnly_project, rfl⟩,
   fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
    h.2.2.2.2.2.1⟩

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

/-- The registered source phase refuses it. -/
private theorem unknownLocalRefused :
    ∃ refusal, Driver.sourcePhase unknownLocalInput.stageSource = .error refusal := by
  have evaluated : (match Driver.KernelEval.phasesSparse llvmProduction unknownLocalInput.stageSource with
      | some (.error _) => true
      | _ => false) = true := by decide +kernel
  split at evaluated
  · next refusal source => exact ⟨refusal, Driver.KernelEval.source_refusal_of_sparse source⟩
  · cases evaluated

/-- **Source-phase refusal.** Its certificate recording the pin-only manifest passes against that
manifest; it is refused against the whitespace-only variant, and against that manifest with only
its pin removed or changed to 0.2, even recording that manifest's identity, because the CLI fails
at resolving the invocation before the source phase runs. -/
example : ∃ refusal,
    RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput spacedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput unpinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded unpinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput unsupportedOnly
      (refusalCertificate unknownLocalInput .shared refusal (recorded unsupportedOnly)) := by
  obtain ⟨refusal, source⟩ := unknownLocalRefused
  have shared : RefusalStage.ProjectMatches pinnedOnly (recorded pinnedOnly)
      ConcreteSpec.Project.supportedLanguage .shared := by
    change (manifestSelection pinnedOnly).map (fun s => (s.1, s.2.1)) = _
    rw [pinnedOnly_project]; rfl
  refine ⟨refusal, registeredRefusalChecks unknownLocalInput source shared, ?_, ?_, ?_⟩
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection spacedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [spacedOnly_project] at bound
    exact pinnedOnly_ne_spaced (congrArg (·.1) (Option.some.inj bound)).symm
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection unpinnedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unpinnedOnly_refused] at bound
    cases bound
  · intro h
    have bound := h.2.2.2.2.2
    change (manifestSelection unsupportedOnly).map (fun s => (s.1, s.2.1)) = _ at bound
    rw [unsupportedOnly_refused] at bound
    cases bound

/-- A shared-stage refusal certificate binds only the identity and version its project resolves to. -/
private theorem sharedProjectMatches_ne {manifest : Option ByteArray}
    {identity recordedIdentity : Driver.Project.ManifestIdentity}
    {version recordedVersion : ConcreteSpec.Project.LanguageRulesVersion}
    {limit stackLimit : Nat}
    (resolved : ProjectMatches manifest identity version limit stackLimit)
    (differs : (identity, version) ≠ (recordedIdentity, recordedVersion)) :
    ¬ RefusalStage.ProjectMatches manifest recordedIdentity recordedVersion .shared := by
  intro h
  change (manifestSelection manifest).map (fun s => (s.1, s.2.1)) = _ at h
  rw [resolved] at h
  exact differs (Option.some.inj h)

/-! The remaining replay controls of the manifest identity, on every path that records it: the LLVM
pre-link check, the LCB receipt, target-stage refusal and shared source-phase refusal. A certificate
recording a tampered digest in place of the pin-only manifest's is refused against that manifest;
a certificate recording the pin-only manifest is refused in single-file mode and the reverse; and
the shared source-phase refusal certificate is refused once its recorded version alone changes.
Each control changes only the recorded identity or version, so only `ProjectMatches` refutes it. -/

/-- Thirty-two zero bytes recorded in place of the pin-only manifest's digest. -/
private def tamperedDigest : Driver.Project.ManifestIdentity :=
  .present (ByteArray.mk (Array.replicate 32 0))

private theorem pinnedOnly_ne_tampered : recorded pinnedOnly ≠ tamperedDigest := by decide +kernel

/-- **Tampered digest (LLVM).** -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction} :
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput pinnedOnly
      (registeredLLVMCertificate nativeProduction answerInput c.bir c.output registeredLLVMBuild
        tamperedDigest)
      c.bir c.output registeredLLVMBuild :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2.2.2.2.1

/-- **Tampered digest (target-stage refusal).** -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal tamperedDigest) :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
    h.2.2.2.2.2.1

/-- **Tampered digest, project and single-file swaps and recorded version (shared source-phase
refusal).** For every refusal: a certificate recording the tampered digest is refused against the
pin-only manifest; one recording the pin-only manifest is refused in single-file mode; one
recording the absent manifest is refused against the pin-only manifest; and one recording version
0.2 is refused in single-file mode. -/
example (refusal : Refusal) :
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal tamperedDigest) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput none
      (refusalCertificate unknownLocalInput .shared refusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput pinnedOnly
      (refusalCertificate unknownLocalInput .shared refusal) ∧
    ¬ RegistryRefusalChecks testCodec testContext unknownLocalInput none
      { refusalCertificate unknownLocalInput .shared refusal with
        identity := { (refusalCertificate unknownLocalInput .shared refusal).identity
          with languageRules := ⟨0, 2⟩ } } :=
  ⟨fun h => sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same)) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne projectMatches_standalone
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne pinnedOnly_project
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same)) h.2.2.2.2.2,
   fun h => sharedProjectMatches_ne projectMatches_standalone (recordedIdentity := .absent)
      (recordedVersion := ⟨0, 2⟩) (by decide) h.2.2.2.2.2⟩

/-- **Project and single-file swaps (target-stage refusal).** The zero-slot refusal certificate
recording the pin-only manifest is refused in single-file mode, and the one recording the absent
manifest is refused against the pin-only manifest. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal (recorded pinnedOnly)) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput pinnedOnly
      (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal) :=
  ⟨fun h => projectMatches_standalone.ne
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2.1,
   fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
      h.2.2.2.2.2.1⟩

/-- **Tampered digest, whitespace-only substitution and project-to-single-file swap (LCB
receipt).** For every BIR carrier and output, the receipt of a registered answer run whose
certificate records the tampered digest is refused against the pin-only manifest, one recording
the pin-only manifest is refused against its whitespace-only variant and in single-file mode. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := tamperedDigest } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput spacedOnly
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := recorded pinnedOnly } })
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with manifest := recorded pinnedOnly } })
      bir output (registeredBuild c.output assembly) answerImage :=
  ⟨fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_tampered (congrArg (·.1) same))
      h.2.2.2.2.2.2.1,
   fun h => spacedOnly_project.ne (fun same => pinnedOnly_ne_spaced (congrArg (·.1) same).symm)
      h.2.2.2.2.2.2.1,
   fun h => projectMatches_standalone.ne
      (fun same => pinnedOnly_ne_absent (congrArg (·.1) same).symm) h.2.2.2.2.2.2.1⟩

/-- **Tampered `policyMaxStackBytes` only AND `P_image_stack` isolation (LLVM pre-link, LCB
receipt, target-stage refusal).**
1. Changing ONLY the recorded `policyMaxStackBytes` (4096 vs standalone 8 MiB, or vice versa
   against `customStackManifest`, while keeping `profile.maxImageStackBytes = 8 MiB`) is rejected
   on every profile-bearing replay path (Amendment 2026-12-06 item 5).
2. Instantiating `profile.maxImageStackBytes` with the user's `[policy] max-stack-bytes` budget
   (`4096`) — even when `policyMaxStackBytes = 4096` matches `customStackManifest` — is ALSO
   rejected on every profile-bearing replay path, guaranteeing `P_image_stack` (`ImageStackAdequate`)
   is never instantiated with the user's budget (2026-12-09 interim Coordinator Ruling). -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0
      (Premises.RegistryLLVMProfile { nativeProduction with maxImageStackBytes := 4096 })}
    {cDefault : Driver.Carriers ConcreteSpec.StageInterface.slice0 llvmProduction}
    {cLcb : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir4096 : RegistryBIR (Premises.RegistryLCBProfile { sampleProfile with maxImageStackBytes := 4096 }))
    (output4096 : Interfaces.LCBInput
      (Premises.RegistryLCBProfile { sampleProfile with maxImageStackBytes := 4096 })) :
    -- (1) Tampering only `policyMaxStackBytes` is rejected in both directions:
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput none
        (registeredLLVMCertificate nativeProduction
          answerInput cDefault.bir cDefault.output registeredLLVMBuild .absent 4096)
        cDefault.bir cDefault.output registeredLLVMBuild ∧
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput customStackManifest
        (registeredLLVMCertificate nativeProduction
          answerInput cDefault.bir cDefault.output registeredLLVMBuild (recorded customStackManifest))
        cDefault.bir cDefault.output registeredLLVMBuild ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
        (testNoteFormat answerImage) answerInput none
        (withCertificate answerInput cLcb.bir cLcb.output assembly
          ({ · with policyMaxStackBytes := 4096 }))
        cLcb.bir cLcb.output (registeredBuild cLcb.output assembly) answerImage ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput none
        (refusalCertificate answerInput (.target llvmNoSlot .birSlots 4096) slotRefusal) ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput customStackManifest
        (refusalCertificate answerInput
          (.target llvmNoSlot .birSlots) slotRefusal (recorded customStackManifest)) ∧
    -- (2) Instantiating `profile.maxImageStackBytes` with the user's budget (4096) is rejected
    -- even against `customStackManifest` where `policy.max-stack-bytes = 4096`:
    ¬ RegistryLLVMPreLinkChecks (sel := testSelection .llvm) testContext answerInput customStackManifest
        (registeredLLVMCertificate { nativeProduction with maxImageStackBytes := 4096 }
          answerInput c.bir c.output registeredLLVMBuild (recorded customStackManifest) 4096)
        c.bir c.output registeredLLVMBuild ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
        (testNoteFormat answerImage) answerInput customStackManifest
        (withCertificate answerInput cLcb.bir cLcb.output assembly
          ({ · with
            identity := { (registeredCertificate answerInput cLcb.bir cLcb.output
              (registeredBuild cLcb.output assembly)).identity with
              manifest := recorded customStackManifest }
            profile := { sampleProfile with maxImageStackBytes := 4096 }
            policyMaxStackBytes := 4096 }))
        bir4096 output4096 (registeredBuild cLcb.output assembly) answerImage ∧
    ¬ RegistryRefusalChecks testCodec testContext answerInput customStackManifest
        (refusalCertificate answerInput
          (.target { llvmNoSlot with maxImageStackBytes := 4096 } .birSlots 4096)
          slotRefusal (recorded customStackManifest)) :=
  ⟨fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
      (recordedVersion := ConcreteSpec.Project.supportedLanguage)
      (recorded := Driver.productionSSAWork) (recordedStack := 4096) (by decide)
      h.2.2.2.2.2.2.2.2.1,
   fun h => customStackManifest_project.ne (recordedIdentity := recorded customStackManifest)
      (recordedVersion := ConcreteSpec.Project.supportedLanguage)
      (recorded := Driver.productionSSAWork) (recordedStack := Driver.productionImageStackBytes)
      (fun same => by simp [Driver.productionImageStackBytes] at same)
      h.2.2.2.2.2.2.2.2.1,
   fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
      (recordedVersion := ConcreteSpec.Project.supportedLanguage)
      (recorded := Driver.productionSSAWork) (recordedStack := 4096) (by decide)
      h.2.2.2.2.2.2.1,
   fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
      (recordedVersion := ConcreteSpec.Project.supportedLanguage)
      (recorded := Driver.productionSSAWork) (recordedStack := 4096) (by decide)
      h.2.2.2.2.2.1,
   fun h => customStackManifest_project.ne (recordedIdentity := recorded customStackManifest)
      (recordedVersion := ConcreteSpec.Project.supportedLanguage)
      (recorded := Driver.productionSSAWork) (recordedStack := Driver.productionImageStackBytes)
      (fun same => by simp [Driver.productionImageStackBytes] at same)
      h.2.2.2.2.2.1,
   fun h => by
      have hOs : (4096 : Nat) = Driver.productionImageStackBytes := h.2.2.2.2.2.2.2.2.2.2
      simp [Driver.productionImageStackBytes] at hOs,
   fun h => by
      have hOs : (4096 : Nat) = Driver.productionImageStackBytes := h.2.2.2.2.2.2.2.2
      simp [Driver.productionImageStackBytes] at hOs,
   fun h => by
      have hOs : (4096 : Nat) = Driver.productionImageStackBytes := h.2.2.2.2.2.2
      simp [Driver.productionImageStackBytes] at hOs⟩

/-- **Recorded limit only (LCB receipt).** A receipt of a registered answer run whose certificate
records only a raised SSA work limit is refused against single-file mode, for every BIR carrier
and output at the profile it then selects. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile
      { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 }))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile
      { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 })) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        ({ · with profile := { sampleProfile with maxSSAWork := Driver.productionSSAWork + 1 } }))
      bir output (registeredBuild c.output assembly) answerImage :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent)
    (recordedVersion := ConcreteSpec.Project.supportedLanguage)
    (recorded := Driver.productionSSAWork + 1)
    (recordedStack := Driver.productionImageStackBytes) (by decide)
    h.2.2.2.2.2.2.1

/-- **Recorded version only (LCB receipt).** The receipt of a registered answer run, which passes
in single-file mode (`registeredReceiptChecks`), is refused there once its certificate records
version 0.2. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly
        fun cert => { cert with identity := { cert.identity with languageRules := ⟨0, 2⟩ } })
      c.bir c.output (registeredBuild c.output assembly) answerImage :=
  fun h => projectMatches_standalone.ne (recordedIdentity := .absent) (recordedVersion := ⟨0, 2⟩)
    (recorded := Driver.productionSSAWork)
    (recordedStack := Driver.productionImageStackBytes) (by decide) h.2.2.2.2.2.2.1

/-- The receipt of a registered answer run recording the pin-only manifest's identity passes against
that manifest, at the receipt profile's default limit, which that manifest selects. -/
example (input : Stages.Input)
    {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 (Premises.RegistryLCBProfile sampleProfile)}
    (ran : Driver.carriers (Driver.production (Premises.RegistryLCBProfile sampleProfile))
      .checked input.stageSource = .ok c)
    {assembly : String} (assembled : Backend.EmitLCB.assemble c.output = .ok assembly) :
    RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools (testNoteFormat answerImage) input
      pinnedOnly (receiptOf input c.bir c.output assembly (recorded pinnedOnly)) c.bir c.output
      (registeredBuild c.output assembly) answerImage :=
  registeredReceiptChecks input ran assembled pinnedOnly_project

/-- **Missing or unsupported pin (LCB receipt).** That passing receipt, with the manifest changed
only in its pin (removed, or requesting 0.2) and the recorded identity updated to the changed
manifest's, is refused for every BIR carrier and output: the limit and every other recorded field
still agree, and the resolver refuses both manifests at the pin gate. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput unpinnedOnly
      (receiptOf answerInput c.bir c.output assembly (recorded unpinnedOnly))
      bir output (registeredBuild c.output assembly) answerImage ∧
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput unsupportedOnly
      (receiptOf answerInput c.bir c.output assembly (recorded unsupportedOnly))
      bir output (registeredBuild c.output assembly) answerImage :=
  ⟨fun h => ProjectMatches.refused unpinnedOnly_refused h.2.2.2.2.2.2.1,
   fun h => ProjectMatches.refused unsupportedOnly_refused h.2.2.2.2.2.2.1⟩

/-- **Absence only (LCB receipt).** The receipt of a registered answer run, which passes in
single-file mode, is refused against the pin-only manifest, which selects the same version and
limit, for every BIR carrier and output. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample} (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleProfile))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleProfile)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput pinnedOnly
      (receiptOf answerInput c.bir c.output assembly)
      bir output (registeredBuild c.output assembly) answerImage :=
  fun h => pinnedOnly_project.ne (fun same => pinnedOnly_ne_absent (congrArg (·.1) same))
    h.2.2.2.2.2.2.1

/-- The zero-slot LCB profile of the receipt controls. -/
private abbrev sampleNoSlot : Profile := { sampleProfile with maxBIRSlots := 0 }

/-- At the zero-slot LCB profile of the receipt controls the registered target phase refuses
`return 20 + 22` at BIR construction. -/
private theorem answerSampleNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission
        (Driver.production (Premises.RegistryLCBProfile sampleNoSlot)) admitted =
          .error (.birSlots, failure) ∧
      failure.toRefusal .lcb = .backendResource "LCB" "BIR slots" 1 0 :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- Profile only, the slot bound alone (LCB): the receipt of a registered answer run whose
certificate records only a zero slot bound is refused for every BIR carrier and output at the
profile it then selects, because the registered run there refuses. -/
example {c : Driver.Carriers ConcreteSpec.StageInterface.slice0 lcbSample}
    (_ran : Driver.carriers (Driver.production lcbSample) .checked answerInput.stageSource = .ok c)
    (assembly : String)
    (bir : RegistryBIR (Premises.RegistryLCBProfile sampleNoSlot))
    (output : Interfaces.LCBInput (Premises.RegistryLCBProfile sampleNoSlot)) :
    ¬ RegistryReceiptChecks (sel := testSelection .lcb) receiptContext testTools
      (testNoteFormat answerImage) answerInput none
      (withCertificate answerInput c.bir c.output assembly ({ · with profile := sampleNoSlot }))
      bir output (registeredBuild c.output assembly) answerImage := by
  intro h
  obtain ⟨run, ran, _⟩ := h.2.2.2.2.2.1
  obtain ⟨_, _, source, staged, _⟩ := answerSampleNoSlot
  exact no_carriers_of_refusal source staged run ran

end ConcreteChecks.Certificate
