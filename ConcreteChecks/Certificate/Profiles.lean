import ConcreteChecks.Certificate.Selection

/-!
# Certificate controls: Profiles

Controls of `Concrete.Certificate`: stage and profile binding of refusal certificates. At the LLVM
and LCB profiles whose BIR frame-slot bound is zero the registered target phase refuses
`return 20 + 22` at BIR construction, and at the production and one-slot LLVM profiles it
succeeds, each evaluated in the kernel; each control keeps the refusal and changes only the
recorded stage or only the recorded profile. The profile binding of pre-link certificates is in
`ProfileCarriers`.

Moved from `Concrete.Certificate` (2026-12-10) so that the production module elaborates without
its controls. Statements and proofs are unchanged; the helpers another module of
`ConcreteChecks.Certificate` uses are no longer `private`.
-/

namespace ConcreteChecks.Certificate

open Concrete Concrete.Certificate Concrete.ImageTheorem Concrete.ImageTheorem.Sanity

/-! #### Stage and profile binding

The witness is the LLVM invocation whose BIR frame-slot bound is zero: `return 20 + 22` needs one
slot, so the registered target phase at that profile refuses at BIR construction with
`backendResource "LLVM" "BIR slots" 1 0`. Each control keeps that refusal and changes only the
recorded stage or only the recorded profile. -/

/-- The LLVM production profile of `concrete build --backend llvm` on x86_64 Linux. -/
abbrev llvmProduction : Interfaces.Profile :=
  Driver.productionProfile .llvm .x86_64Linux Driver.productionSSAWork

/-- That profile with a BIR frame-slot bound of zero. -/
abbrev llvmNoSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 0 }

/-- That profile with a BIR frame-slot bound of one. -/
abbrev llvmOneSlot : Interfaces.Profile := { llvmProduction with maxBIRSlots := 1 }

/-- The LCB production profile with a BIR frame-slot bound of zero. -/
private abbrev lcbNoSlot : Interfaces.Profile :=
  { Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork with maxBIRSlots := 0 }

abbrev slotRefusal : Refusal := .backendResource "LLVM" "BIR slots" 1 0

/-- At the zero-slot LLVM profile the registered target phase refuses `return 20 + 22` at BIR
construction with the LLVM slot refusal. -/
theorem answerNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal llvmNoSlot.backend = slotRefusal :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- At the zero-slot LCB profile it refuses at the same stage, naming the LCB backend. -/
private theorem answerLCBNoSlot :
    ∃ admitted failure, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production lcbNoSlot) admitted = .error (.birSlots, failure) ∧
      failure.toRefusal lcbNoSlot.backend = .backendResource "LCB" "BIR slots" 1 0 :=
  Driver.KernelEval.target_refusal_of_sparse (by decide +kernel)

/-- At the LLVM production profile the target phase succeeds. -/
private theorem answerLLVMProduction :
    ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmProduction) admitted = .ok output :=
  Driver.KernelEval.target_ok_of_sparse (by decide +kernel)

/-- At the one-slot LLVM profile the target phase succeeds. -/
private theorem answerOneSlot :
    ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production llvmOneSlot) admitted = .ok output :=
  Driver.KernelEval.target_ok_of_sparse (by decide +kernel)

/-- The certificate of the zero-slot LLVM invocation's refusal at BIR construction passes. -/
example : RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmNoSlot .birSlots) slotRefusal) :=
  registeredRefusalChecks answerInput answerNoSlot ⟨projectMatches_standalone, rfl⟩

/-- A target-phase replay at a profile where the target phase succeeds fails. -/
private theorem target_ok_not_replayed {profile : Interfaces.Profile} {stage : Driver.TargetStage}
    {refusal : Refusal}
    (ok : ∃ admitted output, Driver.sourcePhase answerInput.stageSource = .ok admitted ∧
      Driver.stagedAfterAdmission (Driver.production profile) admitted = .ok output) :
    ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target profile stage) refusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', output, source', staged'⟩ := ok
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'

/-- Stage only: the same refusal and profile recorded at another target-phase stage is refused. -/
example (stage : Driver.TargetStage) (other : stage ≠ .birSlots) :
    ¬ RegistryRefusalChecks testCodec testContext answerInput none
      (refusalCertificate answerInput (.target llvmNoSlot stage) slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, _, source, staged, _⟩, _⟩⟩, _⟩
  obtain ⟨admitted', _, source', staged', _⟩ := answerNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  exact other rfl

/-- Stage only: the same refusal recorded at the source phase is refused (the source phase
succeeds). -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput .shared slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨replayed, _⟩⟩, _⟩
  obtain ⟨_, _, source, _⟩ := answerNoSlot
  change Driver.sourcePhase _ = _ at replayed
  rw [source] at replayed; cases replayed

/-- Profile only: the same refusal and stage recorded at the LLVM production profile is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmProduction .birSlots) slotRefusal) :=
  target_ok_not_replayed answerLLVMProduction

/-- Profile only, the resource limit alone: the same refusal and stage recorded at the LLVM
profile whose slot bound is one instead of zero is refused. -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target llvmOneSlot .birSlots) slotRefusal) :=
  target_ok_not_replayed answerOneSlot

/-- Profile only, the backend alone: the same refusal and stage recorded at the zero-slot LCB
profile is refused (that profile's refusal names LCB). -/
example : ¬ RegistryRefusalChecks testCodec testContext answerInput none
    (refusalCertificate answerInput (.target lcbNoSlot .birSlots) slotRefusal) := by
  rintro ⟨_, _, _, ⟨_, _, ⟨⟨admitted, failure, source, staged, rendered⟩, _⟩⟩, _⟩
  obtain ⟨admitted', failure', source', staged', rendered'⟩ := answerLCBNoSlot
  rw [source] at source'; cases source'
  rw [staged] at staged'; cases staged'
  have same := rendered'.symm.trans rendered
  exact absurd same (by decide)
end ConcreteChecks.Certificate
