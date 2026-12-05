import Concrete.Memory.SSARenamingSim.Program
import Concrete.Interfaces.Pipeline

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private theorem buildSSA_resource (profile : Profile) :
    ∃ b, StageFailure.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩ =
        .resource b ∧ b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧
        b.limit = profile.maxSSAWork ∧ b.limit < b.measured :=
  ⟨_, rfl, rfl, rfl, Nat.lt_succ_self _⟩

/-- Validate any registered SSA edge wired to the reference producer. -/
theorem buildSSA_validated {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (hProducer : passes.buildSSA = buildSSA) :
    (registry passes).buildSSA.Validated := by
  constructor
  · intro memory ssa handoff ran
    change passes.buildSSA memory = .ok ssa at ran
    rw [hProducer] at ran
    have facts := buildSSA_static ran
    exact ⟨buildSSA_wf ran, facts.buildsSSAWith (SSARenaming.ssaRenaming_refines handoff ran), facts.mutable⟩
  · intro memory failure _ ran
    change passes.buildSSA memory = .error failure at ran
    rw [hProducer] at ran
    unfold buildSSA at ran
    split at ran
    · unfold buildSSAImage preflightResidualChecks preflightLifetimes at ran
      split at ran
      · split at ran
        · cases lowered : Register.lowerFunctions memory.storage memory.functions with
          | error rule =>
            simp [lowered, Except.mapError, bind, Except.bind] at ran
            cases ran
            exact Or.inr (Or.inl ⟨_, _, rfl⟩)
          | ok functions =>
            simp only [lowered, Except.mapError, bind, Except.bind] at ran
            split at ran
            · cases checked : SSARenamingCheck.checkProducerRenaming memory
                  (Register.candidate memory functions) with
              | ok result => simp [checked, pure, Except.pure] at ran
              | error reason =>
                simp [checked] at ran
                cases ran
                unfold SSARenamingCheck.CheckFailure.toStageFailure
                split
                · exact Or.inl (buildSSA_resource profile)
                · exact Or.inr (Or.inl ⟨_, _, rfl⟩)
            · cases (show Except.error (.validationFailed ⟨``SSA.WF, 1⟩ .program) =
                    Except.error failure from ran)
              exact Or.inr (Or.inl ⟨_, _, rfl⟩)
        · simp [bind, Except.bind] at ran
          cases ran
          exact Or.inr (Or.inl ⟨_, _, rfl⟩)
      · rename_i unsupported
        simp [bind, Except.bind] at ran
        cases ran
        exact Or.inr (Or.inr ⟨rfl, Bool.not_eq_true _ |>.mp unsupported⟩)
    · cases ran
      exact Or.inr (Or.inl ⟨_, _, rfl⟩)

/-- Compose the checked route with validation supplied by the reference SSA producer. -/
theorem pipeline_validated_checked {slice : Slice} {profile : Profile}
    (base : Passes slice profile) :
    let passes : Passes slice profile := { base with buildSSA := buildSSA }
    ∀ (_ : (registry passes).lexer.Validated)
    (_ : (registry passes).parser.Validated)
    (_ : (registry passes).elaborator.Validated)
    (_ : (registry passes).admission.toStage.Validated)
    (_ : (registry passes).lowerCore.Validated)
    (_ : ∀ p ∈ passes.passesAt .mir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).lowerMemory.Validated)
    (_ : ∀ p ∈ passes.passesAt .memory, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : ∀ p ∈ passes.passesAt .ssa, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).buildBIR.Validated)
    (_ : ∀ p ∈ passes.passesAt .bir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).emit.Validated),
    (Registry.pipeline passes .checked).Validated := by
  dsimp only
  intro hLex hParse hElab hAdmit hLowerCore hMirPasses hLowerMemory hMemPasses
    hSsaPasses hBuildBIR hBirPasses hEmit
  exact Registry.pipeline_validated_checked { base with buildSSA := buildSSA } hLex hParse hElab hAdmit hLowerCore
    hMirPasses hLowerMemory hMemPasses (buildSSA_validated { base with buildSSA := buildSSA } rfl)
    hSsaPasses hBuildBIR hBirPasses hEmit

/-- Compose the unchecked route with validation supplied by the reference SSA producer. -/
theorem pipeline_validated_unchecked {slice : Slice} {profile : Profile}
    (base : Passes slice profile) :
    let passes : Passes slice profile := { base with buildSSA := buildSSA }
    ∀ (_ : (registry passes).lexer.Validated)
    (_ : (registry passes).parser.Validated)
    (_ : (registry passes).elaborator.Validated)
    (_ : (registry passes).eligibility.Validated)
    (_ : (registry passes).typing.Validated)
    (_ : (registry passes).lowerUnchecked.Validated)
    (_ : ∀ p ∈ passes.passesAt .mir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).lowerMemory.Validated)
    (_ : ∀ p ∈ passes.passesAt .memory, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : ∀ p ∈ passes.passesAt .ssa, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).buildBIR.Validated)
    (_ : ∀ p ∈ passes.passesAt .bir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).emit.Validated),
    (Registry.pipeline passes .unchecked).Validated := by
  dsimp only
  intro hLex hParse hElab hElig hTyp hLowerUnchecked hMirPasses hLowerMemory hMemPasses
    hSsaPasses hBuildBIR hBirPasses hEmit
  exact Registry.pipeline_validated_unchecked { base with buildSSA := buildSSA } hLex hParse hElab hElig hTyp hLowerUnchecked
    hMirPasses hLowerMemory hMemPasses (buildSSA_validated { base with buildSSA := buildSSA } rfl)
    hSsaPasses hBuildBIR hBirPasses hEmit

end Concrete.Memory.ReferenceSSA
