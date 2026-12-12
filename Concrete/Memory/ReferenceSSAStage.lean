import Concrete.Memory.SSARenamingSim.Program
import Concrete.Interfaces.Pipeline
import Concrete.Memory.Refinement
import Concrete.Memory.Validate

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private theorem buildSSA_resource (profile : Profile) :
    ∃ b, StageFailure.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩ =
        .resource b ∧ b.rule = ⟨``Profile.maxSSAWork, 1⟩ ∧
        b.limit = profile.maxSSAWork ∧ b.limit < b.measured :=
  ⟨_, rfl, rfl, rfl, Nat.lt_succ_self _⟩

/-- Validate any registered SSA edge wired to the reference producer. -/
theorem buildSSA_validated {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (hProducer : passes.buildSSA = buildSSAWithWork) :
    (registry passes).buildSSA.Validated := by
  constructor
  · rintro memory ⟨ssa, remaining⟩ handoff ran
    change passes.buildSSA memory = .ok (ssa, remaining) at ran
    rw [hProducer] at ran
    have carrier := buildSSA_of_withWork ran
    have facts := buildSSA_static carrier
    exact ⟨⟨buildSSA_wf carrier, buildSSAWithWork_within ran⟩,
      facts.buildsSSAWith (SSARenaming.ssaRenaming_refines handoff carrier), facts.mutable⟩
  · intro memory failure _ ran
    change passes.buildSSA memory = .error failure at ran
    rw [hProducer] at ran
    unfold buildSSAWithWork at ran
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
                  (Register.candidate memory functions) rfl with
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

/-- Full stage soundness (`Stage.Sound`) for the registered SSA edge wired to the reference producer. -/
theorem buildSSA_sound {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (hProducer : passes.buildSSA = buildSSAWithWork) :
    Stage.Sound passes .buildSSA :=
  ⟨buildSSA_validated passes hProducer, fun _ _ _ _ => trivial⟩

/-- The runtime resource obligation for composing the MIR and SSA refinements. -/
def NoMemoryResourceExhaustion {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Prop :=
  ¬ (Memory.Execution (language := sliceLanguage slice)).observes memory .resourceExhausted

/-- Compose the successful registered lowerings when the lowered Memory goes directly
into SSA construction, with no intervening Memory passes. Validation of the
MIR-to-Memory edge supplies the Memory handoff invariant required by the SSA proof. -/
theorem lowerMemory_buildSSA_refines {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (hProducer : passes.buildSSA = buildSSAWithWork)
    (lowerValidated : (registry passes).lowerMemory.Validated)
    {mir memory ssa remaining}
    (mirWF : (registry passes).lowerMemory.inputInvariant mir)
    (lowered : (registry passes).lowerMemory.run mir = .ok memory)
    (built : (registry passes).buildSSA.run memory = .ok (ssa, remaining))
    (bound : NoMemoryResourceExhaustion (slice := slice) memory) :
    BehaviorRefinement
      (MIR.Execution (language := sliceLanguage slice))
      (SSA.Execution (language := sliceLanguage slice))
      (MIR.Execution (language := sliceLanguage slice)).result
      (SSA.Execution (language := sliceLanguage slice)).result mir ssa := by
  obtain ⟨memoryWF, contract, _⟩ := lowerValidated.1 mir memory mirWF lowered
  change passes.buildSSA memory = .ok (ssa, remaining) at built
  rw [hProducer] at built
  exact behaviorTrans (Concrete.Memory.LowersMemory.refines_of_bound contract bound)
    (SSARenaming.ssaRenaming_refines memoryWF (buildSSA_of_withWork built))

/-- The production MIR lowerer supplies its registered validation certificate. -/
theorem lowerMemory_buildSSA_refines_production {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (hLower : passes.lowerMemory = Validate.lowerMemory)
    (hProducer : passes.buildSSA = buildSSAWithWork)
    {mir memory ssa remaining}
    (mirWF : (registry passes).lowerMemory.inputInvariant mir)
    (lowered : (registry passes).lowerMemory.run mir = .ok memory)
    (built : (registry passes).buildSSA.run memory = .ok (ssa, remaining))
    (bound : NoMemoryResourceExhaustion (slice := slice) memory) :
    BehaviorRefinement
      (MIR.Execution (language := sliceLanguage slice))
      (SSA.Execution (language := sliceLanguage slice))
      (MIR.Execution (language := sliceLanguage slice)).result
      (SSA.Execution (language := sliceLanguage slice)).result mir ssa :=
  lowerMemory_buildSSA_refines passes hProducer (Validate.lowerMemory_validated passes hLower)
    mirWF lowered built bound

/-- Compose the checked route with validation supplied by the reference SSA producer. -/
theorem pipeline_validated_checked {slice : Slice} {profile : Profile}
    (base : Passes slice profile) :
    let passes : Passes slice profile := { base with buildSSA := buildSSAWithWork }
    ∀ (_ : (registry passes).lexer.Validated)
    (_ : (registry passes).parser.Validated)
    (_ : (registry passes).elaborator.Validated)
    (_ : (registry passes).admission.toStage.Validated)
    (_ : (registry passes).lowerCore.Validated)
    (_ : ∀ p ∈ passes.passesAt .mir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).lowerMemory.Validated)
    (_ : ∀ p ∈ passes.passesAt .memory, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : ∀ p ∈ passes.passesAt .ssa, MeteredPass.Certified (language := sliceLanguage slice) p)
    (_ : (registry passes).buildBIR.Validated)
    (_ : ∀ p ∈ passes.passesAt .bir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).emit.Validated),
    (Registry.pipeline passes .checked).Validated := by
  dsimp only
  intro hLex hParse hElab hAdmit hLowerCore hMirPasses hLowerMemory hMemPasses
    hSsaPasses hBuildBIR hBirPasses hEmit
  exact Registry.pipeline_validated_checked { base with buildSSA := buildSSAWithWork } hLex hParse hElab hAdmit hLowerCore
    hMirPasses hLowerMemory hMemPasses (buildSSA_validated { base with buildSSA := buildSSAWithWork } rfl)
    hSsaPasses hBuildBIR hBirPasses hEmit

/-- Compose the unchecked route with validation supplied by the reference SSA producer. -/
theorem pipeline_validated_unchecked {slice : Slice} {profile : Profile}
    (base : Passes slice profile) :
    let passes : Passes slice profile := { base with buildSSA := buildSSAWithWork }
    ∀ (_ : (registry passes).lexer.Validated)
    (_ : (registry passes).parser.Validated)
    (_ : (registry passes).elaborator.Validated)
    (_ : (registry passes).eligibility.Validated)
    (_ : (registry passes).typing.Validated)
    (_ : (registry passes).lowerUnchecked.Validated)
    (_ : ∀ p ∈ passes.passesAt .mir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).lowerMemory.Validated)
    (_ : ∀ p ∈ passes.passesAt .memory, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : ∀ p ∈ passes.passesAt .ssa, MeteredPass.Certified (language := sliceLanguage slice) p)
    (_ : (registry passes).buildBIR.Validated)
    (_ : ∀ p ∈ passes.passesAt .bir, (p.toStage (language := sliceLanguage slice)).Validated)
    (_ : (registry passes).emit.Validated),
    (Registry.pipeline passes .unchecked).Validated := by
  dsimp only
  intro hLex hParse hElab hElig hTyp hLowerUnchecked hMirPasses hLowerMemory hMemPasses
    hSsaPasses hBuildBIR hBirPasses hEmit
  exact Registry.pipeline_validated_unchecked { base with buildSSA := buildSSAWithWork } hLex hParse hElab hElig hTyp hLowerUnchecked
    hMirPasses hLowerMemory hMemPasses (buildSSA_validated { base with buildSSA := buildSSAWithWork } rfl)
    hSsaPasses hBuildBIR hBirPasses hEmit

end Concrete.Memory.ReferenceSSA
