import ConcreteChecks.SealFit.Fixtures

namespace ConcreteChecks.SealFit

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA
open StageInterfaceControls.EntryReentry (referencePasses low L profile)

theorem invalidInputRefusal (input : Mem)
    (fits : ssaWorkCount input ≤ profile.maxSSAWork)
    (unsupported : input.SSAResidualChecksSupported = false) :
    edge.run input = .error residualCheckRefusal ∧ edge.refusal input residualCheckRefusal := by
  have pre := (preflightResidualChecks_refuses_iff input).mpr unsupported
  exact ⟨by change buildSSA input = _; simp [buildSSA, preflightWork_eq, fits, pre, bind, Except.bind]; rfl, .inr (.inr ⟨rfl, unsupported⟩)⟩

theorem lifetimeRefusalAccepted (input : Mem)
    (fits : ssaWorkCount input ≤ profile.maxSSAWork)
    (supported : input.SSAResidualChecksSupported = true) (failed : Concrete.Memory.SSALifetimes.check input = false) :
    edge.run input = .error lifetimeRefusal ∧ edge.refusal input lifetimeRefusal := by
  have pre : preflightResidualChecks input = .ok () := by simp [preflightResidualChecks, supported]
  have lifetimes := (preflightLifetimes_refuses_iff input).mpr failed
  exact ⟨by change buildSSA input = _; simp [buildSSA, preflightWork_eq, fits, pre, lifetimes, bind, Except.bind]; rfl,
    .inr (.inl ⟨⟨``Concrete.Memory.SSALifetimes.check, 1⟩, .program, rfl⟩)⟩

theorem registeredRefuses (input : Mem) (failure : StageFailure)
    (ran : edge.run input = .error failure) : edge.refusal input failure := by
  change buildSSA input = .error failure at ran
  by_cases fits : ssaWorkCount input ≤ profile.maxSSAWork
  · cases supported : input.SSAResidualChecksSupported with
      | false =>
        change edge.run input = .error failure at ran
        rw [(invalidInputRefusal input fits supported).1] at ran
        exact (Except.error.inj ran) ▸ (invalidInputRefusal input fits supported).2
      | true =>
        cases checked : Concrete.Memory.SSALifetimes.check input with
        | false =>
          change edge.run input = .error failure at ran
          rw [(lifetimeRefusalAccepted input fits supported checked).1] at ran
          exact (Except.error.inj ran) ▸ (lifetimeRefusalAccepted input fits supported checked).2
        | true =>
          have pre : preflightResidualChecks input = .ok () := by simp [preflightResidualChecks, supported]
          have lifetimes : preflightLifetimes input = .ok () := by simp [preflightLifetimes, checked]
          unfold buildSSA at ran
          cases lowered : Register.lowerFunctions input.storage input.functions with
          | error rule =>
            simp [preflightWork_eq, fits, pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at ran
            exact .inr (.inl ⟨rule, .program, ran.symm⟩)
          | ok functions =>
            cases formed : Concrete.SSA.checkHandoff (language := L) (Register.candidate input functions) with
            | false =>
              simp [preflightWork_eq, fits, pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw, throwThe] at ran
              change Except.error (StageFailure.validationFailed ⟨`Concrete.Interfaces.SSA.WF, 1⟩ .program) = _ at ran
              exact .inr (.inl ⟨_, .program, (Except.error.inj ran).symm⟩)
            | true =>
              cases adds : Register.checkAdds input (Register.candidate input functions) with
              | false =>
                simp [preflightWork_eq, fits, pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, throw, throwThe] at ran
                change Except.error (StageFailure.validationFailed ⟨`Concrete.Interfaces.ResidualAddsMatch, 1⟩ .program) = _ at ran
                exact .inr (.inl ⟨_, .program, (Except.error.inj ran).symm⟩)
              | true =>
                simp [preflightWork_eq, fits, pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, pure, Except.pure] at ran

  · have exhausted : profile.maxSSAWork < ssaWorkCount input := by omega
    have exactRefusal := (buildSSA_resource_iff input
      ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩).mpr
        ⟨exhausted, rfl⟩
    rw [exactRefusal] at ran
    exact (Except.error.inj ran) ▸ .inl ⟨_, rfl, rfl, rfl, Nat.lt_succ_self _⟩

-- A counted checker may refuse under this exact registered clause.
theorem workRefusal (input : Mem) (used : Nat) (exhausted : profile.maxSSAWork < used) :
    edge.refusal input (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, used, profile.maxSSAWork⟩) :=
  .inl ⟨_, rfl, rfl, rfl, exhausted⟩

-- The premises are the step-5 soundness theorem and the step-6 wiring of
-- acceptance and mutable locals into a successful registered run.
theorem buildSSA_validated
    (checker : Mem → Output → Nat → CheckResult)
    (body : FnId → MemoryBlock low → RenamingWitness EarlyTy low.literal → Prop)
    (sound : CheckMemoryToSSASound (language := L) checker body)
    (accepted : ∀ input output, edge.inputInvariant input → edge.run input = .ok output →
      checker input output profile.maxSSAWork = .ok)
    (refines : ∀ input output, SimStatic (language := L) input output →
      ProgramRenaming input output body → Refinement input output)
    (mutability : ∀ input output, edge.run input = .ok output →
      output.mutableLocals = input.materializedMutableLocals) :
    edge.Validated := by
  constructor
  · intro input output admitted ran
    have wf : edge.outputInvariant output := buildSSA_wf ran
    let ⟨⟨w⟩, adds, origins⟩ := checkMemoryToSSA_sound checker body sound admitted (accepted input output admitted ran)
    exact ⟨wf, registeredSuccess w origins adds (refines input output (staticOf admitted wf) w)
      (mutability input output ran)⟩
  · intro input failure _ ran
    exact registeredRefuses input failure ran

end ConcreteChecks.SealFit
