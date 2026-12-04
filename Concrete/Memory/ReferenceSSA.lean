import Concrete.Memory.SSALifetimes
import Concrete.Memory.SSARenamingCheck.Program

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

def residualCheckRefusal : StageFailure :=
  .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩

def preflightResidualChecks {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if memory.SSAResidualChecksSupported then .ok () else .error residualCheckRefusal

theorem preflightResidualChecks_refuses_iff {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    preflightResidualChecks memory = .error residualCheckRefusal ↔
      memory.SSAResidualChecksSupported = false := by
  cases h : memory.SSAResidualChecksSupported <;> simp [preflightResidualChecks, h]

def lifetimeRefusal : StageFailure :=
  .validationFailed ⟨``SSALifetimes.check, 1⟩ .program

def preflightLifetimes {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if SSALifetimes.check memory then .ok () else .error lifetimeRefusal

theorem preflightLifetimes_refuses_iff {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    preflightLifetimes memory = .error lifetimeRefusal ↔ SSALifetimes.check memory = false := by
  cases verdict : SSALifetimes.check memory <;> simp [preflightLifetimes, verdict]

def staticRefusal : StageFailure :=
  .validationFailed ⟨``SSAStaticCheck.checkStatic, 1⟩ .program

/-- Construct and validate the SSA image of a promotion input. -/
def buildSSAImage {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (Register.EarlySSA slice profile) := do
  preflightResidualChecks memory
  preflightLifetimes memory
  let functions ← (Register.lowerFunctions memory.storage memory.functions).mapError fun rule =>
    .validationFailed rule .program
  let ssa := Register.candidate memory functions
  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do
    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)
  let _ ← (SSARenamingCheck.checkRenaming memory ssa (SSARenamingCheck.producerWitness memory)).mapError
    (fun failure => failure.toStageFailure profile)
  return ssa

def promotionRefusal : StageFailure :=
  .validationFailed ⟨``Memory.VirtualRootsCopy, 1⟩ .program

/-- Admit Copy-only promotion before constructing the validated SSA image. -/
def buildSSA {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (Register.EarlySSA slice profile) :=
  if Concrete.Memory.checkVirtualRootsCopy (language := EarlyLang slice) memory then
    buildSSAImage memory
  else .error promotionRefusal

#guard_msgs (drop info) in #print axioms residualCheckRefusal.eq_1
#guard_msgs (drop info) in #print axioms lifetimeRefusal.eq_1
#guard_msgs (drop info) in #print axioms staticRefusal.eq_1
#guard_msgs (drop info) in #print axioms buildSSA.eq_1

end Concrete.Memory.ReferenceSSA
