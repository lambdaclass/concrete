import Concrete.Memory.SSALifetimes
import Concrete.Memory.SSARenamingCheck.Program

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

def residualCheckRefusal : StageFailure :=
  .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩

def preflightResidualChecks {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if memory.SSAResidualChecksSupported then .ok () else .error residualCheckRefusal

def lifetimeRefusal : StageFailure :=
  .validationFailed ⟨``SSALifetimes.check, 1⟩ .program

def preflightLifetimes {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if SSALifetimes.check memory then .ok () else .error lifetimeRefusal

def staticRefusal : StageFailure :=
  .validationFailed ⟨``SSAStaticCheck.checkStatic, 1⟩ .program

/-- Construct and validate the SSA image of a promotion input, with the SSA work its renaming
check left of `profile.maxSSAWork`. -/
def buildSSAImage {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    Except StageFailure (Register.EarlySSA slice profile × Nat) := do
  preflightResidualChecks memory
  preflightLifetimes memory
  let functions ← (Register.lowerFunctions memory.storage memory.functions).mapError fun rule =>
    .validationFailed rule .program
  let ssa := Register.candidate memory functions
  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do
    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)
  let checked ← (SSARenamingCheck.checkProducerRenaming memory ssa rfl).mapError
    (fun failure => failure.toStageFailure profile)
  return (ssa, checked.2)

def promotionRefusal : StageFailure :=
  .validationFailed ⟨``Memory.VirtualRootsCopy, 1⟩ .program

/-- **The registered SSA producer**: admit Copy-only promotion before constructing the validated
SSA image, and hand on the SSA work left of `profile.maxSSAWork` beside it. The registered SSA
passes run from that work (`PassFunctions.buildSSA`). -/
def buildSSAWithWork {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    Except StageFailure (Register.EarlySSA slice profile × Nat) :=
  if Concrete.Memory.checkVirtualRootsCopy (language := EarlyLang slice) memory then
    buildSSAImage memory
  else .error promotionRefusal

/-- The SSA carrier of the registered producer, without the work it left. -/
def buildSSA {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (Register.EarlySSA slice profile) :=
  Prod.fst <$> buildSSAWithWork memory

#guard_msgs (drop info) in #print axioms residualCheckRefusal.eq_1
#guard_msgs (drop info) in #print axioms lifetimeRefusal.eq_1
#guard_msgs (drop info) in #print axioms staticRefusal.eq_1
#guard_msgs (drop info) in #print axioms buildSSAWithWork.eq_1
#guard_msgs (drop info) in #print axioms buildSSA.eq_1

end Concrete.Memory.ReferenceSSA
