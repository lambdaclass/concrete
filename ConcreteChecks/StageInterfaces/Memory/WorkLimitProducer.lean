import Concrete.Memory.ReferenceSSA
import ConcreteChecks.StageInterfaces.D5Core

namespace StageInterfaceControls.WorkLimit

open Concrete.Memory Concrete.Interfaces ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA

def spendSSAWork (remaining : Nat) : Except Unit Nat :=
  match remaining with
  | 0 => .error ()
  | n + 1 => .ok n

def spendBlockWork {slice : Slice} (remaining : Nat) (block : EarlyMemBlock slice) :
    Except Unit Nat := do
  let remaining ← spendSSAWork remaining
  block.body.foldlM (fun fuel _ => spendSSAWork fuel) remaining

def spendFunctionWork {slice : Slice} (remaining : Nat) (graph : EarlyMemGraph slice) :
    Except Unit Nat := do
  let remaining ← spendSSAWork remaining
  graph.blocks.foldlM spendBlockWork remaining

/-- Charge one step per stored function, block (including its terminator) and instruction.
Stop at the first attempted step beyond the profile limit, before running the reference producer. -/
def checkBudget {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile) :
    Except StageFailure Unit :=
  match memory.functions.foldlM (fun fuel row => spendFunctionWork fuel row.2.2) profile.maxSSAWork with
  | .ok _ => .ok ()
  | .error _ => .error (.resource
      ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩)

def buildCountingSSA {profile : Profile} (memory : EarlyMem slice0 profile) :
    Except StageFailure (Register.EarlySSA slice0 profile) := do
  checkBudget memory
  ReferenceSSA.buildSSA memory

def countingPasses (profile : Profile) : Passes slice0 profile :=
  { ConcreteChecks.StageInterfaces.D5Core.corePasses slice0 profile with
    buildSSA := buildCountingSSA }

-- Realize the fuel-step equations here so the fixture proofs import their owner.
#guard_msgs (drop info) in #print axioms spendSSAWork.eq_1

end StageInterfaceControls.WorkLimit
