import ConcreteChecks.SSARenaming.Fixtures
import Concrete.Memory.SSARenamingPlacement

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

abbrev State := MemoryRegisters L profile
abbrev memSem := Memory.Execution (language := L) (lang := low) (profile := profile)
abbrev ssaSem := SSA.Execution (language := L) (lang := low) (profile := profile)

abbrev fixturePoint (q : State) (block index : Nat) : State :=
  atPoint q ⟨block⟩ index

theorem emptyJump {m : Mem} {q n : State} {b : BlockId}
    {target : MemoryBlock low} {mode : Bool}
    (found : m.blockAt (language := L) {q with block := b} = some target)
    (params : target.params = []) :
    m.ControlStep q n (.jump ⟨b, []⟩) mode ↔
      mode = false ∧ n = {q with block := b, instruction := 0} := by
  constructor
  · rintro ⟨values, read, block, hread, hblock, _, writes⟩
    change some ([], q) = some (values, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    cases Option.some.inj (hblock.symm.trans found)
    rw [params] at writes
    have h := Memory.ParamOutcome.empty writes
    exact ⟨h.2, h.1⟩
  · rintro ⟨rfl, rfl⟩
    refine ⟨[], q, target, rfl, found, ?_, ?_⟩
    · rw [params]
      rfl
    · rw [params]
      exact .nil _

abbrev byte (n : Int) : EarlyValue := .scalar (.int .u8 n)

end ConcreteChecks.SSARenaming
