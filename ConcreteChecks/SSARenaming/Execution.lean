import ConcreteChecks.SSARenaming.Fixtures
import ConcreteChecks.SSARenaming.FiniteRun
import Concrete.Memory.SSARenamingPlacement

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

abbrev State := MemoryRegisters L profile
abbrev memSem := Memory.Execution (language := L) (lang := low) (profile := profile)
abbrev ssaSem := SSA.Execution (language := L) (lang := low) (profile := profile)

abbrev fixturePoint (q : State) (block index : Nat) : State :=
  atPoint q ⟨block⟩ index

theorem closedTick {s : Output} {q next : State}
    (running : q.resourceExhausted = false) (nextRunning : next.resourceExhausted = false)
    (outcome : ∀ n mode, (s.regView (language := L)).StepOutcome q n mode ↔
      mode = false ∧ n = next) :
    ssaSem.step s q next ∧ (∀ n, ssaSem.step s q n → n = next) := by
  constructor
  · apply SSA.execution_step_iff.mpr
    simp only [RegView.Step, running, nextRunning, Bool.false_eq_true, ite_false]
    exact (outcome next false).mpr ⟨rfl, rfl⟩
  · intro n hn
    have step := SSA.execution_step_iff.mp hn
    unfold RegView.Step at step
    rw [running] at step
    simp only [Bool.false_eq_true, ite_false] at step
    split at step
    · obtain ⟨_, intermediate, mode⟩ := step
      cases ((outcome intermediate true).mp mode).1
    · exact ((outcome n false).mp step).2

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

theorem sourcePath {m : Mem} {last : State} {o : Concrete.Contracts.Observation}
    (path : Steps (memSem.step m) (m.entryState (language := L)) last)
    (result : m.hostedResult last = some o) :
    memSem.finite m last ∧ memSem.result m last o :=
  ⟨⟨_, Memory.execution_initial_iff.mpr rfl, path⟩, Memory.execution_result_iff.mpr result⟩

theorem closedFixture {m : Mem} {s : Output} {p q : State}
    {o : Concrete.Contracts.Observation}
    (source : Steps (memSem.step m) (m.entryState (language := L)) p)
    (sourceResult : m.hostedResult p = some o)
    (target : ClosedRun ssaSem s (s.regView (language := L)).entryState q o)
    (targetResult : (s.regView (language := L)).hostedResult q = some o)
    (effects : q.effects = p.effects) : Refinement m s :=
  target.refines (fun _ => SSA.execution_initial_iff.mp) (sourcePath source sourceResult)
    (fun _ _ a b => Option.some.inj
      ((SSA.execution_result_iff.mp a).symm.trans (SSA.execution_result_iff.mp b)))
    (trace_agree effects (targetResult.trans sourceResult.symm))

abbrev returned (n : UInt8) : Concrete.Contracts.Observation := .returned n ByteArray.empty

abbrev byte (n : Int) : EarlyValue := .scalar (.int .u8 n)

end ConcreteChecks.SSARenaming
