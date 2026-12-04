import ConcreteChecks.KernelRefl
import ConcreteChecks.StageInterfaces.Memory.EntryReentry

open Concrete Concrete.Interfaces Concrete.Contracts ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA StageInterfaceControls.EntryReentry
set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

namespace StageInterfaceControls.MaterializedJump

def headBlock : EarlyMemBlock slice0 :=
  ⟨⟨0⟩, [], [], .jump ⟨⟨1⟩, [⟨u8, .literal uLit⟩]⟩, []⟩

def targetBlock : EarlyMemBlock slice0 :=
  ⟨⟨1⟩, [⟨u8, p⟩], [], .trap .abort origin, []⟩

def input : EarlyMem slice0 profile :=
  { src with
    signatures := [(base.entry, ⟨[], some u8⟩)]
    functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[headBlock, targetBlock]⟩)]
    storage := [(base.entry, [(⟨0⟩, .materialized)])]
    layouts := [(base.entry, [(⟨0⟩, .scalar 1 1)])]
    mutableLocals := [] }

theorem admitted : input.HandoffWF (language := L) := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

def newOutput := Register.candidate input
  ((Register.lowerFunctions input.storage input.functions).toOption.get (by decide +kernel))

theorem newOutputBuilt : (registry referencePasses).buildSSA.run input = .ok newOutput := by
  kernel_rfl
def atBlock (n : Nat) : S := {s0 with block := ⟨n⟩}
abbrev newView := newOutput.regView (language := L)
abbrev newExec := Interfaces.SSA.Execution (language := L) (lang := low) (profile := profile)
def opened : S := {(atBlock 2) with
  live := [p.logical.root], materialized := [(p.logical.root, rng ⟨0⟩ 1)]
  bytes := ⟨[(⟨0⟩, Mem.candidate ⟨0⟩ 1 1 1)], 1⟩}

def written : S := (newView.metaView.writeValue (language := L) opened p seven).getD opened

theorem begin_param :
    newView.metaView.Begins (language := L) (atBlock 2) p.logical.root opened := by
  with_unfolding_all exact
    ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩

theorem write_param :
    newView.metaView.Writes (language := L) opened p seven written := by
  with_unfolding_all
    refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
      fun _ => .inr ⟨_, [(0, [.init 7 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
    intro off bytes present
    cases List.mem_singleton.mp present
    exact ⟨by decide, by decide, rfl⟩

def finalState : S := {written with block := ⟨1⟩, instruction := 0}

theorem final_traps : ∃ status site bytes, newExec.finite newOutput finalState ∧
    newExec.result newOutput finalState (.trapped status .abort site bytes) := by
  refine ⟨_, _, _, ?_, by with_unfolding_all rfl⟩
  refine ⟨atBlock 3, by with_unfolding_all rfl, .cons (b := atBlock 0) ?_
    (.cons (b := atBlock 2) ?_ (.cons (b := written.advance) ?_ (.cons ?_ (.nil _))))⟩
  · with_unfolding_all exact ⟨rfl, ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  · with_unfolding_all exact ⟨rfl, ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩, [], rfl⟩
  · with_unfolding_all exact ⟨rfl, ⟨_, _, rfl, rfl, _, _, _, rfl, rfl, .cons begin_param write_param (.nil _), rfl⟩, [], rfl⟩
  · with_unfolding_all exact ⟨rfl, ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩, newExec.trace newOutput finalState, rfl⟩

private def sourceArrived : S := atBlock 1
private def sourceOpened : S := {opened with block := ⟨1⟩}
private def sourceWritten : S := (input.writeValue (language := L) sourceOpened p seven).getD sourceOpened

theorem source_traps :
    ∃ status site bytes, sem.finite input sourceWritten ∧
      sem.result input sourceWritten (.trapped status .abort site bytes) := by
  refine ⟨_, _, _, ?_, by with_unfolding_all rfl⟩
  have opens : input.Begins (language := L) sourceArrived p.logical.root sourceOpened := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have writes : input.Writes (language := L) sourceOpened p seven sourceWritten := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 7 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes present
      cases List.mem_singleton.mp present
      exact ⟨by decide, by decide, rfl⟩
  refine ⟨atBlock 0, by with_unfolding_all rfl, .cons ?_ (.nil _)⟩
  with_unfolding_all exact ⟨rfl, ⟨_, rfl, rfl, _, _, _, rfl, rfl, rfl, .cons opens writes (.nil _)⟩,
    sem.trace input sourceWritten, rfl⟩
def newBIR := ((registry referencePasses).buildBIR.run newOutput).toOption.get (by with_unfolding_all decide)
abbrev newBIRExec := Interfaces.BIR.Execution (language := L) (lang := low) (profile := profile)
theorem registered_bir_traps :
    ∃ status site bytes, newBIRExec.finite newBIR finalState ∧
      newBIRExec.result newBIR finalState (.trapped status .abort site bytes) := by
  with_unfolding_all exact final_traps

/-- A jump parameter opens its materialized destination before an ordinary
write to that root. This path exercises the lifetime check at the target. -/
private def writesAfterJump : EarlyMem slice0 profile :=
  let target := {targetBlock with body := [⟨origin, .assign p (.literal uLit)⟩]}
  {input with functions := [(base.entry, [(⟨0⟩, u8)], ⟨⟨0⟩, #[headBlock, target]⟩)]}

theorem materialized_jump_opens_for_write :
    Memory.SSALifetimes.check writesAfterJump = true ∧
      ((registry referencePasses).buildSSA.run writesAfterJump).isOk = true := by
  with_unfolding_all exact ⟨rfl, rfl⟩

/-- The registered BIR observes precisely the abort reached by the source jump. -/
theorem registered_bir_matches_source_abort :
    ∃ observation, sem.observes input observation ∧ newBIRExec.observes newBIR observation := by
  obtain ⟨status, site, bytes, sourcePath, sourceResult⟩ := source_traps
  obtain ⟨_, _, _, targetPath, _⟩ := registered_bir_traps
  exact ⟨.trapped status .abort site bytes, ⟨sourceWritten, sourcePath, sourceResult⟩,
    ⟨finalState, targetPath, by with_unfolding_all exact sourceResult⟩⟩

end StageInterfaceControls.MaterializedJump

