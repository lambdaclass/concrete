import Concrete.Memory.TransferRollbackControl
import Concrete.Interfaces.Contracts

namespace Concrete.Memory.RegViewTransferRollbackControl

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.TransferRollbackControl

/-- The same checkpoint and destinations, now fetched as one synthetic register transfer. -/
def groupedView : RegView Lowering profile :=
  ⟨program true, [(mir.entry, [(⟨1⟩, [.synthetic (.jumpEdge mir.entry ⟨0⟩ ⟨1⟩)
    (.transfer (params.map (fun p => ⟨p.1, p.2.logical⟩)) edge.arguments)])])]⟩

theorem grouped_exhausting_write :
    ∃ partialState, groupedView.StepOutcome (language := Language) (openByte 2) partialState true ∧
      partialState.bytes ≠ (openByte 2).bytes := by
  obtain ⟨abandoned, outcome, differs⟩ := exhausting_write_path
  have path : (program true).ParamOutcome (language := Language) params [byteValue, wordValue]
      (openByte 2) abandoned true := by
    with_unfolding_all exact jump_outcome true rfl outcome
  refine ⟨abandoned.advance, ?_, differs⟩
  with_unfolding_all exact ⟨_, _, rfl, rfl, _, _, _, rfl, rfl, path, rfl⟩

/-- An exhausting grouped transfer discards the entire physical prefix, including a
write that was possible before the second allocation failed. -/
theorem grouped_transfer_rollback :
    groupedView.Step (language := Language) (openByte 2) {openByte 2 with resourceExhausted := true} ∧
    ∀ next, groupedView.Step (language := Language) (openByte 2) next →
      next.resourceExhausted = true → next = {openByte 2 with resourceExhausted := true} := by
  constructor
  · obtain ⟨abandoned, run, _⟩ := grouped_exhausting_write
    with_unfolding_all exact ⟨rfl, abandoned, run⟩
  · intro next step exhausted
    unfold RegView.Step at step
    have live : (openByte 2).resourceExhausted = false := rfl
    simp only [live, exhausted, Bool.false_eq_true, ↓reduceIte] at step
    exact step.1


private def wordStarted : State := reserved (openByte 1) word.logical.root 2 2 2

private def wordStored : State :=
  ((program false).writeValue (language := Language) wordStarted word wordValue).getD wordStarted

private def bothStored : State :=
  ((program false).writeValue (language := Language) wordStored byte byteValue).getD wordStored

private def deadThenLive : RegView Lowering profile :=
  ⟨program false, [(mir.entry, [(⟨1⟩, [.synthetic (.jumpEdge mir.entry ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u16Ty, word.logical⟩, ⟨u8Ty, byte.logical⟩] edge.arguments.reverse)])])]⟩

/-- One edge transfer can start a dead word and then write an already-live byte.
Both writes commit in the same register step. -/
theorem grouped_dead_then_live :
    word.logical.root ∉ (openByte 1).live ∧ byte.logical.root ∈ (openByte 1).live ∧
      deadThenLive.Step (language := Language) (openByte 1) bothStored.advance ∧
      bothStored.initialized = [byte.logical.root, word.logical.root] := by
  have starts : (program false).Begins (language := Language) (openByte 1) word.logical.root wordStarted := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 2, ⟨2⟩, _, rfl, rfl⟩⟩⟩
  have writeWord : (program false).Writes (language := Language) wordStarted word wordValue wordStored := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 42 none, .init 0 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro offset bytes present
      cases List.mem_singleton.mp present
      exact ⟨by decide, by decide, rfl⟩
  have writeByte : (program false).Writes (language := Language) wordStored byte byteValue bothStored := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 42 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro offset bytes present
      cases List.mem_singleton.mp present
      exact ⟨by decide, by decide, rfl⟩
  refine ⟨by decide +kernel, by decide +kernel, ?_, rfl⟩
  with_unfolding_all exact ⟨_, _, rfl, rfl, _, _, _, rfl, rfl,
    .cons starts writeWord (.cons rfl writeByte (.nil _)), rfl⟩

end Concrete.Memory.RegViewTransferRollbackControl
