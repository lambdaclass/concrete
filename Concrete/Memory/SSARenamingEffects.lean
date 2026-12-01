import Concrete.Memory.SSARenamingHosted

/-!
# Effects only grow along a step (IR1 spike, unsealed)

A hosted step (`Memory.Execution.step`, and the register view's) needs the trace before the step to
be a prefix of the trace after it. With no result before the step, that trace is the effects, so
the obligation is that a raw step only APPENDS effects. Every primitive keeps the effects (reads,
writes, lifetime starts and ends, parameter writes, transfers, calls, returns, address
preparation, the operation store); only an `.op` appends, its operation's own effects.

- `Memory.instStep_effects`, `Memory.controlStep_effects`, `Memory.step_effects`: over any
  `Memory` (so over the register view's metadata too), for either `startDefinitions`;
- `SpikeRegView.step_effects`: the register view's step (located ops delegate to the metadata's
  instruction step; synthetic loads and transfers keep the effects);
- `Memory.execution_step_of_step`: a raw step from a state with no hosted result is a hosted step.
-/

namespace Concrete.Memory.SSARenamingSpike

open Concrete.Interfaces
open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

section Effects

/-- Reading arguments keeps the effects. -/
theorem readArgs_effects {memory : Memory lang profile}
    {types : List language.operands.Ty} {args : Args (MemoryRead language.operands.Ty lang.literal) types}
    {s s' : MemoryRegisters language profile} {vs : List language.operands.Val}
    (hR : memory.readArgs args s = some (vs, s')) : s'.effects = s.effects := by
  induction args generalizing s vs with
  | nil => cases hR; rfl
  | cons rd rest ih =>
    obtain ⟨⟨_, mid⟩, h1, h2⟩ := Option.bind_eq_some_iff.mp hR
    obtain ⟨⟨_, fin⟩, h3, eq⟩ := Option.bind_eq_some_iff.mp h2
    cases eq
    exact (ih h3).trans (Memory.readValue_frame h1).effects

/-- Preparing addresses keeps the effects. -/
theorem prepareAddresses_effects (s : MemoryRegisters language profile)
    (addrs : List (Sigma (MemoryPlace language.operands.Ty))) :
    (Memory.prepareAddresses s addrs).effects = s.effects := by
  unfold Memory.prepareAddresses
  induction addrs generalizing s with
  | nil => rfl
  | cons a rest ih =>
    simp only [List.foldl_cons]
    refine (ih _).trans ?_
    split <;> rfl

/-- A destination write (a parameter outcome under `startDefinitions`, a plain write otherwise)
keeps the effects. -/
theorem dst_effects {memory : Memory lang profile} {sd : Bool}
    {ty : language.operands.Ty} {dst : MemoryPlace language.operands.Ty ty} {v : language.operands.Val}
    {s s' : MemoryRegisters language profile}
    (hW : if (false || sd) = true then memory.ParamOutcome [⟨ty, dst⟩] [v] s s' false
      else if false = true then False else memory.Writes s dst v s') : s'.effects = s.effects := by
  cases sd with
  | true => simp only [Bool.false_or, ↓reduceIte] at hW; exact ParamOutcome.effects hW
  | false =>
    simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
    exact (Memory.writeValue_layout hW.2.2.1).2.2.2

theorem call_effects {memory : Memory lang profile} {callee : FnId}
    {dst : Option (Sigma (MemoryPlace language.operands.Ty))}
    {args : List (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hC : memory.Call callee dst args s n ex) : n.effects = s.effects := by
  obtain ⟨values, afterRead, graph, entry, hR, _, _, _, hP⟩ := hC
  exact (ParamOutcome.effects hP).trans (readOperands_effects (s1 := afterRead) hR :)

theorem return_effects {memory : Memory lang profile}
    {operand : Option (Sigma (MemoryRead language.operands.Ty lang.literal))}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hRet : memory.Return operand s n ex) : n.effects = s.effects := by
  obtain ⟨caller, rest, values, afterRead, ended, _, hR, hE, _, hP⟩ := hRet
  exact (ParamOutcome.effects hP).trans (hE.frame.2.2.2.2.1.trans (readOperands_effects hR))

/-- **A physical instruction step only appends effects** (`logical = false`, either
`startDefinitions`): every instruction keeps them except an `.op`, which appends its operation's
effects. -/
theorem instStep_effects {memory : Memory lang profile} {sd : Bool}
    {inst : MemoryInst lang} {s n : MemoryRegisters language profile}
    (hS : memory.InstructionStepWith s n false sd inst false) : ∃ l, n.effects = s.effects ++ l := by
  cases inst with
  | bind dst src =>
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, dst_effects hW, (Memory.readValue_frame hR).effects]⟩
  | assign dst src =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨value, afterRead, stored, hR, hW, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, (Memory.writeValue_layout hW.2.2.1).2.2.2,
      (Memory.readValue_frame hR).effects]⟩
  | op dst f args checks addrs =>
    obtain ⟨values, afterReads, operands, result, effects, changed, stored, hA, _, _, _, _, hW, rfl⟩ := hS
    refine ⟨effects, ?_⟩
    have h1 : stored.effects = s.effects :=
      (dst_effects hW).trans ((prepareAddresses_effects afterReads addrs).trans (readArgs_effects hA))
    simp [h1]
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, lv, afterLhs, rv, afterReads, x, y, stored, hL, hR, _, _, hW, rfl⟩ := hS
    have h1 : afterReads.effects = s.effects := (Memory.readValue_frame hR).effects.trans (Memory.readValue_frame hL).effects
    refine ⟨[], ?_⟩
    cases sd with
    | true =>
      simp only [Bool.false_or, ↓reduceIte] at hW
      simp [MemoryRegisters.advance, ParamOutcome.effects hW, h1]
    | false =>
      simp only [Bool.false_or, Bool.false_eq_true, ↓reduceIte] at hW
      obtain ⟨mid, hw1, hw2⟩ := hW
      simp [MemoryRegisters.advance, (Memory.writeValue_layout hw2.2.2.1).2.2.2,
        (Memory.writeValue_layout hw1.2.2.1).2.2.2, h1]
  | beginLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨started, hB, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, Begins.effects hB]⟩
  | endLifetime place =>
    simp only [Memory.InstructionStepWith, Bool.false_eq_true, ↓reduceIte] at hS
    obtain ⟨ended, hE, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, hE.frame.2.2.2.2.1]⟩
  | destructure src bindings =>
    obtain ⟨value, afterRead, fields, stored, hR, _, _, hP, rfl⟩ := hS
    exact ⟨[], by simp [MemoryRegisters.advance, ParamOutcome.effects hP, (Memory.readValue_frame hR).effects]⟩
  | call callee dst args checks => exact ⟨[], by simp [call_effects hS.2]⟩

/-- **A control step keeps the effects.** -/
theorem controlStep_effects {memory : Memory lang profile} {ending : MemoryTerm lang}
    {s n : MemoryRegisters language profile} {ex : Bool}
    (hS : memory.ControlStep s n ending ex) : n.effects = s.effects := by
  cases ending with
  | jump edge => exact Transfer.effects hS
  | branch test yes no =>
    obtain ⟨value, afterRead, flag, hR, _, hT⟩ := hS
    exact (Transfer.effects hT).trans (Memory.readValue_frame hR).effects
  | ret value => exact return_effects hS
  | trap => exact hS.elim
  | invalid => exact hS.elim

/-- **A `Memory` step only appends effects**, for either `startDefinitions`. An exhausting step keeps
them (it commits no partial effects). -/
theorem step_effects {memory : Memory lang profile} {sd : Bool}
    {q n : MemoryRegisters language profile} (hS : memory.Step q n sd) :
    ∃ l, n.effects = q.effects ++ l := by
  unfold Memory.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact ⟨[], by simp⟩
    · obtain ⟨block, _, hB⟩ := hS
      split at hB
      · exact instStep_effects hB
      · exact ⟨[], by simp [controlStep_effects hB.2]⟩

/-- **A register-view step only appends effects.** A located op is the metadata's instruction step;
a synthetic load or transfer reads and writes parameters, which keep the effects. -/
theorem SpikeRegView.step_effects {rv : SpikeRegView lang profile}
    {q n : MemoryRegisters language profile} (hS : rv.Step q n) :
    ∃ l, n.effects = q.effects ++ l := by
  unfold SpikeRegView.Step at hS
  split at hS
  · exact hS.elim
  · split at hS
    · obtain ⟨rfl, -⟩ := hS
      exact ⟨[], by simp⟩
    · obtain ⟨body, blk, _, _, hB⟩ := hS
      split at hB
      · rename_i op _
        cases op with
        | located orig inst => exact instStep_effects hB
        | synthetic site synth =>
          cases synth with
          | transfer dests args =>
            obtain ⟨values, afterRead, stored, hR, _, hP, rfl⟩ := hB
            exact ⟨[], by simp [MemoryRegisters.advance, ParamOutcome.effects hP, readOperands_effects hR]⟩
          | load mode dst src =>
            obtain ⟨value, afterRead, stored, hR, hP, rfl⟩ := hB
            exact ⟨[], by simp [MemoryRegisters.advance, ParamOutcome.effects hP,
              (Memory.readValue_frame hR).effects]⟩
      · exact ⟨[], by simp [controlStep_effects hB.2]⟩

/-- **A raw step from a state with no hosted result is a hosted step** (`Memory.Execution.step`):
with no result, the trace before the step is the effects, and the step only appends effects
(`step_effects`). -/
theorem Memory.execution_step_of_step {memory : Memory lang profile}
    {q n : MemoryRegisters language profile} (hNo : memHostedResult memory q = none)
    (hS : memory.Step q n) : (Memory.Execution (language := language)).step memory q n := by
  obtain ⟨l, hl⟩ := step_effects hS
  refine ⟨hNo, hS, ?_⟩
  show Concrete.Contracts.TracePrefix
    (q.effects.map Concrete.Contracts.ProcessEvent.effect ++ ((memHostedResult memory q).map fun o => o.stderr.data.toList.map Concrete.Contracts.ProcessEvent.stderr).getD [])
    (n.effects.map Concrete.Contracts.ProcessEvent.effect ++ ((memHostedResult memory n).map fun o => o.stderr.data.toList.map Concrete.Contracts.ProcessEvent.stderr).getD [])
  rw [hNo, hl]
  exact ⟨l.map Concrete.Contracts.ProcessEvent.effect ++ ((memHostedResult memory n).map fun o =>
    o.stderr.data.toList.map Concrete.Contracts.ProcessEvent.stderr).getD [], by simp⟩

end Effects

end Concrete.Memory.SSARenamingSpike
