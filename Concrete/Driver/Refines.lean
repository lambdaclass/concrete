import Concrete.Driver.Registry
import Concrete.Slice0EndToEnd

/-!
# The registered driver and the source-to-target theorems

The executable driver (`Concrete.Driver.Registry`) does not import the proof. This module
checks that its production bundle is exactly `Slice0EndToEnd.passes`, the bundle
`registered_refines` and `registered_refines_llvm` quantify over (`production_eq`), transfers those
theorems to the driver's own run (`run_refines`, `run_refines_llvm`), and derives the stage invariants of a successful production run's
carriers from the entry invariant the theorem establishes (`carriers_bir_wf`,
`carriers_unchecked_mir`).
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

private theorem bind_eq {ε α β : Type _} (x : Except ε α) (f : α → Except ε β) :
    (x >>= f) = x.bind f := rfl

/-- The production bundle is the bundle of the source-to-LCB theorem. -/
theorem production_eq (profile : Profile) : production profile = Slice0EndToEnd.passes profile :=
  rfl

/-- The driver's run on the production bundle at an LCB profile has the conclusion of the
source-to-LCB theorem `Slice0EndToEnd.registered_refines` for its output: the exact lexer and parser
runs with their registered judgments, the decoded surface program, its safety and behavioral
refinement by the emitted LCB output. -/
theorem run_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LCBInput (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)}
    (ran : run (production (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork)) route input =
      .ok output) :
    ∃ stream ast tree program,
      (registry (production (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).lexer.run
        input = .ok stream ∧
      Lexes input stream ∧
      (registry (production (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))).parser.run
        stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Slice0EndToEnd.SourceLCBRefines input.project program output :=
  Slice0EndToEnd.registered_refines route
    ((congrArg (Except.mapError Failure.erase) ran).symm.trans (run_erase _ route input)).symm

/-- The driver's run on the production bundle at an LLVM profile has, under the printer premise,
the conclusion of the source-to-LLVM theorem `Slice0EndToEnd.registered_refines_llvm` for its
output: the exact lexer and parser runs with their registered judgments, the decoded surface
program, its safety and refinement by the exact component and launcher bytes of the output.
`finish_llvm_ran` relates the CLI's two phases to this run. -/
theorem run_refines_llvm {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LLVMInput (Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)}
    (print : Premises.P_registered_print
      (production (Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)))
    (ran : run (production (Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork)) route input =
      .ok output) :
    ∃ stream ast tree program,
      (registry (production (Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).lexer.run
        input = .ok stream ∧
      Lexes input stream ∧
      (registry (production (Slice0EndToEnd.LLVMProfile target maxSlots maxStack maxWork))).parser.run
        stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      Slice0EndToEnd.SourceLLVMRefines input.project program output :=
  Slice0EndToEnd.registered_refines_llvm route print
    ((congrArg (Except.mapError Failure.erase) ran).symm.trans (run_erase _ route input)).symm

private theorem stage_output {A R B : Type} {stage : Stage A R B} (valid : stage.Validated)
    {a : A} {b : B} (ready : stage.inputInvariant a) (ran : stage.run a = .ok b) :
    stage.outputInvariant b :=
  (valid.1 a b ready ran).1

/-- **The BIR carrier of every successful production run is well formed**, on either route
and at every profile: each stage's output invariant holds on its registered output, from the
entry invariant a successful run establishes (`Slice0EndToEnd.ready`), through the validated
stages of the production bundle, whose intra-IR pass lists are empty. -/
theorem carriers_bir_wf {profile : Profile} {route : Route} {input : Source}
    {c : Carriers slice0 profile} (ran : carriers (production profile) route input = .ok c) :
    c.bir.WF (language := sliceLanguage slice0) := by
  have output : run (production profile) route input = .ok c.output := by
    rw [← carriers_output, ran]; rfl
  have erased := run_erase (production profile) route input
  rw [output, production_eq] at erased
  have entry : (registry (production profile)).lexer.inputInvariant input := by
    have ready := Slice0EndToEnd.ready erased.symm
    rw [production_eq]
    cases route <;> exact ready
  let r := registry (production profile)
  obtain ⟨h, _, handed, -, rfl⟩ := carriers_ok ran
  show h.bir.WF (language := sliceLanguage slice0)
  unfold handoff at handed
  simp only [bind_eq] at handed
  obtain ⟨stream, lexed, ran⟩ := mapError_bind_ok handed
  obtain ⟨ast, parsed, ran⟩ := mapError_bind_ok ran
  obtain ⟨pending, elaborated, ran⟩ := mapError_bind_ok ran
  have streamWF := stage_output (Frontend.Validate.lexer_validated _ rfl) entry lexed
  have astWF := stage_output (Frontend.Validate.parser_validated (production profile)) streamWF parsed
  have pendingWF := stage_output (Frontend.Validate.elaborator_validated _ rfl) astWF elaborated
  have tail : ∀ {lowered : MIR (sliceLoweringLanguage slice0) profile},
      MIR.HandoffWF (language := sliceLanguage slice0) lowered →
      ((r.mirPasses.run lowered).mapError Failure.pass).bind (fun mir =>
        ((r.lowerMemory.run mir).mapError Failure.stage).bind fun memory =>
        ((r.memoryPasses.run memory).mapError Failure.pass).bind fun memory' =>
        ((r.buildSSA.run memory').mapError Failure.stage).bind fun ssa =>
        ((r.ssaPasses.run ssa).mapError Failure.pass).bind fun ssa' =>
        ((r.buildBIR.run ssa').mapError Failure.stage).bind fun bir =>
        ((r.birPasses.run bir).mapError Failure.pass).bind fun bir' =>
          pure ⟨mir, memory', ssa'.1, bir'⟩) = .ok h →
      h.bir.WF (language := sliceLanguage slice0) := by
    intro lowered loweredWF ran
    obtain ⟨mir, mirPasses, ran⟩ := mapError_bind_ok ran
    obtain rfl : lowered = mir := Except.ok.inj (mirPasses : Except.ok lowered = Except.ok mir)
    obtain ⟨memory, lowerMemory, ran⟩ := mapError_bind_ok ran
    obtain ⟨memory', memoryPasses, ran⟩ := mapError_bind_ok ran
    obtain rfl : memory = memory' := Except.ok.inj (memoryPasses : Except.ok memory = Except.ok memory')
    obtain ⟨ssa, buildSSA, ran⟩ := mapError_bind_ok ran
    obtain ⟨ssa', ssaPasses, ran⟩ := mapError_bind_ok ran
    obtain rfl : ssa = ssa' := Except.ok.inj (ssaPasses : Except.ok ssa = Except.ok ssa')
    obtain ⟨bir, buildBIR, ran⟩ := mapError_bind_ok ran
    obtain ⟨bir', birPasses, ran⟩ := mapError_bind_ok ran
    obtain rfl : bir = bir' := Except.ok.inj (birPasses : Except.ok bir = Except.ok bir')
    cases ran
    have memoryWF := stage_output (Memory.Validate.lowerMemory_validated (production profile) rfl)
      loweredWF lowerMemory
    have ssaWF := stage_output (Memory.ReferenceSSA.buildSSA_validated (production profile) rfl)
      memoryWF buildSSA
    exact stage_output (BIR.Build.build_registered_validated (production profile) rfl) ssaWF.1 buildBIR
  cases route with
  | checked =>
    dsimp only at ran
    obtain ⟨admitted, admitRan, ran⟩ := mapError_bind_ok ran
    obtain ⟨lowered, lowerCore, ran⟩ := mapError_bind_ok ran
    have admittedWF := stage_output (IntegratedCore.admission_validated (production profile) rfl)
      pendingWF admitRan
    exact tail (stage_output (IntegratedCore.lowerCore_validated (production profile) rfl)
      admittedWF lowerCore) ran
  | unchecked =>
    dsimp only at ran
    obtain ⟨prepared, eligible, ran⟩ := mapError_bind_ok ran
    obtain ⟨core, typed, ran⟩ := mapError_bind_ok ran
    obtain ⟨lowered, lowerUnchecked, ran⟩ := mapError_bind_ok ran
    have preparedWF := stage_output (eligibilityEntry_validated (sliceLanguage slice0) slice0)
      pendingWF eligible
    have coreWF := stage_output (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0)
      preparedWF typed
    exact tail (stage_output (IntegratedCore.lowerUnchecked_validated (production profile) rfl)
      coreWF.2 lowerUnchecked) ran

/-- **The MIR carrier of a successful unchecked production run is the registered unchecked
lowering of the route's typed Core**, and satisfies that stage's success contract
(`LowersUnchecked`), at every profile. -/
theorem carriers_unchecked_mir {profile : Profile} {input : Source} {c : Carriers slice0 profile}
    (ran : carriers (production profile) .unchecked input = .ok c) :
    ∃ core, uncheckedCore (production profile) input = .ok core ∧
      (registry (production profile)).lowerUnchecked.run core = .ok c.mir ∧
      (registry (production profile)).lowerUnchecked.success core c.mir := by
  have output : run (production profile) .unchecked input = .ok c.output := by
    rw [← carriers_output, ran]; rfl
  have erased := run_erase (production profile) .unchecked input
  rw [output, production_eq] at erased
  have entry : (registry (production profile)).lexer.inputInvariant input := by
    have ready := Slice0EndToEnd.ready erased.symm
    rw [production_eq]
    exact ready
  obtain ⟨h, _, handed, -, rfl⟩ := carriers_ok ran
  unfold handoff at handed
  simp only [bind_eq] at handed
  obtain ⟨stream, lexed, ran⟩ := mapError_bind_ok handed
  obtain ⟨ast, parsed, ran⟩ := mapError_bind_ok ran
  obtain ⟨pending, elaborated, ran⟩ := mapError_bind_ok ran
  obtain ⟨prepared, eligible, ran⟩ := mapError_bind_ok ran
  obtain ⟨core, typed, ran⟩ := mapError_bind_ok ran
  obtain ⟨lowered, lowerUnchecked, ran⟩ := mapError_bind_ok ran
  obtain ⟨mir, mirPasses, ran⟩ := mapError_bind_ok ran
  -- The production bundle registers no MIR pass, so the block hands on the lowered MIR.
  obtain rfl : lowered = mir := Except.ok.inj (mirPasses : Except.ok lowered = Except.ok mir)
  obtain ⟨memory, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨memory', _, ran⟩ := mapError_bind_ok ran
  obtain ⟨ssa, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨ssa', _, ran⟩ := mapError_bind_ok ran
  obtain ⟨bir, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨bir', _, ran⟩ := mapError_bind_ok ran
  cases ran
  have streamWF := stage_output (Frontend.Validate.lexer_validated _ rfl) entry lexed
  have astWF := stage_output (Frontend.Validate.parser_validated (production profile)) streamWF parsed
  have pendingWF := stage_output (Frontend.Validate.elaborator_validated _ rfl) astWF elaborated
  have preparedWF := stage_output (eligibilityEntry_validated (sliceLanguage slice0) slice0)
    pendingWF eligible
  have coreWF := stage_output (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0)
    preparedWF typed
  refine ⟨core, ?_, lowerUnchecked,
    ((IntegratedCore.lowerUnchecked_validated (production profile) rfl).1 core lowered coreWF.2
      lowerUnchecked).2⟩
  simp only [uncheckedCore, bind_eq, lexed, Except.mapError, Except.bind, parsed, elaborated,
    eligible, typed]

/-! ## Controls -/

/-- A bundle differing from production in one pass. -/
private def oneDifferent (profile : Profile) : Passes slice0 profile :=
  { production profile with lowerMemory := fun _ => .error (.invalidInput ⟨`control, 1⟩) }

/-- Restoring the changed field restores the check, so the control isolates that field. -/
example (profile : Profile) :
    { oneDifferent profile with lowerMemory := Concrete.Memory.Validate.lowerMemory } =
      Slice0EndToEnd.passes profile := rfl

/-- Production memory lowering never reports the control's rule. -/
private theorem lowerMemory_ne_control {profile : Profile}
    (mir : MIR (sliceLoweringLanguage slice0) profile) :
    Memory.Validate.lowerMemory mir ≠ .error (.invalidInput ⟨`control, 1⟩) := by
  unfold Memory.Validate.lowerMemory
  split
  · simp
  · split
    · simp
    · intro same
      injection same with same
      injection same with same
      exact absurd same (by decide)

/-- An input at which the two memory passes differ. -/
private def controlMIR (profile : Profile) : MIR (sliceLoweringLanguage slice0) profile :=
  { project := ConcreteSpec.Core.SourcePathSpan.tabProject, entry := earlyEntry,
    signatures := [], functions := [] }

/-- The control is not the theorem's bundle. -/
example (profile : Profile) : oneDifferent profile ≠ Slice0EndToEnd.passes profile :=
  fun same => lowerMemory_ne_control (controlMIR profile)
    (congrFun (congrArg (·.lowerMemory) same) (controlMIR profile)).symm

/-- The control fails the wiring check, at its changed pass. -/
example (profile : Profile) : ¬ Wired (oneDifferent profile) :=
  fun wired => lowerMemory_ne_control (controlMIR profile)
    (congrFun wired.lowerMemory (controlMIR profile)).symm

end Concrete.Driver
