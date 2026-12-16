import Concrete.Chain.Witness
import Concrete.SourceCoreRefinement
import Concrete.Memory.ReferenceSSAStage
import Concrete.BIR.Build
import Concrete.Backend.NoExhaustion
import Concrete.Backend.ValidateEmit

/-!
# Semantic composition of a realized Slice 0 chain

A realized chain (`SlotSeq.Realizes`, obtained from a chain witness by
`SlotChainProof.realize`) hands an exact value from slot to slot, with each stage's run
and accepted contract. This module composes those handoffs into source safety and refinement by
the emitted output, for every Slice 0 bundle and on any pass lists, from the realized handoffs
alone: each pass block's postcondition (`PassPostLang`) preserves the project and refines its input
(`foldPasses_refines`; at the metered SSA point, on the carried program,
`foldMeteredPasses_refines`).

Both backends share the composition up to the BIR the emitter reads (`route_refines_bir`), and each
adds its emitter's step:

* LCB (`route_refines_lcb`): behavioral refinement of the BIR by the LCB output, a theorem;
* LLVM (`route_refines_llvm`): the bundle's printer contract, for any interpretation of the exact
  bytes of the module pair (`RegisteredPrintsUnder`). The registered chains take it at the trusted
  interpretation `llvmBehaviors`, where it is the trusted part of the emitter's own contract
  (`registeredPrints_of_sound`).

The MIR → Memory contract matches every Memory result except `.resourceExhausted`
(`LowersMemory.refines_through`). A BIR that the backend's feature scan accepts has no such result
(`Backend.NoExhaustion.result_ne_resourceExhausted`), so the Memory execution matched to a
terminating BIR execution does not end in exhaustion. Other executions of the intermediate Memory
program may exhaust their resources; the composition says nothing about them.
-/

namespace Concrete.Slice0EndToEnd

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

/-- An LCB profile for slice 0. -/
abbrev LCBProfile (target : Backend.LCB.Target) (maxSlots maxStack maxWork : Nat) : Profile :=
  ⟨.lcb, target, maxSlots, maxStack, maxWork⟩

/-- An LLVM profile for slice 0. -/
abbrev LLVMProfile (target : Backend.LCB.Target) (maxSlots maxStack maxWork : Nat) : Profile :=
  ⟨.llvm, target, maxSlots, maxStack, maxWork⟩

/-- Safety of the source program and behavioral refinement by the registered LCB
output, observed through the LCB runtime convention in the source project. -/
def SourceLCBRefines {profile : Profile} (project : Project) (program : ConcreteSpec.Surface0.Program)
    (output : LCBInput profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  let dst := LCBInput.Execution (sliceLanguage slice0).operands.Event project
  ProgramSafe src (project, program) ∧
    BehaviorRefinement src dst src.result dst.result (project, program) output

/-- Safety of the source program and behavioral refinement by a BIR program. -/
def SourceBIRRefines {profile : Profile} (project : Project) (program : ConcreteSpec.Surface0.Program)
    (bir : BIR (sliceLoweringLanguage slice0) profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  let dst := BIR.Execution (language := sliceLanguage slice0)
  ProgramSafe src (project, program) ∧
    BehaviorRefinement src dst src.result dst.result (project, program) bir

/-- An interpretation of the bytes of an emitted LLVM module pair. The registered one is the
opaque `llvmBehaviors`. -/
abbrev LLVMInterpretation : Type :=
  LLVMPackageBytes → Behavior (sliceLanguage slice0).operands.Event → Prop

/-- The printer contract at one BIR and output, for an interpretation of the emitted bytes:
`P_print` (`Concrete.Interfaces.P_print`) with the interpretation as a parameter. -/
def PrintsUnder (interpreted : LLVMInterpretation) {profile : Profile}
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) : Prop :=
  let source := BIR.Execution (language := sliceLanguage slice0)
  ProgramSafe source bir →
    ∀ behavior, interpreted output.packageBytes behavior →
      match behavior with
      | .terminates result trace =>
        ∃ p, source.finite bir p ∧ source.result bir p result ∧ source.trace bir p = trace
      | .diverges trace =>
        ∃ run, source.diverges bir run ∧
          ConcreteSpec.Transition.SameInfiniteTrace (fun i => source.trace bir (run i)) trace
      | .wrong => False

theorem printsUnder_llvmBehaviors {profile : Profile}
    (bir : BIR (sliceLoweringLanguage slice0) profile) (output : LLVMInput profile) :
    PrintsUnder llvmBehaviors bir output ↔ P_print (language := sliceLanguage slice0) bir output := by
  refine ⟨fun print safe behavior occurs => ?_, fun print safe behavior occurs => ?_⟩ <;>
    cases behavior <;> exact print safe _ occurs

/-- The registered printer contract for an interpretation of the emitted bytes: `PrintsUnder` at
every well-formed BIR the bundle's registered LLVM edge emits, with the output it emits. At
`llvmBehaviors` it is the catalog's premise `Premises.P_registered_print`
(`registeredPrintsUnder_llvmBehaviors`). -/
def RegisteredPrintsUnder (interpreted : LLVMInterpretation) {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)) : Prop :=
  ∀ bir output, bir.WF (language := sliceLanguage slice0) →
    (registry passes).emit.run bir = .ok output → PrintsUnder interpreted bir output

/-- The source program is safe, and every behavior `interpreted` gives the exact bytes of the
emitted module pair (`LLVMInput.packageBytes`: the component's and the launcher's) is a source
behavior: a termination with the same observation and trace, reached by a safe source prefix whose
events are permitted, or a divergence with the same visible trace. No interpreted behavior goes
wrong. -/
def SourceLLVMRefinesUnder (interpreted : LLVMInterpretation) {profile : Profile}
    (project : Project) (program : ConcreteSpec.Surface0.Program) (output : LLVMInput profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  let a := (project, program)
  ProgramSafe src a ∧
    ∀ behavior, interpreted output.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p, src.finite a p ∧ src.safe a p ∧
          (∀ e ∈ trace, src.permitted a e) ∧ src.result a p o ∧ src.trace a p = trace
      | .diverges trace => ∃ run, src.diverges a run ∧
          SameInfiniteTrace (fun i => src.trace a (run i)) trace
      | .wrong => False

/-- Safety of the source program and refinement by the emitted LLVM module pair, under the
trusted interpretation of its bytes. -/
def SourceLLVMRefines {profile : Profile} (project : Project)
    (program : ConcreteSpec.Surface0.Program) (output : LLVMInput profile) : Prop :=
  SourceLLVMRefinesUnder llvmBehaviors project program output

/-- **BIR to module pair.** A source program refined by a BIR is refined by the module pair
printed from it, under every interpretation the printer contract holds for at that BIR. -/
theorem SourceBIRRefines.llvm {interpreted : LLVMInterpretation} {profile : Profile}
    {project : Project} {program : ConcreteSpec.Surface0.Program}
    {bir : BIR (sliceLoweringLanguage slice0) profile} {output : LLVMInput profile}
    (refines : SourceBIRRefines project program bir) (print : PrintsUnder interpreted bir output) :
    SourceLLVMRefinesUnder interpreted project program output := by
  obtain ⟨safe, refinement⟩ := refines
  obtain ⟨terminates, diverges, safeBIR⟩ := refinement safe
  refine ⟨safe, fun behavior occurs => ?_⟩
  have printed := print safeBIR behavior occurs
  cases behavior with
  | terminates o trace =>
    obtain ⟨q, finiteBIR, resultBIR, rfl⟩ := printed
    obtain ⟨p, finite, result, same⟩ := terminates q o finiteBIR resultBIR
    refine ⟨p, finite, .inl (Option.isSome_iff_exists.mpr ⟨o, result⟩), fun event occurs => ?_, result, same⟩
    obtain ⟨_, rfl, path⟩ := finite
    exact ⟨p, path, (congrArg (event ∈ ·) same).mpr occurs⟩
  | diverges trace =>
    obtain ⟨run, divergesBIR, sameBIR⟩ := printed
    obtain ⟨source, divergesSource, same⟩ := diverges run divergesBIR
    exact ⟨source, divergesSource, fun events => (same events).trans (sameBIR events)⟩
  | wrong => exact printed

/-- MIR → Memory composed with any refinement out of the lowered Memory program whose
target results are never `.resourceExhausted`. The MIR → Memory contract matches every
ordinary Memory result, so no separate no-exhaustion premise is needed. -/
theorem LowersMemory.refines_through {slice : Slice} {profile : Profile} {C : Type}
    {V : Semantics C (sliceLanguage slice).operands.Event}
    {W : C → V.State → ConcreteSpec.Transition.Observation → Prop}
    {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : Memory (sliceLoweringLanguage slice) profile} {c : C}
    (contract : LowersMemory (language := sliceLanguage slice) mir memory)
    (right : BehaviorRefinement (Memory.Execution (language := sliceLanguage slice)) V
      (Memory.Execution (language := sliceLanguage slice)).result W memory c)
    (ordinary : ∀ q o, V.finite c q → W c q o → o ≠ .resourceExhausted) :
    BehaviorRefinement (MIR.Execution (language := sliceLanguage slice)) V
      (MIR.Execution (language := sliceLanguage slice)).result W mir c := by
  intro safe
  obtain ⟨leftTerm, leftDiv, safeMemory⟩ := contract.2.2.2.2.2.2.2.2.2.2 safe
  obtain ⟨rightTerm, rightDiv, safeTarget⟩ := right safeMemory
  refine ⟨?_, ?_, safeTarget⟩
  · intro q o reached finished
    obtain ⟨m, reachedMemory, finishedMemory, traceMemory⟩ := rightTerm q o reached finished
    rcases Memory.result_cases finishedMemory with matched | exhausted
    · obtain ⟨p, reachedMIR, finishedMIR, traceMIR⟩ := leftTerm m o reachedMemory matched
      exact ⟨p, reachedMIR, finishedMIR, traceMIR.trans traceMemory⟩
    · exact (ordinary q o reached finished exhausted).elim
  · intro run diverges
    obtain ⟨mid, divergesMemory, traceMemory⟩ := rightDiv run diverges
    obtain ⟨src, divergesMIR, traceMIR⟩ := leftDiv mid divergesMemory
    exact ⟨src, divergesMIR, fun events => (traceMIR events).trans (traceMemory events)⟩

end Concrete.Slice0EndToEnd

namespace Concrete.Chain

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open Concrete.Slice0EndToEnd

/-- The eligibility edge's contract on every bundle: its validation with trivial trust. -/
theorem eligibility_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    Stage.Sound passes .eligibility :=
  ⟨eligibilityEntry_validated (sliceLanguage slice) slice, fun _ _ _ _ => trivial⟩

/-- The typing edge's contract on every bundle: its validation with trivial trust. -/
theorem typing_sound {slice : Slice} {profile : Profile} (passes : Passes slice profile) :
    Stage.Sound passes .typing :=
  ⟨IntegratedCore.typingEntry_validated (sliceLanguage slice) slice, fun _ _ _ _ => trivial⟩

/-- A realized pass block preserves the project and refines its input, on any pass list:
each member's accepted postcondition (`PassPostLang`) does. -/
theorem foldPasses_refines {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {k : IRPoint} :
    (passes : List (IRPass lang profile k)) → {x y : AtLang lang profile k} →
      (foldPasses (language := language) passes).Corresponds x y →
      AtLang.project y = AtLang.project x ∧
        BehaviorRefinement (AtLang.Execution (language := language) k)
          (AtLang.Execution (language := language) k)
          (AtLang.Execution (language := language) k).result
          (AtLang.Execution (language := language) k).result x y
  | [], x, _, same => by
    cases (same : x = _)
    exact ⟨rfl, behaviorRefl x⟩
  | _ :: rest, _, _, corresponds => by
    obtain ⟨_, _, ⟨_, ⟨_, post⟩, _⟩, tail⟩ := corresponds
    have after := foldPasses_refines rest tail
    exact ⟨after.1.trans post.2.1, behaviorTrans post.2.2.2.2.2.2 after.2⟩

/-- A realized metered SSA pass block preserves the project and refines its input program, on
any pass list: each member's accepted postcondition (`PassPostLang`) on the carried program does.
The work beside the program is not observed. -/
theorem foldMeteredPasses_refines {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} :
    (passes : List (MeteredPass lang profile)) → {x y : AtLang lang profile .ssa × Nat} →
      (foldMeteredPasses (language := language) passes).Corresponds x y →
      AtLang.project y.1 = AtLang.project x.1 ∧
        BehaviorRefinement (AtLang.Execution (language := language) .ssa)
          (AtLang.Execution (language := language) .ssa)
          (AtLang.Execution (language := language) .ssa).result
          (AtLang.Execution (language := language) .ssa).result x.1 y.1
  | [], x, _, same => by
    cases (same : x = _)
    exact ⟨rfl, behaviorRefl x.1⟩
  | _ :: rest, _, _, corresponds => by
    obtain ⟨_, _, ⟨_, ⟨⟨_, post⟩, _⟩, _⟩, tail⟩ := corresponds
    have after := foldMeteredPasses_refines rest tail
    exact ⟨after.1.trans post.2.1, behaviorTrans post.2.2.2.2.2.2 after.2⟩

private theorem stage_corresponds {A R B : Type} {edge : Stage A R B} {x : A} {y : B}
    (h : (Pipeline.next edge .done).Corresponds x y) :
    Graph edge.run x y ∧ edge.Accepts x y := by
  obtain ⟨_, ran, accepts, rfl⟩ := h
  exact ⟨ran, accepts⟩

/-- A realized BIR pass block hands on a well-formed program: its last member's postcondition
says so, and an empty block hands on its input. -/
theorem foldPasses_bir_wf {slice : Slice} {profile : Profile} :
    (passes : List (IRPass (sliceLoweringLanguage slice) profile .bir)) →
      {x y : BIR (sliceLoweringLanguage slice) profile} →
      (foldPasses (language := sliceLanguage slice) passes).Corresponds x y →
      x.WF (language := sliceLanguage slice) → y.WF (language := sliceLanguage slice)
  | [], x, _, same, wf => by
    cases (same : x = _)
    exact wf
  | _ :: rest, _, _, corresponds, _ => by
    obtain ⟨_, _, ⟨_, ⟨_, post⟩, _⟩, tail⟩ := corresponds
    exact foldPasses_bir_wf rest tail post.1

/-- **The realized lowering refines, up to the BIR the emitter reads.** The realized handoffs from
MIR to that BIR preserve the project and well-formedness, and compose into behavioral refinement
of the MIR program by it, when the backend's feature scan accepts it: an accepted BIR never ends in
`.resourceExhausted` (`Backend.NoExhaustion.result_ne_resourceExhausted`), the one result the MIR →
Memory contract leaves unmatched. -/
theorem lowering_refines_bir {profile : Profile} {passes : Passes slice0 profile}
    {mir : MIR (sliceLoweringLanguage slice0) profile} {bir : BIR (sliceLoweringLanguage slice0) profile}
    (realized : (loweringTo .nil).Realizes (registry passes) mir bir) :
    bir.project = mir.project ∧ bir.WF (language := sliceLanguage slice0) ∧
      (firstUnsupported (language := sliceLanguage slice0) bir = none →
        BehaviorRefinement (MIR.Execution (language := sliceLanguage slice0))
          (BIR.Execution (language := sliceLanguage slice0))
          (MIR.Execution (language := sliceLanguage slice0)).result
          (BIR.Execution (language := sliceLanguage slice0)).result mir bir) := by
  obtain ⟨mir', mirBlock, memory, lowered, memory', memoryBlock, ssa, built, ssa', ssaBlock,
    bir₀, birBuilt, bir', birBlock, last⟩ := realized
  cases (last : bir' = bir)
  have mirPasses := foldPasses_refines _ mirBlock
  have memoryPasses := foldPasses_refines _ memoryBlock
  have ssaPasses := foldMeteredPasses_refines _ ssaBlock
  have birPasses := foldPasses_refines _ birBlock
  have lowersMemory := (stage_corresponds lowered).2.2.1.1
  have buildsSSA := (stage_corresponds built).2.2.1.1
  have buildsBIR := (stage_corresponds birBuilt).2.2.1.1
  have wf := foldPasses_bir_wf _ birBlock (stage_corresponds birBuilt).2.1
  refine ⟨birPasses.1.trans <| buildsBIR.1.trans <| ssaPasses.1.trans <| buildsSSA.1.trans <|
    memoryPasses.1.trans <| lowersMemory.1.trans mirPasses.1, wf, fun supported => ?_⟩
  have memoryBIR := behaviorTrans memoryPasses.2 <| behaviorTrans buildsSSA.2.2.2.2.2.2 <|
    behaviorTrans ssaPasses.2 <| behaviorTrans buildsBIR.refines birPasses.2
  exact behaviorTrans mirPasses.2 <| LowersMemory.refines_through lowersMemory memoryBIR
    fun _ _ => Backend.NoExhaustion.result_ne_resourceExhausted wf supported

/-! ## The source program of a run -/

/-- The exact lexer and parser runs of `input` with their registered judgments, and the decoded
surface program, about which `claim` holds. -/
def SourceProgram {profile : Profile} (passes : Passes slice0 profile) (input : Source)
    (claim : ConcreteSpec.Surface0.Program → Prop) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    claim program

theorem SourceProgram.imp {profile : Profile} {passes : Passes slice0 profile} {input : Source}
    {claim claim' : ConcreteSpec.Surface0.Program → Prop} (implies : ∀ program, claim program → claim' program) :
    SourceProgram passes input claim → SourceProgram passes input claim'
  | ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, holds⟩ =>
    ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, implies program holds⟩

/-- The conclusion of the Slice 0 composition up to the BIR the emitter reads, for one run: source
safety with behavioral refinement by it. -/
def SourceToBIR {profile : Profile} (passes : Passes slice0 profile) (input : Source)
    (bir : BIR (sliceLoweringLanguage slice0) profile) : Prop :=
  SourceProgram passes input fun program => SourceBIRRefines input.project program bir

/-- The conclusion of the Slice 0 source-to-LCB theorem for one run: source safety with
behavioral refinement by the output. -/
def SourceToLCB {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)) (input : Source)
    (output : LCBInput (LCBProfile target maxSlots maxStack maxWork)) : Prop :=
  SourceProgram passes input fun program => SourceLCBRefines input.project program output

/-- The conclusion of the Slice 0 source-to-LLVM theorem for one run, for an interpretation of the
emitted bytes: source safety with refinement by the exact module pair of the output. -/
def SourceToLLVMUnder (interpreted : LLVMInterpretation) {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)) (input : Source)
    (output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)) : Prop :=
  SourceProgram passes input fun program =>
    SourceLLVMRefinesUnder interpreted input.project program output

/-- `SourceToLLVMUnder` at the trusted interpretation `llvmBehaviors`. -/
def SourceToLLVM {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)) (input : Source)
    (output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)) : Prop :=
  SourceProgram passes input fun program => SourceLLVMRefines input.project program output

/-! ## Composition -/

/-- **Route composition up to the BIR.** On either route and at every profile, the realized slots
before the emitter compose the source-to-Core bridge over the accepted elaboration and front-end
handoffs (`acceptedSlice0ParsedAdmitted_refines` on the checked route,
`acceptedSlice0Parsed_refines` on the unchecked one), the Core lowering contract and the realized
lowering (`lowering_refines_bir`). Every stage fact comes from the realized chain. -/
theorem route_refines_bir {profile : Profile} {passes : Passes slice0 profile} {route : Route}
    {input : Source} {bir : BIR (sliceLoweringLanguage slice0) profile}
    (realized : (birSlots route).Realizes (registry passes) input bir) :
    bir.project = input.project ∧ bir.WF (language := sliceLanguage slice0) ∧
      (firstUnsupported (language := sliceLanguage slice0) bir = none → SourceToBIR passes input bir) := by
  cases route with
  | checked =>
    obtain ⟨stream, lexer, ast, parser, pending, elaborator, admitted, admission, mir, lowerCore,
      lowering⟩ := realized
    obtain ⟨lexed, -, lexes, -⟩ := stage_corresponds lexer
    obtain ⟨parsed, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
    have lowersCore := (stage_corresponds lowerCore).2.2.1
    obtain ⟨tree, program, shape, decoded, sourceCore, coreProject⟩ :=
      acceptedSlice0ParsedAdmitted_refines passes (stage_corresponds elaborator).2
        (stage_corresponds admission).2
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at sourceCore coreProject
    obtain ⟨birProject, wf, refines⟩ := lowering_refines_bir lowering
    exact ⟨birProject.trans (lowersCore.1.trans coreProject), wf, fun supported =>
      ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, sourceCore.1,
        behaviorTrans sourceCore.2 (behaviorTrans lowersCore.2.2.2.2.2 (refines supported))⟩⟩
  | unchecked =>
    obtain ⟨stream, lexer, ast, parser, pending, elaborator, prepared, eligibility, core, typing,
      mir, lowerUnchecked, lowering⟩ := realized
    obtain ⟨lexed, -, lexes, -⟩ := stage_corresponds lexer
    obtain ⟨parsed, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
    have lowersCore := (stage_corresponds lowerUnchecked).2.2.1.2
    obtain ⟨tree, program, shape, decoded, sourceCore, coreProject⟩ :=
      acceptedSlice0Parsed_refines passes (stage_corresponds elaborator).2
        (stage_corresponds eligibility).2 (stage_corresponds typing).2
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at sourceCore coreProject
    obtain ⟨birProject, wf, refines⟩ := lowering_refines_bir lowering
    exact ⟨birProject.trans (lowersCore.1.trans coreProject), wf, fun supported =>
      ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded, sourceCore.1,
        behaviorTrans sourceCore.2 (behaviorTrans lowersCore.2.2.2.2.2 (refines supported))⟩⟩

/-- **A run refines up to the BIR its emitter read.** On either route and at every profile, a
witness for the slots before the emitter, with the emitter's unconditional validation, gives the
BIR of a successful run: the prefix runs to it, the emitter maps it to the output, it is well
formed in the input's project, and the source program is refined by it. -/
theorem run_refines_bir {profile : Profile} {passes : Passes slice0 profile} {route : Route}
    (before : SlotChainProof passes (birSlots route)) (validated : (registry passes).emit.Validated)
    {input : Source} {output : BackendOutput profile}
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    ∃ bir, ((birSlots route).assemble (registry passes)).run input = .ok bir ∧
      (registry passes).emit.run bir = .ok output ∧ bir.WF (language := sliceLanguage slice0) ∧
      bir.project = input.project ∧ SourceToBIR passes input bir := by
  obtain ⟨bir, prefixed, emitted⟩ := (run_bir_iff passes route input output).mp ran
  obtain ⟨project, wf, refines⟩ := route_refines_bir (before.realize_bir ready prefixed)
  refine ⟨bir, prefixed, emitted, wf, project, refines ?_⟩
  have success := (validated.1 bir output ((passes.emitEntry_inputInvariant bir).mpr wf) emitted).2
  obtain ⟨backend, _, _, _, _⟩ := profile
  cases backend <;> exact success.1

/-- The emitter's realized handoff on an LCB profile: the feature scan accepted the BIR, and the
output encodes it. -/
private theorem emitted_lcb {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)}
    {bir : BIR (sliceLoweringLanguage slice0) (LCBProfile target maxSlots maxStack maxWork)}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : emitSlots.Realizes (registry passes) bir output) :
    firstUnsupported (language := sliceLanguage slice0) bir = none ∧
      EmitsLCB (sliceLanguage slice0) bir output := by
  obtain ⟨emitted, emit, last⟩ := realized
  cases (last : emitted = output)
  exact (stage_corresponds emit).2.2.1

/-- **LCB route composition.** On either route, the realized chain's refinement by its BIR
(`route_refines_bir`) composes with the emitter's refinement of that BIR by the LCB output. -/
theorem route_refines_lcb {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {route : Route}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots route).Realizes (registry passes) input output) :
    SourceToLCB passes input output := by
  obtain ⟨bir, prefixed, emit⟩ := realizes_bir realized
  obtain ⟨project, -, refines⟩ := route_refines_bir prefixed
  obtain ⟨supported, emits⟩ := emitted_lcb emit
  have birLCB := emits.2.2.2.2.2.2.1
  rw [project] at birLCB
  exact (refines supported).imp fun _ source => ⟨source.1, behaviorTrans source.2 birLCB⟩

/-- **LLVM route composition**, for every interpretation of the emitted bytes. On either route, a
successful run's source program is refined by the BIR its emitter read (`run_refines_bir`), and the
printer contract of the bundle carries the refinement to the module pair. -/
theorem route_refines_llvm {interpreted : LLVMInterpretation} {target : Backend.LCB.Target}
    {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)} {route : Route}
    (before : SlotChainProof passes (birSlots route)) (validated : (registry passes).emit.Validated)
    (print : RegisteredPrintsUnder interpreted passes) {input : Source}
    {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)}
    (ready : (Registry.pipeline passes route).Ready input)
    (ran : (Registry.pipeline passes route).run input = .ok output) :
    SourceToLLVMUnder interpreted passes input output := by
  obtain ⟨bir, -, emitted, wf, -, refines⟩ := run_refines_bir before validated ready ran
  exact refines.imp fun _ source => source.llvm (print bir output wf emitted)

/-- The emitter's contract on an LLVM bundle gives the registered printer contract at the trusted
interpretation: `P_print` is the trusted part of the emitter's edge. -/
theorem registeredPrints_of_sound {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LLVMProfile target maxSlots maxStack maxWork)}
    (sound : Stage.Sound passes .emit) : RegisteredPrintsUnder llvmBehaviors passes :=
  fun bir output wf emitted => (printsUnder_llvmBehaviors bir output).mpr
    (sound.2 bir output ((passes.emitEntry_inputInvariant bir).mpr wf) emitted)

/-- **The registered runtime of a realized route renders the output's trap table in the input's
project**, on either route: the emitted output's runtime input is the rendering of its trap table
in the BIR's project (`LCBEncoding`'s `RuntimeMatches`), which is the input's
(`route_refines_bir`). -/
theorem route_runtimeMatches {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {route : Route}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots route).Realizes (registry passes) input output) :
    output.RuntimeMatches input.project := by
  obtain ⟨bir, prefixed, emit⟩ := realizes_bir realized
  rw [← (route_refines_bir prefixed).1]
  exact (emitted_lcb emit).2.2.2.2.2.2.1

end Concrete.Chain
