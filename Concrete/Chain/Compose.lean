import Concrete.Chain.Witness
import Concrete.SourceCoreRefinement
import Concrete.Memory.ReferenceSSAStage
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit

/-!
# Semantic composition of a realized Slice 0 chain

A realized chain (`SlotSeq.Realizes`, obtained from a chain witness by
`SlotChainProof.realize`) hands an exact value from slot to slot, with each stage's run
and accepted contract. This module composes those handoffs into source safety and
behavioral refinement by the emitted LCB output, for every Slice 0 bundle and on any pass
lists, from the realized handoffs alone: each pass block's postcondition (`PassPostLang`) preserves the project
and refines its input (`foldPasses_refines`; at the metered SSA point, on the carried program,
`foldMeteredPasses_refines`).

The LCB observation model has no exhaustion observation (`lcbResult_ne_resourceExhausted`),
so the Memory execution matched to a terminating LCB execution does not end in exhaustion
(`LowersMemory.refines_through`). Other executions of the intermediate Memory program may
exhaust their resources; the composition says nothing about them.
-/

namespace Concrete.Slice0EndToEnd

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

/-- An LCB profile for slice 0. -/
abbrev LCBProfile (target : Backend.LCB.Target) (maxSlots maxStack maxWork : Nat) : Profile :=
  ⟨.lcb, target, maxSlots, maxStack, maxWork⟩

/-- Safety of the source program and behavioral refinement by the registered LCB
output, observed through the LCB runtime convention in the source project. -/
def SourceLCBRefines {profile : Profile} (project : Project) (program : ConcreteSpec.Surface0.Program)
    (output : LCBInput profile) : Prop :=
  let src := ConcreteSpec.Slice0Source.Execution
  let dst := LCBInput.Execution (sliceLanguage slice0).operands.Event project
  ProgramSafe src (project, program) ∧
    BehaviorRefinement src dst src.result dst.result (project, program) output

/-- The LCB runtime convention observes only returns and traps. -/
theorem lcbResult_ne_resourceExhausted {profile : Profile} {E : Type} {project : Project}
    {output : LCBInput profile} {q o}
    (result : (LCBInput.Execution (profile := profile) E project).result output q o) :
    o ≠ .resourceExhausted := by
  change Backend.lcbTerminalFor LCBInput.body _ output q = some o at result
  unfold Backend.lcbTerminalFor at result
  cases q with
  | none => cases result
  | some state =>
    dsimp only [Bind.bind, Option.bind] at result
    split at result
    · rename_i value _
      cases value with
      | long bits => cases result
      | word bits =>
        change (if bits.toNat < 256 then
            some (ConcreteSpec.Transition.Observation.returned (UInt8.ofNat bits.toNat) ByteArray.empty)
          else
            (output.sites[bits.toNat - 256]?).bind fun entry =>
              (runtimeSite project entry.origin).bind fun site =>
                some (ConcreteSpec.Transition.Observation.trapped 134 entry.kind site
                  (ConcreteSpec.Transition.renderTrapLine entry.kind site).toUTF8)) = some o at result
        split at result
        · cases result
          intro h
          cases h
        · cases h : output.sites[bits.toNat - 256]? with
          | none => rw [h] at result; cases result
          | some entry =>
            rw [h] at result
            dsimp only [Option.bind] at result
            cases h' : runtimeSite project entry.origin with
            | none => rw [h'] at result; cases result
            | some site =>
              rw [h'] at result
              dsimp only [Option.bind] at result
              cases result
              intro h
              cases h
    · cases result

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
open Concrete.Slice0EndToEnd (LCBProfile SourceLCBRefines)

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

/-- **The realized lowering suffix refines.** On an LCB profile, the realized handoffs from
MIR to the emitted LCB output compose into behavioral refinement of the MIR program by the
output in the MIR's project. -/
theorem lowering_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)}
    {mir : MIR (sliceLoweringLanguage slice0) (LCBProfile target maxSlots maxStack maxWork)}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : loweringSlots.Realizes (registry passes) mir output) :
    BehaviorRefinement (MIR.Execution (language := sliceLanguage slice0))
      (LCBInput.Execution (sliceLanguage slice0).operands.Event mir.project)
      (MIR.Execution (language := sliceLanguage slice0)).result
      (LCBInput.Execution (sliceLanguage slice0).operands.Event mir.project).result mir output := by
  obtain ⟨mir', mirBlock, memory, lowered, memory', memoryBlock, ssa, built, ssa', ssaBlock,
    bir, birBuilt, bir', birBlock, emitted, emit, last⟩ := realized
  cases (last : emitted = output)
  have mirPasses := foldPasses_refines _ mirBlock
  have memoryPasses := foldPasses_refines _ memoryBlock
  have ssaPasses := foldMeteredPasses_refines _ ssaBlock
  have birPasses := foldPasses_refines _ birBlock
  have lowersMemory := (stage_corresponds lowered).2.2.1.1
  have buildsSSA := (stage_corresponds built).2.2.1.1
  have buildsBIR := (stage_corresponds birBuilt).2.2.1.1
  have emitsLCB := (stage_corresponds emit).2.2.1.2
  have birProject : bir'.project = mir.project :=
    birPasses.1.trans <| buildsBIR.1.trans <| ssaPasses.1.trans <| buildsSSA.1.trans <|
      memoryPasses.1.trans <| lowersMemory.1.trans mirPasses.1
  have birLCB := emitsLCB.2.2.2.2.2.2.1
  rw [birProject] at birLCB
  have memoryLCB := behaviorTrans memoryPasses.2 <| behaviorTrans buildsSSA.2.2.2.2.2.2 <|
    behaviorTrans ssaPasses.2 <| behaviorTrans buildsBIR.refines <| behaviorTrans birPasses.2 birLCB
  exact behaviorTrans mirPasses.2 <| Slice0EndToEnd.LowersMemory.refines_through lowersMemory
    memoryLCB (fun _ _ _ result => Slice0EndToEnd.lcbResult_ne_resourceExhausted result)

/-- **The realized lowering suffix links the runtime the output's project renders.** The emitted
output's runtime input is the rendering of its trap table in the MIR's project
(`LCBEncoding`'s `RuntimeMatches`), carried through the passes, which preserve the project. -/
theorem lowering_runtimeMatches {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)}
    {mir : MIR (sliceLoweringLanguage slice0) (LCBProfile target maxSlots maxStack maxWork)}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : loweringSlots.Realizes (registry passes) mir output) :
    output.RuntimeMatches mir.project := by
  obtain ⟨mir', mirBlock, memory, lowered, memory', memoryBlock, ssa, built, ssa', ssaBlock,
    bir, birBuilt, bir', birBlock, emitted, emit, last⟩ := realized
  cases (last : emitted = output)
  have birProject : bir'.project = mir.project :=
    (foldPasses_refines _ birBlock).1.trans <|
      (stage_corresponds birBuilt).2.2.1.1.1.trans <|
      (foldMeteredPasses_refines _ ssaBlock).1.trans <|
      (stage_corresponds built).2.2.1.1.1.trans <|
      (foldPasses_refines _ memoryBlock).1.trans <|
      (stage_corresponds lowered).2.2.1.1.1.trans (foldPasses_refines _ mirBlock).1
  rw [← birProject]
  exact (stage_corresponds emit).2.2.1.2.2.2.2.2.2.1

/-- The conclusion of the Slice 0 source-to-LCB theorem for one run: the exact lexer and
parser runs with their registered judgments, the decoded surface program, and source safety
with behavioral refinement by the output. -/
def SourceToLCB {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)) (input : Source)
    (output : LCBInput (LCBProfile target maxSlots maxStack maxWork)) : Prop :=
  ∃ stream ast tree program,
    (registry passes).lexer.run input = .ok stream ∧
    Lexes input stream ∧
    (registry passes).parser.run stream = .ok ast ∧
    ParsesWith (sliceParser slice0) stream.parserView ast ∧
    cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
    Concrete.Elab.surfaceProgram tree = some program ∧
    SourceLCBRefines input.project program output

/-- **Checked route composition.** The realized checked chain composes the admitted
source-to-Core bridge over the accepted elaboration and admission handoffs
(`acceptedSlice0ParsedAdmitted_refines`), the Core lowering contract and the realized lowering
suffix. Every stage fact comes from the realized chain. -/
theorem checked_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .checked).Realizes (registry passes) input output) :
    SourceToLCB passes input output := by
  obtain ⟨stream, lexer, ast, parser, pending, elaborator, admitted, admission, mir, lowerCore,
    lowering⟩ := realized
  obtain ⟨lexed, -, lexes, -⟩ := stage_corresponds lexer
  obtain ⟨parsed, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
  have elaborated := (stage_corresponds elaborator).2
  have accepted := (stage_corresponds admission).2
  have lowersCore := (stage_corresponds lowerCore).2.2.1
  obtain ⟨tree, program, shape, decoded, sourceCore, coreProject⟩ :=
    acceptedSlice0ParsedAdmitted_refines passes elaborated accepted
  have astSource : ast.source = input := parses.1.trans lexes.1
  rw [astSource] at sourceCore coreProject
  have mirProject : mir.project = input.project := lowersCore.1.trans coreProject
  have mirLCB := lowering_refines lowering
  rw [mirProject] at mirLCB
  exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
    sourceCore.1, behaviorTrans sourceCore.2 (behaviorTrans lowersCore.2.2.2.2.2 mirLCB)⟩

/-- **Unchecked route composition.** The realized unchecked chain composes the prepared
source-to-Core bridge over the accepted elaboration, eligibility and typing handoffs
(`acceptedSlice0Parsed_refines`), the unchecked lowering contract and the realized lowering
suffix. Every stage fact comes from the realized chain. -/
theorem unchecked_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots .unchecked).Realizes (registry passes) input output) :
    SourceToLCB passes input output := by
  obtain ⟨stream, lexer, ast, parser, pending, elaborator, prepared, eligibility, core, typing,
    mir, lowerUnchecked, lowering⟩ := realized
  obtain ⟨lexed, -, lexes, -⟩ := stage_corresponds lexer
  obtain ⟨parsed, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
  have elaborated := (stage_corresponds elaborator).2
  have eligible := (stage_corresponds eligibility).2
  have typed := (stage_corresponds typing).2
  have lowersCore := (stage_corresponds lowerUnchecked).2.2.1.2
  obtain ⟨tree, program, shape, decoded, sourceCore, coreProject⟩ :=
    acceptedSlice0Parsed_refines passes elaborated eligible typed
  have astSource : ast.source = input := parses.1.trans lexes.1
  rw [astSource] at sourceCore coreProject
  have mirProject : mir.project = input.project := lowersCore.1.trans coreProject
  have mirLCB := lowering_refines lowering
  rw [mirProject] at mirLCB
  exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
    sourceCore.1, behaviorTrans sourceCore.2 (behaviorTrans lowersCore.2.2.2.2.2 mirLCB)⟩

/-- **The registered runtime of a realized route renders the output's trap table in the input's
project**, on either route: the Core lowering preserves the project of the accepted Core program,
whose project is the source's, and the lowering suffix links the rendering
(`lowering_runtimeMatches`). -/
theorem route_runtimeMatches {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {passes : Passes slice0 (LCBProfile target maxSlots maxStack maxWork)} {route : Route}
    {input : Source} {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (realized : (routeSlots route).Realizes (registry passes) input output) :
    output.RuntimeMatches input.project := by
  cases route with
  | checked =>
    obtain ⟨stream, lexer, ast, parser, pending, elaborator, admitted, admission, mir, lowerCore,
      lowering⟩ := realized
    obtain ⟨-, -, lexes, -⟩ := stage_corresponds lexer
    obtain ⟨-, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
    obtain ⟨-, -, -, -, -, coreProject⟩ := acceptedSlice0ParsedAdmitted_refines passes
      (stage_corresponds elaborator).2 (stage_corresponds admission).2
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at coreProject
    rw [← (stage_corresponds lowerCore).2.2.1.1.trans coreProject]
    exact lowering_runtimeMatches lowering
  | unchecked =>
    obtain ⟨stream, lexer, ast, parser, pending, elaborator, prepared, eligibility, core, typing,
      mir, lowerUnchecked, lowering⟩ := realized
    obtain ⟨-, -, lexes, -⟩ := stage_corresponds lexer
    obtain ⟨-, -, ⟨-, parses, -⟩, -⟩ := stage_corresponds parser
    obtain ⟨-, -, -, -, -, coreProject⟩ := acceptedSlice0Parsed_refines passes
      (stage_corresponds elaborator).2 (stage_corresponds eligibility).2
      (stage_corresponds typing).2
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at coreProject
    rw [← (stage_corresponds lowerUnchecked).2.2.1.2.1.trans coreProject]
    exact lowering_runtimeMatches lowering

end Concrete.Chain
