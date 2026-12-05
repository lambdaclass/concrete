import Concrete.SourceCoreRefinement
import Concrete.Memory.ReferenceSSAStage
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit

/-!
# Slice 0 source-to-LCB composition

Both Slice 0 routes of the reference registry bundle `passes`, which wires each
registry field to the stage implementation its validation theorem covers, are
composed from their edge theorems with `behaviorTrans`:

* source → Core: `registeredSlice0Parsed_refines`;
* Core → MIR: the `LowersUnchecked` contract of `lowerUnchecked_validated`;
* MIR → Memory: the `LowersMemory` contract of `lowerMemory_validated`;
* Memory → SSA: the `BuildsSSA` contract of `buildSSA_validated`;
* SSA → BIR: the `BuildsBIR` contract of `build_registered_validated`;
* BIR → LCB: the `EmitsLCB` contract of `emit_validated`.

The Memory refinement relates MIR results to `Memory.MatchingResult`, which
excludes `.resourceExhausted`. The composition does not assume
`ReferenceSSA.NoMemoryResourceExhaustion`, and it does not establish it. The LCB
runtime result is always a return or a trap (`lcbResult_ne_resourceExhausted`):
`LCBInput.Execution` has no exhaustion observation, so the LCB observation model
cannot express resource exhaustion. The proof therefore shows only that the Memory
execution matched to a terminating LCB execution does not end in exhaustion
(`LowersMemory.refines_through`). Other executions of the intermediate Memory program
may exhaust their resources, and the theorem says nothing about exhaustion of the
program as run.

Scope: `passes` is the reference registry bundle. The shipped `concrete build` calls
`Stages.compile`, whose lowering sequence differs, and then `Stages.prepareLCB`. The
theorem covers the reference registry bundle pending the CLI cutover (R-0743 step 7),
not the shipped CLI.
-/

namespace Concrete.Slice0EndToEnd

open Concrete.Contracts Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar

/-- The reference Slice 0 registry bundle: each registry field is wired to the stage
implementation that its registered validation theorem covers, with no intra-IR passes.
The shipped `concrete build` does not run it yet; it calls `Stages.compile`. -/
def passes (profile : Profile) : Passes slice0 profile where
  lex := Concrete.Lex.lexStream
  elaborate := Concrete.IntegratedCore.elaborate slice0
  checkCore := ConcreteSpec.Admission.checkInput
  lowerCore := Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked := Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory := Concrete.Memory.Validate.lowerMemory
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSA
  buildBIR := Concrete.BIR.Build.build
  emit := Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)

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
            some (Contracts.Observation.returned (UInt8.ofNat bits.toNat) ByteArray.empty)
          else
            (output.sites[bits.toNat - 256]?).bind fun entry =>
              (runtimeSite project entry.origin).bind fun site =>
                some (Contracts.Observation.trapped 134 entry.kind site
                  (renderTrapLine entry.kind site).toUTF8)) = some o at result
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
    {W : C → V.State → Contracts.Observation → Prop}
    {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : Memory (sliceLoweringLanguage slice) profile} {c : C}
    (contract : LowersMemory (language := sliceLanguage slice) mir memory)
    (right : BehaviorRefinement (Memory.Execution (language := sliceLanguage slice)) V
      (Memory.Execution (language := sliceLanguage slice)).result W memory c)
    (ordinary : ∀ q o, V.finite c q → W c q o → o ≠ .resourceExhausted) :
    BehaviorRefinement (MIR.Execution (language := sliceLanguage slice)) V
      (MIR.Execution (language := sliceLanguage slice)).result W mir c := by
  intro safe
  obtain ⟨leftTerm, leftDiv, safeMemory⟩ := contract.2.2.2.2.2.2.2.2.2.2.1 safe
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

/-- The reference bundle validates every edge of both registered routes. On LCB profiles
every edge has trivial trust. -/
theorem validated {profile : Profile} (route : Route) (hLCB : profile.backend = .lcb) :
    (Registry.pipeline (passes profile) route).Validated ∧
      (Registry.pipeline (passes profile) route).Trusted := by
  refine ⟨?_, Registry.pipeline_trusted_of_lcb _ _ hLCB⟩
  cases route with
  | checked =>
    exact Registry.pipeline_validated_checked (passes profile)
      (Frontend.Validate.lexer_validated _ rfl)
      (Frontend.Validate.parser_validated _)
      (Frontend.Validate.elaborator_validated _ rfl)
      (IntegratedCore.admission_validated _ rfl)
      (IntegratedCore.lowerCore_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.Validate.lowerMemory_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.ReferenceSSA.buildSSA_validated _ rfl)
      (fun _ member => nomatch member)
      (BIR.Build.build_registered_validated _ rfl)
      (fun _ member => nomatch member)
      (Backend.ValidateEmit.emit_validated _ rfl)
  | unchecked =>
    exact Registry.pipeline_validated_unchecked (passes profile)
      (Frontend.Validate.lexer_validated _ rfl)
      (Frontend.Validate.parser_validated _)
      (Frontend.Validate.elaborator_validated _ rfl)
      (eligibilityEntry_validated (sliceLanguage slice0) slice0)
      (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0)
      (IntegratedCore.lowerUnchecked_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.Validate.lowerMemory_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.ReferenceSSA.buildSSA_validated _ rfl)
      (fun _ member => nomatch member)
      (BIR.Build.build_registered_validated _ rfl)
      (fun _ member => nomatch member)
      (Backend.ValidateEmit.emit_validated _ rfl)

private theorem run_next_ok {A R B C : Type} {stage : Stage A R B} {rest : Pipeline B C}
    {input : A} {output : C} (ran : (Pipeline.next stage rest).run input = .ok output) :
    ∃ middle, stage.run input = .ok middle ∧ rest.run middle = .ok output := by
  unfold Pipeline.run at ran
  cases h : stage.run input with
  | error failure => rw [h] at ran; cases ran
  | ok middle => rw [h] at ran; exact ⟨middle, rfl, ran⟩

/-- A successful run lexes an existing entry file and elaborates a tree for the
selected slice, so the input satisfies the registered pipeline's entry invariant. -/
theorem ready {profile : Profile} {route : Route} {input : Source} {output : BackendOutput profile}
    (ran : (Registry.pipeline (passes profile) route).run input = .ok output) :
    (Registry.pipeline (passes profile) route).Ready input := by
  change (Pipeline.next (registry (passes profile)).lexer
    (.next (registry (passes profile)).parser
      (.next (registry (passes profile)).elaborator _))).run input = _ at ran
  obtain ⟨stream, lexed, ran⟩ := run_next_ok ran
  obtain ⟨ast, parsed, ran⟩ := run_next_ok ran
  obtain ⟨_, elaborated, _⟩ := run_next_ok ran
  change Concrete.Lex.lexStream input = .ok stream at lexed
  have lexes := Concrete.Lex.Bridge.lexStream_lexes lexed
  have entry : Source.WF input := by
    unfold Concrete.Lex.lexStream at lexed
    unfold Source.WF
    cases file : input.project.fileAt input.entryFile with
    | none => rw [file] at lexed; cases lexed
    | some _ => rfl
  have parses := (sliceParser_ok_iff slice0 stream.parserView ast).mp
    ((parserEntry_run_eq_ok_iff _ (sliceParser_nonExhausted slice0) stream ast).mp parsed)
  change Concrete.IntegratedCore.elaborate slice0 ast = _ at elaborated
  unfold Concrete.IntegratedCore.elaborate at elaborated
  refine ⟨entry, ?_⟩
  by_cases sliced : ast.source.slice = slice0
  · have astSource : ast.source = input := parses.1.trans lexes.1
    exact astSource ▸ sliced
  · rw [ite_eq_right sliced] at elaborated
    cases elaborated

/-- Compose a source-to-Core refinement with the registered contracts from Core to LCB. -/
theorem compose {profile : Profile} {project : Project} {program : ConcreteSpec.Surface0.Program}
    {core : Slice0Core} {mir : MIR (sliceLoweringLanguage slice0) profile}
    {memory : Memory (sliceLoweringLanguage slice0) profile}
    {ssa : SSA (sliceLoweringLanguage slice0) profile}
    {bir : BIR (sliceLoweringLanguage slice0) profile} {output : LCBInput profile}
    (sourceCore : PreparedSlice0Refines project program core)
    (coreProject : core.project = project) (mirProject : mir.project = core.project)
    (coreMIR : BehaviorRefinement CoreInput.Execution (MIR.Execution (language := sliceLanguage slice0))
      CoreInput.Execution.result (MIR.Execution (language := sliceLanguage slice0)).result core mir)
    (lowersMemory : LowersMemory (language := sliceLanguage slice0) mir memory)
    (buildsSSA : BuildsSSA (language := sliceLanguage slice0) memory ssa)
    (buildsBIR : BuildsBIR (language := sliceLanguage slice0) ssa bir)
    (emitsLCB : EmitsLCB (sliceLanguage slice0) bir output) :
    SourceLCBRefines project program output := by
  have birProject : bir.project = project := by
    rw [buildsBIR.1, buildsSSA.1, lowersMemory.1, mirProject, coreProject]
  have birLCB := emitsLCB.2.2.2.2.2.2.1
  rw [birProject] at birLCB
  have memoryLCB := behaviorTrans buildsSSA.2.2.2.2.2.2
    (behaviorTrans buildsBIR.refines birLCB)
  have mirLCB := LowersMemory.refines_through lowersMemory memoryLCB
    (fun _ _ _ result => lcbResult_ne_resourceExhausted result)
  exact ⟨sourceCore.1, behaviorTrans sourceCore.2 (behaviorTrans coreMIR mirLCB)⟩

/-- **Slice 0 source-to-LCB theorem.** A successful run of either Slice 0 route of the
reference registry bundle `passes` on an LCB profile lexes and parses its input into
a surface program. The exact lexer and parser runs are stated together with their
registered lexical and grammar judgments. That source program
is safe, and the emitted LCB output behaviorally refines it: every terminating LCB
execution has a source execution with the same observation and trace, every divergent
LCB execution has a divergent source execution with the same visible trace, and the LCB
output is safe. Observations use the LCB runtime convention in the input's project,
which has no resource-exhaustion observation.

The theorem covers the reference registry bundle pending the CLI cutover. The shipped
`concrete build` runs `Stages.compile` and `Stages.prepareLCB`, which it does not cover. -/
theorem registered_refines {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    (route : Route) {input : Source}
    {output : LCBInput (LCBProfile target maxSlots maxStack maxWork)}
    (ran : (Registry.pipeline (passes (LCBProfile target maxSlots maxStack maxWork)) route).run
      input = .ok output) :
    ∃ stream ast tree program,
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).lexer.run input = .ok stream ∧
      Lexes input stream ∧
      (registry (passes (LCBProfile target maxSlots maxStack maxWork))).parser.run stream = .ok ast ∧
      ParsesWith (sliceParser slice0) stream.parserView ast ∧
      cast (sliceGrammarStartShape slice0) ast.tree = .inl tree ∧
      Concrete.Elab.surfaceProgram tree = some program ∧
      SourceLCBRefines input.project program output := by
  let profile := LCBProfile target maxSlots maxStack maxWork
  obtain ⟨hValidated, hTrusted⟩ := validated (profile := profile) route rfl
  have corresponds :=
    Pipeline.endToEnd (passes profile) route hValidated hTrusted (ready ran) ran
  cases route with
  | checked =>
    obtain ⟨stream, lexed, ⟨_, lexes, _⟩,
      ast, parsed, ⟨domain, ⟨_, parses, _⟩, _⟩,
      pending, elaborated, _,
      admitted, accepted, _,
      mir, _, ⟨_, lowersCore, _⟩,
      memory, _, ⟨_, ⟨lowersMemory, _⟩, _⟩,
      ssa, _, ⟨_, ⟨buildsSSA, _⟩, _⟩,
      bir, _, ⟨_, ⟨buildsBIR, _⟩, _⟩,
      emitted, _, ⟨_, ⟨_, emitsLCB⟩, _⟩, last⟩ := corresponds
    change emitted = output at last
    subst emitted
    obtain ⟨tree, program, shape, decoded, sourceCore, coreProject⟩ :=
      registeredSlice0ParsedAdmitted_refines (passes profile) rfl rfl domain elaborated accepted
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at sourceCore coreProject
    exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
      compose sourceCore coreProject lowersCore.1 lowersCore.2.2.2.2.2
        lowersMemory buildsSSA buildsBIR emitsLCB⟩
  | unchecked =>
    obtain ⟨stream, lexed, ⟨_, lexes, _⟩,
      ast, parsed, ⟨domain, ⟨_, parses, _⟩, _⟩,
      pending, elaborated, _,
      prepared, eligible, _,
      core, typed, _,
      mir, _, ⟨_, ⟨_, lowersCore⟩, _⟩,
      memory, _, ⟨_, ⟨lowersMemory, _⟩, _⟩,
      ssa, _, ⟨_, ⟨buildsSSA, _⟩, _⟩,
      bir, _, ⟨_, ⟨buildsBIR, _⟩, _⟩,
      emitted, _, ⟨_, ⟨_, emitsLCB⟩, _⟩, last⟩ := corresponds
    change emitted = output at last
    subst emitted
    obtain ⟨tree, program, shape, decoded, sourceCore⟩ :=
      registeredSlice0Parsed_refines (passes profile) rfl domain elaborated eligible typed
    have coreProject :=
      registeredSlice0Parsed_project (passes profile) rfl domain elaborated eligible typed
    have astSource : ast.source = input := parses.1.trans lexes.1
    rw [astSource] at sourceCore coreProject
    exact ⟨stream, ast, tree, program, lexed, lexes, parsed, parses, shape, decoded,
      compose sourceCore coreProject lowersCore.1 lowersCore.2.2.2.2.2
        lowersMemory buildsSSA buildsBIR emitsLCB⟩

end Concrete.Slice0EndToEnd
