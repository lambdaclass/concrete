import Concrete.Certificate
import ConcreteChecks.StageInterfaces.Slice0EndToEnd

/-!
Non-vacuity of the LCB native antecedent.

The image conclusion of a registered LCB chain (`Concrete.Chain.ImagePost .lcb`) quantifies over
builds whose pinned handoff consumes the run's exact output (`Premises.RegistryLCBHandoffs`)
under the named LCB-path premises (`Premises.RegistryLCBPremises`, with
`ImageTheorem.ImagePremises`), and its launch and run obligations over environments satisfying
`ImageTheorem.LaunchReady` and `RunReady`. If any of those were uninhabited (an impossible field
in `ImagePremises`, a suppressed launch admission), the conclusion would hold vacuously.

Two production runs of the registered bundle exhibit it, evaluated by the kernel on the producer
route with the parse from the certified sparse engine as in `Slice0EndToEnd`, each with a body the
in-process LCB assembler accepts:

* `answer_native_antecedent`: the checked run of `fn main() -> u8 { return 20 + 22; }`, with the
  antecedent, launch and run conditions included;
* `trap_witness`: the unchecked run of `fn main() -> u8 { return 200 + 100; }`, which traps on
  overflow with status 134. The output observes exactly that trap, and so does the image of some
  build that satisfies the handoff and the premises, on a run-ready launch (`Witnesses`).

Both are instances of `witnesses`: the output's observation comes from
`Slice0EndToEnd.registered_refines`, and the image's from the registered output-to-image link
(`registered_lcb_image`, which is `Chain.lcb_outputImage`, the composer's LCB link) with
`Chain.lcb_sourceImage`. The profile's target is not one with a registered native reference (R-0754
registers aarch64-linux, `ConcreteChecks.NativeImage.ImageClaims`; R-0505 the others), so the native
models are a test reference: every view is the registered output's own LCB execution, which the
refinement theorem shows is never stuck and never diverges, so each premise is a reflexive
refinement and liveness holds.

`suppressed_launch_uninhabited` is the semantic control: with launch admission suppressed, no
environment satisfies the run conditions, so the witnesses' `RunReady` conjunct is exactly what
launch admission controls.

The LLVM claim's witnesses are in `LLVMNonvacuity`, at a reference interpretation of the emitted
bytes: no behavior of the registered one, the opaque `llvmBehaviors`, is provable until LLVM IR has a
defined semantics (R-0755).
-/

namespace ConcreteChecks.StageInterfaces.NativeNonvacuity

open Concrete Concrete.Contracts ConcreteSpec.Transition Concrete.ImageTheorem
open Concrete.Interfaces hiding Observation
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open Concrete.Chain (SourceProgram)
open ConcreteChecks.StageInterfaces.Slice0EndToEnd (source)

/-- A tool invocation of `role` in the test profile. -/
def pin (role : ToolRole) : ToolInvocation := ⟨role, "test", "test", []⟩

/-- The native image profile that selects the end-to-end check's LCB profile, with one invocation
of each LCB tool role. -/
def imageProfile : ImageTheorem.Profile :=
  ⟨.aarch64Macos, 8, 4096, 1000000,
    [pin .runtimeLowering, pin .bodyAssembler, pin .runtimeAssembler, pin .linker]⟩

/-! ## What a run's source program observes

Source facts of a registered run, at every profile: the LLVM witnesses use them too. The registered
parser is impractical to evaluate in the kernel, so, as in `Slice0EndToEnd`, the parse comes from the
certified sparse engine (`Parse.KernelEval.parserEntry_run_of_sparse`) and the kernel evaluates the
rest of the run (`Driver.afterParse`); `Driver.run_erase` identifies that run with the registered
pipeline's. The generic lemmas keep every conversion syntactic, so the kernel never evaluates the
parser. -/

abbrev sourceExecution := ConcreteSpec.Slice0Source.Execution

/-- The source program the registered front end reads from `input` observes exactly `o`. -/
def Observes {profile : Interfaces.Profile} (passes : Passes slice0 profile)
    (input : Source) (o : Observation) : Prop :=
  ∀ {claim : ConcreteSpec.Surface0.Program → Prop}, SourceProgram passes input claim →
    ∃ program, claim program ∧ ∀ o', sourceExecution.observes (input.project, program) o' ↔ o' = o

/-- What the source semantics observes of a parse tree's program. -/
def observationOf (input : Source)
    (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) : Option Observation :=
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => (Concrete.Elab.surfaceProgram tree).bind (Certificate.sourceObservation input.project)
  | .inr _ => none

/-- A source whose parse observes `o` has `o` as its program's only observation. -/
theorem observes_of_parse {profile : Interfaces.Profile} {passes : Passes slice0 profile}
    {input : Source} {stream : TokenStream}
    {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)} {o : Observation}
    (lexed : (registry passes).lexer.run input = .ok stream)
    (parsed : (registry passes).parser.run stream = .ok ast) (evaluated : observationOf input ast = some o) :
    Observes passes input o := by
  rintro claim ⟨stream', ast', tree, program, lexed', _, parsed', _, shape, decoded, holds⟩
  cases Except.ok.inj (lexed'.symm.trans lexed)
  cases Except.ok.inj (parsed'.symm.trans parsed)
  refine ⟨program, holds, fun o' => ConcreteSpec.Slice0Source.observes_iff.trans ?_⟩
  unfold observationOf at evaluated
  rw [shape] at evaluated
  dsimp only at evaluated
  rw [decoded] at evaluated
  change Certificate.sourceObservation input.project program = some o' ↔ o' = o
  rw [show Certificate.sourceObservation input.project program = some o from evaluated]
  exact ⟨fun same => (Option.some.inj same).symm, fun same => same ▸ rfl⟩

/-- A registered run whose lexer and parser runs are given is its run after the parse. -/
theorem pipeline_ran {slice : Slice} {profile : Interfaces.Profile}
    {passes : Passes slice profile} {route : Route} {input : Source}
    {stream : TokenStream}
    {ast : ConcreteSpec.StageInterface.Parsed
      ((ConcreteSpec.StageGrammar.sliceGrammar slice).value (ConcreteSpec.StageGrammar.sliceGrammar slice).start)}
    {out : BackendOutput profile}
    (lexed : (registry passes).lexer.run input = .ok stream)
    (parsed : (registry passes).parser.run stream = .ok ast)
    (after : Driver.afterParse passes route ast = .ok out) :
    (Registry.pipeline passes route).run input = .ok out := by
  have parsed : Concrete.ParserWork.parse slice stream = .ok ast := parsed
  rw [← Driver.run_erase]
  simp only [Driver.run, lexed, parsed, after, Except.mapError, bind, Except.bind]

/-! ### The checked program that exits -/

theorem answerLexRun (profile : Interfaces.Profile) :
    (registry (Concrete.Slice0EndToEnd.passes profile)).lexer.run source = .ok Slice0EndToEnd.stream :=
  ConcreteChecks.except_ok_of_isSome (x := Concrete.Lex.lexStream source) (by decide +kernel)

theorem answerParseRun (profile : Interfaces.Profile) :
    (registry (Concrete.Slice0EndToEnd.passes profile)).parser.run Slice0EndToEnd.stream =
      .ok Slice0EndToEnd.ast :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (ConcreteChecks.option_ok_of_isSome (by decide +kernel))

private theorem answerEvaluated :
    observationOf source Slice0EndToEnd.ast = some (.returned 42 ByteArray.empty) := by
  kernel_rfl

theorem answer_observes (profile : Interfaces.Profile) :
    Observes (Concrete.Slice0EndToEnd.passes profile) source (.returned 42 ByteArray.empty) :=
  observes_of_parse (answerLexRun profile) (answerParseRun profile) answerEvaluated

/-! ### The unchecked program that traps -/

def trapSource : Source :=
  ⟨Project.singleton mainSourcePath
    (SourceText.ofBytes "fn main() -> u8 { return 200 + 100; }".toUTF8.toList), ⟨0⟩, slice0⟩

private theorem trapLexed : (Concrete.Lex.lexStream trapSource).toOption.isSome = true := by
  decide +kernel

def trapStream : TokenStream := (Concrete.Lex.lexStream trapSource).toOption.get trapLexed

private theorem trapSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse trapStream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def trapAst : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse trapStream.parserView).2.bind (·.toOption)).get trapSparse

theorem trapLexRun (profile : Interfaces.Profile) :
    (registry (Concrete.Slice0EndToEnd.passes profile)).lexer.run trapSource = .ok trapStream :=
  ConcreteChecks.except_ok_of_isSome trapLexed

theorem trapParseRun (profile : Interfaces.Profile) :
    (registry (Concrete.Slice0EndToEnd.passes profile)).parser.run trapStream = .ok trapAst :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (ConcreteChecks.option_ok_of_isSome trapSparse)

private theorem trapObserved : (observationOf trapSource trapAst).isSome = true := by
  decide +kernel

/-- The source's observation, as the source semantics evaluates it. -/
def trapObservation : Observation := (observationOf trapSource trapAst).get trapObserved

/-- The observation is the overflow trap, with status 134 and a diagnostic. -/
theorem trapObservation_overflow :
    ∃ site stderr, trapObservation = .trapped 134 .overflow site stderr ∧ stderr ≠ ByteArray.empty := by
  have shape : (match trapObservation with
      | .trapped 134 .overflow _ stderr => !stderr.isEmpty
      | _ => false) = true := by
    decide +kernel
  split at shape
  · rename_i site stderr same
    exact ⟨site, stderr, same, fun empty => by subst empty; cases shape⟩
  · cases shape

theorem trap_observes (profile : Interfaces.Profile) :
    Observes (Concrete.Slice0EndToEnd.passes profile) trapSource trapObservation :=
  observes_of_parse (trapLexRun profile) (trapParseRun profile) (Option.some_get trapObserved).symm

/-! ## A test reference at one execution point

Every view of the test reference is one execution `s` at one point `a`, at any input. When `s`
is never stuck at `a`, its finite states are safe and its events permitted, every two views
refine each other, so every refinement premise holds; when it also never diverges it observes
something, so liveness holds. -/

section Reference

variable {A : Type} (s : Semantics A Empty) (a : A)

/-- Every view: `s` at `a`, at any input. -/
def view (B : Type) : Semantics B Empty := s.onInput fun _ => a

/-- The test reference: the process and the decoded machine are `s` at `a`, and every image's stack
demand is zero. -/
def reference (target : Concrete.Backend.LCB.Target) : TargetReference Unit target where
  process := view s a _
  Image := Unit
  decode := fun _ => some ()
  machine := view s a _
  stackDemand := fun _ => some 0

/-- The test native models: every view `s` at `a`, every launch condition admitted. -/
def models (profile : ImageTheorem.Profile) : NativeModels Unit profile (reference s a profile.target) where
  llvmModule := view s a _
  llvmWellFormed := fun _ => True
  lcbBodyAssembly := view s a _
  lcbAssembly := view s a _
  objectOperands := view s a _
  objects := view s a _
  linked := view s a _
  loaded := view s a _
  runtime := view s a _
  stackAdequate := fun _ _ _ => True
  launchAdmitted := fun _ _ => True
  osLive := fun _ _ => True
  stderrAndExitAvailable := fun _ _ => True

variable {s a}

/-- Every finite state of a never-stuck point is safe. -/
theorem stateSafe (safe : ProgramSafe s a)
    (progress : ∀ q, s.finite a q → ¬ s.safe a q → (∀ next, ¬ s.step a q next) ∧ ∀ o, ¬ s.result a q o) :
    ∀ q, s.finite a q → s.safe a q := fun q finite =>
  Classical.byContradiction fun notSafe => safe q ⟨finite, progress q finite notSafe⟩

/-- Any two views refine each other when every finite state is safe, every event permitted and
no state stuck. -/
theorem viewRefines (safe : ProgramSafe s a) (stateSafe : ∀ q, s.finite a q → s.safe a q)
    (permitted : ∀ q, s.finite a q → ∀ e ∈ s.trace a q, s.permitted a e)
    {B C : Type} (b : B) (c : C) : Refines (view s a B) (view s a C) b c :=
  ⟨fun q finite => ⟨stateSafe q finite, fun e he => ⟨permitted q finite e he, permitted q finite e he⟩,
      q, finite, stateSafe q finite, [], List.append_nil _⟩,
    fun q _ finite result => ⟨q, finite, result, rfl⟩,
    fun run divergent => ⟨run, divergent, fun _ => Iff.rfl⟩,
    fun q stuck => safe q stuck⟩

/-- The execution at its point refines every view. -/
theorem pointRefines (safe : ProgramSafe s a) (stateSafe : ∀ q, s.finite a q → s.safe a q)
    (permitted : ∀ q, s.finite a q → ∀ e ∈ s.trace a q, s.permitted a e)
    {C : Type} (c : C) : Refines s (view s a C) a c :=
  ⟨fun q finite => ⟨stateSafe q finite, fun e he => ⟨permitted q finite e he, permitted q finite e he⟩,
      q, finite, stateSafe q finite, [], List.append_nil _⟩,
    fun q _ finite result => ⟨q, finite, result, rfl⟩,
    fun run divergent => ⟨run, divergent, fun _ => Iff.rfl⟩,
    fun q stuck => safe q stuck⟩

/-- The image premises of the test models at every link inputs and image. -/
theorem imagePremises (safe : ProgramSafe s a) (stateSafe : ∀ q, s.finite a q → s.safe a q)
    (permitted : ∀ q, s.finite a q → ∀ e ∈ s.trace a q, s.permitted a e)
    (observes : ∃ o, s.observes a o) (profile : ImageTheorem.Profile)
    (inputs : List ByteArray) (image : ByteArray) :
    ImagePremises (models s a profile) inputs image where
  linker := viewRefines safe stateSafe permitted _ _
  decoder env _ := ⟨⟨(), rfl⟩, (viewRefines safe stateSafe permitted (image, env) (image, env)).1⟩
  decodedExecution env _ := (viewRefines safe stateSafe permitted (image, env) (image, env)).2
  decodedLiveness _ _ observed := observed
  loader _ _ := viewRefines safe stateSafe permitted _ _
  runtimeSafety _ _ := (viewRefines safe stateSafe permitted _ _).1
  trapRenderingSafety _ _ := (viewRefines safe stateSafe permitted _ _).1
  runtime _ _ := (viewRefines safe stateSafe permitted _ _).2
  trapRendering _ _ := (viewRefines safe stateSafe permitted _ _).2
  liveness _ _ _ _ := observes

end Reference

/-- Tools that accept every invocation, resolved to the empty binary. -/
def tools : NativeTools := ⟨fun _ _ _ _ => True, fun _ _ _ _ => True, fun _ _ _ _ => True,
  fun _ _ _ _ _ => True⟩

def resolve : ToolResolver := fun _ => some ByteArray.empty

/-- The build of the run's output whose body assembly is `assembly`. -/
def build (assembly : String) : Premises.RegistryLCBBuild :=
  ⟨"add88486a8582c48ee64f6e4a5814da4b6bc72d6",
    LeanCompilerBackend.Verified.compilerBuildIdentity, assembly.toUTF8, ByteArray.empty,
    ByteArray.empty, ByteArray.empty, [], ByteArray.empty⟩

/-- Some launch of `image` is ready to run, and on it the image's process observes exactly `o`. -/
def Exhibits {Env : Type} {profile : ImageTheorem.Profile} {platform : TargetReference Env profile.target}
    (n : NativeModels Env profile platform) (image : ByteArray) (o : Observation) : Prop :=
  ∃ env, RunReady n image env ∧ ∀ o', n.process.observes (image, env) o' ↔ o' = o

/-- An image that corresponds with a source program whose only observation is `o` exhibits `o` on
every run-ready launch. -/
theorem exhibits_of_sourceImage {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} {n : NativeModels Env profile platform} {image : ByteArray}
    {project : Project} {program : ConcreteSpec.Surface0.Program} {o : Observation} {env : Env}
    (corresponds : Premises.SourceImageObservations n project program image)
    (only : ∀ o', sourceExecution.observes (project, program) o' ↔ o' = o) (ready : RunReady n image env) :
    Exhibits n image o := by
  have only' : ∀ {o'}, n.process.observes (image, env) o' → o' = o :=
    fun ⟨q, finite, result⟩ => (only _).mp (corresponds.2.2.1 env ready q _ finite result)
  refine ⟨env, ready, fun o' => ⟨only', fun same => ?_⟩⟩
  obtain ⟨seen, observes⟩ := corresponds.2.2.2.2 ⟨o, (only o).mpr rfl⟩ env ready
  exact same ▸ only' observes ▸ observes

/-! ## The witness of one LCB run -/

/-- A run of the registered bundle on `route` at the test profile. -/
abbrev Run (route : Route) : Type :=
  Premises.NativeRun .lcb Concrete.Slice0EndToEnd.passes route imageProfile

/-- The LCB execution in a source's project. -/
abbrev execution (project : Project) : Semantics (LCBInput (Premises.RegistryLCBProfile imageProfile)) Empty :=
  LCBInput.Execution Empty project

/-- LCB execution is never stuck at a point where it is program-safe; its finite states are
then safe, and its events are runtime events, all permitted. -/
theorem lcbStateSafe {project : Project} {output : LCBInput (Premises.RegistryLCBProfile imageProfile)}
    (safe : ProgramSafe (execution project) output) :
    ∀ q, (execution project).finite output q → (execution project).safe output q :=
  stateSafe safe fun q _ notSafe =>
    ⟨fun next step => notSafe (.inl ⟨next, step⟩), fun o result => notSafe (.inr (by
      change Backend.lcbTerminalFor _ _ _ q = some o at result
      change (Backend.lcbTerminalFor _ _ _ q).isSome = true
      rw [result]
      rfl))⟩

theorem lcbPermitted (project : Project) (output : LCBInput (Premises.RegistryLCBProfile imageProfile)) :
    ∀ q, (execution project).finite output q →
      ∀ e ∈ (execution project).trace output q, (execution project).permitted output e := by
  intro _ _ e _
  cases e with
  | stderr _ => trivial
  | effect e => exact e.elim

/-- An output that refines a source program is never stuck and never diverges. -/
theorem lcb_total {project : Project} {program : ConcreteSpec.Surface0.Program}
    {output : LCBInput (Premises.RegistryLCBProfile imageProfile)}
    (refines : Concrete.Slice0EndToEnd.SourceLCBRefines project program output) :
    ProgramSafe (execution project) output ∧ ∀ run, ¬ (execution project).diverges output run :=
  have ⟨_, divergent, safe⟩ := refines.2 refines.1
  ⟨safe, fun run diverges =>
    have ⟨_, source, _⟩ := divergent run diverges
    ConcreteSpec.Slice0Source.not_diverges _ _ source⟩

private theorem pinnedRevision : pinnedLCBRevision = some (build "").revision := by
  unfold pinnedLCBRevision; rfl

/-- The claim of the LCB chain about `run` is not vacuous, with observation `o`: the output observes
exactly `o` in the input's project, and some build whose pinned handoff consumes it satisfies the
named LCB-path premises and has an image that exhibits exactly `o`. -/
def Witnesses {route : Route} (run : Run route) (o : Observation) : Prop :=
  (∀ o', (execution run.input.project).observes run.lcb o' ↔ o' = o) ∧
  ∃ (build : Premises.RegistryLCBBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
    (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver),
    Premises.RegistryLCBHandoffs imageProfile tools resolve run.lcb build ∧
    Premises.RegistryLCBPremises n run.input.project run.lcb build ∧
    Exhibits n build.image o

/-- Every run whose source program observes exactly `o` and whose body assembles in process is a
witness with `o`. -/
theorem witnesses {route : Route} (run : Run route) {o : Observation}
    (assembled : (Backend.EmitLCB.assemble run.lcb).toOption.isSome = true)
    (observed : Observes (Concrete.Slice0EndToEnd.passes (Premises.nativeProfile .lcb imageProfile)) run.input o) :
    Witnesses run o := by
  obtain ⟨program, refines, only⟩ := observed (Concrete.Slice0EndToEnd.registered_refines route run.ran)
  obtain ⟨safe, total⟩ := lcb_total refines
  have stateSafe := lcbStateSafe safe
  have permitted := lcbPermitted run.input.project run.lcb
  have observes := Concrete.Chain.observes_of_safe_of_not_diverges _ _ safe total
  have only' : ∀ {o'}, (execution run.input.project).observes run.lcb o' → o' = o :=
    fun ⟨q, finite, result⟩ =>
      have ⟨p, reached, finished, _⟩ := (refines.2 refines.1).1 q _ finite result
      (only _).mp ⟨p, reached, finished⟩
  have refl := fun {B C : Type} (b : B) (c : C) => viewRefines safe stateSafe permitted b c
  have point := fun {C : Type} (c : C) => pointRefines safe stateSafe permitted c
  let n := models (execution run.input.project) run.lcb imageProfile
  let built := build ((Backend.EmitLCB.assemble run.lcb).toOption.get assembled)
  have handoffs : Premises.RegistryLCBHandoffs imageProfile tools resolve run.lcb built :=
    ⟨pinnedRevision, rfl, ⟨_, ConcreteChecks.except_ok_of_isSome assembled, rfl⟩,
      ⟨pin .runtimeLowering, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
      ⟨pin .bodyAssembler, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
      ⟨pin .runtimeAssembler, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
      ⟨pin .linker, _, by unfold Profile.invocation; decide, rfl, trivial⟩⟩
  have premises : Premises.RegistryLCBPremises n run.input.project run.lcb built :=
    ⟨fun _ _ => point _, fun _ _ => point _, refl _ _, refl _ _, refl _ _,
      imagePremises safe stateSafe permitted observes _ _ _⟩
  obtain ⟨launch, maximal, progress⟩ :=
    Concrete.Slice0EndToEnd.registered_lcb_image route imageProfile run n tools resolve built handoffs premises
  refine ⟨fun o' => ⟨only', fun same => ?_⟩, built, Unit, _, n, tools, resolve, handoffs, premises,
    exhibits_of_sourceImage (Chain.lcb_sourceImage refines launch maximal progress) only
      (env := ()) ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩⟩
  obtain ⟨seen, shown⟩ := observes
  exact same ▸ only' shown ▸ shown

/-! ## The two production runs -/

set_option maxRecDepth 100000 in
private theorem answerAfter : (Driver.afterParse (Concrete.Slice0EndToEnd.passes
    (Premises.nativeProfile .lcb imageProfile)) .checked Slice0EndToEnd.ast).toOption.isSome = true := by
  decide +kernel

/-- The registered checked run of the answer source at the test profile. -/
def answerRun : Run .checked :=
  ⟨source, _, pipeline_ran (answerLexRun _) (answerParseRun _) (ConcreteChecks.except_ok_of_isSome answerAfter)⟩

set_option maxRecDepth 100000 in
private theorem answerAssembles : (Backend.EmitLCB.assemble answerRun.lcb).toOption.isSome = true := by
  decide +kernel

/-- **The LCB native antecedent is inhabited for a concrete production run**: some build whose
pinned handoff consumes the run's exact output satisfies the named LCB-path premises, and some
environment satisfies the run conditions (hence the launch conditions). -/
theorem answer_native_antecedent :
    ∃ (build : Premises.RegistryLCBBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
      (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver) (env : Env),
      Premises.RegistryLCBHandoffs imageProfile tools resolve answerRun.lcb build ∧
      Premises.RegistryLCBPremises n answerRun.input.project answerRun.lcb build ∧
      RunReady n build.image env :=
  have ⟨_, build, Env, platform, n, tools, resolve, handoffs, premises, env, ready, _⟩ :=
    witnesses answerRun answerAssembles (answer_observes _)
  ⟨build, Env, platform, n, tools, resolve, env, handoffs, premises, ready⟩

set_option maxRecDepth 100000 in
private theorem trapAfter : (Driver.afterParse (Concrete.Slice0EndToEnd.passes
    (Premises.nativeProfile .lcb imageProfile)) .unchecked trapAst).toOption.isSome = true := by
  decide +kernel

/-- The registered unchecked run of the overflowing source at the test profile. -/
def trapRun : Run .unchecked :=
  ⟨trapSource, _, pipeline_ran (trapLexRun _) (trapParseRun _) (ConcreteChecks.except_ok_of_isSome trapAfter)⟩

set_option maxRecDepth 100000 in
private theorem trapAssembles : (Backend.EmitLCB.assemble trapRun.lcb).toOption.isSome = true := by
  decide +kernel

/-- **An unchecked LCB program that traps.** -/
theorem trap_witness : ∃ site stderr, Witnesses trapRun (.trapped 134 .overflow site stderr) := by
  obtain ⟨site, stderr, same, _⟩ := trapObservation_overflow
  exact ⟨site, stderr, same ▸ witnesses trapRun trapAssembles (trap_observes _)⟩

/-- **Suppressed launch** (semantic control): with launch admission suppressed, no environment
satisfies the run conditions of the test models at any image. -/
theorem suppressed_launch_uninhabited (image : ByteArray) (env : Unit) :
    ¬ RunReady (profile := imageProfile)
      (platform := reference (execution answerRun.input.project) answerRun.lcb imageProfile.target)
      { models (execution answerRun.input.project) answerRun.lcb imageProfile with
        launchAdmitted := fun _ _ => False } image env :=
  fun ⟨⟨_, _, _, never⟩, _⟩ => never

end ConcreteChecks.StageInterfaces.NativeNonvacuity
