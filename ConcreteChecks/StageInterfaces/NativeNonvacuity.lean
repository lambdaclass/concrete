import ConcreteChecks.StageInterfaces.Slice0EndToEnd

/-!
Non-vacuity of the LCB native antecedent.

The image conclusion of a registered LCB chain (`Concrete.Chain.ImagePost .lcb`) quantifies over
builds whose pinned handoff consumes the run's exact output (`Premises.RegistryLCBHandoffs`)
under the named LCB-path premises (`Premises.RegistryLCBPremises`, with
`ImageTheorem.ImagePremises`), and its launch and run obligations over environments satisfying
`ImageTheorem.LaunchReady` and `RunReady`. If any of those were uninhabited (an impossible field
in `ImagePremises`, a suppressed launch admission), the conclusion would hold vacuously.

`answer_native_antecedent` exhibits the antecedent, launch and run conditions included, for a
concrete production run: the registered checked run of `fn main() -> u8 { return 20 + 22; }`
through the reference bundle (`answerRan`, evaluated by the kernel on the producer route, with
the parse from the certified sparse engine as in `Slice0EndToEnd`), whose body the in-process
LCB assembler accepts. Its target is not one with a registered native reference (R-0754 registers
aarch64-linux, `ConcreteChecks.NativeImage.ImageClaims`; R-0505 the others), so the native models are
a test reference: every view is the registered output's own LCB execution, which the run's
refinement theorem (`Slice0EndToEnd.registered_refines`) shows is never stuck and never
diverges, so each premise is a reflexive refinement and liveness holds.

`suppressed_launch_uninhabited` is the semantic control: with launch admission suppressed, no
environment satisfies the run conditions, so the witness's `RunReady` conjunct is exactly what
launch admission controls.

The LLVM antecedent has no such witness: `P_llvm_module_semantics`
(`Premises.RegistryLLVMModuleBehaviors`) requires an interpreted behavior of the opaque
`llvmBehaviors` for every finite module execution, and an opaque predicate has no provable
instance. That witness stays with ISS-0159, which no longer covers an LCB image gap: the LCB
output-to-image link is proved (`Concrete.Chain.lcb_outputImage`).
-/

namespace ConcreteChecks.StageInterfaces.NativeNonvacuity

open Concrete Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces Concrete.ImageTheorem
open ConcreteChecks.StageInterfaces.Slice0EndToEnd (source)

/-- A tool invocation of `role` in the test profile. -/
def pin (role : ToolRole) : ToolInvocation := ⟨role, "test", "test", []⟩

/-- The native image profile that selects the end-to-end check's LCB profile, with one invocation
of each LCB tool role. -/
def imageProfile : ImageTheorem.Profile :=
  ⟨.aarch64Macos, 8, 4096, 1000000,
    [pin .runtimeLowering, pin .bodyAssembler, pin .runtimeAssembler, pin .linker]⟩

/-! ## The registered run of the answer source

The registered parser is impractical to evaluate in the kernel, so, as in `Slice0EndToEnd`, the
parse comes from the certified sparse engine (`Parse.KernelEval.parserEntry_run_of_sparse`) and
the kernel evaluates the rest of the run (`Driver.afterParse`) and the in-process assembler on its
output. `Driver.run_erase` identifies that run with the registered pipeline's (`answerRan`). The
generic lemmas below keep every conversion syntactic, so the kernel never evaluates the parser. -/

universe u v in
private theorem ok_of_isSome {ε : Type u} {α : Type v} {x : Except ε α} (h : x.toOption.isSome = true) :
    x = .ok (x.toOption.get h) := by
  cases x with
  | error _ => cases h
  | ok _ => rfl

private theorem some_ok_of_isSome {ε α : Type} {x : Option (Except ε α)}
    (h : (x.bind (·.toOption)).isSome = true) :
    x = some (.ok ((x.bind (·.toOption)).get h)) := by
  cases x with
  | none => cases h
  | some result =>
    cases result with
    | error _ => cases h
    | ok _ => rfl

/-- A registered run whose lexer and parser runs are given is its run after the parse. -/
private theorem pipeline_ran {slice : ConcreteSpec.StageInterface.Slice} {profile : Interfaces.Profile}
    {passes : Passes slice profile} {route : Route} {input : ConcreteSpec.StageInterface.Source}
    {stream : ConcreteSpec.StageInterface.TokenStream}
    {ast : ConcreteSpec.StageInterface.Parsed
      ((ConcreteSpec.StageGrammar.sliceGrammar slice).value (ConcreteSpec.StageGrammar.sliceGrammar slice).start)}
    {out : BackendOutput profile}
    (lexed : (registry passes).lexer.run input = .ok stream)
    (parsed : (registry passes).parser.run stream = .ok ast)
    (after : Driver.afterParse passes route ast = .ok out) :
    (Registry.pipeline passes route).run input = .ok out := by
  rw [← Driver.run_erase]
  simp only [Driver.run, lexed, parsed, after, Except.mapError, bind, Except.bind]

private abbrev bundle := Concrete.Slice0EndToEnd.passes Slice0EndToEnd.profile

private theorem lexRun : (registry bundle).lexer.run source = .ok Slice0EndToEnd.stream :=
  ok_of_isSome (by decide +kernel)

private theorem parseRun : (registry bundle).parser.run Slice0EndToEnd.stream = .ok Slice0EndToEnd.ast :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (some_ok_of_isSome (by decide +kernel))

set_option maxRecDepth 100000 in
private theorem afterOk : (Driver.afterParse bundle .checked Slice0EndToEnd.ast).toOption.isSome = true := by
  decide +kernel

/-- The registered output of the checked run of the answer source. -/
def answerOutput : LCBInput (Premises.RegistryLCBProfile imageProfile) :=
  (Driver.afterParse bundle .checked Slice0EndToEnd.ast).toOption.get afterOk

/-- The registered pipeline's run of the answer source writes `answerOutput`. -/
theorem answerRan :
    (Registry.pipeline (Concrete.Slice0EndToEnd.passes (Premises.nativeProfile .lcb imageProfile)) .checked).run
      source = .ok answerOutput :=
  pipeline_ran lexRun parseRun (ok_of_isSome afterOk)

/-- The registered checked run of the answer source at the test profile. -/
def answerRun : Premises.NativeRun .lcb Concrete.Slice0EndToEnd.passes .checked imageProfile :=
  ⟨source, answerOutput, answerRan⟩

set_option maxRecDepth 100000 in
private theorem assembleOk : (Backend.EmitLCB.assemble answerOutput).toOption.isSome = true := by
  decide +kernel

/-- The registered output's body assembles in process (`EmitLCB.assemble`). -/
private theorem assembled : ∃ assembly, Backend.EmitLCB.assemble answerRun.lcb = .ok assembly :=
  ⟨_, ok_of_isSome assembleOk⟩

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

/-! ## The registered output's execution -/

/-- The LCB execution in the source's project. -/
abbrev execution : Semantics (LCBInput (Premises.RegistryLCBProfile imageProfile)) Empty :=
  LCBInput.Execution Empty source.project

/-- LCB execution is never stuck at a point where it is program-safe; its finite states are
then safe, and its events are runtime events, all permitted. -/
theorem lcbStateSafe {output : LCBInput (Premises.RegistryLCBProfile imageProfile)}
    (safe : ProgramSafe execution output) : ∀ q, execution.finite output q → execution.safe output q :=
  stateSafe safe fun q _ notSafe =>
    ⟨fun next step => notSafe (.inl ⟨next, step⟩), fun o result => notSafe (.inr (by
      change Backend.lcbTerminalFor _ _ _ q = some o at result
      change (Backend.lcbTerminalFor _ _ _ q).isSome = true
      rw [result]
      rfl))⟩

theorem lcbPermitted (output : LCBInput (Premises.RegistryLCBProfile imageProfile)) :
    ∀ q, execution.finite output q → ∀ e ∈ execution.trace output q, execution.permitted output e := by
  intro _ _ e _
  cases e with
  | stderr _ => trivial
  | effect e => exact e.elim

/-- The run's refinement theorem: the output's execution is never stuck and never diverges. -/
theorem facts : ProgramSafe execution answerRun.lcb ∧
    ∀ run, ¬ execution.diverges answerRun.lcb run := by
  obtain ⟨_, _, _, program, _, _, _, _, _, _, safe, refinement⟩ :=
    Concrete.Slice0EndToEnd.registered_refines .checked answerRan
  obtain ⟨_, divergent, targetSafe⟩ := refinement safe
  refine ⟨targetSafe, fun run diverges => ?_⟩
  obtain ⟨matching, sourceDiverges, _⟩ := divergent run diverges
  exact ConcreteSpec.Slice0Source.not_diverges _ matching sourceDiverges

/-! ## The witness -/

private theorem pinnedRevision : pinnedLCBRevision = some (build "").revision := by
  unfold pinnedLCBRevision; rfl

/-- **The LCB native antecedent is inhabited for a concrete production run**: some build whose
pinned handoff consumes the run's exact output satisfies the named LCB-path premises, and some
environment satisfies the run conditions (hence the launch conditions). -/
theorem answer_native_antecedent :
    ∃ (build : Premises.RegistryLCBBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
      (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver) (env : Env),
      Premises.RegistryLCBHandoffs imageProfile tools resolve answerRun.lcb build ∧
      Premises.RegistryLCBPremises n answerRun.input.project answerRun.lcb build ∧
      RunReady n build.image env := by
  obtain ⟨assembly, assembledOk⟩ := assembled
  obtain ⟨safe, total⟩ := facts
  have stateSafe := lcbStateSafe safe
  have permitted := lcbPermitted answerRun.lcb
  have observes := Concrete.Chain.observes_of_safe_of_not_diverges _ _ safe total
  have refl := fun {B C : Type} (b : B) (c : C) => viewRefines safe stateSafe permitted b c
  refine ⟨build assembly, Unit, reference execution answerRun.lcb imageProfile.target,
    models execution answerRun.lcb imageProfile, tools, resolve, (), ?_, ?_,
    ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩⟩
  · exact ⟨pinnedRevision, rfl, ⟨assembly, assembledOk, rfl⟩, ⟨pin .runtimeLowering, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
      ⟨pin .bodyAssembler, _, by unfold Profile.invocation; decide, rfl, trivial⟩, ⟨pin .runtimeAssembler, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
      ⟨pin .linker, _, by unfold Profile.invocation; decide, rfl, trivial⟩⟩
  · have point := fun {C : Type} (c : C) => pointRefines safe stateSafe permitted c
    exact ⟨fun _ _ => point _, fun _ _ => point _, refl _ _, refl _ _,
      refl _ _, imagePremises safe stateSafe permitted observes _ _ _⟩

/-- **Suppressed launch** (semantic control): with launch admission suppressed, no environment
satisfies the run conditions of the test models at any image. -/
theorem suppressed_launch_uninhabited (image : ByteArray) (env : Unit) :
    ¬ RunReady (profile := imageProfile) (platform := reference execution answerRun.lcb imageProfile.target)
      { models execution answerRun.lcb imageProfile with launchAdmitted := fun _ _ => False } image env :=
  fun ⟨⟨_, _, _, never⟩, _⟩ => never

end ConcreteChecks.StageInterfaces.NativeNonvacuity
