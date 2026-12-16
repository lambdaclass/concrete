import Concrete.Certificate
import ConcreteChecks.StageInterfaces.NativeNonvacuity

/-!
Non-vacuity of the LLVM chain's claim (ISS-0156; docs/decisions.md, before-slice-1 item 3).

Two production runs of the registered bundle on an LLVM profile, evaluated by the kernel on the
producer route: the checked route on `fn main() -> u8 { return 20 + 22; }`, which returns 42
(`answerRun`), and the unchecked route on `fn main() -> u8 { return 200 + 100; }`, which traps on
overflow with status 134 (`trapRun`). `answer_witness` and `trap_witness` state, for each
(`Witnesses`), at one interpretation of the emitted bytes:

* the run's own BIR, on which the registered emitter returned the run's output, satisfies the
  printer contract with that output (`PrintsUnder`), the instance of the printer premise that the
  source-to-LLVM theorem uses;
* the exact module pair has that observation, so the module endpoint speaks of it;
* some build whose pinned handoff consumes the module pair satisfies the named LLVM-path premises,
  and a run-ready launch of its image exists, on which the image observes exactly that
  observation. It is derived through `Chain.llvm_sourceImage`, the theorem the chain's native
  endpoint uses.

**What the witnesses do not exhibit.** The registered premises are stated at the opaque
`llvmBehaviors`. Lean can prove no behavior of an opaque predicate, so neither the printer premise
`Premises.P_registered_print` nor `Premises.RegistryLLVMModuleBehaviors` has a provable instance at
it. The witnesses therefore take the interpretation that reads the run's bytes as the BIR they were
printed from (`interpretation`), through the same theorems, which hold at every interpretation
(`SourceBIRRefines.llvm`, `Chain.llvm_sourceImage`). An instance at the registered interpretation needs
the defined LLVM semantics of R-0755. The native models are a test reference, as in
`NativeNonvacuity`: every view is the BIR's own execution. No clause needs a checked LLVM image.

**Controls.** `suppressed_launch` keeps every premise and suppresses launch admission: no launch
is ready, so the exhibited observation is gone. `wrong_printer_refused` hands the trap program's
modules to the checked program's BIR: at the interpretation under which those modules are printed
correctly from their own BIR, the contract fails at the other BIR, and so does the
source-to-LLVM conclusion.
-/

namespace ConcreteChecks.StageInterfaces.LLVMNonvacuity

open Concrete Concrete.Contracts ConcreteSpec.Transition Concrete.ImageTheorem
open Concrete.Interfaces hiding Observation
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open Concrete.Slice0EndToEnd (LLVMInterpretation PrintsUnder SourceBIRRefines SourceLLVMRefinesUnder)
open Concrete.Chain (SourceProgram)
open NativeNonvacuity (pin view reference models stateSafe viewRefines imagePremises tools resolve)

/-- The native image profile of the two runs, with one invocation of each LLVM tool role. -/
def imageProfile : ImageTheorem.Profile :=
  ⟨.aarch64Macos, 8, 4096, 1000000, [pin .llvmComponentObject, pin .llvmLauncherObject, pin .linker]⟩

abbrev profile : Interfaces.Profile := Premises.nativeProfile .llvm imageProfile

abbrev bundle : Passes slice0 profile := Concrete.Slice0EndToEnd.passes profile

/-- A run of the registered bundle on `route` at the test profile. -/
abbrev Run (route : Route) : Type :=
  Premises.NativeRun .llvm Concrete.Slice0EndToEnd.passes route imageProfile

abbrev Program : Type := BIR (sliceLoweringLanguage slice0) profile

abbrev execution : Semantics Program Empty := BIR.Execution (language := sliceLanguage slice0)

abbrev sourceExecution := ConcreteSpec.Slice0Source.Execution

/-! ## The interpretation of one printed pair -/

/-- The bytes of `output` read as the BIR they were printed from; no other bytes have a behavior. -/
def interpretation (bir : Program) (output : LLVMInput profile) : LLVMInterpretation :=
  fun bytes behavior => bytes = output.packageBytes ∧
    match behavior with
    | .terminates o trace => ∃ q, execution.finite bir q ∧ execution.result bir q o ∧ execution.trace bir q = trace
    | .diverges trace => ∃ run, execution.diverges bir run ∧
        SameInfiniteTrace (fun i => execution.trace bir (run i)) trace
    | .wrong => ∃ q, execution.stuck bir q

theorem interpretation_prints (bir : Program) (output : LLVMInput profile) :
    PrintsUnder (interpretation bir output) bir output := by
  intro safe behavior occurs
  cases behavior with
  | terminates | diverges => exact occurs.2
  | wrong => exact occurs.2.elim safe

/-- From every finite state of a program that is never stuck and never diverges, a result is
reachable: otherwise the state starts an infinite execution, which its path from the start
extends to a divergence. -/
theorem reaches_result {A E : Type} (s : Semantics A E) (a : A) (safe : ProgramSafe s a)
    (total : ∀ run, ¬ s.diverges a run) {q : s.State} (finite : s.finite a q) :
    ∃ q' o, Steps (s.step a) q q' ∧ s.result a q' o := by
  apply Classical.byContradiction
  intro none
  have finite' : ∀ {q'}, Steps (s.step a) q q' → s.finite a q' := fun path =>
    let ⟨start, initial, before⟩ := finite
    ⟨start, initial, before.append path⟩
  have next : ∀ p : {q' // Steps (s.step a) q q'}, ∃ p' : {q' // Steps (s.step a) q q'}, s.step a p.1 p'.1 := by
    intro ⟨p, path⟩
    apply Classical.byContradiction
    intro noStep
    exact safe p ⟨finite' path, fun p' step => noStep ⟨⟨p', path.append (.cons step (.nil _))⟩, step⟩,
      fun o result => none ⟨p, o, path, result⟩⟩
  let run : Nat → {q' // Steps (s.step a) q q'} :=
    fun i => Nat.rec ⟨q, .nil _⟩ (fun _ p => Classical.choose (next p)) i
  have infinite : ∃ run : Nat → s.State, run 0 = q ∧ ∀ i, s.step a (run i) (run (i + 1)) :=
    ⟨fun i => (run i).1, rfl, fun i => Classical.choose_spec (next (run i))⟩
  obtain ⟨start, initial, before⟩ := finite
  have prepend : ∀ {p r : s.State}, Steps (s.step a) p r →
      (∃ run : Nat → s.State, run 0 = r ∧ ∀ i, s.step a (run i) (run (i + 1))) →
      ∃ run : Nat → s.State, run 0 = p ∧ ∀ i, s.step a (run i) (run (i + 1)) := by
    intro p r path
    induction path with
    | nil => exact id
    | cons step _ ih =>
      intro tail
      obtain ⟨run, begins, steps⟩ := ih tail
      refine ⟨fun | 0 => _ | i + 1 => run i, rfl, fun i => ?_⟩
      cases i with
      | zero =>
        change s.step a _ (run 0)
        rw [begins]
        exact step
      | succ i => exact steps i
  obtain ⟨run, begins, steps⟩ := prepend before infinite
  exact total run ⟨begins ▸ initial, steps⟩

/-- A state's trace is a prefix of the trace of every state it reaches. -/
theorem trace_prefix {A E : Type} (s : Semantics A E) (a : A) {q q' : s.State}
    (path : Steps (s.step a) q q') : TracePrefix (s.trace a q) (s.trace a q') := by
  induction path with
  | nil => exact ⟨[], List.append_nil _⟩
  | cons step _ ih =>
    obtain ⟨first, grows⟩ := s.traceGrows a _ _ step
    obtain ⟨rest, same⟩ := ih
    exact ⟨first ++ rest, by rw [← List.append_assoc, grows, same]⟩

/-! ## The test models of one printed pair -/

/-- The test models over a BIR, with launch admission `admitted`. -/
def admitting (admitted : ByteArray → Unit → Prop) (bir : Program) :
    NativeModels Unit imageProfile (reference execution bir imageProfile.target) :=
  { models execution bir imageProfile with launchAdmitted := admitted }

/-- The build of a module pair by the test tools. -/
def build : Premises.RegistryLLVMBuild := ⟨ByteArray.empty, ByteArray.empty, [], ByteArray.empty⟩

theorem handoffs (output : LLVMInput profile) :
    Premises.RegistryLLVMHandoffs imageProfile tools resolve output build :=
  ⟨⟨pin .llvmComponentObject, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
    ⟨pin .llvmLauncherObject, _, by unfold Profile.invocation; decide, rfl, trivial⟩,
    ⟨pin .linker, _, by unfold Profile.invocation; decide, rfl, trivial⟩⟩

/-- The named LLVM-path premises hold of the test models whatever launches they admit, when the BIR
is never stuck and never diverges. -/
theorem premises (admitted : ByteArray → Unit → Prop) {bir : Program} (output : LLVMInput profile)
    (safe : ProgramSafe execution bir) (total : ∀ run, ¬ execution.diverges bir run) :
    Premises.RegistryLLVMPremisesUnder (interpretation bir output) (admitting admitted bir) output build := by
  have states : ∀ q, execution.finite bir q → execution.safe bir q := stateSafe safe fun q _ notSafe =>
    ⟨fun next step => notSafe (.inr ⟨next, step⟩), fun o result => notSafe (.inl (Option.isSome_iff_exists.mpr ⟨o, result⟩))⟩
  have permitted : ∀ q, execution.finite bir q → ∀ e ∈ execution.trace bir q, execution.permitted bir e :=
    fun _ _ _ _ => trivial
  have refl := fun {B C : Type} (b : B) (c : C) => viewRefines safe states permitted b c
  have base := imagePremises safe states permitted
    (Chain.observes_of_safe_of_not_diverges _ _ safe total) imageProfile build.linkInputs build.image
  have ready : RunReady (models execution bir imageProfile) build.image () :=
    ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩
  refine ⟨trivial, ⟨fun q finite => ⟨states q finite, permitted q finite, ?_⟩,
    fun q o finite result => ⟨rfl, q, finite, result, rfl⟩,
    fun run divergent => (total run divergent).elim, fun q stuck => (safe q stuck).elim⟩,
    fun _ => refl _ _, refl _ _, ?_⟩
  · obtain ⟨q', o, path, result⟩ := reaches_result _ _ safe total finite
    obtain ⟨start, initial, before⟩ := finite
    exact ⟨.terminates o (execution.trace bir q'), ⟨rfl, q', ⟨start, initial, before.append path⟩, result, rfl⟩,
      trace_prefix _ _ path⟩
  · exact { linker := base.linker
            decoder := fun env _ => base.decoder env ready.1
            decodedExecution := fun env _ => base.decodedExecution env ready
            decodedLiveness := fun env _ => base.decodedLiveness env ready
            loader := fun env _ => base.loader env ready.1
            runtimeSafety := fun env _ => base.runtimeSafety env ready.1
            trapRenderingSafety := fun env _ => base.trapRenderingSafety env ready.1
            runtime := fun env _ => base.runtime env ready
            trapRendering := fun env _ => base.trapRendering env ready
            liveness := fun env _ => base.liveness env ready }

/-! ## The witness of one run -/

/-- Some launch of `image` is ready to run, and on it the image's process observes exactly `o`. -/
def Exhibits {Env : Type} {platform : TargetReference Env imageProfile.target}
    (n : NativeModels Env imageProfile platform) (image : ByteArray) (o : Observation) : Prop :=
  ∃ env, RunReady n image env ∧ ∀ o', n.process.observes (image, env) o' ↔ o' = o

/-- The claim of the LLVM chain about `run` is not vacuous, with observation `o` (the module
docstring states the conjuncts). -/
def Witnesses {route : Route} (run : Run route) (o : Observation) : Prop :=
  ∃ (bir : Program) (interpreted : LLVMInterpretation),
    (registry bundle).emit.run bir = .ok run.llvm ∧
    PrintsUnder interpreted bir run.llvm ∧
    (∃ trace, interpreted run.llvm.packageBytes (.terminates o trace)) ∧
    ∃ (build : Premises.RegistryLLVMBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
      (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver),
      Premises.RegistryLLVMHandoffs imageProfile tools resolve run.llvm build ∧
      Premises.RegistryLLVMPremisesUnder interpreted n run.llvm build ∧
      Exhibits n build.image o

/-- The program the registered front end reads from `input` observes exactly `o`. -/
def Observes (input : Source) (o : Observation) : Prop :=
  ∀ {claim : ConcreteSpec.Surface0.Program → Prop}, SourceProgram bundle input claim →
    ∃ program, claim program ∧ ∀ o', sourceExecution.observes (input.project, program) o' ↔ o' = o

/-- A BIR that refines a source program is never stuck and never diverges. -/
theorem bir_total {project : Project} {program : ConcreteSpec.Surface0.Program} {bir : Program}
    (refines : SourceBIRRefines project program bir) :
    ProgramSafe execution bir ∧ ∀ run, ¬ execution.diverges bir run :=
  have ⟨_, divergent, safe⟩ := refines.2 refines.1
  ⟨safe, fun run diverges =>
    have ⟨_, source, _⟩ := divergent run diverges
    ConcreteSpec.Slice0Source.not_diverges _ _ source⟩

/-- A BIR that refines a source program whose only observation is `o`: its test models, with every
launch admitted, exhibit exactly `o`. Through `Chain.llvm_sourceImage` at the printed pair. -/
theorem exhibits {project : Project} {program : ConcreteSpec.Surface0.Program} {bir : Program}
    {o : Observation} (output : LLVMInput profile) (refines : SourceBIRRefines project program bir)
    (only : ∀ o', sourceExecution.observes (project, program) o' ↔ o' = o) :
    Exhibits (admitting (fun _ _ => True) bir) build.image o := by
  obtain ⟨safe, total⟩ := bir_total refines
  have image := Chain.llvm_sourceImage (refines.llvm (interpretation_prints bir output))
    (premises (fun _ _ => True) output safe total)
  have ready : RunReady (admitting (fun _ _ => True) bir) build.image () :=
    ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩
  have only' : ∀ {o'}, (admitting (fun _ _ => True) bir).process.observes (build.image, ()) o' → o' = o :=
    fun ⟨q, finite, result⟩ => (only _).mp (image.2.2.1 () ready q _ finite result)
  refine ⟨(), ready, fun o' => ⟨only', fun same => ?_⟩⟩
  obtain ⟨seen, observes⟩ := image.2.2.2.2 ⟨o, (only o).mpr rfl⟩ () ready
  exact same ▸ only' observes ▸ observes

/-- The module pair printed from a BIR has every observation the BIR's test process has. -/
theorem interpreted_of_exhibits {bir : Program} {o : Observation} (output : LLVMInput profile)
    (shown : Exhibits (admitting (fun _ _ => True) bir) build.image o) :
    ∃ trace, interpretation bir output output.packageBytes (.terminates o trace) :=
  have ⟨_, _, observes⟩ := shown
  have ⟨q, finite, result⟩ := (observes o).mpr rfl
  ⟨_, rfl, q, finite, result, rfl⟩

/-- Every run of the bundle whose source program observes exactly `o` is a witness with `o`. -/
theorem witnesses {route : Route} (run : Run route) {o : Observation} (observed : Observes run.input o) :
    Witnesses run o := by
  obtain ⟨bir, emitted, _, _, source⟩ := Concrete.Slice0EndToEnd.registered_refines_bir route run.ran
  obtain ⟨program, refines, only⟩ := observed source
  obtain ⟨safe, total⟩ := bir_total refines
  have shown := exhibits run.llvm refines only
  exact ⟨bir, interpretation bir run.llvm, emitted, interpretation_prints bir run.llvm,
    interpreted_of_exhibits run.llvm shown, build, Unit, _, admitting (fun _ _ => True) bir, tools, resolve,
    handoffs _, premises _ run.llvm safe total, shown⟩

/-! ## The two production runs

The registered parser is impractical to evaluate in the kernel, so, as in `NativeNonvacuity`, the
parse comes from the certified sparse engine and the kernel evaluates the rest of the run. -/

/-- The single-file source with text `text`. -/
def sourceOf (text : String) : Source :=
  ⟨Project.singleton mainSourcePath (SourceText.ofBytes text.toUTF8.toList), ⟨0⟩, slice0⟩

/-- What the source semantics observes of a parse tree's program. -/
def observationOf (input : Source)
    (ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)) : Option Observation :=
  match cast (sliceGrammarStartShape slice0) ast.tree with
  | .inl tree => (Concrete.Elab.surfaceProgram tree).bind (Certificate.sourceObservation input.project)
  | .inr _ => none

/-- A source whose parse observes `o` has `o` as its program's only observation. -/
theorem observes_of_parse {input : Source} {stream : TokenStream}
    {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)} {o : Observation}
    (lexed : (registry bundle).lexer.run input = .ok stream)
    (parsed : (registry bundle).parser.run stream = .ok ast) (evaluated : observationOf input ast = some o) :
    Observes input o := by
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
private theorem pipeline_ran {route : Route} {input : Source} {stream : TokenStream}
    {ast : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start)} {out : BackendOutput profile}
    (lexed : (registry bundle).lexer.run input = .ok stream)
    (parsed : (registry bundle).parser.run stream = .ok ast)
    (after : Driver.afterParse bundle route ast = .ok out) :
    (Registry.pipeline bundle route).run input = .ok out := by
  rw [← Driver.run_erase]
  simp only [Driver.run, lexed, parsed, after, Except.mapError, bind, Except.bind]

/-! ### The checked program that exits -/

def answerSource : Source := sourceOf "fn main() -> u8 { return 20 + 22; }"

private theorem answerLexed : (Concrete.Lex.lexStream answerSource).toOption.isSome = true := by
  decide +kernel

def answerStream : TokenStream := (Concrete.Lex.lexStream answerSource).toOption.get answerLexed

private theorem answerSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse answerStream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def answerAst : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse answerStream.parserView).2.bind (·.toOption)).get answerSparse

private theorem answerLexRun : (registry bundle).lexer.run answerSource = .ok answerStream :=
  ConcreteChecks.except_ok_of_isSome answerLexed

private theorem answerParseRun : (registry bundle).parser.run answerStream = .ok answerAst :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (ConcreteChecks.option_ok_of_isSome answerSparse)

set_option maxRecDepth 100000 in
private theorem answerAfter : (Driver.afterParse bundle .checked answerAst).toOption.isSome = true := by
  decide +kernel

/-- The registered checked run of the answer source on the LLVM profile. -/
def answerRun : Run .checked :=
  ⟨answerSource, (Driver.afterParse bundle .checked answerAst).toOption.get answerAfter,
    pipeline_ran answerLexRun answerParseRun (ConcreteChecks.except_ok_of_isSome answerAfter)⟩

private theorem answerEvaluated :
    observationOf answerSource answerAst = some (.returned 42 ByteArray.empty) := by
  kernel_rfl

theorem answer_observes : Observes answerRun.input (.returned 42 ByteArray.empty) :=
  observes_of_parse answerLexRun answerParseRun answerEvaluated

/-- **A checked program that exits.** -/
theorem answer_witness : Witnesses answerRun (.returned 42 ByteArray.empty) :=
  witnesses answerRun answer_observes

/-! ### The unchecked program that traps -/

def trapSource : Source := sourceOf "fn main() -> u8 { return 200 + 100; }"

private theorem trapLexed : (Concrete.Lex.lexStream trapSource).toOption.isSome = true := by
  decide +kernel

def trapStream : TokenStream := (Concrete.Lex.lexStream trapSource).toOption.get trapLexed

private theorem trapSparse :
    ((Concrete.Parse.KernelEval.runEarlySparse trapStream.parserView).2.bind (·.toOption)).isSome = true := by
  decide +kernel

def trapAst : Parsed ((sliceGrammar slice0).value (sliceGrammar slice0).start) :=
  ((Concrete.Parse.KernelEval.runEarlySparse trapStream.parserView).2.bind (·.toOption)).get trapSparse

private theorem trapLexRun : (registry bundle).lexer.run trapSource = .ok trapStream :=
  ConcreteChecks.except_ok_of_isSome trapLexed

private theorem trapParseRun : (registry bundle).parser.run trapStream = .ok trapAst :=
  Concrete.Parse.KernelEval.parserEntry_run_of_sparse (ConcreteChecks.option_ok_of_isSome trapSparse)

set_option maxRecDepth 100000 in
private theorem trapAfter : (Driver.afterParse bundle .unchecked trapAst).toOption.isSome = true := by
  decide +kernel

/-- The registered unchecked run of the overflowing source on the LLVM profile. -/
def trapRun : Run .unchecked :=
  ⟨trapSource, (Driver.afterParse bundle .unchecked trapAst).toOption.get trapAfter,
    pipeline_ran trapLexRun trapParseRun (ConcreteChecks.except_ok_of_isSome trapAfter)⟩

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

theorem trap_observes : Observes trapRun.input trapObservation :=
  observes_of_parse trapLexRun trapParseRun (Option.some_get trapObserved).symm

/-- **An unchecked program that traps.** -/
theorem trap_witness : ∃ site stderr, Witnesses trapRun (.trapped 134 .overflow site stderr) := by
  obtain ⟨site, stderr, same, _⟩ := trapObservation_overflow
  exact ⟨site, stderr, same ▸ witnesses trapRun trap_observes⟩

/-! ## Controls -/

/-- **Suppressed launch.** For every run the witnesses cover, the models that admit every launch
exhibit the run's observation; the same models with launch admission suppressed still satisfy the
handoff and every named premise, and exhibit nothing at any image, since no launch is ready. -/
theorem suppressed_launch {route : Route} (run : Run route) {o : Observation}
    (observed : Observes run.input o) :
    ∃ bir, (registry bundle).emit.run bir = .ok run.llvm ∧
      Exhibits (admitting (fun _ _ => True) bir) build.image o ∧
      Premises.RegistryLLVMHandoffs imageProfile tools resolve run.llvm build ∧
      Premises.RegistryLLVMPremisesUnder (interpretation bir run.llvm) (admitting (fun _ _ => False) bir)
        run.llvm build ∧
      ∀ image o', ¬ Exhibits (admitting (fun _ _ => False) bir) image o' := by
  obtain ⟨bir, emitted, _, _, source⟩ := Concrete.Slice0EndToEnd.registered_refines_bir route run.ran
  obtain ⟨program, refines, only⟩ := observed source
  obtain ⟨safe, total⟩ := bir_total refines
  exact ⟨bir, emitted, exhibits run.llvm refines only, handoffs _, premises _ run.llvm safe total,
    fun _ _ ⟨_, ⟨⟨_, _, _, never⟩, _⟩, _⟩ => never⟩

/-- **A wrong printer is refused.** Of two runs whose source programs observe different results, take
the second's module pair as a printer's output for the first's BIR. At the interpretation that
reads that pair as the BIR it was printed from, the printer contract holds at that BIR, fails at
the first run's, and the first run's source program is not refined by the pair. -/
theorem wrong_printer {route route' : Route} (run : Run route) (other : Run route') {o o' : Observation}
    (observed : Observes run.input o) (observed' : Observes other.input o') (differ : o' ≠ o) :
    ∃ bir bir', (registry bundle).emit.run bir = .ok run.llvm ∧
      (registry bundle).emit.run bir' = .ok other.llvm ∧
      PrintsUnder (interpretation bir' other.llvm) bir' other.llvm ∧
      ¬ PrintsUnder (interpretation bir' other.llvm) bir other.llvm ∧
      ¬ SourceProgram bundle run.input fun program =>
        SourceLLVMRefinesUnder (interpretation bir' other.llvm) run.input.project program other.llvm := by
  obtain ⟨bir, emitted, _, _, source⟩ := Concrete.Slice0EndToEnd.registered_refines_bir route run.ran
  obtain ⟨bir', emitted', _, _, source'⟩ := Concrete.Slice0EndToEnd.registered_refines_bir route' other.ran
  obtain ⟨_, refines', only'⟩ := observed' source'
  obtain ⟨trace, interpreted⟩ := interpreted_of_exhibits other.llvm (exhibits other.llvm refines' only')
  have refused : ¬ SourceProgram bundle run.input fun program =>
      SourceLLVMRefinesUnder (interpretation bir' other.llvm) run.input.project program other.llvm := by
    intro refined
    obtain ⟨program, refines, only⟩ := observed refined
    obtain ⟨p, finite, _, _, result, _⟩ := refines.2 _ interpreted
    exact differ ((only _).mp ⟨p, finite, result⟩)
  exact ⟨bir, bir', emitted, emitted', interpretation_prints _ _,
    fun print => refused (source.imp fun _ refines => refines.llvm print), refused⟩

/-- The two production runs: a printer that writes the trapping program's modules for the exiting
program's BIR breaks the contract and the conclusion. -/
theorem wrong_printer_refused :
    ∃ bir bir', (registry bundle).emit.run bir = .ok answerRun.llvm ∧
      (registry bundle).emit.run bir' = .ok trapRun.llvm ∧
      PrintsUnder (interpretation bir' trapRun.llvm) bir' trapRun.llvm ∧
      ¬ PrintsUnder (interpretation bir' trapRun.llvm) bir trapRun.llvm ∧
      ¬ SourceProgram bundle answerRun.input fun program =>
        SourceLLVMRefinesUnder (interpretation bir' trapRun.llvm) answerRun.input.project program trapRun.llvm :=
  wrong_printer answerRun trapRun answer_observes trap_observes
    (by obtain ⟨_, _, same, _⟩ := trapObservation_overflow; rw [same]; exact nofun)

end ConcreteChecks.StageInterfaces.LLVMNonvacuity
