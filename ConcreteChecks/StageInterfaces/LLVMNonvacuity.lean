import Concrete.Backend.LLVMDetermines
import Concrete.BIR.Build
import Concrete.BIR.Evaluate
import ConcreteChecks.StageInterfaces.NativeNonvacuity
import ConcreteChecks.StageInterfaces.SSAFixtures

/-!
Non-vacuity of the LLVM chain's claim (ISS-0156; docs/decisions.md, before-slice-1 item 3).

**The interpretation.** The registered premises are stated at the opaque `llvmBehaviors`. Lean can
prove no behavior of an opaque predicate, so neither the printer premise
`Premises.P_registered_print` nor `Premises.RegistryLLVMModuleBehaviors` has a provable instance at
it. The witnesses use one other interpretation, fixed before any program is named:
`referenceBehaviors`. Bytes have a behavior exactly when some safe, well-formed BIR prints as them and
every such BIR has it (`Printed`: the bundle's registered emitter maps the BIR to them). **It is a
reference, not LLVM**: it says what the source of the bytes does, not what LLVM makes of them, and
nothing here is evidence for `P_registered_print`. An instance at LLVM's own meaning needs the defined
semantics of R-0755.

Two clauses keep it exact. Only safe BIRs count, because the printer contract says nothing of an
unsafe one, and the bytes do not tell one from a safe one: the emitter prints plain and wrapping
addition as the same `add` (`Concrete/Backend/EmitLLVM.lean`), and the slice-0 BIR semantics gives
only the plain one a meaning, so a BIR that wraps is stuck at the addition and unsafe.
`same_bytes_one_stuck` is such a pair: one output, one BIR that returns and one that is stuck. And
some BIR must print as the bytes, so bytes that nothing prints have no behavior.

**What holds at it.** The registered printer contract holds with its full quantifier, at every
well-formed BIR the bundle emits (`reference_prints`). That is immediate from the definition; the
obligation is that the interpretation is not empty, which is a theorem about all programs: the bytes
determine the behaviors (`Concrete.Backend.LLVMDetermines.behaviors_of_bytes`), so every safe printed
BIR has at its bytes exactly its own behaviors (`reference_iff`).

**The witnesses.** Two production runs of the registered bundle on an LLVM profile, evaluated by the
kernel on the producer route: the checked route on `fn main() -> u8 { return 20 + 22; }`, which returns
42 (`answerRun`), and the unchecked route on `fn main() -> u8 { return 200 + 100; }`, which traps on
overflow with status 134 (`trapRun`). `answer_witness` and `trap_witness` state, for each
(`Witnesses`), at `referenceBehaviors`:

* the registered printer contract with its full quantifier, the premise of the source-to-LLVM theorem;
* the exact module pair has that observation;
* the conclusion of `registered_refines_llvm_under` at the run, obtained through that theorem;
* some build whose pinned handoff consumes the module pair satisfies the named LLVM-path premises,
  and a run-ready launch of its image exists, on which the image observes exactly that
  observation. It is derived through `Chain.llvm_sourceImage`, the theorem the chain's native
  endpoint uses.

The native models are a test reference, as in `NativeNonvacuity`: every view is the BIR's own
execution. No clause needs a checked LLVM image.

**Controls.** `suppressed_launch` keeps the exit witness's build, models and premises and suppresses
launch admission alone: no launch is ready. `wrong_printer_refused` keeps the interpretation and the
registered bundle and changes the emitter at one BIR, the one the exiting program compiles to, which
now gets the trapping program's modules: the contract and the source-to-LLVM conclusion, which hold of
the registered bundle, fail.
-/

namespace ConcreteChecks.StageInterfaces.LLVMNonvacuity

open Concrete Concrete.Contracts ConcreteSpec.Transition Concrete.ImageTheorem
open Concrete.Interfaces hiding Observation
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open ConcreteSpec.StageGrammar
open Concrete.Backend.LLVMDetermines (Behaves behaviors_of_bytes)
open Concrete.Slice0EndToEnd (LLVMInterpretation LLVMProfile RegisteredPrintsUnder
  registered_refines_llvm_under)
open Concrete.Chain (SourceToLLVMUnder)
open StageInterfaceControls
open NativeNonvacuity (pin reference models stateSafe viewRefines imagePremises tools resolve
  sourceExecution Observes Exhibits exhibits_of_sourceImage pipeline_ran)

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

/-! ## The reference interpretation -/

/-- `bir` is a safe, well-formed program that the bundle's registered emitter prints as `bytes`. -/
def Printed (bir : Program) (bytes : LLVMPackageBytes) : Prop :=
  bir.WF (language := sliceLanguage slice0) ∧ ProgramSafe execution bir ∧
    ∃ output : LLVMInput profile, (registry bundle).emit.run bir = .ok output ∧ output.packageBytes = bytes

/-- The reference interpretation: bytes have a behavior exactly when some safe, well-formed BIR
prints as them and every such BIR has it. It is not LLVM's meaning of the bytes. -/
def referenceBehaviors : LLVMInterpretation := fun bytes behavior =>
  (∃ bir, Printed bir bytes) ∧ ∀ bir, Printed bir bytes → Behaves bir behavior

/-- **The registered printer contract holds at the reference interpretation**, at every well-formed
BIR the bundle emits. -/
theorem reference_prints : RegisteredPrintsUnder referenceBehaviors bundle := by
  intro bir output wf emitted safe behavior occurs
  have behaves := occurs.2 bir ⟨wf, safe, output, emitted, rfl⟩
  cases behavior with
  | terminates | diverges => exact behaves
  | wrong => exact behaves.elim safe

/-- **The reference interpretation is exact**: the bytes of a safe printed BIR have exactly its
behaviors, since every other BIR that prints as them has the same (`behaviors_of_bytes`). -/
theorem reference_iff {bir : Program} {bytes : LLVMPackageBytes} (printed : Printed bir bytes)
    (behavior : Behavior Empty) : referenceBehaviors bytes behavior ↔ Behaves bir behavior := by
  refine ⟨fun occurs => occurs.2 bir printed, fun behaves => ⟨⟨bir, printed⟩, fun other also => ?_⟩⟩
  obtain ⟨wf, safe, output, emitted, rfl⟩ := printed
  obtain ⟨wf', safe', output', emitted', same⟩ := also
  have within := Backend.ValidateEmit.emitGuarded_llvm_within emitted
  have within' := Backend.ValidateEmit.emitGuarded_llvm_within emitted'
  exact behaviors_of_bytes wf wf' safe safe' within
    ((Backend.ValidateEmit.emitGuarded_emit_llvm bir within).symm.trans emitted)
    ((Backend.ValidateEmit.emitGuarded_emit_llvm other within').symm.trans emitted') same.symm behaves

/-- `1 op 2` at `u8`, returned. -/
def addition (op : MachineOp) : SSA (sliceLoweringLanguage slice0) profile :=
  SSAFixtures.ssa profile ⟨⟨0⟩, #[⟨⟨0⟩, [], [.located SSAFixtures.addOrigin
    (.op (opcode := .arithmetic op) (types := [SSAFixtures.byteTy, SSAFixtures.byteTy]) (ty := SSAFixtures.byteTy)
      (.reg ⟨0⟩) () (.cons (SSAFixtures.byteRead 1) (.cons (SSAFixtures.byteRead 2) .nil)))],
    .ret (some ⟨SSAFixtures.byteTy, .value ⟨0⟩⟩), []⟩]⟩

private theorem addition_built (op : MachineOp) : (bundle.buildBIR (addition op)).toOption.isSome = true := rfl

/-- **Equal bytes do not give equal behaviors without safety.** The registered emitter prints two
well-formed BIRs, the registered builder's output on `1 + 2` with plain and with wrapping addition,
as the same modules. The plain one returns 3; the wrapping one is stuck and has no result. So
`behaviors_of_bytes` fails without its safety hypotheses. -/
theorem same_bytes_one_stuck :
    ∃ (plain wrapping : Program) (output : LLVMInput profile),
      bundle.buildBIR (addition (.plain .add)) = .ok plain ∧
      bundle.buildBIR (addition (.wrapping .add)) = .ok wrapping ∧
      plain.WF (language := sliceLanguage slice0) ∧ wrapping.WF (language := sliceLanguage slice0) ∧
      (registry bundle).emit.run plain = .ok output ∧ (registry bundle).emit.run wrapping = .ok output ∧
      (∃ trace, Behaves plain (.terminates (.returned 3 ByteArray.empty) trace)) ∧
      Behaves wrapping .wrong ∧ ∀ o trace, ¬ Behaves wrapping (.terminates o trace) := by
  have wf {op bir} (formed : Concrete.SSA.checkHandoff (language := sliceLanguage slice0) (addition op) = true)
      (ok : bundle.buildBIR (addition op) = .ok bir) : bir.WF (language := sliceLanguage slice0) :=
    Concrete.BIR.Build.build_wf_register (ssa := addition op) ok ((Concrete.SSA.checkHandoff_iff _).mp formed)
  let plain := (bundle.buildBIR (addition (.plain .add))).toOption.get (addition_built _)
  let wrapping := (bundle.buildBIR (addition (.wrapping .add))).toOption.get (addition_built _)
  let view := wrapping.regView (language := sliceLanguage slice0)
  let body := (view.bodyAt view.entryState.frame view.entryState.block).get (by decide +kernel)
  have first : body[view.entryState.instruction]? = some (body[0]'(by decide +kernel)) := by
    with_unfolding_all rfl
  have blocked : ∀ next exhausting, ¬ view.StepOutcome view.entryState next exhausting := by
    rintro next exhausting ⟨_, block, fetched, _, action⟩
    cases Option.some.inj (fetched.symm.trans (show _ = some body from rfl))
    rw [first] at action
    change view.opStep _ _ _ _ at action
    obtain ⟨_, _, _, _, _, _, _, _, _, _, operation, _⟩ := action
    exact nomatch (show Res.stuck = .ok _ from operation.2.1)
  have stuck : execution.stuck wrapping view.entryState := by
    refine ⟨⟨_, rfl, .nil _⟩, fun next tick => ?_, fun o result => ?_⟩
    · have step := BIR.execution_step_iff.mp tick
      unfold RegView.Step at step
      split at step
      · exact step
      · split at step
        · exact step.2.elim fun _ => blocked _ _
        · exact blocked _ _ step
    · have silent : view.hostedResult view.entryState = none := Option.isNone_iff_eq_none.mp (by decide +kernel)
      exact nomatch silent.symm.trans (BIR.execution_result_iff.mp result)
  obtain ⟨q, finite, result⟩ := Concrete.BIR.Evaluate.evaluate_sound (bir := plain) (fuel := 3)
    (o := .returned 3 ByteArray.empty) (by with_unfolding_all rfl)
  refine ⟨plain, wrapping, _, rfl, rfl, wf (by decide +kernel) rfl, wf (by decide +kernel) rfl, rfl, rfl,
    ⟨_, q, finite, result, rfl⟩, ⟨_, stuck⟩, ?_⟩
  rintro o trace ⟨q, ⟨_, rfl, path⟩, result, _⟩
  cases path with
  | nil => exact stuck.2.2 _ result
  | cons tick _ => exact stuck.2.1 _ tick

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

/-! ## The test models of one BIR -/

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
theorem premises (admitted : ByteArray → Unit → Prop) {bir : Program} {output : LLVMInput profile}
    (printed : Printed bir output.packageBytes) (total : ∀ run, ¬ execution.diverges bir run) :
    Premises.RegistryLLVMPremisesUnder referenceBehaviors (admitting admitted bir) output build := by
  have safe := printed.2.1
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
    fun q o finite result => (reference_iff printed _).mpr ⟨q, finite, result, rfl⟩,
    fun run divergent => (total run divergent).elim, fun q stuck => (safe q stuck).elim⟩,
    fun _ => refl _ _, refl _ _, ?_⟩
  · obtain ⟨q', o, path, result⟩ := reaches_result _ _ safe total finite
    obtain ⟨start, initial, before⟩ := finite
    exact ⟨.terminates o (execution.trace bir q'),
      (reference_iff printed _).mpr ⟨q', ⟨start, initial, before.append path⟩, result, rfl⟩, trace_prefix _ _ path⟩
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

/-- The claim of the LLVM chain about `run` is not vacuous, with observation `o`, at the reference
interpretation (the module docstring states the conjuncts). -/
def Witnesses {route : Route} (run : Run route) (o : Observation) : Prop :=
  RegisteredPrintsUnder referenceBehaviors bundle ∧
  (∃ trace, referenceBehaviors run.llvm.packageBytes (.terminates o trace)) ∧
  SourceToLLVMUnder referenceBehaviors bundle run.input run.llvm ∧
  ∃ (build : Premises.RegistryLLVMBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
    (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver),
    Premises.RegistryLLVMHandoffs imageProfile tools resolve run.llvm build ∧
    Premises.RegistryLLVMPremisesUnder referenceBehaviors n run.llvm build ∧
    Exhibits n build.image o

/-- A BIR that prints as a run's modules never diverges: the modules would then diverge at the
reference interpretation, hence the source program, whose execution is finite. -/
theorem never_diverges {route : Route} (run : Run route) {bir : Program}
    (printed : Printed bir run.llvm.packageBytes) : ∀ divergent, ¬ execution.diverges bir divergent := by
  intro divergent diverges
  have ⟨_, _, _, _, _, _, _, _, _, _, _, refines⟩ :=
    registered_refines_llvm_under route reference_prints run.ran
  have ⟨_, source, _⟩ := refines _ ((reference_iff printed (.diverges _)).mpr ⟨divergent, diverges, fun _ => Iff.rfl⟩)
  exact ConcreteSpec.Slice0Source.not_diverges _ _ source

/-- The BIR of a run whose source program observes exactly `o`: the registered emitter prints it as
the run's modules, and it has the behavior `o`. -/
theorem printed_of_run {route : Route} (run : Run route) {o : Observation}
    (observed : Observes bundle run.input o) :
    ∃ bir, Printed bir run.llvm.packageBytes ∧ ∃ trace, Behaves bir (.terminates o trace) := by
  obtain ⟨bir, emitted, wf, _, source⟩ := Concrete.Slice0EndToEnd.registered_refines_bir route run.ran
  obtain ⟨program, refines, only⟩ := observed source
  obtain ⟨terminating, _, safe⟩ := refines.2 refines.1
  have printed : Printed bir run.llvm.packageBytes := ⟨wf, safe, _, emitted, rfl⟩
  obtain ⟨o', q, finite, result⟩ :=
    Chain.observes_of_safe_of_not_diverges _ _ safe (never_diverges run printed)
  obtain ⟨p, reached, finished, _⟩ := terminating q o' finite result
  cases (only o').mp ⟨p, reached, finished⟩
  exact ⟨bir, printed, _, q, finite, result, rfl⟩

/-- The test models of a BIR that prints as the run's modules exhibit exactly `o` at every image the models launch, through
`registered_refines_llvm_under` and `Chain.llvm_sourceImage`. -/
theorem exhibits {route : Route} (run : Run route) {o : Observation}
    (observed : Observes bundle run.input o) {bir : Program} (printed : Printed bir run.llvm.packageBytes) :
    Exhibits (admitting (fun _ _ => True) bir) build.image o := by
  obtain ⟨program, refines, only⟩ := observed (registered_refines_llvm_under route reference_prints run.ran)
  exact exhibits_of_sourceImage (Chain.llvm_sourceImage refines (premises _ printed (never_diverges run printed))) only
    (env := ()) ⟨⟨0, rfl, trivial, trivial⟩, trivial, trivial⟩

/-- Every run of the bundle whose source program observes exactly `o` is a witness with `o`. -/
theorem witnesses {route : Route} (run : Run route) {o : Observation}
    (observed : Observes bundle run.input o) : Witnesses run o := by
  obtain ⟨bir, printed, trace, behaves⟩ := printed_of_run run observed
  exact ⟨reference_prints, ⟨trace, (reference_iff printed _).mpr behaves⟩,
    registered_refines_llvm_under route reference_prints run.ran, build, Unit, _,
    admitting (fun _ _ => True) bir, tools, resolve, handoffs _,
    premises _ printed (never_diverges run printed), exhibits run observed printed⟩

/-! ## The two production runs -/

set_option maxRecDepth 100000 in
private theorem answerAfter :
    (Driver.afterParse bundle .checked Slice0EndToEnd.ast).toOption.isSome = true := by
  decide +kernel

/-- The registered checked run of the answer source on the LLVM profile. -/
def answerRun : Run .checked :=
  ⟨Slice0EndToEnd.source, _, pipeline_ran (NativeNonvacuity.answerLexRun _) (NativeNonvacuity.answerParseRun _)
    (ConcreteChecks.except_ok_of_isSome answerAfter)⟩

/-- **A checked program that exits.** -/
theorem answer_witness : Witnesses answerRun (.returned 42 ByteArray.empty) :=
  witnesses answerRun (NativeNonvacuity.answer_observes _)

set_option maxRecDepth 100000 in
private theorem trapAfter :
    (Driver.afterParse bundle .unchecked NativeNonvacuity.trapAst).toOption.isSome = true := by
  decide +kernel

/-- The registered unchecked run of the overflowing source on the LLVM profile. -/
def trapRun : Run .unchecked :=
  ⟨NativeNonvacuity.trapSource, _, pipeline_ran (NativeNonvacuity.trapLexRun _) (NativeNonvacuity.trapParseRun _)
    (ConcreteChecks.except_ok_of_isSome trapAfter)⟩

/-- **An unchecked program that traps.** -/
theorem trap_witness : ∃ site stderr, Witnesses trapRun (.trapped 134 .overflow site stderr) := by
  obtain ⟨site, stderr, same, _⟩ := NativeNonvacuity.trapObservation_overflow
  exact ⟨site, stderr, same ▸ witnesses trapRun (NativeNonvacuity.trap_observes _)⟩

/-! ## Controls -/

/-- `n` with launch admission suppressed and nothing else changed. -/
def suppressed {Env : Type} {platform : TargetReference Env imageProfile.target}
    (n : NativeModels Env imageProfile platform) : NativeModels Env imageProfile platform :=
  { n with launchAdmitted := fun _ _ => False }

/-- **Suppressed launch.** Some build and models satisfy the handoff and every named premise at the
exiting run and exhibit its observation; the same models with launch admission suppressed still
satisfy every premise, and no launch of any image is ready, so they exhibit nothing. -/
theorem suppressed_launch :
    ∃ (build : Premises.RegistryLLVMBuild) (Env : Type) (platform : TargetReference Env imageProfile.target)
      (n : NativeModels Env imageProfile platform) (tools : NativeTools) (resolve : ToolResolver),
      Premises.RegistryLLVMHandoffs imageProfile tools resolve answerRun.llvm build ∧
      Premises.RegistryLLVMPremisesUnder referenceBehaviors n answerRun.llvm build ∧
      Exhibits n build.image (.returned 42 ByteArray.empty) ∧
      Premises.RegistryLLVMPremisesUnder referenceBehaviors (suppressed n) answerRun.llvm build ∧
      ∀ image env, ¬ RunReady (suppressed n) image env := by
  have observed : Observes bundle answerRun.input (.returned 42 ByteArray.empty) :=
    NativeNonvacuity.answer_observes profile
  obtain ⟨bir, printed, _⟩ := printed_of_run answerRun observed
  have total := never_diverges answerRun printed
  exact ⟨build, Unit, _, admitting (fun _ _ => True) bir, tools, resolve, handoffs _, premises _ printed total,
    exhibits answerRun observed printed, premises (fun _ _ => False) printed total,
    fun _ _ ⟨⟨_, _, _, never⟩, _⟩ => never⟩

/-- The registered bundle with another LLVM emitter. -/
def withEmitter (emit : Program → Except StageFailure (LLVMInput profile)) : Passes slice0 profile :=
  { bundle with emit := emit }

/-- An emitter behind the LLVM edge's guards: where it returns a module pair, another emitter behind
them returns what it returns itself. -/
theorem guarded_run {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {emit other : BIR (sliceLoweringLanguage slice0) (LLVMProfile target maxSlots maxStack maxWork) →
      Except StageFailure (LLVMInput (LLVMProfile target maxSlots maxStack maxWork))}
    {bir : BIR (sliceLoweringLanguage slice0) (LLVMProfile target maxSlots maxStack maxWork)}
    {output : LLVMInput (LLVMProfile target maxSlots maxStack maxWork)}
    (passed : emitGuarded (language := sliceLanguage slice0) emit bir = .ok output) :
    emitGuarded (language := sliceLanguage slice0) other bir = other bir := by
  unfold emitGuarded at passed ⊢
  dsimp only at passed ⊢
  split at passed
  · cases passed
  · rename_i within
    rw [ite_eq_right within]
    split at passed
    · cases passed
    · rfl

/-- The guards see only what the emitter returns at the BIR. -/
theorem guarded_congr {target : Backend.LCB.Target} {maxSlots maxStack maxWork : Nat}
    {emit other : BIR (sliceLoweringLanguage slice0) (LLVMProfile target maxSlots maxStack maxWork) →
      Except StageFailure (LLVMInput (LLVMProfile target maxSlots maxStack maxWork))}
    {bir : BIR (sliceLoweringLanguage slice0) (LLVMProfile target maxSlots maxStack maxWork)}
    (same : emit bir = other bir) :
    emitGuarded (language := sliceLanguage slice0) emit bir =
      emitGuarded (language := sliceLanguage slice0) other bir := by
  unfold emitGuarded
  dsimp only
  rw [same]

/-- **A wrong printer is refused.** At the reference interpretation the registered bundle satisfies
the printer contract, and its two runs the source-to-LLVM conclusion. Change its emitter at one BIR,
the one it printed the exiting run's modules from, to return the trapping run's modules: the bundle
still compiles the exiting program, to those modules, and neither the contract nor the conclusion
holds. -/
theorem wrong_printer_refused :
    RegisteredPrintsUnder referenceBehaviors bundle ∧
    SourceToLLVMUnder referenceBehaviors bundle answerRun.input answerRun.llvm ∧
    SourceToLLVMUnder referenceBehaviors bundle trapRun.input trapRun.llvm ∧
    ∃ (bir : Program) (emit : Program → Except StageFailure (LLVMInput profile)),
      (registry bundle).emit.run bir = .ok answerRun.llvm ∧
      (∀ other, other ≠ bir → (registry (withEmitter emit)).emit.run other = (registry bundle).emit.run other) ∧
      (registry (withEmitter emit)).emit.run bir = .ok trapRun.llvm ∧
      (Registry.pipeline (withEmitter emit) .checked).run answerRun.input = .ok trapRun.llvm ∧
      ¬ RegisteredPrintsUnder referenceBehaviors (withEmitter emit) ∧
      ¬ SourceToLLVMUnder referenceBehaviors (withEmitter emit) answerRun.input trapRun.llvm := by
  refine ⟨reference_prints, registered_refines_llvm_under .checked reference_prints answerRun.ran,
    registered_refines_llvm_under .unchecked reference_prints trapRun.ran, ?_⟩
  have observed : Observes bundle answerRun.input (.returned 42 ByteArray.empty) :=
    NativeNonvacuity.answer_observes profile
  obtain ⟨_, printed, trace, behaves⟩ := printed_of_run trapRun (NativeNonvacuity.trap_observes profile)
  have traps := (reference_iff printed _).mpr behaves
  have differ : NativeNonvacuity.trapObservation ≠ .returned 42 ByteArray.empty := by
    obtain ⟨_, _, same, _⟩ := NativeNonvacuity.trapObservation_overflow
    rw [same]
    exact nofun
  obtain ⟨bir, prefixed, emitted, wf, _, source⟩ := Chain.run_refines_bir
    (Concrete.Slice0EndToEnd.birSpine .checked) (Backend.ValidateEmit.emit_validated bundle rfl)
    (Concrete.Slice0EndToEnd.ready answerRun.ran) answerRun.ran
  obtain ⟨program, refines, only⟩ := observed source
  obtain ⟨terminating, _, safe⟩ := refines.2 refines.1
  classical
  let emit : Program → Except StageFailure (LLVMInput profile) :=
    fun other => if other = bir then .ok trapRun.llvm else bundle.emit other
  have wrong : (registry (withEmitter emit)).emit.run bir = .ok trapRun.llvm :=
    (guarded_run emitted).trans (ite_eq_left rfl)
  refine ⟨bir, emit, emitted, fun other different => guarded_congr (ite_eq_right different), wrong,
    (Chain.run_bir_iff _ .checked _ _).mpr ⟨bir, prefixed, wrong⟩, fun print => ?_, fun refined => ?_⟩
  · obtain ⟨q, finite, result, _⟩ := print bir trapRun.llvm wf wrong safe _ traps
    obtain ⟨p, reached, finished, _⟩ := terminating q _ finite result
    exact differ ((only _).mp ⟨p, reached, finished⟩)
  · obtain ⟨program, refines, only⟩ := observed refined
    obtain ⟨p, reached, _, _, finished, _⟩ := refines.2 _ traps
    exact differ ((only _).mp ⟨p, reached, finished⟩)

end ConcreteChecks.StageInterfaces.LLVMNonvacuity
