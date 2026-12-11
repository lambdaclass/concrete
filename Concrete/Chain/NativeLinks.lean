import Concrete.Chain.Native

/-!
# The proved links of the native continuation

The links of a registered run's native continuation that follow from the named native premises
and from the Slice 0 source semantics, so that they are proved here rather than left as gaps:

* the execution judgments compose: prefix safety, maximal refinement and refinement are
  transitive (`prefixSafety_trans`, `maximalRefinement_trans`, `refines_trans`);
* a Slice 0 source program never diverges (`source_not_diverges`): its transition is a function
  and every program reaches its final state (`Slice0Source.eval_reachable`);
* a program that is never stuck and never diverges observes something
  (`observes_of_safe_of_not_diverges`);
* the image premises (`ImageTheorem.ImagePremises`: linker, loader, runtime, trap rendering and
  decoder) compose from the ordered link inputs to the modeled process of the image
  (`linkInputs_image_launch`, `linkInputs_image_run`);
* on LLVM, `P_llvm_module_wf`, `P_toolchain[llvm]` and `P_link_inputs` compose from the run's
  exact module pair to its ordered link inputs (`llvm_modules_linkInputs`);
* the source program corresponds with the image (`Premises.SourceImageObservations`) once the
  image's process refines an upper execution that the source matches (`sourceImage_of`); on
  LLVM that execution is the native module model of the exact module pair, matched to the source
  by ISS-0156 through `P_llvm_module_semantics` (`llvm_sourceImage`); on LCB it is the registered
  output's execution, matched to the source by the run conclusion (`lcb_sourceImage`).

None of these is a gap: each is a theorem over the named premises at the exact bytes of one run.
-/

namespace Concrete.Chain

open Concrete.Contracts ConcreteSpec.Transition Concrete.Interfaces Concrete.ImageTheorem ConcreteSpec.StageInterface
open Concrete.Premises (SourceImageObservations RegistryLLVMPremises)

/-! ## Composition of the execution judgments -/

theorem tracePrefix_trans {E : Type} {a b c : List E} (ab : TracePrefix a b) (bc : TracePrefix b c) :
    TracePrefix a c := by
  obtain ⟨s, rfl⟩ := ab
  obtain ⟨t, rfl⟩ := bc
  exact ⟨s ++ t, (List.append_assoc _ _ _).symm⟩

theorem tracePrefix_mem {E : Type} {a b : List E} {e : E} (ab : TracePrefix a b) (h : e ∈ a) :
    e ∈ b := by
  obtain ⟨s, rfl⟩ := ab
  exact List.mem_append_left _ h

theorem prefixSafety_trans {A B C E : Type} {s : Semantics A E} {t : Semantics B E}
    {u : Semantics C E} {a : A} {b : B} {c : C}
    (st : PrefixSafety s t a b) (tu : PrefixSafety t u b c) : PrefixSafety s u a c := by
  intro q finite
  obtain ⟨safe, permitted, p, pFinite, _, pPrefix⟩ := tu q finite
  obtain ⟨_, pPermitted, r, rFinite, rSafe, rPrefix⟩ := st p pFinite
  exact ⟨safe, fun e he => ⟨(pPermitted e (tracePrefix_mem pPrefix he)).1, (permitted e he).2⟩,
    r, rFinite, rSafe, tracePrefix_trans pPrefix rPrefix⟩

theorem maximalRefinement_trans {A B C E : Type} {s : Semantics A E} {t : Semantics B E}
    {u : Semantics C E} {a : A} {b : B} {c : C}
    (st : MaximalRefinement s t a b) (tu : MaximalRefinement t u b c) :
    MaximalRefinement s u a c := by
  refine ⟨fun q o finite result => ?_, fun run diverges => ?_, tu.2.2⟩
  · obtain ⟨p, pFinite, pResult, pTrace⟩ := tu.1 q o finite result
    obtain ⟨r, rFinite, rResult, rTrace⟩ := st.1 p o pFinite pResult
    exact ⟨r, rFinite, rResult, rTrace.trans pTrace⟩
  · obtain ⟨mid, midDiverges, midSame⟩ := tu.2.1 run diverges
    obtain ⟨source, sourceDiverges, sourceSame⟩ := st.2.1 mid midDiverges
    exact ⟨source, sourceDiverges, fun events => (sourceSame events).trans (midSame events)⟩

theorem refines_trans {A B C E : Type} {s : Semantics A E} {t : Semantics B E}
    {u : Semantics C E} {a : A} {b : B} {c : C}
    (st : Refines s t a b) (tu : Refines t u b c) : Refines s u a c :=
  ⟨prefixSafety_trans st.1 tu.1, maximalRefinement_trans st.2 tu.2⟩

/-! ## Progress -/

/-- A program that is never stuck and never diverges observes something: otherwise every finite
state has a successor, and choosing one at each step is a divergent execution. -/
theorem observes_of_safe_of_not_diverges {A E : Type} (s : Semantics A E) (a : A)
    (safe : ProgramSafe s a) (total : ∀ run, ¬ s.diverges a run) : ∃ o, s.observes a o := by
  apply Classical.byContradiction
  intro none
  have next : ∀ q : {q // s.finite a q}, ∃ q' : {q // s.finite a q}, s.step a q.1 q'.1 := by
    intro ⟨q, finite⟩
    apply Classical.byContradiction
    intro noStep
    refine safe q ⟨finite, fun q' step => noStep ⟨⟨q', ?_⟩, step⟩, fun o result => none ⟨o, q, finite, result⟩⟩
    obtain ⟨start, initial, path⟩ := finite
    exact ⟨start, initial, path.append (.cons step (.nil _))⟩
  let start : {q // s.finite a q} :=
    let q := Classical.choose (s.initialized a)
    ⟨q, q, Classical.choose_spec (s.initialized a), .nil _⟩
  let run : Nat → {q // s.finite a q} := fun i =>
    Nat.rec start (fun _ q => Classical.choose (next q)) i
  refine total (fun i => (run i).1) ⟨?_, fun i => Classical.choose_spec (next (run i))⟩
  exact Classical.choose_spec (s.initialized a)

/-- A Slice 0 source program never diverges: its transition is a function
(`Slice0Source.Step`), every program reaches its final state (`Slice0Source.eval_reachable`), and
the final state has no successor. -/
theorem source_not_diverges (a : ConcreteSpec.Core.SourcePathSpan.Project × ConcreteSpec.Surface0.Program)
    (run : Nat → ConcreteSpec.Slice0Source.State) :
    ¬ ConcreteSpec.Slice0Source.Execution.diverges a run := by
  rintro ⟨initial, steps⟩
  have follow : ∀ {s t : ConcreteSpec.Slice0Source.State}, ConcreteSpec.Transition.Steps ConcreteSpec.Slice0Source.Step s t →
      ∀ (r : Except (Nat × ConcreteSpec.Slice0Source.Fault) Int), t = .done r →
      ∀ (run : Nat → ConcreteSpec.Slice0Source.State), run 0 = s →
      (∀ i, ConcreteSpec.Slice0Source.Step (run i) (run (i + 1))) → False := by
    intro s t path
    induction path with
    | nil s =>
      intro r final run start steps
      have h := steps 0
      rw [start, final] at h
      cases h
    | cons tick _ ih =>
      intro r final run start steps
      have first := steps 0
      rw [start] at first
      exact ih r final (fun i => run (i + 1)) (Option.some.inj (tick.symm.trans first)).symm
        fun i => steps (i + 1)
  exact follow (ConcreteSpec.Slice0Source.eval_reachable a.2) _ rfl run initial steps

/-- A semantics with one initial state and a deterministic step: a program that observes
something never diverges, since its divergent execution would pass through the observing state,
which has no successor. -/
theorem not_diverges_of_observes {A E : Type} (s : Semantics A E) (a : A)
    (initial : ∀ p q, s.initial a p → s.initial a q → p = q)
    (deterministic : ∀ q r r', s.step a q r → s.step a q r' → r = r')
    {o : ConcreteSpec.Transition.Observation} (observes : s.observes a o) (run : Nat → s.State) : ¬ s.diverges a run := by
  rintro ⟨start, steps⟩
  obtain ⟨q, ⟨first, firstInitial, path⟩, result⟩ := observes
  have follow : ∀ {x y : s.State}, Steps (s.step a) x y → s.result a y o →
      ∀ i, run i = x → False := by
    intro x y path
    induction path with
    | nil x =>
      intro result i here
      exact s.terminal a x o result (run (i + 1)) (here ▸ steps i)
    | cons step _ ih =>
      intro result i here
      exact ih result (i + 1) (deterministic _ _ _ (here ▸ steps i) step)
  exact follow path result 0 (initial _ _ start firstInitial)

/-- An LCB output's execution that observes something never diverges: its initial state is the
body's, and its step is the LCB source step, which is deterministic
(`LeanCompilerBackend.Verified.Source.step_deterministic`). -/
theorem lcb_not_diverges_of_observes {profile : Interfaces.Profile}
    (project : ConcreteSpec.Core.SourcePathSpan.Project) (output : LCBInput profile)
    {o : ConcreteSpec.Transition.Observation} (observes : (LCBInput.Execution Empty project).observes output o)
    (run : Nat → (LCBInput.Execution Empty project).State) :
    ¬ (LCBInput.Execution Empty project).diverges output run := by
  refine not_diverges_of_observes (LCBInput.Execution Empty project) output ?_ ?_ observes run
  · intro p q hp hq
    exact hp.trans hq.symm
  rintro q r r' ⟨s, t, rfl, rfl, st⟩ ⟨s', t', same, rfl, st'⟩
  cases same
  rw [LeanCompilerBackend.Verified.Source.step_deterministic _ _ _ _ st st']

/-! ## The image premises -/

section Image

variable {Env : Type} {profile : ImageTheorem.Profile} {platform : TargetReference Env profile.target}
  {n : NativeModels Env profile platform} {inputs : List ByteArray} {image : ByteArray} {env : Env}

/-- Under the launch conditions, the loader, runtime and trap-rendering premises compose from the
linked image to the decoded process. -/
theorem linked_decoded_launch (premises : ImagePremises n inputs image)
    (ready : LaunchReady n image env) :
    PrefixSafety n.linked platform.decodedProcess image (image, env) :=
  prefixSafety_trans (premises.loader env ready.1 ready.2).1
    (prefixSafety_trans (premises.runtimeSafety env ready) (premises.trapRenderingSafety env ready))

/-- **Link inputs to image, under the launch conditions**: the image premises compose from the
ordered link inputs to the modeled process of the image. -/
theorem linkInputs_image_launch (premises : ImagePremises n inputs image)
    (ready : LaunchReady n image env) :
    PrefixSafety n.objects n.process inputs (image, env) :=
  prefixSafety_trans premises.linker.1
    (prefixSafety_trans (linked_decoded_launch premises ready) (premises.decoder env ready).2)

/-- Under the run conditions, the linker, loader, runtime and trap-rendering premises compose
from the ordered link inputs to the decoded process. -/
theorem linkInputs_decoded_run (premises : ImagePremises n inputs image)
    (ready : RunReady n image env) :
    MaximalRefinement n.objects platform.decodedProcess inputs (image, env) :=
  maximalRefinement_trans premises.linker.2
    (maximalRefinement_trans (premises.loader env ready.1.1 ready.1.2).2
      (maximalRefinement_trans (premises.runtime env ready) (premises.trapRendering env ready)))

/-- **Link inputs to image, under the run conditions**: the image premises compose from the
ordered link inputs to the modeled process of the image. -/
theorem linkInputs_image_run (premises : ImagePremises n inputs image)
    (ready : RunReady n image env) :
    MaximalRefinement n.objects n.process inputs (image, env) :=
  maximalRefinement_trans (linkInputs_decoded_run premises ready) (premises.decodedExecution env ready)

/-- The image's process observes something under the run conditions when its decoded process
does not diverge (the liveness premises). -/
theorem image_observes (premises : ImagePremises n inputs image) (ready : RunReady n image env)
    (total : ∀ run, ¬ platform.decodedProcess.diverges (image, env) run) :
    ∃ o, n.process.observes (image, env) o :=
  premises.decodedLiveness env ready
    (premises.liveness env ready (linked_decoded_launch premises ready.1)
      fun ⟨run, diverges⟩ => total run diverges)

end Image

/-! ## The source program and the image -/

/-- The source program corresponds with the image once the image's process refines an upper
execution `upper` at `u`, whose terminations and divergences the source program matches, under the
launch and run conditions, and the image observes something under the run conditions whenever
the source program does. -/
theorem sourceImage_of {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} (n : NativeModels Env profile platform)
    {A : Type} (upper : Semantics A Empty) (u : A)
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    {image : ByteArray}
    (safe : ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program))
    (terminates : ∀ q o, upper.finite u q → upper.result u q o →
      ∃ p, ConcreteSpec.Slice0Source.Execution.finite (project, program) p ∧
        ConcreteSpec.Slice0Source.Execution.result (project, program) p o)
    (diverges : ∀ run, upper.diverges u run →
      ∃ source, ConcreteSpec.Slice0Source.Execution.diverges (project, program) source)
    (launch : ∀ env, LaunchReady n image env → PrefixSafety upper n.process u (image, env))
    (run : ∀ env, RunReady n image env → MaximalRefinement upper n.process u (image, env))
    (progress : (∃ o, ConcreteSpec.Slice0Source.Execution.observes (project, program) o) →
      ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o) :
    SourceImageObservations n project program image := by
  refine ⟨safe, fun env ready q finite => (launch env ready q finite).1, ?_, ?_, progress⟩
  · intro env ready q o finite result
    obtain ⟨p, pFinite, pResult, _⟩ := (run env ready).1 q o finite result
    exact terminates p o pFinite pResult
  · intro env ready r divergent
    obtain ⟨m, mDiverges, _⟩ := (run env ready).2.1 r divergent
    exact diverges m mDiverges

/-- **LLVM modules to link inputs**: `P_llvm_module_wf`, `P_toolchain[llvm]` and `P_link_inputs`
compose from the exact module pair of the registered output to the ordered link inputs. -/
theorem llvm_modules_linkInputs {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} {n : NativeModels Env profile platform}
    {output : LLVMInput (Premises.RegistryLLVMProfile profile)} {build : Premises.RegistryLLVMBuild}
    (premises : RegistryLLVMPremises n output build) :
    Refines n.llvmModule n.objects (output.bytesAt .component, output.bytesAt .launcher)
      build.linkInputs :=
  refines_trans (premises.2.2.1 premises.1) premises.2.2.2.1

/-- **LLVM source to image.** A safe source program that ISS-0156's conclusion matches with every
behavior the trusted LLVM interpretation gives the exact module pair corresponds with the image
of every build satisfying the named LLVM-path premises at that pair: `P_llvm_module_semantics`
relates the native module model to that interpretation, the link inputs refine the module pair
(`llvm_modules_linkInputs`) and the image's process refines the link inputs
(`linkInputs_image_launch`, `linkInputs_image_run`), and observation progress follows from the liveness premises because
neither the module model nor the source program diverges (`source_not_diverges`). -/
theorem llvm_sourceImage {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} {n : NativeModels Env profile platform}
    {output : LLVMInput (Premises.RegistryLLVMProfile profile)} {build : Premises.RegistryLLVMBuild}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    (safe : ProgramSafe ConcreteSpec.Slice0Source.Execution (project, program))
    (behaviors : ∀ behavior : Behavior (sliceLanguage slice0).operands.Event,
      llvmBehaviors output.packageBytes behavior →
      match behavior with
      | .terminates o trace => ∃ p, ConcreteSpec.Slice0Source.Execution.finite (project, program) p ∧
          ConcreteSpec.Slice0Source.Execution.safe (project, program) p ∧
          (∀ e ∈ trace, ConcreteSpec.Slice0Source.Execution.permitted (project, program) e) ∧
          ConcreteSpec.Slice0Source.Execution.result (project, program) p o ∧
          ConcreteSpec.Slice0Source.Execution.trace (project, program) p = trace
      | .diverges trace => ∃ run, ConcreteSpec.Slice0Source.Execution.diverges (project, program) run ∧
          SameInfiniteTrace (fun i => ConcreteSpec.Slice0Source.Execution.trace (project, program) (run i))
            trace
      | .wrong => False)
    (premises : RegistryLLVMPremises n output build) :
    SourceImageObservations n project program build.image := by
  have modules := llvm_modules_linkInputs premises
  have image := premises.2.2.2.2
  have moduleBehaviors := premises.2.1
  have moduleDiverges : ∀ {m} run, n.llvmModule.diverges m run →
      m = (output.bytesAt .component, output.bytesAt .launcher) →
      ∃ source, ConcreteSpec.Slice0Source.Execution.diverges (project, program) source := by
    intro m run divergent same
    subst same
    obtain ⟨trace, interpreted, _⟩ := moduleBehaviors.2.2.1 run divergent
    obtain ⟨source, sourceDiverges, _⟩ := behaviors (.diverges trace) interpreted
    exact ⟨source, sourceDiverges⟩
  refine sourceImage_of n n.llvmModule _ safe ?_ (fun run d => moduleDiverges run d rfl)
    (fun env ready => prefixSafety_trans modules.1 (linkInputs_image_launch image ready))
    (fun env ready => maximalRefinement_trans modules.2 (linkInputs_image_run image ready)) ?_
  · intro q o finite result
    obtain ⟨p, pFinite, _, _, pResult, _⟩ :=
      behaviors (.terminates o _) (moduleBehaviors.2.1 q o finite result)
    exact ⟨p, pFinite, pResult⟩
  · intro _ env ready
    refine image_observes image ready fun run divergent => ?_
    obtain ⟨m, mDiverges, _⟩ :=
      (maximalRefinement_trans modules.2 (linkInputs_decoded_run image ready)).2.1 run divergent
    obtain ⟨source, sourceDiverges⟩ := moduleDiverges m mDiverges rfl
    exact source_not_diverges _ source sourceDiverges

/-- The handoff's in-process assembly of an LCB output's body validates the body's job: on the
verified path `compileFunction` starts by validating it, and on the compatibility paths the
assembler validates it first. -/
theorem assemble_validates {profile : Interfaces.Profile} {output : LCBInput profile}
    {assembly : String} (assembled : Backend.EmitLCB.assemble output = .ok assembly) :
    LeanCompilerBackend.Verified.validateJob (Backend.LCB.job output.body) = .ok () := by
  cases valid : LeanCompilerBackend.Verified.validateJobWithWork (Backend.LCB.job output.body) with
  | ok work => simp [LeanCompilerBackend.Verified.validateJob, valid, Except.map]
  | error e =>
    exfalso
    unfold Backend.EmitLCB.assemble Backend.EmitLCB.assembleFunction at assembled
    split at assembled <;>
      simp_all [LeanCompilerBackend.Verified.compileFunction,
        LeanCompilerBackend.Verified.compileFunctionWithWork, LeanCompilerBackend.Verified.validateJob,
        bind, Except.bind, Except.map, Except.mapError]

/-- **LCB output to link inputs**: the selected body premise (`P_lcb_native` or
`P_lcb_compatibility`, applicable because the handoff's assembly of the output validates its body
job, `assemble_validates`), `P_lcb_runtime_lowering`, `P_assembler` and `P_link_inputs` compose
from the exact registered output to the ordered link inputs of the build. -/
theorem lcb_output_linkInputs {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} {n : NativeModels Env profile platform}
    {tools : NativeTools} {resolve : ToolResolver}
    {project : ConcreteSpec.Core.SourcePathSpan.Project}
    {output : LCBInput (Premises.RegistryLCBProfile profile)} {build : Premises.RegistryLCBBuild}
    (handoffs : Premises.RegistryLCBHandoffs profile tools resolve output build)
    (premises : Premises.RegistryLCBPremises n project output build) :
    Refines (LCBInput.Execution Empty project) n.objects output build.linkInputs := by
  obtain ⟨_, assembled, _⟩ := handoffs.2.2.1
  have valid := assemble_validates assembled
  have body : Refines (LCBInput.Execution Empty project) n.lcbBodyAssembly output
      (build.bodyAssembly, output.runtimeInput) := by
    cases path : lcbPath profile.target with
    | llvm => cases target : profile.target <;> simp [lcbPath, target] at path
    | lcbVerified => exact premises.1 valid path
    | lcbCompatibility => exact premises.2.1 valid path
  exact refines_trans body (refines_trans premises.2.2.1
    (refines_trans premises.2.2.2.1 premises.2.2.2.2.1))

/-- **LCB output to image** (`Premises.LCBOutputImage`): the link inputs refine the output
(`lcb_output_linkInputs`) and the image's process refines the link inputs
(`linkInputs_image_launch`, `linkInputs_image_run`); an output whose execution observes something never diverges
(`lcb_not_diverges_of_observes`), so neither does the image's decoded process, and the image
observes something under the run conditions (`image_observes`). -/
theorem lcb_outputImage {passes : Premises.Bundle} {route : Route} {profile : ImageTheorem.Profile}
    (run : Premises.NativeRun .lcb passes route profile) :
    Premises.LCBOutputImage passes route profile run := by
  intro Env platform n tools resolve build handoffs premises
  have link := lcb_output_linkInputs handoffs premises
  have image := premises.2.2.2.2.2
  refine ⟨fun env ready => prefixSafety_trans link.1 (linkInputs_image_launch image ready),
    fun env ready => maximalRefinement_trans link.2 (linkInputs_image_run image ready), ?_⟩
  rintro ⟨o, observes⟩ env ready
  refine image_observes image ready fun r divergent => ?_
  obtain ⟨m, mDiverges, _⟩ :=
    (maximalRefinement_trans link.2 (linkInputs_decoded_run image ready)).2.1 r divergent
  exact lcb_not_diverges_of_observes _ _ observes m mDiverges

/-- **LCB source to image.** The run conclusion's source program, refined by the registered output
(`SourceLCBRefines`), corresponds with the image of a build whenever the image's process
refines the output's execution under the launch and run conditions and the image observes something
when the output does (`lcb_outputImage`): the output's execution is never stuck
(`BehaviorRefinement`'s target safety) and never diverges, since a divergence would be a source
divergence (`source_not_diverges`), so it observes something. -/
theorem lcb_sourceImage {Env : Type} {profile : ImageTheorem.Profile}
    {platform : TargetReference Env profile.target} {n : NativeModels Env profile platform}
    {output : LCBInput (Premises.RegistryLCBProfile profile)} {image : ByteArray}
    {project : ConcreteSpec.Core.SourcePathSpan.Project} {program : ConcreteSpec.Surface0.Program}
    (refines : Concrete.Slice0EndToEnd.SourceLCBRefines project program output)
    (launch : ∀ env, LaunchReady n image env →
      PrefixSafety (LCBInput.Execution Empty project) n.process output (image, env))
    (run : ∀ env, RunReady n image env →
      MaximalRefinement (LCBInput.Execution Empty project) n.process output (image, env))
    (progress : (∃ o, (LCBInput.Execution Empty project).observes output o) →
      ∀ env, RunReady n image env → ∃ o, n.process.observes (image, env) o) :
    SourceImageObservations n project program image := by
  have behavior := refines.2 refines.1
  refine sourceImage_of n (LCBInput.Execution Empty project) output refines.1 ?_ ?_ launch run ?_
  · intro q o finite result
    obtain ⟨p, pFinite, pResult, _⟩ := behavior.1 q o finite result
    exact ⟨p, pFinite, pResult⟩
  · intro r divergent
    obtain ⟨source, sourceDiverges, _⟩ := behavior.2.1 r divergent
    exact ⟨source, sourceDiverges⟩
  · intro _ env ready
    refine progress (observes_of_safe_of_not_diverges _ _ behavior.2.2 fun r divergent => ?_) env ready
    obtain ⟨source, sourceDiverges, _⟩ := behavior.2.1 r divergent
    exact source_not_diverges _ source sourceDiverges

end Concrete.Chain
