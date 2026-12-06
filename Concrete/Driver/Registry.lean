import Concrete.Slice0EndToEnd
import Concrete.Backend.LCBRefusal
import Concrete.Parse
import Concrete.Stages

/-!
# The registered Slice 0 pipeline as run by `concrete build`

`production` is the pass bundle the CLI runs. It is written field by field and the kernel
checks that it is exactly `Slice0EndToEnd.passes`, the bundle `registered_refines`
quantifies over, and that it satisfies the wiring hypotheses of the stage coverage gate.

`RoutePipeline.run` reports a failure as `Σ R : Type, R`. `run` executes the same stage
values in the registered chain's order and keeps each failure's type, and `run_erase` shows
that erasing those types gives the registry's run on every input. `run_refines` transfers
the source-to-LCB theorem to the driver's own run.
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Contracts
open ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-! ## Production bundle and profile -/

/-- The Slice 0 pass bundle that `concrete build` runs, with no intra-IR passes. -/
def production (profile : Profile) : Passes slice0 profile where
  lex := Concrete.Lex.lexStream
  elaborate := Concrete.IntegratedCore.elaborate slice0
  checkCore := ConcreteSpec.Admission.checkInput
  lowerCore := Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked := Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory := Concrete.Memory.Validate.lowerMemory
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSA
  buildBIR := Concrete.BIR.Build.build
  emit := Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)

/-- The production bundle is the bundle of the source-to-LCB theorem. -/
theorem production_eq (profile : Profile) : production profile = Slice0EndToEnd.passes profile :=
  rfl

/-- The wiring hypotheses under which the stage coverage gate's edge theorems apply
(`scripts/checks/compiler/stage_coverage.lean`). The LLVM printer premise is trust, not wiring. -/
structure Wired {profile : Profile} (passes : Passes slice0 profile) : Prop where
  lex : passes.lex = Concrete.Lex.lexStream
  elaborate : passes.elaborate = Concrete.IntegratedCore.elaborate slice0
  checkCore : passes.checkCore = ConcreteSpec.Admission.checkInput
  lowerCore : passes.lowerCore = Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked : passes.lowerUnchecked = Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory : passes.lowerMemory = Concrete.Memory.Validate.lowerMemory
  buildSSA : passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSA
  buildBIR : passes.buildBIR = Concrete.BIR.Build.build
  emit : passes.emit = Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)
  noPasses : ∀ k, passes.passesAt k = []

theorem production_wired (profile : Profile) : Wired (production profile) :=
  ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, fun _ => rfl⟩

/-- An empty pass list satisfies the gate's pass-certification hypothesis at every IR point. -/
theorem Wired.passesCertified {profile : Profile} {passes : Passes slice0 profile}
    (wired : Wired passes) (k : IRPoint) :
    ∀ pass ∈ passes.passesAt k, ∀ input candidate account,
      AtLang.WF (language := sliceLanguage slice0) input →
      pass input = some (candidate, account) →
      ∃ acc, PassPostLang (language := sliceLanguage slice0) input candidate acc := by
  intro pass member
  rw [wired.noPasses k] at member
  cases member

/-- Decided 2026-12-05: the Slice 0 SSA checker budget. -/
def productionSSAWork : Nat := 64000000

/-- No pre-cutover check limited BIR frame slots. The bound is chosen to be far above
any Slice 0 fixture, but no reachable-slot bound proves that it refuses no program the
pre-cutover CLI accepted (unverified, ISS-0155); production values await an owner
decision. -/
def productionBIRSlots : Nat := 2 ^ 32

/-- No Slice 0 stage consults the image stack budget. It is the default main-thread
stack limit on the supported hosts (ISS-0155). -/
def productionImageStackBytes : Nat := 8 * 1024 * 1024

/-- The profile of a `concrete build` for one backend on the native helper's target. -/
abbrev productionProfile (backend : BackendKind) (target : Backend.LCB.Target) : Profile :=
  ⟨backend, target, productionBIRSlots, productionImageStackBytes, productionSSAWork⟩

/-! ## Typed run of the registered chain -/

/-- A registered stage's failure with its type retained. -/
inductive Failure where
  | lex (refusal : LexRefusal)
  | parse (refusal : ParseRefusal)
  | elaborate (refusal : ElabRefusal)
  | admission (failure : AdmissionFailure)
  | stage (failure : StageFailure)
  | pass (failure : Σ R : Type, R)

/-- The registry's report of the same failure. -/
def Failure.erase : Failure → Σ R : Type, R
  | .lex refusal => ⟨_, refusal⟩
  | .parse refusal => ⟨_, refusal⟩
  | .elaborate refusal => ⟨_, refusal⟩
  | .admission failure => ⟨_, failure⟩
  | .stage failure => ⟨_, failure⟩
  | .pass failure => failure

/-- The registered chain after the parser, stage by stage. -/
def afterParse {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :
    Except Failure (BackendOutput profile) := do
  let r := registry passes
  let pending ← (r.elaborator.run ast).mapError .elaborate
  let mir ← match route with
    | .checked => do
      let admitted ← (r.admission.run pending).mapError .admission
      (r.lowerCore.run admitted).mapError .stage
    | .unchecked => do
      let prepared ← (r.eligibility.run pending).mapError .stage
      let core ← (r.typing.run prepared).mapError .stage
      (r.lowerUnchecked.run core).mapError .stage
  let mir ← (r.mirPasses.run mir).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory).mapError .stage
  let ssa ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa).mapError .stage
  let bir ← (r.birPasses.run bir).mapError .pass
  (r.emit.run bir).mapError .stage

/-- The registered chain of `Registry.pipeline passes route`, stage by stage. -/
def run {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) : Except Failure (BackendOutput profile) := do
  let stream ← ((registry passes).lexer.run input).mapError .lex
  let ast ← ((registry passes).parser.run stream).mapError .parse
  afterParse passes route ast

private theorem next_run {A R B C : Type} (stage : Stage A R B) (rest : Pipeline B C) (x : A) :
    (Pipeline.next stage rest).run x =
      ((stage.run x).mapError fun failure => (⟨R, failure⟩ : Σ R : Type, R)).bind
        fun y => rest.run y := by
  change (match stage.run x with
    | .error failure => Except.error (⟨_, failure⟩ : Σ R : Type, R)
    | .ok middle => rest.run middle) = _
  cases stage.run x <;> rfl

private theorem mapError_bind {ε ε' α β : Type _} (x : Except ε α) (f : α → Except ε β)
    (g : ε → ε') : (x.bind f).mapError g = (x.mapError g).bind fun a => (f a).mapError g := by
  cases x <;> rfl

private theorem mapError_mapError {ε ε' ε'' α : Type _} (x : Except ε α) (f : ε → ε')
    (g : ε' → ε'') : (x.mapError f).mapError g = x.mapError (g ∘ f) := by
  cases x <;> rfl

private theorem mapError_id' {ε α : Type _} (x : Except ε α) : x.mapError (fun e => e) = x := by
  cases x <;> rfl

private theorem append_run {A B C : Type} (left : Pipeline A B) (right : Pipeline B C) (x : A) :
    (pipelineAppend left right).run x = (left.run x).bind fun y => right.run y :=
  pipelineAppend_run left right x

private theorem bind_done {B : Type} (x : Except (Σ R : Type, R) B) :
    (x.bind fun y => (Pipeline.done : Pipeline B B).run y) = x := by
  cases x <;> rfl

private theorem bind_eq {ε α β : Type _} (x : Except ε α) (f : α → Except ε β) :
    (x >>= f) = x.bind f := rfl

/-- Erasing the retained failure types gives exactly the registered pipeline's run. -/
theorem run_erase {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    (run passes route input).mapError Failure.erase = (Registry.pipeline passes route).run input := by
  have chain : (Registry.pipeline passes route).run input =
      (Pipeline.next (registry passes).lexer <| .next (registry passes).parser <| .next (registry passes).elaborator <|
        pipelineAppend (match route with
          | .checked => Pipeline.next (registry passes).admission.toStage (.next (registry passes).lowerCore .done)
          | .unchecked => Pipeline.next (registry passes).eligibility (.next (registry passes).typing (.next (registry passes).lowerUnchecked .done)))
        (pipelineAppend (registry passes).mirPasses <| .next (registry passes).lowerMemory <| pipelineAppend (registry passes).memoryPasses <|
          .next (registry passes).buildSSA <| pipelineAppend (registry passes).ssaPasses <| .next (registry passes).buildBIR <|
          pipelineAppend (registry passes).birPasses <| .next (registry passes).emit .done)).run input := by
    cases route <;> rfl
  rw [chain]
  cases route <;>
    simp only [run, afterParse, bind_eq, append_run, next_run, mapError_bind, mapError_mapError,
      Function.comp_def, Failure.erase, mapError_id', pipelineAppend, bind_done] <;> rfl

/-- The driver's run on the production bundle at an LCB profile is covered by the
source-to-LCB theorem: its output is the output of `Slice0EndToEnd.registered_refines`. -/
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
      Slice0EndToEnd.SourceLCBRefines input.project program output := by
  have erased := run_erase (production (Slice0EndToEnd.LCBProfile target maxSlots maxStack maxWork))
    route input
  rw [ran] at erased
  exact Slice0EndToEnd.registered_refines route erased.symm

/-! ## Refusals -/

def _root_.Concrete.Interfaces.BackendKind.displayName : BackendKind → String
  | .llvm => "LLVM"
  | .lcb => "LCB"

/-- The CLI name of a registered resource bound. -/
def resourceName (rule : ConcreteSpec.Core.RuleId) : String :=
  if rule = ⟨``Profile.maxSSAWork, 1⟩ then "SSA work"
  else if rule = ⟨``BIR.frameSlots, 1⟩ then "BIR slots"
  else if rule = ⟨``LCBInput.trapCapacity, 1⟩ then "trap sites"
  else toString rule.name

/-- The CLI refusal for a post-elaboration stage failure on `backend`. -/
def _root_.Concrete.Interfaces.StageFailure.toRefusal (backend : BackendKind) :
    StageFailure → Refusal
  | .admission (.refused cause) => .source cause
  | .admission (.missingLocation reason) => .missingLocation reason
  | .admission (.fragment _) => .internal "admission input outside the slice fragment"
  | .admission .unmappedEvidence => .internal "admission evidence without a source location"
  | .resource bound =>
    .backendResource backend.displayName (resourceName bound.rule) bound.measured bound.limit
  | .unsupportedProfile rule => .backendProfile backend.displayName s!"unsupported profile ({rule.name})"
  | .unsupportedFeature _ cause =>
    .backendProfile backend.displayName s!"unsupported feature ({cause.rule.val.name})"
  | .lcbLinkingUnavailable =>
    .backendProfile backend.displayName "the program needs calls across LCB jobs"
  | .invalidInput rule => .internal s!"stage input violates {rule.name}"
  | .validationFailed rule _ => .internal s!"stage validation failed: {rule.name}"
  | .invalidLCBJob reason => Backend.LCB.jobRefusal reason

/-- Every stage failure keeps its exit class at the CLI. -/
theorem _root_.Concrete.Interfaces.StageFailure.toRefusal_exitCode (backend : BackendKind)
    (failure : StageFailure) : (failure.toRefusal backend).exitCode = failure.outcome.exitCode := by
  cases failure with
  | admission failure =>
    cases failure with
    | refused cause => exact admissionRefused_exitCode cause
    | missingLocation reason => exact admissionMissingLocation_exitCode reason
    | fragment _ => rfl
    | unmappedEvidence => rfl
  | invalidLCBJob reason => exact Backend.LCB.jobRefusal_exitCode reason
  | _ => rfl

/-- The CLI refusal for a failure of the registered chain on `backend`. -/
def Failure.toRefusal (backend : BackendKind) : Failure → Refusal
  | .lex refusal => Parse.ofLexRefusal refusal
  | .parse refusal => Refusal.ofParseRefusal refusal
  | .elaborate (.source cause) => .source cause
  | .elaborate (.unsupportedSlice _) => .internal "the elaborator does not support the slice"
  | .elaborate (.invalidTree _) => .internal "the parse tree is outside the elaboration domain"
  | .elaborate (.unexpectedExtension _) => .internal "the entry file has an unexpected extension"
  | .elaborate (.sliceMismatch _ _) => .internal "the parse tree belongs to another slice"
  | .admission failure => (StageFailure.admission failure).toRefusal backend
  | .stage failure => failure.toRefusal backend
  | .pass _ => .internal "an intra-IR pass failed"

/-! ## Kernel evaluation

The registered parser is impractical to evaluate in the kernel. Kernel controls run the
same chain with the parser run supplied by the certified sparse engine
(`Parse.KernelEval.parserEntry_run_of_sparse`). -/

/-- The run of `bytes` loaded as the project file `path` (`Stages.Input.load`), with the CLI
refusal map. `concrete build` loads its input the same way (`Stages.Input.ofPath`). -/
def loadRun {slice : Slice} {profile : Profile} (backend : BackendKind) (passes : Passes slice profile)
    (route : Route) (path : String) (bytes : ByteArray) : Except Refusal (BackendOutput profile) :=
  (Stages.Input.load path bytes).bind fun input =>
    (run passes route input.stageSource).mapError (Failure.toRefusal backend)

namespace KernelEval

/-- `run` with the parser run taken from the sparse engine; `none` if the engine stops. -/
def runSparse {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) : Option (Except Failure (BackendOutput profile)) :=
  match (registry passes).lexer.run input with
  | .error refusal => some (.error (.lex refusal))
  | .ok stream => (Parse.KernelEval.runEarlySparse stream.parserView).2.map fun
    | .error refusal => .error (.parse refusal)
    | .ok ast => afterParse passes route ast

theorem run_of_sparse {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {route : Route} {input : Source} {result : Except Failure (BackendOutput profile)}
    (h : runSparse passes route input = some result) : run passes route input = result := by
  unfold runSparse at h
  unfold run
  cases lexed : (registry passes).lexer.run input with
  | error refusal => rw [lexed] at h; cases h; rfl
  | ok stream =>
    rw [lexed] at h
    dsimp only at h
    cases parsed : (Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | none => rw [parsed] at h; cases h
    | some res =>
      rw [parsed] at h
      have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice) parsed
      change (((registry passes).parser.run stream).mapError Failure.parse >>= _) = _
      change (parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream = res at entry
      change ((parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream).mapError
        Failure.parse >>= _ = _
      rw [entry]
      cases res <;> cases h <;> rfl

/-- The CLI refusal of a sparse run (`some none` when the run succeeds). -/
def refusalSparse {slice : Slice} {profile : Profile} (backend : BackendKind)
    (passes : Passes slice profile) (route : Route) (input : Source) : Option (Option Refusal) :=
  (runSparse passes route input).map fun
    | .error failure => some (failure.toRefusal backend)
    | .ok _ => none

theorem refusal_of_sparse {slice : Slice} {profile : Profile} {backend : BackendKind}
    {passes : Passes slice profile} {route : Route} {input : Source} {refusal : Refusal}
    (h : refusalSparse backend passes route input = some (some refusal)) :
    (run passes route input).mapError (Failure.toRefusal backend) = .error refusal := by
  unfold refusalSparse at h
  cases sparse : runSparse passes route input with
  | none => rw [sparse] at h; cases h
  | some result =>
    rw [sparse] at h
    rw [run_of_sparse sparse]
    cases result with
    | error failure => cases h; rfl
    | ok _ => cases h

theorem ok_of_sparse {slice : Slice} {profile : Profile} {backend : BackendKind}
    {passes : Passes slice profile} {route : Route} {input : Source}
    (h : refusalSparse backend passes route input = some none) :
    (run passes route input).isOk = true := by
  unfold refusalSparse at h
  cases sparse : runSparse passes route input with
  | none => rw [sparse] at h; cases h
  | some result =>
    rw [sparse] at h
    rw [run_of_sparse sparse]
    cases result with
    | error _ => cases h
    | ok _ => rfl

/-- The CLI refusal of `loadRun` (`some none` when the run succeeds). -/
def loadRefusalSparse {slice : Slice} {profile : Profile} (backend : BackendKind)
    (passes : Passes slice profile) (route : Route) (path : String) (bytes : ByteArray) :
    Option (Option Refusal) :=
  match Stages.Input.load path bytes with
  | .error refusal => some (some refusal)
  | .ok input => refusalSparse backend passes route input.stageSource

theorem load_refusal_of_sparse {slice : Slice} {profile : Profile} {backend : BackendKind}
    {passes : Passes slice profile} {route : Route} {path : String} {bytes : ByteArray}
    {refusal : Refusal} (h : loadRefusalSparse backend passes route path bytes = some (some refusal)) :
    loadRun backend passes route path bytes = .error refusal := by
  unfold loadRefusalSparse at h
  unfold loadRun
  cases loaded : Stages.Input.load path bytes with
  | error r => rw [loaded] at h; cases h; rfl
  | ok input =>
    rw [loaded] at h
    exact refusal_of_sparse h

theorem load_ok_of_sparse {slice : Slice} {profile : Profile} {backend : BackendKind}
    {passes : Passes slice profile} {route : Route} {path : String} {bytes : ByteArray}
    (h : loadRefusalSparse backend passes route path bytes = some none) :
    (loadRun backend passes route path bytes).isOk = true := by
  unfold loadRefusalSparse at h
  unfold loadRun
  cases loaded : Stages.Input.load path bytes with
  | error r => rw [loaded] at h; cases h
  | ok input =>
    rw [loaded] at h
    have ok := ok_of_sparse (backend := backend) h
    change ((run passes route input.stageSource).mapError (Failure.toRefusal backend)).isOk = true
    cases hr : run passes route input.stageSource with
    | error _ => rw [hr] at ok; cases ok
    | ok _ => rfl

end KernelEval

/-- The registered checked-route output that `concrete build` writes for `backend`. -/
def build (backend : BackendKind) (target : Backend.LCB.Target) (input : Source) :
    Except Refusal (BackendOutput (productionProfile backend target)) :=
  (run (production (productionProfile backend target)) .checked input).mapError
    (Failure.toRefusal backend)

/-- A successful LCB build is the output of a successful registered run. -/
theorem build_lcb_ran {target : Backend.LCB.Target} {input : Source}
    {output : LCBInput (productionProfile .lcb target)}
    (built : build .lcb target input = .ok output) :
    run (production (productionProfile .lcb target)) .checked input = .ok output := by
  unfold build at built
  cases ran : run (production (productionProfile .lcb target)) .checked input with
  | error _ => rw [ran] at built; cases built
  | ok value => rw [ran] at built; cases built; rfl

/-! ## Source refusals before the target

The checked route's front end (lexer, parser, elaborator, admission) runs stages whose
types and values do not depend on the profile. `concrete build` runs it before it asks the
native helper for the target, so a source refusal wins over a target failure, and then
runs the rest of the same chain at the profile that target selects. `build_eq_phases` shows
that the two phases are exactly `build`. -/

/-- The checked route's front end of the registered chain. -/
def front {slice : Slice} {profile : Profile} (passes : Passes slice profile) (input : Source) :
    Except Failure (Admitted (sliceLanguage slice)) := do
  let stream ← ((registry passes).lexer.run input).mapError .lex
  let ast ← ((registry passes).parser.run stream).mapError .parse
  let pending ← ((registry passes).elaborator.run ast).mapError .elaborate
  ((registry passes).admission.run pending).mapError .admission

/-- The checked route of the registered chain after admission. -/
def afterAdmission {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (admitted : Admitted (sliceLanguage slice)) : Except Failure (BackendOutput profile) := do
  let r := registry passes
  let mir ← (r.lowerCore.run admitted).mapError .stage
  let mir ← (r.mirPasses.run mir).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory).mapError .stage
  let ssa ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa).mapError .stage
  let bir ← (r.birPasses.run bir).mapError .pass
  (r.emit.run bir).mapError .stage

private theorem bind_assoc' {ε α β γ : Type _} (x : Except ε α) (f : α → Except ε β)
    (g : β → Except ε γ) : (x.bind f).bind g = x.bind fun a => (f a).bind g := by
  cases x <;> rfl

/-- The carriers a checked run hands from stage to stage after admission, each the output of
its registered stage. -/
structure Carriers (slice : Slice) (profile : Profile) where
  mir : MIR (sliceLoweringLanguage slice) profile
  memory : Memory (sliceLoweringLanguage slice) profile
  ssa : SSA (sliceLoweringLanguage slice) profile
  bir : BIR (sliceLoweringLanguage slice) profile
  output : BackendOutput profile

/-- `afterAdmission`, keeping each stage's output. -/
def afterAdmissionCarriers {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (admitted : Admitted (sliceLanguage slice)) : Except Failure (Carriers slice profile) := do
  let r := registry passes
  let lowered ← (r.lowerCore.run admitted).mapError .stage
  let mir ← (r.mirPasses.run lowered).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory' ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory').mapError .stage
  let ssa' ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa').mapError .stage
  let bir' ← (r.birPasses.run bir).mapError .pass
  let output ← (r.emit.run bir').mapError .stage
  return ⟨lowered, memory, ssa, bir, output⟩

private theorem bind_map' {ε α β γ : Type _} (x : Except ε α) (f : α → Except ε β)
    (g : β → γ) : (x.bind f).map g = x.bind fun a => (f a).map g := by
  cases x <;> rfl

/-- The carriers' final output is the run's output. -/
theorem afterAdmissionCarriers_output {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (admitted : Admitted (sliceLanguage slice)) :
    (afterAdmissionCarriers passes admitted).map Carriers.output = afterAdmission passes admitted := by
  simp only [afterAdmissionCarriers, afterAdmission, bind_eq, bind_map']
  congr; funext; congr; funext; congr; funext; congr; funext; congr; funext; congr; funext
  congr; funext; congr; funext
  cases (registry passes).emit.run _ <;> rfl

private theorem bind_congr' {ε α β : Type _} {x : Except ε α} {f g : α → Except ε β}
    (h : ∀ a, f a = g a) : x.bind f = x.bind g := by
  cases x
  · rfl
  · exact h _

/-- The carriers of a run of either route, each the output of its registered stage. The
checked route's are its front end followed by `afterAdmissionCarriers` (`carriers_checked`);
their final output is the run's (`carriers_output`). -/
def carriers {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) : Except Failure (Carriers slice profile) := do
  let r := registry passes
  let stream ← (r.lexer.run input).mapError .lex
  let ast ← (r.parser.run stream).mapError .parse
  let pending ← (r.elaborator.run ast).mapError .elaborate
  let lowered ← match route with
    | .checked => do
      let admitted ← (r.admission.run pending).mapError .admission
      (r.lowerCore.run admitted).mapError .stage
    | .unchecked => do
      let prepared ← (r.eligibility.run pending).mapError .stage
      let core ← (r.typing.run prepared).mapError .stage
      (r.lowerUnchecked.run core).mapError .stage
  let mir ← (r.mirPasses.run lowered).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory' ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory').mapError .stage
  let ssa' ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa').mapError .stage
  let bir' ← (r.birPasses.run bir).mapError .pass
  let output ← (r.emit.run bir').mapError .stage
  return ⟨lowered, memory, ssa, bir, output⟩

/-- The carriers' final output is the run's output, on either route. -/
theorem carriers_output {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    (carriers passes route input).map Carriers.output = run passes route input := by
  cases route
  · simp only [carriers, run, afterParse, bind_eq, bind_map']
    iterate 12 refine bind_congr' fun _ => ?_
    cases (registry passes).emit.run _ <;> rfl
  · simp only [carriers, run, afterParse, bind_eq, bind_map']
    iterate 13 refine bind_congr' fun _ => ?_
    cases (registry passes).emit.run _ <;> rfl

private theorem mapError_bind_ok {ε ε' α β : Type _} {x : Except ε α} {f : ε → ε'}
    {g : α → Except ε' β} {c : β} (h : (x.mapError f).bind g = .ok c) :
    ∃ a, x = .ok a ∧ g a = .ok c := by
  cases x with
  | error => cases h
  | ok a => exact ⟨a, rfl, h⟩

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
  simp only [carriers, bind_eq] at ran
  obtain ⟨stream, lexed, ran⟩ := mapError_bind_ok ran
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
        ((r.emit.run bir').mapError Failure.stage).bind fun output =>
          pure ⟨lowered, memory, ssa, bir, output⟩) = .ok c →
      c.bir.WF (language := sliceLanguage slice0) := by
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
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    cases ran
    have memoryWF := stage_output (Memory.Validate.lowerMemory_validated (production profile) rfl)
      loweredWF lowerMemory
    have ssaWF := stage_output (Memory.ReferenceSSA.buildSSA_validated (production profile) rfl)
      memoryWF buildSSA
    exact stage_output (BIR.Build.build_registered_validated (production profile) rfl) ssaWF buildBIR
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

/-- The unchecked route's typed Core: lexer, parser, elaborator, eligibility and typing, the
input of the registered unchecked Core-to-MIR stage (`lowerUnchecked`). -/
def uncheckedCore {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) : Except Failure (CoreInput (sliceLanguage slice)) := do
  let stream ← ((registry passes).lexer.run input).mapError .lex
  let ast ← ((registry passes).parser.run stream).mapError .parse
  let pending ← ((registry passes).elaborator.run ast).mapError .elaborate
  let prepared ← ((registry passes).eligibility.run pending).mapError .stage
  ((registry passes).typing.run prepared).mapError .stage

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
  simp only [carriers, bind_eq] at ran
  obtain ⟨stream, lexed, ran⟩ := mapError_bind_ok ran
  obtain ⟨ast, parsed, ran⟩ := mapError_bind_ok ran
  obtain ⟨pending, elaborated, ran⟩ := mapError_bind_ok ran
  obtain ⟨prepared, eligible, ran⟩ := mapError_bind_ok ran
  obtain ⟨core, typed, ran⟩ := mapError_bind_ok ran
  obtain ⟨lowered, lowerUnchecked, ran⟩ := mapError_bind_ok ran
  obtain ⟨mir, mirPasses, ran⟩ := mapError_bind_ok ran
  obtain ⟨memory, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨memory', _, ran⟩ := mapError_bind_ok ran
  obtain ⟨ssa, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨ssa', _, ran⟩ := mapError_bind_ok ran
  obtain ⟨bir, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨bir', _, ran⟩ := mapError_bind_ok ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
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

/-- `uncheckedCore` with the parser run taken from the sparse engine; `none` if the engine
stops. -/
def KernelEval.uncheckedCoreSparse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) : Option (Except Failure (CoreInput (sliceLanguage slice))) :=
  match (registry passes).lexer.run input with
  | .error refusal => some (.error (.lex refusal))
  | .ok stream => (Parse.KernelEval.runEarlySparse stream.parserView).2.map fun
    | .error refusal => .error (.parse refusal)
    | .ok ast => do
      let pending ← ((registry passes).elaborator.run ast).mapError .elaborate
      let prepared ← ((registry passes).eligibility.run pending).mapError .stage
      ((registry passes).typing.run prepared).mapError .stage

theorem KernelEval.uncheckedCore_of_sparse {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {input : Source}
    {result : Except Failure (CoreInput (sliceLanguage slice))}
    (h : uncheckedCoreSparse passes input = some result) : uncheckedCore passes input = result := by
  unfold uncheckedCoreSparse at h
  unfold uncheckedCore
  cases lexed : (registry passes).lexer.run input with
  | error refusal => rw [lexed] at h; cases h; rfl
  | ok stream =>
    rw [lexed] at h
    dsimp only at h
    cases parsed : (Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | none => rw [parsed] at h; cases h
    | some res =>
      rw [parsed] at h
      have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice) parsed
      change (((registry passes).parser.run stream).mapError Failure.parse >>= _) = _
      change (parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream = res at entry
      change ((parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream).mapError
        Failure.parse >>= _ = _
      rw [entry]
      cases res <;> cases h <;> rfl

/-- The checked route's carriers are its front end followed by `afterAdmissionCarriers`. -/
theorem carriers_checked {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) :
    carriers passes .checked input = (front passes input).bind (afterAdmissionCarriers passes) := by
  simp only [carriers, front, bind_eq, bind_assoc']
  rfl

/-- The checked route is its front end followed by the rest of the chain. -/
theorem run_checked {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) :
    run passes .checked input = (front passes input).bind (afterAdmission passes) := by
  simp only [run, afterParse, front, bind_eq, bind_assoc']
  rfl

/-- The production front end is the same function at every profile. -/
theorem front_production (profile other : Profile) :
    front (production profile) = front (production other) := rfl

/-- The production front end; by `front_production` the profile it is stated at is
immaterial. -/
def frontProduction (input : Source) : Except Failure (Admitted (sliceLanguage slice0)) :=
  front (production (productionProfile .lcb .x86_64Linux)) input

/-- The CLI refusal of a front-end failure does not depend on the backend. -/
def Failure.FromFront : Failure → Prop
  | .lex _ | .parse _ | .elaborate _ | .admission _ => True
  | _ => False

theorem front_fromFront {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {input : Source} {failure : Failure} (failed : front passes input = .error failure) :
    failure.FromFront := by
  revert failed
  unfold front
  simp only [bind_eq]
  cases (registry passes).lexer.run input with
  | error _ => intro h; cases h; trivial
  | ok stream =>
    dsimp only [Except.mapError, Except.bind]
    cases (registry passes).parser.run stream with
    | error _ => intro h; cases h; trivial
    | ok ast =>
      dsimp only [Except.mapError, Except.bind]
      cases (registry passes).elaborator.run ast with
      | error _ => intro h; cases h; trivial
      | ok pending =>
        dsimp only [Except.mapError, Except.bind]
        cases (registry passes).admission.run pending with
        | error _ => intro h; cases h; trivial
        | ok _ => intro h; cases h

theorem Failure.toRefusal_fromFront {failure : Failure} (fromFront : failure.FromFront)
    (backend other : BackendKind) : failure.toRefusal backend = failure.toRefusal other := by
  cases failure with
  | lex _ | parse _ => rfl
  | elaborate refusal => cases refusal <;> rfl
  | admission failure => cases failure <;> rfl
  | stage _ | pass _ => cases fromFront

/-- The source phase of `concrete build`: the registered front end, with its CLI refusals. -/
def sourcePhase (input : Source) : Except Refusal (Admitted (sliceLanguage slice0)) :=
  (frontProduction input).mapError (Failure.toRefusal .lcb)

/-- The target phase of `concrete build`: the rest of the registered checked chain at the
profile of `backend` on `target`. -/
def finish (backend : BackendKind) (target : Backend.LCB.Target)
    (admitted : Admitted (sliceLanguage slice0)) :
    Except Refusal (BackendOutput (productionProfile backend target)) :=
  (afterAdmission (production (productionProfile backend target)) admitted).mapError
    (Failure.toRefusal backend)

/-- Running the source phase, then the target phase, is exactly `build`. -/
theorem build_eq_phases (backend : BackendKind) (target : Backend.LCB.Target) (input : Source) :
    build backend target input = (sourcePhase input).bind (finish backend target) := by
  unfold build sourcePhase finish frontProduction
  rw [run_checked, front_production (productionProfile backend target)
    (productionProfile .lcb .x86_64Linux)]
  cases failed : front (production (productionProfile .lcb .x86_64Linux)) input with
  | error failure =>
    exact congrArg Except.error (Failure.toRefusal_fromFront (front_fromFront failed) _ _)
  | ok admitted => rfl

/-- The LCB output of the CLI's two phases is the output of a successful registered run,
so `run_refines` covers it. -/
theorem finish_lcb_ran {target : Backend.LCB.Target} {input : Source}
    {admitted : Admitted (sliceLanguage slice0)} {output : LCBInput (productionProfile .lcb target)}
    (source : sourcePhase input = .ok admitted) (finished : finish .lcb target admitted = .ok output) :
    run (production (productionProfile .lcb target)) .checked input = .ok output :=
  build_lcb_ran (by rw [build_eq_phases, source]; exact finished)

/-! ## The failing stage of the target phase

A refusal certificate records where the checked route refused. The source phase is
profile-independent (`front_production`); the target phase runs at a profile, and
`stagedAfterAdmission` reports which of its stages refused. -/

/-- A stage of the checked route's target phase (`afterAdmission`). -/
inductive TargetStage where
  /-- Core lowering, Memory lowering, SSA construction and their intra-IR passes. -/
  | lowering
  /-- BIR construction, whose only refusal is the frame-slot bound (`BIR.Build.buildEntry`). -/
  | birSlots
  /-- The BIR passes (none in production) and the backend emitter. -/
  | emission
  deriving DecidableEq, Repr

/-- `afterAdmission`, with each failure tagged by the stage that reported it. -/
def stagedAfterAdmission {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (admitted : Admitted (sliceLanguage slice)) :
    Except (TargetStage × Failure) (BackendOutput profile) := do
  let r := registry passes
  let mir ← (r.lowerCore.run admitted).mapError fun f => (.lowering, .stage f)
  let mir ← (r.mirPasses.run mir).mapError fun f => (.lowering, .pass f)
  let memory ← (r.lowerMemory.run mir).mapError fun f => (.lowering, .stage f)
  let memory ← (r.memoryPasses.run memory).mapError fun f => (.lowering, .pass f)
  let ssa ← (r.buildSSA.run memory).mapError fun f => (.lowering, .stage f)
  let ssa ← (r.ssaPasses.run ssa).mapError fun f => (.lowering, .pass f)
  let bir ← (r.buildBIR.run ssa).mapError fun f => (.birSlots, .stage f)
  let bir ← (r.birPasses.run bir).mapError fun f => (.emission, .pass f)
  (r.emit.run bir).mapError fun f => (.emission, .stage f)

private theorem tagged_bind {ε α β : Type _} (s : TargetStage) (g : ε → Failure) (x : Except ε α)
    (k : α → Except (TargetStage × Failure) β) :
    ((x.mapError fun e => (s, g e)).bind k).mapError Prod.snd =
      (x.mapError g).bind fun a => (k a).mapError Prod.snd := by
  cases x <;> rfl

private theorem tagged_last {ε α : Type _} (s : TargetStage) (g : ε → Failure) (x : Except ε α) :
    (x.mapError fun e => (s, g e)).mapError Prod.snd = x.mapError g := by
  cases x <;> rfl

/-- Forgetting the stage tags gives exactly `afterAdmission`. -/
theorem stagedAfterAdmission_mapError {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (admitted : Admitted (sliceLanguage slice)) :
    (stagedAfterAdmission passes admitted).mapError Prod.snd = afterAdmission passes admitted := by
  simp only [stagedAfterAdmission, afterAdmission, bind_eq, tagged_bind, tagged_last]

/-- A target-phase failure is reported by exactly one stage. -/
theorem afterAdmission_error_staged {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {admitted : Admitted (sliceLanguage slice)} {failure : Failure}
    (failed : afterAdmission passes admitted = .error failure) :
    ∃ stage, stagedAfterAdmission passes admitted = .error (stage, failure) := by
  rw [← stagedAfterAdmission_mapError] at failed
  cases staged : stagedAfterAdmission passes admitted with
  | error e => rw [staged] at failed; cases failed; exact ⟨e.1, rfl⟩
  | ok _ => rw [staged] at failed; cases failed

/-- A staged target-phase failure is a failure of `afterAdmission`. -/
theorem afterAdmission_error_of_staged {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {admitted : Admitted (sliceLanguage slice)}
    {stage : TargetStage} {failure : Failure}
    (staged : stagedAfterAdmission passes admitted = .error (stage, failure)) :
    afterAdmission passes admitted = .error failure := by
  rw [← stagedAfterAdmission_mapError, staged]; rfl

namespace KernelEval

/-- `front` with the parser run taken from the sparse engine; `none` if the engine stops. -/
def frontSparse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) : Option (Except Failure (Admitted (sliceLanguage slice))) :=
  match (registry passes).lexer.run input with
  | .error refusal => some (.error (.lex refusal))
  | .ok stream => (Parse.KernelEval.runEarlySparse stream.parserView).2.map fun
    | .error refusal => .error (.parse refusal)
    | .ok ast => do
      let pending ← ((registry passes).elaborator.run ast).mapError .elaborate
      ((registry passes).admission.run pending).mapError .admission

theorem front_of_sparse {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {input : Source} {result : Except Failure (Admitted (sliceLanguage slice))}
    (h : frontSparse passes input = some result) : front passes input = result := by
  unfold frontSparse at h
  unfold front
  cases lexed : (registry passes).lexer.run input with
  | error refusal => rw [lexed] at h; cases h; rfl
  | ok stream =>
    rw [lexed] at h
    dsimp only at h
    cases parsed : (Parse.KernelEval.runEarlySparse stream.parserView).2 with
    | none => rw [parsed] at h; cases h
    | some res =>
      rw [parsed] at h
      have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice) parsed
      change (((registry passes).parser.run stream).mapError Failure.parse >>= _) = _
      change (parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream = res at entry
      change ((parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream).mapError
        Failure.parse >>= _ = _
      rw [entry]
      cases res <;> cases h <;> rfl

/-- The CLI's two phases on `input` with the target phase at `profile` and its stage tags: the
source phase's refusal, or the target phase's failing stage and CLI refusal (`none` when the
target phase succeeds); `none` if the sparse engine stops. -/
def phasesSparse (profile : Profile) (input : Source) :
    Option (Except Refusal (Option (TargetStage × Refusal))) :=
  (frontSparse (production (productionProfile .lcb .x86_64Linux)) input).map fun
    | .error failure => .error (failure.toRefusal .lcb)
    | .ok admitted => .ok (match stagedAfterAdmission (production profile) admitted with
      | .error (stage, failure) => some (stage, failure.toRefusal profile.backend)
      | .ok _ => none)

theorem source_refusal_of_sparse {profile : Profile} {input : Source} {refusal : Refusal}
    (h : phasesSparse profile input = some (.error refusal)) : sourcePhase input = .error refusal := by
  unfold phasesSparse at h
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux)) input with
  | none => rw [sparse] at h; cases h
  | some result =>
    rw [sparse] at h
    unfold sourcePhase frontProduction
    rw [front_of_sparse sparse]
    cases result with
    | error failure => cases h; rfl
    | ok _ => cases h

theorem target_refusal_of_sparse {profile : Profile} {input : Source} {stage : TargetStage}
    {refusal : Refusal} (h : phasesSparse profile input = some (.ok (some (stage, refusal)))) :
    ∃ admitted failure, sourcePhase input = .ok admitted ∧
      stagedAfterAdmission (production profile) admitted = .error (stage, failure) ∧
      failure.toRefusal profile.backend = refusal := by
  unfold phasesSparse at h
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux)) input with
  | none => rw [sparse] at h; cases h
  | some result =>
    rw [sparse] at h
    unfold sourcePhase frontProduction
    rw [front_of_sparse sparse]
    cases result with
    | error _ => cases h
    | ok admitted =>
      refine ⟨admitted, ?_⟩
      cases staged : stagedAfterAdmission (production profile) admitted with
      | error e =>
        obtain ⟨stage', failure⟩ := e
        simp only [staged, Option.map_some, Option.some.injEq, Except.ok.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        exact ⟨failure, rfl, rfl, rfl⟩
      | ok _ => simp [staged] at h

theorem target_ok_of_sparse {profile : Profile} {input : Source}
    (h : phasesSparse profile input = some (.ok none)) :
    ∃ admitted output, sourcePhase input = .ok admitted ∧
      stagedAfterAdmission (production profile) admitted = .ok output := by
  unfold phasesSparse at h
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux)) input with
  | none => rw [sparse] at h; cases h
  | some result =>
    rw [sparse] at h
    unfold sourcePhase frontProduction
    rw [front_of_sparse sparse]
    cases result with
    | error _ => cases h
    | ok admitted =>
      refine ⟨admitted, ?_⟩
      cases staged : stagedAfterAdmission (production profile) admitted with
      | error _ => simp [staged] at h
      | ok output => exact ⟨output, rfl, rfl⟩

end KernelEval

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
