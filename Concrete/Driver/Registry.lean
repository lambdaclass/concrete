import Concrete.Core.LowerMIR
import Concrete.Memory.Validate
import Concrete.Memory.ReferenceSSA
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit
import Concrete.Backend.LCBRefusal
import Concrete.Parse
import Concrete.Stages

/-!
# The registered Slice 0 pipeline as run by `concrete build`

`production` is the pass bundle the CLI runs, written field by field; it satisfies the wiring
hypotheses of the stage coverage gate (`production_wired`).

`RoutePipeline.run` reports a failure as `Σ R : Type, R`. `run` executes the same stage
values in the registered chain's order and keeps each failure's type, and `run_erase` shows
that erasing those types gives the registry's run on every input.

This module is the executable driver: it does not import the source-to-LCB theorem, so the
checks that only run the registered pipeline (and the mutation controls that rebuild them)
do not depend on that proof. `Concrete.Driver.Refines` checks that `production` is exactly
`Slice0EndToEnd.passes`, the bundle `registered_refines` quantifies over, and transfers the
theorem and the stage invariants to the driver's run (`run_refines`, `carriers_bir_wf`,
`carriers_unchecked_mir`).
-/

namespace Concrete.Driver

open Concrete.Interfaces Concrete.Contracts ConcreteSpec.Transition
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
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSAWithWork
  buildBIR := Concrete.BIR.Build.build
  emit := Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)


/-- The wiring hypotheses under which the stage coverage gate's edge theorems apply
(`scripts/checks/compiler/stage_coverage.lean`). The LLVM printer premise is trust, not wiring. -/
structure Wired {profile : Profile} (passes : Passes slice0 profile) : Prop where
  lex : passes.lex = Concrete.Lex.lexStream
  elaborate : passes.elaborate = Concrete.IntegratedCore.elaborate slice0
  checkCore : passes.checkCore = ConcreteSpec.Admission.checkInput
  lowerCore : passes.lowerCore = Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked : passes.lowerUnchecked = Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory : passes.lowerMemory = Concrete.Memory.Validate.lowerMemory
  buildSSA : passes.buildSSA = Concrete.Memory.ReferenceSSA.buildSSAWithWork
  buildBIR : passes.buildBIR = Concrete.BIR.Build.build
  emit : passes.emit = Concrete.Backend.ValidateEmit.emit (language := sliceLanguage slice0)
  noPasses : ∀ k, passes.passesAt k = []

theorem production_wired (profile : Profile) : Wired (production profile) :=
  ⟨rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, rfl, fun _ => rfl⟩

/-- An empty pass list satisfies the gate's pass-certification hypothesis at every IR point. -/
theorem Wired.passesCertified {profile : Profile} {passes : Passes slice0 profile}
    (wired : Wired passes) (k : IRPoint) :
    ∀ pass ∈ passes.passesAt k, PassAt.Certified (language := sliceLanguage slice0) k pass := by
  intro pass member
  rw [wired.noPasses k] at member
  cases member

/-- Decided 2026-12-05: the Slice 0 SSA checker budget, the default of `budgets.ssa-work-ticks`
(decided 2026-12-06). -/
def productionSSAWork : Nat := 64000000

/-- The effective SSA work limit of a decoded manifest: its `budgets.ssa-work-ticks`, or the
default when the manifest, the table or the key is absent. -/
def ssaWorkOf (settings : ConcreteSpec.Project.Manifest.Settings) : Nat :=
  settings.ssaWorkTicks.getD productionSSAWork

/-- An omitted key and the explicit default give the same effective limit. -/
theorem ssaWorkOf_default (pin : Option ConcreteSpec.Project.Manifest.Pin) :
    ssaWorkOf ⟨pin, none⟩ = ssaWorkOf ⟨pin, some productionSSAWork⟩ := rfl

-- Realize the equation lemma here, its owner (`Concrete.Certificate` evaluates it in the kernel).
#guard_msgs (drop info) in #print axioms ssaWorkOf.eq_1

/-- No pre-cutover check limited BIR frame slots. The bound is chosen to be far above
any Slice 0 fixture, but no reachable-slot bound proves that it refuses no program the
pre-cutover CLI accepted (unverified, ISS-0155); production values await an owner
decision. -/
def productionBIRSlots : Nat := 2 ^ 32

/-- No Slice 0 stage consults the image stack budget. It is the default main-thread
stack limit on the supported hosts (ISS-0155). -/
def productionImageStackBytes : Nat := 8 * 1024 * 1024

/-- The profile of a `concrete build` for one backend on the native helper's target, at the
effective SSA work limit `ssaWork` of the project's manifest (`ssaWorkOf`). -/
abbrev productionProfile (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork : Nat) :
    Profile :=
  ⟨backend, target, productionBIRSlots, productionImageStackBytes, ssaWork⟩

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

/-! ## Refusals -/

def _root_.Concrete.Interfaces.BackendKind.displayName : BackendKind → String
  | .llvm => "LLVM"
  | .lcb => "LCB"

/-- The CLI name of a registered resource bound. -/
def resourceName (rule : ConcreteSpec.Core.RuleId) : String :=
  if rule = ⟨``BIR.frameSlots, 1⟩ then "BIR slots"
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
    if bound.rule = ⟨``Profile.maxSSAWork, 1⟩ then .ssaWork backend.displayName bound.measured bound.limit
    else .backendResource backend.displayName (resourceName bound.rule) bound.measured bound.limit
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
  | resource bound =>
    change (if _ then _ else _ : Refusal).exitCode = _
    split <;> rfl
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
def build (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork : Nat) (input : Source) :
    Except Refusal (BackendOutput (productionProfile backend target ssaWork)) :=
  (run (production (productionProfile backend target ssaWork)) .checked input).mapError
    (Failure.toRefusal backend)

/-- A successful LCB build is the output of a successful registered run. -/
theorem build_lcb_ran {target : Backend.LCB.Target} {ssaWork : Nat} {input : Source}
    {output : LCBInput (productionProfile .lcb target ssaWork)}
    (built : build .lcb target ssaWork input = .ok output) :
    run (production (productionProfile .lcb target ssaWork)) .checked input = .ok output := by
  unfold build at built
  cases ran : run (production (productionProfile .lcb target ssaWork)) .checked input with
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
  /-- The SSA carrier `buildSSA` hands off, without the work left beside it. -/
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
  return ⟨lowered, memory, ssa.1, bir, output⟩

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
  return ⟨lowered, memory, ssa.1, bir, output⟩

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

/-- A successful bind after a stage whose failure is wrapped: the stage succeeded, and the rest
of the run succeeded from its output. -/
theorem mapError_bind_ok {ε ε' α β : Type _} {x : Except ε α} {f : ε → ε'}
    {g : α → Except ε' β} {c : β} (h : (x.mapError f).bind g = .ok c) :
    ∃ a, x = .ok a ∧ g a = .ok c := by
  cases x with
  | error => cases h
  | ok a => exact ⟨a, rfl, h⟩

/-- **The SSA endpoints of a run**, on either route, read from what the run stores. The Memory
passes hand on `memory` from the run's Memory carrier `c.memory`, `buildSSA` hands off `built`
from `memory`, and `built`'s carrier is the run's `c.ssa`. The SSA passes hand on `passed` from
`built`. `buildBIR` hands off the run's BIR carrier `c.bir` from `passed` (on this branch the run
stores what `buildBIR` hands off, before the BIR passes), the BIR passes hand on `bir'` from
`c.bir`, and the emitter's output from `bir'` is the run's output `c.output`. Every stage is a
function, so the run determines each carrier named here. On `main` since `9c6d25c7d` the carriers
are the post-pass programs, so `c.memory` is `memory`, `c.ssa` is `passed.1` and `c.bir` is the
emitter's input `bir'`: when this branch is rebased the Memory, SSA and BIR conjuncts are restated
against those, and the emitter conjunct is unchanged. -/
theorem carriers_ssa {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) {c : Carriers slice profile}
    (ran : carriers passes route input = .ok c) :
    ∃ memory built passed bir',
      (registry passes).memoryPasses.run c.memory = .ok memory ∧
      (registry passes).buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
      (registry passes).ssaPasses.run built = .ok passed ∧
      (registry passes).buildBIR.run passed = .ok c.bir ∧
      (registry passes).birPasses.run c.bir = .ok bir' ∧
      (registry passes).emit.run bir' = .ok c.output := by
  let r := registry passes
  have tail : ∀ {lowered : MIR (sliceLoweringLanguage slice) profile},
      ((r.mirPasses.run lowered).mapError Failure.pass).bind (fun mir =>
        ((r.lowerMemory.run mir).mapError Failure.stage).bind fun memory =>
        ((r.memoryPasses.run memory).mapError Failure.pass).bind fun memory' =>
        ((r.buildSSA.run memory').mapError Failure.stage).bind fun ssa =>
        ((r.ssaPasses.run ssa).mapError Failure.pass).bind fun ssa' =>
        ((r.buildBIR.run ssa').mapError Failure.stage).bind fun bir =>
        ((r.birPasses.run bir).mapError Failure.pass).bind fun bir' =>
        ((r.emit.run bir').mapError Failure.stage).bind fun output =>
          pure ⟨lowered, memory, ssa.1, bir, output⟩) = .ok c →
      ∃ memory built passed bir', r.memoryPasses.run c.memory = .ok memory ∧
        r.buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
        r.ssaPasses.run built = .ok passed ∧ r.buildBIR.run passed = .ok c.bir ∧
        r.birPasses.run c.bir = .ok bir' ∧ r.emit.run bir' = .ok c.output := by
    intro lowered ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨memory', memoryPasses, ran⟩ := mapError_bind_ok ran
    obtain ⟨built, buildSSA, ran⟩ := mapError_bind_ok ran
    obtain ⟨passed, ssaPasses, ran⟩ := mapError_bind_ok ran
    obtain ⟨bir, buildBIR, ran⟩ := mapError_bind_ok ran
    obtain ⟨bir', birPasses, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, emitted, ran⟩ := mapError_bind_ok ran
    cases ran
    exact ⟨memory', built, passed, bir', memoryPasses, buildSSA, rfl, ssaPasses, buildBIR,
      birPasses, emitted⟩
  simp only [carriers, bind_eq] at ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  cases route with
  | checked =>
    dsimp only at ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    exact tail ran
  | unchecked =>
    dsimp only at ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    exact tail ran

/-- `carriers` after the parser: elaboration, the route's lowering and the shared tail. -/
def carriersAfterParse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (ast : Parsed ((sliceGrammar slice).value (sliceGrammar slice).start)) :
    Except Failure (Carriers slice profile) := do
  let r := registry passes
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
  return ⟨lowered, memory, ssa.1, bir, output⟩

theorem carriers_eq_afterParse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    carriers passes route input =
      (((registry passes).lexer.run input).mapError Failure.lex >>= fun stream =>
        ((registry passes).parser.run stream).mapError Failure.parse >>= carriersAfterParse passes route) :=
  rfl

/-- `carriers` with the parser run taken from the sparse engine; `none` if the engine stops. -/
def KernelEval.carriersSparse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) : Option (Except Failure (Carriers slice profile)) :=
  match (registry passes).lexer.run input with
  | .error refusal => some (.error (.lex refusal))
  | .ok stream => (Parse.KernelEval.runEarlySparse stream.parserView).2.map fun
    | .error refusal => .error (.parse refusal)
    | .ok ast => carriersAfterParse passes route ast

theorem KernelEval.carriers_of_sparse {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {route : Route} {input : Source} {result : Except Failure (Carriers slice profile)}
    (h : carriersSparse passes route input = some result) : carriers passes route input = result := by
  unfold carriersSparse at h
  rw [carriers_eq_afterParse]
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

/-- Whether the sparse-engine run succeeds with carriers satisfying `test`. -/
def KernelEval.carriersTest {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) (test : Carriers slice profile → Bool) : Bool :=
  match carriersSparse passes route input with
  | some (.ok c) => test c
  | _ => false

/-- A run the kernel evaluates, with the parser run from the certified sparse engine
(`carriers_of_sparse`), to carriers satisfying `test`. -/
theorem KernelEval.carriers_of_test {slice : Slice} {profile : Profile}
    {passes : Passes slice profile} {route : Route} {input : Source}
    {test : Carriers slice profile → Bool} (h : carriersTest passes route input test = true) :
    ∃ c, carriers passes route input = .ok c ∧ test c = true := by
  unfold carriersTest at h
  revert h
  cases sparse : carriersSparse passes route input with
  | none => intro h; cases h
  | some result =>
    cases result with
    | error _ => intro h; cases h
    | ok c => intro h; exact ⟨c, carriers_of_sparse sparse, h⟩

/-- The unchecked route's typed Core: lexer, parser, elaborator, eligibility and typing, the
input of the registered unchecked Core-to-MIR stage (`lowerUnchecked`). -/
def uncheckedCore {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) : Except Failure (CoreInput (sliceLanguage slice)) := do
  let stream ← ((registry passes).lexer.run input).mapError .lex
  let ast ← ((registry passes).parser.run stream).mapError .parse
  let pending ← ((registry passes).elaborator.run ast).mapError .elaborate
  let prepared ← ((registry passes).eligibility.run pending).mapError .stage
  ((registry passes).typing.run prepared).mapError .stage

-- Realize the equation lemma here, its owner (`Driver.carriers_unchecked_mir` unfolds it).
#guard_msgs (drop info) in #print axioms uncheckedCore.eq_1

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
  front (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input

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
def finish (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork : Nat)
    (admitted : Admitted (sliceLanguage slice0)) :
    Except Refusal (BackendOutput (productionProfile backend target ssaWork)) :=
  (afterAdmission (production (productionProfile backend target ssaWork)) admitted).mapError
    (Failure.toRefusal backend)

/-- Running the source phase, then the target phase, is exactly `build`. -/
theorem build_eq_phases (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork : Nat)
    (input : Source) :
    build backend target ssaWork input = (sourcePhase input).bind (finish backend target ssaWork) := by
  unfold build sourcePhase finish frontProduction
  rw [run_checked, front_production (productionProfile backend target ssaWork)
    (productionProfile .lcb .x86_64Linux productionSSAWork)]
  cases failed : front (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input with
  | error failure =>
    exact congrArg Except.error (Failure.toRefusal_fromFront (front_fromFront failed) _ _)
  | ok admitted => rfl

/-- The LCB output of the CLI's two phases is the output of a successful registered run,
so `run_refines` covers it. -/
theorem finish_lcb_ran {target : Backend.LCB.Target} {ssaWork : Nat} {input : Source}
    {admitted : Admitted (sliceLanguage slice0)} {output : LCBInput (productionProfile .lcb target ssaWork)}
    (source : sourcePhase input = .ok admitted)
    (finished : finish .lcb target ssaWork admitted = .ok output) :
    run (production (productionProfile .lcb target ssaWork)) .checked input = .ok output :=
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
  (frontSparse (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input).map fun
    | .error failure => .error (failure.toRefusal .lcb)
    | .ok admitted => .ok (match stagedAfterAdmission (production profile) admitted with
      | .error (stage, failure) => some (stage, failure.toRefusal profile.backend)
      | .ok _ => none)

theorem source_refusal_of_sparse {profile : Profile} {input : Source} {refusal : Refusal}
    (h : phasesSparse profile input = some (.error refusal)) : sourcePhase input = .error refusal := by
  unfold phasesSparse at h
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input with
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
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input with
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
  cases sparse : frontSparse (production (productionProfile .lcb .x86_64Linux productionSSAWork)) input with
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

end Concrete.Driver
