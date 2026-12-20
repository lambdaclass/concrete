import Concrete.Core.LowerMIR
import Concrete.Memory.Validate
import Concrete.Memory.ReferenceSSA
import Concrete.BIR.Build
import Concrete.Backend.ValidateEmit
import Concrete.Backend.LCBRefusal
import Concrete.ElaborationWork
import Concrete.Parse
import Concrete.Stages
import Concrete.Driver.Registration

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

/-- The Slice 0 pass bundle that `concrete build` runs, with no intra-IR passes. Its lexer and elaborator
compile to their charged forms (`Lex.lexStream_eq_run`, `ElaborationWork.elaborate_eq_run`). The parser
is not a pass of the bundle: the sealed registry fixes it, and the functions below run `ParserWork.parse`,
the same entry by definition, which compiles to its charged form (`ParserWork.parse_eq_run`). -/
def production (profile : Profile) : Passes slice0 profile where
  lex := Concrete.Lex.lexStream
  elaborate := Concrete.ElaborationWork.elaborate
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
theorem ssaWorkOf_default (pin : Option ConcreteSpec.Project.Manifest.Pin) (stack : Option Nat)
    (clauses : List ConcreteSpec.Project.Clause) :
    ssaWorkOf ⟨pin, none, stack, clauses⟩ = ssaWorkOf ⟨pin, some productionSSAWork, stack, clauses⟩ :=
  rfl

/-- A function giving the effective SSA work limit of a manifest's settings uses the decided
default (`Manifest.ssaWorkTicksDefault`) when the key is absent and the key's value otherwise. -/
def BudgetIsDecided (workOf : ConcreteSpec.Project.Manifest.Settings → Nat) : Prop :=
  ∀ settings, workOf settings =
    settings.ssaWorkTicks.getD ConcreteSpec.Project.Manifest.ssaWorkTicksDefault

/-- **The default SSA work budget is the decided one.** The compiler's effective limit is the
manifest's `budgets.ssa-work-ticks`, or the specification's default when the key is absent. -/
theorem defaultBudgetIsDecided : BudgetIsDecided ssaWorkOf := fun _ => rfl

-- Realize the equation lemma here, its owner (`ConcreteChecks.Certificate` evaluates it in the kernel).
#guard_msgs (drop info) in #print axioms ssaWorkOf.eq_1

/-- The BIR frame-slot bound. No slice-0 source within the source limits reaches it
(`NoOverRefusal.frameSlots_unreached`): its 8,192 tokens give at most 8,192 * 8,195 slots. -/
def productionBIRSlots : Nat := 2 ^ 32

/-- Decided 2026-12-06 (stack-budget amendment): the default whole-program image stack budget
(8 MiB) when the manifest, `[policy]` table, or `policy.max-stack-bytes` key is absent. -/
def productionImageStackBytes : Nat := 8 * 1024 * 1024

/-- The effective image stack budget of a decoded manifest: its `policy.max-stack-bytes`, or
`productionImageStackBytes` (8 MiB) when the manifest, table, or key is absent
(`docs/decisions.md#amendment-2026-12-06-stack-budget`). -/
def imageStackBytesOf (settings : ConcreteSpec.Project.Manifest.Settings) : Nat :=
  settings.maxStackBytes.getD productionImageStackBytes

/-- An omitted `policy.max-stack-bytes` key and the explicit 8 MiB default give the same effective
stack budget. -/
theorem imageStackBytesOf_default (pin : Option ConcreteSpec.Project.Manifest.Pin)
    (ticks : Option Nat) (clauses : List ConcreteSpec.Project.Clause) :
    imageStackBytesOf ⟨pin, ticks, none, clauses⟩ =
      imageStackBytesOf ⟨pin, ticks, some productionImageStackBytes, clauses⟩ := rfl

-- Realize the equation lemma here, its owner (`ConcreteChecks.Certificate` evaluates it in the kernel).
#guard_msgs (drop info) in #print axioms imageStackBytesOf.eq_1

/-- The profile of a `concrete build` for one backend at the selected native target, the effective
SSA work limit `ssaWork` (`ssaWorkOf`) and the image stack budget `imageStack` (`imageStackBytesOf`:
the project's `[policy] max-stack-bytes`, or the 8 MiB default), which the image claim compares the
image's stack demand with (docs/decisions.md#decided-2026-12-11-image-stack-demand, item 3). No stage
of the chain reads the stack budget. -/
abbrev productionProfile (backend : BackendKind) (target : Backend.LCB.Target)
    (ssaWork imageStack : Nat) : Profile :=
  ⟨backend, target, productionBIRSlots, imageStack, ssaWork⟩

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
  let ast ← (ParserWork.parse slice stream).mapError .parse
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

/-! ## Registered instances

Each key `(slice, backend, route)` selects at most one executable instance (`select`). The
CLI runs the instance it selects at a full profile of the key's backend (`runFor`). -/

/-- The Slice 0 instance of `(backend, route)`: the production bundle at every profile of
`backend`. -/
def slice0Instance (backend : BackendKind) (route : Route) :
    ExecutableInstance ⟨slice0, backend, route⟩ :=
  ⟨fun p => production p.val⟩

/-- The registered keys, in report order. -/
def registeredKeys : List InstanceKey :=
  [⟨slice0, .lcb, .checked⟩, ⟨slice0, .lcb, .unchecked⟩,
   ⟨slice0, .llvm, .checked⟩, ⟨slice0, .llvm, .unchecked⟩]

/-- The executable instance a key registers. A slice without a registered instance is
refused. -/
def select (key : InstanceKey) : Except Refusal (ExecutableInstance key) :=
  match key with
  | ⟨slice, backend, route⟩ =>
    if h : slice = slice0 then by subst h; exact .ok (slice0Instance backend route)
    else .error (.internal s!"no registered instance for slice {slice.val}")

/-- Selection succeeds exactly on the registered keys. -/
theorem select_ok_iff (key : InstanceKey) :
    (∃ inst, select key = .ok inst) ↔ key ∈ registeredKeys := by
  obtain ⟨slice, backend, route⟩ := key
  by_cases h : slice = slice0
  · subst h
    refine ⟨fun _ => ?_, fun _ => ⟨_, rfl⟩⟩
    cases backend <;> cases route <;> decide
  · constructor
    · rintro ⟨_, hsel⟩
      simp only [select, h, dite_false] at hsel
      cases hsel
    · intro hmem
      simp only [registeredKeys, List.mem_cons, InstanceKey.mk.injEq, List.not_mem_nil] at hmem
      rcases hmem with ⟨h', _⟩ | ⟨h', _⟩ | ⟨h', _⟩ | ⟨h', _⟩ | hmem <;>
        first | exact (h h').elim | exact hmem.elim

/-- A Slice 0 key selects its registered instance. -/
theorem select_slice0 (backend : BackendKind) (route : Route) :
    select ⟨slice0, backend, route⟩ = .ok (slice0Instance backend route) := rfl

-- A slice without a registered instance is refused at selection.
example : (select ⟨⟨⟨1, by decide⟩⟩, .lcb, .checked⟩).toBool = false := by decide

/-- The run of a selected instance at a profile of its backend. -/
def runFor {key : InstanceKey} (inst : ExecutableInstance key) (p : ProfileFor key.backend)
    (input : Source) : Except Failure (BackendOutput p.val) :=
  run (inst.passes p) key.route input

/-- The registered checked-route output that `concrete build` writes for `backend`: the run
of the Slice 0 checked instance of `backend` at the production profile. -/
def build (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat) (input : Source) :
    Except Refusal (BackendOutput (productionProfile backend target ssaWork imageStack)) :=
  (runFor (slice0Instance backend .checked)
    ⟨productionProfile backend target ssaWork imageStack, rfl⟩
    input).mapError (Failure.toRefusal backend)

/-- `build` runs the production bundle on the checked route. -/
theorem build_eq_run (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Source) :
    build backend target ssaWork imageStack input =
      (run (production (productionProfile backend target ssaWork imageStack)) .checked input).mapError
        (Failure.toRefusal backend) := rfl

/-- A successful LCB build is the output of a successful registered run. -/
theorem build_lcb_ran {target : Backend.LCB.Target} {ssaWork imageStack : Nat}
    {input : Source}
    {output : LCBInput (productionProfile .lcb target ssaWork imageStack)}
    (built : build .lcb target ssaWork imageStack input = .ok output) :
    run (production (productionProfile .lcb target ssaWork imageStack)) .checked input = .ok output := by
  rw [build_eq_run] at built
  cases ran : run (production (productionProfile .lcb target ssaWork imageStack)) .checked input with
  | error _ => rw [ran] at built; cases built
  | ok value => rw [ran] at built; cases built; rfl

/-- A successful LLVM build is the output of a successful registered run. -/
theorem build_llvm_ran {target : Backend.LCB.Target} {ssaWork imageStack : Nat}
    {input : Source}
    {output : LLVMInput (productionProfile .llvm target ssaWork imageStack)}
    (built : build .llvm target ssaWork imageStack input = .ok output) :
    run (production (productionProfile .llvm target ssaWork imageStack)) .checked input = .ok output := by
  rw [build_eq_run] at built
  cases ran : run (production (productionProfile .llvm target ssaWork imageStack)) .checked input with
  | error _ => rw [ran] at built; cases built
  | ok value => rw [ran] at built; cases built; rfl

/-! ## Source refusals before the target

The checked route's front end (lexer, parser, elaborator, admission) runs stages whose
types and values do not depend on the profile. `concrete build` runs it before it selects the
native target, so a source refusal wins over a target failure, and then
runs the rest of the same chain at the profile that target selects. `build_eq_phases` shows
that the two phases are exactly `build`. -/

/-- The checked route's front end of the registered chain. -/
def front {slice : Slice} {profile : Profile} (passes : Passes slice profile) (input : Source) :
    Except Failure (Admitted (sliceLanguage slice)) := do
  let stream ← ((registry passes).lexer.run input).mapError .lex
  let ast ← (ParserWork.parse slice stream).mapError .parse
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

/-- The carriers a run hands on after the front end: the MIR, Memory, SSA and BIR programs each
pass block hands to the next stage (the post-pass programs, so the BIR is the emitter's input),
and the emitted output. -/
structure Carriers (slice : Slice) (profile : Profile) where
  mir : MIR (sliceLoweringLanguage slice) profile
  memory : Memory (sliceLoweringLanguage slice) profile
  /-- The SSA carrier the SSA passes hand on, without the work left beside it. -/
  ssa : SSA (sliceLoweringLanguage slice) profile
  bir : BIR (sliceLoweringLanguage slice) profile
  output : BackendOutput profile

/-- `afterAdmission`, keeping each pass block's output and the emitted output. -/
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
  return ⟨mir, memory', ssa'.1, bir', output⟩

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

/-- The carriers a run hands to the emitter: `Carriers` without the emitted output. -/
structure Handoff (slice : Slice) (profile : Profile) where
  mir : MIR (sliceLoweringLanguage slice) profile
  memory : Memory (sliceLoweringLanguage slice) profile
  ssa : SSA (sliceLoweringLanguage slice) profile
  /-- The emitter's input. -/
  bir : BIR (sliceLoweringLanguage slice) profile

/-- The run of `route` until the BIR passes hand on the emitter's input: `carriers` without the
emitter. Where the emitter refuses, `bir` is the program it refused. -/
def handoff {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) : Except Failure (Handoff slice profile) := do
  let r := registry passes
  let stream ← (r.lexer.run input).mapError .lex
  let ast ← (ParserWork.parse slice stream).mapError .parse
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
  return ⟨mir, memory', ssa'.1, bir'⟩

/-- The carriers of a run of either route, each pass block's output and the emitted output: the
carriers `handoff` gives, and the emitter's output from its BIR carrier. The checked route's are its
front end followed by `afterAdmissionCarriers` (`carriers_checked`); their final output is the run's
(`carriers_output`). -/
def carriers {slice : Slice} {profile : Profile} (passes : Passes slice profile) (route : Route)
    (input : Source) : Except Failure (Carriers slice profile) := do
  let h ← handoff passes route input
  let output ← ((registry passes).emit.run h.bir).mapError .stage
  return ⟨h.mir, h.memory, h.ssa, h.bir, output⟩

/-- A successful run's carriers are the ones `handoff` gives, with the emitter's output from its BIR
carrier. -/
theorem carriers_ok {slice : Slice} {profile : Profile} {passes : Passes slice profile} {route : Route}
    {input : Source} {c : Carriers slice profile} (ran : carriers passes route input = .ok c) :
    ∃ h output, handoff passes route input = .ok h ∧ (registry passes).emit.run h.bir = .ok output ∧
      c = ⟨h.mir, h.memory, h.ssa, h.bir, output⟩ := by
  unfold carriers at ran
  cases handed : handoff passes route input with
  | error => rw [handed] at ran; cases ran
  | ok h =>
    rw [handed] at ran
    cases emitted : (registry passes).emit.run h.bir with
    | error => simp only [bind, Except.bind, emitted, Except.mapError] at ran; cases ran
    | ok output =>
      simp only [bind, Except.bind, emitted, Except.mapError, pure, Except.pure] at ran
      cases ran
      exact ⟨h, output, rfl, emitted, rfl⟩

/-- The emitter's step of `carriers`, after `handoff`, ends in the emitter's output. -/
private theorem emitted_output {slice : Slice} {profile : Profile} {passes : Passes slice profile}
    {h : Handoff slice profile} :
    ((pure h : Except Failure _).bind fun h => (((registry passes).emit.run h.bir).mapError Failure.stage).bind
      fun output => Except.map Carriers.output
        (pure (⟨h.mir, h.memory, h.ssa, h.bir, output⟩ : Carriers slice profile) : Except Failure _)) = ((registry passes).emit.run h.bir).mapError Failure.stage := by
  show ((((registry passes).emit.run h.bir).mapError Failure.stage).bind _) = _
  cases (registry passes).emit.run h.bir <;> rfl

/-- The carriers' final output is the run's output, on either route. -/
theorem carriers_output {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    (carriers passes route input).map Carriers.output = run passes route input := by
  cases route
  · simp only [carriers, handoff, run, afterParse, bind_eq, bind_assoc', bind_map']
    iterate 12 refine bind_congr' fun _ => ?_
    exact emitted_output
  · simp only [carriers, handoff, run, afterParse, bind_eq, bind_assoc', bind_map']
    iterate 13 refine bind_congr' fun _ => ?_
    exact emitted_output

/-- A successful bind after a stage whose failure is wrapped: the stage succeeded, and the rest
of the run succeeded from its output. -/
theorem mapError_bind_ok {ε ε' α β : Type _} {x : Except ε α} {f : ε → ε'}
    {g : α → Except ε' β} {c : β} (h : (x.mapError f).bind g = .ok c) :
    ∃ a, x = .ok a ∧ g a = .ok c := by
  cases x with
  | error => cases h
  | ok a => exact ⟨a, rfl, h⟩

/-- **The SSA endpoints of a run**, on either route, read from what the run stores. The run's
carriers are the post-pass programs: `buildSSA` hands off `built` from the run's Memory carrier
`c.memory` (what the Memory passes hand on), the SSA passes hand on `passed` from `built`, and
`passed`'s carrier is the run's `c.ssa`. `buildBIR` hands off `bir` from `passed`, the BIR passes
hand on the run's BIR carrier `c.bir` from `bir`, and the emitter's output from `c.bir` is the
run's output `c.output`. Every stage is a function, so the run determines each carrier named
here. -/
theorem carriers_ssa {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) {c : Carriers slice profile}
    (ran : carriers passes route input = .ok c) :
    ∃ built passed bir,
      (registry passes).buildSSA.run c.memory = .ok built ∧
      (registry passes).ssaPasses.run built = .ok passed ∧ passed.1 = c.ssa ∧
      (registry passes).buildBIR.run passed = .ok bir ∧
      (registry passes).birPasses.run bir = .ok c.bir ∧
      (registry passes).emit.run c.bir = .ok c.output := by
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
          pure ⟨mir, memory', ssa'.1, bir', output⟩) = .ok c →
      ∃ built passed bir, r.buildSSA.run c.memory = .ok built ∧
        r.ssaPasses.run built = .ok passed ∧ passed.1 = c.ssa ∧
        r.buildBIR.run passed = .ok bir ∧ r.birPasses.run bir = .ok c.bir ∧
        r.emit.run c.bir = .ok c.output := by
    intro lowered ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨built, buildSSA, ran⟩ := mapError_bind_ok ran
    obtain ⟨passed, ssaPasses, ran⟩ := mapError_bind_ok ran
    obtain ⟨bir, buildBIR, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, birPasses, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, emitted, ran⟩ := mapError_bind_ok ran
    cases ran
    exact ⟨built, passed, bir, buildSSA, ssaPasses, rfl, buildBIR, birPasses, emitted⟩
  simp only [carriers, handoff, bind_eq, bind_assoc'] at ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
  cases route with
  | checked =>
    simp only [bind_assoc'] at ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    exact tail ran
  | unchecked =>
    simp only [bind_assoc'] at ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    obtain ⟨_, _, ran⟩ := mapError_bind_ok ran
    exact tail ran

/-- The carriers of a selected instance's run at a profile of its backend. -/
def carriersFor {key : InstanceKey} (inst : ExecutableInstance key) (p : ProfileFor key.backend)
    (input : Source) : Except Failure (Carriers key.slice p.val) :=
  carriers (inst.passes p) key.route input

/-- A selected instance's carriers end in its run's output. -/
theorem carriersFor_output {key : InstanceKey} (inst : ExecutableInstance key)
    (p : ProfileFor key.backend) (input : Source) :
    (carriersFor inst p input).map Carriers.output = runFor inst p input :=
  carriers_output _ _ _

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
  return ⟨mir, memory', ssa'.1, bir', output⟩

theorem carriers_eq_afterParse {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) :
    carriers passes route input =
      (((registry passes).lexer.run input).mapError Failure.lex >>= fun stream =>
        ((registry passes).parser.run stream).mapError Failure.parse >>= carriersAfterParse passes route) := by
  cases route <;> simp only [carriers, handoff, bind_eq, bind_assoc'] <;> rfl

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

/-- **The sparse engine always answers, with the registered run's carriers**: the registered parser
is the sparse engine (`sliceParser_run_eq_sparse_for`) and never exhausts
(`sliceParser_nonExhausted`), so `carriersSparse` is never `none` and is the registered run. The
converse of `carriers_of_sparse`: whatever the registered run gives, kernel replay re-derives. -/
theorem KernelEval.carriersSparse_eq {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (route : Route) (input : Source) : carriersSparse passes route input = some (carriers passes route input) := by
  unfold carriersSparse
  rw [carriers_eq_afterParse]
  cases lexed : (registry passes).lexer.run input with
  | error refusal => rfl
  | ok stream =>
    dsimp only
    have total := sliceParser_nonExhausted slice stream.parserView
    rw [Parse.KernelEval.sliceParser_run_eq_sparse_for] at total
    obtain ⟨res, parsed⟩ := Option.isSome_iff_exists.mp total
    rw [parsed]
    have entry := Parse.KernelEval.parserEntry_run_of_sparse (slice := slice) parsed
    change (parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream = res at entry
    change _ = some (((parserEntry (sliceParser slice) (sliceParser_nonExhausted slice)).run stream).mapError
      Failure.parse >>= _)
    rw [entry]
    cases res <;> rfl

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
  let ast ← (ParserWork.parse slice stream).mapError .parse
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
  simp only [carriers, handoff, front, bind_eq, bind_assoc']
  rfl

/-- The checked route is its front end followed by the rest of the chain. -/
theorem run_checked {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) :
    run passes .checked input = (front passes input).bind (afterAdmission passes) := by
  simp only [run, afterParse, front, bind_eq, bind_assoc']
  rfl

/-- The unchecked route of the registered chain after its Core check. -/
def afterCore {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (core : CoreInput (sliceLanguage slice)) : Except Failure (BackendOutput profile) := do
  let r := registry passes
  let mir ← (r.lowerUnchecked.run core).mapError .stage
  let mir ← (r.mirPasses.run mir).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory).mapError .stage
  let ssa ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa).mapError .stage
  let bir ← (r.birPasses.run bir).mapError .pass
  (r.emit.run bir).mapError .stage

/-- The unchecked route is its front end followed by the chain after it. -/
theorem run_unchecked {slice : Slice} {profile : Profile} (passes : Passes slice profile)
    (input : Source) :
    run passes .unchecked input = (uncheckedCore passes input).bind (afterCore passes) := by
  simp only [run, afterParse, uncheckedCore, bind_eq, bind_assoc']
  rfl

/-- The production front end is the same function at every profile. -/
theorem front_production (profile other : Profile) :
    front (production profile) = front (production other) := rfl

/-! ### The phases of a selected instance

`concrete build` selects a checked instance (`select`) and runs it in two phases: its front end
(`sourcePhaseOf`), then the rest of its chain at the full profile the target selects
(`finishOf`). An instance whose front end does not depend on the profile (`UniformFront`) can
run the source phase before the target is known; `runFor_eq_phases` shows that the two phases
are its run. -/

/-- The source phase of a selected instance at a profile of its backend: its front end, with its
CLI refusals. -/
def sourcePhaseOf {key : InstanceKey} (inst : ExecutableInstance key) (p : ProfileFor key.backend)
    (input : Source) : Except Refusal (Admitted (sliceLanguage key.slice)) :=
  (front (inst.passes p) input).mapError (Failure.toRefusal key.backend)

/-- The target phase of a selected instance at a full profile of its backend: the rest of its
checked chain, with its CLI refusals. -/
def finishOf {key : InstanceKey} (inst : ExecutableInstance key) (p : ProfileFor key.backend)
    (admitted : Admitted (sliceLanguage key.slice)) : Except Refusal (BackendOutput p.val) :=
  (afterAdmission (inst.passes p) admitted).mapError (Failure.toRefusal key.backend)

/-- The instance's front end is the same at every profile of its backend. -/
def ExecutableInstance.UniformFront {key : InstanceKey} (inst : ExecutableInstance key) : Prop :=
  ∀ p q : ProfileFor key.backend, front (inst.passes p) = front (inst.passes q)

/-- A checked-route instance with a uniform front end runs as its source phase, at any profile,
then its target phase at the selected profile. -/
theorem runFor_eq_phases {key : InstanceKey} (inst : ExecutableInstance key)
    (uniform : inst.UniformFront) (checked : key.route = .checked) (p q : ProfileFor key.backend)
    (input : Source) :
    (runFor inst p input).mapError (Failure.toRefusal key.backend) =
      (sourcePhaseOf inst q input).bind (finishOf inst p) := by
  unfold runFor sourcePhaseOf finishOf
  rw [checked, run_checked, uniform p q]
  cases front (inst.passes q) input <;> rfl

/-- The registered Slice 0 instances have a uniform front end. -/
theorem slice0Instance_uniform (backend : BackendKind) (route : Route) :
    (slice0Instance backend route).UniformFront :=
  fun _ _ => rfl

/-- The profile at which the CLI runs the source phase of `backend`'s instance, before the target
is known. -/
abbrev sourceProfile (backend : BackendKind) : ProfileFor backend :=
  ⟨productionProfile backend .x86_64Linux productionSSAWork productionImageStackBytes, rfl⟩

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
    cases ParserWork.parse slice stream with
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

/-- The source phase of `concrete build`: the selected Slice 0 LCB instance's front end, with its
CLI refusals. -/
def sourcePhase (input : Source) : Except Refusal (Admitted (sliceLanguage slice0)) :=
  sourcePhaseOf (slice0Instance .lcb .checked) (sourceProfile .lcb) input

/-- The source phase of either backend's Slice 0 instance is `sourcePhase`: the CLI runs it once,
on the instance of the first backend it builds. -/
theorem sourcePhaseOf_slice0 (backend : BackendKind) (input : Source) :
    sourcePhaseOf (slice0Instance backend .checked) (sourceProfile backend) input =
      sourcePhase input := by
  unfold sourcePhase sourcePhaseOf
  rw [show front ((slice0Instance backend .checked).passes (sourceProfile backend)) =
    front ((slice0Instance .lcb .checked).passes (sourceProfile .lcb)) from rfl]
  cases failed : front ((slice0Instance .lcb .checked).passes (sourceProfile .lcb)) input with
  | error failure =>
    exact congrArg Except.error (Failure.toRefusal_fromFront (front_fromFront failed) _ _)
  | ok admitted => rfl

/-- The target phase of `concrete build`: the selected Slice 0 checked instance of `backend` at
the profile of `backend` on `target`. -/
def finish (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (admitted : Admitted (sliceLanguage slice0)) :
    Except Refusal (BackendOutput (productionProfile backend target ssaWork imageStack)) :=
  finishOf (slice0Instance backend .checked)
    ⟨productionProfile backend target ssaWork imageStack, rfl⟩ admitted

/-- Running the source phase, then the target phase, is exactly `build`. -/
theorem build_eq_phases (backend : BackendKind) (target : Backend.LCB.Target) (ssaWork imageStack : Nat)
    (input : Source) :
    build backend target ssaWork imageStack input =
      (sourcePhase input).bind (fun admitted => finish backend target ssaWork imageStack admitted) := by
  rw [← sourcePhaseOf_slice0 backend]
  exact runFor_eq_phases _ (slice0Instance_uniform backend .checked) rfl _ _ input

/-! ### The selection build and replay share

A registration (`ClaimRegistry`) selects, for a key, the executable instance and the claim the key
registers with its codec. `concrete build` and certificate replay select through the same
function (`selectClaim`), at the key and a full profile of the key's backend, and requesting the
same claim identity (statement, format and evidence version). The result (`ClaimSelection`) is
indexed by the key and the full profile, so the build's phases (`ClaimSelection.sourcePhase`,
`ClaimSelection.finish`) and replay's run binding (`Certificate.InstanceRunAt`) run the selected
instance at exactly that profile. The codec family is a parameter: replay registers an evidence
reader (`Certificate.ClaimEvidence`; every record is encoded by the library's fixed codecs,
`Evidence.Records`), and the CLI's selection, whose claim enters no record, registers none (`cliClaims`). -/

/-- The claim a key registers and its codec. -/
structure ClaimEntry (Codec : Slice → Type) (key : InstanceKey) where
  claim : ClaimId
  codec : Codec key.slice

/-- A registration build and replay share: the executable instance each key selects (`select`
for the CLI's), the claim and codec each key registers, if any, and the format a codec writes. -/
structure ClaimRegistry (Codec : Slice → Type) where
  select : (key : InstanceKey) → Except Refusal (ExecutableInstance key)
  claims : (key : InstanceKey) → Option (ClaimEntry Codec key)
  format : {slice : Slice} → Codec slice → Nat

/-- The selection of build and replay at a key and a full profile of its backend: the key's
executable instance, its registered claim and its codec. -/
structure ClaimSelection (Codec : Slice → Type) (key : InstanceKey)
    (profile : ProfileFor key.backend) where
  inst : ExecutableInstance key
  claim : ClaimId
  codec : Codec key.slice

/-- The full profile a selection was made at. -/
abbrev ClaimSelection.profile {Codec : Slice → Type} {key : InstanceKey}
    {p : ProfileFor key.backend} (_ : ClaimSelection Codec key p) : ProfileFor key.backend := p

/-- The shared selection of build and replay: the registration's instance for the key, and the
key's registered claim and codec, at a full profile of the key's backend. The registered claim
must be of the key and in its codec's format, and the requested claim identity (statement,
format and evidence version) must be it. -/
def selectClaim {Codec : Slice → Type} (registry : ClaimRegistry Codec) (key : InstanceKey)
    (profile : ProfileFor key.backend) (claim : ClaimId) :
    Except Refusal (ClaimSelection Codec key profile) := do
  let inst ← registry.select key
  let some entry := registry.claims key
    | throw (.internal "no registered claim for the selected key")
  unless entry.claim.key = key ∧ entry.claim.format = registry.format entry.codec do
    throw (.internal "the key's registered claim is not of its key and its codec's format")
  if claim = entry.claim then pure ⟨inst, claim, entry.codec⟩
  else throw (.internal "the claim, format or evidence version is not the key's registered claim")

/-- A selection is the registration's: its instance is the one the registration selects for the
key, and its claim and codec are the key's registered claim, in the codec's format, and the
requested one. -/
theorem selectClaim_ok {Codec : Slice → Type} {registry : ClaimRegistry Codec}
    {key : InstanceKey} {profile : ProfileFor key.backend} {claim : ClaimId}
    {sel : ClaimSelection Codec key profile}
    (selected : selectClaim registry key profile claim = .ok sel) :
    registry.select key = .ok sel.inst ∧ registry.claims key = some ⟨claim, sel.codec⟩ ∧
      sel.claim = claim ∧ claim.key = key ∧ claim.format = registry.format sel.codec := by
  unfold selectClaim at selected
  cases inst : registry.select key with
  | error _ => rw [inst] at selected; cases selected
  | ok inst' =>
    rw [inst] at selected
    cases entry : registry.claims key with
    | none => rw [entry] at selected; cases selected
    | some e =>
      rw [entry] at selected
      by_cases wf : e.claim.key = key ∧ e.claim.format = registry.format e.codec
      · simp only [wf] at selected
        by_cases same : claim = e.claim
        · simp only [same, ite_true] at selected
          cases selected
          subst same
          exact ⟨rfl, rfl, rfl, wf.1, wf.2⟩
        · simp only [same, ite_false] at selected
          cases selected
      · simp only [wf] at selected
        cases selected

/-- The build's source phase at a selection: the selected instance's front end at the
selection's profile. -/
def ClaimSelection.sourcePhase {Codec : Slice → Type} {key : InstanceKey}
    {p : ProfileFor key.backend} (sel : ClaimSelection Codec key p) (input : Source) :
    Except Refusal (Admitted (sliceLanguage key.slice)) :=
  sourcePhaseOf sel.inst p input

/-- The build's target phase at a selection: the rest of the selected instance's checked chain at
the selection's profile. -/
def ClaimSelection.finish {Codec : Slice → Type} {key : InstanceKey}
    {p : ProfileFor key.backend} (sel : ClaimSelection Codec key p)
    (admitted : Admitted (sliceLanguage key.slice)) : Except Refusal (BackendOutput p.val) :=
  finishOf sel.inst p admitted

/-- A build at a selection of a checked key whose instance has a uniform front end: the source
phase at any selection of the key, then the target phase at this one, is the selected instance's
run at this selection's profile. -/
theorem ClaimSelection.phases_eq_run {Codec : Slice → Type} {key : InstanceKey}
    {p q : ProfileFor key.backend} (sel : ClaimSelection Codec key p)
    (front : ClaimSelection Codec key q) (same : front.inst = sel.inst)
    (uniform : sel.inst.UniformFront) (checked : key.route = .checked) (input : Source) :
    (front.sourcePhase input).bind sel.finish =
      (runFor sel.inst p input).mapError (Failure.toRefusal key.backend) := by
  unfold ClaimSelection.sourcePhase ClaimSelection.finish
  rw [same, runFor_eq_phases sel.inst uniform checked p q]

/-- Two selections of checked keys of one slice share a front end: the instance the source phase
runs at its profile and the instance the target phase finishes at its profile have the same front
end. -/
def ClaimSelection.SharedFront {Codec : Slice → Type} {slice : Slice} {a b : BackendKind}
    {q : ProfileFor a} {p : ProfileFor b} (src : ClaimSelection Codec ⟨slice, a, .checked⟩ q)
    (sel : ClaimSelection Codec ⟨slice, b, .checked⟩ p) : Prop :=
  front (src.inst.passes q) = front (sel.inst.passes p)

/-- A build whose source phase runs at a selection of another backend's checked key of the same
slice, and whose target phase runs at this selection: when the two instances share a front end
and this instance's front end is uniform, the two phases are this instance's run at this
selection's profile, refusals included (a front-end refusal does not depend on the backend). -/
theorem ClaimSelection.shared_phases_eq_run {Codec : Slice → Type} {slice : Slice}
    {a b : BackendKind} {q : ProfileFor a} {p : ProfileFor b}
    (src : ClaimSelection Codec ⟨slice, a, .checked⟩ q) (sel : ClaimSelection Codec ⟨slice, b, .checked⟩ p)
    (shared : src.SharedFront sel) (uniform : sel.inst.UniformFront) (input : Source) :
    (src.sourcePhase input).bind sel.finish =
      (runFor sel.inst p input).mapError (Failure.toRefusal b) := by
  rw [runFor_eq_phases sel.inst uniform rfl p p input]
  unfold ClaimSelection.sourcePhase ClaimSelection.finish sourcePhaseOf
  unfold ClaimSelection.SharedFront at shared
  rw [shared]
  cases failed : front (sel.inst.passes p) input with
  | error failure =>
    exact congrArg Except.error (Failure.toRefusal_fromFront (front_fromFront failed) _ _)
  | ok _ => rfl

/-- The LCB output of the CLI's two phases is the output of a successful registered run,
so `run_refines` covers it. -/
theorem finish_lcb_ran {target : Backend.LCB.Target} {ssaWork imageStack : Nat}
    {input : Source}
    {admitted : Admitted (sliceLanguage slice0)}
    {output : LCBInput (productionProfile .lcb target ssaWork imageStack)}
    (source : sourcePhase input = .ok admitted)
    (finished : finish .lcb target ssaWork imageStack admitted = .ok output) :
    run (production (productionProfile .lcb target ssaWork imageStack)) .checked input = .ok output :=
  build_lcb_ran (by rw [build_eq_phases, source]; exact finished)

/-- The LLVM output of the CLI's two phases, whose two modules' bytes `concrete build` writes as
`component.ll` and `launcher.ll` (`Native.llvmPlan`'s roots), is the output of a successful
registered run, so `run_refines_llvm` covers it. -/
theorem finish_llvm_ran {target : Backend.LCB.Target} {ssaWork imageStack : Nat}
    {input : Source}
    {admitted : Admitted (sliceLanguage slice0)}
    {output : LLVMInput (productionProfile .llvm target ssaWork imageStack)}
    (source : sourcePhase input = .ok admitted)
    (finished : finish .llvm target ssaWork imageStack admitted = .ok output) :
    run (production (productionProfile .llvm target ssaWork imageStack)) .checked input = .ok output :=
  build_llvm_ran (by rw [build_eq_phases, source]; exact finished)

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

end KernelEval

end Concrete.Driver
