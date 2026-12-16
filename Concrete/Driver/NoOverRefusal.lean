import Concrete.Driver.Refusals
import Concrete.Driver.SourceLimits
import Concrete.BIR.Slice0Supported
import Concrete.Backend.LCBLimits

/-!
# Slice 0: what the production run does with a program no rule forbids

`accepted_or_stopped`: on either route and at every profile, the production run of a slice-0
source that `Refusals.Forbids` names under no rule

* succeeds, or
* stops at a named budget: the scanner's digit limit (`Refusals.DigitLimited`) or one of
  `BudgetStop` (SSA checker work, BIR frame slots, trap sites, an LCB job limit), each with the
  measurement of the run's own program (`RunMemory`) and that it exceeds the limit, or
* is refused by one of the two validators whose completeness is not proved (`Unexcluded`): the
  metered SSA renaming check, for a reason other than its work budget, on a well-formed SSA
  candidate; or, on LCB only, the job validator's admission of the body
  (`LeanCompilerBackend.Verified.validateSource`), for a reason other than a job limit, on the body
  emitted from a well-formed BIR program.

So this is not yet "no over-refusal" (ISS-0193): that needs `Unexcluded` empty, that is, a proof that
on these programs the two validators refuse only for a resource limit. No other refusal is left. MIR and Memory lowering
refuse nothing; SSA promotion, the residual-check and lifetime preflights, register lowering and
the `SSA.WF` check accept (`Slice0Shape.buildSSA_refusal_renaming`); the BIR build refuses only
above the frame-slot budget; the feature scan and the linking check accept on both backends
(`BIR.Slice0Supported`).

`internal_unexcluded` gives the same for the CLI's exit class: a run the CLI reports as internal
(exit 4) is `Unexcluded`. The converse is not claimed: the CLI reports an `Unexcluded` refusal as internal, or,
where LCB's admission names an unsupported feature, as a backend-profile refusal (exit 2).

## Findings

* The rule IDs of the budget refusals await an owner ruling, so `BudgetStop` names each budget and
  cites no rule as decided. The failures carry the identifiers the compiler reports today.
* The decided records fix the SSA work budget (2026-12-06). No decision was found that fixes the BIR
  frame-slot bound `2 ^ 32`, which no source within the source limits reaches
  (`frameSlots_unreached`, ISS-0155), or the LCB job limits, which come from the pinned LCB package.
-/

namespace Concrete.Driver.NoOverRefusal

open Concrete.Interfaces Concrete.Driver.Refusals
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The MIR program the production run computes from `input` on `route`. -/
def RunMIR (profile : Profile) (mir : MIR (sliceLoweringLanguage slice0) profile) : Route → Source → Prop
  | .checked, input => ∃ admitted, front (production profile) input = .ok admitted ∧
      (registry (production profile)).lowerCore.run admitted = .ok mir
  | .unchecked, input => ∃ core, uncheckedCore (production profile) input = .ok core ∧
      (registry (production profile)).lowerUnchecked.run core = .ok mir

/-- The Memory program the production run computes from `input` on `route`. Slice 0 registers no MIR
or Memory pass, so it is also the input of SSA construction. -/
def RunMemory (profile : Profile) (memory : EarlyMem slice0 profile) (route : Route) (input : Source) :
    Prop :=
  ∃ mir, RunMIR profile mir route input ∧ (registry (production profile)).lowerMemory.run mir = .ok memory

theorem RunMIR.unique {profile : Profile} {route : Route} {input : Source}
    {mir mir' : MIR (sliceLoweringLanguage slice0) profile} (first : RunMIR profile mir route input)
    (second : RunMIR profile mir' route input) : mir = mir' := by
  cases route <;>
  · obtain ⟨_, front, lowered⟩ := first
    obtain ⟨_, front', lowered'⟩ := second
    cases front.symm.trans front'
    exact Except.ok.inj (lowered.symm.trans lowered')

/-- The SSA renaming check of the candidate that register lowering computes from `memory` needs `units`
of work and then gives `out`, at any budget (`SSARenamingCheck.Meters`). Both are functions of `memory`
(`RenamingWork.unique`), not of the failure a run reports. -/
def RenamingWork {profile : Profile} (memory : EarlyMem slice0 profile) (units : Nat)
    (out : Except Memory.SSARenamingCheck.CheckFailure Unit) : Prop :=
  ∃ functions, lowerFunctions memory.storage memory.functions = .ok functions ∧
    (candidate memory functions).WF (language := sliceLanguage slice0) ∧
    ∃ checked, Memory.SSARenamingCheck.Meters
      (Memory.SSARenamingCheck.producerCheck memory (candidate memory functions) rfl).run units checked ∧
      out = checked.map fun _ => ()

theorem RenamingWork.unique {profile : Profile} {memory : EarlyMem slice0 profile} {units units' : Nat}
    {out out' : Except Memory.SSARenamingCheck.CheckFailure Unit}
    (first : RenamingWork memory units out) (second : RenamingWork memory units' out') :
    units = units' ∧ out = out' := by
  obtain ⟨functions, lowered, -, checked, needs, rfl⟩ := first
  obtain ⟨functions', lowered', -, checked', needs', rfl⟩ := second
  cases lowered.symm.trans lowered'
  obtain ⟨rfl, rfl⟩ := needs.unique needs'
  exact ⟨rfl, rfl⟩

/-- The BIR program the registered stages compute from `memory`. -/
def RunBIR {profile : Profile} (memory : EarlyMem slice0 profile)
    (bir : BIR (sliceLoweringLanguage slice0) profile) : Prop :=
  ∃ ssa, (registry (production profile)).buildSSA.run memory = .ok ssa ∧
    (registry (production profile)).buildBIR.run ssa = .ok bir

/-- On an LCB profile, the production emitter gives `output` for `bir`, before its jobs are validated. -/
def EmitsLCB : {profile : Profile} → BIR (sliceLoweringLanguage slice0) profile → LCBInput profile → Prop
  | ⟨.lcb, _, _, _, _⟩, bir, output => (production _).emit bir = .ok output
  | ⟨.llvm, _, _, _, _⟩, _, _ => False

/-- The run whose Memory program is `memory` stopped at a budget. Each constructor names the budget
and states that program's own measurement and that it exceeds the limit. -/
inductive BudgetStop (profile : Profile) (memory : EarlyMem slice0 profile) : StageFailure → Prop
  /-- The SSA checker's work budget, `profile.maxSSAWork`: the check of this program needs `units`,
  more than the budget. It stops at the first unit past the budget, so the failure reports the limit
  plus one, not `units`. -/
  | ssaWork {units : Nat} {out} : RenamingWork memory units out → profile.maxSSAWork < units →
      BudgetStop profile memory
        (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩)
  /-- The BIR frame-slot budget, `profile.maxBIRSlots`, against the slots of this program's SSA. -/
  | frameSlots {ssa} : (registry (production profile)).buildSSA.run memory = .ok ssa →
      profile.maxBIRSlots < ssa.1.frameSlots →
      BudgetStop profile memory
        (.resource (BIR.Build.frameSlotRefusal ssa.1.frameSlots profile.maxBIRSlots))
  /-- The trap sites a hosted result word can distinguish, against this program's BIR. -/
  | trapSites {bir} : RunBIR memory bir → LCBInput.trapCapacity < bir.sites.size →
      BudgetStop profile memory (.resource (LCBInput.trapCapacityRefusal bir.sites.size))
  /-- A size limit of LCB's job for the body, the only emitted job it can refuse: `measured` is that size
  of the body emitted for this program. -/
  | lcbJob {bir} {output : LCBInput profile} {resource : String} {measured limit : Nat} :
      RunBIR memory bir → EmitsLCB bir output →
      Backend.LCBLimits.BodySize output.body resource measured limit → limit < measured →
      BudgetStop profile memory (.invalidLCBJob (.admission (.resourceLimit resource measured limit)))

/-- The Memory the registered lowerings produce from a prepared slice-0 program. -/
def LoweredFrom {profile : Profile} (memory : EarlyMem slice0 profile) : Prop :=
  ∃ (program : ConcreteSpec.Surface0.Program) (p : EarlyProgram) (core : CoreInput (sliceLanguage slice0))
    (ds : Discharges (sliceLanguage slice0)) (mir : MIR (sliceLoweringLanguage slice0) profile),
    SurfacePreparation.prepareSurface0 program .admission = .ok p ∧ core.decode = .ok (.zero p) ∧
    Core.LowerMIR.lowerWith core ds = .ok mir ∧ MIR.HandoffWF (language := sliceLanguage slice0) mir ∧
    Memory.Validate.lowerMemory mir = .ok memory

/-- The refusals of a program no rule forbids that no theorem excludes yet. Each is a registered
validator refusing what the registered producers computed from a prepared slice-0 program, so
excluding it is that validator's completeness on slice 0. -/
inductive Unexcluded (profile : Profile) (memory : EarlyMem slice0 profile) : StageFailure → Prop
  /-- The metered SSA renaming check rejects the producer's well-formed candidate although its work
  budget covers all the work the check needs. Its reason is not the work rule
  (`Unexcluded.notResource`). -/
  | renaming {units : Nat} {reason : Memory.SSARenamingCheck.CheckFailure} :
      LoweredFrom memory → RenamingWork memory units (.error reason) → units ≤ profile.maxSSAWork →
      Unexcluded profile memory (reason.toStageFailure profile)
  /-- LCB's admission of function bodies refuses the body emitted from the well-formed BIR program, not
  for a job limit. The rest of the job validator accepts (`LCBLimits.bodyJob_refusal`,
  `EmitLCB.validateJobs_body`). -/
  | lcbJob {bir} {output : LCBInput profile} {error : LeanCompilerBackend.Verified.AdmissionError} :
      LoweredFrom memory → RunBIR memory bir → bir.WF (language := sliceLanguage slice0) →
      EmitsLCB bir output →
      LeanCompilerBackend.Verified.validateSource output.body = .error error →
      (∀ resource measured limit, error ≠ .resourceLimit resource measured limit) →
      Unexcluded profile memory (.invalidLCBJob (.admission error))

/-- No `Unexcluded` refusal reports a resource limit of the compiler's own. -/
theorem Unexcluded.notResource {profile : Profile} {memory : EarlyMem slice0 profile} {bound : ResourceRefusal} :
    ¬ Unexcluded profile memory (.resource bound) := by
  generalize same : StageFailure.resource bound = failure
  intro unexcluded
  cases unexcluded with
  | «renaming» _ work _ =>
    obtain ⟨_, -, -, checked, needs, rejected⟩ := work
    cases checked with
    | ok => cases rejected
    | error =>
      cases rejected
      rw [Memory.SSARenamingCheck.CheckFailure.toStageFailure, ite_eq_right (needs.2.2 _ rfl)] at same
      cases same
  | lcbJob => cases same

private theorem renaming_failure {profile : Profile} {memory : EarlyMem slice0 profile}
    {functions} {reason : Memory.SSARenamingCheck.CheckFailure}
    (source : LoweredFrom memory)
    (lowered : lowerFunctions memory.storage memory.functions = .ok functions)
    (wf : (candidate memory functions).WF (language := sliceLanguage slice0))
    (failed : Memory.SSARenamingCheck.checkProducerRenaming memory
      (candidate memory functions) rfl = .error reason) :
    BudgetStop profile memory (reason.toStageFailure profile) ∨
      Unexcluded profile memory (reason.toStageFailure profile) := by
  obtain ⟨units, out, needs⟩ := Memory.SSARenamingCheck.CheckM.needs
    (Memory.SSARenamingCheck.producerCheck memory (candidate memory functions) rfl)
  have work : RenamingWork memory units (out.map fun _ => ()) := ⟨functions, lowered, wf, out, needs, rfl⟩
  change (Memory.SSARenamingCheck.producerCheck memory _ rfl).run profile.maxSSAWork = _ at failed
  by_cases paid : units ≤ profile.maxSSAWork
  · rw [needs.1 _ paid] at failed
    cases out with
    | ok => cases failed
    | error => cases failed; exact .inr (.renaming source work paid)
  · have over := Nat.lt_of_not_le paid
    obtain ⟨site, stopped⟩ := needs.2.1 _ over
    cases stopped.symm.trans failed
    exact .inl (.ssaWork work over)

private theorem emit_failure {profile : Profile} {memory : EarlyMem slice0 profile}
    {bir : BIR (sliceLoweringLanguage slice0) profile}
    {failure : StageFailure} (source : LoweredFrom memory) (built : RunBIR memory bir)
    (wf : bir.WF (language := sliceLanguage slice0))
    (supported : firstUnsupported (language := sliceLanguage slice0) bir = none)
    (linked : bir.requiresLCBLinking = false)
    (failed : (registry (production profile)).emit.run bir = .error failure) :
    BudgetStop profile memory failure ∨ Unexcluded profile memory failure := by
  have clause := (Backend.ValidateEmit.emit_validated (production profile) rfl).2 _ failure
    (((production profile).emitEntry_inputInvariant bir).mpr wf) failed
  obtain ⟨backend, target, maxSlots, maxStack, maxWork⟩ := profile
  cases backend with
  | llvm =>
    rcases clause with ⟨over, rfl⟩ | ⟨-, cause, found, -⟩
    · exact .inl (.trapSites built over)
    · rw [supported] at found; cases found
  | lcb =>
    rcases clause with ⟨over, rfl⟩ | ⟨-, links, -⟩ | ⟨-, -, cause, found, -⟩ |
      ⟨-, -, -, reason, output, emitted, -, refused, rfl⟩
    · exact .inl (.trapSites built over)
    · rw [linked] at links; cases links
    · rw [supported] at found; cases found
    · have refused := Backend.EmitLCB.validateJobs_body (language := sliceLanguage slice0) (bir := bir)
        (output := output) emitted refused
      obtain ⟨error, body, rfl⟩ := Backend.LCBLimits.bodyJob_refusal refused
      by_cases limit : ∃ resource measured limit, error = .resourceLimit resource measured limit
      · obtain ⟨_, _, _, rfl⟩ := limit
        obtain ⟨size, over⟩ := Backend.LCBLimits.validateJob_limit refused
        exact .inl (.lcbJob built emitted size over)
      · exact .inr (.lcbJob source built wf emitted body fun r m l same => limit ⟨r, m, l, same⟩)

/-- The production chain after Core. -/
private def afterMIR {profile : Profile} (mir : MIR (sliceLoweringLanguage slice0) profile) :
    Except Failure (BackendOutput profile) := do
  let r := registry (production profile)
  let mir ← (r.mirPasses.run mir).mapError .pass
  let memory ← (r.lowerMemory.run mir).mapError .stage
  let memory ← (r.memoryPasses.run memory).mapError .pass
  let ssa ← (r.buildSSA.run memory).mapError .stage
  let ssa ← (r.ssaPasses.run ssa).mapError .pass
  let bir ← (r.buildBIR.run ssa).mapError .stage
  let bir ← (r.birPasses.run bir).mapError .pass
  (r.emit.run bir).mapError .stage

/-- The chain after Core, on a prepared slice-0 program. -/
private theorem backend_stop {profile : Profile} {core : CoreInput (sliceLanguage slice0)}
    {p : EarlyProgram} {program : ConcreteSpec.Surface0.Program} {ds : Discharges (sliceLanguage slice0)}
    {mir : MIR (sliceLoweringLanguage slice0) profile} {f : Failure}
    (decoded : core.decode = .ok (.zero p))
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .ok p)
    (lowered : Core.LowerMIR.lowerWith core ds = .ok mir)
    (mirWF : MIR.HandoffWF (language := sliceLanguage slice0) mir)
    (h : afterMIR mir = .error f) :
    ∃ memory, (registry (production profile)).lowerMemory.run mir = .ok memory ∧
      ∃ failure, f = .stage failure ∧
        (BudgetStop profile memory failure ∨ Unexcluded profile memory failure) := by
  have wellScoped := Frontend.CoreRefusals.scoped_of_prepared prepared
  rcases step h with ⟨_, impossible, -⟩ | ⟨mir', passed, h⟩
  · nomatch impossible
  obtain rfl : mir = mir' := Except.ok.inj (passed : Except.ok mir = Except.ok mir')
  have lowerMemory := Memory.Validate.lowerMemory_validated (production profile) rfl
  rcases step h with ⟨e, failed, rfl⟩ | ⟨memory, memoryRan, h⟩
  · exact (lowerMemory.2 _ e mirWF failed : False).elim
  have memoryWF := (lowerMemory.1 _ memory mirWF memoryRan).1
  have source : LoweredFrom memory := ⟨_, _, _, _, _, prepared, decoded, lowered, mirWF, memoryRan⟩
  rcases step h with ⟨_, impossible, -⟩ | ⟨memory', passed, h⟩
  · nomatch impossible
  obtain rfl : memory = memory' := Except.ok.inj (passed : Except.ok memory = Except.ok memory')
  rcases step h with ⟨e, failed, rfl⟩ | ⟨ssa, built, h⟩
  · obtain ⟨functions, registers, wf, reason, rejected, rfl⟩ := Memory.Slice0Shape.buildSSA_refusal_renaming
      decoded wellScoped lowered memoryRan memoryWF failed
    exact ⟨_, memoryRan, _, rfl, renaming_failure source registers wf rejected⟩
  have ssaWF := ((Memory.ReferenceSSA.buildSSA_validated (production profile) rfl).1 _ ssa memoryWF built).1
  obtain ⟨_, _, _, segment, functions, signatures, -⟩ :=
    Memory.Slice0Shape.buildSSA_segment decoded wellScoped lowered memoryRan memoryWF built
  rcases step h with ⟨_, impossible, -⟩ | ⟨ssa', passed, h⟩
  · nomatch impossible
  obtain rfl : ssa = ssa' := Except.ok.inj (passed : Except.ok ssa = Except.ok ssa')
  rcases step h with ⟨e, failed, rfl⟩ | ⟨bir, birBuilt, h⟩
  · refine ⟨_, memoryRan, e, rfl, .inl ?_⟩
    change BIR.Build.build ssa.1 = .error e at failed
    by_cases over : profile.maxBIRSlots < ssa.1.frameSlots
    · rw [BIR.Build.build_refusal_of_gt over] at failed
      cases failed
      exact .frameSlots built over
    · obtain ⟨bir, ok⟩ := BIR.Build.build_ok_of_wf ssaWF.1 (Nat.le_of_not_lt over)
      rw [ok] at failed; cases failed
  have birWF := ((BIR.Build.build_registered_validated (production profile) rfl).1 _ bir ssaWF.1 birBuilt).1
  rcases step h with ⟨_, impossible, -⟩ | ⟨bir', passed, h⟩
  · nomatch impossible
  obtain rfl : bir = bir' := Except.ok.inj (passed : Except.ok bir = Except.ok bir')
  obtain ⟨e, failed, rfl⟩ := last h
  exact ⟨_, memoryRan, e, rfl, emit_failure source ⟨_, built, birBuilt⟩ birWF (BIR.Slice0Supported.firstUnsupported_slice0 segment functions signatures birBuilt)
    (BIR.Slice0Supported.requiresLCBLinking_slice0 segment functions birBuilt) failed⟩

private theorem first {ε α β : Type _} {x : Except ε α} {g : ε → Failure} {k : α → Except Failure β}
    {b : β} (h : (x.mapError g >>= k) = .ok b) : ∃ a, x = .ok a ∧ k a = .ok b := by
  cases x with
  | error e => cases h
  | ok a => exact ⟨a, rfl, h⟩

/-- The stage failure `failure` of the run on `input` is a budget stop of that run's own program, or
`Unexcluded`. -/
def Stopped (profile : Profile) (route : Route) (input : Source) (failure : StageFailure) : Prop :=
  ∃ memory, RunMemory profile memory route input ∧
    (BudgetStop profile memory failure ∨ Unexcluded profile memory failure)

/-- What the front end's acceptance of a slice-0 source gives: the source's tokens and the program they
parse to, its preparation, and the MIR both routes lower it to. -/
structure Accepted (profile : Profile) (route : Route) (input : Source)
    (mir : MIR (sliceLoweringLanguage slice0) profile) where
  stream : TokenStream
  lexed : Concrete.Lex.lexStream input = .ok stream
  tree : SyntaxTree
  program : ConcreteSpec.Surface0.Program
  parsed : ParsedTo stream tree program
  body : EarlyProgram
  prepared : SurfacePreparation.prepareSurface0 program .admission = .ok body
  core : CoreInput (sliceLanguage slice0)
  decoded : core.decode = .ok (.zero body)
  discharges : Discharges (sliceLanguage slice0)
  lowered : Core.LowerMIR.lowerWith core discharges = .ok mir
  wf : MIR.HandoffWF (language := sliceLanguage slice0) mir
  ran : RunMIR profile mir route input

/-- An accepted front end lowers to MIR, and the run is the chain after it. -/
private theorem front_lowers {profile : Profile} {route : Route} {input : Source}
    (slice : input.slice = slice0) (accepted : FrontAccepts profile route input) :
    ∃ mir, Nonempty (Accepted profile route input mir) ∧
      run (production profile) route input = afterMIR mir := by
  cases route with
  | checked =>
    obtain ⟨admitted, front⟩ := accepted
    obtain ⟨stream, lexed, h⟩ := first front
    obtain ⟨ast, parsed, h⟩ := first h
    obtain ⟨tree, program, rfl, parsedTo⟩ := parsed_program slice
      (Concrete.Lex.Bridge.lexStream_lexes lexed) ((parserEntry_run_eq_ok_iff _ (sliceParser_nonExhausted slice0) stream _).mp parsed)
    obtain ⟨pending, elaborated, h⟩ := first h
    rw [elaborate_program slice parsedTo.2] at elaborated
    cases elaborated
    have admitRan : (registry (production profile)).admission.run
        (.pending input.project (.zero program) rfl) = .ok admitted := by
      revert h
      cases (registry (production profile)).admission.run (.pending input.project (.zero program) rfl) with
      | error => exact nofun
      | ok a => exact fun h => congrArg _ (Except.ok.inj h)
    obtain ⟨valid, -, core, prep, same, -⟩ :=
      (IntegratedCore.admission_validated (production profile) rfl).1 _ admitted
        (pending_ready (profile := profile) slice lexed parsedTo) admitRan
    rw [prepare_pending] at prep
    cases prepared : SurfacePreparation.prepareSurface0 program .admission with
    | error => rw [prepared] at prep; cases prep
    | ok p =>
      rw [prepared] at prep
      cases prep
      have lowerCore := IntegratedCore.lowerCore_validated (production profile) rfl
      cases lowered : (registry (production profile)).lowerCore.run admitted with
      | error e => exact (lowerCore.2 _ e valid lowered : False).elim
      | ok mir =>
        refine ⟨mir, ⟨⟨stream, lexed, tree, program, parsedTo, p, prepared, admitted.core,
          same ▸ CoreInput.ofPrepared_decode _ _ _, _, lowered, (lowerCore.1 _ mir valid lowered).1,
          admitted, front, lowered⟩⟩, ?_⟩
        rw [run_checked, front]
        change (((registry (production profile)).lowerCore.run admitted).mapError Failure.stage).bind _ = _
        rw [lowered]
        rfl
  | unchecked =>
    obtain ⟨core, front⟩ := accepted
    obtain ⟨stream, lexed, h⟩ := first front
    obtain ⟨ast, parsed, h⟩ := first h
    obtain ⟨tree, program, rfl, parsedTo⟩ := parsed_program slice
      (Concrete.Lex.Bridge.lexStream_lexes lexed) ((parserEntry_run_eq_ok_iff _ (sliceParser_nonExhausted slice0) stream _).mp parsed)
    obtain ⟨pending, elaborated, h⟩ := first h
    rw [elaborate_program slice parsedTo.2] at elaborated
    cases elaborated
    obtain ⟨eligible, eligRan, h⟩ := first h
    have typed : (registry (production profile)).typing.run eligible = .ok core := by
      revert h
      cases (registry (production profile)).typing.run eligible with
      | error => exact nofun
      | ok a => exact fun h => congrArg _ (Except.ok.inj h)
    have ready := (eligibilityEntry_validated (sliceLanguage slice0) slice0).1 _ _
      (pending_ready (profile := profile) slice lexed parsedTo) eligRan
    obtain ⟨⟨-, coreWF⟩, same⟩ :=
      (IntegratedCore.typingEntry_validated (sliceLanguage slice0) slice0).1 _ _ ready.1 typed
    obtain rfl : eligible = core := same
    have prep := ready.2.2
    rw [prepare_pending] at prep
    cases prepared : SurfacePreparation.prepareSurface0 program .admission with
    | error => rw [prepared] at prep; cases prep
    | ok p =>
      rw [prepared] at prep
      cases prep
      have lowerUnchecked := IntegratedCore.lowerUnchecked_validated (production profile) rfl
      cases lowered : (registry (production profile)).lowerUnchecked.run _ with
      | error e => exact (lowerUnchecked.2 _ e coreWF lowered : False).elim
      | ok mir =>
        refine ⟨mir, ⟨⟨stream, lexed, tree, program, parsedTo, p, prepared, _,
          CoreInput.ofPrepared_decode (language := sliceLanguage slice0) input.project (.zero p) rfl, _,
          lowered, (lowerUnchecked.1 _ mir coreWF lowered).1, _, front, lowered⟩⟩, ?_⟩
        rw [run_unchecked, front]
        change (((registry (production profile)).lowerUnchecked.run _).mapError Failure.stage).bind _ = _
        rw [lowered]
        rfl

/-- A backend failure of a program the front end accepts is a budget stop or `Unexcluded`. -/
theorem backend_stopped {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (slice : input.slice = slice0) (accepted : FrontAccepts profile route input)
    (ran : run (production profile) route input = .error f) :
    ∃ failure, f = .stage failure ∧ Stopped profile route input failure := by
  obtain ⟨mir, ⟨a⟩, chain⟩ := front_lowers slice accepted
  obtain ⟨memory, lowered, failure, same, stop⟩ :=
    backend_stop a.decoded a.prepared a.lowered a.wf (chain.symm.trans ran)
  exact ⟨failure, same, memory, ⟨mir, a.ran, lowered⟩, stop⟩

/-! ## The BIR frame-slot budget is not reached

`Driver.productionBIRSlots` is `2 ^ 32`. A slice-0 source of `n` tokens prepares to at most `n`
bindings (`prepareSurface0_bindings_le_tokens`), and `n` bindings lower to at most `n * (n + 3)` frame
slots (`Memory.Slice0Shape.buildSSA_segment`). The token limit (`tokenLimit`, 8,192) therefore
keeps every slice-0 source `concrete build` runs below 67,133,441 slots, and the frame-slot refusal
is never reported for one (ISS-0155). -/

/-- **The frame slots of a slice-0 program are at most `n * (n + 3)` for its `n` tokens**, on either
route and at every profile. -/
theorem frameSlots_le {profile : Profile} {route : Route} {input : Source} {stream : TokenStream}
    {memory : EarlyMem slice0 profile} {ssa : EarlySSA slice0 profile × Nat}
    (slice : input.slice = slice0) (lexed : Concrete.Lex.lexStream input = .ok stream)
    (ran : RunMemory profile memory route input)
    (built : (registry (production profile)).buildSSA.run memory = .ok ssa) :
    ssa.1.frameSlots ≤ stream.tokens.size * (stream.tokens.size + 3) := by
  obtain ⟨mir, mirRan, memoryRan⟩ := ran
  have accepted : FrontAccepts profile route input := by
    cases route <;> exact mirRan.imp fun _ h => h.1
  obtain ⟨mir', ⟨a⟩, -⟩ := front_lowers slice accepted
  obtain rfl := a.ran.unique mirRan
  obtain rfl : stream = a.stream := Except.ok.inj (lexed.symm.trans a.lexed)
  have memoryWF := ((Memory.Validate.lowerMemory_validated (production profile) rfl).1 _ memory a.wf
    memoryRan).1
  obtain ⟨_, _, _, segment, functions, -, few⟩ := Memory.Slice0Shape.buildSSA_segment a.decoded
    (Frontend.CoreRefusals.scoped_of_prepared a.prepared) a.lowered memoryRan memoryWF built
  have derived := (earlyGrammar_slice0_equiv a.stream.parserView.tokens.toList a.program).mp
    ⟨a.tree, a.parsed.1.choose, a.parsed.1.choose_spec, a.parsed.2⟩
  have written := SurfacePreparation.prepareSurface0_bindings_le_tokens derived .admission a.prepared
  simp only [TokenStream.parserView, List.length_map, Array.length_toList] at written
  rw [segment.frameSlots functions]
  exact Nat.le_trans few (Nat.mul_le_mul written (Nat.add_le_add_right written 3))

/-- **No slice-0 source within the source limits reaches the production frame-slot budget**
(`Driver.productionBIRSlots`): on either route, backend, target and SSA work budget, the production run
of a source `sourceLimitRefusal` does not refuse never ends in the BIR frame-slot refusal. -/
theorem frameSlots_unreached {backend : BackendKind} {target : Backend.LCB.Target} {ssaWork : Nat}
    {route : Route} {input : Source} (slice : input.slice = slice0)
    (within : sourceLimitRefusal input = none) (measured limit : Nat) :
    run (production (productionProfile backend target ssaWork)) route input ≠
      .error (.stage (.resource (BIR.Build.frameSlotRefusal measured limit))) := by
  intro ran
  have accepted : FrontAccepts (productionProfile backend target ssaWork) route input := by
    cases refusal_sound ran with
    | outsideDomain outside =>
      cases lexed : (registry (production (productionProfile backend target ssaWork))).lexer.run input with
      | error refusal =>
        unfold run at ran
        rw [lexed] at ran
        cases ran
      | ok stream => exact (outside ⟨lexed_wf lexed, slice⟩).elim
    | forbidden cause => cases cause
    | backendResource h | backendPolicy h | backendValidator h => exact h
  obtain ⟨_, same, memory, memoryRan, stop⟩ := backend_stopped slice accepted ran
  cases same
  rcases stop with stop | unexcluded
  · generalize same : StageFailure.resource (BIR.Build.frameSlotRefusal measured limit) = failure at stop
    have other {bound : ResourceRefusal}
        (equal : StageFailure.resource (BIR.Build.frameSlotRefusal measured limit) = .resource bound)
        (differs : ``BIR.frameSlots ≠ bound.rule.name) : False := by
      cases equal
      exact differs rfl
    cases stop with
    | ssaWork => exact other same (by dsimp only; decide)
    | trapSites => exact other same (by dsimp only [LCBInput.trapCapacityRefusal]; decide)
    | lcbJob => cases same
    | frameSlots built over =>
      obtain ⟨stream, lexed⟩ : ∃ stream, Concrete.Lex.lexStream input = .ok stream := by
        obtain ⟨_, ⟨a⟩, -⟩ := front_lowers slice accepted
        exact ⟨_, a.lexed⟩
      have tokens : stream.tokens.size ≤ tokenLimit :=
        ((sourceLimitRefusal_spec input).1.mp within stream lexed).2
      have slots := frameSlots_le slice lexed memoryRan built
      have most := Nat.mul_le_mul tokens (Nat.add_le_add_right tokens 3)
      have room : tokenLimit * (tokenLimit + 3) < productionBIRSlots := by decide
      exact absurd over (Nat.not_lt.mpr (Nat.le_trans slots (Nat.le_trans most (Nat.le_of_lt room))))
  · exact Unexcluded.notResource unexcluded

/-- **A slice-0 program no rule forbids is accepted, stops at a named budget, or is refused by one
of the two validators in `Unexcluded`, not for a resource limit**, on either route and at every
profile. -/
theorem accepted_or_stopped {profile : Profile} {route : Route} {input : Source}
    (wf : Source.WF input) (slice : input.slice = slice0) (allowed : ∀ rule, ¬ Forbids route input rule) :
    (∃ output, run (production profile) route input = .ok output) ∨
      DigitLimited profile route input ∨
      ∃ failure, run (production profile) route input = .error (.stage failure) ∧
        Stopped profile route input failure := by
  cases ran : run (production profile) route input with
  | ok output => exact .inl ⟨output, rfl⟩
  | error f =>
    have accepted (h : FrontAccepts profile route input) :
        ∃ failure, f = .stage failure ∧ Stopped profile route input failure :=
      backend_stopped slice h ran
    cases refusal_sound ran with
    | outsideDomain outside => exact (outside ⟨wf, slice⟩).elim
    | forbidden _ forbidden => exact (allowed _ forbidden.forbids).elim
    | digitLimit _ measured => exact .inr (.inl ⟨_, _, ran, measured⟩)
    | backendResource h | backendPolicy h | backendValidator h =>
      obtain ⟨failure, same, stop⟩ := accepted h
      exact .inr (.inr ⟨failure, congrArg _ same, stop⟩)

/-! ## Internal failures -/

/-- The parser's internal rule: a violation is the parser's defect, never the program's. -/
private abbrev canStep : RuleId := ⟨``Slice0Rules.ParserCanStep, 1⟩

private theorem exprFirst_ne {names : List String} {e : ConcreteSpec.Surface0.Expr} {rule : RuleId}
    {location : ConcreteSpec.Surface0.Span}
    (first : Frontend.SurfaceRefusals.ExprFirst names e rule location) : rule ≠ canStep := by
  induction first with
  | left _ ih | right _ _ ih => exact ih
  | _ => decide

private theorem bodyFirst_ne {names : List String} {body : List ConcreteSpec.Surface0.Statement}
    {rule : RuleId} {closeBrace location : ConcreteSpec.Surface0.Span}
    (first : Frontend.SurfaceRefusals.BodyFirst closeBrace names body rule location) : rule ≠ canStep := by
  induction first with
  | binding _ _ _ e | result e => exact exprFirst_ne e
  | next _ _ _ _ _ ih => exact ih
  | _ => decide

/-- The specification forbids no program under the parser's internal rule. -/
private theorem forbids_ne {route : Route} {input : Source} {rule : RuleId}
    (forbidden : Forbids route input rule) : rule ≠ canStep := by
  cases forbidden with
  | lexical => decide
  | parse h => cases h <;> decide
  | surface _ _ _ h =>
    cases h with
    | entry => decide
    | body _ h => exact bodyFirst_ne h
  | core _ _ _ _ h => rcases h.rule_cases with rfl | rfl | rfl <;> decide

private theorem BudgetStop.exitCode {profile : Profile} {memory : EarlyMem slice0 profile}
    {failure : StageFailure} (stop : BudgetStop profile memory failure) : (failure.toRefusal profile.backend).exitCode = 2 := by
  rw [StageFailure.toRefusal_exitCode]
  cases stop <;> rfl

/-- **An internal failure of the production run on a slice-0 source is `Unexcluded`**: a run the
CLI reports as internal (exit 4) is refused by one of the two validators named there, not for a
resource limit. -/
theorem internal_unexcluded {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (wf : Source.WF input) (slice : input.slice = slice0)
    (ran : run (production profile) route input = .error f)
    (internal : (f.toRefusal profile.backend).exitCode = 4) :
    ∃ failure, f = .stage failure ∧ ∃ memory, RunMemory profile memory route input ∧
      Unexcluded profile memory failure := by
  have accepted (h : FrontAccepts profile route input) :
      ∃ failure, f = .stage failure ∧ ∃ memory, RunMemory profile memory route input ∧
        Unexcluded profile memory failure := by
    obtain ⟨failure, rfl, memory, computed, stop | open'⟩ := backend_stopped slice h ran
    · rw [show (Failure.stage failure).toRefusal profile.backend = failure.toRefusal profile.backend
        from rfl, stop.exitCode] at internal
      cases internal
    · exact ⟨failure, rfl, memory, computed, open'⟩
  cases refusal_sound ran with
  | outsideDomain outside => exact (outside ⟨wf, slice⟩).elim
  | @forbidden _ cause reported forbidden =>
    rw [Failure.toRefusal_of_sourceCause reported] at internal
    have other := forbids_ne forbidden.forbids
    cases cause with
    | lexical issue => cases issue <;> cases internal
    | parser issue =>
      cases issue with
      | internal => exact (other rfl).elim
      | _ => cases internal
    | _ => cases internal
  | digitLimit => cases internal
  | backendResource h | backendPolicy h | backendValidator h => exact accepted h

end Concrete.Driver.NoOverRefusal
