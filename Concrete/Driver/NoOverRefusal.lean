import Concrete.Driver.Refusals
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
  candidate; or, on LCB only, the job validator, for a reason other than a job limit, on a
  well-formed BIR program.

So this is not yet "no over-refusal": that needs `Unexcluded` empty. No other refusal is left. MIR and Memory lowering
refuse nothing; SSA promotion, the residual-check and lifetime preflights, register lowering and
the `SSA.WF` check accept (`Slice0Shape.buildSSA_refusal_renaming`); the BIR build refuses only
above the frame-slot budget; the feature scan and the linking check accept on both backends
(`BIR.Slice0Supported`).

`internal_unexcluded` gives the same for the CLI's exit class: a run the CLI reports as internal
(exit 4) is `Unexcluded`.

## Findings

* The rule IDs of the budget refusals await an owner ruling, so `BudgetStop` names each budget and
  cites no rule as decided. The failures carry the identifiers the compiler reports today.
* The decided records fix the SSA work budget (2026-12-06). The BIR frame-slot bound `2 ^ 32` awaits
  an owner decision (ISS-0155), and no decision was found that fixes the LCB job limits, which come
  from the pinned LCB package.
-/

namespace Concrete.Driver.NoOverRefusal

open Concrete.Interfaces Concrete.Driver.Refusals
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register
open ConcreteSpec.Core ConcreteSpec.StageInterface ConcreteSpec.StageGrammar

/-- The Memory program the production run computes from `input` on `route`. Slice 0 registers no MIR
or Memory pass, so it is also the input of SSA construction. -/
def RunMemory (profile : Profile) (memory : EarlyMem slice0 profile) : Route → Source → Prop
  | .checked, input => ∃ admitted mir, front (production profile) input = .ok admitted ∧
      (registry (production profile)).lowerCore.run admitted = .ok mir ∧
      (registry (production profile)).lowerMemory.run mir = .ok memory
  | .unchecked, input => ∃ core mir, uncheckedCore (production profile) input = .ok core ∧
      (registry (production profile)).lowerUnchecked.run core = .ok mir ∧
      (registry (production profile)).lowerMemory.run mir = .ok memory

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

/-- The LCB jobs of an emitted program: its body and its additional jobs. -/
def JobOf {profile : Profile} (output : LCBInput profile)
    (job : LeanCompilerBackend.Verified.FunctionJob) : Prop :=
  job = Backend.LCBJob.lcbFunctionJob output.body ∨ ∃ key, (key, job) ∈ output.additionalJobs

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
  /-- A size limit of one LCB job: `measured` is that size of a job emitted for this program. -/
  | lcbJob {bir} {output : LCBInput profile} {job} {resource : String} {measured limit : Nat} :
      RunBIR memory bir → EmitsLCB bir output →
      JobOf output job → Backend.LCBLimits.BodySize job.code.body resource measured limit →
      limit < measured →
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
  /-- The LCB job validator refuses a job emitted from the well-formed BIR program, not for a
  job limit. -/
  | lcbJob {bir} {output : LCBInput profile} {reason : LeanCompilerBackend.Verified.CompileError} :
      LoweredFrom memory → RunBIR memory bir → bir.WF (language := sliceLanguage slice0) →
      EmitsLCB bir output →
      Backend.EmitLCB.validateJobs output = .error reason →
      (∀ resource measured limit, reason ≠ .admission (.resourceLimit resource measured limit)) →
      Unexcluded profile memory (.invalidLCBJob reason)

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

/-- A job validation that stops at a job limit stops one of the emitted jobs, at its own size. -/
private theorem validateJobs_limit {profile : Profile} {output : LCBInput profile} {resource : String}
    {measured limit : Nat}
    (refused : Backend.EmitLCB.validateJobs output = .error (.admission (.resourceLimit resource measured limit))) :
    ∃ job, JobOf output job ∧ Backend.LCBLimits.BodySize job.code.body resource measured limit ∧
      limit < measured := by
  rcases ExceptLemmas.bind_eq_error.mp refused with body | ⟨_, -, more⟩
  · exact ⟨_, .inl rfl, Backend.LCBLimits.validateJob_limit body⟩
  · have found : ∀ {jobs : AList FnId LeanCompilerBackend.Verified.FunctionJob},
        jobs.forM (fun pair => LeanCompilerBackend.Verified.validateJob pair.2) =
          .error (.admission (.resourceLimit resource measured limit)) →
        ∃ pair ∈ jobs, LeanCompilerBackend.Verified.validateJob pair.2 =
          .error (.admission (.resourceLimit resource measured limit)) := by
      intro jobs
      induction jobs with
      | nil => exact nofun
      | cons pair jobs ih =>
        intro refused
        rcases ExceptLemmas.bind_eq_error.mp refused with first | ⟨_, -, rest⟩
        · exact ⟨pair, List.mem_cons_self, first⟩
        · obtain ⟨pair, member, refused⟩ := ih rest
          exact ⟨pair, List.mem_cons_of_mem _ member, refused⟩
    obtain ⟨pair, member, refused⟩ := found more
    exact ⟨pair.2, .inr ⟨pair.1, member⟩, Backend.LCBLimits.validateJob_limit refused⟩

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
    · by_cases limit : ∃ resource measured limit, reason = .admission (.resourceLimit resource measured limit)
      · obtain ⟨_, _, _, rfl⟩ := limit
        obtain ⟨_, job, size, over⟩ := validateJobs_limit refused
        exact .inl (.lcbJob built emitted job size over)
      · exact .inr (.lcbJob source built wf emitted refused fun r m l same => limit ⟨r, m, l, same⟩)

/-- The chain after Core, on a prepared slice-0 program. -/
private theorem backend_stop {profile : Profile} {core : CoreInput (sliceLanguage slice0)}
    {p : EarlyProgram} {program : ConcreteSpec.Surface0.Program} {ds : Discharges (sliceLanguage slice0)}
    {mir : MIR (sliceLoweringLanguage slice0) profile} {f : Failure}
    (decoded : core.decode = .ok (.zero p))
    (prepared : SurfacePreparation.prepareSurface0 program .admission = .ok p)
    (lowered : Core.LowerMIR.lowerWith core ds = .ok mir)
    (mirWF : MIR.HandoffWF (language := sliceLanguage slice0) mir)
    (h : (do
      let r := registry (production profile)
      let mir ← (r.mirPasses.run mir).mapError .pass
      let memory ← (r.lowerMemory.run mir).mapError .stage
      let memory ← (r.memoryPasses.run memory).mapError .pass
      let ssa ← (r.buildSSA.run memory).mapError .stage
      let ssa ← (r.ssaPasses.run ssa).mapError .pass
      let bir ← (r.buildBIR.run ssa).mapError .stage
      let bir ← (r.birPasses.run bir).mapError .pass
      (r.emit.run bir).mapError .stage : Except Failure (BackendOutput profile)) = .error f) :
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
  obtain ⟨_, _, _, segment, functions, signatures⟩ :=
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

/-- A backend failure of a program the front end accepts is a budget stop or `Unexcluded`. -/
theorem backend_stopped {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (slice : input.slice = slice0) (accepted : FrontAccepts profile route input)
    (ran : run (production profile) route input = .error f) :
    ∃ failure, f = .stage failure ∧ Stopped profile route input failure := by
  cases route with
  | checked =>
    obtain ⟨admitted, front⟩ := accepted
    rw [run_checked, front] at ran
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
      have decoded : admitted.core.decode = .ok (.zero p) := same ▸ CoreInput.ofPrepared_decode _ _ _
      have lowerCore := IntegratedCore.lowerCore_validated (production profile) rfl
      rcases step (ran : afterAdmission (production profile) admitted = .error f) with
        ⟨e, failed, -⟩ | ⟨mir, lowered, rest⟩
      · exact (lowerCore.2 _ e valid failed : False).elim
      · obtain ⟨memory, ran, failure, same, stop⟩ :=
          backend_stop decoded prepared lowered (lowerCore.1 _ mir valid lowered).1 rest
        exact ⟨failure, same, memory, ⟨_, mir, front, lowered, ran⟩, stop⟩
  | unchecked =>
    obtain ⟨core, front⟩ := accepted
    obtain ⟨stream, lexed, h⟩ := first front
    obtain ⟨ast, parsed, h⟩ := first h
    obtain ⟨tree, program, rfl, parsedTo⟩ := parsed_program slice
      (Concrete.Lex.Bridge.lexStream_lexes lexed) ((parserEntry_run_eq_ok_iff _ (sliceParser_nonExhausted slice0) stream _).mp parsed)
    obtain ⟨pending, elaborated, h⟩ := first h
    have elaborated' := elaborated
    rw [elaborate_program slice parsedTo.2] at elaborated'
    cases elaborated'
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
      have decoded := CoreInput.ofPrepared_decode (language := sliceLanguage slice0) input.project
        (.zero p) rfl
      rcases step ran with ⟨_, failed, -⟩ | ⟨stream', lexed', ran⟩
      · exact nomatch lexed.symm.trans failed
      cases lexed.symm.trans lexed'
      rcases step ran with ⟨_, failed, -⟩ | ⟨ast', parsed', ran⟩
      · exact nomatch parsed.symm.trans failed
      cases parsed.symm.trans parsed'
      simp only [afterParse] at ran
      rcases step ran with ⟨_, failed, -⟩ | ⟨pending', elaborated', ran⟩
      · exact nomatch elaborated.symm.trans failed
      cases elaborated.symm.trans elaborated'
      rcases step ran with ⟨_, failed, -⟩ | ⟨eligible', eligRan', ran⟩
      · exact nomatch eligRan.symm.trans failed
      cases eligRan.symm.trans eligRan'
      rcases step ran with ⟨_, failed, -⟩ | ⟨core', typed', ran⟩
      · exact nomatch typed.symm.trans failed
      cases typed.symm.trans typed'
      have lowerUnchecked := IntegratedCore.lowerUnchecked_validated (production profile) rfl
      rcases step ran with ⟨e, failed, -⟩ | ⟨mir, lowered, rest⟩
      · exact (lowerUnchecked.2 _ e coreWF failed : False).elim
      · obtain ⟨memory, ran, failure, same, stop⟩ :=
          backend_stop decoded prepared lowered (lowerUnchecked.1 _ mir coreWF lowered).1 rest
        exact ⟨failure, same, memory, ⟨_, mir, front, lowered, ran⟩, stop⟩

/-- **A slice-0 program no rule forbids is accepted, stops at a named budget, or is refused by one
of the two validators in `Unexcluded`**, on either route and at every profile. -/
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
CLI reports as internal (exit 4) is refused by one of the two validators named there. -/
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
