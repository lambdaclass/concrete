import Concrete.Driver.Refusals
import Concrete.BIR.Slice0Supported

/-!
# Slice 0: what the production run does with a program no rule forbids

`accepted_or_stopped`: on either route and at every profile, the production run of a slice-0
source that `Refusals.Forbids` names under no rule

* succeeds, or
* stops at a named budget: the scanner's digit limit (`Refusals.DigitLimited`) or one of
  `BudgetStop` (SSA checker work, BIR frame slots, trap sites, an LCB job limit), or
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

/-- A backend stage stopped at a budget. Each constructor names the budget; the failure reports the
limit in force and the measurement that exceeds it. -/
inductive BudgetStop (profile : Profile) : StageFailure → Prop
  /-- The SSA checker's work budget, `profile.maxSSAWork`. The checker stops at the first unit
  past it, so the measurement is the limit plus one. -/
  | ssaWork : BudgetStop profile
      (.resource ⟨⟨``Profile.maxSSAWork, 1⟩, profile.maxSSAWork + 1, profile.maxSSAWork⟩)
  /-- The BIR frame-slot budget, `profile.maxBIRSlots`. -/
  | frameSlots {measured : Nat} : profile.maxBIRSlots < measured →
      BudgetStop profile (.resource (BIR.Build.frameSlotRefusal measured profile.maxBIRSlots))
  /-- The trap sites a hosted result word can distinguish. -/
  | trapSites {sites : Nat} : LCBInput.trapCapacity < sites →
      BudgetStop profile (.resource (LCBInput.trapCapacityRefusal sites))
  /-- A size limit of one LCB job. -/
  | lcbJob {resource : String} {measured limit : Nat} : profile.backend = .lcb →
      BudgetStop profile (.invalidLCBJob (.admission (.resourceLimit resource measured limit)))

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
inductive Unexcluded (profile : Profile) : StageFailure → Prop
  /-- The metered SSA renaming check rejects the producer's well-formed candidate, not for lack of
  work. -/
  | renaming {memory : EarlyMem slice0 profile} {functions}
      {reason : Memory.SSARenamingCheck.CheckFailure} :
      LoweredFrom memory → lowerFunctions memory.storage memory.functions = .ok functions →
      (candidate memory functions).WF (language := sliceLanguage slice0) →
      Memory.SSARenamingCheck.checkProducerRenaming memory (candidate memory functions) rfl =
        .error reason →
      reason.rule ≠ ⟨``Validation.Checker.tick, 1⟩ →
      Unexcluded profile (.validationFailed reason.rule .program)
  /-- The LCB job validator refuses the job emitted from the well-formed BIR program, not for a
  job limit. -/
  | lcbJob {memory : EarlyMem slice0 profile} {ssa : EarlySSA slice0 profile × Nat}
      {bir : BIR (sliceLoweringLanguage slice0) profile}
      {reason : LeanCompilerBackend.Verified.CompileError} :
      profile.backend = .lcb → LoweredFrom memory → buildSSAWithWork memory = .ok ssa →
      BIR.Build.build ssa.1 = .ok bir → bir.WF (language := sliceLanguage slice0) →
      (registry (production profile)).emit.run bir = .error (.invalidLCBJob reason) →
      (∀ resource measured limit, reason ≠ .admission (.resourceLimit resource measured limit)) →
      Unexcluded profile (.invalidLCBJob reason)

private theorem renaming_failure {profile : Profile} {memory : EarlyMem slice0 profile}
    {functions} {reason : Memory.SSARenamingCheck.CheckFailure}
    (source : LoweredFrom memory)
    (lowered : lowerFunctions memory.storage memory.functions = .ok functions)
    (wf : (candidate memory functions).WF (language := sliceLanguage slice0))
    (failed : Memory.SSARenamingCheck.checkProducerRenaming memory
      (candidate memory functions) rfl = .error reason) :
    BudgetStop profile (reason.toStageFailure profile) ∨
      Unexcluded profile (reason.toStageFailure profile) := by
  unfold Memory.SSARenamingCheck.CheckFailure.toStageFailure
  split
  · exact .inl .ssaWork
  · rename_i other
    exact .inr (.renaming source lowered wf failed other)

private theorem emit_failure {profile : Profile} {memory : EarlyMem slice0 profile}
    {ssa : EarlySSA slice0 profile × Nat} {bir : BIR (sliceLoweringLanguage slice0) profile}
    {failure : StageFailure} (source : LoweredFrom memory) (built : buildSSAWithWork memory = .ok ssa)
    (birBuilt : BIR.Build.build ssa.1 = .ok bir) (wf : bir.WF (language := sliceLanguage slice0))
    (supported : firstUnsupported (language := sliceLanguage slice0) bir = none)
    (linked : bir.requiresLCBLinking = false)
    (failed : (registry (production profile)).emit.run bir = .error failure) :
    BudgetStop profile failure ∨ Unexcluded profile failure := by
  have clause := (Backend.ValidateEmit.emit_validated (production profile) rfl).2 _ failure
    (((production profile).emitEntry_inputInvariant bir).mpr wf) failed
  obtain ⟨backend, target, maxSlots, maxStack, maxWork⟩ := profile
  cases backend with
  | llvm =>
    rcases clause with ⟨over, rfl⟩ | ⟨-, cause, found, -⟩
    · exact .inl (.trapSites over)
    · rw [supported] at found; cases found
  | lcb =>
    rcases clause with ⟨over, rfl⟩ | ⟨-, links, -⟩ | ⟨-, -, cause, found, -⟩ |
      ⟨-, -, -, reason, _, -, -, -, rfl⟩
    · exact .inl (.trapSites over)
    · rw [linked] at links; cases links
    · rw [supported] at found; cases found
    · by_cases limit : ∃ resource measured limit, reason = .admission (.resourceLimit resource measured limit)
      · obtain ⟨_, _, _, rfl⟩ := limit
        exact .inl (.lcbJob rfl)
      · exact .inr (.lcbJob rfl source built birBuilt wf failed fun r m l same => limit ⟨r, m, l, same⟩)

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
    ∃ failure, f = .stage failure ∧ (BudgetStop profile failure ∨ Unexcluded profile failure) := by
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
    exact ⟨_, rfl, renaming_failure source registers wf rejected⟩
  have ssaWF := ((Memory.ReferenceSSA.buildSSA_validated (production profile) rfl).1 _ ssa memoryWF built).1
  obtain ⟨_, _, _, segment, functions, signatures⟩ :=
    Memory.Slice0Shape.buildSSA_segment decoded wellScoped lowered memoryRan memoryWF built
  rcases step h with ⟨_, impossible, -⟩ | ⟨ssa', passed, h⟩
  · nomatch impossible
  obtain rfl : ssa = ssa' := Except.ok.inj (passed : Except.ok ssa = Except.ok ssa')
  rcases step h with ⟨e, failed, rfl⟩ | ⟨bir, birBuilt, h⟩
  · refine ⟨e, rfl, .inl ?_⟩
    change BIR.Build.build ssa.1 = .error e at failed
    by_cases over : profile.maxBIRSlots < ssa.1.frameSlots
    · rw [BIR.Build.build_refusal_of_gt over] at failed
      cases failed
      exact .frameSlots over
    · obtain ⟨bir, ok⟩ := BIR.Build.build_ok_of_wf ssaWF.1 (Nat.le_of_not_lt over)
      rw [ok] at failed; cases failed
  have birWF := ((BIR.Build.build_registered_validated (production profile) rfl).1 _ bir ssaWF.1 birBuilt).1
  rcases step h with ⟨_, impossible, -⟩ | ⟨bir', passed, h⟩
  · nomatch impossible
  obtain rfl : bir = bir' := Except.ok.inj (passed : Except.ok bir = Except.ok bir')
  obtain ⟨e, failed, rfl⟩ := last h
  exact ⟨e, rfl, emit_failure source built birBuilt birWF (BIR.Slice0Supported.firstUnsupported_slice0 segment functions signatures birBuilt)
    (BIR.Slice0Supported.requiresLCBLinking_slice0 segment functions birBuilt) failed⟩

private theorem first {ε α β : Type _} {x : Except ε α} {g : ε → Failure} {k : α → Except Failure β}
    {b : β} (h : (x.mapError g >>= k) = .ok b) : ∃ a, x = .ok a ∧ k a = .ok b := by
  cases x with
  | error e => cases h
  | ok a => exact ⟨a, rfl, h⟩

/-- A backend failure of a program the front end accepts is a budget stop or `Unexcluded`. -/
theorem backend_stopped {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (slice : input.slice = slice0) (accepted : FrontAccepts profile route input)
    (ran : run (production profile) route input = .error f) :
    ∃ failure, f = .stage failure ∧ (BudgetStop profile failure ∨ Unexcluded profile failure) := by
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
      · exact backend_stop decoded prepared lowered (lowerCore.1 _ mir valid lowered).1 rest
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
      · exact backend_stop decoded prepared lowered (lowerUnchecked.1 _ mir coreWF lowered).1 rest

/-- **A slice-0 program no rule forbids is accepted, stops at a named budget, or is refused by one
of the two validators in `Unexcluded`**, on either route and at every profile. -/
theorem accepted_or_stopped {profile : Profile} {route : Route} {input : Source}
    (wf : Source.WF input) (slice : input.slice = slice0) (allowed : ∀ rule, ¬ Forbids route input rule) :
    (∃ output, run (production profile) route input = .ok output) ∨
      DigitLimited profile route input ∨
      ∃ failure, run (production profile) route input = .error (.stage failure) ∧
        (BudgetStop profile failure ∨ Unexcluded profile failure) := by
  cases ran : run (production profile) route input with
  | ok output => exact .inl ⟨output, rfl⟩
  | error f =>
    have accepted (h : FrontAccepts profile route input) :
        ∃ failure, f = .stage failure ∧ (BudgetStop profile failure ∨ Unexcluded profile failure) :=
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

private theorem BudgetStop.exitCode {profile : Profile} {failure : StageFailure}
    (stop : BudgetStop profile failure) : (failure.toRefusal profile.backend).exitCode = 2 := by
  rw [StageFailure.toRefusal_exitCode]
  cases stop <;> rfl

/-- **An internal failure of the production run on a slice-0 source is `Unexcluded`**: a run the
CLI reports as internal (exit 4) is refused by one of the two validators named there. -/
theorem internal_unexcluded {profile : Profile} {route : Route} {input : Source} {f : Failure}
    (wf : Source.WF input) (slice : input.slice = slice0)
    (ran : run (production profile) route input = .error f)
    (internal : (f.toRefusal profile.backend).exitCode = 4) :
    ∃ failure, f = .stage failure ∧ Unexcluded profile failure := by
  have accepted (h : FrontAccepts profile route input) :
      ∃ failure, f = .stage failure ∧ Unexcluded profile failure := by
    obtain ⟨failure, rfl, stop | open'⟩ := backend_stopped slice h ran
    · rw [show (Failure.stage failure).toRefusal profile.backend = failure.toRefusal profile.backend
        from rfl, stop.exitCode] at internal
      cases internal
    · exact ⟨failure, rfl, open'⟩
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
