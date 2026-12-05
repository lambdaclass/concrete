import Concrete.Memory.SSARenamingSim.Operation
import Concrete.Memory.SSARenamingSim.Call

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)
open SSARenamingCheck

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def returnObservation (memory : Memory lang profile)
    (q : MemoryRegisters language profile) {ty : language.operands.Ty}
    (operand : MemoryRead _ lang.literal ty) : Option Observation := do
  if !q.callers.isEmpty || q.frame != memory.entry then none else
  let (value, afterRead) ← memory.readValue q operand
  if !(afterRead.live.all (memory.canEnd afterRead)) then none else
  let .returned status ← language.hostedResult (.returned value) | none
  return .returned status ByteArray.empty

private theorem memoryReturnObservation {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {block ty} {operand : MemoryRead _ lang.literal ty}
    (found : memory.blockAt q = some block) (pc : q.instruction = block.body.length)
    (ending : block.ending = .ret (some ⟨ty, operand⟩)) (running : q.resourceExhausted = false) :
    memory.terminalObservation q = returnObservation memory q operand := by
  have absent : block.body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold Memory.terminalObservation
  rw [running, found]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [absent, pc, ending]
  simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
  rfl

private theorem registerReturnObservation {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body block ty} {operand : MemoryRead _ lang.literal ty}
    (fetched : view.bodyAt q.frame q.block = some body)
    (found : view.metaView.blockAt q = some block)
    (pc : q.instruction = body.length) (ending : block.ending = .ret (some ⟨ty, operand⟩))
    (running : q.resourceExhausted = false) :
    view.terminalObservation q = returnObservation view.metaView q operand := by
  have absent : body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold RegView.terminalObservation
  rw [running, fetched, found]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [absent, pc, ending]
  simp only [bne_self_eq_false, Bool.false_eq_true, ↓reduceIte]
  rfl

private theorem CheckedCallStack.nilSource {source : Memory lang profile} {ssa : SSA lang profile}
    {continuation : SavedContinuation language lang} {targetStack}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) [] targetStack) : targetStack = [] := by
  cases stack
  rfl

private theorem returnObservation_shape {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {ty} {operand : MemoryRead _ lang.literal ty} {obs}
    (observed : returnObservation memory q operand = some obs) :
    ∃ status, obs = .returned status ByteArray.empty := by
  unfold returnObservation at observed
  split at observed
  · cases observed
  · obtain ⟨⟨value, read⟩, _, done⟩ := Option.bind_eq_some_iff.mp observed
    dsimp only at done
    split at done
    · cases done
    · obtain ⟨final, _, returned⟩ := Option.bind_eq_some_iff.mp done
      cases final with
      | returned status =>
        exact ⟨status, (Option.some.inj returned).symm⟩
      | trapped _ _ _ => cases returned

/-- An entry return has the same hosted value after the stored operand
loads. Cleanup permissions include every live target register. -/
theorem TermRenames.entryReturnObservation {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness before suffix ty operand}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {sourceBlock : ReferenceSSA.EarlyMemBlock slice} {parent : ReferenceSSA.Register.EarlySSABlock slice}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {observation}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      (.ret (some ⟨ty, read⟩)) (.ret (some ⟨ty, operand⟩)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (sourceFetch : source.blockAt p = some sourceBlock) (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceEnding : sourceBlock.ending = .ret (some ⟨ty, read⟩))
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (ending : parent.ending = .ret (some ⟨ty, operand⟩))
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (sourceRunning : p.resourceExhausted = false)
    (targetRunning : q.resourceExhausted = false)
    (observed : source.terminalObservation p = some observation) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps ((SSA.Execution (language := sliceLanguage slice)).step ssa) q final ∧
      view.terminalObservation final = some observation ∧
      Nonempty (OperandSchedule view q final suffix.length) ∧
      ∃ status, observation = .returned status ByteArray.empty := by
  dsimp only
  obtain ⟨same, after, fresh, checked, renamed⟩ := rename
  cases same
  have result := (memoryReturnObservation sourceFetch sourcePC sourceEnding sourceRunning).symm.trans observed
  have returned := returnObservation_shape result
  unfold returnObservation at result
  have entry : p.frame = source.entry := by
    by_cases same : p.frame = source.entry
    · exact same
    · have bne : (p.frame != source.entry) = true := by simp [same]
      simp [bne] at result
  have empty : p.callers = [] := by
    cases stack : p.callers with
    | nil => rfl
    | cons caller tail => simp [stack] at result
  have quiet : q.callers = [] := CheckedCallStack.nilSource (empty ▸ stacked.callers)
  simp only [entry, empty, List.isEmpty_nil, Bool.not_true, bne_self_eq_false, Bool.or_self,
    Bool.false_eq_true, ↓reduceIte] at result
  obtain ⟨⟨value, ps⟩, evaluated, rendered⟩ := Option.bind_eq_some_iff.mp result
  have allowed : ps.live.all (source.canEnd ps) = true := by
    cases clean : ps.live.all (source.canEnd ps)
    · simp [clean] at rendered
    · rfl
  have pFrame := stacked.active.frame.trans frame
  obtain ⟨final, qs, ticks, finalFrame, finalBlock, finalPC, replay, related, vacant, _, finalCallers, run⟩ :=
    interval.readTermOperand formed stacked.handoff renamed checked (pFrame ▸ stacked.declared)
      fresh frame rfl pc (pFrame ▸ stacked.active) (pFrame ▸ stacked.coverage) evaluated
  have qsFrame := (Memory.readValue_frame replay).frame.trans finalFrame
  have targetAllowed : qs.live.all ((ssa.regView (language := sliceLanguage slice)).metaView.canEnd qs) = true :=
    related.toInstructionBacking.canEndAll_of_source
    (qsFrame.symm ▸ lookup) (qsFrame ▸ vacant) allowed
  have finalEntry := finalFrame.trans (frame.symm.trans
    (stacked.active.frame.symm.trans (entry.trans static.header.2.1.symm)))
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have renderTarget : returnObservation view.metaView final (BIR.registerRead base operand) = some observation := by
    unfold returnObservation
    have noCaller : final.callers = [] := finalCallers.trans quiet
    have atEntry : final.frame = view.metaView.entry := finalEntry
    simp only [atEntry, noCaller, List.isEmpty_nil, Bool.not_true, bne_self_eq_false, Bool.or_self,
      Bool.false_eq_true, ↓reduceIte]
    refine Option.bind_eq_some_iff.mpr ⟨(value, qs), replay, ?_⟩
    have clean : ¬ (!qs.live.all (view.metaView.canEnd qs)) = true := by
      change qs.live.all (view.metaView.canEnd qs) = true at targetAllowed
      simp [targetAllowed]
    exact (ite_eq_right clean).trans (by
      simpa only [allowed, Bool.not_true, Bool.false_eq_true, ↓reduceIte] using rendered)
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := final)
    (finalFrame.symm ▸ lookup) (finalBlock.symm ▸ targetFetch)
  obtain ⟨hosted, finalRunning⟩ := normalOutcomes_hosted targetRunning ticks
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  have schedule : Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q final suffix.length) :=
    run.schedule interval formed (pFrame ▸ stacked.active).toInstructionBacking
  refine ⟨final, hosted, (registerReturnObservation body header (finalPC.trans (List.length_map ..).symm)
    (operand := BIR.registerRead (graphBase (language := sliceLanguage slice) locals graph) operand)
    (by
      change lowerSSATerm (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) parent.ending = _
      with_unfolding_all rw [ending]
      rfl)
    finalRunning).trans (baseEq ▸ renderTarget), schedule, returned⟩

private theorem CheckedCallStack.nilTarget {source : Memory lang profile} {ssa : SSA lang profile}
    {continuation : SavedContinuation language lang} {sourceStack}
    (stack : CheckedCallStack (language := language) source ssa (continuation := continuation) sourceStack []) : sourceStack = [] := by
  cases stack
  rfl

theorem sourceReturnDoesNotStep {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {p : MemoryRegisters (sliceLanguage slice) profile}
    {block : ReferenceSSA.EarlyMemBlock slice} {operand}
    (running : p.resourceExhausted = false) (empty : p.callers = [])
    (fetched : source.blockAt p = some block) (pc : p.instruction = block.body.length)
    (ending : block.ending = .ret operand) :
    ∀ next, ¬ (Memory.Execution (language := sliceLanguage slice)).step source p next := by
  intro next step
  have absent : block.body[p.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  have impossible (stopped : MemoryRegisters (sliceLanguage slice) profile) (mode : Bool)
      (raw : source.StepOutcome p stopped mode) : False := by
    have actual := raw.terminatorAt fetched absent
    have returned : source.Return operand p stopped mode := by
      with_unfolding_all rw [ending] at actual
      exact actual
    obtain ⟨caller, callers, _, _, _, pushed, _⟩ := returned
    cases empty.symm.trans pushed
  have tick := Memory.execution_step_iff.mp step
  unfold Memory.Step at tick
  simp only [running, Bool.false_eq_true, ↓reduceIte] at tick
  split at tick
  · obtain ⟨_, stopped, exhausted⟩ := tick
    exact impossible stopped true exhausted
  · exact impossible next false tick

theorem sourceObservation_of_returnProgress {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {p : MemoryRegisters (sliceLanguage slice) profile}
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (noStep : ∀ next, ¬ (Memory.Execution (language := sliceLanguage slice)).step source p next) :
    ∃ observation, source.terminalObservation p = some observation := by
  cases observed : source.terminalObservation p with
  | some observation => exact ⟨observation, rfl⟩
  | none =>
    refine False.elim (safe p ⟨reached, noStep, ?_⟩)
    intro outcome result
    have actual := Memory.execution_result_iff.mp result
    unfold Memory.hostedResult at actual
    obtain ⟨_, first, _⟩ := Option.bind_eq_some_iff.mp actual
    cases observed.symm.trans first

theorem ReadRenames.loadShape {site ty} {before after : Rho language.operands.Ty lang.literal}
    {read : MemoryRead _ lang.literal ty} {loads operand}
    (rename : ReadRenames (language := language) site before read loads operand after) :
    loads = [] ∨ ∃ (load : SSAOp lang), loads = [load] ∧ ∀ (view : RegView lang profile) state b,
      view.opTrap state (decodeRegOp b load) = none := by
  cases rename with
  | literal | virtualCopy _ | virtualMove _ => exact .inl rfl
  | materializedCopy | materializedMove => exact .inr ⟨_, rfl, fun _ _ _ => rfl⟩

private theorem registerNoObservationAtOp {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body block op}
    (running : q.resourceExhausted = false)
    (fetched : view.bodyAt q.frame q.block = some body)
    (found : view.metaView.blockAt q = some block)
    (operation : body[q.instruction]? = some op) (quiet : view.opTrap q op = none) :
    view.terminalObservation q = none := by
  unfold RegView.terminalObservation
  rw [running, fetched, found]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [operation]
  change (view.opTrap q op >>= _) = none
  rw [quiet]
  rfl

/-- The checked entry return reflects a target observation. Safety forces
the source entry return to have an observation, and a terminal target
checkpoint cannot still have an operand load to execute. -/
theorem TermRenames.reflectEntryReturn {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn locals graph witness before suffix ty operand}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {sourceBlock : ReferenceSSA.EarlyMemBlock slice} {parent : ReferenceSSA.Register.EarlySSABlock slice}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {observation}
    (rename : TermRenames source fn sourceBlock.id graph witness before suffix
      (.ret (some ⟨ty, read⟩)) (.ret (some ⟨ty, operand⟩)))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (sourceFetch : source.blockAt p = some sourceBlock) (sourcePC : p.instruction = sourceBlock.body.length)
    (sourceEnding : sourceBlock.ending = .ret (some ⟨ty, read⟩))
    (targetFetch : graph.blocks.find? (·.id == q.block) = some parent)
    (ending : parent.ending = .ret (some ⟨ty, operand⟩))
    (interval : StoredLoadInterval ssa fn q.block parent.body.length suffix)
    (pc : q.instruction = parent.body.length - suffix.length)
    (frame : q.frame = fn)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (sourceRunning : p.resourceExhausted = false)
    (targetRunning : q.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (observed : (ssa.regView (language := sliceLanguage slice)).terminalObservation q = some observation) :
    source.terminalObservation p = some observation := by
  have full := rename
  obtain ⟨same, after, fresh, checked, renamed⟩ := rename
  cases same
  let view := ssa.regView (language := sliceLanguage slice)
  let base := graphBase (language := sliceLanguage slice) locals graph
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) (frame.symm ▸ lookup) targetFetch
  have noLoads : suffix = [] := by
    rcases (ReadRenames.loadShape (profile := profile) renamed) with empty | ⟨load, rfl, noTrap⟩
    · exact empty
    · obtain ⟨_, _, image, checkedLookup, checkedBlock, atLoad⟩ := interval
      cases Option.some.inj (lookup.symm.trans checkedLookup)
      cases Option.some.inj (targetFetch.symm.trans checkedBlock)
      have fetchedLoad : parent.body[q.instruction]? = some load := by
        have fetched := atLoad.fetch (i := 0) (Nat.zero_lt_succ _)
        exact (congrArg (fun n => parent.body[n]?) pc).trans fetched
      have decoded : (parent.body.map (decodeRegOp base))[q.instruction]? =
          some (decodeRegOp base load) :=
        List.getElem?_map.trans (congrArg (Option.map (decodeRegOp base)) fetchedLoad)
      have absent := registerNoObservationAtOp (view := view) targetRunning body header decoded (noTrap view q base)
      cases absent.symm.trans observed
  have cursor : q.instruction = parent.body.length := by simpa [noLoads] using pc
  have cursor' : q.instruction = (parent.body.map (decodeRegOp base)).length :=
    cursor.trans (List.length_map ..).symm
  have ending' : (decodedHeader (language := sliceLanguage slice) base parent).ending =
      .ret (some ⟨ty, BIR.registerRead base operand⟩) := by
    change lowerSSATerm (language := sliceLanguage slice) base parent.ending = _
    with_unfolding_all rw [ending]
    rfl
  have raw := (registerReturnObservation (view := view) body header cursor' ending' targetRunning).symm.trans observed
  have targetEmpty : q.callers = [] := by
    unfold returnObservation at raw
    cases callers : q.callers with
    | nil => rfl
    | cons caller rest => simp [callers] at raw
  have sourceEmpty := CheckedCallStack.nilTarget (targetEmpty ▸ stacked.callers)
  obtain ⟨sourceObs, observedP⟩ := sourceObservation_of_returnProgress safe reached
    (sourceReturnDoesNotStep sourceRunning sourceEmpty sourceFetch sourcePC sourceEnding)
  obtain ⟨final, ticks, observedQ, _, _⟩ := entryReturnObservation full formed static lookup
    sourceFetch sourcePC sourceEnding targetFetch ending interval pc frame stacked sourceRunning targetRunning observedP
  cases ticks with
  | nil => exact (Option.some.inj (observedQ.symm.trans observed)) ▸ observedP
  | cons step _ =>
    have impossible := RegView.terminalObservation_none_of_step (SSA.execution_step_iff.mp step)
    cases impossible.symm.trans observed

private def sourceTrapOrigin (memory : Memory lang profile)
    (p : MemoryRegisters language profile) : Option Origin := do
  let block ← memory.blockAt p
  match block.body[p.instruction]? with
  | some op => some op.origin
  | none =>
    match block.ending with
    | .trap _ origin => some origin
    | _ => none

private theorem sourceHostedOf (memory : Memory lang profile) (p : MemoryRegisters language profile) :
    memory.hostedResult p = hostedOf memory.project (memory.terminalObservation p) (sourceTrapOrigin memory p) := by
  unfold Memory.hostedResult hostedOf
  cases memory.terminalObservation p with
  | none => rfl
  | some obs =>
    cases obs with
    | returned | startupRefused | resourceExhausted => rfl
    | trapped =>
      unfold sourceTrapOrigin
      cases memory.blockAt p with
      | none => rfl
      | some block =>
        cases op : block.body[p.instruction]? with
        | some op => simp only [op, bind, Option.bind]
        | none =>
          simp only [op, bind, Option.bind]
          cases block.ending <;> rfl

theorem hostedAgreement {source : Memory lang profile} {view : RegView lang profile}
    {p q : MemoryRegisters language profile}
    (project : source.project = view.metaView.project)
    (observation : source.terminalObservation p = view.terminalObservation q)
    (origin : sourceTrapOrigin source p = view.trapOrigin q) :
    source.hostedResult p = view.hostedResult q := by
  rw [sourceHostedOf, RegView.hostedResult, project, observation, origin]

theorem sourceTrapOrigin_atOperation {source : Memory lang profile}
    {p : MemoryRegisters language profile} {block inst}
    (sourceFetch : source.blockAt p = some block)
    (sourceOp : block.body[p.instruction]? = some inst) :
    sourceTrapOrigin source p = some inst.origin := by
  unfold sourceTrapOrigin
  rw [sourceFetch]
  change (match block.body[p.instruction]? with | some op => some op.origin | none => _) = _
  rw [sourceOp]

private theorem registerTrapOrigin_atExit {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body block kind origin}
    (fetched : view.bodyAt q.frame q.block = some body)
    (found : view.metaView.blockAt q = some block)
    (pc : q.instruction = body.length)
    (ending : block.ending = .trap kind origin) :
    view.trapOrigin q = some origin := by
  have absent : body[q.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq pc.symm)
  unfold RegView.trapOrigin
  rw [fetched]
  dsimp only [bind, Option.bind]
  rw [found, absent]
  change (match block.ending with | .trap _ site => some site | _ => none) = _
  rw [ending]

/-- The residual trap exposes the same hosted status, diagnostic and
resolved source location as the original operation. -/
theorem ResidualTrapAt.reflectHosted {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {sourceBlock inst}
    (trap : ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) q inst.origin)
    (checked : SSAStaticCheck.StaticFacts source ssa)
    (sourceFetch : source.blockAt p = some sourceBlock)
    (sourceOp : sourceBlock.body[p.instruction]? = some inst)
    (sourceTrap : source.instructionTrap p inst.instruction = some .overflow)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false) :
    source.hostedResult p = (ssa.regView (language := sliceLanguage slice)).hostedResult q := by
  have origin := sourceTrapOrigin_atOperation (language := sliceLanguage slice) sourceFetch sourceOp
  obtain ⟨zero, body, header, fetched, _, ending⟩ := trap
  have targetOrigin := registerTrapOrigin_atExit (language := sliceLanguage slice) body fetched (by rw [zero]; rfl) ending
  have targetObs := (show ResidualTrapAt ((ssa.regView (language := sliceLanguage slice))) q inst.origin
    from ⟨zero, body, header, fetched, ‹header.params = []›, ending⟩).terminalObservation targetRunning
  apply hostedAgreement checked.header.1.symm _ (origin.trans targetOrigin.symm)
  refine Eq.trans ?_ targetObs.symm
  unfold Memory.terminalObservation
  rw [sourceRunning, sourceFetch]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [sourceOp]
  dsimp only
  rw [sourceTrap, ← checked.header.1]
  rfl

/-- An explicit trap preserves the runtime source site as well as the
exit status and diagnostic. -/
theorem TermRenames.trapHosted {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {locals graph witness fn before suffix target sourceBlock kind origin}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (renamed : TermRenames source fn sourceBlock.id graph witness before suffix sourceBlock.ending target.ending)
    (sourceExit : sourceBlock.ending = .trap kind origin)
    (sourceFound : source.blockAt p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (lookup : AList.lookup ssa.functions q.frame = some (locals, graph))
    (targetFound : graph.blocks.find? (·.id == q.block) = some target)
    (targetPC : q.instruction = target.body.length)
    (sourceRunning : p.resourceExhausted = false)
    (targetRunning : q.resourceExhausted = false)
    (static : SSAStaticCheck.StaticFacts source ssa) :
    source.hostedResult p = (ssa.regView (language := sliceLanguage slice)).hostedResult q := by
  have observation := TermRenames.trapObservation renamed sourceExit sourceFound sourcePC lookup
    targetFound targetPC sourceRunning targetRunning static
  have sourceOrigin : sourceTrapOrigin source p = some origin := by
    have absent : sourceBlock.body[p.instruction]? = none := List.getElem?_eq_none (Nat.le_of_eq sourcePC.symm)
    unfold sourceTrapOrigin
    with_unfolding_all rw [sourceFound]
    dsimp only [bind, Option.bind]
    with_unfolding_all rw [absent, sourceExit]
  have targetExit : target.ending = .trap kind origin := by
    rw [sourceExit] at renamed
    cases exit : target.ending with
    | trap other site =>
      rw [exit] at renamed
      obtain ⟨_, rfl, rfl⟩ := renamed
      rfl
    | jump _ | branch _ _ _ | ret _ | invalid =>
      rw [exit] at renamed
      exact False.elim renamed
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q) lookup targetFound
  have decoded : (decodedHeader (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) target).ending =
      .trap kind origin := by
    change lowerSSATerm (language := sliceLanguage slice) (graphBase (language := sliceLanguage slice) locals graph) target.ending = _
    rw [targetExit]
    rfl
  have pc := targetPC.trans (List.length_map (f := decodeRegOp (language := sliceLanguage slice)
    (graphBase (language := sliceLanguage slice) locals graph)) (as := target.body)).symm
  exact hostedAgreement static.header.1.symm observation
    (sourceOrigin.trans (registerTrapOrigin_atExit body header pc decoded).symm)

/-- The checked load interval reaches the hosted trap of an ordinary
instruction with the same runtime source location. -/
theorem StoredInstRenaming.operationHostedTrap {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .op dst op args checks addresses⟩)
    (checked : InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ before targetBlock start,
      ∀ (p q : MemoryRegisters (sliceLanguage slice) profile) sourceBlock kind,
        source.blockAt p = some sourceBlock →
        sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩ →
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        p.resourceExhausted = false → q.resourceExhausted = false →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.instructionTrap p (.op dst op args checks addresses) = some kind →
        ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
          source.hostedResult p = view.hostedResult final := by
  obtain ⟨before, targetBlock, start, replay⟩ := StoredInstRenaming.operationTrap stored checked formed static
  refine ⟨before, targetBlock, start, ?_⟩
  intro p q block kind found fetch frame label pc sourceRunning targetRunning point trapped
  obtain ⟨final, steps, result, targetOrigin⟩ :=
    replay p q block kind found fetch frame label pc sourceRunning targetRunning point trapped
  have origin := sourceTrapOrigin_atOperation (language := sliceLanguage slice) found fetch
  exact ⟨final, steps, hostedAgreement static.header.1.symm result (origin.trans targetOrigin.symm)⟩

variable {slice : Slice} {profile : Profile}

private theorem instructionEffects {memory : ReferenceSSA.EarlyMem slice profile} {sd}
    {p next : MemoryRegisters (sliceLanguage slice) profile} {instruction}
    (step : memory.InstructionStepWith p next false sd instruction false) :
    next.effects = p.effects := by
  cases instruction with
  | bind dst read =>
    obtain ⟨_, _, _, evaluated, wrote, rfl⟩ := step
    exact (dst_effects wrote).trans (Memory.readValue_frame evaluated).effects
  | assign dst read =>
    obtain ⟨_, _, _, evaluated, wrote, rfl⟩ := step
    exact (writesPoint wrote).2.2.2.2.1.trans (Memory.readValue_frame evaluated).effects
  | op dst op args checks addresses =>
    obtain ⟨_, _, operands, _, effects, _, _, evaluated, _, _, ran, _, wrote, rfl⟩ := step
    obtain ⟨_, _, rfl, _⟩ := ran
    exact (List.append_nil _).trans
      ((dst_effects wrote).trans ((prepareAddresses_effects _ addresses).trans (readArgs_effects evaluated)))
  | addWithOverflow t dst flag lhs rhs =>
    obtain ⟨_, _, _, _, _, _, _, _, _, _, first, second, _, _, wrote, rfl⟩ := step
    have read := (Memory.readValue_frame second).effects.trans (Memory.readValue_frame first).effects
    cases sd with
    | true =>
      simp only [Bool.false_or, ↓reduceIte] at wrote
      exact (paramOutcomePoint wrote).2.2.2.2.1.trans read
    | false =>
      obtain ⟨mid, sum, flag⟩ := wrote
      exact (writesPoint flag).2.2.2.2.1.trans ((writesPoint sum).2.2.2.2.1.trans read)
  | beginLifetime root =>
    obtain ⟨_, began, rfl⟩ := step
    exact (beginsPoint began).2.2.2.2.1
  | endLifetime root =>
    obtain ⟨_, ended, rfl⟩ := step
    obtain ⟨_, ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, _, _, _, rfl⟩⟩⟩ := ended
    all_goals rfl
  | destructure src bindings =>
    obtain ⟨_, _, _, _, evaluated, _, _, wrote, rfl⟩ := step
    exact (paramOutcomePoint wrote).2.2.2.2.1.trans (Memory.readValue_frame evaluated).effects
  | call callee dst args checks => exact call_effects step.2

private theorem memoryStepEffects {memory : ReferenceSSA.EarlyMem slice profile}
    {p next : MemoryRegisters (sliceLanguage slice) profile}
    (step : memory.Step p next) : next.effects = p.effects := by
  unfold Memory.Step at step
  split at step
  · exact step.elim
  · split at step
    · obtain ⟨rfl, _⟩ := step
      rfl
    · obtain ⟨_, _, body⟩ := step
      split at body
      · exact instructionEffects body
      · exact controlStep_effects body.2

private theorem registerStepEffects {view : RegView (sliceLoweringLanguage slice) profile}
    {q next : MemoryRegisters (sliceLanguage slice) profile}
    (step : view.Step q next) : next.effects = q.effects := by
  unfold RegView.Step at step
  split at step
  · exact step.elim
  · split at step
    · obtain ⟨rfl, _⟩ := step
      rfl
    · obtain ⟨_, _, _, _, body⟩ := step
      split at body
      · rename_i op _
        cases op with
        | located origin instruction => exact instructionEffects body
        | synthetic site synth =>
          cases synth with
          | transfer dests args =>
            obtain ⟨_, _, _, evaluated, _, wrote, rfl⟩ := body
            exact (paramOutcomePoint wrote).2.2.2.2.1.trans (Memory.readOperands_frame evaluated).effects
          | load mode dst src =>
            obtain ⟨_, _, _, evaluated, wrote, rfl⟩ := body
            exact (paramOutcomePoint wrote).2.2.2.2.1.trans (Memory.readValue_frame evaluated).effects
      · exact controlStep_effects body.2

theorem reachedEffects_agree {memory : ReferenceSSA.EarlyMem slice profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    (sourceReached : (Memory.Execution (language := sliceLanguage slice)).finite memory p)
    (targetReached : (SSA.Execution (language := sliceLanguage slice)).finite ssa q) :
    q.effects = p.effects := by
  have sourceEmpty : p.effects = [] :=
    finite_invariant (Memory.Execution (language := sliceLanguage slice)) memory (fun state => state.effects = [])
      (fun _ initial => Memory.execution_initial_iff.mp initial ▸ rfl)
      (fun _ _ old step => (memoryStepEffects (Memory.execution_step_iff.mp step)).trans old)
      sourceReached
  have targetEmpty : q.effects = [] :=
    finite_invariant (SSA.Execution (language := sliceLanguage slice)) ssa (fun state => state.effects = [])
      (fun _ initial => SSA.execution_initial_iff.mp initial ▸ rfl)
      (fun _ _ old step => (registerStepEffects (SSA.execution_step_iff.mp step)).trans old)
      targetReached
  exact targetEmpty.trans sourceEmpty.symm

theorem runningTrace_agree {memory : ReferenceSSA.EarlyMem slice profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q p' q' : MemoryRegisters (sliceLanguage slice) profile}
    (sourceReached : (Memory.Execution (language := sliceLanguage slice)).finite memory p)
    (targetReached : (SSA.Execution (language := sliceLanguage slice)).finite ssa q)
    (sourceStep : (Memory.Execution (language := sliceLanguage slice)).step memory p p')
    (targetStep : (SSA.Execution (language := sliceLanguage slice)).step ssa q q') :
    (Memory.Execution (language := sliceLanguage slice)).trace memory p =
      (SSA.Execution (language := sliceLanguage slice)).trace ssa q :=
  trace_agree (reachedEffects_agree sourceReached targetReached)
    ((RegView.hostedResult_none_of_step (SSA.execution_step_iff.mp targetStep)).trans
      (Memory.hostedResult_none_of_step (Memory.execution_step_iff.mp sourceStep)).symm)

/-- When the source's checked terminator returns a value, equality of raw
observations determines the full hosted result on both sides. -/
theorem hosted_of_returnObservation {source : Memory lang profile} {view : RegView lang profile}
    {p q : MemoryRegisters language profile} {sourceBlock ty}
    {operand : MemoryRead _ lang.literal ty} {obs}
    (sourceFound : source.blockAt p = some sourceBlock)
    (sourcePC : p.instruction = sourceBlock.body.length)
    (ending : sourceBlock.ending = .ret (some ⟨ty, operand⟩))
    (running : p.resourceExhausted = false)
    (agreement : source.terminalObservation p = view.terminalObservation q)
    (observed : view.hostedResult q = some obs) :
    source.hostedResult p = some obs := by
  have raw := memoryReturnObservation sourceFound sourcePC ending running
  cases targetRaw : view.terminalObservation q with
  | none =>
    unfold RegView.hostedResult at observed
    rw [targetRaw] at observed
    cases observed
  | some result =>
    obtain ⟨status, rfl⟩ := returnObservation_shape (raw.symm.trans (agreement.trans targetRaw))
    unfold RegView.hostedResult at observed
    rw [targetRaw] at observed
    unfold Memory.hostedResult
    rw [agreement.trans targetRaw]
    exact observed

/-- Equal hosted results and reachable states give equal finite traces. -/
theorem resultTrace_agree {memory : ReferenceSSA.EarlyMem slice profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {obs}
    (sourceReached : (Memory.Execution (language := sliceLanguage slice)).finite memory p)
    (targetReached : (SSA.Execution (language := sliceLanguage slice)).finite ssa q)
    (sourceResult : (Memory.Execution (language := sliceLanguage slice)).result memory p obs)
    (targetResult : (SSA.Execution (language := sliceLanguage slice)).result ssa q obs) :
    (Memory.Execution (language := sliceLanguage slice)).trace memory p =
      (SSA.Execution (language := sliceLanguage slice)).trace ssa q :=
  trace_agree (reachedEffects_agree sourceReached targetReached)
    ((SSA.execution_result_iff.mp targetResult).trans (Memory.execution_result_iff.mp sourceResult).symm)

end Concrete.Memory.SSARenaming
