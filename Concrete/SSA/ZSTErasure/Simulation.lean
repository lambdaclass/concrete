import Concrete.SSA.ZSTErasure.ReturnProjection
import Concrete.Memory.SSARenamingSim.Rank

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (decodedHeader)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Both executions take related steps from related states. -/
def StepTransport (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (source target : MemoryRegisters language profile) : Prop :=
  (∀ after, ssa.regView.Step source after →
    ∃ after', (erase certificate ssa).regView.Step target after' ∧
      RegisterRenaming certificate ssa after after') ∧
  (∀ after', (erase certificate ssa).regView.Step target after' →
    ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after')

/-- A step commits one outcome in one of the two modes. -/
private theorem RegView.Step.outcome {rv : RegView lang profile} {s n : MemoryRegisters language profile}
    (step : rv.Step s n) : ∃ after mode, rv.StepOutcome s after mode := by
  unfold RegView.Step at step
  cases running : s.resourceExhausted <;> cases stopped : n.resourceExhausted <;>
    simp only [running, stopped, Bool.false_eq_true, ↓reduceIte] at step
  · exact ⟨n, false, step⟩
  · obtain ⟨_, partialState, ran⟩ := step
    exact ⟨partialState, true, ran⟩

/-- Relating the outcomes in both modes relates the actual steps. -/
theorem RegisterRenaming.stepOfModes {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    (modes : ∀ exhausting : Bool,
      (∀ after, ssa.regView.StepOutcome source after exhausting →
        ∃ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ∧
          RegisterRenaming certificate ssa after after') ∧
      (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting →
        ∃ after, ssa.regView.StepOutcome source after exhausting ∧
          RegisterRenaming certificate ssa after after')) :
    StepTransport certificate ssa source target :=
  related.step_of_outcomes (modes false)
    ⟨fun ⟨partialState', ran'⟩ => let ⟨partialState, ran, _⟩ := (modes true).2 partialState' ran'
        ⟨partialState, ran⟩,
      fun ⟨partialState, ran⟩ => let ⟨partialState', ran', _⟩ := (modes true).1 partialState ran
        ⟨partialState', ran'⟩⟩

/-- Every retained fetch transports through the actual step. -/
theorem RegisterRenaming.retainedFetchStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) :
    StepTransport certificate ssa source target := by
  cases op with
  | located origin inst =>
    cases inst with
    | op => exact related.retainedOpStep valid formed found blockFound fetch retained
    | addWithOverflow => exact related.retainedOverflowStep valid formed found blockFound fetch retained
    | destructure => exact related.retainedDestructureStep valid formed found blockFound fetch retained
    | assign => exact related.retainedAssignStep valid formed found blockFound fetch retained
    | beginLifetime => exact related.retainedBeginStep formed found blockFound fetch retained
    | endLifetime => exact related.retainedEndStep formed found blockFound fetch retained
    | call =>
      exact related.stepOfModes fun mode =>
        related.retainedCallOutcome valid formed found blockFound fetch retained mode
  | synthetic site inst =>
    cases inst with
    | transfer => exact related.retainedTransferStep valid formed found blockFound fetch retained
    | load =>
      exact related.stepOfModes fun mode =>
        related.retainedLoadOutcome valid formed found blockFound fetch retained mode

/-- A trap or unresolved terminator has no step on either side. -/
private theorem RegisterRenaming.stuckTerminator {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    (atEnd : source.instruction = block.body.length)
    (dead : (∃ kind origin, block.ending = .trap kind origin) ∨ block.ending = .invalid) :
    StepTransport certificate ssa source target := by
  have none (mode : Bool) :
      (∀ after, ¬ ssa.regView.StepOutcome source after mode) ∧
      (∀ after', ¬ (erase certificate ssa).regView.StepOutcome target after' mode) := by
    obtain ⟨old, new⟩ := related.terminatorFetch found blockFound atEnd mode
    refine ⟨fun after ran => ?_, fun after' ran' => ?_⟩
    · have control := (old after).mp ran
      rcases dead with ⟨_, _, ending⟩ | ending <;>
        simp [ending, lowerSSATerm, Memory.ControlStep] at control
    · have control := (new after').mp ran'
      rcases dead with ⟨_, _, ending⟩ | ending <;>
        simp [ending, lowerSSATerm, Memory.ControlStep] at control
  refine ⟨fun after step => ?_, fun after' step => ?_⟩
  · obtain ⟨_, mode, ran⟩ := RegView.Step.outcome step
    exact ((none mode).1 _ ran).elim
  · obtain ⟨_, mode, ran⟩ := RegView.Step.outcome step
    exact ((none mode).2 _ ran).elim

/-- At a retained cursor, the actual steps of both executions are related. -/
theorem RegisterRenaming.alignedStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa source)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    (aligned : source.instruction = block.body.length ∨
      ∃ op, block.body[source.instruction]? = some op ∧ owner certificate source.frame op = none) :
    StepTransport certificate ssa source target := by
  rcases aligned with atEnd | ⟨op, fetch, retained⟩
  · cases ending : block.ending with
    | jump edge =>
      exact related.stepOfModes fun mode =>
        related.controlFlowOutcome valid formed found blockFound atEnd (.inl ⟨edge, ending⟩) mode
    | branch test yes no =>
      exact related.stepOfModes fun mode =>
        related.controlFlowOutcome valid formed found blockFound atEnd (.inr ⟨test, yes, no, ending⟩) mode
    | ret operand =>
      exact related.retainedReturnStep valid formed reached safe found blockFound atEnd ending
    | trap kind origin => exact related.stuckTerminator found blockFound atEnd (.inl ⟨kind, origin, ending⟩)
    | invalid => exact related.stuckTerminator found blockFound atEnd (.inr ending)
  · exact related.retainedFetchStep valid formed found blockFound fetch retained

/-- Every address and backing handle of a reachable active frame names a
declared retained local. -/
theorem reachable_rows {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q) {locals graph}
    (found : AList.lookup ssa.functions q.frame = some (locals, graph)) :
    (∀ row ∈ q.addressIds, ∃ locals graph ty,
      AList.lookup ssa.functions q.frame = some (locals, graph) ∧
      AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate q.frame) ∧
    (∀ row ∈ q.materialized, ∃ locals graph ty,
      AList.lookup ssa.functions q.frame = some (locals, graph) ∧
      AList.lookup locals row.1 = some ty ∧ row.1 ∉ erasedRoots certificate q.frame) := by
  have registerReached : registerExecution.finite ssa.regView q := reached
  constructor
  · rintro ⟨root, address⟩ member
    obtain ⟨_, present⟩ := AList.lookup_isSome_of_mem member
    obtain ⟨ty, declared⟩ := materialized_lookup_local found (address_materialized registerReached present)
    refine ⟨locals, graph, ty, found, declared, fun erased => ?_⟩
    rw [component_root_not_addressed valid reached erased] at present
    cases present
  · rintro ⟨root, range⟩ member
    have resident := (Concrete.Memory.register_reachable_residentHandles (rv := ssa.regView)
      registerReached).active
    obtain ⟨ty, declared⟩ := materialized_lookup_local found (resident.physical root range member).1
    refine ⟨locals, graph, ty, found, declared, fun erased => ?_⟩
    obtain ⟨component, chosen, rootMember⟩ := List.mem_flatMap.mp erased
    obtain ⟨included, sameFn⟩ := List.mem_filter.mp chosen
    have unbacked := componentRoot_unbacked (valid.1 component included) reached
      (eq_of_beq sameFn).symm rootMember
    obtain ⟨_, present⟩ := AList.lookup_isSome_of_mem member
    rw [unbacked] at present
    cases present

/-- Instructions left in the current source block. Each silent source step
lowers it. -/
def cursorRank (ssa : SSA lang profile) (p : MemoryRegisters language profile) : Nat :=
  match AList.lookup ssa.functions p.frame with
  | some (_, graph) =>
    match graph.blocks.toList.find? (·.id == p.block) with
    | some block => block.body.length - p.instruction
    | none => 0
  | none => 0

theorem cursorRank_at {ssa : SSA lang profile} {p : MemoryRegisters language profile} {locals graph}
    (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == p.block) = some block) :
    cursorRank ssa p = block.body.length - p.instruction := by
  simp only [cursorRank, found, blockFound]

/-- An erased fetch is one actual silent source step that keeps the target
state related, and lowers the rank. -/
theorem RegisterRenaming.silentStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {p q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa p)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : p.resourceExhausted = false)
    (related : RegisterRenaming certificate ssa p q) {locals graph}
    (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == p.block) = some block)
    {op : SSAOp lang} (fetched : block.body[p.instruction]? = some op)
    {component : ZSTComponent} (selected : owner certificate p.frame op = some component) :
    ∃ next, (SSA.Execution (language := language)).step ssa p next ∧
      RegisterRenaming certificate ssa next q ∧ cursorRank ssa next < cursorRank ssa p := by
  obtain ⟨next, tick, pc, image, bytes, callers, effects, own, addresses, exhausted⟩ :=
    erased_stutters valid reached safe running found blockFound fetched selected
  have frame : next.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have blockId : next.block = p.block := by simpa only [frameImage] using congrArg MemoryFrame.block image
  obtain ⟨ls, cfg, blk, found', blockFound', targetImage⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  change graph.blocks.toList.find? (·.id == p.block) = some blk at blockFound'
  rw [blockFound] at blockFound'
  cases Option.some.inj blockFound'
  have reachedNext := Concrete.Memory.finite_next reached tick
  have foundNext : AList.lookup ssa.functions next.frame = some (locals, graph) := frame ▸ found
  have blockNext : graph.blocks.toList.find? (·.id == next.block) = some block := blockId ▸ blockFound
  obtain ⟨rowsAddressed, rowsMaterialized⟩ := reachable_rows valid reachedNext foundNext
  have bound : p.instruction < block.body.length := (List.getElem?_eq_some_iff.mp fetched).1
  refine ⟨next, tick, ⟨⟨⟨locals, graph, block, foundNext, blockNext, targetImage.trans image.symm⟩,
    rowsAddressed, rowsMaterialized⟩, ?_, related.bytes.trans bytes.symm, related.ownership.trans own.symm,
    related.nextAddressId.trans addresses.symm, related.effects.trans effects.symm,
    related.exhausted.trans exhausted.symm⟩, ?_⟩
  · rw [callers]
    exact related.callers
  · rw [cursorRank_at foundNext blockNext, cursorRank_at found blockFound, pc]
    omega

/-- From related running states, silent source steps reach a retained cursor
whose target is the same related state. -/
theorem RegisterRenaming.walk {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    {q : MemoryRegisters language profile} :
    ∀ {p : MemoryRegisters language profile}, (SSA.Execution (language := language)).finite ssa p →
      p.resourceExhausted = false → RegisterRenaming certificate ssa p q →
      ∃ p', ConcreteSpec.Transition.Steps ((SSA.Execution (language := language)).step ssa) p p' ∧
        (SSA.Execution (language := language)).finite ssa p' ∧ RegisterRenaming certificate ssa p' q ∧
        p'.resourceExhausted = false ∧
        ∃ locals graph block, AList.lookup ssa.functions p'.frame = some (locals, graph) ∧
          graph.blocks.toList.find? (·.id == p'.block) = some block ∧
          (p'.instruction = block.body.length ∨
            ∃ op, block.body[p'.instruction]? = some op ∧ owner certificate p'.frame op = none) := by
  intro p
  generalize rankEq : cursorRank ssa p = rank
  induction rank using Nat.strongRecOn generalizing p with
  | ind rank recur =>
    intro reached running related
    obtain ⟨locals, graph, block, found, blockFound, _⟩ := related.frame.image
    have aligned (holds : p.instruction = block.body.length ∨
        ∃ op, block.body[p.instruction]? = some op ∧ owner certificate p.frame op = none) :=
      (⟨p, .nil _, reached, related, running, locals, graph, block, found, blockFound, holds⟩ :
        ∃ p', ConcreteSpec.Transition.Steps ((SSA.Execution (language := language)).step ssa) p p' ∧
          (SSA.Execution (language := language)).finite ssa p' ∧ RegisterRenaming certificate ssa p' q ∧
          p'.resourceExhausted = false ∧
          ∃ locals graph block, AList.lookup ssa.functions p'.frame = some (locals, graph) ∧
            graph.blocks.toList.find? (·.id == p'.block) = some block ∧
            (p'.instruction = block.body.length ∨
              ∃ op, block.body[p'.instruction]? = some op ∧ owner certificate p'.frame op = none))
    cases fetched : block.body[p.instruction]? with
    | none => exact aligned (.inl (atEnd_of_safe_no_fetch reached safe running found blockFound fetched))
    | some op =>
      cases selected : owner certificate p.frame op with
      | none => exact aligned (.inr ⟨op, fetched, selected⟩)
      | some component =>
        obtain ⟨next, tick, image, lower⟩ :=
          related.silentStep valid reached safe running found blockFound fetched selected
        obtain ⟨last, path, rest⟩ := recur _ (rankEq ▸ lower) rfl (Concrete.Memory.finite_next reached tick)
          (image.exhausted.symm.trans (related.exhausted.trans running)) image
        exact ⟨last, .cons tick path, rest⟩

/-- The target cursor of a related pair: the projected block of the same
function, decoded at the projected register base. -/
theorem RegisterRenaming.targetCursor {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    AList.lookup (erase certificate ssa).functions target.frame = some (projectedLocals, projected) ∧
    projected.blocks.toList.find? (·.id == target.block) = some (eraseBlock certificate source.frame block) ∧
    target.instruction = projectedPC (fun op => (owner certificate source.frame op).isNone)
      block.body source.instruction ∧
    target.frame = source.frame ∧ target.block = source.block := by
  obtain ⟨ls, cfg, blk, found', blockFound', image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  change graph.blocks.toList.find? (·.id == source.block) = some blk at blockFound'
  rw [blockFound] at blockFound'
  cases Option.some.inj blockFound'
  have frame : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have blockId : target.block = source.block := by simpa only [frameImage] using congrArg MemoryFrame.block image
  refine ⟨frame.symm ▸ erase_function_lookup found, ?_, congrArg MemoryFrame.instruction image, frame, blockId⟩
  rw [blockId]
  change (graph.blocks.map (eraseBlock certificate source.frame)).toList.find? (·.id == source.block) = _
  rw [Array.toList_map, List.find?_map]
  change (graph.blocks.toList.find? (·.id == source.block)).map _ = _
  rw [blockFound]
  rfl

/-- At a retained fetch both executions have the same hosted result: the same
trap with the same origin, or none. -/
theorem RegisterRenaming.retainedHosted {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) :
    (erase certificate ssa).regView.hostedResult target = ssa.regView.hostedResult source := by
  obtain ⟨foundTarget, blockTarget, pc, _, _⟩ := related.targetCursor found blockFound
  obtain ⟨body, header⟩ := registerView_block_lookup found blockFound
  obtain ⟨body', header'⟩ := registerView_block_lookup foundTarget blockTarget
  have trap := related.retainedOpTrap valid formed found blockFound fetch retained
  dsimp only at body' header' trap
  have sourceFetch : (block.body.map (decodeRegOp (graphBase locals graph)))[source.instruction]? =
      some (decodeRegOp (graphBase locals graph) op) := by simp [fetch]
  have targetFetch : ((eraseBlock certificate source.frame block).body.map
      (decodeRegOp (graphBase (locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)})))[target.instruction]? =
      some (decodeRegOp (graphBase (locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}) op) := by
    rw [pc]
    simp [eraseBlock_fetch fetch retained]
  have running := related.exhausted
  unfold RegView.hostedResult RegView.terminalObservation RegView.trapOrigin
  rw [running]
  simp only [body, header, body', header', sourceFetch, targetFetch, trap, Bind.bind, Option.bind]
  cases op with
  | located => rfl
  | synthetic _ inst => cases inst <;> rfl

/-- A typed root has the same return-time permission test under its projected
name: a retained local keeps its name and a retained register is renumbered. -/
theorem RegisterRenaming.canEndKept {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root root' : PlaceId} (maps : framePlaceImage certificate p.frame locals graph root = some root')
    {ty : language.operands.Ty} (typed : ssa.regView.metaView.rootType p.frame root = some ty) :
    (erase certificate ssa).regView.metaView.canEnd q root' = ssa.regView.metaView.canEnd p root := by
  rw [Concrete.Memory.SSARenaming.registerType_at found, AList.lookup_append] at typed
  cases localType : AList.lookup locals root with
  | some nominal =>
    have kept : root ∉ erasedRoots certificate p.frame := fun erased => by
      have below := local_lt_graphBase (g := graph) (AList.lookup_mem localType)
      simp [framePlaceImage, placeImage, below, erased] at maps
    rw [framePlaceImage_of_local localType kept] at maps
    cases Option.some.inj maps
    exact related.canEndMaterialized formed found localType kept
  | none =>
    simp only [localType] at typed
    obtain ⟨⟨actual, reg⟩, defined, eq⟩ := List.mem_map.mp (AList.lookup_mem typed)
    have rootEq : (BIR.register (language := language) (graphBase locals graph) reg).logical.root = root :=
      congrArg Prod.fst eq
    subst rootEq
    have kept : reg.id ∉ erasedRegisters certificate p.frame := fun erased => by
      have bound : ¬ graphBase locals graph + reg.id < graphBase locals graph := by omega
      simp [framePlaceImage, placeImage, BIR.register, bound, List.contains_eq_mem, erased] at maps
    have renames := placeImage_of_register certificate p.frame (graphBase locals graph)
      (graphBase (locals.filter (fun row => !(erasedRoots certificate p.frame).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate p.frame)}) reg kept
    change framePlaceImage certificate p.frame locals graph _ = _ at renames
    rw [renames] at maps
    cases Option.some.inj maps
    exact related.canEndRegister valid formed found defined kept

/-- If every source live root may end, every projected live root may end. -/
theorem RegisterRenaming.canEndAll {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    (allowed : ¬ ∃ root, root ∈ p.live ∧ ssa.regView.metaView.canEnd p root = false) :
    ¬ ∃ root, root ∈ q.live ∧ (erase certificate ssa).regView.metaView.canEnd q root = false := by
  obtain ⟨locals, graph, block, found, _, frame⟩ := related.frame.image
  have live : q.live = p.live.filterMap (framePlaceImage certificate p.frame locals graph) := by
    simpa only [frameImage] using congrArg MemoryFrame.live frame
  rintro ⟨root', member, blocked⟩
  rw [live] at member
  obtain ⟨root, inLive, maps⟩ := List.mem_filterMap.mp member
  have ok : ssa.regView.metaView.canEnd p root = true := by
    cases h : ssa.regView.metaView.canEnd p root
    · exact (allowed ⟨root, inLive, h⟩).elim
    · rfl
  obtain ⟨_, viewed, _⟩ := (Memory.canEnd_iff _ _ _).mp ok
  have typed : ∃ ty, ssa.regView.metaView.rootType p.frame root = some ty := by
    unfold Memory.endOwnerView at viewed
    cases h : ssa.regView.metaView.rootType p.frame root with
    | none => simp [h] at viewed
    | some ty => exact ⟨ty, rfl⟩
  obtain ⟨_, typed⟩ := typed
  rw [related.canEndKept valid formed found maps typed, ok] at blocked
  cases blocked

/-- At the end of a block a source result is also the target result: the same
trap, or the same top-level return. -/
theorem RegisterRenaming.endHosted {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    (atEnd : source.instruction = block.body.length) (running : source.resourceExhausted = false)
    {o : ConcreteSpec.Transition.Observation} (result : ssa.regView.hostedResult source = some o) :
    (erase certificate ssa).regView.hostedResult target = some o := by
  obtain ⟨foundTarget, blockTarget, pc, frame, blockId⟩ := related.targetCursor found blockFound
  obtain ⟨body, header⟩ := registerView_block_lookup found blockFound
  obtain ⟨body', header'⟩ := registerView_block_lookup foundTarget blockTarget
  have running' := related.exhausted.trans running
  have atEnd' : target.instruction = (eraseBlock certificate source.frame block).body.length := by
    rw [pc, atEnd, projectedPC_end]
    rfl
  cases ending : block.ending with
  | trap kind origin =>
    rw [erase_trapTerminator found blockFound atEnd ending frame blockId pc related.exhausted]
    exact result
  | ret operand =>
    cases operand with
    | none =>
      simp [RegView.hostedResult, RegView.terminalObservation, RegView.trapOrigin, running, body, header,
        atEnd, decodedHeader, ending, lowerSSATerm, hostedOf] at result
    | some operand =>
      unfold RegView.hostedResult RegView.terminalObservation RegView.trapOrigin at result ⊢
      simp [running, running', body, header, body', header', atEnd, atEnd', decodedHeader, ending,
        lowerSSATerm, eraseBlock] at result ⊢
      have top : source.callers = [] :=
        Classical.byContradiction fun top => by simp [top, hostedOf] at result
      have entry : source.frame = ssa.regView.metaView.entry :=
        Classical.byContradiction fun entry => by simp [entry, hostedOf] at result
      have stack := related.callers
      rw [top] at stack
      generalize targetCallers : target.callers = callers' at stack
      cases stack
      have entry' : target.frame = (erase certificate ssa).regView.metaView.entry := frame.trans entry
      have declared : ∀ reg, operand.2 = .value reg →
          ⟨operand.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame := by
        intro reg eq
        apply retained_terminator_use valid formed found (List.mem_of_find?_eq_some blockFound)
        obtain ⟨ty, read⟩ := operand
        change read = .value reg at eq
        simp [ending, eq, RegTerminator.ofSSA, RegTerminator.regUses, RegTerminator.reads]
      have reads := related.readSSA valid formed found operand.2 declared
      dsimp only at reads
      cases sourceRead : ssa.regView.metaView.readValue source (BIR.operand (graphBase locals graph) operand).snd with
      | none => simp [top, entry, sourceRead, hostedOf] at result
      | some pair =>
        obtain ⟨value, afterRead⟩ := pair
        obtain ⟨afterRead', targetRead, readImage⟩ := reads.forward sourceRead
        simp only [List.contains_eq_mem] at targetRead
        by_cases blocked : ∃ root, root ∈ afterRead.live ∧ ssa.regView.metaView.canEnd afterRead root = false
        · simp [top, entry, sourceRead, blocked, hostedOf] at result
        · have blocked' := readImage.canEndAll valid formed blocked
          simp only [BIR.operand] at targetRead ⊢
          simp only [sourceRead, blocked, targetRead, blocked', ↓reduceIte, Option.bind_some] at result ⊢
          simp only [top, entry, entry', not_true_eq_false, or_self, ↓reduceIte] at result ⊢
          exact result
  | jump | branch | invalid =>
    simp [RegView.hostedResult, RegView.terminalObservation, RegView.trapOrigin, running, body, header,
      atEnd, decodedHeader, ending, lowerSSATerm, hostedOf] at result

end Concrete.SSA.ZSTErasure
