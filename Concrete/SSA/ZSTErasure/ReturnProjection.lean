import Concrete.SSA.ZSTErasure.ControlProjection

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (decodedHeader)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- A virtual root of a function frame is the decoded name of one defined register. -/
theorem virtual_register_def {ssa : SSA lang profile} {fn locals graph root}
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (virtual : (ssa.regView (language := language)).metaView.classAt fn root = some .virtual) :
    ∃ ty, ∃ reg : SSAValue _ ty, ⟨ty, reg⟩ ∈ graphDefs graph ∧
      (BIR.register (language := language) (graphBase locals graph) reg).logical.root = root := by
  rw [Concrete.Memory.SSARenaming.registerClass_at lookup, AList.lookup_append, AList.lookup_map,
    AList.lookup_map] at virtual
  cases localType : AList.lookup locals root with
  | some ty => simp [localType] at virtual
  | none =>
    cases regType : AList.lookup (registerDecls (language := language) (graphBase locals graph) graph) root with
    | none => simp [localType, regType] at virtual
    | some ty =>
      obtain ⟨⟨actual, reg⟩, defined, eq⟩ := List.mem_map.mp (AList.lookup_mem regType)
      exact ⟨actual, reg, defined, congrArg Prod.fst eq⟩

/-- A key recorded by the frame invariant is a declared retained local, which
keeps its own name. -/
private theorem kept_key {certificate : List ZSTComponent} {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph)) {key : PlaceId}
    (row : ∃ locals graph ty, AList.lookup ssa.functions fn = some (locals, graph) ∧
      AList.lookup locals key = some ty ∧ key ∉ erasedRoots certificate fn) :
    framePlaceImage certificate fn locals graph key = some key := by
  obtain ⟨ls, cfg, _, found', declared, kept⟩ := row
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  exact framePlaceImage_of_local declared kept

/-- Ending a root without a projected name is silent on the target. The frame
invariant gives it no backing handle and no address identity. -/
theorem RegisterRenaming.endDropped {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph)) {root : PlaceId}
    (omitted : framePlaceImage certificate p.frame locals graph root = none)
    {done : MemoryRegisters language profile} (ran : ssa.regView.metaView.Ends p root done) :
    RegisterRenaming certificate ssa done q := by
  have unbacked : AList.lookup p.materialized root = none := by
    cases handle : AList.lookup p.materialized root with
    | none => rfl
    | some _ =>
      have kept := kept_key found (related.frame.materialized _ (AList.lookup_mem handle))
      rw [omitted] at kept
      cases kept
  have unaddressed : AList.lookup p.addressIds root = none := by
    cases address : AList.lookup p.addressIds root with
    | none => rfl
    | some _ =>
      have kept := kept_key found (related.frame.addresses _ (AList.lookup_mem address))
      rw [omitted] at kept
      cases kept
  have dead : done = endedRoot p root := by
    rcases ran.2 with ⟨_, rfl⟩ | ⟨_, ⟨_, _, _, rfl⟩ | ⟨_, _, _, handle, _, _, rfl⟩⟩
    · rfl
    · rfl
    · rw [unbacked] at handle
      cases handle
  subst dead
  obtain ⟨ls, cfg, block, found', blockFound, frame⟩ := related.frame.image
  change AList.lookup ssa.functions p.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩,
      fun row member => related.frame.addresses row (AList.mem_of_mem_erase root member),
      fun row member => related.frame.materialized row (AList.mem_of_mem_erase root member)⟩,
    related.callers, related.bytes, ?_, related.nextAddressId, related.effects, related.exhausted⟩
  · rw [frame]
    simp only [frameImage, endedRoot, projectRows_erase _ _ omitted, projectValues_erase _ _ omitted,
      projectRows_filter_removed _ _ omitted]
  · change q.ownership = (endedRoot p root).ownership
    simp only [endedRoot, unaddressed, related.ownership]

/-- Ending one live key. A projected key ends on the target with the same
released storage. An omitted key ends silently. -/
private theorem RegisterRenaming.endOne {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {locals graph} (found : AList.lookup ssa.functions p.frame = some (locals, graph))
    {root root' : PlaceId} (maps : framePlaceImage certificate p.frame locals graph root = some root')
    {done : MemoryRegisters language profile} (ran : ssa.regView.metaView.Ends p root done) :
    ∃ done', (erase certificate ssa).regView.metaView.Ends q root' done' ∧
      RegisterRenaming certificate ssa done done' := by
  rcases ran.2 with ⟨virtual, _⟩ | ⟨materialized, _⟩
  · obtain ⟨ty, reg, defined, rfl⟩ := virtual_register_def found virtual
    have kept : reg.id ∉ erasedRegisters certificate p.frame := fun erased => by
      have bound : ¬ graphBase locals graph + reg.id < graphBase locals graph := by omega
      simp [framePlaceImage, placeImage, BIR.register, bound, List.contains_eq_mem, erased] at maps
    have renames := placeImage_of_register certificate p.frame (graphBase locals graph)
      (graphBase (locals.filter (fun row => !(erasedRoots certificate p.frame).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate p.frame)}) reg kept
    change framePlaceImage certificate p.frame locals graph _ = _ at renames
    rw [renames] at maps
    cases Option.some.inj maps
    exact (related.endRegister valid formed found defined kept).1 _ ran
  · obtain ⟨ty, declared⟩ := materialized_lookup_local found materialized
    have kept : root ∉ erasedRoots certificate p.frame := fun erased => by
      have below := local_lt_graphBase (g := graph) (AList.lookup_mem declared)
      simp [framePlaceImage, placeImage, below, erased] at maps
    rw [framePlaceImage_of_local declared kept] at maps
    cases Option.some.inj maps
    exact (related.endMaterialized formed found declared kept).1 _ ran

/-- Releasing a frame's keys in order transports to releasing the projected
keys in the same order. Every step relates the two frames. -/
theorem RegisterRenaming.endLocals {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    (roots : List PlaceId) {p q : MemoryRegisters language profile} (atFunction : p.frame = fn)
    (related : RegisterRenaming certificate ssa p q) {done : MemoryRegisters language profile}
    (ran : ssa.regView.metaView.EndLocals roots p done) :
    ∃ done', (erase certificate ssa).regView.metaView.EndLocals
        (roots.filterMap (framePlaceImage certificate fn locals graph)) q done' ∧
      RegisterRenaming certificate ssa done done' := by
  induction roots generalizing p q with
  | nil =>
    cases ran
    exact ⟨q, .nil q, related⟩
  | cons root rest ih =>
    cases ran with
    | cons step tail =>
      have sameFrame := step.frame.1.trans atFunction
      have foundHere : AList.lookup ssa.functions p.frame = some (locals, graph) := atFunction ▸ found
      cases maps : framePlaceImage certificate fn locals graph root with
      | none =>
        have dropped := related.endDropped foundHere (atFunction ▸ maps) step
        obtain ⟨done', ran', final⟩ := ih sameFrame dropped tail
        exact ⟨done', by simpa only [List.filterMap_cons, maps] using ran', final⟩
      | some root' =>
        obtain ⟨ended', step', image⟩ := related.endOne valid formed foundHere (atFunction ▸ maps) step
        obtain ⟨done', ran', final⟩ := ih sameFrame image tail
        refine ⟨done', ?_, final⟩
        simp only [List.filterMap_cons, maps]
        exact .cons step' ran'

/-- The release list of a return is the frame's live list on each side. -/
theorem RegisterRenaming.endLive {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    {done : MemoryRegisters language profile} (ran : ssa.regView.metaView.EndLocals p.live p done) :
    ∃ done', (erase certificate ssa).regView.metaView.EndLocals q.live q done' ∧
      RegisterRenaming certificate ssa done done' := by
  obtain ⟨locals, graph, block, found, _, frame⟩ := related.frame.image
  have live : q.live = p.live.filterMap (framePlaceImage certificate p.frame locals graph) := by
    simpa only [frameImage] using congrArg MemoryFrame.live frame
  rw [live]
  exact related.endLocals valid formed found p.live rfl ran

/-- Zero-sized declarations stay unbacked on the target. Every target handle
is the handle of the same retained local, which has the same layout. -/
theorem RegisterRenaming.zeroUnbacked {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} (related : RegisterRenaming certificate ssa p q)
    (unbacked : ssa.regView.metaView.ZeroUnbacked p) :
    (erase certificate ssa).regView.metaView.ZeroUnbacked q := by
  obtain ⟨locals, graph, block, found, _, frame⟩ := related.frame.image
  have fn : q.frame = p.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame frame
  have handles : q.materialized = projectRows (framePlaceImage certificate p.frame locals graph) p.materialized := by
    simpa only [frameImage] using congrArg MemoryFrame.materialized frame
  intro place layout shaped empty
  cases handle : AList.lookup q.materialized place with
  | none => rfl
  | some range =>
    exfalso
    have member := AList.lookup_mem handle
    rw [handles] at member
    obtain ⟨⟨key, range'⟩, origin, mapped⟩ := List.mem_filterMap.mp member
    have kept := kept_key found (related.frame.materialized _ origin)
    change ((framePlaceImage certificate p.frame locals graph key).map fun name => (name, range')) =
      some (place, range) at mapped
    rw [kept] at mapped
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj mapped)
    obtain ⟨_, _, _, _, _, keptRoot⟩ := related.frame.materialized _ origin
    rw [fn, erase_layoutAt_kept certificate ssa p.frame key keptRoot] at shaped
    obtain ⟨_, present⟩ := AList.lookup_isSome_of_mem origin
    rw [unbacked key layout shaped empty] at present
    cases present

private theorem option_toList_map {A B : Type} (f : A → B) (o : Option A) :
    (o.map f).toList = o.toList.map f := by
  cases o <;> rfl

private theorem CallerRenaming.uncons {α β : Type} {related : α → β → Prop} {s : α} {ss : List α}
    {ts : List β} (stack : CallerRenaming related (s :: ss) ts) :
    ∃ t ts', ts = t :: ts' ∧ CallerRenaming related (s :: ss) (t :: ts') := by
  cases stack with
  | cons head tail => exact ⟨_, _, rfl, .cons head tail⟩

private theorem CallerRenaming.unconsRight {α β : Type} {related : α → β → Prop} {ss : List α}
    {t : β} {ts : List β} (stack : CallerRenaming related ss (t :: ts)) :
    ∃ s ss', ss = s :: ss' ∧ CallerRenaming related (s :: ss') (t :: ts) := by
  cases stack with
  | cons head tail => exact ⟨_, _, rfl, .cons head tail⟩

/-- A nested return reads the same value, releases the related frames, restores
the related caller and places the value at its saved destination. Backward, any
source return supplies the release run. Zero-sized locals are unbacked, so
`EndLocals` has one outcome and the target run is the transported one. -/
theorem RegisterRenaming.returnOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {operand : Option (Sigma (SSARead language.operands.Ty lang.literal))}
    (ending : block.ending = .ret operand) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let value := operand.map (BIR.operand (graphBase locals graph))
    let value' := operand.map (BIR.operand (graphBase projectedLocals projected))
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ after, old.Return value source after exhausting →
      ∃ after', new.Return value' target after' exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', new.Return value' target after' exhausting → old.ZeroUnbacked source →
      ∀ any anyMode, old.Return value source any anyMode →
      ∃ after, old.Return value source after exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  have declared : ∀ arg ∈ operand.toList, ∀ reg, arg.2 = .value reg →
      ⟨arg.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame := by
    rintro ⟨ty, read⟩ member reg eq
    change read = .value reg at eq
    rw [eq] at member
    apply retained_terminator_use valid formed found (List.mem_of_find?_eq_some blockFound)
    cases operand with
    | none => cases member
    | some arg =>
      simp only [Option.toList, List.mem_singleton] at member
      subst member
      simp [ending, RegTerminator.ofSSA, RegTerminator.regUses, RegTerminator.reads]
  intro projected projectedLocals value value' old new
  have valueList : value.toList = operand.toList.map (BIR.operand (graphBase locals graph)) :=
    option_toList_map _ _
  have valueList' : value'.toList = operand.toList.map (BIR.operand (graphBase projectedLocals projected)) :=
    option_toList_map _ _
  have types : value'.toList.map Sigma.fst = value.toList.map Sigma.fst := by
    rw [valueList, valueList', List.map_map, List.map_map]
    rfl
  have reads := related.readSSAOperands valid formed found operand.toList declared
  have place {c c' : MemoryContinuation language.operands.Ty language.operands.Val}
      {rest rest' : List (MemoryContinuation language.operands.Ty language.operands.Val)}
      (stack : CallerRenaming (ContinuationRenaming certificate ssa) (c :: rest) (c' :: rest'))
      {ended ended' : MemoryRegisters language profile}
      (endedImage : RegisterRenaming certificate ssa ended ended') (values : List language.operands.Val) :
      let restored : MemoryRegisters language profile :=
        { toMemoryFrame := c.caller, bytes := ended.bytes, callers := rest, effects := ended.effects,
          ownership := ended.ownership, nextAddressId := ended.nextAddressId }
      let restored' : MemoryRegisters language profile :=
        { toMemoryFrame := c'.caller, bytes := ended'.bytes, callers := rest', effects := ended'.effects,
          ownership := ended'.ownership, nextAddressId := ended'.nextAddressId }
      (∀ after, old.ParamOutcome c.destination.toList values restored after exhausting →
        ∃ after', new.ParamOutcome c'.destination.toList values restored' after' exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
      (∀ after', new.ParamOutcome c'.destination.toList values restored' after' exhausting →
        ∃ after, old.ParamOutcome c.destination.toList values restored after exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
      c'.destination.toList.map Sigma.fst = c.destination.toList.map Sigma.fst := by
    intro restored restored'
    obtain ⟨destinations, restoredImage⟩ := stack.returnCheckpoint endedImage
    obtain ⟨cl, cg, _, callerFound, _, _⟩ := restoredImage.frame.image
    obtain ⟨dest, kept, srcEq, dstEq⟩ := destinations cl cg callerFound
    obtain ⟨forward, backward⟩ := restoredImage.destOutcome valid formed callerFound dest.toList kept values exhausting
    rw [srcEq, dstEq]
    refine ⟨forward, backward, ?_⟩
    simp only [destParamsAt_eq, List.map_map]
    rfl
  constructor
  · rintro after ⟨c, rest, values, afterRead, ended, callers, read, ends, typed, placed⟩
    have stack := related.callers
    rw [callers] at stack
    obtain ⟨c', rest', callers', stack'⟩ := CallerRenaming.uncons stack
    rw [callers'] at stack
    rw [valueList] at read
    obtain ⟨afterRead', read', readImage⟩ := reads.forward read
    obtain ⟨ended', ends', endedImage⟩ := readImage.endLive valid formed ends
    obtain ⟨forward, -, sameTypes⟩ := place stack endedImage values
    obtain ⟨after', placed', afterImage⟩ := forward after placed
    refine ⟨after', ⟨c', rest', values, afterRead', ended', callers', ?_, ends', ?_, placed'⟩, afterImage⟩
    · rw [valueList']
      exact read'
    · rw [types, typed, sameTypes]
  · rintro after' ⟨c', rest', values, afterRead', ended', callers', read', ends', _, placed'⟩
      unbacked any anyMode ⟨c, rest, values₀, afterRead₀, ended, callers, read₀, ends, typed, _⟩
    have stack := related.callers
    rw [callers, callers'] at stack
    rw [valueList'] at read'
    obtain ⟨afterRead, read, readImage⟩ := reads.backward read'
    rw [valueList] at read₀
    rw [read₀] at read
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
    obtain ⟨ended'', ends'', endedImage⟩ := readImage.endLive valid formed ends
    have readFrame := Memory.readOperands_frame read₀
    have unbackedRead : old.ZeroUnbacked afterRead₀ := by
      intro root layout shaped empty
      rw [readFrame.materialized]
      exact unbacked root layout (readFrame.frame ▸ shaped) empty
    obtain rfl := Memory.EndLocals.unique (readImage.zeroUnbacked unbackedRead) ends' ends''
    obtain ⟨-, backward, -⟩ := place stack endedImage values₀
    obtain ⟨after, placed, afterImage⟩ := backward after' placed'
    refine ⟨after, ⟨c, rest, values₀, afterRead₀, ended, callers, ?_, ends, typed, placed⟩, afterImage⟩
    rw [valueList]
    exact read₀

/-- A retained return transports through the actual register-view step,
including exhaustion. A target return has a caller, so the source state has
none of the hosted results and source safety gives it a step, which is a
return by its fetch. Reachability makes zero-sized locals unbacked. -/
theorem RegisterRenaming.retainedReturnStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa source)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    (atEnd : source.instruction = block.body.length)
    {operand : Option (Sigma (SSARead language.operands.Ty lang.literal))}
    (ending : block.ending = .ret operand) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let value := operand.map (BIR.operand (graphBase locals graph))
  let value' := operand.map (BIR.operand (graphBase projectedLocals projected))
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  have lower (base : Nat) : lowerSSATerm base block.ending = .ret (operand.map (BIR.operand base)) := by
    simp [ending, lowerSSATerm]
  have oldFetch (mode : Bool) (after : MemoryRegisters language profile) :
      ssa.regView.StepOutcome source after mode ↔ old.Return value source after mode := by
    obtain ⟨fetched, _⟩ := related.terminatorFetch found blockFound atEnd mode
    have this := fetched after
    rw [lower] at this
    exact this
  have newFetch (mode : Bool) (after' : MemoryRegisters language profile) :
      (erase certificate ssa).regView.StepOutcome target after' mode ↔ new.Return value' target after' mode := by
    obtain ⟨_, fetched⟩ := related.terminatorFetch found blockFound atEnd mode
    have this := fetched after'
    rw [lower] at this
    exact this
  have unbacked : old.ZeroUnbacked source :=
    Concrete.Memory.SSARenaming.FrameResident.zeroUnbacked
      (Concrete.Memory.register_reachable_residentHandles (rv := ssa.regView)
        (show registerExecution.finite ssa.regView source from reached)).active
  cases running : source.resourceExhausted with
  | true =>
    have running' := related.exhausted.trans running
    exact ⟨fun _ step => by simp [RegView.Step, running] at step,
      fun _ step => by simp [RegView.Step, running'] at step⟩
  | false =>
  have progress {after' : MemoryRegisters language profile} {mode : Bool}
      (ran' : new.Return value' target after' mode) :
      ∃ any anyMode, old.Return value source any anyMode := by
    obtain ⟨_, _, _, _, _, callers', _⟩ := ran'
    have stack := related.callers
    rw [callers'] at stack
    obtain ⟨_, _, callers, _⟩ := CallerRenaming.unconsRight stack
    obtain ⟨body, header⟩ := registerView_block_lookup found blockFound
    have clearPC : source.instruction = (block.body.map (decodeRegOp (graphBase locals graph))).length := by
      simp [atEnd]
    have decodedRet : (decodedHeader (graphBase locals graph) block).ending = .ret value := by
      simp [decodedHeader, ending, lowerSSATerm, value]
    have noResult : ssa.regView.hostedResult source = none := by
      cases operand <;>
        simp [RegView.hostedResult, RegView.terminalObservation, running, body, header, clearPC,
          decodedRet, callers, hostedOf, value]
    have moves : ∃ next, (SSA.Execution (language := language)).step ssa source next := by
      apply Classical.byContradiction
      intro noStep
      apply safe source
      refine ⟨reached, fun next step => noStep ⟨next, step⟩, ?_⟩
      intro obs got
      change ssa.regView.hostedResult source = some obs at got
      rw [noResult] at got
      cases got
    obtain ⟨next, step⟩ := moves
    have executed : ssa.regView.Step source next := step.2.1
    unfold RegView.Step at executed
    rw [running] at executed
    cases stopped : next.resourceExhausted <;>
      simp only [stopped, Bool.false_eq_true, ↓reduceIte] at executed
    · exact ⟨next, false, (oldFetch false next).mp executed⟩
    · obtain ⟨_, partialState, ran⟩ := executed
      exact ⟨partialState, true, (oldFetch true partialState).mp ran⟩
  apply related.step_of_outcomes
  · obtain ⟨forward, backward⟩ := related.returnOutcome valid formed found blockFound ending false
    refine ⟨fun after ran => ?_, fun after' ran' => ?_⟩
    · obtain ⟨after', ran', image⟩ := forward after ((oldFetch false after).mp ran)
      exact ⟨after', (newFetch false after').mpr ran', image rfl⟩
    · have returned := (newFetch false after').mp ran'
      obtain ⟨any, anyMode, prior⟩ := progress returned
      obtain ⟨after, ran, image⟩ := backward after' returned unbacked any anyMode prior
      exact ⟨after, (oldFetch false after).mpr ran, image rfl⟩
  · obtain ⟨forward, backward⟩ := related.returnOutcome valid formed found blockFound ending true
    constructor
    · rintro ⟨partialState', ran'⟩
      have returned := (newFetch true partialState').mp ran'
      obtain ⟨any, anyMode, prior⟩ := progress returned
      obtain ⟨partialState, ran, _⟩ := backward partialState' returned unbacked any anyMode prior
      exact ⟨partialState, (oldFetch true partialState).mpr ran⟩
    · rintro ⟨partialState, ran⟩
      obtain ⟨partialState', ran', _⟩ := forward partialState ((oldFetch true partialState).mp ran)
      exact ⟨partialState', (newFetch true partialState').mpr ran'⟩

end Concrete.SSA.ZSTErasure
