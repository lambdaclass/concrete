import Concrete.SSA.ZSTErasure.Projection
import Concrete.SSA.ZSTErasure.ErasedSteps
import Concrete.Memory.SSARenamingPlacement

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem lookup_mapOnKeys {K A B : Type} [DecidableEq K] (xs : AList K A)
    (f : K → A → B) (key : K) :
    AList.lookup (List.map (fun row => (row.1, f row.1 row.2)) xs) key =
      (AList.lookup xs key).map (f key) := by
  induction xs with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨k, a⟩ := row
    simp only [List.map_cons, AList.lookup]
    split
    · rename_i same
      subst k
      rfl
    · exact ih

private theorem lookup_filterOnKeys {K A : Type} [DecidableEq K] (xs : AList K A)
    (kept : K → Bool) (key : K) (keep : kept key = true) :
    AList.lookup (xs.filter fun row => kept row.1) key = AList.lookup xs key := by
  induction xs with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨k, a⟩ := row
    by_cases equal : k = key
    · subst k
      simp [keep, AList.lookup]
    · cases test : kept k <;> simp [AList.lookup, equal, test, ih]

/-- The projected view retains every layout used by a kept materialized root. -/
theorem erase_layoutAt_kept (certificate : List ZSTComponent) (ssa : SSA lang profile)
    (fn : FnId) (root : PlaceId) (kept : root ∉ erasedRoots certificate fn) :
    (erase certificate ssa).regView.metaView.layoutAt fn root =
      ssa.regView.metaView.layoutAt fn root := by
  let project (owner : FnId) (layouts : AList PlaceId Layout) :=
    layouts.filter fun entry => !(erasedRoots certificate owner).contains entry.1
  change (AList.lookup (List.map (fun row => (row.1, project row.1 row.2)) ssa.layouts) fn).bind
      (AList.lookup · root) =
    (AList.lookup ssa.layouts fn).bind (AList.lookup · root)
  rw [lookup_mapOnKeys ssa.layouts project fn]
  cases found : AList.lookup ssa.layouts fn with
  | none => rfl
  | some layouts =>
    simpa only [Option.map_some, Option.bind_some] using
      lookup_filterOnKeys layouts (fun key => !(erasedRoots certificate fn).contains key) root (by
        simpa [List.contains_eq_mem] using kept)

/-- Lookup of a stored function follows the deterministic projection of that same function. -/
theorem erase_function_lookup {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    AList.lookup (erase certificate ssa).functions fn = some
      (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1),
        {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}) := by
  let project (owner : FnId) (row : LocalTypes language.operands.Ty × SSAGraph lang) :=
    (row.1.filter fun item => !(erasedRoots certificate owner).contains item.1,
      {row.2 with blocks := row.2.blocks.map (eraseBlock certificate owner)})
  change AList.lookup (List.map (fun row => (row.1, project row.1 row.2)) ssa.functions) fn = _
  rw [lookup_mapOnKeys ssa.functions project fn, found]
  rfl

/-- The original materialized root keeps its nominal type and class in the projected frame. -/
theorem erase_keptLocal_metadata {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {fn : FnId} {locals graph} (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate fn) :
    (erase certificate ssa).regView.metaView.rootType fn root = some ty ∧
      (erase certificate ssa).regView.metaView.classAt fn root = some .materialized := by
  have located := erase_function_lookup (certificate := certificate) functionFound
  let retain (r : PlaceId) := !(erasedRoots certificate fn).contains r
  have keep : retain root = true := by simpa [retain, List.contains_eq_mem] using kept
  have target : AList.lookup (locals.filter (fun row => retain row.1)) root = some ty :=
    (lookup_filterOnKeys locals retain root keep).trans declared
  exact ⟨Concrete.Memory.SSARenaming.registerType_of_local located target,
    Concrete.Memory.SSARenaming.registerClass_of_local located target⟩

/-- The added writable register keys on either side cannot affect a retained
local's mutability. The erasure's mutable-root table also keeps that local. -/
theorem erase_keptLocal_mutable {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {root : PlaceId} {ty : language.operands.Ty} (declared : AList.lookup locals root = some ty)
    (kept : root ∉ erasedRoots certificate fn) :
    (((erase certificate ssa).regView.metaView.mutableLocals.lookup fn).getD []).contains root =
      ((ssa.regView.metaView.mutableLocals.lookup fn).getD []).contains root := by
  have unique := formed.formed.functionsNodup
  have projectedUnique : (List.map Prod.fst (erase certificate ssa).functions).Nodup := by
    simpa [erase, List.map_map, Function.comp_def] using unique
  let retain (owner : FnId) (key : PlaceId) := !(erasedRoots certificate owner).contains key
  have keep : retain fn root = true := by simpa [retain, List.contains_eq_mem] using kept
  have target : AList.lookup (locals.filter (fun row => retain fn row.1)) root = some ty :=
    (lookup_filterOnKeys locals (retain fn) root keep).trans declared
  rw [Concrete.Memory.SSARenaming.registerMutable_of_local projectedUnique
      (erase_function_lookup functionFound) target,
    Concrete.Memory.SSARenaming.registerMutable_of_local unique functionFound declared]
  change ((AList.lookup (List.map (fun row => (row.1, row.2.filter (retain row.1)))
    ssa.mutableLocals) fn).getD []).contains root = _
  rw [lookup_mapOnKeys ssa.mutableLocals (fun owner roots => roots.filter (retain owner)) fn]
  cases AList.lookup ssa.mutableLocals fn <;> simp [keep]

/-- Filtering the body keeps a retained register definition with its original type.
The decoded register root changes by the difference between the two frame bases. -/
theorem erase_keptRegister_class
    {certificate : List ZSTComponent} {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body) (retained : owner certificate fn op = none)
    {ty : language.operands.Ty} {reg : SSAValue _ ty} (defined : ⟨ty, reg⟩ ∈ opDefs op) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
    let base := graphBase projectedLocals projected
    (erase certificate ssa).regView.metaView.classAt fn (BIR.register base reg).logical.root =
      some .virtual := by
  apply Concrete.Memory.SSARenaming.registerClass_of_def (erase_function_lookup functionFound)
  unfold graphDefs
  apply List.mem_flatMap.mpr
  refine ⟨eraseBlock certificate fn block, ?_, ?_⟩
  · simpa only [Array.toList_map] using List.mem_map_of_mem blockFound
  · apply List.mem_append_right
    exact List.mem_flatMap.mpr ⟨op, List.mem_filter.mpr ⟨opFound, by simp [retained]⟩, defined⟩

/-- A retained instruction cannot read, write, or address the root of an erased component. -/
theorem keptOperation_root_kept {certificate : List ZSTComponent} {fn : FnId} {op : SSAOp lang}
    (retained : owner certificate fn op = none) {root : PlaceId} (referenced : root ∈ op.placeRoots) :
    root ∉ erasedRoots certificate fn := by
  intro erased
  obtain ⟨component, included, member⟩ := List.mem_flatMap.mp erased
  obtain ⟨certified, frame⟩ := List.mem_filter.mp included
  have mentions : op.mentionsZST component = true := by
    unfold SSAOp.mentionsZST
    exact Bool.or_eq_true_iff.mpr (.inl (List.any_eq_true.mpr
      ⟨root, referenced, List.contains_iff_mem.mpr member⟩))
  exact List.find?_eq_none.mp retained component certified (Bool.and_eq_true_iff.mpr ⟨frame, mentions⟩)


private theorem lookup_block_rows {A B : Type} (rows : List A) (keyOf : A → BlockId)
    (bodyOf : A → B) (id : BlockId) :
    AList.lookup (rows.map (fun b => (keyOf b, bodyOf b))) id =
      (rows.find? fun b => keyOf b == id).map bodyOf := by
  induction rows with
  | nil => rfl
  | cons row rest ih =>
    by_cases same : keyOf row = id <;> simp [AList.lookup, same, ih]

private def decodeHeader (base : Nat) (block : SSABlock lang) : MemoryBlock lang :=
  ⟨block.id, block.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
    lowerSSATerm base block.ending, block.boundaryOrigins⟩

/-- A stored SSA block determines both metadata fetch and instruction fetch in the register view. -/
theorem registerView_block_lookup {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    {locals graph} (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block) :
    let base := graphBase locals graph
    ssa.regView.bodyAt q.frame q.block = some (block.body.map (decodeRegOp base)) ∧
      ssa.regView.metaView.blockAt q = some (decodeHeader base block) := by
  constructor
  · simp only [RegView.bodyAt, SSA.regView, registerView, List.map_map, Function.comp_def]
    change ((AList.lookup (AList.map (fun (ls, g) =>
      g.blocks.toList.map fun b => (b.id, b.body.map (decodeRegOp (graphBase ls g))))
      ssa.functions) q.frame).bind fun blocks => AList.lookup blocks q.block) = _
    rw [AList.lookup_map, functionFound]
    change AList.lookup _ q.block = _
    rw [lookup_block_rows, blockFound]
    rfl
  · simp only [Memory.blockAt, Memory.graphAt, SSA.regView, registerView, List.map_map, Function.comp_def]
    change ((AList.lookup (AList.map (fun (ls, g) =>
      (ls ++ registerDecls (graphBase ls g) g,
        (⟨g.entry, g.blocks.map (decodeHeader (graphBase ls g))⟩ : MemoryGraph lang))) ssa.functions)
      q.frame).map Prod.snd).bind (fun g => g.blocks.find? (·.id == q.block)) = _
    rw [AList.lookup_map, functionFound]
    change (graph.blocks.map (decodeHeader (graphBase locals graph))).find? (·.id == q.block) = _
    rw [← Array.find?_toList, Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == q.block)).map
      (decodeHeader (graphBase locals graph)) = _
    rw [blockFound]
    rfl

private theorem registerView_hostedTrap {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    {locals graph} (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    (atEnd : q.instruction = block.body.length) {kind : TrapKind} {origin : Origin}
    (ending : block.ending = .trap kind origin) :
    ssa.regView.hostedResult q =
      if q.resourceExhausted then some .resourceExhausted else
        hostedOf ssa.project
          (do
            let .trapped kind _ ← language.hostedResult (.trapped kind origin.operation) | none
            pure (.trapped ConcreteSpec.Transition.trapStatus kind origin.lexical
              (trapDiagnostic ssa.project kind origin.operation origin.lexical)))
          (some origin) := by
  obtain ⟨body, header⟩ := registerView_block_lookup functionFound blockFound
  have fetch : (block.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
    simp [atEnd]
  have decodedTrap : (decodeHeader (graphBase locals graph) block).ending = .trap kind origin := by
    simp [decodeHeader, ending, lowerSSATerm]
  cases stopped : q.resourceExhausted with
  | true =>
    have observed : ssa.regView.terminalObservation q = some .resourceExhausted := by
      simp [RegView.terminalObservation, stopped]
    rw [RegView.hostedResult, observed]
    rfl
  | false =>
    have originAt : ssa.regView.trapOrigin q = some origin := by
      simp only [RegView.trapOrigin, body, header, fetch, decodedTrap, Bind.bind,
        Option.bind]
    have observed : ssa.regView.terminalObservation q = (do
        let .trapped kind _ ← language.hostedResult (.trapped kind origin.operation) | none
        pure (.trapped ConcreteSpec.Transition.trapStatus kind origin.lexical
          (trapDiagnostic ssa.project kind origin.operation origin.lexical))) := by
      rw [atEnd] at fetch
      simp only [RegView.terminalObservation, stopped, Bool.false_eq_true, ↓reduceIte,
        body, header, fetch, decodedTrap, Bind.bind, Option.bind, List.length_map,
        atEnd, bne_self_eq_false]
      rfl
    rw [RegView.hostedResult, observed, originAt]
    rfl

/-- At a trap terminator the projected register machine keeps the exact hosted result
and origin, including the case where execution exhausted resources before observing it. -/
theorem erase_trapTerminator {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {p q : MemoryRegisters language profile} {locals graph}
    (functionFound : AList.lookup ssa.functions p.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == p.block) = some block)
    (atEnd : p.instruction = block.body.length) {kind : TrapKind} {origin : Origin}
    (ending : block.ending = .trap kind origin)
    (frame : q.frame = p.frame) (blockEq : q.block = p.block)
    (pc : q.instruction = projectedPC (fun op => (owner certificate p.frame op).isNone)
      block.body p.instruction)
    (exhausted : q.resourceExhausted = p.resourceExhausted) :
    (erase certificate ssa).regView.hostedResult q = ssa.regView.hostedResult p := by
  have projectedFn := erase_function_lookup (certificate := certificate) functionFound
  rw [← frame] at projectedFn
  have projectedBlock : ((graph.blocks.map (eraseBlock certificate q.frame)).toList.find?
      (·.id == q.block)) = some (eraseBlock certificate q.frame block) := by
    rw [Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == q.block)).map (eraseBlock certificate q.frame) = _
    rw [blockEq, blockFound]
    rfl
  have projectedEnd : q.instruction = (eraseBlock certificate q.frame block).body.length := by
    rw [pc, atEnd, projectedPC_end, frame]
    rfl
  have projectedTrap : (eraseBlock certificate q.frame block).ending = .trap kind origin := ending
  rw [registerView_hostedTrap projectedFn projectedBlock projectedEnd projectedTrap,
    registerView_hostedTrap functionFound blockFound atEnd ending, exhausted]
  rfl


/-- Safety supplies a whole source step at an erased instruction. Its actual fetch
cannot terminate with an instruction trap by the producer's certificate. -/
theorem source_step_at_erased_fetch {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {op : SSAOp lang} (fetched : block.body[q.instruction]? = some op)
    {component : ZSTComponent} (removed : owner certificate q.frame op = some component) :
    ∃ next, (SSA.Execution (language := language)).step ssa q next ∧
      ssa.regView.opStep q next (decodeRegOp (graphBase locals graph) op) false := by
  obtain ⟨body, header⟩ := registerView_block_lookup functionFound blockFound
  have decoded : (block.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? =
      some (decodeRegOp (graphBase locals graph) op) := by simp [fetched]
  have doesNotTrap := erasedOperation_noTrap valid functionFound (List.mem_of_find?_eq_some blockFound)
    (List.mem_of_getElem? fetched) removed q
  have noResult : ssa.regView.hostedResult q = none := by
    simp [RegView.hostedResult, RegView.terminalObservation, running, body, header,
      decoded, doesNotTrap, hostedOf]
  have progresses : ∃ next, (SSA.Execution (language := language)).step ssa q next := by
    apply Classical.byContradiction
    intro noStep
    apply safe q
    refine ⟨reached, fun next step => noStep ⟨next, step⟩, ?_⟩
    intro obs got
    change ssa.regView.hostedResult q = some obs at got
    rw [noResult] at got
    cases got
  have actualStep {next : MemoryRegisters language profile} {exhausting : Bool}
      (ran : ssa.regView.StepOutcome q next exhausting) :
      ssa.regView.opStep q next (decodeRegOp (graphBase locals graph) op) exhausting := by
    obtain ⟨actual, _, looked, _, step⟩ := ran
    rw [body] at looked
    cases Option.some.inj looked
    rw [decoded] at step
    exact step
  obtain ⟨next, step⟩ := progresses
  have executed : ssa.regView.Step q next := step.2.1
  unfold RegView.Step at executed
  rw [running] at executed
  cases stopped : next.resourceExhausted with
  | false =>
    simp only [stopped, Bool.false_eq_true, ↓reduceIte] at executed
    exact ⟨next, step, actualStep executed⟩
  | true =>
    simp only [stopped, Bool.false_eq_true, ↓reduceIte] at executed
    obtain ⟨_, witness, ran⟩ := executed
    exact (erasedOperation_noExhaust valid functionFound (List.mem_of_find?_eq_some blockFound)
      (List.mem_of_getElem? fetched) removed (actualStep ran)).elim


/-- Invert the decoded body lookup to the original stored SSA block and its exact frame base. -/
theorem registerView_body_inv {ssa : SSA lang profile} {fn : FnId} {id : BlockId}
    {body : List (MemoryViewOp lang)} (found : ssa.regView.bodyAt fn id = some body) :
    ∃ locals graph block,
      AList.lookup ssa.functions fn = some (locals, graph) ∧
      graph.blocks.toList.find? (·.id == id) = some block ∧
      body = block.body.map (decodeRegOp (graphBase locals graph)) := by
  simp only [RegView.bodyAt, SSA.regView, registerView, List.map_map, Function.comp_def] at found
  change ((AList.lookup (AList.map (fun (ls, g) =>
    g.blocks.toList.map fun b => (b.id, b.body.map (decodeRegOp (graphBase ls g))))
    ssa.functions) fn).bind fun blocks => AList.lookup blocks id) = some body at found
  rw [AList.lookup_map] at found
  cases functionFound : AList.lookup ssa.functions fn with
  | none => simp [functionFound] at found
  | some entry =>
    rcases entry with ⟨locals, graph⟩
    simp only [functionFound, Option.map_some, Option.bind_some] at found
    rw [lookup_block_rows] at found
    obtain ⟨block, blockFound, decoded⟩ := Option.map_eq_some_iff.mp found
    exact ⟨locals, graph, block, rfl, blockFound, decoded.symm⟩

/-- At a safe top-level return the source itself supplies the actual operand
read and authorizes ending every live local after that read. -/
theorem source_return_of_safe {ssa : SSA lang profile} {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) (top : q.callers = [])
    {locals graph} (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    (atEnd : q.instruction = block.body.length)
    {operand : Sigma (SSARead language.operands.Ty lang.literal)}
    (ending : block.ending = .ret (some operand)) :
    ∃ value afterRead code, q.frame = ssa.entry ∧
      ssa.regView.metaView.readValue q (BIR.registerRead (graphBase locals graph) operand.2) = some (value, afterRead) ∧
      afterRead.live.all (ssa.regView.metaView.canEnd afterRead) = true ∧
      language.hostedResult (.returned value) = some (.returned code) ∧
      ssa.regView.hostedResult q = some (.returned (UInt8.ofNat code.val) ByteArray.empty) := by
  obtain ⟨body, header⟩ := registerView_block_lookup functionFound blockFound
  have fetch : (block.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
    simp [atEnd]
  have decodedRet : (decodeHeader (graphBase locals graph) block).ending =
      .ret (some (BIR.operand (graphBase locals graph) operand)) := by
    simp [decodeHeader, ending, lowerSSATerm]
  have noOutcome {next : MemoryRegisters language profile} {exhausting : Bool} :
      ¬ ssa.regView.StepOutcome q next exhausting := by
    intro ran
    obtain ⟨decoded, blockMeta, row, blockRow, step⟩ := ran
    rw [body] at row
    rw [header] at blockRow
    cases Option.some.inj row
    cases Option.some.inj blockRow
    rw [fetch] at step
    have control := step.2
    rw [decodedRet] at control
    obtain ⟨_, _, _, _, _, callerPresent, _⟩ := control
    rw [top] at callerPresent
    cases callerPresent
  have noStep (next : MemoryRegisters language profile) :
      ¬ (SSA.Execution (language := language)).step ssa q next := by
    intro ran
    have step : ssa.regView.Step q next := ran.2.1
    unfold RegView.Step at step
    rw [running] at step
    cases stopped : next.resourceExhausted <;>
      simp only [stopped, Bool.false_eq_true, ↓reduceIte] at step
    · exact noOutcome step
    · obtain ⟨_, _, actual⟩ := step
      exact noOutcome actual
  have resultExists : ∃ obs, ssa.regView.hostedResult q = some obs := by
    apply Classical.byContradiction
    intro noResult
    exact safe q ⟨reached, noStep, fun obs ran => noResult ⟨obs, ran⟩⟩
  obtain ⟨obs, appears⟩ := resultExists
  have clearPC : q.instruction = (block.body.map (decodeRegOp (graphBase locals graph))).length := by
    simp [atEnd]
  have observation := appears
  simp only [RegView.hostedResult, RegView.terminalObservation, RegView.trapOrigin, running, body, header,
    clearPC, decodedRet, top, Bool.false_eq_true, ↓reduceIte, Bind.bind, Option.bind,
    bne_self_eq_false, List.isEmpty_nil, Bool.not_true, Bool.false_or, BIR.operand] at observation
  by_cases entry : q.frame = ssa.entry
  · have entryKey : q.frame = ssa.regView.metaView.entry := entry
    simp only [entryKey, bne_self_eq_false, Bool.false_eq_true, ↓reduceIte] at observation
    cases read : ssa.regView.metaView.readValue q (BIR.registerRead (graphBase locals graph) operand.2) with
    | none => simp [read, hostedOf] at observation
    | some pair =>
      obtain ⟨value, readState⟩ := pair
      simp only [read] at observation
      cases canEnd : readState.live.all (ssa.regView.metaView.canEnd readState)
      · simp [canEnd, hostedOf] at observation
      · cases result : language.hostedResult (.returned value) with
        | none => simp [canEnd, result, hostedOf] at observation
        | some hosted =>
          cases hosted with
          | returned code =>
            have equal : some (.returned (UInt8.ofNat code.val) ByteArray.empty) = some obs := by
              simpa [canEnd, result, hostedOf] using observation
            exact ⟨value, readState, code, entry, rfl, canEnd, result, appears.trans equal.symm⟩
          | trapped => simp [canEnd, result, hostedOf] at observation
  · have entryKey : q.frame ≠ ssa.regView.metaView.entry := entry
    simp [entryKey, hostedOf] at observation

end Concrete.SSA.ZSTErasure
