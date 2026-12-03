import Concrete.Interfaces.Pipeline

/-! The memory representation used by the emitter simulation. Only located operations
enter the collapsed body. The feature scan excludes synthetic operations before emission. -/

namespace Concrete.Backend.Collapse

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

private def located : MemoryViewOp lang → Option (LocatedOp (MemoryInst lang))
  | .located origin inst => some ⟨origin, inst⟩
  | .synthetic .. => none

/-- A body edit preserves the program's tables, block keys, parameters and terminators. -/
private structure BodyEdit (lang : LoweringLanguage language.operands.Ty) (profile : Profile) where
  source : Memory lang profile
  body : FnId → MemoryBlock lang → List (LocatedOp (MemoryInst lang))

private def fillBlock (edit : BodyEdit lang profile) (fn : FnId) (block : MemoryBlock lang) :
    MemoryBlock lang :=
  { block with body := edit.body fn block }

private theorem fillBlock_ending (edit : BodyEdit lang profile) (fn) (block) :
    (fillBlock edit fn block).ending = block.ending := rfl

private def fillGraph (edit : BodyEdit lang profile) (fn : FnId) (graph : MemoryGraph lang) :
    MemoryGraph lang :=
  { graph with blocks := graph.blocks.map (fillBlock edit fn) }

private def editedMemory (edit : BodyEdit lang profile) : Memory lang profile :=
  { edit.source with functions := List.map (fun (fn, locals, graph) =>
    (fn, locals, fillGraph edit fn graph)) edit.source.functions }

private theorem lookup_fill (edit : BodyEdit lang profile) (fn : FnId) :
    AList.lookup (editedMemory edit).functions fn =
      (AList.lookup edit.source.functions fn).map
        (fun (locals, graph) => (locals, fillGraph edit fn graph)) := by
  unfold editedMemory
  dsimp only
  induction edit.source.functions with
  | nil => rfl
  | cons entry rest ih =>
    rcases entry with ⟨key, locals, graph⟩
    by_cases h : key = fn
    · subst key
      simp [AList.lookup]
    · simp [AList.lookup, h, ih]

private theorem graphAt_fill (edit : BodyEdit lang profile) (fn : FnId) :
    (editedMemory edit).graphAt fn = (edit.source.graphAt fn).map (fillGraph edit fn) := by
  unfold Memory.graphAt
  rw [lookup_fill]
  cases AList.lookup edit.source.functions fn <;> rfl

private theorem find_fill (edit : BodyEdit lang profile) (fn : FnId) (graph : MemoryGraph lang)
    (id : BlockId) :
    (fillGraph edit fn graph).blocks.find? (·.id == id) =
      (graph.blocks.find? (·.id == id)).map (fillBlock edit fn) := by
  rw [← Array.find?_toList, ← Array.find?_toList]
  simp [fillGraph, List.find?_map, Function.comp_def, fillBlock]

private theorem blockAt_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile) :
    (editedMemory edit).blockAt q = (edit.source.blockAt q).map (fillBlock edit q.frame) := by
  unfold Memory.blockAt
  rw [graphAt_fill]
  cases edit.source.graphAt q.frame with
  | none => rfl
  | some graph => exact find_fill edit q.frame graph q.block

private theorem rootType_fill (edit : BodyEdit lang profile) (fn : FnId) (place : PlaceId) :
    (editedMemory edit).rootType fn place = edit.source.rootType fn place := by
  unfold Memory.rootType
  rw [lookup_fill]
  cases AList.lookup edit.source.functions fn <;> rfl

private theorem validPlace_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) :
    (editedMemory edit).validPlace q place = edit.source.validPlace q place := by
  unfold Memory.validPlace
  rw [rootType_fill]
  rfl

private theorem loadBacking_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) (ceiling : Nat) :
    (editedMemory edit).loadBacking q place ceiling = edit.source.loadBacking q place ceiling := by
  unfold Memory.loadBacking
  rw [validPlace_fill]
  rfl

private theorem readValue_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    {ty} (read : MemoryRead _ lang.literal ty) :
    (editedMemory edit).readValue q read = edit.source.readValue q read := by
  cases read <;> simp only [Memory.readValue, Memory.loadValue, loadBacking_fill] <;> rfl

private theorem readArgs_fill (edit : BodyEdit lang profile)
    {types} (args : Args (MemoryRead _ lang.literal) types) (q : MemoryRegisters language profile) :
    (editedMemory edit).readArgs args q = edit.source.readArgs args q := by
  induction args generalizing q with
  | nil => rfl
  | cons _ _ ih => simp only [Memory.readArgs, readValue_fill, ih]

private theorem readOperands_fill (edit : BodyEdit lang profile)
    (args : List (Sigma (MemoryRead _ lang.literal))) (q : MemoryRegisters language profile) :
    (editedMemory edit).readOperands args q = edit.source.readOperands args q := by
  induction args generalizing q with
  | nil => rfl
  | cons operand rest ih =>
    cases operand
    simp only [Memory.readOperands, readValue_fill, ih]

private theorem freshLayoutsFrom_fill (edit : BodyEdit lang profile) (fn : FnId)
    (live roots : List PlaceId) :
    (editedMemory edit).freshLayoutsFrom fn live roots = edit.source.freshLayoutsFrom fn live roots := by
  induction roots generalizing live with
  | nil => rfl
  | cons root rest ih =>
    simp only [Memory.freshLayoutsFrom, ih]
    rfl

private theorem writes_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) (value next ceiling) :
    (editedMemory edit).Writes q place value next ceiling ↔ edit.source.Writes q place value next ceiling := by
  unfold Memory.Writes Memory.StoresValue
  delta Memory.loadValue Memory.writeValue Memory.mayInitialize Memory.authorizeWrite
    Memory.writeOwnerView Memory.discardRemainder
  simp only [validPlace_fill, loadBacking_fill]
  rfl

private theorem paramSpaceFits_fill (edit : BodyEdit lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty)))
    (q : MemoryRegisters language profile) (ceiling : Nat) :
    (editedMemory edit).ParamSpaceFits params q ceiling ↔ edit.source.ParamSpaceFits params q ceiling := by
  simp only [Memory.ParamSpaceFits, Memory.freshLayouts, freshLayoutsFrom_fill]

private theorem writeParams_fill (edit : BodyEdit lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (q next : MemoryRegisters language profile) (exhausting : Bool) (ceiling : Nat) :
    (editedMemory edit).WriteParams params values q next exhausting ceiling ↔
      edit.source.WriteParams params values q next exhausting ceiling := by
  constructor
  · intro h
    induction h with
    | nil => exact .nil _
    | cons begin write _ ih => exact .cons begin ((writes_fill ..).mp write) ih
    | exhausted h => exact .exhausted (fun fits => h ((paramSpaceFits_fill ..).mpr fits))
  · intro h
    induction h with
    | nil => exact .nil _
    | cons begin write _ ih => exact .cons begin ((writes_fill ..).mpr write) ih
    | exhausted h => exact .exhausted (fun fits => h ((paramSpaceFits_fill ..).mp fits))

private theorem paramOutcome_fill (edit : BodyEdit lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (editedMemory edit).ParamOutcome params values q next exhausting ↔
      edit.source.ParamOutcome params values q next exhausting := by
  have ceiling : (editedMemory edit).transferCeiling q (params.map fun p => p.2.logical.root) =
      edit.source.transferCeiling q (params.map fun p => p.2.logical.root) := by
    delta Memory.transferCeiling
    simp only [Memory.freshLayouts, freshLayoutsFrom_fill]
  delta Memory.ParamOutcome Memory.ParamsValid
  simp only [ceiling, paramSpaceFits_fill, writeParams_fill]
  rfl

private theorem canEnd_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    (place : PlaceId) :
    (editedMemory edit).canEnd q place = edit.source.canEnd q place := by
  unfold Memory.canEnd Memory.endOwnerView
  simp only [rootType_fill, loadBacking_fill]
  rfl

private theorem ends_fill (edit : BodyEdit lang profile) (q next : MemoryRegisters language profile)
    (place : PlaceId) :
    (editedMemory edit).Ends q place next ↔ edit.source.Ends q place next := by
  unfold Memory.Ends
  rw [canEnd_fill]
  rfl

private theorem endLocals_fill (edit : BodyEdit lang profile) (places : List PlaceId)
    (q next : MemoryRegisters language profile) :
    (editedMemory edit).EndLocals places q next ↔ edit.source.EndLocals places q next := by
  constructor
  · intro h
    induction h with
    | nil => exact .nil _
    | cons endOne _ ih => exact .cons ((ends_fill ..).mp endOne) ih
  · intro h
    induction h with
    | nil => exact .nil _
    | cons endOne _ ih => exact .cons ((ends_fill ..).mpr endOne) ih

private theorem transfer_fill (edit : BodyEdit lang profile)
    (edge : CFGEdge (Sigma (MemoryRead _ lang.literal)))
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (editedMemory edit).Transfer edge q next exhausting ↔ edit.source.Transfer edge q next exhausting := by
  delta Memory.Transfer
  simp only [readOperands_fill, blockAt_fill, paramOutcome_fill]
  constructor
  · rintro ⟨values, afterRead, block, read, found, typed, written⟩
    obtain ⟨original, lookup, rfl⟩ := Option.map_eq_some_iff.mp found
    exact ⟨values, afterRead, original, read, lookup, typed, written⟩
  · rintro ⟨values, afterRead, block, read, found, typed, written⟩
    exact ⟨values, afterRead, fillBlock edit q.frame block, read, by rw [found]; rfl, typed, written⟩

private theorem call_fill (edit : BodyEdit lang profile) (callee : FnId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (args : List (Sigma (MemoryRead _ lang.literal)))
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (editedMemory edit).Call callee dst args q next exhausting ↔
      edit.source.Call callee dst args q next exhausting := by
  delta Memory.Call
  simp only [readOperands_fill, graphAt_fill, paramOutcome_fill]
  constructor
  · rintro ⟨values, afterRead, graph, entry, read, found, entryFound, typed, written⟩
    obtain ⟨original, lookup, rfl⟩ := Option.map_eq_some_iff.mp found
    rw [find_fill] at entryFound
    obtain ⟨block, blockFound, rfl⟩ := Option.map_eq_some_iff.mp entryFound
    exact ⟨values, afterRead, original, block, read, lookup, blockFound, typed, written⟩
  · rintro ⟨values, afterRead, graph, entry, read, found, entryFound, typed, written⟩
    refine ⟨values, afterRead, fillGraph edit callee graph, fillBlock edit callee entry, read, ?_, ?_,
      typed, written⟩
    · rw [found]; rfl
    · rw [find_fill]
      show (graph.blocks.find? (·.id == graph.entry)).map (fillBlock edit callee) = _
      rw [entryFound]; rfl

private theorem resolveAddress_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    (logical : Bool) :
    (editedMemory edit).resolveAddress q logical = edit.source.resolveAddress q logical := by
  funext operand
  unfold Memory.resolveAddress
  dsimp only
  rw [validPlace_fill]
  rfl

private theorem beginExhausted_fill (edit : BodyEdit lang profile) (q : MemoryRegisters language profile)
    (place : PlaceId) :
    (editedMemory edit).BeginExhausted q place ↔ edit.source.BeginExhausted q place := by
  have valid : (editedMemory edit).BeginValid q place ↔ edit.source.BeginValid q place := by
    delta Memory.BeginValid Memory.transferCeiling
    simp only [Memory.freshLayouts, freshLayoutsFrom_fill]
    rfl
  exact ⟨fun h => ⟨valid.mp h.valid, h.unavailable⟩, fun h => ⟨valid.mpr h.valid, h.unavailable⟩⟩

private theorem instruction_fill (edit : BodyEdit lang profile) (q next : MemoryRegisters language profile)
    (inst : MemoryInst lang) (logical startDefinitions exhausting : Bool) :
    (editedMemory edit).InstructionStepWith q next logical startDefinitions inst exhausting ↔
      edit.source.InstructionStepWith q next logical startDefinitions inst exhausting := by
  cases inst <;>
    simp only [Memory.InstructionStepWith, Memory.instructionTrap, readValue_fill, readArgs_fill,
      readOperands_fill, paramOutcome_fill, writes_fill, ends_fill, call_fill, resolveAddress_fill,
      beginExhausted_fill] <;> rfl

private theorem control_fill (edit : BodyEdit lang profile) (q next : MemoryRegisters language profile)
    (ending : MemoryTerm lang) (exhausting : Bool) :
    (editedMemory edit).ControlStep q next ending exhausting ↔
      edit.source.ControlStep q next ending exhausting := by
  cases ending <;> simp only [Memory.ControlStep, readValue_fill, transfer_fill]
  case ret =>
    delta Memory.Return
    simp only [readOperands_fill, endLocals_fill, paramOutcome_fill]


private def collapseEdit (rv : RegView lang profile) : BodyEdit lang profile :=
  ⟨rv.metaView, fun fn block => ((rv.bodyAt fn block.id).getD []).filterMap located⟩

def memory (rv : RegView lang profile) : Memory lang profile :=
  editedMemory (collapseEdit rv)

private theorem collapseSource (rv : RegView lang profile) :
    (collapseEdit rv).source = rv.metaView := rfl

private theorem collapseBody (rv : RegView lang profile) (fn : FnId) (block : MemoryBlock lang) :
    (fillBlock (collapseEdit rv) fn block).body =
      ((rv.bodyAt fn block.id).getD []).filterMap located := rfl

private theorem filterMap_located_getElem (body : List (MemoryViewOp lang))
    (h : ∀ op ∈ body, ∃ origin inst, op = .located origin inst) (pc : Nat) :
    (body.filterMap located)[pc]? = body[pc]?.bind located := by
  induction body generalizing pc with
  | nil => rfl
  | cons op rest ih =>
    obtain ⟨origin, inst, rfl⟩ := h op List.mem_cons_self
    cases pc with
    | zero => rfl
    | succ index => exact ih (fun op found => h op (List.mem_cons_of_mem _ found)) index

private theorem filterMap_located_length (body : List (MemoryViewOp lang))
    (h : ∀ op ∈ body, ∃ origin inst, op = .located origin inst) :
    (body.filterMap located).length = body.length := by
  induction body with
  | nil => rfl
  | cons op rest ih =>
    obtain ⟨origin, inst, rfl⟩ := h op List.mem_cons_self
    exact congrArg Nat.succ (ih fun op found => h op (List.mem_cons_of_mem _ found))

private theorem blockAt_id {m : Memory lang profile} {q : MemoryRegisters language profile}
    {block : MemoryBlock lang} (found : m.blockAt q = some block) : block.id = q.block := by
  unfold Memory.blockAt at found
  obtain ⟨graph, _, blockFound⟩ := Option.bind_eq_some_iff.mp found
  rw [← Array.find?_toList] at blockFound
  have idMatches : (block.id == q.block) = true :=
    List.find?_some (p := fun b : MemoryBlock lang => b.id == q.block) blockFound
  exact eq_of_beq idMatches

private theorem stepOutcome_iff (rv : RegView lang profile)
    (fetch : ∀ q : MemoryRegisters language profile, ∀ block,
      rv.metaView.blockAt q = some block →
      ∃ body, rv.bodyAt q.frame q.block = some body ∧
        ∀ op ∈ body, ∃ origin inst, op = .located origin inst)
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    rv.StepOutcome q next exhausting ↔ (memory rv).StepOutcome q next exhausting true := by
  have same (block : MemoryBlock lang) (body : List (MemoryViewOp lang))
      (found : rv.bodyAt q.frame q.block = some body) (id : block.id = q.block)
      (allLocated : ∀ op ∈ body, ∃ origin inst, op = .located origin inst) :
      (match body[q.instruction]? with
       | some op => rv.opStep q next op exhausting
       | none => q.instruction = body.length ∧ rv.metaView.ControlStep q next block.ending exhausting) ↔
      (match (fillBlock (collapseEdit rv) q.frame block).body[q.instruction]? with
       | some op => (memory rv).InstructionStepWith q next false true op.instruction exhausting
       | none => q.instruction = (fillBlock (collapseEdit rv) q.frame block).body.length ∧
         (memory rv).ControlStep q next (fillBlock (collapseEdit rv) q.frame block).ending exhausting) := by
    simp only [collapseBody, id, found, Option.getD_some, filterMap_located_getElem _ allLocated,
      filterMap_located_length _ allLocated]
    cases hOp : body[q.instruction]? with
    | none => simp only [Option.bind_none, memory, control_fill, collapseSource, fillBlock_ending]
    | some op =>
      obtain ⟨origin, inst, rfl⟩ := allLocated op (List.mem_of_getElem? hOp)
      simp only [Option.bind_some, located, RegView.opStep, memory, instruction_fill, collapseSource]
  unfold RegView.StepOutcome Memory.StepOutcome memory
  rw [blockAt_fill, collapseSource]
  constructor
  · rintro ⟨body, block, bodyFound, blockFound, step⟩
    obtain ⟨body', bodyFound', allLocated⟩ := fetch q block blockFound
    have eq := Option.some.inj (bodyFound'.symm.trans bodyFound)
    subst body'
    exact ⟨fillBlock (collapseEdit rv) q.frame block, by rw [blockFound]; rfl,
      (same _ _ bodyFound (blockAt_id blockFound) allLocated).mp step⟩
  · rintro ⟨filled, found, step⟩
    obtain ⟨block, blockFound, rfl⟩ := Option.map_eq_some_iff.mp found
    obtain ⟨body, bodyFound, allLocated⟩ := fetch q block blockFound
    exact ⟨body, block, bodyFound, blockFound,
      (same _ _ bodyFound (blockAt_id blockFound) allLocated).mpr step⟩

private theorem allLocated_of_storageReady {bir : BIR lang profile}
    (ready : bir.CollapseStorageReady) (fn : FnId) (block : BlockId) (body : List (MemoryViewOp lang))
    (found : (bir.regView (language := language)).bodyAt fn block = some body) :
    ∀ op ∈ body, ∃ origin inst, op = .located origin inst := by
  unfold RegView.bodyAt at found
  obtain ⟨blocks, fnFound, blockFound⟩ := Option.bind_eq_some_iff.mp found
  have fnMem := AList.lookup_mem fnFound
  have blockMem := AList.lookup_mem blockFound
  simp only [BIR.regView, registerView, List.map_map, Function.comp_def] at fnMem
  obtain ⟨⟨srcFn, locals, graph⟩, srcFnMem, eq⟩ := List.mem_map.mp fnMem
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
  obtain ⟨srcBlock, srcBlockMem, eq⟩ := List.mem_map.mp blockMem
  obtain ⟨_, rfl⟩ := Prod.mk.inj eq
  intro op opMem
  obtain ⟨srcOp, srcOpMem, rfl⟩ := List.mem_map.mp opMem
  obtain ⟨origin, inst, rfl, _⟩ :=
    SSAOp.located_registers_of_collapseStorageForms (ready _ srcFnMem _ srcBlockMem _ srcOpMem)
  exact ⟨origin, decodeInst _ inst, rfl⟩

private theorem lookup_map_values {K A B : Type} [DecidableEq K] (xs : AList K A)
    (key : K) (f : A → B) :
    AList.lookup (List.map (fun x => (x.1, f x.2)) xs) key = (AList.lookup xs key).map f := by
  induction xs with
  | nil => rfl
  | cons entry rest ih =>
    rcases entry with ⟨k, value⟩
    by_cases h : k = key <;> simp [AList.lookup, h, ih]

private theorem lookup_of_key_mem {K A : Type} [DecidableEq K] (xs : AList K A) (key : K)
    (h : key ∈ List.map Prod.fst xs) : ∃ value, AList.lookup xs key = some value := by
  obtain ⟨⟨k, value⟩, found, rfl⟩ := List.mem_map.mp h
  cases lookup : AList.lookup xs k with
  | some value => exact ⟨value, rfl⟩
  | none => simpa [lookup] using AList.lookup_isSome_of_mem found

private theorem bodyAt_present (rv : RegView lang profile) (keys : rv.BodyKeysMatch)
    (q : MemoryRegisters language profile) (block : MemoryBlock lang)
    (found : rv.metaView.blockAt q = some block) :
    ∃ body, rv.bodyAt q.frame q.block = some body := by
  unfold Memory.blockAt Memory.graphAt at found
  cases lookup : AList.lookup rv.metaView.functions q.frame with
  | none => simp [lookup] at found
  | some entry =>
    obtain ⟨locals, graph⟩ := entry
    have blockFound : graph.blocks.find? (·.id == q.block) = some block := by
      simpa only [lookup, Option.map_some, bind, Option.bind] using found
    rw [← Array.find?_toList] at blockFound
    have blockMem := List.mem_of_find?_eq_some blockFound
    have idMatches : (block.id == q.block) = true :=
      List.find?_some (p := fun b : MemoryBlock lang => b.id == q.block) blockFound
    have keyMem : q.block ∈ graph.blocks.toList.map Block.id :=
      eq_of_beq idMatches ▸ List.mem_map_of_mem blockMem
    have keysAt := congrArg (fun table => AList.lookup table q.frame) keys
    change AList.lookup (List.map (fun entry => (entry.1, List.map Prod.fst entry.2)) rv.bodies) q.frame =
      AList.lookup (List.map (fun entry => (entry.1, entry.2.2.blocks.toList.map Block.id))
        rv.metaView.functions) q.frame at keysAt
    rw [lookup_map_values, lookup_map_values rv.metaView.functions q.frame (fun entry =>
      entry.2.blocks.toList.map Block.id), lookup] at keysAt
    cases bodyLookup : AList.lookup rv.bodies q.frame with
    | none => simp [bodyLookup] at keysAt
    | some blocks =>
      rw [bodyLookup] at keysAt
      have blockKeys : List.map Prod.fst blocks = graph.blocks.toList.map Block.id :=
        Option.some.inj keysAt
      obtain ⟨body, bodyFound⟩ := lookup_of_key_mem blocks q.block (blockKeys.symm ▸ keyMem)
      exact ⟨body, by simp [RegView.bodyAt, bodyLookup, bodyFound]⟩

private theorem fetch_located {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    (q : MemoryRegisters language profile) (block : MemoryBlock lang)
    (found : (bir.regView (language := language)).metaView.blockAt q = some block) :
    ∃ body, (bir.regView (language := language)).bodyAt q.frame q.block = some body ∧
      ∀ op ∈ body, ∃ origin inst, op = .located origin inst := by
  obtain ⟨body, bodyFound⟩ := bodyAt_present bir.regView wf.2.2.2.2.2.2.2 q block found
  exact ⟨body, bodyFound, allLocated_of_storageReady (wf.collapseReady supported).1 _ _ _ bodyFound⟩

/-- A well-formed BIR accepted by the feature scan executes one step exactly when its
collapsed memory does, including the atomic rollback on an exhausted reservation. -/
theorem step_iff {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    (q next : MemoryRegisters language profile) :
    (bir.regView (language := language)).Step q next ↔
      (memory (bir.regView (language := language))).Step q next true := by
  let rv := bir.regView (language := language)
  have outcome := stepOutcome_iff rv (fetch_located wf supported)
  change rv.Step q next ↔ (memory rv).Step q next true
  simp only [RegView.Step, Memory.Step, ← outcome]

theorem terminalObservation_eq {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    (q : MemoryRegisters language profile) :
    (bir.regView (language := language)).terminalObservation q =
      (memory (bir.regView (language := language))).terminalObservation q := by
  let rv := bir.regView (language := language)
  change rv.terminalObservation q = (memory rv).terminalObservation q
  unfold RegView.terminalObservation Memory.terminalObservation memory
  rw [blockAt_fill, collapseSource]
  cases q.resourceExhausted
  · simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases blockFound : rv.metaView.blockAt q with
    | none => cases rv.bodyAt q.frame q.block <;> rfl
    | some block =>
      obtain ⟨body, bodyFound, allLocated⟩ := fetch_located wf supported q block blockFound
      change rv.bodyAt q.frame q.block = some body at bodyFound
      have id := blockAt_id blockFound
      simp only [bodyFound, Option.map_some, collapseBody, id, Option.getD_some,
        filterMap_located_getElem _ allLocated, filterMap_located_length _ allLocated]
      cases opFound : body[q.instruction]? with
      | none =>
        simp only [Option.bind_none, fillBlock_ending]
        cases block.ending with
        | ret value =>
          cases value with
          | none => rfl
          | some pair =>
            cases pair
            have canEndSame (state : MemoryRegisters language profile) :
                (editedMemory (collapseEdit rv)).canEnd state = rv.metaView.canEnd state :=
              funext (canEnd_fill (collapseEdit rv) state)
            simp only [readValue_fill, collapseSource, canEndSame]
            rfl
        | _ => rfl
      | some op =>
        obtain ⟨origin, inst, rfl⟩ := allLocated op (List.mem_of_getElem? opFound)
        simp only [Option.bind_some, located, RegView.opTrap]
        have trapSame : (editedMemory (collapseEdit rv)).instructionTrap q inst = rv.metaView.instructionTrap q inst := by
          cases inst <;> simp only [Memory.instructionTrap, readArgs_fill, readOperands_fill, collapseSource]
        simp only [trapSame]
        cases rv.metaView.instructionTrap q inst <;> rfl
  · rfl

/-- A collapsed BIR retains the hosted entry PC, including the stuck PC selected
for a parameterized entry block. -/
theorem entryState_eq {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none) :
    (bir.regView (language := language)).entryState =
      (memory (bir.regView (language := language))).entryState := by
  let rv := bir.regView (language := language)
  change rv.entryState = (memory rv).entryState
  unfold RegView.entryState Memory.entryState memory
  have entry : (memory rv).entry = rv.metaView.entry := rfl
  change (editedMemory (collapseEdit rv)).entry = rv.metaView.entry at entry
  rw [entry, graphAt_fill, collapseSource]
  cases graphFound : rv.metaView.graphAt rv.metaView.entry with
  | none => rfl
  | some graph =>
    simp only [Option.map_some, Option.getD_some, Option.bind_some, find_fill]
    have graphEntry : (fillGraph (collapseEdit rv) rv.metaView.entry graph).entry = graph.entry := rfl
    rw [graphEntry]
    cases blockFound : graph.blocks.find? (·.id == graph.entry) with
    | none => rfl
    | some block =>
      let q : MemoryRegisters language profile :=
        { rv.entryState with frame := rv.metaView.entry, block := graph.entry }
      have fetch : rv.metaView.blockAt q = some block := by
        simp only [q, Memory.blockAt, graphFound, bind, Option.bind, blockFound]
      obtain ⟨body, bodyFound, allLocated⟩ := fetch_located wf supported q block fetch
      have id : block.id = graph.entry := blockAt_id fetch
      change rv.bodyAt rv.metaView.entry graph.entry = some body at bodyFound
      simp only [Option.map_some, Option.getD_some, collapseBody, id, bodyFound,
        filterMap_located_length _ allLocated]
      rfl

private theorem trapOrigin_eq {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    (q : MemoryRegisters language profile) :
    (bir.regView (language := language)).trapOrigin q = (do
      let block ← (memory bir.regView).blockAt q
      match block.body[q.instruction]? with
      | some op => some op.origin
      | none => match block.ending with
        | .trap _ origin => some origin
        | _ => none) := by
  let rv := bir.regView (language := language)
  change rv.trapOrigin q = (do
    let block ← (memory rv).blockAt q
    match block.body[q.instruction]? with
    | some op => some op.origin
    | none => match block.ending with
      | .trap _ origin => some origin
      | _ => none)
  unfold RegView.trapOrigin memory
  rw [blockAt_fill, collapseSource]
  cases blockFound : rv.metaView.blockAt q with
  | none => cases rv.bodyAt q.frame q.block <;> rfl
  | some block =>
    obtain ⟨body, bodyFound, allLocated⟩ := fetch_located wf supported q block blockFound
    change rv.bodyAt q.frame q.block = some body at bodyFound
    have id := blockAt_id blockFound
    simp only [bind, Option.bind, bodyFound, Option.map_some, collapseBody, id, Option.getD_some,
      filterMap_located_getElem _ allLocated]
    cases opFound : body[q.instruction]? with
    | none => rfl
    | some op =>
      obtain ⟨origin, inst, rfl⟩ := allLocated op (List.mem_of_getElem? opFound)
      rfl

/-- Collapsing a supported BIR preserves hosted results and the diagnostic origin. -/
theorem hostedResult_eq {bir : BIR lang profile} (wf : bir.WF (language := language))
    (supported : firstUnsupported (language := language) bir = none)
    (q : MemoryRegisters language profile) :
    (bir.regView (language := language)).hostedResult q =
      (memory (bir.regView (language := language))).hostedResult q := by
  unfold RegView.hostedResult Memory.hostedResult
  rw [terminalObservation_eq wf supported, trapOrigin_eq wf supported]
  cases (memory (bir.regView (language := language))).terminalObservation q with
  | none => rfl
  | some observation =>
    cases observation <;> try rfl
    cases (memory (bir.regView (language := language))).blockAt q with
    | none => rfl
    | some block =>
      cases atPC : block.body[q.instruction]?
      · cases ending : block.ending <;> simp only [bind, Option.bind, atPC, ending] <;> rfl
      · simp only [bind, Option.bind, atPC]
        rfl

/-- Remove discharged checks while retaining the order of residual checks. -/
private def eraseChecks : MemoryInst lang → MemoryInst lang
  | .op dst op args checks addresses =>
    .op dst op args (checks.filter (·.disposition == .residual)) addresses
  | .call fn dst args checks => .call fn dst args (checks.filter (·.disposition == .residual))
  | inst => inst

private def eraseLocated (op : LocatedOp (MemoryInst lang)) : LocatedOp (MemoryInst lang) :=
  { op with instruction := eraseChecks op.instruction }

private def erasure (m : Memory lang profile) : BodyEdit lang profile :=
  ⟨m, fun _ block => block.body.map eraseLocated⟩

def eraseDischarged (m : Memory lang profile) : Memory lang profile :=
  editedMemory (erasure m)

private theorem firstTrap_filter (opcode : Opcode) (values : List language.operands.Val)
    (checks : List OperationCheck) :
    Memory.firstTrap (language := language) opcode values
      (checks.filter (·.disposition == .residual)) = Memory.firstTrap opcode values checks := by
  unfold Memory.firstTrap
  congr 1
  induction checks with
  | nil => rfl
  | cons check rest ih =>
    cases h : check.disposition <;> simp [List.find?_cons, h, BEq.beq]

private theorem instStep_erase (m : Memory lang profile) (q next : MemoryRegisters language profile)
    (inst : MemoryInst lang) (logical startDefinitions exhausting : Bool) :
    (eraseDischarged m).InstructionStepWith q next logical startDefinitions (eraseChecks inst) exhausting ↔
      m.InstructionStepWith q next logical startDefinitions inst exhausting := by
  rw [show eraseDischarged m = editedMemory (erasure m) from rfl, instruction_fill]
  change m.InstructionStepWith q next logical startDefinitions (eraseChecks inst) exhausting ↔ _
  cases inst <;> simp only [eraseChecks]
  case op => simp only [Memory.InstructionStepWith, firstTrap_filter]
  case call => simp only [Memory.InstructionStepWith, Memory.instructionTrap, bind, Option.bind, firstTrap_filter]


private theorem erase_blockAt (m : Memory lang profile) (q : MemoryRegisters language profile) :
    (eraseDischarged m).blockAt q = (m.blockAt q).map (fillBlock (erasure m) q.frame) :=
  blockAt_fill (erasure m) q

private theorem erase_body (m : Memory lang profile) (fn : FnId) (block : MemoryBlock lang) :
    (fillBlock (erasure m) fn block).body = block.body.map eraseLocated := rfl

private theorem erase_outcome_iff (m : Memory lang profile) (q next : MemoryRegisters language profile)
    (exhausting startDefinitions : Bool) :
    (eraseDischarged m).StepOutcome q next exhausting startDefinitions ↔
      m.StepOutcome q next exhausting startDefinitions := by
  have atBlock (block : MemoryBlock lang) :
      (match (fillBlock (erasure m) q.frame block).body[q.instruction]? with
      | some op => (eraseDischarged m).InstructionStepWith q next false startDefinitions op.instruction exhausting
      | none => q.instruction = (fillBlock (erasure m) q.frame block).body.length ∧
          (eraseDischarged m).ControlStep q next (fillBlock (erasure m) q.frame block).ending exhausting) ↔
      (match block.body[q.instruction]? with
      | some op => m.InstructionStepWith q next false startDefinitions op.instruction exhausting
      | none => q.instruction = block.body.length ∧ m.ControlStep q next block.ending exhausting) := by
    simp only [erase_body, List.getElem?_map, List.length_map, fillBlock_ending]
    cases block.body[q.instruction]? with
    | none =>
      simp only [Option.map_none, eraseDischarged, control_fill]
      rfl
    | some op =>
      exact instStep_erase m q next op.instruction false startDefinitions exhausting
  unfold Memory.StepOutcome
  rw [erase_blockAt]
  constructor
  · rintro ⟨_, found, stepped⟩
    obtain ⟨block, original, rfl⟩ := Option.map_eq_some_iff.mp found
    exact ⟨block, original, (atBlock block).mp stepped⟩
  · rintro ⟨block, found, stepped⟩
    exact ⟨_, by rw [found]; rfl, (atBlock block).mpr stepped⟩

/-- Erasure preserves ordinary and exhausting steps at the same PC and state. -/
theorem eraseDischarged_step_iff (m : Memory lang profile) (q next : MemoryRegisters language profile)
    (startDefinitions : Bool) :
    (eraseDischarged m).Step q next startDefinitions ↔ m.Step q next startDefinitions := by
  simp only [Memory.Step, erase_outcome_iff]

theorem eraseDischarged_entryState (m : Memory lang profile) (arity : Nat) :
    (eraseDischarged m).entryState arity = m.entryState arity := by
  unfold Memory.entryState eraseDischarged
  have entry : (editedMemory (erasure m)).entry = m.entry := rfl
  rw [entry, graphAt_fill]
  change _ = _
  have source : (erasure m).source.graphAt m.entry = m.graphAt m.entry := rfl
  rw [source]
  cases m.graphAt m.entry with
  | none => rfl
  | some graph =>
    have graphEntry : (fillGraph (erasure m) m.entry graph).entry = graph.entry := rfl
    simp only [Option.map_some, Option.getD_some, graphEntry, Option.bind_some, find_fill]
    cases graph.blocks.find? (·.id == graph.entry) with
    | none => rfl
    | some block =>
      simp only [Option.map_some, Option.getD_some, erase_body, List.length_map]
      rfl

private theorem terminal_erase (m : Memory lang profile) (q : MemoryRegisters language profile) :
    (eraseDischarged m).terminalObservation q = m.terminalObservation q := by
  unfold Memory.terminalObservation
  rw [erase_blockAt]
  cases q.resourceExhausted
  · simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases m.blockAt q with
    | none => rfl
    | some block =>
      simp only [Option.map_some, erase_body, List.getElem?_map, List.length_map, fillBlock_ending]
      cases block.body[q.instruction]? with
      | none =>
        cases block.ending with
        | ret value =>
          cases value with
          | none => rfl
          | some pair =>
            cases pair
            have canEndSame (state : MemoryRegisters language profile) :
                (editedMemory (erasure m)).canEnd state = m.canEnd state :=
              funext (canEnd_fill (erasure m) state)
            simp only [eraseDischarged, readValue_fill, canEndSame]
            rfl
        | _ => rfl
      | some op =>
        have trapSame : (eraseDischarged m).instructionTrap q (eraseChecks op.instruction) =
            m.instructionTrap q op.instruction := by
          unfold eraseDischarged
          cases op.instruction <;> simp only [eraseChecks, Memory.instructionTrap, readArgs_fill,
            readOperands_fill, bind, Option.bind, firstTrap_filter] <;> rfl
        simp only [Option.map_some]
        change _ = _
        simp only [eraseLocated, trapSame]
        rfl
  · rfl

/-- Erasure retains trap diagnostics, returns and the resource exhaustion observation. -/
theorem eraseDischarged_hostedResult (m : Memory lang profile) (q : MemoryRegisters language profile) :
    (eraseDischarged m).hostedResult q = m.hostedResult q := by
  unfold Memory.hostedResult
  rw [terminal_erase, erase_blockAt]
  cases Memory.terminalObservation m q with
  | none => rfl
  | some obs =>
    cases obs <;> try rfl
    cases m.blockAt q with
    | none => rfl
    | some block =>
      simp only [bind, Option.bind, Option.map_some, erase_body, List.getElem?_map, fillBlock_ending]
      cases block.body[q.instruction]? <;> rfl

theorem eraseDischarged_trace (m : Memory lang profile) (q : MemoryRegisters language profile) :
    (Memory.Execution (language := language)).trace (eraseDischarged m) q =
      (Memory.Execution (language := language)).trace m q := by
  simp only [Memory.execution_trace_eq, eraseDischarged_hostedResult]


private theorem legacy_read (base : Nat) {ty} (read : SSARead _ lang.literal ty) :
    LegacyBIR.registerRead (language := language) base (BIR.legacyRead read) =
      BIR.registerRead (language := language) base read := by
  cases read <;> rfl

private theorem legacy_operand (base : Nat) (arg : Sigma (SSARead _ lang.literal)) :
    LegacyBIR.operand (language := language) base (BIR.legacyOperand arg) =
      BIR.operand (language := language) base arg := by
  cases arg
  simp only [LegacyBIR.operand, BIR.legacyOperand, BIR.operand, legacy_read]

private theorem filter_checks_nil (checks : List OperationCheck)
    (clear : checks.all (·.disposition != .residual) = true) :
    checks.filter (·.disposition == .residual) = [] := by
  apply List.filter_eq_nil_iff.mpr
  intro check mem
  have h := List.all_eq_true.mp clear check mem
  cases d : check.disposition <;> simp_all

private theorem legacy_args (base : Nat) {tys} (args : Args (SSARead _ lang.literal) tys) :
    LegacyBIR.arguments (language := language) base (BIR.legacyArgs args) =
      decodeArgs (language := language) base args := by
  induction args with
  | nil => rfl
  | cons arg rest ih => simp only [BIR.legacyArgs, LegacyBIR.arguments, decodeArgs, legacy_read, ih]

private theorem legacy_op_decode (base : Nat) (op : SSAOp lang)
    (ready : op.collapseStorageForms = [])
    (clear : match op with
      | .located _ inst => inst.checks.all (·.disposition != .residual) = true
      | .synthetic .. => True) :
    (op |> decodeRegOp (language := language) base |> located).map eraseLocated =
      (BIR.legacyOp op).map (fun op => ⟨op.origin, LegacyBIR.instruction (language := language) base op.instruction⟩) := by
  obtain ⟨origin, inst, rfl, regs⟩ := SSAOp.located_registers_of_collapseStorageForms ready
  cases inst with
  | op dst f args checks addresses =>
    cases dst with
    | place => cases regs _ List.mem_cons_self
    | reg =>
      simp only [decodeRegOp, located, Option.map_some, eraseLocated, eraseChecks, decodeInst,
        BIR.legacyOp, BIR.legacyDest, bind, Option.bind, pure,
        LegacyBIR.instruction, legacy_args, filter_checks_nil checks clear]
      rfl
  | addWithOverflow t dst flag lhs rhs =>
    have dstReg := regs ⟨_, dst⟩ List.mem_cons_self
    have flagReg := regs ⟨_, flag⟩ (List.mem_cons_of_mem _ List.mem_cons_self)
    cases dst <;> cases flag <;> try contradiction
    simp only [decodeRegOp, located, Option.map_some, eraseLocated, eraseChecks, decodeInst,
      BIR.legacyOp, BIR.legacyDest, bind, Option.bind, pure,
      LegacyBIR.instruction, legacy_read]
    rfl
  | assign => cases ready
  | beginLifetime => rfl
  | endLifetime => rfl
  | call fn dst args checks =>
    have hArgs : List.map (LegacyBIR.operand (language := language) base) (args.map BIR.legacyOperand) =
        args.map (BIR.operand (language := language) base) := by
      simp only [List.map_map, Function.comp_def, legacy_operand]
    cases dst with
    | none =>
      simp only [decodeRegOp, located, Option.map_some, eraseLocated, eraseChecks, decodeInst,
        BIR.legacyOp, bind, Option.bind, pure, LegacyBIR.instruction,
        filter_checks_nil checks clear, Option.map_none, hArgs]
    | some dst =>
      have hReg := regs dst List.mem_cons_self
      obtain ⟨ty, dst⟩ := dst
      cases dst with
      | place => cases hReg
      | reg =>
        simp only [decodeRegOp, located, Option.map_some, eraseLocated, eraseChecks, decodeInst,
          BIR.legacyOp, BIR.legacyDest, bind, Option.bind, pure, LegacyBIR.instruction,
          filter_checks_nil checks clear, hArgs]
        rfl
  | destructure src fields =>
    have hFields : ∃ oldFields : List (FieldId × Sigma (LegacySSAValue _)),
        (fields.mapM fun x => do
          let dst ← BIR.legacyDest x.2.2
          return (x.1, (⟨x.2.1, dst⟩ : Sigma (LegacySSAValue _)))) = some oldFields ∧
        (oldFields.map fun (field, dst) =>
          (field, (⟨dst.1, LegacyBIR.register (language := language) base dst.2⟩ : Sigma (MemoryPlace _)))) =
        fields.map (fun b => (b.1, ⟨b.2.1, decodeDest (language := language) base b.2.2⟩)) := by
      change ∀ dst ∈ fields.map Prod.snd, dst.2.isRegister = true at regs
      clear clear ready
      induction fields with
      | nil => exact ⟨[], rfl, rfl⟩
      | cons field fields ih =>
        obtain ⟨old, converted, decoded⟩ := ih fun dst mem => regs dst (by simp [mem])
        obtain ⟨field, ty, dst⟩ := field
        have hReg := regs ⟨ty, dst⟩ (by simp)
        cases dst with
        | place => cases hReg
        | reg dst =>
          refine ⟨(field, ⟨ty, ⟨dst.id⟩⟩) :: old, ?_, ?_⟩
          · rw [List.mapM_cons, converted]
            rfl
          · simp only [List.map_cons, decoded]
            rfl
    obtain ⟨old, converted, decoded⟩ := hFields
    simp only [bind, Option.bind, pure] at converted
    cases src <;>
      simp only [decodeRegOp, located, Option.map_some, eraseLocated, eraseChecks, decodeInst,
        BIR.legacyOp, bind, Option.bind, pure, LegacyBIR.instruction]
    all_goals
      rw [converted]
      simp only [Option.map_some, decoded]
      rfl

end Concrete.Backend.Collapse
