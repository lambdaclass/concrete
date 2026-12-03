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

private def fillBlock (rv : RegView lang profile) (fn : FnId) (block : MemoryBlock lang) :
    MemoryBlock lang :=
  { block with body := ((rv.bodyAt fn block.id).getD []).filterMap located }

private def fillGraph (rv : RegView lang profile) (fn : FnId) (graph : MemoryGraph lang) :
    MemoryGraph lang :=
  { graph with blocks := graph.blocks.map (fillBlock rv fn) }

def memory (rv : RegView lang profile) : Memory lang profile :=
  { rv.metaView with functions := List.map (fun (fn, locals, graph) =>
    (fn, locals, fillGraph rv fn graph)) rv.metaView.functions }

private theorem lookup_fill (rv : RegView lang profile) (fn : FnId) :
    AList.lookup (memory rv).functions fn =
      (AList.lookup rv.metaView.functions fn).map
        (fun (locals, graph) => (locals, fillGraph rv fn graph)) := by
  unfold memory
  dsimp only
  induction rv.metaView.functions with
  | nil => rfl
  | cons entry rest ih =>
    rcases entry with ⟨key, locals, graph⟩
    by_cases h : key = fn
    · subst key
      simp [AList.lookup]
    · simp [AList.lookup, h, ih]

private theorem graphAt_fill (rv : RegView lang profile) (fn : FnId) :
    (memory rv).graphAt fn = (rv.metaView.graphAt fn).map (fillGraph rv fn) := by
  unfold Memory.graphAt
  rw [lookup_fill]
  cases AList.lookup rv.metaView.functions fn <;> rfl

private theorem find_fill (rv : RegView lang profile) (fn : FnId) (graph : MemoryGraph lang)
    (id : BlockId) :
    (fillGraph rv fn graph).blocks.find? (·.id == id) =
      (graph.blocks.find? (·.id == id)).map (fillBlock rv fn) := by
  rw [← Array.find?_toList, ← Array.find?_toList]
  simp [fillGraph, List.find?_map, Function.comp_def, fillBlock]

private theorem blockAt_fill (rv : RegView lang profile) (q : MemoryRegisters language profile) :
    (memory rv).blockAt q = (rv.metaView.blockAt q).map (fillBlock rv q.frame) := by
  unfold Memory.blockAt
  rw [graphAt_fill]
  cases rv.metaView.graphAt q.frame with
  | none => rfl
  | some graph => exact find_fill rv q.frame graph q.block

private theorem rootType_fill (rv : RegView lang profile) (fn : FnId) (place : PlaceId) :
    (memory rv).rootType fn place = rv.metaView.rootType fn place := by
  unfold Memory.rootType
  rw [lookup_fill]
  cases AList.lookup rv.metaView.functions fn <;> rfl

private theorem validPlace_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) :
    (memory rv).validPlace q place = rv.metaView.validPlace q place := by
  unfold Memory.validPlace
  rw [rootType_fill]
  rfl

private theorem loadBacking_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) (ceiling : Nat) :
    (memory rv).loadBacking q place ceiling = rv.metaView.loadBacking q place ceiling := by
  unfold Memory.loadBacking
  rw [validPlace_fill]
  rfl

private theorem readValue_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    {ty} (read : MemoryRead _ lang.literal ty) :
    (memory rv).readValue q read = rv.metaView.readValue q read := by
  cases read <;> simp only [Memory.readValue, Memory.loadValue, loadBacking_fill] <;> rfl

private theorem readArgs_fill (rv : RegView lang profile)
    {types} (args : Args (MemoryRead _ lang.literal) types) (q : MemoryRegisters language profile) :
    (memory rv).readArgs args q = rv.metaView.readArgs args q := by
  induction args generalizing q with
  | nil => rfl
  | cons _ _ ih => simp only [Memory.readArgs, readValue_fill, ih]

private theorem readOperands_fill (rv : RegView lang profile)
    (args : List (Sigma (MemoryRead _ lang.literal))) (q : MemoryRegisters language profile) :
    (memory rv).readOperands args q = rv.metaView.readOperands args q := by
  induction args generalizing q with
  | nil => rfl
  | cons operand rest ih =>
    cases operand
    simp only [Memory.readOperands, readValue_fill, ih]

private theorem freshLayoutsFrom_fill (rv : RegView lang profile) (fn : FnId)
    (live roots : List PlaceId) :
    (memory rv).freshLayoutsFrom fn live roots = rv.metaView.freshLayoutsFrom fn live roots := by
  induction roots generalizing live with
  | nil => rfl
  | cons root rest ih =>
    simp only [Memory.freshLayoutsFrom, ih]
    rfl

private theorem writes_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    {ty} (place : MemoryPlace _ ty) (value next ceiling) :
    (memory rv).Writes q place value next ceiling ↔ rv.metaView.Writes q place value next ceiling := by
  unfold Memory.Writes Memory.StoresValue
  delta Memory.loadValue Memory.writeValue Memory.mayInitialize Memory.authorizeWrite
    Memory.writeOwnerView Memory.discardRemainder
  simp only [validPlace_fill, loadBacking_fill]
  rfl

private theorem paramSpaceFits_fill (rv : RegView lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty)))
    (q : MemoryRegisters language profile) (ceiling : Nat) :
    (memory rv).ParamSpaceFits params q ceiling ↔ rv.metaView.ParamSpaceFits params q ceiling := by
  simp only [Memory.ParamSpaceFits, Memory.freshLayouts, freshLayoutsFrom_fill]

private theorem writeParams_fill (rv : RegView lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (q next : MemoryRegisters language profile) (exhausting : Bool) (ceiling : Nat) :
    (memory rv).WriteParams params values q next exhausting ceiling ↔
      rv.metaView.WriteParams params values q next exhausting ceiling := by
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

private theorem paramOutcome_fill (rv : RegView lang profile)
    (params : List (Sigma (MemoryPlace language.operands.Ty))) (values : List language.operands.Val)
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (memory rv).ParamOutcome params values q next exhausting ↔
      rv.metaView.ParamOutcome params values q next exhausting := by
  have ceiling : (memory rv).transferCeiling q (params.map fun p => p.2.logical.root) =
      rv.metaView.transferCeiling q (params.map fun p => p.2.logical.root) := by
    delta Memory.transferCeiling
    simp only [Memory.freshLayouts, freshLayoutsFrom_fill]
  delta Memory.ParamOutcome Memory.ParamsValid
  simp only [ceiling, paramSpaceFits_fill, writeParams_fill]
  rfl

private theorem canEnd_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    (place : PlaceId) :
    (memory rv).canEnd q place = rv.metaView.canEnd q place := by
  unfold Memory.canEnd Memory.endOwnerView
  simp only [rootType_fill, loadBacking_fill]
  rfl

private theorem ends_fill (rv : RegView lang profile) (q next : MemoryRegisters language profile)
    (place : PlaceId) :
    (memory rv).Ends q place next ↔ rv.metaView.Ends q place next := by
  unfold Memory.Ends
  rw [canEnd_fill]
  rfl

private theorem endLocals_fill (rv : RegView lang profile) (places : List PlaceId)
    (q next : MemoryRegisters language profile) :
    (memory rv).EndLocals places q next ↔ rv.metaView.EndLocals places q next := by
  constructor
  · intro h
    induction h with
    | nil => exact .nil _
    | cons endOne _ ih => exact .cons ((ends_fill ..).mp endOne) ih
  · intro h
    induction h with
    | nil => exact .nil _
    | cons endOne _ ih => exact .cons ((ends_fill ..).mpr endOne) ih

private theorem transfer_fill (rv : RegView lang profile)
    (edge : CFGEdge (Sigma (MemoryRead _ lang.literal)))
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (memory rv).Transfer edge q next exhausting ↔ rv.metaView.Transfer edge q next exhausting := by
  delta Memory.Transfer
  simp only [readOperands_fill, blockAt_fill, paramOutcome_fill]
  constructor
  · rintro ⟨values, afterRead, block, read, found, typed, written⟩
    obtain ⟨original, lookup, rfl⟩ := Option.map_eq_some_iff.mp found
    exact ⟨values, afterRead, original, read, lookup, typed, written⟩
  · rintro ⟨values, afterRead, block, read, found, typed, written⟩
    exact ⟨values, afterRead, fillBlock rv q.frame block, read, by rw [found]; rfl, typed, written⟩

private theorem call_fill (rv : RegView lang profile) (callee : FnId)
    (dst : Option (Sigma (MemoryPlace language.operands.Ty)))
    (args : List (Sigma (MemoryRead _ lang.literal)))
    (q next : MemoryRegisters language profile) (exhausting : Bool) :
    (memory rv).Call callee dst args q next exhausting ↔
      rv.metaView.Call callee dst args q next exhausting := by
  delta Memory.Call
  simp only [readOperands_fill, graphAt_fill, paramOutcome_fill]
  constructor
  · rintro ⟨values, afterRead, graph, entry, read, found, entryFound, typed, written⟩
    obtain ⟨original, lookup, rfl⟩ := Option.map_eq_some_iff.mp found
    rw [find_fill] at entryFound
    obtain ⟨block, blockFound, rfl⟩ := Option.map_eq_some_iff.mp entryFound
    exact ⟨values, afterRead, original, block, read, lookup, blockFound, typed, written⟩
  · rintro ⟨values, afterRead, graph, entry, read, found, entryFound, typed, written⟩
    refine ⟨values, afterRead, fillGraph rv callee graph, fillBlock rv callee entry, read, ?_, ?_,
      typed, written⟩
    · rw [found]; rfl
    · rw [find_fill]
      show (graph.blocks.find? (·.id == graph.entry)).map (fillBlock rv callee) = _
      rw [entryFound]; rfl

private theorem resolveAddress_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    (logical : Bool) :
    (memory rv).resolveAddress q logical = rv.metaView.resolveAddress q logical := by
  funext operand
  unfold Memory.resolveAddress
  dsimp only
  rw [validPlace_fill]
  rfl

private theorem beginExhausted_fill (rv : RegView lang profile) (q : MemoryRegisters language profile)
    (place : PlaceId) :
    (memory rv).BeginExhausted q place ↔ rv.metaView.BeginExhausted q place := by
  have valid : (memory rv).BeginValid q place ↔ rv.metaView.BeginValid q place := by
    delta Memory.BeginValid Memory.transferCeiling
    simp only [Memory.freshLayouts, freshLayoutsFrom_fill]
    rfl
  exact ⟨fun h => ⟨valid.mp h.valid, h.unavailable⟩, fun h => ⟨valid.mpr h.valid, h.unavailable⟩⟩

private theorem instruction_fill (rv : RegView lang profile) (q next : MemoryRegisters language profile)
    (inst : MemoryInst lang) (exhausting : Bool) :
    (memory rv).InstructionStepWith q next false true inst exhausting ↔
      rv.metaView.InstructionStepWith q next false true inst exhausting := by
  cases inst <;>
    simp only [Memory.InstructionStepWith, Memory.instructionTrap, readValue_fill, readArgs_fill,
      readOperands_fill, paramOutcome_fill, writes_fill, ends_fill, call_fill, resolveAddress_fill,
      beginExhausted_fill] <;> rfl

private theorem control_fill (rv : RegView lang profile) (q next : MemoryRegisters language profile)
    (ending : MemoryTerm lang) (exhausting : Bool) :
    (memory rv).ControlStep q next ending exhausting ↔
      rv.metaView.ControlStep q next ending exhausting := by
  cases ending <;> simp only [Memory.ControlStep, readValue_fill, transfer_fill]
  case ret =>
    delta Memory.Return
    simp only [readOperands_fill, endLocals_fill, paramOutcome_fill]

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
      (match (fillBlock rv q.frame block).body[q.instruction]? with
       | some op => (memory rv).InstructionStepWith q next false true op.instruction exhausting
       | none => q.instruction = (fillBlock rv q.frame block).body.length ∧
         (memory rv).ControlStep q next (fillBlock rv q.frame block).ending exhausting) := by
    simp only [fillBlock, id, found, Option.getD_some, filterMap_located_getElem _ allLocated,
      filterMap_located_length _ allLocated]
    cases hOp : body[q.instruction]? with
    | none => simp only [Option.bind_none, control_fill]
    | some op =>
      obtain ⟨origin, inst, rfl⟩ := allLocated op (List.mem_of_getElem? hOp)
      simp only [Option.bind_some, located, RegView.opStep, instruction_fill]
  unfold RegView.StepOutcome Memory.StepOutcome
  rw [blockAt_fill]
  constructor
  · rintro ⟨body, block, bodyFound, blockFound, step⟩
    obtain ⟨body', bodyFound', allLocated⟩ := fetch q block blockFound
    have eq := Option.some.inj (bodyFound'.symm.trans bodyFound)
    subst body'
    exact ⟨fillBlock rv q.frame block, by rw [blockFound]; rfl,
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
  unfold RegView.terminalObservation Memory.terminalObservation
  rw [blockAt_fill]
  cases q.resourceExhausted
  · simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
    cases blockFound : rv.metaView.blockAt q with
    | none => cases rv.bodyAt q.frame q.block <;> rfl
    | some block =>
      obtain ⟨body, bodyFound, allLocated⟩ := fetch_located wf supported q block blockFound
      change rv.bodyAt q.frame q.block = some body at bodyFound
      have id := blockAt_id blockFound
      simp only [bodyFound, Option.map_some, fillBlock, id, Option.getD_some,
        filterMap_located_getElem _ allLocated, filterMap_located_length _ allLocated]
      cases opFound : body[q.instruction]? with
      | none =>
        simp only [Option.bind_none]
        cases block.ending with
        | ret value =>
          cases value with
          | none => rfl
          | some pair =>
            cases pair
            have canEndSame (state : MemoryRegisters language profile) :
                (memory rv).canEnd state = rv.metaView.canEnd state :=
              funext (canEnd_fill rv state)
            simp only [readValue_fill, canEndSame]
            rfl
        | _ => rfl
      | some op =>
        obtain ⟨origin, inst, rfl⟩ := allLocated op (List.mem_of_getElem? opFound)
        simp only [Option.bind_some, located, RegView.opTrap]
        have trapSame : (memory rv).instructionTrap q inst = rv.metaView.instructionTrap q inst := by
          cases inst <;> simp only [Memory.instructionTrap, readArgs_fill, readOperands_fill]
        rw [trapSame]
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
  unfold RegView.entryState Memory.entryState
  have entry : (memory rv).entry = rv.metaView.entry := rfl
  rw [entry, graphAt_fill]
  cases graphFound : rv.metaView.graphAt rv.metaView.entry with
  | none => rfl
  | some graph =>
    simp only [Option.map_some, Option.getD_some, Option.bind_some, find_fill]
    have graphEntry : (fillGraph rv rv.metaView.entry graph).entry = graph.entry := rfl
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
      simp only [Option.map_some, Option.getD_some, fillBlock, id, bodyFound,
        filterMap_located_length _ allLocated]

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
  unfold RegView.trapOrigin
  rw [blockAt_fill]
  cases blockFound : rv.metaView.blockAt q with
  | none => cases rv.bodyAt q.frame q.block <;> rfl
  | some block =>
    obtain ⟨body, bodyFound, allLocated⟩ := fetch_located wf supported q block blockFound
    change rv.bodyAt q.frame q.block = some body at bodyFound
    have id := blockAt_id blockFound
    simp only [bind, Option.bind, bodyFound, Option.map_some, fillBlock, id, Option.getD_some,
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

/-! The current encoding kernels still take the block shape used by the legacy registry.
Project only the supported register operations into that shape. The projection neither
reconstructs a legacy handoff nor supplies the semantics of the final carrier. -/

private def encodingRead {Ty : Type} {Literal : Ty → Type} {ty : Ty} :
    SSARead Ty Literal ty → LegacySSARead Ty Literal ty
  | .value v => .value ⟨v.id⟩
  | .literal lit => .literal lit

private def encodingArgs {Ty : Type} {Literal : Ty → Type} {types : List Ty} :
    Args (SSARead Ty Literal) types → Args (LegacySSARead Ty Literal) types
  | .nil => .nil
  | .cons head tail => .cons (encodingRead head) (encodingArgs tail)

private def encodingOperand {Ty : Type} {Literal : Ty → Type}
    (arg : Sigma (SSARead Ty Literal)) : Sigma (LegacySSARead Ty Literal) :=
  ⟨arg.1, encodingRead arg.2⟩

private def encodingEdge {Ty : Type} {Literal : Ty → Type}
    (edge : CFGEdge (Sigma (SSARead Ty Literal))) :
    CFGEdge (Sigma (LegacySSARead Ty Literal)) :=
  ⟨edge.target, edge.arguments.map encodingOperand⟩

private def encodingTerm {Ty : Type} {lowering : LoweringLanguage Ty} :
    BIRTerm (Sigma (SSARead Ty lowering.literal)) (SSARead Ty lowering.literal lowering.bool) →
    LegacyBIRTerm (Sigma (LegacySSARead Ty lowering.literal)) (LegacySSARead Ty lowering.literal lowering.bool)
  | .jump edge => .jump (encodingEdge edge)
  | .branch test yes no => .branch (encodingRead test) (encodingEdge yes) (encodingEdge no)
  | .ret value => .ret (value.map encodingOperand)
  | .trap slot => .trap slot

private def encodingDest {Ty : Type} {ty : Ty} : SSADest Ty ty → Option (LegacySSAValue Ty ty)
  | .reg reg => some ⟨reg.id⟩
  | .place _ => none

private def encodingDestPair {Ty : Type} (dest : Sigma (SSADest Ty)) :
    Option (Sigma (LegacySSAValue Ty)) :=
  (encodingDest dest.2).map (⟨dest.1, ·⟩)

private def encodingInst {Ty : Type} {lowering : LoweringLanguage Ty} :
    SSAInst lowering → Option (LegacySSAInst lowering)
  | .op dst op args checks addresses => do
    if !(checks.all (·.disposition != .residual)) then none else
    let dst ← encodingDest dst
    return .op dst op (encodingArgs args) addresses
  | .addWithOverflow t dst flag lhs rhs => do
    let dst ← encodingDest dst
    let flag ← encodingDest flag
    return .addWithOverflow t dst flag (encodingRead lhs) (encodingRead rhs)
  | .destructure src bindings => do
    let source := match src with
      | .materialized place => LegacySSAAggregate.materialized place
      | .register value => .register ⟨value.id⟩
    let bindings ← bindings.mapM fun (field, dst) => do
      let dst ← encodingDestPair dst
      return (field, dst)
    return .destructure source bindings
  | .beginLifetime root => some (.beginLifetime root)
  | .endLifetime root => some (.endLifetime root)
  | .call callee dst args checks => do
    if !(checks.all (·.disposition != .residual)) then none else
    let dest ← match dst with
      | none => some none
      | some dest => (encodingDestPair dest).map some
    return .call callee dest (args.map encodingOperand)
  | .assign .. => none

/-- Supply the current backends with the register-only graph expected by their encoding kernels.
The final BIR is still the source of feature classification and execution. -/
def encodingGraph {Ty : Type} {lowering : LoweringLanguage Ty} (graph : BIRGraph lowering) :
    Option (LegacyBIRGraph lowering) := do
  let blocks ← graph.blocks.mapM fun block => do
    let body ← block.body.mapM fun
      | .located origin inst => (encodingInst inst).map (⟨origin, ·⟩)
      | .synthetic .. => none
    let params := block.params.map fun p => ⟨p.1, ⟨p.2.id⟩⟩
    return ⟨block.id, params, body, encodingTerm block.ending, block.boundaryOrigins⟩
  return ⟨graph.entry, blocks⟩

end Concrete.Backend.Collapse
