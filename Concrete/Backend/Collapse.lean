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

/-- Decode a final BIR terminator with the program's trap slots. -/
def birTerm (bir : BIR lang profile) (base : Nat) :
    BIRTerm (Sigma (SSARead _ lang.literal)) (SSARead _ lang.literal lang.bool) → MemoryTerm lang
  | .jump e => .jump (lowerEdge base e)
  | .branch test yes no => .branch (BIR.registerRead base test) (lowerEdge base yes) (lowerEdge base no)
  | .ret value => .ret (value.map (BIR.operand base))
  | .trap slot => match bir.sites[slot.index]? with
    | some site => .trap site.kind site.origin
    | none => .invalid

/-- The body of a final BIR block in collapsed Memory at its function's register base. -/
def birBody (base : Nat) (body : List (SSAOp lang)) : List (LocatedOp (MemoryInst lang)) :=
  (body.map (decodeRegOp base)).filterMap located

theorem birBody_getElem (base : Nat) (body : List (SSAOp lang))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) (pc : Nat) :
    (birBody (language := language) base body)[pc]? =
      body[pc]?.bind (located ∘ decodeRegOp base) := by
  unfold birBody
  rw [filterMap_located_getElem, List.getElem?_map, Option.bind_map]
  intro op member
  obtain ⟨source, found, rfl⟩ := List.mem_map.mp member
  obtain ⟨origin, inst, rfl, _⟩ := SSAOp.located_registers_of_collapseStorageForms (ready _ found)
  exact ⟨origin, decodeInst base inst, rfl⟩

theorem birBody_getElem_located (base : Nat) (body : List (SSAOp lang))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) {pc : Nat} {origin : Origin}
    {inst : SSAInst lang} (found : body[pc]? = some (.located origin inst)) :
    (birBody (language := language) base body)[pc]? = some ⟨origin, decodeInst base inst⟩ := by
  rw [birBody_getElem _ _ ready, found]
  rfl

theorem birBody_length (base : Nat) (body : List (SSAOp lang))
    (ready : ∀ op ∈ body, op.collapseStorageForms = []) :
    (birBody (language := language) base body).length = body.length := by
  unfold birBody
  rw [filterMap_located_length, List.length_map]
  intro op member
  obtain ⟨source, found, rfl⟩ := List.mem_map.mp member
  obtain ⟨origin, inst, rfl, _⟩ := SSAOp.located_registers_of_collapseStorageForms (ready _ found)
  exact ⟨origin, decodeInst base inst, rfl⟩

/-- Every instruction of a supported BIR block decodes from a located source instruction whose
destinations are registers and which begins no lifetime. -/
theorem birBody_mem {bir : BIR lang profile}
    (supported : firstUnsupported (language := language) bir = none)
    {fn locals graph} (stored : (fn, locals, graph) ∈ bir.functions)
    {block} (inGraph : block ∈ graph.blocks.toList) {base : Nat} {op : LocatedOp (MemoryInst lang)}
    (member : op ∈ birBody (language := language) base block.body) :
    ∃ origin inst, .located origin inst ∈ block.body ∧
      (∀ dst ∈ inst.destinations, dst.2.isRegister = true) ∧
      (∀ place, inst ≠ .beginLifetime place) ∧ op = ⟨origin, decodeInst base inst⟩ := by
  obtain ⟨decoded, inDecoded, kept⟩ := List.mem_filterMap.mp member
  obtain ⟨source, inBody, rfl⟩ := List.mem_map.mp inDecoded
  obtain ⟨origin, inst, rfl, registers⟩ := SSAOp.located_registers_of_collapseStorageForms
    (firstUnsupported_collapseStorageReady supported _ stored _ inGraph _ inBody)
  refine ⟨origin, inst, inBody, registers, ?_, (Option.some.inj kept).symm⟩
  rintro place rfl
  obtain ⟨⟨_, idx⟩, indexed, rfl⟩ := List.mem_map.mp
    (show RegOp.located origin (.beginLifetime place) ∈ block.body.zipIdx.map Prod.fst by simpa using inBody)
  let cause : FeatureCause profile := .unsupportedStorage .beginLifetime fn (.instruction block.id idx)
  have candidate : cause ∈ bir.featureCandidates (language := language) := by
    unfold BIR.featureCandidates
    refine List.mem_flatMap.mpr ⟨_, stored, List.mem_append_right _ (List.mem_flatMap.mpr ⟨block, inGraph,
      List.mem_append_left _ (List.mem_append_right _ (List.mem_flatMap.mpr ⟨_, indexed, ?_⟩))⟩)⟩
    exact List.mem_append_right _ List.mem_cons_self
  have refused := List.find?_eq_none.mp supported cause candidate
  have accepted : BackendPolicy.supportsFeature profile.policyProfile cause.feature = true := by
    simpa using refused
  have storage := (BackendPolicy.supportsFeature_eq_true_iff _ _).mp accepted
  cases storage

/-- Decode a block's parameters, body and terminator in collapsed Memory. -/
def birBlock (bir : BIR lang profile) (base : Nat)
    (block : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (BIRTerm (Sigma (SSARead _ lang.literal)) (SSARead _ lang.literal lang.bool))) : MemoryBlock lang :=
  ⟨block.id, block.params.map (fun p => ⟨p.1, BIR.register base p.2⟩),
    birBody base block.body, birTerm bir base block.ending, block.boundaryOrigins⟩

/-- The collapsed graph at a stored final BIR function, with each body decoded at its
register base. Distinct block keys identify the body of each block. -/
theorem graphAt_bir {bir : BIR lang profile} {fn : FnId} {locals : LocalTypes language.operands.Ty}
    {graph : BIRGraph lang} (lookup : AList.lookup bir.functions fn = some (locals, graph))
    (nodes : (graph.blocks.toList.map Block.id).Nodup) :
    (memory (bir.regView (language := language))).graphAt fn =
      some ⟨graph.entry, graph.blocks.map (birBlock bir (graphBase locals graph))⟩ := by
  unfold memory
  rw [graphAt_fill]
  let rv := bir.regView (language := language)
  let metadata := fun (pair : LocalTypes language.operands.Ty × BIRGraph lang) =>
    let base := graphBase pair.1 pair.2
    (pair.1 ++ registerDecls base pair.2, (⟨pair.2.entry, pair.2.blocks.map fun b =>
      ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
        birTerm bir base b.ending, b.boundaryOrigins⟩⟩ : MemoryGraph lang))
  have metaLookup : rv.metaView.graphAt fn = some (metadata (locals, graph)).2 := by
    simp only [rv, BIR.regView, registerView, Memory.graphAt, List.map_map, Function.comp_def]
    change ((AList.lookup (List.map (fun e => (e.1, metadata e.2)) bir.functions) fn).map Prod.snd) = _
    rw [lookup_map_values, lookup]
    rfl
  change (rv.metaView.graphAt fn).map (fillGraph (collapseEdit rv) fn) = _
  rw [metaLookup]
  simp only [Option.map_some, Option.some.injEq]
  unfold metadata fillGraph
  dsimp only
  apply congrArg (fun blocks => CFG.mk graph.entry blocks)
  rw [Array.map_map, ← Array.toList_inj, Array.toList_map, Array.toList_map]
  apply List.map_congr_left
  intro block member
  have bodyLookup : rv.bodyAt fn block.id = some (block.body.map (decodeRegOp (graphBase locals graph))) := by
    let bodies := fun (p : LocalTypes language.operands.Ty × BIRGraph lang) =>
      List.map (fun b => (b.id, b.body.map (decodeRegOp (language := language) (graphBase p.1 p.2)))) p.2.blocks.toList
    simp only [rv, BIR.regView, registerView, RegView.bodyAt, List.map_map, Function.comp_def]
    change (AList.lookup (List.map (fun e => (e.1, bodies e.2)) bir.functions) fn).bind
      (fun bs => AList.lookup bs block.id) = _
    rw [lookup_map_values, lookup]
    simp only [Option.map_some, Option.bind_some]
    apply AList.lookup_of_mem
    · simpa only [bodies, List.map_map, Function.comp_def] using nodes
    · exact List.mem_map.mpr ⟨block, member, rfl⟩
  simp only [Function.comp_def, fillBlock, collapseEdit, bodyLookup, Option.getD_some]
  rfl

/-- The block labels of every stored function of a well-formed BIR are distinct. -/
theorem blockIds_nodup {bir : BIR lang profile} (wf : bir.WF (language := language))
    {fn locals graph} (stored : (fn, locals, graph) ∈ bir.functions) :
    (graph.blocks.toList.map Block.id).Nodup := by
  simpa only [List.map_map, Function.comp_def] using
    (wf.1.2.2.2.2.2.2.2.2.2.2 _ (List.mem_map.mpr ⟨_, stored, rfl⟩)).2.2.1

/-- Every function the collapsed memory finds is a stored BIR function, with its blocks decoded
at the function's register base. -/
theorem graphAt_stored {bir : BIR lang profile} (wf : bir.WF (language := language)) {fn : FnId}
    {found : MemoryGraph lang}
    (lookup : (memory (bir.regView (language := language))).graphAt fn = some found) :
    ∃ locals graph, AList.lookup bir.functions fn = some (locals, graph) ∧
      found = ⟨graph.entry, graph.blocks.map (birBlock bir (graphBase locals graph))⟩ := by
  cases stored : AList.lookup bir.functions fn with
  | none =>
    let metadata := fun (pair : LocalTypes language.operands.Ty × BIRGraph lang) =>
      let base := graphBase pair.1 pair.2
      (pair.1 ++ registerDecls base pair.2, (⟨pair.2.entry, pair.2.blocks.map fun b =>
        ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
          birTerm bir base b.ending, b.boundaryOrigins⟩⟩ : MemoryGraph lang))
    have absent : (bir.regView (language := language)).metaView.graphAt fn = none := by
      simp only [BIR.regView, registerView, Memory.graphAt, List.map_map, Function.comp_def]
      change ((AList.lookup (List.map (fun e => (e.1, metadata e.2)) bir.functions) fn).map Prod.snd) = _
      rw [lookup_map_values, stored]
      rfl
    unfold memory at lookup
    rw [graphAt_fill, collapseSource, absent] at lookup
    cases lookup
  | some pair =>
    obtain ⟨locals, graph⟩ := pair
    rw [graphAt_bir stored (blockIds_nodup wf (AList.lookup_mem stored))] at lookup
    exact ⟨locals, graph, rfl, (Option.some.inj lookup).symm⟩

/-- A register root of a stored BIR function is not a materialized place of that function:
registers are numbered from `graphBase`, above every local. -/
theorem classAt_register_ne_materialized {bir : BIR lang profile} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : BIRGraph lang}
    (lookup : AList.lookup bir.functions fn = some (locals, graph)) (r : Nat) :
    (memory (bir.regView (language := language))).classAt fn ⟨graphBase locals graph + r⟩ ≠
      some .materialized := by
  let classes := fun (pair : LocalTypes language.operands.Ty × BIRGraph lang) =>
    (List.map (fun l => (l.1, StorageClass.materialized)) pair.1) ++
      List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase pair.1 pair.2) pair.2)
  change (bir.regView (language := language)).metaView.classAt fn _ ≠ _
  simp only [Memory.classAt, BIR.regView, registerView, List.map_map, Function.comp_def]
  change ((AList.lookup (List.map (fun e => (e.1, classes e.2)) bir.functions) fn).bind
    (fun table => AList.lookup table ⟨graphBase locals graph + r⟩)) ≠ some .materialized
  rw [lookup_map_values, lookup]
  dsimp only [Option.map, Option.bind, classes]
  intro found
  rcases List.mem_append.mp (AList.lookup_mem found) with inLocals | inRegisters
  · obtain ⟨⟨root, ty⟩, member, eq⟩ := List.mem_map.mp inLocals
    have rootEq := (Prod.mk.inj eq).1
    have bound := local_lt_graphBase (g := graph) member
    rw [rootEq] at bound
    dsimp only at bound
    omega
  · obtain ⟨_, _, eq⟩ := List.mem_map.mp inRegisters
    cases (Prod.mk.inj eq).2

/-- Writing registers reserves no memory: register roots ask for no fresh layout. -/
theorem freshLayoutsFrom_registers {bir : BIR lang profile} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : BIRGraph lang}
    (lookup : AList.lookup bir.functions fn = some (locals, graph))
    (roots : List PlaceId) (registers : ∀ root ∈ roots, ∃ r, root = ⟨graphBase locals graph + r⟩) :
    ∀ live, (memory (bir.regView (language := language))).freshLayoutsFrom fn live roots = [] := by
  induction roots with
  | nil => intro _; rfl
  | cons root rest ih =>
    intro live
    obtain ⟨r, rfl⟩ := registers root List.mem_cons_self
    have tail := ih (fun x hx => registers x (List.mem_cons_of_mem _ hx))
    unfold Memory.freshLayoutsFrom
    split
    · exact tail live
    · rw [tail (⟨graphBase locals graph + r⟩ :: live)]
      simp [classAt_register_ne_materialized (language := language) lookup r]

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

/-! Equation ownership for definitions unfolded by the LCB simulation. -/

#guard_msgs (drop info) in #print axioms Concrete.Backend.Collapse.birBlock.eq_1

end Concrete.Backend.Collapse
