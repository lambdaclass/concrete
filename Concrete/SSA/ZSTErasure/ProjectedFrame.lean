import Concrete.SSA.ZSTErasure.Metadata
import Concrete.SSA.ZSTErasure.StoreKeys
import Concrete.SSA.ZSTErasure.AddressIsolation

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Register names removed from this original function by the certificate. -/
def erasedRegisters (certificate : List ZSTComponent) (fn : FnId) : List Nat :=
  (certificate.filter (·.fn == fn)).flatMap (·.values)

/-- Materialized names retain their original identity. A virtual name is decoded again
at the projected function's register base, with certified register names omitted. -/
def placeImage (certificate : List ZSTComponent) (fn : FnId) (sourceBase targetBase : Nat)
    (root : PlaceId) : Option PlaceId :=
  if root.id < sourceBase then
    if root.id < targetBase ∧ root ∉ erasedRoots certificate fn then some root else none
  else
    let reg := root.id - sourceBase
    if (erasedRegisters certificate fn).contains reg then none else some ⟨targetBase + reg⟩

theorem placeImage_of_local (certificate : List ZSTComponent) (fn : FnId)
    (sourceBase targetBase : Nat) (root : PlaceId)
    (localRoot : root.id < sourceBase) (targetLocal : root.id < targetBase) (retained : root ∉ erasedRoots certificate fn) :
    placeImage certificate fn sourceBase targetBase root = some root := by
  simp [placeImage, localRoot, targetLocal, retained]

theorem placeImage_of_register (certificate : List ZSTComponent) (fn : FnId)
    (sourceBase targetBase : Nat) {ty : language.operands.Ty} (reg : SSAValue _ ty)
    (retained : reg.id ∉ erasedRegisters certificate fn) :
    placeImage certificate fn sourceBase targetBase (BIR.register sourceBase reg).logical.root =
      some (BIR.register targetBase reg).logical.root := by
  have bound : ¬ sourceBase + reg.id < sourceBase := by omega
  simp [placeImage, BIR.register, bound, List.contains_eq_mem, retained]

/-- Keep the order of rows while dropping or translating their keys. -/
def projectRows {V : Type} (renumber : PlaceId → Option PlaceId)
    (rows : AList PlaceId V) : AList PlaceId V :=
  rows.filterMap fun (root, value) => (renumber root).map fun name => (name, value)

/-- A predicate at a surviving root sees the same rows, including moved paths. -/
theorem projectRows_any {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) {source target : PlaceId} (predicate : V → Bool)
    (mapped : renumber source = some target)
    (preimage : ∀ key, renumber key = some target → key = source) :
    (projectRows renumber table).any (fun (owner, value) => owner == target && predicate value) =
      table.any (fun (owner, value) => owner == source && predicate value) := by
  induction table with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨owner, value⟩ := row
    by_cases equal : owner = source
    · subst owner
      unfold projectRows at ih ⊢
      simp only [List.filterMap_cons, mapped, Option.map_some, List.any_cons, beq_self_eq_true, ih]
    · have unequal : (owner == source) = false := beq_eq_false_iff_ne.mpr equal
      cases image : renumber owner with
      | none =>
        unfold projectRows at ih ⊢
        simp only [List.filterMap_cons, image, Option.map_none, List.any_cons, unequal,
          Bool.false_and, Bool.false_or, ih]
      | some renamed =>
        have distinct : renamed ≠ target := fun same => equal (preimage owner (same ▸ image))
        have different : (renamed == target) = false := beq_eq_false_iff_ne.mpr distinct
        unfold projectRows at ih ⊢
        simp only [List.filterMap_cons, image, Option.map_some, List.any_cons, unequal, different,
          Bool.false_and, Bool.false_or, ih]

/-- A surviving key has the same membership before and after projection. -/
theorem projectNames_contains (renumber : PlaceId → Option PlaceId)
    (keys : List PlaceId) {source target : PlaceId}
    (mapped : renumber source = some target)
    (preimage : ∀ key, renumber key = some target → key = source) :
    (keys.filterMap renumber).contains target = keys.contains source := by
  apply Bool.eq_iff_iff.mpr
  simp only [List.contains_iff_mem, List.mem_filterMap]
  constructor
  · rintro ⟨key, member, image⟩
    exact preimage key image ▸ member
  · exact fun member => ⟨source, member, mapped⟩

theorem projectRows_erase {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) {root : PlaceId} (omitted : renumber root = none) :
    projectRows renumber (AList.erase table root) = projectRows renumber table := by
  induction table with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨key, value⟩ := row
    by_cases equal : key = root
    · subst key
      simpa [projectRows, AList.erase, omitted] using ih
    · simp only [AList.erase, equal, ↓reduceIte, projectRows, List.filterMap_cons]
      rw [show (List.filterMap _ (AList.erase rest root)) = List.filterMap _ rest from ih]

/-- Removing a surviving slot commutes with projecting its key. -/
theorem projectRows_erase_kept {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) {source target : PlaceId} (mapped : renumber source = some target)
    (preimage : ∀ key, renumber key = some target → key = source) :
    projectRows renumber (AList.erase table source) = AList.erase (projectRows renumber table) target := by
  induction table with
  | nil => rfl
  | cons row tail ih =>
    obtain ⟨key, value⟩ := row
    by_cases same : key = source
    · subst key
      simpa [AList.erase, projectRows, mapped] using ih
    · cases mappedKey : renumber key with
      | none => simpa [AList.erase, projectRows, same, mappedKey] using ih
      | some translated =>
        have distinct : translated ≠ target := fun eq => same (preimage key (eq ▸ mappedKey))
        simp only [AList.erase, same, ↓reduceIte, projectRows, List.filterMap_cons,
          mappedKey, Option.map_some, distinct]
        exact congrArg ((translated, value) :: ·) ih

/-- Erasing the first surviving name takes out the corresponding first
occurrence on the target side. -/
theorem projectNames_erase_kept (renumber : PlaceId → Option PlaceId)
    (keys : List PlaceId) {source target : PlaceId} (mapped : renumber source = some target)
    (preimage : ∀ key, renumber key = some target → key = source) :
    (keys.erase source).filterMap renumber = (keys.filterMap renumber).erase target := by
  induction keys with
  | nil => rfl
  | cons key tail ih =>
    by_cases same : key = source
    · subst key
      simp [mapped]
    · cases mappedKey : renumber key with
      | none => simpa [List.erase_cons, beq_false_of_ne same, mappedKey] using ih
      | some translated =>
        have distinct : translated ≠ target := fun eq => same (preimage key (eq ▸ mappedKey))
        simp [beq_false_of_ne same, beq_false_of_ne distinct, mappedKey, ih]

theorem projectRows_filter_removed {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) {root : PlaceId} (omitted : renumber root = none) :
    projectRows renumber (table.filter (fun item => item.1 != root)) = projectRows renumber table := by
  induction table with
  | nil => rfl
  | cons row rest ih =>
    obtain ⟨key, value⟩ := row
    by_cases equal : key = root
    · subst key
      simpa [projectRows, omitted] using ih
    · simp [projectRows, equal, List.filterMap_cons] at ih ⊢
      rw [ih]

theorem projectValues_erase (renumber : PlaceId → Option PlaceId)
    (values : List PlaceId) {root : PlaceId} (omitted : renumber root = none) :
    (values.erase root).filterMap renumber = values.filterMap renumber := by
  induction values with
  | nil => rfl
  | cons key rest ih =>
    by_cases equal : key = root
    · subst key
      simp [omitted]
    · simp [equal, ih, List.filterMap_cons]

/-- Translate a frame key using the register bases of the original and projected function. -/
def framePlaceImage (certificate : List ZSTComponent) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang) : PlaceId → Option PlaceId :=
  let locals' := locals.filter (fun (root, _) => !(erasedRoots certificate fn).contains root)
  let graph' := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
  placeImage certificate fn (graphBase locals graph) (graphBase locals' graph')

/-- Valid retained materialized names are below both register bases. -/
theorem framePlaceImage_of_local {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {root : PlaceId} {ty}
    (declared : AList.lookup locals root = some ty) (kept : root ∉ erasedRoots certificate fn) :
    framePlaceImage certificate fn locals graph root = some root := by
  apply placeImage_of_local _ _ _ _ _ (local_lt_graphBase (AList.lookup_mem declared)) _ kept
  apply local_lt_graphBase
  exact List.mem_filter.mpr ⟨AList.lookup_mem declared, by simpa [List.contains_eq_mem] using kept⟩

/-- The active (or suspended) frame with certified roots and registers projected away.
The original frame's graph determines the instruction block and register base. -/
def frameImage (certificate : List ZSTComponent) (locals : LocalTypes language.operands.Ty)
    (graph : SSAGraph lang) (block : SSABlock lang)
    (frame : MemoryFrame language.operands.Val) : MemoryFrame language.operands.Val :=
  let renumber := framePlaceImage certificate frame.frame locals graph
  { frame := frame.frame
    block := frame.block
    instruction := projectedPC (fun op => (owner certificate frame.frame op).isNone) block.body frame.instruction
    virtualValues := projectRows renumber frame.virtualValues
    materialized := projectRows renumber frame.materialized
    live := frame.live.filterMap renumber
    initialized := frame.initialized.filterMap renumber
    zeroValues := projectRows renumber frame.zeroValues
    addressIds := projectRows renumber frame.addressIds
    movedFields := projectRows renumber frame.movedFields }

private theorem erased_root_of_single_mention {certificate : List ZSTComponent}
    {fn : FnId} {root : PlaceId} {op : SSAOp lang} {component : ZSTComponent}
    (selected : owner certificate fn op = some component)
    (roots : op.placeRoots = [root]) (defs : op.defs = []) (uses : op.regUses = []) :
    component ∈ certificate ∧ fn = component.fn ∧ root ∈ component.roots ∧
      root ∈ erasedRoots certificate fn := by
  unfold owner at selected
  have included := List.mem_of_find?_eq_some selected
  have found := List.find?_some selected
  obtain ⟨fnEq, mentions⟩ := Bool.and_eq_true_iff.mp found
  have rootMem : root ∈ component.roots := by
    simpa [SSAOp.mentionsZST, roots, defs, uses, List.contains_eq_mem] using mentions
  have erased : root ∈ erasedRoots certificate fn :=
    List.mem_flatMap.mpr ⟨component, List.mem_filter.mpr ⟨included, fnEq⟩, rootMem⟩
  exact ⟨included, (eq_of_beq fnEq).symm, rootMem, erased⟩

private theorem framePlaceImage_omits_root {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {component : ZSTComponent} (checked : ZSTComponentValid language ssa component)
    {fn : FnId} {locals graph} (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    (frame : fn = component.fn) {root : PlaceId} (rootMember : root ∈ component.roots)
    (erased : root ∈ erasedRoots certificate fn) :
    framePlaceImage certificate fn locals graph root = none := by
  obtain ⟨foundLocals, foundGraph, _, stored, _, within⟩ := checked
  rw [← frame, functionFound] at stored
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj stored)
  have rootType := (within.2.2.2.1 root rootMember).1
  have localRoot := local_lt_graphBase (g := graph) (AList.lookup_mem rootType)
  simp [framePlaceImage, placeImage, localRoot, erased]

private def ProjectedEndpoint (certificate : List ZSTComponent) (locals : LocalTypes language.operands.Ty)
    (graph : SSAGraph lang) (block : SSABlock lang) (q next : MemoryRegisters language profile) : Prop :=
  next.instruction = q.instruction + 1 ∧
    frameImage certificate locals graph block next.toMemoryFrame =
      frameImage certificate locals graph block q.toMemoryFrame ∧
    next.bytes = q.bytes ∧ next.callers = q.callers ∧ next.effects = q.effects ∧
    next.ownership = q.ownership ∧ next.nextAddressId = q.nextAddressId ∧
    next.resourceExhausted = q.resourceExhausted

/-- A silent source step advances the source cursor and preserves the projected state. -/
def SourceStutters (certificate : List ZSTComponent) (locals : LocalTypes language.operands.Ty)
    (graph : SSAGraph lang) (block : SSABlock lang) (ssa : SSA lang profile)
    (q : MemoryRegisters language profile) : Prop :=
  ∃ next, (SSA.Execution (language := language)).step ssa q next ∧
    ProjectedEndpoint certificate locals graph block q next

/-- Starting a certified root is silent and preserves the projected frame. -/
theorem begin_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {root : PlaceId} {origin : Origin}
    (fetched : block.body[q.instruction]? = some (.located origin (.beginLifetime root)))
    {component : ZSTComponent}
    (selected : owner certificate q.frame (.located origin (.beginLifetime root) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, rootMember, erased⟩ := erased_root_of_single_mention selected rfl rfl rfl
  obtain ⟨next, safeStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  have beganHere : ∃ started, ssa.regView.metaView.Begins q root started ∧ next = started.advance := ran
  obtain ⟨_, began, _⟩ := beganHere
  have before : rootStatus q root = .dead := by
    simp [rootStatus, List.contains_eq_mem, began.1]
  have actual := (begin_zero_step (valid.1 component member) frame rootMember before origin).2.1 next ran
  rw [actual] at safeStep
  refine ⟨MemoryRegisters.advance ({q with live := root :: q.live} : MemoryRegisters language profile),
    safeStep, rfl, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
  have noName := framePlaceImage_omits_root (valid.1 component member) functionFound frame rootMember erased
  have pc := projectedPC_advance (kept := fun op => (owner certificate q.frame op).isNone) fetched
  simp only [selected, Option.isNone_some, Bool.false_eq_true, ↓reduceIte, Nat.add_zero] at pc
  simp only [frameImage, MemoryRegisters.advance, List.filterMap_cons, noName, pc]


/-- Ending a certified root is an actual silent source step. Reaching the instruction
rules out a backing handle and an installed ownership identity for the erased root. -/
theorem end_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {root : PlaceId} {origin : Origin}
    (fetched : block.body[q.instruction]? = some (.located origin (.endLifetime root)))
    {component : ZSTComponent}
    (selected : owner certificate q.frame (.located origin (.endLifetime root) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, rootMember, erased⟩ := erased_root_of_single_mention selected rfl rfl rfl
  obtain ⟨next, safeStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  have actual := ((end_zero_step_iff (valid.1 component member) reached frame rootMember origin next false).mp ran).2.2.2
  have detached := component_root_not_addressed valid reached erased
  let dead := endedRoot q root
  change next = MemoryRegisters.advance dead at actual
  rw [actual] at safeStep
  refine ⟨MemoryRegisters.advance dead, safeStep, rfl, ?_, rfl, rfl, rfl, ?_, rfl, rfl⟩
  · have noName := framePlaceImage_omits_root (valid.1 component member) functionFound frame rootMember erased
    have pc := projectedPC_advance (kept := fun op => (owner certificate q.frame op).isNone) fetched
    simp only [selected, Option.isNone_some, Bool.false_eq_true, ↓reduceIte, Nat.add_zero] at pc
    simp only [frameImage, MemoryRegisters.advance, dead, endedRoot, pc, projectRows_erase _ _ noName,
      projectValues_erase _ _ noName, projectRows_filter_removed _ _ noName]
  · simp only [MemoryRegisters.advance_ownership, dead, endedRoot, detached]

private def markZeroRoot (q : MemoryRegisters language profile) (root : PlaceId)
    (value : language.operands.Val) : MemoryRegisters language profile :=
  {q with
    initialized := if q.initialized.contains root then q.initialized else root :: q.initialized
    movedFields := q.movedFields.filter (fun row => row.1 != root)
    zeroValues := (root, value) :: AList.erase q.zeroValues root}

private theorem zero_write_endpoint {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {value : language.operands.Val}
    (zero : memory.zeroRoot q.frame root = true)
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.writeValue q (ty := ty) ⟨⟨root, []⟩, .materialized⟩ value = some next) :
    next = markZeroRoot q root value := by
  simp only [Memory.writeValue] at ran
  split at ran
  · cases ran
  · obtain ⟨owners, _, placed⟩ := Option.bind_eq_some_iff.mp ran
    let place : MemoryPlace _ ty := ⟨⟨root, []⟩, .materialized⟩
    have unchanged : (Memory.markWritten q place owners).ownership = q.ownership := by
      change (match AList.lookup q.addressIds root with | none => q.ownership | some id => _) = _
      rw [detached]
    simp only [Memory.markWritten, List.isEmpty_nil, ↓reduceIte, zero, Memory.replaceLocal,
      Bind.bind, Option.bind, pure, Pure.pure, List.isPrefixOf_nil_left, Bool.not_true,
      Bool.or_false] at placed
    have endpoint := (Option.some.inj placed).symm
    change next = {q with
      initialized := if q.initialized.contains root then q.initialized else root :: q.initialized
      movedFields := q.movedFields.filter (fun row => row.1 != root)
      zeroValues := (root, value) :: AList.erase q.zeroValues root
      ownership := (Memory.markWritten q place owners).ownership} at endpoint
    rw [unchanged] at endpoint
    exact endpoint

private def startZeroRoot (q : MemoryRegisters language profile) (root : PlaceId) : MemoryRegisters language profile :=
  {q with live := if q.live.contains root then q.live else root :: q.live}

private theorem zero_param_endpoint {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {layout : Layout} {value : language.operands.Val}
    (materialized : memory.classAt q.frame root = some .materialized)
    (declared : memory.layoutAt q.frame root = some layout) (empty : layout.size = 0)
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.ParamOutcome [⟨ty, ⟨⟨root, []⟩, .materialized⟩⟩] [value] q next false) :
    next = markZeroRoot (startZeroRoot q root) root value := by
  change memory.WriteParams [⟨ty, ⟨⟨root, []⟩, .materialized⟩⟩] [value] q next false at ran
  cases ran with
  | @cons _ _ _ _ _ _ started stored _ _ _ starts written tail =>
    cases tail
    have which : started = startZeroRoot q root := by
      by_cases live : q.live.contains root = true
      · simpa only [startZeroRoot, live, ↓reduceIte] using starts
      · simp only [live] at starts
        rcases starts.2 with ⟨cls, _⟩ | ⟨_, other, found, shape⟩
        · cases cls.symm.trans materialized
        · have same := Option.some.inj (found.symm.trans declared)
          subst other
          rcases shape with ⟨_, rfl⟩ | ⟨positive, _⟩
          · simp only [startZeroRoot, live]
            rfl
          · omega
    rw [which] at written
    have zeroHere : memory.zeroRoot q.frame root = true := by
      simp [Memory.zeroRoot, declared, empty]
    exact zero_write_endpoint zeroHere detached written.2.2.1


private theorem projectRows_cons_removed {V : Type} (renumber : PlaceId → Option PlaceId)
    (rows : AList PlaceId V) {root : PlaceId} {value : V} (omitted : renumber root = none) :
    projectRows renumber ((root, value) :: rows) = projectRows renumber rows := by
  simp [projectRows, omitted]

/-- The checked empty construction is a silent source step. This uses the actual
post-operation store and the actual whole-root destination write. -/
theorem constructor_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {root : PlaceId} {origin : Origin} {opcode : Operator} {ty : language.operands.Ty}
    {operator : lang.operation opcode [] ty}
    (fetched : block.body[q.instruction]? = some (.located origin (.op (.place ⟨root, []⟩) operator .nil [] [])))
    {component : ZSTComponent}
    (selected : owner certificate q.frame
      (.located origin (.op (.place ⟨root, []⟩) operator .nil [] []) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, rootMember, erased⟩ := erased_root_of_single_mention selected rfl rfl rfl
  let raw : SSAOp lang := .located origin (.op (.place ⟨root, []⟩) operator .nil [] [])
  have mentioned : raw.mentionsZST component = true := by
    have checked : owner certificate q.frame raw = some component := selected
    unfold owner at checked
    have hit := List.find?_some checked
    exact (Bool.and_eq_true_iff.mp hit).2
  have recognized : language.zeroSizedConstructor ssa.declarations opcode [] ty = true := by
    obtain ⟨localTypes, currentGraph, nominal, found, _, cert⟩ := valid.1 component member
    rw [← frame, functionFound] at found
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
    have action := (cert.2.2.2.2.1 block (List.mem_of_find?_eq_some blockFound)).2.1
      raw (List.mem_of_getElem? fetched) mentioned
    simp [raw, zstAction] at action
    exact action.2
  obtain ⟨next, sourceStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  obtain ⟨unit, _, equivalent⟩ :=
    constructor_zero_step_iff (view := ssa.regView) operator recognized root origin
  obtain ⟨stored, placed, advanced⟩ := (equivalent q next false).mp ran
  rw [reachable_ownPhysicalStore (view := ssa.regView)
    (show registerExecution.finite ssa.regView q from reached)] at placed
  obtain ⟨_, layout, _, classified, declared, empty⟩ := componentRoot_metadata (valid.1 component member) rootMember
  rw [← frame] at classified declared
  have detached := component_root_not_addressed valid reached erased
  have saved := zero_param_endpoint classified declared empty detached placed
  rw [advanced, saved] at sourceStep
  refine ⟨MemoryRegisters.advance (markZeroRoot (startZeroRoot q root) root unit), sourceStep,
    rfl, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
  have noName := framePlaceImage_omits_root (valid.1 component member) functionFound frame rootMember erased
  have pc := projectedPC_advance (kept := fun op => (owner certificate q.frame op).isNone) fetched
  simp only [selected, Option.isNone_some, Bool.false_eq_true, ↓reduceIte, Nat.add_zero] at pc
  simp only [frameImage, MemoryRegisters.advance, markZeroRoot, startZeroRoot, pc, projectRows_erase _ _ noName,
    projectRows_filter_removed _ _ noName, projectRows_cons_removed _ _ noName]
  by_cases live : q.live.contains root = true <;> by_cases initialized : q.initialized.contains root = true <;>
    simp only [live, initialized, Bool.false_eq_true, ↓reduceIte, List.filterMap_cons, noName]

/-- State after consuming an unaddressed whole-place operand. -/
def forgetWholeRead (state : MemoryRegisters language profile) (root : PlaceId) :
    MemoryRegisters language profile :=
  {state with initialized := state.initialized.erase root
              virtualValues := AList.erase state.virtualValues root
              zeroValues := AList.erase state.zeroValues root}

private theorem whole_move_endpoint {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {storage : StorageClass} {value : language.operands.Val}
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.readValue q (.move (ty := ty) ⟨⟨root, []⟩, storage⟩) = some (value, read)) :
    read = forgetWholeRead q root := by
  simp only [Memory.readValue, Bind.bind, Option.bind] at ran
  split at ran
  · contradiction
  · split at ran
    · contradiction
    · cases hload : memory.loadValue q (ty := ty) ⟨⟨root, []⟩, storage⟩ <;> simp only [hload] at ran
      · contradiction
      · have actual := (Prod.mk.inj (Option.some.inj ran)).2.symm
        change read = {q with
          ownership := (match AList.lookup q.addressIds root with | none => q.ownership | some id => _)
          initialized := q.initialized.erase root
          virtualValues := AList.erase q.virtualValues root
          zeroValues := AList.erase q.zeroValues root} at actual
        rw [detached] at actual
        exact actual

/-- A detached whole-place move changes only the value and initialization tables. -/
theorem readWholeMove {memory : Memory lang profile} {q : MemoryRegisters language profile}
    {ty : language.operands.Ty} {root : PlaceId} {storage : StorageClass}
    (detached : AList.lookup q.addressIds root = none) :
    let place : MemoryPlace _ ty := ⟨⟨root, []⟩, storage⟩
    let owner := memory.ownerView q root ty .owned
    memory.readValue q (.move place) = do
      let _ ← Own.move owner.1 owner.2
      let value ← memory.loadValue q place
      return (value, forgetWholeRead q root) := by
  dsimp only
  simp only [Memory.readValue]
  cases permission : Own.move (memory.ownerView q root ty .owned).1
      (memory.ownerView q root ty .owned).2 with
  | none => rfl
  | some owners =>
    cases loaded : memory.loadValue q (ty := ty) ⟨⟨root, []⟩, storage⟩ with
    | none => rfl
    | some value =>
      change some (value, {q with
        ownership := (match AList.lookup q.addressIds root with | none => q.ownership | some id => _)
        initialized := q.initialized.erase root
        virtualValues := AList.erase q.virtualValues root
        zeroValues := AList.erase q.zeroValues root}) = _
      rw [detached]
      rfl

private theorem erased_read_endpoint {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {storage : StorageClass} {value : language.operands.Val}
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.readValue q (ty := ty)
      (if language.operands.isCopy ty then .copy ⟨⟨root, []⟩, storage⟩ else .move ⟨⟨root, []⟩, storage⟩) =
        some (value, read)) :
    read = q ∨ read = forgetWholeRead q root := by
  split at ran
  · exact .inl ((Memory.copyRead_iff memory q _ _ _).mp ran).2.2.2
  · exact .inr (whole_move_endpoint detached ran)

private theorem frameImage_forgetWholeRead {certificate : List ZSTComponent}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {block : SSABlock lang} (q : MemoryRegisters language profile) {root : PlaceId}
    (omitted : framePlaceImage certificate q.frame locals graph root = none) :
    frameImage certificate locals graph block (forgetWholeRead q root).toMemoryFrame =
      frameImage certificate locals graph block q.toMemoryFrame := by
  simp only [frameImage, forgetWholeRead, projectRows_erase _ _ omitted, projectValues_erase _ _ omitted]

private theorem frameImage_omits_register {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {ty : language.operands.Ty} {reg : SSAValue _ ty}
    (erased : reg.id ∈ erasedRegisters certificate fn) :
    framePlaceImage certificate fn locals graph (BIR.register (graphBase locals graph) reg).logical.root = none := by
  have bound : ¬ graphBase locals graph + reg.id < graphBase locals graph := by omega
  simp [framePlaceImage, placeImage, BIR.register, bound, List.contains_eq_mem, erased]

private def markVirtualRoot (q : MemoryRegisters language profile) (root : PlaceId)
    (value : language.operands.Val) : MemoryRegisters language profile :=
  {q with
    initialized := if q.initialized.contains root then q.initialized else root :: q.initialized
    movedFields := q.movedFields.filter (fun row => row.1 != root)
    virtualValues := (root, value) :: AList.erase q.virtualValues root}

private theorem virtual_write_endpoint {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {value : language.operands.Val}
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.writeValue q (ty := ty) ⟨⟨root, []⟩, .virtual⟩ value = some next) :
    next = markVirtualRoot q root value := by
  simp only [Memory.writeValue] at ran
  split at ran
  · cases ran
  · obtain ⟨owners, _, placed⟩ := Option.bind_eq_some_iff.mp ran
    let place : MemoryPlace _ ty := ⟨⟨root, []⟩, .virtual⟩
    have unchanged : (Memory.markWritten q place owners).ownership = q.ownership := by
      change (match AList.lookup q.addressIds root with | none => q.ownership | some id => _) = _
      rw [detached]
    simp only [Memory.markWritten, List.isEmpty_nil, ↓reduceIte, Memory.replaceLocal,
      Bind.bind, Option.bind, pure, Pure.pure, List.isPrefixOf_nil_left, Bool.not_true,
      Bool.or_false] at placed
    have endpoint := (Option.some.inj placed).symm
    change next = {q with
      initialized := if q.initialized.contains root then q.initialized else root :: q.initialized
      movedFields := q.movedFields.filter (fun row => row.1 != root)
      virtualValues := (root, value) :: AList.erase q.virtualValues root
      ownership := (Memory.markWritten q place owners).ownership} at endpoint
    rw [unchanged] at endpoint
    exact endpoint

private theorem virtual_param_endpoint {memory : Memory lang profile}
    {q next : MemoryRegisters language profile} {ty : language.operands.Ty}
    {root : PlaceId} {value : language.operands.Val}
    (virtual : memory.classAt q.frame root = some .virtual)
    (detached : AList.lookup q.addressIds root = none)
    (ran : memory.ParamOutcome [⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩] [value] q next false) :
    next = markVirtualRoot (startZeroRoot q root) root value := by
  change memory.WriteParams [⟨ty, ⟨⟨root, []⟩, .virtual⟩⟩] [value] q next false at ran
  cases ran with
  | @cons _ _ _ _ _ _ started stored _ _ _ starts written tail =>
    cases tail
    have which : started = startZeroRoot q root := by
      by_cases live : q.live.contains root = true
      · simpa only [startZeroRoot, live, ↓reduceIte] using starts
      · simp only [live] at starts
        rcases starts.2 with ⟨_, rfl⟩ | ⟨cls, _, _, _⟩
        · simp only [startZeroRoot, live]
          rfl
        · cases cls.symm.trans virtual
    rw [which] at written
    exact virtual_write_endpoint detached written.2.2.1

private theorem frameImage_markVirtualRoot {certificate : List ZSTComponent}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {block : SSABlock lang} (q : MemoryRegisters language profile) {root : PlaceId}
    (value : language.operands.Val) (omitted : framePlaceImage certificate q.frame locals graph root = none) :
    frameImage certificate locals graph block (markVirtualRoot (startZeroRoot q root) root value).toMemoryFrame =
      frameImage certificate locals graph block q.toMemoryFrame := by
  simp only [frameImage, markVirtualRoot, startZeroRoot, projectRows_erase _ _ omitted,
    projectRows_filter_removed _ _ omitted, projectRows_cons_removed _ _ omitted]
  by_cases live : q.live.contains root = true <;> by_cases initialized : q.initialized.contains root = true <;>
    simp only [live, initialized, Bool.false_eq_true, ↓reduceIte, List.filterMap_cons, omitted]

private theorem frameImage_markZeroRoot {certificate : List ZSTComponent}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {block : SSABlock lang} (q : MemoryRegisters language profile) {root : PlaceId}
    (value : language.operands.Val) (omitted : framePlaceImage certificate q.frame locals graph root = none) :
    frameImage certificate locals graph block (markZeroRoot q root value).toMemoryFrame =
      frameImage certificate locals graph block q.toMemoryFrame := by
  simp only [frameImage, markZeroRoot, projectRows_erase _ _ omitted,
    projectRows_filter_removed _ _ omitted, projectRows_cons_removed _ _ omitted]
  by_cases initialized : q.initialized.contains root = true <;>
    simp only [initialized, Bool.false_eq_true, ↓reduceIte, List.filterMap_cons, omitted]

private theorem frameImage_advance_erased {certificate : List ZSTComponent}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {block : SSABlock lang}
    (q : MemoryRegisters language profile) {op : SSAOp lang} {component : ZSTComponent}
    (fetched : block.body[q.instruction]? = some op) (selected : owner certificate q.frame op = some component) :
    frameImage certificate locals graph block q.advance.toMemoryFrame =
      frameImage certificate locals graph block q.toMemoryFrame := by
  have pc := projectedPC_advance (kept := fun instruction => (owner certificate q.frame instruction).isNone) fetched
  simp only [selected, Option.isNone_some, Bool.false_eq_true, ↓reduceIte, Nat.add_zero] at pc
  simp only [frameImage, MemoryRegisters.advance, pc]

/-- The selected owner supplies an applicable action for the actual stored operation. -/
theorem checked_action {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList) {op : SSAOp lang}
    (fetched : op ∈ block.body) {component : ZSTComponent}
    (selected : owner certificate fn op = some component) :
    component ∈ certificate ∧ fn = component.fn ∧
      ∃ ty, (zstAction language ssa.declarations ty component op).isSome = true := by
  unfold owner at selected
  have member := List.mem_of_find?_eq_some selected
  have found := List.find?_some selected
  obtain ⟨frame, mentions⟩ := Bool.and_eq_true_iff.mp found
  have equal : fn = component.fn := (eq_of_beq frame).symm
  obtain ⟨locals', graph', ty, found, _, checked⟩ := valid.1 component member
  rw [← equal, functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  exact ⟨member, equal, ty, (checked.2.2.2.2.1 block blockFound).2.1 op fetched mentions⟩

private theorem selected_root {certificate : List ZSTComponent} {fn : FnId} {component : ZSTComponent}
    (member : component ∈ certificate) (frame : fn = component.fn) {root : PlaceId}
    (present : root ∈ component.roots) : root ∈ erasedRoots certificate fn :=
  List.mem_flatMap.mpr ⟨component, List.mem_filter.mpr ⟨member, beq_iff_eq.mpr frame.symm⟩, present⟩

private theorem selected_register {certificate : List ZSTComponent} {fn : FnId} {component : ZSTComponent}
    (member : component ∈ certificate) (frame : fn = component.fn) {reg : Nat}
    (present : reg ∈ component.values) : reg ∈ erasedRegisters certificate fn :=
  List.mem_flatMap.mpr ⟨component, List.mem_filter.mpr ⟨member, beq_iff_eq.mpr frame.symm⟩, present⟩

private theorem read_class {memory : Memory lang profile}
    {q read : MemoryRegisters language profile} {ty : language.operands.Ty}
    {place : MemoryPlace _ ty} {value : language.operands.Val}
    (ran : memory.readValue q (if language.operands.isCopy ty then .copy place else .move place) =
      some (value, read)) :
    memory.classAt q.frame place.logical.root = some place.storage := by
  have loaded : (memory.loadValue q place).isSome = true := by
    split at ran
    · rw [((Memory.copyRead_iff memory q place value read).mp ran).2.2.1]
      rfl
    · exact ((Memory.moveRead_iff memory q place).mp (by rw [ran]; rfl)).2
  unfold Memory.loadValue at loaded
  split at loaded
  · unfold Memory.loadBacking at loaded
    split at loaded
    · simp at loaded
    · rename_i ok
      have valid : memory.validPlace q place = true := by simpa using ok
      letI := language.typeDecidableEq
      exact (of_decide_eq_true valid).1
  · simp at loaded

private theorem empty_destructure_endpoint {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {q next : MemoryRegisters language profile} {locals : LocalTypes language.operands.Ty}
    {graph : SSAGraph lang} {block : SSABlock lang} {origin : Origin} {op : SSAOp lang}
    {component : ZSTComponent} {ty : language.operands.Ty} {root : PlaceId} {storage : StorageClass}
    (fetched : block.body[q.instruction]? = some op) (selected : owner certificate q.frame op = some component)
    (ran : ssa.regView.opStep q next
      (.located origin (.destructure (ty := ty) ⟨⟨root, []⟩, storage⟩ [])) false)
    (omitted : framePlaceImage certificate q.frame locals graph root = none)
    (detached : ssa.regView.metaView.classAt q.frame root = some storage → AList.lookup q.addressIds root = none) :
    ProjectedEndpoint certificate locals graph block q next := by
  obtain ⟨value, read, fields, stored, readDone, _, fieldValues, placed, final⟩ := ran
  change some [] = some fields at fieldValues
  cases Option.some.inj fieldValues
  change ssa.regView.metaView.WriteParams [] [] read stored false at placed
  cases placed
  rcases erased_read_endpoint (detached (read_class readDone)) readDone with rfl | rfl
  · subst next
    exact ⟨rfl, frameImage_advance_erased _ fetched selected,
      rfl, rfl, rfl, rfl, rfl, rfl⟩
  · subst next
    let cursor := forgetWholeRead q root
    have before : frameImage certificate locals graph block cursor.toMemoryFrame =
        frameImage certificate locals graph block q.toMemoryFrame :=
      frameImage_forgetWholeRead q omitted
    exact ⟨rfl, (frameImage_advance_erased cursor fetched selected).trans before,
      rfl, rfl, rfl, rfl, rfl, rfl⟩

/-- An erased empty destructure of a materialized root preserves the frame image
and physical state through the actual read and empty placement. -/
theorem destructRoot_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {ty : language.operands.Ty} {root : PlaceId} {origin : Origin}
    (fetched : block.body[q.instruction]? =
      some (.located origin (.destructure (ty := ty) (.materialized ⟨root, []⟩) [])))
    {component : ZSTComponent}
    (selected : owner certificate q.frame
      (.located origin (.destructure (ty := ty) (.materialized ⟨root, []⟩) []) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, rootMember, erased⟩ := erased_root_of_single_mention selected rfl rfl rfl
  obtain ⟨next, sourceStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  exact ⟨next, sourceStep, empty_destructure_endpoint fetched selected ran
    (framePlaceImage_omits_root (valid.1 component member) functionFound frame rootMember erased)
    (fun _ => component_root_not_addressed valid reached erased)⟩

/-- An erased empty destructure of a register derives its storage class from the
actual read, then projects away its endpoint. -/
theorem destructToken_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {ty : language.operands.Ty} {reg : SSAValue _ ty} {origin : Origin}
    (fetched : block.body[q.instruction]? = some (.located origin (.destructure (.register reg) [])))
    {component : ZSTComponent}
    (selected : owner certificate q.frame
      (.located origin (.destructure (.register reg) []) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, nominal, action⟩ := checked_action valid functionFound
    (List.mem_of_find?_eq_some blockFound) (List.mem_of_getElem? fetched) selected
  have registerMember : reg.id ∈ component.values := by
    by_cases present : reg.id ∈ component.values
    · exact present
    · simp [zstAction, List.contains_eq_mem, present] at action
  obtain ⟨next, sourceStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  exact ⟨next, sourceStep, empty_destructure_endpoint fetched selected ran
    (frameImage_omits_register (selected_register member frame registerMember))
    (virtual_not_addressed (show registerExecution.finite ssa.regView q from reached))⟩

/-- An erased whole-root move follows the actual materialized read, the virtual
register start and write, and the decoded instruction advance. -/
theorem load_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {ty : language.operands.Ty} {reg : SSAValue _ ty} {root : PlaceId} {site : CFGSite}
    (fetched : block.body[q.instruction]? = some (.synthetic site (.load .move reg ⟨root, []⟩)))
    {component : ZSTComponent}
    (selected : owner certificate q.frame
      (.synthetic site (.load .move reg ⟨root, []⟩) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  have inBlock := List.mem_of_find?_eq_some blockFound
  have inBody := List.mem_of_getElem? fetched
  obtain ⟨member, frame, nominal, action⟩ := checked_action valid functionFound inBlock inBody selected
  have participants : root ∈ component.roots ∧ reg.id ∈ component.values := by
    by_cases rootMember : root ∈ component.roots <;> by_cases regMember : reg.id ∈ component.values <;>
      simp [zstAction, List.contains_eq_mem, rootMember, regMember] at action ⊢
  have rootErased := selected_root member frame participants.1
  have regErased := selected_register member frame participants.2
  have rootOmitted := framePlaceImage_omits_root (valid.1 component member) functionFound frame
    participants.1 rootErased
  have regOmitted := frameImage_omits_register (locals := locals) (graph := graph) (reg := reg) regErased
  have defined : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨block, inBlock, List.mem_append_right _
      (List.mem_flatMap.mpr ⟨_, inBody, List.mem_cons_self⟩)⟩
  have virtual := Concrete.Memory.SSARenaming.registerClass_of_def functionFound defined
  have detached := virtual_not_addressed
    (show registerExecution.finite ssa.regView q from reached) virtual
  obtain ⟨next, sourceStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  obtain ⟨value, read, stored, readDone, placed, final⟩ := ran
  have finishedRead := whole_move_endpoint (component_root_not_addressed valid reached rootErased) readDone
  subst read
  let read := forgetWholeRead q root
  let regRoot := (BIR.register (graphBase locals graph) reg).logical.root
  have saved := virtual_param_endpoint (q := read) (root := regRoot) virtual detached placed
  subst stored
  subst next
  let written := markVirtualRoot (startZeroRoot read regRoot) regRoot value
  refine ⟨_, sourceStep, rfl, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
  exact (frameImage_advance_erased written fetched selected).trans
    ((frameImage_markVirtualRoot read value regOmitted).trans (frameImage_forgetWholeRead q rootOmitted))

/-- An erased store follows the actual virtual read and the materialized
zero-value write. The source type selects copy or move in the real decoder. -/
theorem store_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {ty : language.operands.Ty} {reg : SSAValue _ ty} {root : PlaceId} {origin : Origin}
    (fetched : block.body[q.instruction]? = some (.located origin (.assign ⟨root, []⟩ (.value reg))))
    {component : ZSTComponent}
    (selected : owner certificate q.frame
      (.located origin (.assign ⟨root, []⟩ (.value reg)) : SSAOp lang) = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨member, frame, nominal, action⟩ := checked_action valid functionFound
    (List.mem_of_find?_eq_some blockFound) (List.mem_of_getElem? fetched) selected
  have participants : root ∈ component.roots ∧ reg.id ∈ component.values := by
    by_cases rootMember : root ∈ component.roots <;> by_cases regMember : reg.id ∈ component.values <;>
      simp [zstAction, List.contains_eq_mem, rootMember, regMember] at action ⊢
  have rootErased := selected_root member frame participants.1
  have regErased := selected_register member frame participants.2
  have rootOmitted := framePlaceImage_omits_root (valid.1 component member) functionFound frame
    participants.1 rootErased
  have regOmitted := frameImage_omits_register (locals := locals) (graph := graph) (reg := reg) regErased
  obtain ⟨_, layout, _, _, declared, empty⟩ := componentRoot_metadata (valid.1 component member) participants.1
  rw [← frame] at declared
  obtain ⟨next, sourceStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  obtain ⟨value, read, written, readDone, writtenDone, final⟩ := ran
  let regRoot := (BIR.register (graphBase locals graph) reg).logical.root
  change ssa.regView.metaView.readValue q (ty := ty)
    (if language.operands.isCopy ty then .copy ⟨⟨regRoot, []⟩, .virtual⟩
      else .move ⟨⟨regRoot, []⟩, .virtual⟩) = some (value, read) at readDone
  have detached := virtual_not_addressed
    (show registerExecution.finite ssa.regView q from reached) (read_class readDone)
  have detachedRoot := component_root_not_addressed valid reached rootErased
  have zero : ssa.regView.metaView.zeroRoot q.frame root = true := by
    simp [Memory.zeroRoot, declared, empty]
  rcases erased_read_endpoint detached readDone with same | moved
  · subst read
    have saved := zero_write_endpoint zero detachedRoot writtenDone.2.2.1
    subst written
    subst next
    refine ⟨_, sourceStep, rfl, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
    exact (frameImage_advance_erased (markZeroRoot q root value) fetched selected).trans
      (frameImage_markZeroRoot q value rootOmitted)
  · subst read
    let cursor := forgetWholeRead q regRoot
    have saved := zero_write_endpoint (q := cursor) zero detachedRoot writtenDone.2.2.1
    subst written
    subst next
    refine ⟨_, sourceStep, rfl, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
    exact (frameImage_advance_erased (markZeroRoot cursor root value) fetched selected).trans
      ((frameImage_markZeroRoot cursor value rootOmitted).trans (frameImage_forgetWholeRead q regOmitted))

/-- Every certified removed operation is an actual silent step. Its final frame
has the same image as the initial frame at the retained instruction cursor. -/
theorem erased_stutters {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false) {locals graph}
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    {op : SSAOp lang} (fetched : block.body[q.instruction]? = some op)
    {component : ZSTComponent} (selected : owner certificate q.frame op = some component) :
    SourceStutters certificate locals graph block ssa q := by
  obtain ⟨_, _, nominal, action⟩ := checked_action valid functionFound
    (List.mem_of_find?_eq_some blockFound) (List.mem_of_getElem? fetched) selected
  cases op with
  | synthetic site inst =>
    cases inst with
    | transfer => simp [zstAction] at action
    | load mode reg place =>
      obtain ⟨root, path⟩ := place
      cases mode <;> cases path <;> simp [zstAction] at action
      exact load_stutters valid reached safe running functionFound blockFound fetched selected
  | located origin inst =>
    cases inst with
    | beginLifetime => exact begin_stutters valid reached safe running functionFound blockFound fetched selected
    | endLifetime => exact end_stutters valid reached safe running functionFound blockFound fetched selected
    | addWithOverflow => simp [zstAction] at action
    | call => simp [zstAction] at action
    | assign dst src =>
      obtain ⟨root, path⟩ := dst
      cases path <;> cases src <;> simp [zstAction] at action
      exact store_stutters valid reached safe running functionFound blockFound fetched selected
    | destructure src bindings =>
      cases bindings with
      | nil =>
        cases src with
        | register => exact destructToken_stutters valid reached safe running functionFound blockFound fetched selected
        | materialized place =>
          obtain ⟨root, path⟩ := place
          cases path <;> simp [zstAction] at action
          exact destructRoot_stutters valid reached safe running functionFound blockFound fetched selected
      | cons => cases src <;> simp [zstAction] at action
    | op destination operator args checks addresses =>
      cases destination with
      | reg => simp [zstAction] at action
      | place place =>
        obtain ⟨root, path⟩ := place
        cases path <;> cases args <;> cases checks <;> cases addresses <;>
          simp [zstAction] at action
        exact constructor_stutters valid reached safe running functionFound blockFound fetched selected

/-- A reachable safe cursor beyond all fetches is at the actual terminator. -/
theorem atEnd_of_safe_no_fetch {ssa : SSA lang profile}
    {q : MemoryRegisters language profile} {locals : LocalTypes language.operands.Ty}
    {graph : SSAGraph lang} {block : SSABlock lang}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    (running : q.resourceExhausted = false)
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block)
    (noFetch : block.body[q.instruction]? = none) : q.instruction = block.body.length := by
  by_cases atEnd : q.instruction = block.body.length
  · exact atEnd
  · exfalso
    obtain ⟨body, header⟩ := registerView_block_lookup functionFound blockFound
    have noDecoded : (block.body.map (decodeRegOp (graphBase locals graph)))[q.instruction]? = none := by
      simp [noFetch]
    have impossible {next : MemoryRegisters language profile} {exhausting : Bool} :
        ¬ ssa.regView.StepOutcome q next exhausting := by
      intro ran
      obtain ⟨actual, _, located, _, step⟩ := ran
      rw [body] at located
      cases Option.some.inj located
      rw [noDecoded] at step
      exact atEnd (step.1.trans (List.length_map _))
    apply safe q
    refine ⟨reached, ?_, ?_⟩
    · intro next ran
      have executed : ssa.regView.Step q next := ran.2.1
      unfold RegView.Step at executed
      rw [running] at executed
      cases exhausted : next.resourceExhausted <;> simp only [exhausted, Bool.false_eq_true, ↓reduceIte] at executed
      · exact impossible executed
      · obtain ⟨_, _, step⟩ := executed
        exact impossible step
    · intro obs result
      change ssa.regView.hostedResult q = some obs at result
      simp [RegView.hostedResult, RegView.terminalObservation, running, body, header,
        noDecoded, atEnd, hostedOf] at result

/-- A safe source reaches the next retained instruction or the actual terminator
by a finite path of erased instructions. The path preserves the frame image and
all shared machine state. Its rank is the remaining length of the original body. -/
theorem reach_retained_cursor {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (safe : ProgramSafe (SSA.Execution (language := language)) ssa)
    {q : MemoryRegisters language profile} {locals graph} {block : SSABlock lang}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (running : q.resourceExhausted = false)
    (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    (blockFound : graph.blocks.toList.find? (·.id == q.block) = some block) :
    ∃ next, ConcreteSpec.Transition.Steps ((SSA.Execution (language := language)).step ssa) q next ∧
      (next.instruction = block.body.length ∨
        ∃ op, block.body[next.instruction]? = some op ∧ owner certificate next.frame op = none) ∧
      frameImage certificate locals graph block next.toMemoryFrame =
        frameImage certificate locals graph block q.toMemoryFrame ∧
      next.bytes = q.bytes ∧ next.callers = q.callers ∧ next.effects = q.effects ∧
      next.ownership = q.ownership ∧ next.nextAddressId = q.nextAddressId ∧
      next.resourceExhausted = q.resourceExhausted := by
  generalize rankEq : block.body.length - q.instruction = rank
  induction rank using Nat.strongRecOn generalizing q with
  | ind rank recur =>
    cases fetched : block.body[q.instruction]? with
    | none =>
      exact ⟨q, .nil _, .inl (atEnd_of_safe_no_fetch reached safe running functionFound blockFound fetched),
        rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
    | some op =>
      cases selected : owner certificate q.frame op with
      | none => exact ⟨q, .nil _, .inr ⟨op, fetched, selected⟩, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
      | some component =>
        obtain ⟨more, tick, pc, image, bytes, callers, effects, own, addresses, exhausted⟩ :=
          erased_stutters valid reached safe running functionFound blockFound fetched selected
        have frame : more.frame = q.frame := by
          simpa only [frameImage] using congrArg MemoryFrame.frame image
        have blockId : more.block = q.block := by
          simpa only [frameImage] using congrArg MemoryFrame.block image
        have lower : block.body.length - more.instruction < rank := by
          rw [pc, ← rankEq]
          exact skipped_measure_decreases fetched
        obtain ⟨last, path, stopped, image', bytes', callers', effects', own', addresses', exhausted'⟩ :=
          recur _ lower (Concrete.Memory.finite_next reached tick) (exhausted.trans running)
            (frame.symm ▸ functionFound) (blockId.symm ▸ blockFound) rfl
        exact ⟨last, .cons tick path, stopped, image'.trans image, bytes'.trans bytes, callers'.trans callers,
          effects'.trans effects, own'.trans own, addresses'.trans addresses, exhausted'.trans exhausted⟩

/-- A surviving virtual key is translated by the two frame bases. -/
theorem placeImage_virtual_key (certificate : List ZSTComponent) (fn : FnId)
    (sourceBase targetBase : Nat) (root : PlaceId) (virtual : sourceBase ≤ root.id)
    {target : PlaceId} (image : placeImage certificate fn sourceBase targetBase root = some target) :
    target.id = targetBase + (root.id - sourceBase) := by
  unfold placeImage at image
  simp only [Nat.not_lt.mpr virtual, ↓reduceIte] at image
  split at image
  · contradiction
  · exact congrArg PlaceId.id (Option.some.inj image).symm

private theorem framePlaceImage_local_key {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {root target : PlaceId}
    (localBound : root.id < graphBase locals graph)
    (image : framePlaceImage certificate fn locals graph root = some target) :
    target = root ∧
      target.id < graphBase (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1))
        {graph with blocks := graph.blocks.map (eraseBlock certificate fn)} := by
  unfold framePlaceImage placeImage at image
  simp only [localBound, ↓reduceIte] at image
  split at image
  · cases Option.some.inj image
    exact ⟨rfl, ‹_ ∧ _›.1⟩
  · contradiction

/-- Surviving materialized keys remain below the target register base.
The translated register namespace begins at that base, so no surviving keys alias. -/
theorem framePlaceImage_kept_injective {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang} {left right target : PlaceId}
    (leftImage : framePlaceImage certificate fn locals graph left = some target)
    (rightImage : framePlaceImage certificate fn locals graph right = some target) :
    left = right := by
  let base := graphBase locals graph
  let targetBase := graphBase (locals.filter (fun row => !(erasedRoots certificate fn).contains row.1))
    {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
  by_cases leftLocal : left.id < base
  · obtain ⟨leftKey, leftBound⟩ := framePlaceImage_local_key leftLocal leftImage
    by_cases rightLocal : right.id < base
    · obtain ⟨rightKey, _⟩ := framePlaceImage_local_key rightLocal rightImage
      exact leftKey.symm.trans rightKey
    · have h := placeImage_virtual_key certificate fn base targetBase right (Nat.le_of_not_gt rightLocal) rightImage
      change target.id < targetBase at leftBound
      omega

  · have leftKey := placeImage_virtual_key certificate fn base targetBase left (Nat.le_of_not_gt leftLocal) leftImage
    by_cases rightLocal : right.id < base
    · obtain ⟨_, rightBound⟩ := framePlaceImage_local_key rightLocal rightImage
      change target.id < targetBase at rightBound
      omega

    · have rightKey := placeImage_virtual_key certificate fn base targetBase right (Nat.le_of_not_gt rightLocal) rightImage
      have equal : left.id = right.id := by omega
      cases left
      cases right
      exact congrArg PlaceId.mk equal


/-- An image with a unique source key preserves the corresponding table lookup. -/
theorem lookup_projectRows {V : Type} (renumber : PlaceId → Option PlaceId)
    (table : AList PlaceId V) {source target : PlaceId}
    (image : renumber source = some target)
    (only : ∀ row ∈ table, renumber row.1 = some target → row.1 = source) :
    AList.lookup (projectRows renumber table) target = AList.lookup table source := by
  induction table with
  | nil => rfl
  | cons head tail ih =>
    obtain ⟨key, field⟩ := head
    have more := ih (fun row member => only row (List.mem_cons_of_mem _ member))
    by_cases same : key = source
    · subst key
      simp [projectRows, image, AList.lookup]
    · have distinct : renumber key ≠ some target :=
        fun bad => same (only (key, field) List.mem_cons_self bad)
      cases chosen : renumber key with
      | none => simpa [projectRows, chosen, AList.lookup, same] using more
      | some other =>
        have different : other ≠ target := fun same => distinct (chosen.trans (congrArg some same))
        simpa [projectRows, chosen, AList.lookup, same, different] using more

/-- Looking up a surviving name in projected rows yields the original value,
even when keys repeat. -/
theorem framePlaceImage_lookup {V : Type} {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    (table : AList PlaceId V) {source target : PlaceId}
    (image : framePlaceImage certificate fn locals graph source = some target) :
    AList.lookup (projectRows (framePlaceImage certificate fn locals graph) table) target =
      AList.lookup table source :=
  lookup_projectRows _ table image fun _ _ hit => framePlaceImage_kept_injective hit image

#guard_msgs (drop info) in #print axioms erasedRegisters.eq_1

end Concrete.SSA.ZSTErasure
