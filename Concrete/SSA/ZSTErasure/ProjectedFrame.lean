import Concrete.SSA.ZSTErasure.Metadata
import Concrete.SSA.ZSTErasure.StoreKeys
import Concrete.SSA.ZSTErasure.AddressIsolation

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def erasedRegisters (certificate : List ZSTComponent) (fn : FnId) : List Nat :=
  (certificate.filter (·.fn == fn)).flatMap (·.values)

/-- Materialized names retain their original identity. A virtual name is decoded again
at the projected function's register base, with certified register names omitted. -/
def placeImage (certificate : List ZSTComponent) (fn : FnId) (sourceBase targetBase : Nat)
    (root : PlaceId) : Option PlaceId :=
  if root.id < sourceBase then
    if (erasedRoots certificate fn).contains root then none else some root
  else
    let reg := root.id - sourceBase
    if (erasedRegisters certificate fn).contains reg then none else some ⟨targetBase + reg⟩

theorem placeImage_of_local (certificate : List ZSTComponent) (fn : FnId)
    (sourceBase targetBase : Nat) (root : PlaceId)
    (localRoot : root.id < sourceBase) (retained : root ∉ erasedRoots certificate fn) :
    placeImage certificate fn sourceBase targetBase root = some root := by
  simp [placeImage, localRoot, List.contains_eq_mem, retained]

theorem placeImage_of_register (certificate : List ZSTComponent) (fn : FnId)
    (sourceBase targetBase : Nat) {ty : language.operands.Ty} (reg : SSAValue _ ty)
    (retained : reg.id ∉ erasedRegisters certificate fn) :
    placeImage certificate fn sourceBase targetBase (BIR.register sourceBase reg).logical.root =
      some (BIR.register targetBase reg).logical.root := by
  have bound : ¬ sourceBase + reg.id < sourceBase := by omega
  simp [placeImage, BIR.register, bound, List.contains_eq_mem, retained]

private def projectRows {V : Type} (renumber : PlaceId → Option PlaceId)
    (rows : AList PlaceId V) : AList PlaceId V :=
  rows.filterMap fun (root, value) => (renumber root).map fun name => (name, value)

private theorem projectRows_erase {V : Type} (renumber : PlaceId → Option PlaceId)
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

private theorem projectRows_filter_removed {V : Type} (renumber : PlaceId → Option PlaceId)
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

private theorem projectValues_erase (renumber : PlaceId → Option PlaceId)
    (values : List PlaceId) {root : PlaceId} (omitted : renumber root = none) :
    (values.erase root).filterMap renumber = values.filterMap renumber := by
  induction values with
  | nil => rfl
  | cons key rest ih =>
    by_cases equal : key = root
    · subst key
      simp [omitted]
    · simp [equal, ih, List.filterMap_cons]

private def framePlaceImage (certificate : List ZSTComponent) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang) : PlaceId → Option PlaceId :=
  let locals' := locals.filter (fun (root, _) => !(erasedRoots certificate fn).contains root)
  let graph' := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
  placeImage certificate fn (graphBase locals graph) (graphBase locals' graph')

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
  simp [framePlaceImage, placeImage, localRoot, List.contains_eq_mem, erased]

/-- Starting a certified root is an actual silent source step. The source step is
obtained from program safety, and every projected frame field agrees at the endpoint. -/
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
    ∃ next, (SSA.Execution (language := language)).step ssa q next ∧
      frameImage certificate locals graph block next.toMemoryFrame =
        frameImage certificate locals graph block q.toMemoryFrame ∧
      next.bytes = q.bytes ∧ next.callers = q.callers ∧ next.effects = q.effects ∧
      next.ownership = q.ownership ∧ next.nextAddressId = q.nextAddressId ∧
      next.resourceExhausted = q.resourceExhausted := by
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
    safeStep, ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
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
    ∃ next, (SSA.Execution (language := language)).step ssa q next ∧
      frameImage certificate locals graph block next.toMemoryFrame =
        frameImage certificate locals graph block q.toMemoryFrame ∧
      next.bytes = q.bytes ∧ next.callers = q.callers ∧ next.effects = q.effects ∧
      next.ownership = q.ownership ∧ next.nextAddressId = q.nextAddressId ∧
      next.resourceExhausted = q.resourceExhausted := by
  obtain ⟨member, frame, rootMember, erased⟩ := erased_root_of_single_mention selected rfl rfl rfl
  obtain ⟨next, safeStep, ran⟩ :=
    source_step_at_erased_fetch valid reached safe running functionFound blockFound fetched selected
  have actual := ((end_zero_step_iff (valid.1 component member) reached frame rootMember origin next false).mp ran).2.2.2
  have detached := component_root_not_addressed valid reached erased
  let dead := endedRoot q root
  change next = MemoryRegisters.advance dead at actual
  rw [actual] at safeStep
  refine ⟨MemoryRegisters.advance dead, safeStep, ?_, rfl, rfl, rfl, ?_, rfl, rfl⟩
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
    ∃ next, (SSA.Execution (language := language)).step ssa q next ∧
      frameImage certificate locals graph block next.toMemoryFrame =
        frameImage certificate locals graph block q.toMemoryFrame ∧
      next.bytes = q.bytes ∧ next.callers = q.callers ∧ next.effects = q.effects ∧
      next.ownership = q.ownership ∧ next.nextAddressId = q.nextAddressId ∧
      next.resourceExhausted = q.resourceExhausted := by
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
    ?_, rfl, rfl, rfl, rfl, rfl, rfl⟩
  have noName := framePlaceImage_omits_root (valid.1 component member) functionFound frame rootMember erased
  have pc := projectedPC_advance (kept := fun op => (owner certificate q.frame op).isNone) fetched
  simp only [selected, Option.isNone_some, Bool.false_eq_true, ↓reduceIte, Nat.add_zero] at pc
  simp only [frameImage, MemoryRegisters.advance, markZeroRoot, startZeroRoot, pc, projectRows_erase _ _ noName,
    projectRows_filter_removed _ _ noName, projectRows_cons_removed _ _ noName]
  by_cases live : q.live.contains root = true <;> by_cases initialized : q.initialized.contains root = true <;>
    simp only [live, initialized, Bool.false_eq_true, ↓reduceIte, List.filterMap_cons, noName]

end Concrete.SSA.ZSTErasure
