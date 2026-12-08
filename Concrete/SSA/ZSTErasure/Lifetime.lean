import Concrete.SSA.ZSTErasure.Projection
import Concrete.Memory.SSARenamingSim.Frames

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Metadata a certified materialized root actually has in the decoded register view. -/
theorem componentRoot_metadata {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {root : PlaceId}
    (member : root ∈ component.roots) :
    ∃ ty layout,
      ssa.regView.metaView.rootType component.fn root = some ty ∧
      ssa.regView.metaView.classAt component.fn root = some .materialized ∧
      ssa.regView.metaView.layoutAt component.fn root = some layout ∧ layout.size = 0 := by
  obtain ⟨locals, graph, ty, functionFound, _, validIn⟩ := valid
  obtain ⟨localType, layout, layoutFound, empty⟩ := validIn.2.2.2.1 root member
  exact ⟨ty, layout, Concrete.Memory.SSARenaming.registerType_of_local functionFound localType,
    Concrete.Memory.SSARenaming.registerClass_of_local functionFound localType, layoutFound, empty⟩

/-- The decoded frame of a reachable certified root stores no physical backing handle. -/
theorem componentRoot_unbacked {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (frame : q.frame = component.fn) {root : PlaceId} (member : root ∈ component.roots) :
    AList.lookup q.materialized root = none := by
  obtain ⟨_, layout, _, _, found, empty⟩ := componentRoot_metadata valid member
  rw [← frame] at found
  have resident := Concrete.Memory.register_reachable_residentHandles
    (rv := ssa.regView) (show registerExecution.finite ssa.regView q from reached)
  exact Concrete.Memory.SSARenaming.FrameResident.zeroUnbacked resident.active root layout found empty

/-- The observable portion of the replay typestate, read from the actual memory state.
Only these three cases arise for a component's materialized roots. -/
def rootStatus (q : MemoryRegisters language profile) (root : PlaceId) : ZSTRootState :=
  if q.live.contains root then
    if q.initialized.contains root then .initialized else .uninitialized
  else .dead

/-- A certified zero-byte begin always takes the allocation-free branch of the real step. -/
theorem begin_zero_step {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {q : MemoryRegisters language profile}
    (frame : q.frame = component.fn) {root : PlaceId} (member : root ∈ component.roots)
    (state : rootStatus q root = .dead) (origin : Origin) :
    let view := ssa.regView
    let started : MemoryRegisters language profile := {q with live := root :: q.live}
    view.opStep q started.advance (.located origin (.beginLifetime root)) false ∧
    (∀ next, view.opStep q next (.located origin (.beginLifetime root)) false →
      next = started.advance) ∧
    (∀ next, ¬ view.opStep q next (.located origin (.beginLifetime root)) true) := by
  have fresh : root ∉ q.live := by
    intro live
    have h : q.live.contains root = true := List.contains_iff_mem.mpr live
    simp only [rootStatus, h, ↓reduceIte] at state
    split at state <;> cases state
  obtain ⟨_, layout, _, materialized, actual, empty⟩ := componentRoot_metadata valid member
  rw [← frame] at actual materialized
  let view := ssa.regView
  let started : MemoryRegisters language profile := {q with live := root :: q.live}
  have start : view.metaView.Begins q root started :=
    ⟨fresh, .inr ⟨materialized, layout, actual, .inl ⟨empty, rfl⟩⟩⟩
  refine ⟨⟨started, start, rfl⟩, ?_, fun _ exhausted => exhausted.unavailable ⟨started, start⟩⟩
  rintro next ⟨result, began, rfl⟩
  rcases began.2 with ⟨virtual, _⟩ | ⟨_, foundLayout, found, hl⟩
  · cases virtual.symm.trans materialized
  · have eq := Option.some.inj (found.symm.trans actual)
    subst foundLayout
    rcases hl with ⟨_, rfl⟩ | ⟨nonempty, _⟩
    · rfl
    · omega

private theorem action_noTrap {view : RegView lang profile} {q : MemoryRegisters language profile}
    {env : Declarations} {ty : language.operands.Ty} {component : ZSTComponent}
    {base : Nat} {op : SSAOp lang} (action : (zstAction language env ty component op).isSome = true) :
    view.opTrap q (decodeRegOp base op) = none := by
  cases op with
  | synthetic _ inst => cases inst <;> rfl
  | located origin inst =>
    cases inst with
    | call => simp [zstAction] at action
    | op target opcode args checks addresses =>
      cases checks with
      | nil =>
        simp [decodeRegOp, decodeInst, RegView.opTrap, Memory.instructionTrap, Memory.firstTrap]
      | cons check checks =>
        cases target with
        | reg => simp [zstAction] at action
        | place target =>
          obtain ⟨root, path⟩ := target
          cases path <;> cases args <;> cases addresses <;> simp [zstAction] at action
    | _ => rfl

/-- An erased instruction cannot supply a hosted trap, in any actual register state. -/
theorem erasedOperation_noTrap {ssa : SSA lang profile} {certificate : List ZSTComponent}
    (valid : ZSTValid language ssa certificate) {fn : FnId} {locals graph}
    (functionFound : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body)
    {component : ZSTComponent} (removed : owner certificate fn op = some component)
    (q : MemoryRegisters language profile) :
    ssa.regView.opTrap q (decodeRegOp (graphBase locals graph) op) = none := by
  unfold owner at removed
  have member := List.mem_of_find?_eq_some removed
  have matchOwner := List.find?_some removed
  obtain ⟨same, mentions⟩ := Bool.and_eq_true_iff.mp matchOwner
  have eq : component.fn = fn := eq_of_beq same
  obtain ⟨certLocals, certGraph, ty, found, _, checked⟩ := valid.1 component member
  rw [eq, functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  exact action_noTrap ((checked.2.2.2.2.1 block blockFound).2.1 op opFound mentions)

def endedRoot (q : MemoryRegisters language profile) (root : PlaceId) :
    MemoryRegisters language profile :=
  { q with
    ownership := match AList.lookup q.addressIds root with
      | none => q.ownership
      | some id => Own.erasePlaces q.ownership [id]
    live := q.live.erase root
    initialized := q.initialized.erase root
    zeroValues := AList.erase q.zeroValues root
    virtualValues := AList.erase q.virtualValues root
    materialized := AList.erase q.materialized root
    addressIds := AList.erase q.addressIds root
    movedFields := q.movedFields.filter (fun (owner, _) => owner != root) }

/-- The actual end step of a certified root frees no byte-backed allocation. Its only
authorization is the interpreter's original `canEnd` check. -/
theorem end_zero_step_iff {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {q : MemoryRegisters language profile}
    (reached : (SSA.Execution (language := language)).finite ssa q)
    (frame : q.frame = component.fn) {root : PlaceId} (member : root ∈ component.roots)
    (origin : Origin) (next : MemoryRegisters language profile) (exhausting : Bool) :
    ssa.regView.opStep q next (.located origin (.endLifetime root)) exhausting ↔
      exhausting = false ∧ root ∈ q.live ∧ ssa.regView.metaView.canEnd q root = true ∧
        next = (endedRoot q root).advance := by
  cases exhausting with
  | true => simp [RegView.opStep, Memory.InstructionStepWith]
  | false =>
    obtain ⟨_, layout, _, classified, found, empty⟩ := componentRoot_metadata valid member
    rw [← frame] at classified found
    have unbacked := componentRoot_unbacked valid reached frame member
    constructor
    · intro ran
      obtain ⟨ended, actual, rfl⟩ := ran
      refine ⟨rfl, actual.1.1, actual.1.2, ?_⟩
      rcases actual.2 with ⟨virtual, _⟩ | ⟨_, h⟩
      · cases virtual.symm.trans classified
      · rcases h with ⟨_, _, _, rfl⟩ | ⟨_, _, _, stored, _, _, _⟩
        · rfl
        · rw [unbacked] at stored
          cases stored
    · rintro ⟨_, live, canEnd, rfl⟩
      exact ⟨endedRoot q root, ⟨⟨live, canEnd⟩, .inr
        ⟨classified, .inl ⟨layout, found, empty, rfl⟩⟩⟩, rfl⟩

/-- A recognized empty constructor has no evaluation effects. Its register-machine
step still runs the actual destination placement on the operation's applied store. -/
theorem constructor_zero_step_iff {view : RegView lang profile}
    {opcode : Operator} {ty : language.operands.Ty} (operator : lang.operation opcode [] ty)
    (recognized : language.zeroSizedConstructor view.metaView.declarations opcode [] ty = true)
    (root : PlaceId) (origin : Origin) :
    ∃ unit, language.activeFields view.metaView.declarations ty unit = some [] ∧
      ∀ q next : MemoryRegisters language profile, ∀ exhausting : Bool,
      view.opStep q next (.located origin (.op ⟨⟨root, []⟩, .materialized⟩ operator .nil [] []))
        exhausting ↔
        ∃ stored,
          view.metaView.ParamOutcome [⟨ty, ⟨⟨root, []⟩, .materialized⟩⟩] [unit]
            (Memory.applyOperation q false (Memory.operationStore q false)) stored exhausting ∧
          next = stored.advance := by
  obtain ⟨_, _, _, token, fields, meaning⟩ :=
    language.zeroSizedConstructorSound _ _ _ _ recognized
  refine ⟨token, fields, ?_⟩
  intro q next exhausting
  constructor
  · intro ran
    obtain ⟨values, read, addresses, result, events, changed, stored, fetched, _, resolved, eval, _, placed, final⟩ := ran
    change some ([], q) = some (values, read) at fetched
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj fetched)
    change some [] = some addresses at resolved
    cases Option.some.inj resolved
    obtain ⟨_, _, rfl, rfl, rfl⟩ := (meaning _ _ _ _ _ _ _).mp eval
    exact ⟨stored, placed, by cases stored; simpa only [List.append_nil, MemoryRegisters.advance] using final⟩
  · rintro ⟨stored, placed, rfl⟩
    exact ⟨[], q, [], token, [], Memory.operationStore q false, stored, rfl, rfl, rfl,
      (meaning _ _ _ _ _ _ _).mpr ⟨rfl, rfl, rfl, rfl, rfl⟩, rfl, placed,
      by cases stored; simp only [List.append_nil, MemoryRegisters.advance]⟩

#guard_msgs (drop info) in #print axioms endedRoot.eq_1

end Concrete.SSA.ZSTErasure
