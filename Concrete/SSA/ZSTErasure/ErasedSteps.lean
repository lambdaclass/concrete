import Concrete.SSA.ZSTErasure.Lifetime

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem singletonParamFits {memory : Memory lang profile}
    {q : MemoryRegisters language profile} {ty : language.operands.Ty} {dst : MemoryPlace _ ty}
    (noBytes : memory.classAt q.frame dst.logical.root = some .virtual ∨
      ∃ layout, memory.layoutAt q.frame dst.logical.root = some layout ∧ layout.size = 0) :
    memory.ParamSpaceFits [⟨ty, dst⟩] q := by
  rcases noBytes with virtual | ⟨layout, found, empty⟩ <;>
    simp [Memory.ParamSpaceFits, Memory.freshLayouts, Memory.freshLayoutsFrom,
      Memory.ReservationsFit, *]

/-- The constructor of a certified component writes a zero-byte destination on the
actual post-operation state. Its transfer has no physical reservations to exhaust. -/
theorem constructor_zero_noExhaust {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {q next : MemoryRegisters language profile}
    (frame : q.frame = component.fn) {root : PlaceId} (member : root ∈ component.roots)
    {opcode : Operator} {ty : language.operands.Ty} (op : lang.operation opcode [] ty)
    (recognized : language.zeroSizedConstructor ssa.declarations opcode [] ty = true)
    (origin : Origin) :
    ¬ ssa.regView.opStep q next (.located origin (.op ⟨⟨root, []⟩, .materialized⟩ op .nil [] [])) true := by
  obtain ⟨_, _, steps⟩ := constructor_zero_step_iff (view := ssa.regView) op recognized root origin
  intro ran
  obtain ⟨stored, placed, _⟩ := (steps q next true).mp ran
  obtain ⟨_, layout, _, _, found, empty⟩ := componentRoot_metadata valid member
  have bound : ssa.regView.metaView.ParamSpaceFits
      [⟨ty, ⟨⟨root, []⟩, .materialized⟩⟩] (Memory.applyOperation q false (Memory.operationStore q false)) :=
    singletonParamFits (.inr ⟨layout, frame.symm ▸ found, empty⟩)
  exact bound.not_exhausted placed

/-- The synthetic move starts a register definition, which is virtual in the actual decoded
frame, independent of the source root's backing. -/
theorem moveLoad_noExhaust {ssa : SSA lang profile} {q next : MemoryRegisters language profile}
    {locals graph} (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {site : CFGSite} {ty : language.operands.Ty} {reg : SSAValue _ ty} {source : Place _ ty}
    (member : (.synthetic site (.load .move reg source) : SSAOp lang) ∈ block.body) :
    ¬ ssa.regView.opStep q next
      (decodeRegOp (graphBase locals graph) (.synthetic site (.load .move reg source))) true := by
  intro ran
  obtain ⟨_, read, stored, loaded, placed, _⟩ := ran
  have defined : ⟨ty, reg⟩ ∈ graphDefs graph :=
    List.mem_flatMap.mpr ⟨block, blockFound, List.mem_append_right _
      (List.mem_flatMap.mpr ⟨_, member, List.mem_cons_self⟩)⟩
  have virtual := Concrete.Memory.SSARenaming.registerClass_of_def functionFound defined
  have reached := Memory.readValue_frame loaded
  have available : ssa.regView.metaView.ParamSpaceFits
      [⟨ty, BIR.register (graphBase locals graph) reg⟩] read :=
    singletonParamFits (.inl (reached.frame.symm ▸ virtual))
  exact available.not_exhausted placed

/-- An empty destructure consumes its operand and performs no destination reservation. -/
theorem emptyDestructure_noExhaust {view : RegView lang profile} {q next : MemoryRegisters language profile}
    {ty : language.operands.Ty} (source : MemoryPlace _ ty) (origin : Origin) :
    ¬ view.opStep q next (.located origin (.destructure source [])) true := by
  intro ran
  obtain ⟨_, read, _, stored, _, _, _, placed, _⟩ := ran
  have available : view.metaView.ParamSpaceFits [] read := trivial
  exact available.not_exhausted placed


private theorem begin_noExhaust {ssa : SSA lang profile} {component : ZSTComponent}
    (valid : ZSTComponentValid language ssa component) {q next : MemoryRegisters language profile}
    (frame : q.frame = component.fn) {root : PlaceId} (member : root ∈ component.roots)
    (origin : Origin) :
    ¬ ssa.regView.opStep q next (.located origin (.beginLifetime root)) true := by
  intro exhausted
  obtain ⟨_, layout, _, classified, found, empty⟩ := componentRoot_metadata valid member
  rw [← frame] at classified found
  have actual : ssa.regView.metaView.Begins q root {q with live := root :: q.live} :=
    ⟨Memory.BeginExhausted.fresh exhausted, .inr ⟨classified, layout, found, .inl ⟨empty, rfl⟩⟩⟩
  exact (show ssa.regView.metaView.BeginExhausted q root from exhausted).unavailable ⟨_, actual⟩

/-- Every removed source instruction has no resource-exhaustion outcome. The shapes
and ownership of its participants come from the certificate and register allocation. -/
theorem erasedOperation_noExhaust {ssa : SSA lang profile} {certificate : List ZSTComponent}
    (valid : ZSTValid language ssa certificate) {q next : MemoryRegisters language profile}
    {locals graph} (functionFound : AList.lookup ssa.functions q.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (opFound : op ∈ block.body)
    {component : ZSTComponent} (removed : owner certificate q.frame op = some component) :
    ¬ ssa.regView.opStep q next (decodeRegOp (graphBase locals graph) op) true := by
  unfold owner at removed
  have member := List.mem_of_find?_eq_some removed
  have matchesOwner := List.find?_some removed
  obtain ⟨byFrame, mentions⟩ := Bool.and_eq_true_iff.mp matchesOwner
  have frame : q.frame = component.fn := (eq_of_beq byFrame).symm
  have checked := valid.1 component member
  obtain ⟨certLocals, certGraph, ty, found, _, validIn⟩ := checked
  rw [← frame, functionFound] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  have action := (validIn.2.2.2.2.1 block blockFound).2.1 op opFound mentions
  cases op with
  | synthetic site instruction =>
    cases instruction with
    | transfer => simp [zstAction] at action
    | load mode reg source =>
      cases mode with
      | copy => simp [zstAction] at action
      | move => exact moveLoad_noExhaust functionFound blockFound opFound
  | located origin instruction =>
    cases instruction with
    | addWithOverflow => simp [zstAction] at action
    | call => simp [zstAction] at action
    | assign => exact id
    | endLifetime => exact id
    | beginLifetime root =>
      have rootMember : root ∈ component.roots := by
        by_cases present : root ∈ component.roots
        · exact present
        · simp [zstAction, List.contains_eq_mem, present] at action
      exact begin_noExhaust (valid.1 component member) frame rootMember origin
    | destructure src bindings =>
      cases bindings with
      | nil =>
        cases src with
        | register reg => exact emptyDestructure_noExhaust (BIR.register _ reg) origin
        | materialized place => exact emptyDestructure_noExhaust ⟨place, .materialized⟩ origin
      | cons => cases src <;> simp [zstAction] at action
    | op destination operator args checks addresses =>
      cases destination with
      | reg => simp [zstAction] at action
      | place place =>
        obtain ⟨root, path⟩ := place
        cases path <;> cases args <;> cases checks <;> cases addresses <;>
          simp [zstAction] at action
        exact constructor_zero_noExhaust (valid.1 component member) frame action.1.1 operator action.2 origin

end Concrete.SSA.ZSTErasure
