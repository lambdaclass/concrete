import Concrete.Interfaces.Contracts

/-! # The identity case of an operation's store

`Memory.applyOperation` installs an operation's store: its bytes, its ownership and the addressed
values written through references. When the store is the state's own (`Memory.operationStore`)
and addresses nothing, installing it changes nothing. This is the one owner of that fact for every
stage (the `Memory` step simulation, MIR lowering, the backend validator and the SSA spike). -/

namespace Concrete.Interfaces.Memory

open ConcreteSpec.Core
open ConcreteSpec.StageInterface

variable {language : CoreLanguage} {profile : Profile}

/-- Updating values through no address ids changes nothing: a lookup that never finds leaves every
entry at its default. -/
private theorem map_getD_none {V : Type} {f : PlaceId → Option V} (hf : ∀ r, f r = none)
    (xs : AList PlaceId V) :
    List.map (fun (e : PlaceId × V) => (e.1, (f e.1).getD e.2)) xs = xs := by
  conv => rhs; rw [← List.map_id xs]
  exact List.map_congr_left fun e _ => by rw [hf]; rfl

/-- **An operation that addresses nothing leaves the state unchanged**: installing the state's own
store (`operationStore`) with no addressed values gives back the state.

The frame update is a private helper of `Contracts`, so it is reached only through the public
`applyOperation` on a state whose frame is replaced (`hframe`), and every step is definitional
unfolding: no private body is restated here (reseal item L13 moves these lemmas into `Contracts`). -/
theorem applyOperation_id {s : MemoryRegisters language profile} {logical : Bool}
    (h : (operationStore s logical).addressedValues = []) :
    applyOperation s logical (operationStore s logical) = s := by
  have hstore : operationStore s logical = ⟨s.bytes, s.ownership, []⟩ := by
    rw [← h]; rfl
  rw [hstore]
  have hbind : ∀ (ids : AList PlaceId Hybrid.Place) r,
      (AList.lookup ids r).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val)) = none :=
    fun ids r => by cases AList.lookup ids r <;> rfl
  have hframe : ∀ f, (applyOperation (profile := profile) {s with toMemoryFrame := f} logical
      ⟨s.bytes, s.ownership, []⟩).toMemoryFrame = f := fun f => by
    cases logical
    · exact congrArg (fun z => {f with zeroValues := z}) (map_getD_none (hbind f.addressIds) f.zeroValues)
    · exact congrArg (fun z => {f with virtualValues := z}) (map_getD_none (hbind f.addressIds) f.virtualValues)
  calc applyOperation s logical ⟨s.bytes, s.ownership, []⟩
      = {s with
          toMemoryFrame := (applyOperation (profile := profile) {s with toMemoryFrame := s.toMemoryFrame} logical
            ⟨s.bytes, s.ownership, []⟩).toMemoryFrame
          callers := s.callers.map fun c => {c with caller := (applyOperation (profile := profile) {s with toMemoryFrame := c.caller}
            logical ⟨s.bytes, s.ownership, []⟩).toMemoryFrame}} := rfl
    _ = s := by simp only [hframe, List.map_id']

/-- A state whose frames hold no address ids addresses nothing. Each frame's addressed values are
reached by unfolding the public `operationStore`; the private per-frame helper is matched by `show`
with holes, not restated (reseal item L13). -/
theorem operationStore_addressed_nil {s : MemoryRegisters language profile} {logical : Bool}
    (hact : s.addressIds = []) (hcall : ∀ c ∈ s.callers, c.caller.addressIds = []) :
    (operationStore s logical).addressedValues = [] := by
  unfold operationStore
  rw [List.append_eq_nil_iff, List.flatMap_eq_nil_iff]
  refine ⟨?_, fun c hc => ?_⟩
  · show List.filterMap _ s.addressIds = []
    rw [hact]; rfl
  · show List.filterMap _ c.caller.addressIds = []
    rw [hcall c hc]; rfl

/-- A state whose frames hold no values of the operation's kind addresses nothing (unfolded as in
`operationStore_addressed_nil`). -/
theorem operationStore_addressed_nil_of_values {s : MemoryRegisters language profile} {logical : Bool}
    (hact : (if logical then s.virtualValues else s.zeroValues) = [])
    (hcall : ∀ c ∈ s.callers, (if logical then c.caller.virtualValues else c.caller.zeroValues) = []) :
    (operationStore s logical).addressedValues = [] := by
  unfold operationStore
  rw [List.append_eq_nil_iff, List.flatMap_eq_nil_iff]
  refine ⟨?_, fun c hc => ?_⟩
  · show List.filterMap _ s.addressIds = []
    simp only [hact]; exact List.filterMap_eq_nil_iff.mpr fun _ _ => rfl
  · show List.filterMap _ c.caller.addressIds = []
    simp only [hcall c hc]; exact List.filterMap_eq_nil_iff.mpr fun _ _ => rfl

/-- Preparing no operand addresses is the identity. -/
@[simp] theorem prepareAddresses_nil (s : MemoryRegisters language profile) : prepareAddresses s [] = s := rfl

end Concrete.Interfaces.Memory
