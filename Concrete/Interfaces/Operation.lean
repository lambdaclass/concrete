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

/-- **An operation that addresses nothing leaves the state unchanged**: installing the state's own
store (`operationStore`) with no addressed values gives back the state. -/
theorem applyOperation_id {s : MemoryRegisters language profile} {logical : Bool}
    (h : (operationStore s logical).addressedValues = []) :
    applyOperation s logical (operationStore s logical) = s := by
  have hstore : operationStore s logical = ⟨s.bytes, s.ownership, []⟩ := by
    rw [← h]; rfl
  rw [hstore]
  have hmap : ∀ (ids : AList PlaceId Hybrid.Place) (xs : AList PlaceId language.operands.Val),
      List.map (fun (e : PlaceId × language.operands.Val) =>
        (e.1, ((AList.lookup ids e.1).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD e.2)) xs = xs := by
    intro ids xs
    induction xs with
    | nil => rfl
    | cons e rest ih =>
      simp only [List.map_cons, ih]
      obtain ⟨r, v⟩ := e
      cases AList.lookup ids r <;> rfl
  have hframe : ∀ (f : MemoryFrame language.operands.Val),
      (if logical then {f with virtualValues := List.map (fun (root, value) =>
        (root, ((AList.lookup f.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) f.virtualValues}
      else {f with zeroValues := List.map (fun (root, value) =>
        (root, ((AList.lookup f.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) f.zeroValues}) = f := by
    intro f
    cases logical
    · exact congrArg (fun z => {f with zeroValues := z}) (hmap f.addressIds f.zeroValues)
    · exact congrArg (fun z => {f with virtualValues := z}) (hmap f.addressIds f.virtualValues)
  cases s with
  | mk frame bytes callers effects ownership next exhausted =>
    clear h hstore
    have hcallers : callers.map (fun continuation =>
        {continuation with caller :=
          if logical then {continuation.caller with virtualValues := List.map (fun (root, value) =>
            (root, ((AList.lookup continuation.caller.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) continuation.caller.virtualValues}
          else {continuation.caller with zeroValues := List.map (fun (root, value) =>
            (root, ((AList.lookup continuation.caller.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) continuation.caller.zeroValues}}) = callers := by
      induction callers with
      | nil => rfl
      | cons c rest ih => rw [List.map_cons, ih, hframe c.caller]
    with_unfolding_all
      change MemoryState.mk
        (if logical then {frame with virtualValues := List.map (fun (root, value) =>
          (root, ((AList.lookup frame.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) frame.virtualValues}
        else {frame with zeroValues := List.map (fun (root, value) =>
          (root, ((AList.lookup frame.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) frame.zeroValues})
        bytes
        (callers.map fun continuation =>
          {continuation with caller :=
            if logical then {continuation.caller with virtualValues := List.map (fun (root, value) =>
              (root, ((AList.lookup continuation.caller.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) continuation.caller.virtualValues}
            else {continuation.caller with zeroValues := List.map (fun (root, value) =>
              (root, ((AList.lookup continuation.caller.addressIds root).bind (AList.lookup ([] : AList Hybrid.Place language.operands.Val))).getD value)) continuation.caller.zeroValues}})
        effects ownership next exhausted =
        MemoryState.mk frame bytes callers effects ownership next exhausted
    rw [hframe frame, hcallers]

/-- A state whose frames hold no address ids addresses nothing. -/
theorem operationStore_addressed_nil {s : MemoryRegisters language profile} {logical : Bool}
    (hact : s.addressIds = []) (hcall : ∀ c ∈ s.callers, c.caller.addressIds = []) :
    (operationStore s logical).addressedValues = [] := by
  have hnil : ∀ ids : AList PlaceId Hybrid.Place, ids = [] → ∀ (values : AList PlaceId language.operands.Val),
      ids.filterMap (fun (e : PlaceId × Hybrid.Place) =>
        (AList.lookup values e.1).map fun value => (e.2, value)) = [] := by
    intro ids h _; rw [h]; rfl
  with_unfolding_all
    change s.addressIds.filterMap (fun (e : PlaceId × Hybrid.Place) =>
        (AList.lookup (if logical then s.virtualValues else s.zeroValues) e.1).map fun value => (e.2, value)) ++
      s.callers.flatMap (fun continuation => continuation.caller.addressIds.filterMap
        (fun (e : PlaceId × Hybrid.Place) => (AList.lookup (if logical then continuation.caller.virtualValues
          else continuation.caller.zeroValues) e.1).map fun value => (e.2, value))) = []
  rw [hnil _ hact, List.nil_append, List.flatMap_eq_nil_iff]
  exact fun c hc => hnil _ (hcall c hc) _

/-- A state whose frames hold no values of the operation's kind addresses nothing. -/
theorem operationStore_addressed_nil_of_values {s : MemoryRegisters language profile} {logical : Bool}
    (hact : (if logical then s.virtualValues else s.zeroValues) = [])
    (hcall : ∀ c ∈ s.callers, (if logical then c.caller.virtualValues else c.caller.zeroValues) = []) :
    (operationStore s logical).addressedValues = [] := by
  have hnil : ∀ (ids : AList PlaceId Hybrid.Place) (values : AList PlaceId language.operands.Val), values = [] →
      ids.filterMap (fun (e : PlaceId × Hybrid.Place) =>
        (AList.lookup values e.1).map fun value => (e.2, value)) = [] := by
    intro ids values h; subst h
    induction ids with
    | nil => rfl
    | cons e rest ih => exact ih
  with_unfolding_all
    change s.addressIds.filterMap (fun (e : PlaceId × Hybrid.Place) =>
        (AList.lookup (if logical then s.virtualValues else s.zeroValues) e.1).map fun value => (e.2, value)) ++
      s.callers.flatMap (fun continuation => continuation.caller.addressIds.filterMap
        (fun (e : PlaceId × Hybrid.Place) => (AList.lookup (if logical then continuation.caller.virtualValues
          else continuation.caller.zeroValues) e.1).map fun value => (e.2, value))) = []
  rw [hnil _ _ hact, List.nil_append, List.flatMap_eq_nil_iff]
  exact fun c hc => hnil _ _ (hcall c hc)

/-- Preparing no operand addresses is the identity. -/
@[simp] theorem prepareAddresses_nil (s : MemoryRegisters language profile) : prepareAddresses s [] = s := rfl

end Concrete.Interfaces.Memory
