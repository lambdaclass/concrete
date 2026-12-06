import Concrete.Interfaces.Contracts
import ConcreteSpec.Proofs.Basics

/-! # The identity Core-to-MIR owner correspondence

Slice 0 retains each Core binder as the MIR root with the same number. `identityOwners`
states that correspondence as an `OwnerMap`, and `preservesOwnerMutability_of_identity`
proves the contract from the identity-numbered statement that the lowering establishes. -/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Every declared MIR root whose number names a binder of the same Core function retains
that binder. -/
def identityOwners (core : CoreInput language) (mir : MIR lang profile) : OwnerMap :=
  mir.functions.flatMap fun row =>
    row.2.1.filterMap fun slot =>
      if coreDeclaresOwner core row.1 ⟨slot.1.id⟩ then some ((row.1, slot.1), ⟨slot.1.id⟩) else none

theorem mem_identityOwners {core : CoreInput language} {mir : MIR lang profile}
    {fn : FnId} {root : PlaceId} {owner : ConcreteSpec.Var} :
    ((fn, root), owner) ∈ identityOwners core mir ↔
      (∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals) ∧
        coreDeclaresOwner core fn ⟨root.id⟩ = true ∧ owner = ⟨root.id⟩ := by
  unfold identityOwners
  simp only [List.mem_flatMap, List.mem_filterMap]
  constructor
  · rintro ⟨⟨fn', locals, graph⟩, row, ⟨root', ty⟩, slot, entry⟩
    cases declared : coreDeclaresOwner core fn' ⟨root'.id⟩
    · simp [declared] at entry
    · simp only [declared, ite_true, Option.some.injEq, Prod.mk.injEq] at entry
      obtain ⟨⟨rfl, rfl⟩, rfl⟩ := entry
      exact ⟨⟨locals, graph, ty, row, slot⟩, declared, rfl⟩
  · rintro ⟨⟨locals, graph, ty, row, slot⟩, declared, rfl⟩
    exact ⟨(fn, locals, graph), row, (root, ty), slot, by simp [declared]⟩

theorem identityOwners_correspondence (core : CoreInput language) (mir : MIR lang profile) :
    OwnerCorrespondence core mir (identityOwners core mir) := by
  refine ⟨?_, ?_, ?_⟩
  · intro _ _ _ _ first second
    rw [(mem_identityOwners.mp first).2.2, (mem_identityOwners.mp second).2.2]
  · intro _ root root' _ first second
    have same : (⟨root.id⟩ : ConcreteSpec.Var) = ⟨root'.id⟩ :=
      (mem_identityOwners.mp first).2.2.symm.trans (mem_identityOwners.mp second).2.2
    cases root
    cases root'
    cases same
    rfl
  · intro _ _ _ member
    obtain ⟨declaredLocal, declared, rfl⟩ := mem_identityOwners.mp member
    exact ⟨declared, declaredLocal⟩

/-- On a declared root, the identity correspondence reads the binder with the root's number. -/
theorem identityOwners_rootMutable {core : CoreInput language} {mir : MIR lang profile}
    {fn : FnId} {locals graph} {root : PlaceId} {ty}
    (row : (fn, locals, graph) ∈ mir.functions) (slot : (root, ty) ∈ locals) :
    (identityOwners core mir).rootMutable core fn root =
      (coreOwnerMutable core ⟨root.id⟩ && coreDeclaresOwner core fn ⟨root.id⟩) := by
  unfold OwnerMap.rootMutable OwnerMap.ownerOf
  cases found : AList.lookup (identityOwners core mir) (fn, root) with
  | some owner =>
    obtain ⟨_, declared, rfl⟩ := mem_identityOwners.mp (AList.lookup_mem found)
    simp [declared]
  | none =>
    cases declared : coreDeclaresOwner core fn ⟨root.id⟩ with
    | false => simp
    | true =>
      have member : ((fn, root), (⟨root.id⟩ : ConcreteSpec.Var)) ∈ identityOwners core mir :=
        mem_identityOwners.mpr ⟨⟨locals, graph, ty, row, slot⟩, declared, rfl⟩
      obtain ⟨_, present⟩ := AList.lookup_isSome_of_mem member
      rw [found] at present
      cases present

/-- The identity-numbered statement: each declared root is mutable exactly when the binder
with its number is mutable and declared in the same Core function. -/
theorem preservesOwnerMutability_of_identity {core : CoreInput language} {mir : MIR lang profile}
    (roots : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions → ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root =
        (coreOwnerMutable core ⟨root.id⟩ && coreDeclaresOwner core fn ⟨root.id⟩))
    (mutable : ∀ fn roots root, (fn, roots) ∈ mir.mutableLocals → root ∈ roots →
      ∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals ∧
        (coreOwnerMutable core ⟨root.id⟩ && coreDeclaresOwner core fn ⟨root.id⟩) = true) :
    PreservesOwnerMutability core mir := by
  refine ⟨identityOwners core mir, identityOwners_correspondence core mir, ?_, ?_⟩
  · intro fn locals graph row root ty slot
    rw [identityOwners_rootMutable row slot]
    exact roots fn locals graph row root ty slot
  · intro fn rootsOf root listed member
    obtain ⟨locals, graph, ty, row, slot, source⟩ := mutable fn rootsOf root listed member
    exact ⟨(identityOwners_rootMutable row slot).trans source, locals, graph, ty, row, slot⟩

end Concrete.Interfaces

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.identityOwners.eq_1
