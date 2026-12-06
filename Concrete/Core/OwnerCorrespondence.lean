import Concrete.Interfaces.Contracts
import ConcreteSpec.Proofs.Basics

/-! # The Core-to-MIR owner correspondence

`PreservesOwnerMutability` reads the Core binders a MIR root retains from the binding sites
(`retainedOwners`): parameters by position, and body binders through the origin of the Core
site that binds them, by binder occurrence and destination position at that origin. `RetainsOwner` states the same correspondence as a relation, for the
Core-to-MIR lemmas of later slices, and `mem_retainedOwners` proves the two agree.

`preservesOwnerMutability_of_immutable` is the form the slice 0 and slice 1 lowering uses: those
fragments declare no mutable binder, and the lowering marks no root mutable. -/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Root `root` of MIR function `fn` retains Core binder `owner`: both are the `i`-th parameter
of their function, or for some origin `owner` is the `k`-th binder the Core function binds at
that origin and `root` the `k`-th root that MIR instructions of `fn` at that origin bind. -/
def RetainsOwner (core : CoreInput language) (fn : FnId) (graph : MIRGraph lang)
    (owner : ConcreteSpec.Var) (root : PlaceId) : Prop :=
  ∃ function, AList.lookup core.machineProgram.body.fns fn = some function ∧
    ((owner, root) ∈ (function.params.map Prod.fst).zip
        ((((graph.blocks.toList.find? (·.id == graph.entry)).map (·.params)).getD []).map
          fun param => param.2.root) ∨
      ∃ origin, (owner, root) ∈ (coreBindersAt core.machineProgram.origins function.body origin).zip
        (graph.rootsBoundAt origin))

/-- `retainedOwners` lists exactly the binders `RetainsOwner` relates to the root. -/
theorem mem_retainedOwners {core : CoreInput language} {fn : FnId} {graph : MIRGraph lang}
    {owner : ConcreteSpec.Var} {root : PlaceId} :
    owner ∈ retainedOwners core fn graph root ↔ RetainsOwner core fn graph owner root := by
  unfold retainedOwners RetainsOwner
  cases found : AList.lookup core.machineProgram.body.fns fn with
  | none => simp
  | some function =>
    simp only [List.mem_append, Option.some.injEq, exists_eq_left', List.mem_filterMap]
    apply or_congr
    · constructor
      · rintro ⟨⟨owner', paramRoot⟩, member, picked⟩
        by_cases same : paramRoot = root
        · subst same
          simp only [beq_self_eq_true, ↓reduceIte, Option.some.injEq] at picked
          subst picked
          exact member
        · simp [same] at picked
      · intro member
        exact ⟨(owner, root), member, by simp⟩
    · have picked : ∀ {pairs : List (ConcreteSpec.Var × PlaceId)},
          owner ∈ pairs.filterMap (fun (owner, bound) => if bound == root then some owner else none) ↔
            (owner, root) ∈ pairs := by
        intro pairs
        simp only [List.mem_filterMap]
        constructor
        · rintro ⟨⟨owner', bound⟩, member, chosen⟩
          by_cases same : bound = root
          · subst same
            simp only [beq_self_eq_true, ↓reduceIte, Option.some.injEq] at chosen
            subst chosen
            exact member
          · simp [same] at chosen
        · intro member
          exact ⟨(owner, root), member, by simp⟩
      simp only [List.mem_flatMap]
      constructor
      · rintro ⟨⟨_, site⟩, _, member⟩
        cases origin : AList.lookup core.machineProgram.origins site with
        | none => simp [origin] at member
        | some o =>
          simp only [origin] at member
          exact ⟨o, picked.mp member⟩
      · rintro ⟨o, member⟩
        obtain ⟨⟨owner', site⟩, bound, located⟩ :=
          List.mem_filterMap.mp (List.of_mem_zip member).1
        by_cases at_o : AList.lookup core.machineProgram.origins site = some o
        · simp only [at_o, ↓reduceIte, Option.some.injEq] at located
          subst located
          refine ⟨(owner', site), bound, ?_⟩
          simp only [at_o]
          exact picked.mpr member
        · simp [at_o] at located

/-- `PreservesOwnerMutability` as a check (`checkOwnerMutability_iff`). -/
def checkOwnerMutability (core : CoreInput language) (mir : MIR lang profile) : Bool :=
  (mir.functions.all fun row => row.2.1.all fun slot =>
    ((AList.lookup mir.mutableLocals row.1).getD []).contains slot.1 ==
      retainsMutableOwner core row.1 row.2.2 slot.1) &&
  (mir.mutableLocals.all fun entry => entry.2.all fun root =>
    mir.functions.any fun row => row.1 == entry.1 && row.2.1.any (·.1 == root) &&
      retainsMutableOwner core row.1 row.2.2 root)

theorem checkOwnerMutability_iff {core : CoreInput language} {mir : MIR lang profile} :
    checkOwnerMutability core mir = true ↔ PreservesOwnerMutability core mir := by
  unfold checkOwnerMutability PreservesOwnerMutability
  simp only [Bool.and_eq_true, List.all_eq_true, List.any_eq_true, beq_iff_eq]
  apply and_congr
  · constructor
    · intro h fn locals graph row root ty slot
      exact h (fn, locals, graph) row (root, ty) slot
    · intro h row member slot inSlot
      exact h row.1 row.2.1 row.2.2 member slot.1 slot.2 inSlot
  · constructor
    · intro h fn roots root listed member
      obtain ⟨row, inFunctions, ⟨sameFn, slot, inLocals, sameRoot⟩, mutable⟩ :=
        h (fn, roots) listed root member
      obtain ⟨fn', locals, graph⟩ := row
      simp only at sameFn sameRoot mutable inFunctions
      subst sameFn sameRoot
      exact ⟨locals, graph, slot.2, inFunctions, inLocals, mutable⟩
    · intro h entry listed root member
      obtain ⟨locals, graph, ty, inFunctions, inLocals, mutable⟩ := h entry.1 entry.2 root listed member
      exact ⟨(entry.1, locals, graph), inFunctions, ⟨rfl, (root, ty), inLocals, rfl⟩, mutable⟩

/-- The ownership table declares no mutable binder, as a computable check. -/
theorem ownership_immutable_of_all {core : CoreInput language}
    (checked : (core.machineProgram.ownership.all fun entry => !entry.2.mutable) = true) :
    ∀ owner descriptor, (owner, descriptor) ∈ core.machineProgram.ownership →
      descriptor.mutable = false := by
  intro owner descriptor member
  have := List.all_eq_true.mp checked _ member
  simpa using this

/-- With no mutable Core binder and no mutable MIR root, owner mutability is preserved. -/
theorem preservesOwnerMutability_of_immutable {core : CoreInput language} {mir : MIR lang profile}
    (immutable : ∀ owner descriptor, (owner, descriptor) ∈ core.machineProgram.ownership →
      descriptor.mutable = false)
    (noMutableRoot : mir.mutableLocals = []) :
    PreservesOwnerMutability core mir := by
  have ownerImmutable : ∀ owner, coreOwnerMutable core owner = false := by
    intro owner
    unfold coreOwnerMutable
    cases found : AList.lookup core.machineProgram.ownership owner with
    | none => rfl
    | some descriptor => simpa using immutable owner descriptor (AList.lookup_mem found)
  refine ⟨?_, ?_⟩
  · intro fn _ graph _ root _ _
    rw [noMutableRoot]
    unfold retainsMutableOwner
    rw [List.any_eq_false.mpr (fun owner _ => by rw [ownerImmutable]; exact Bool.false_ne_true)]
    rfl
  · intro fn roots root listed
    rw [noMutableRoot] at listed
    cases listed

end Concrete.Interfaces

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh).
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.RetainsOwner.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.checkOwnerMutability.eq_1
