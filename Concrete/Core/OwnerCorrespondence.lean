import Concrete.Interfaces.Contracts
import ConcreteSpec.Proofs.Basics

/-! # The Core-to-MIR owner correspondence

`PreservesOwnerMutability` reads the Core binders a MIR root retains from the binding
occurrences (`retainedOwners`): parameters by index against the entry block's parameters, and
body binders through their Core site, against the roots that MIR instructions located at that
site bind. `OwnersResolved` makes the occurrences exact: equal parameter arity, at most one root
per binding site, at most one binder per root, and a declared root for every mutable binder.

`RetainsOwner` states the correspondence as a relation over block membership, for the Core-to-MIR
lemmas of later slices, and `mem_retainedOwners` proves the two agree. The reading depends on no
block order: `preservesOwnerMutability_congr_blocks` proves the whole statement invariant under
any permutation of each graph's blocks that keeps the entry identifier.

`preservesOwnerMutability_of_immutable` is the form the slice 0 and slice 1 lowering uses: those
fragments declare no mutable binder, and the lowering marks no root mutable. -/

namespace Concrete.Interfaces

open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Root `root` of MIR function `fn` retains Core binder `owner`: both are the `i`-th parameter
of their function (against an entry block), or `owner` is bound at a Core site and `root` is
bound by a MIR instruction located at that site. -/
def RetainsOwner (core : CoreInput language) (fn : FnId) (graph : MIRGraph lang)
    (owner : ConcreteSpec.Var) (root : PlaceId) : Prop :=
  ∃ function, AList.lookup core.machineProgram.body.fns fn = some function ∧
    ((∃ roots ∈ graph.entryParamRoots, (owner, root) ∈ (function.params.map Prod.fst).zip roots) ∨
      ∃ site, (owner, site) ∈ stmtBindingSites function.body ∧ root ∈ graph.rootsBoundAtSite site)

private theorem mem_pick {pairs : List (ConcreteSpec.Var × PlaceId)} {owner : ConcreteSpec.Var}
    {root : PlaceId} :
    owner ∈ pairs.filterMap (fun (owner, bound) => if bound == root then some owner else none) ↔
      (owner, root) ∈ pairs := by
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

/-- `retainedOwners` lists exactly the binders `RetainsOwner` relates to the root. -/
theorem mem_retainedOwners {core : CoreInput language} {fn : FnId} {graph : MIRGraph lang}
    {owner : ConcreteSpec.Var} {root : PlaceId} :
    owner ∈ retainedOwners core fn graph root ↔ RetainsOwner core fn graph owner root := by
  unfold retainedOwners RetainsOwner
  cases found : AList.lookup core.machineProgram.body.fns fn with
  | none => simp
  | some function =>
    simp only [List.mem_append, Option.some.injEq, exists_eq_left', List.mem_flatMap]
    apply or_congr
    · exact exists_congr fun roots => and_congr_right fun _ => mem_pick
    · simp only [List.mem_filterMap]
      constructor
      · rintro ⟨⟨owner', site⟩, member, chosen⟩
        simp only [List.contains_iff_mem, Option.ite_none_right_eq_some, Option.some.injEq] at chosen
        obtain ⟨bound, rfl⟩ := chosen
        exact ⟨site, member, bound⟩
      · rintro ⟨site, member, bound⟩
        exact ⟨(owner, site), member, by simpa using bound⟩

/-! ### Independence of block order -/

/-- Two graphs with the same entry identifier whose block lists are permutations of each other. -/
def SameBlocks (graph other : MIRGraph lang) : Prop :=
  graph.entry = other.entry ∧ graph.blocks.toList.Perm other.blocks.toList

theorem SameBlocks.symm {graph other : MIRGraph lang} (same : SameBlocks graph other) :
    SameBlocks other graph :=
  ⟨same.1.symm, same.2.symm⟩

theorem SameBlocks.mem_rootsBoundAtSite {graph other : MIRGraph lang} (same : SameBlocks graph other)
    {site : SiteId} {root : PlaceId} :
    root ∈ graph.rootsBoundAtSite site ↔ root ∈ other.rootsBoundAtSite site := by
  unfold MIRGraph.rootsBoundAtSite
  simp only [List.mem_flatMap]
  exact ⟨fun ⟨block, member, bound⟩ => ⟨block, same.2.mem_iff.mp member, bound⟩,
    fun ⟨block, member, bound⟩ => ⟨block, same.2.mem_iff.mpr member, bound⟩⟩

theorem SameBlocks.mem_entryParamRoots {graph other : MIRGraph lang} (same : SameBlocks graph other)
    {roots : List PlaceId} : roots ∈ graph.entryParamRoots ↔ roots ∈ other.entryParamRoots := by
  unfold MIRGraph.entryParamRoots
  rw [same.1]
  exact ((same.2.filter _).map _).mem_iff

theorem SameBlocks.mem_retainedOwners {core : CoreInput language} {fn : FnId}
    {graph other : MIRGraph lang} (same : SameBlocks graph other) {owner : ConcreteSpec.Var}
    {root : PlaceId} :
    owner ∈ retainedOwners core fn graph root ↔ owner ∈ retainedOwners core fn other root := by
  rw [Concrete.Interfaces.mem_retainedOwners, Concrete.Interfaces.mem_retainedOwners]
  unfold RetainsOwner
  refine exists_congr fun function => and_congr_right fun _ => or_congr ?_ ?_
  · exact ⟨fun ⟨roots, member, pair⟩ => ⟨roots, same.mem_entryParamRoots.mp member, pair⟩,
      fun ⟨roots, member, pair⟩ => ⟨roots, same.mem_entryParamRoots.mpr member, pair⟩⟩
  · exact exists_congr fun _ => and_congr_right fun _ => same.mem_rootsBoundAtSite

theorem SameBlocks.retainsMutableOwner_eq {core : CoreInput language} {fn : FnId}
    {graph other : MIRGraph lang} (same : SameBlocks graph other) (root : PlaceId) :
    retainsMutableOwner core fn graph root = retainsMutableOwner core fn other root := by
  unfold retainsMutableOwner
  apply Bool.eq_iff_iff.mpr
  simp only [List.any_eq_true]
  exact ⟨fun ⟨owner, member, mutable⟩ => ⟨owner, same.mem_retainedOwners.mp member, mutable⟩,
    fun ⟨owner, member, mutable⟩ => ⟨owner, same.mem_retainedOwners.mpr member, mutable⟩⟩

theorem SameBlocks.ownersResolved {core : CoreInput language} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph other : MIRGraph lang}
    (same : SameBlocks graph other) (resolved : OwnersResolved core fn locals graph) :
    OwnersResolved core fn locals other := by
  intro function found
  obtain ⟨arity, unique, single, covered⟩ := resolved function found
  refine ⟨fun roots member => arity roots (same.mem_entryParamRoots.mpr member),
    fun owner site binds bound inBound other' inOther =>
      unique owner site binds bound (same.mem_rootsBoundAtSite.mpr inBound) other'
        (same.mem_rootsBoundAtSite.mpr inOther),
    fun root owner inOwner other' inOther =>
      single root owner (same.mem_retainedOwners.mpr inOwner) other' (same.mem_retainedOwners.mpr inOther),
    fun owner member mutable => ?_⟩
  obtain ⟨root, ty, declared, retained⟩ := covered owner member mutable
  exact ⟨root, ty, declared, same.mem_retainedOwners.mp retained⟩

/-- Two functions tables with the same rows, in the same order, up to the order of each graph's
blocks. -/
inductive SameFunctionBlocks :
    List (FnId × LocalTypes language.operands.Ty × MIRGraph lang) →
      List (FnId × LocalTypes language.operands.Ty × MIRGraph lang) → Prop where
  | nil : SameFunctionBlocks [] []
  | cons {fn : FnId} {locals : LocalTypes language.operands.Ty} {graph other : MIRGraph lang}
      {rest rest' : List (FnId × LocalTypes language.operands.Ty × MIRGraph lang)} :
      SameBlocks graph other → SameFunctionBlocks rest rest' →
        SameFunctionBlocks ((fn, locals, graph) :: rest) ((fn, locals, other) :: rest')

theorem SameFunctionBlocks.symm {functions other : List (FnId × LocalTypes language.operands.Ty × MIRGraph lang)}
    (same : SameFunctionBlocks functions other) : SameFunctionBlocks other functions := by
  induction same with
  | nil => exact .nil
  | cons blocks _ ih => exact .cons blocks.symm ih

theorem SameFunctionBlocks.mem {functions other : List (FnId × LocalTypes language.operands.Ty × MIRGraph lang)}
    (same : SameFunctionBlocks functions other) {fn : FnId} {locals : LocalTypes language.operands.Ty}
    {graph : MIRGraph lang} (member : (fn, locals, graph) ∈ functions) :
    ∃ other', (fn, locals, other') ∈ other ∧ SameBlocks graph other' := by
  induction same with
  | nil => cases member
  | cons blocks _ ih =>
    rcases List.mem_cons.mp member with eq | member
    · cases eq
      exact ⟨_, List.mem_cons_self, blocks⟩
    · obtain ⟨other', inOther, same'⟩ := ih member
      exact ⟨other', List.mem_cons_of_mem _ inOther, same'⟩

private theorem preservesOwnerMutability_of_sameBlocks {core : CoreInput language}
    {mir other : MIR lang profile} (mutable : other.mutableLocals = mir.mutableLocals)
    (functions : SameFunctionBlocks mir.functions other.functions)
    (preserved : PreservesOwnerMutability core mir) : PreservesOwnerMutability core other := by
  obtain ⟨rows, listed⟩ := preserved
  refine ⟨fun fn locals graph member => ?_, fun fn roots root inMutable inRoots => ?_⟩
  · obtain ⟨graph', inMir, same⟩ := functions.symm.mem member
    obtain ⟨resolved, exact⟩ := rows fn locals graph' inMir
    refine ⟨same.symm.ownersResolved resolved, fun root ty declared => ?_⟩
    rw [mutable, exact root ty declared, same.symm.retainsMutableOwner_eq]
  · rw [mutable] at inMutable
    obtain ⟨locals, graph, ty, inMir, declared, retains⟩ := listed fn roots root inMutable inRoots
    obtain ⟨graph', inOther, same⟩ := functions.mem inMir
    exact ⟨locals, graph', ty, inOther, declared, by rw [← same.retainsMutableOwner_eq]; exact retains⟩

/-- Owner mutability does not depend on block order: permuting the blocks of any graph, with the
same identifiers, edges and bodies, keeps the statement's truth value. -/
theorem preservesOwnerMutability_congr_blocks {core : CoreInput language}
    {mir other : MIR lang profile} (mutable : other.mutableLocals = mir.mutableLocals)
    (functions : SameFunctionBlocks mir.functions other.functions) :
    PreservesOwnerMutability core mir ↔ PreservesOwnerMutability core other :=
  ⟨preservesOwnerMutability_of_sameBlocks mutable functions,
    preservesOwnerMutability_of_sameBlocks mutable.symm functions.symm⟩

/-! ### Decision procedure -/

/-- Every root of `graph` that can retain a Core binder: the parameter roots of its entry blocks
and the roots its instructions bind. -/
def MIRGraph.retainingRoots (graph : MIRGraph lang) : List PlaceId :=
  graph.entryParamRoots.flatten ++
    graph.blocks.toList.flatMap fun block => block.body.flatMap (·.instruction.boundRoots)

/-- A root that retains a binder is among `MIRGraph.retainingRoots`. -/
theorem RetainsOwner.mem_retainingRoots {core : CoreInput language} {fn : FnId}
    {graph : MIRGraph lang} {owner : ConcreteSpec.Var} {root : PlaceId}
    (retains : RetainsOwner core fn graph owner root) : root ∈ graph.retainingRoots := by
  obtain ⟨_, _, ⟨roots, member, pair⟩ | ⟨site, _, bound⟩⟩ := retains
  · exact List.mem_append_left _ (List.mem_flatten.mpr ⟨roots, member, (List.of_mem_zip pair).2⟩)
  · refine List.mem_append_right _ ?_
    unfold MIRGraph.rootsBoundAtSite at bound
    simp only [List.mem_flatMap] at bound ⊢
    obtain ⟨block, inBlocks, op, inBody, inRoots⟩ := bound
    refine ⟨block, inBlocks, op, inBody, ?_⟩
    split at inRoots
    · exact inRoots
    · cases inRoots

/-- `OwnersResolved` as a check (`checkOwnersResolved_iff`). -/
def checkOwnersResolved (core : CoreInput language) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : MIRGraph lang) : Bool :=
  match AList.lookup core.machineProgram.body.fns fn with
  | none => true
  | some function =>
    graph.entryParamRoots.all (·.length == function.params.length) &&
    (stmtBindingSites function.body).all (fun (_, site) =>
      (graph.rootsBoundAtSite site).all fun bound =>
        (graph.rootsBoundAtSite site).all (bound == ·)) &&
    graph.retainingRoots.all (fun root =>
      (retainedOwners core fn graph root).all fun owner =>
        (retainedOwners core fn graph root).all (owner == ·)) &&
    (function.params.map Prod.fst ++ (stmtBindingSites function.body).map Prod.fst).all fun owner =>
      !coreOwnerMutable core owner ||
        locals.any fun slot => (retainedOwners core fn graph slot.1).contains owner

theorem checkOwnersResolved_iff {core : CoreInput language} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : MIRGraph lang} :
    checkOwnersResolved core fn locals graph = true ↔ OwnersResolved core fn locals graph := by
  unfold checkOwnersResolved OwnersResolved
  cases found : AList.lookup core.machineProgram.body.fns fn with
  | none => simp
  | some function =>
    simp only [Option.some.injEq, forall_eq', Bool.and_eq_true, List.all_eq_true, beq_iff_eq,
      Bool.or_eq_true, Bool.not_eq_true', List.any_eq_true, List.contains_iff_mem]
    rw [and_assoc, and_assoc]
    refine and_congr Iff.rfl (and_congr ?_ (and_congr ?_ ?_))
    · constructor
      · intro h owner site member bound inBound other inOther
        exact h (owner, site) member bound inBound other inOther
      · intro h pair member bound inBound other inOther
        exact h pair.1 pair.2 member bound inBound other inOther
    · constructor
      · intro h root owner inOwner other inOther
        exact h root (Concrete.Interfaces.mem_retainedOwners.mp inOwner).mem_retainingRoots
          owner inOwner other inOther
      · intro h root _ owner inOwner other inOther
        exact h root owner inOwner other inOther
    · refine forall_congr' fun owner => forall_congr' fun _ => ?_
      constructor
      · rintro (immutable | ⟨slot, declared, retained⟩) mutable
        · rw [immutable] at mutable; cases mutable
        · exact ⟨slot.1, slot.2, declared, retained⟩
      · intro h
        cases mutable : coreOwnerMutable core owner
        · exact .inl rfl
        · obtain ⟨root, ty, declared, retained⟩ := h mutable
          exact .inr ⟨(root, ty), declared, retained⟩

/-- `PreservesOwnerMutability` as a check (`checkOwnerMutability_iff`). -/
def checkOwnerMutability (core : CoreInput language) (mir : MIR lang profile) : Bool :=
  (mir.functions.all fun row => checkOwnersResolved core row.1 row.2.1 row.2.2 &&
    row.2.1.all fun slot =>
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
    · intro h fn locals graph row
      obtain ⟨resolved, slots⟩ := h (fn, locals, graph) row
      exact ⟨checkOwnersResolved_iff.mp resolved, fun root ty slot => slots (root, ty) slot⟩
    · intro h row member
      obtain ⟨resolved, slots⟩ := h row.1 row.2.1 row.2.2 member
      exact ⟨checkOwnersResolved_iff.mpr resolved, fun slot inSlot => slots slot.1 slot.2 inSlot⟩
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

/-! ### Lowerings with no mutable binder -/

/-- The ownership table declares no mutable binder, as a computable check. -/
theorem ownership_immutable_of_all {core : CoreInput language}
    (checked : (core.machineProgram.ownership.all fun entry => !entry.2.mutable) = true) :
    ∀ owner descriptor, (owner, descriptor) ∈ core.machineProgram.ownership →
      descriptor.mutable = false := by
  intro owner descriptor member
  have := List.all_eq_true.mp checked _ member
  simpa using this

/-- With no mutable Core binder and no mutable MIR root, owner mutability is preserved once every
lowered function has the Core parameter arity at its entry blocks, binds at most one root per
Core binding site, and retains at most one Core binder at each root. -/
theorem preservesOwnerMutability_of_immutable {core : CoreInput language} {mir : MIR lang profile}
    (immutable : ∀ owner descriptor, (owner, descriptor) ∈ core.machineProgram.ownership →
      descriptor.mutable = false)
    (noMutableRoot : mir.mutableLocals = [])
    (occurrences : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      ∀ function, AList.lookup core.machineProgram.body.fns fn = some function →
        (∀ roots ∈ graph.entryParamRoots, roots.length = function.params.length) ∧
        ∀ owner site, (owner, site) ∈ stmtBindingSites function.body →
          ∀ bound ∈ graph.rootsBoundAtSite site, ∀ other ∈ graph.rootsBoundAtSite site,
            bound = other)
    (single : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions → ∀ root owner other,
      RetainsOwner core fn graph owner root → RetainsOwner core fn graph other root → owner = other) :
    PreservesOwnerMutability core mir := by
  have ownerImmutable : ∀ owner, coreOwnerMutable core owner = false := by
    intro owner
    unfold coreOwnerMutable
    cases found : AList.lookup core.machineProgram.ownership owner with
    | none => rfl
    | some descriptor => simpa using immutable owner descriptor (AList.lookup_mem found)
  refine ⟨fun fn locals graph member => ⟨fun function found => ?_, ?_⟩, ?_⟩
  · obtain ⟨arity, unique⟩ := occurrences fn locals graph member function found
    refine ⟨arity, unique, fun root owner inOwner other inOther =>
      single fn locals graph member root owner other (Concrete.Interfaces.mem_retainedOwners.mp inOwner)
        (Concrete.Interfaces.mem_retainedOwners.mp inOther), fun owner _ mutable => ?_⟩
    rw [ownerImmutable] at mutable
    cases mutable
  · intro root _ _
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
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.SameBlocks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.MIRGraph.retainingRoots.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.checkOwnersResolved.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Interfaces.checkOwnerMutability.eq_1
