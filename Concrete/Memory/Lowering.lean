import Concrete.Memory
import ConcreteSpec.Tactics
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation
import Concrete.GroupTable

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private theorem slice_scalar_copy {slice : Slice} {ty : EarlyTy}
    (scalar : ((sliceLanguage slice).scalarType ty).isSome) :
    (sliceLanguage slice).operands.isCopy ty = true := by
  cases ty with
  | scalar => rfl
  | nominal => cases scalar

/-- Looking up a key-preserving image of an association list reads the first entry for the key. -/
theorem lookup_map_of_key {κ α β : Type} [DecidableEq κ] (f : κ × α → κ × β)
    (key : ∀ e, (f e).1 = e.1) : ∀ (l : AList κ α) (k : κ),
    AList.lookup (List.map f l) k = (AList.lookup l k).map fun a => (f (k, a)).2
  | [], _ => rfl
  | (k', a) :: rest, k => by
    have same := key (k', a)
    cases hfe : f (k', a) with
    | mk k'' b =>
      rw [hfe] at same
      dsimp only at same
      subst same
      rw [List.map_cons, hfe, AList.lookup_cons, AList.lookup_cons]
      by_cases hk : k'' = k
      · subst hk
        simp [hfe]
      · simp only [hk, ite_false]
        exact lookup_map_of_key f key rest k

/-- Each virtual root in the early MIR promotion inventory has a declared Copy type. The class
and the type are read through the same function row, so no table well-formedness is needed. -/
theorem slice_promotionView_virtual_copy {slice : Slice} {profile : Profile}
    (mir : MIR (sliceLoweringLanguage slice) profile) :
    (mir.promotionView (language := sliceLanguage slice)).VirtualRootsCopy
      (language := sliceLanguage slice) := by
  intro fn root virtual
  unfold Interfaces.Memory.classAt at virtual
  unfold Interfaces.Memory.rootType
  simp only [MIR.promotionView] at virtual ⊢
  rw [lookup_map_of_key _ (fun ⟨_, _, _⟩ => rfl)] at virtual ⊢
  cases row : AList.lookup (mir.logicalView (language := sliceLanguage slice)).functions fn with
  | none => rw [row] at virtual; cases virtual
  | some entry =>
    obtain ⟨locals, graph⟩ := entry
    rw [row] at virtual
    simp only [Option.map_some, Option.bind_eq_bind, Option.bind_some] at virtual ⊢
    unfold classifyLocals at virtual
    rw [lookup_map_of_key _ (fun ⟨_, _⟩ => rfl)] at virtual
    cases declared : AList.lookup locals root with
    | none => rw [declared] at virtual; cases virtual
    | some ty =>
      rw [declared] at virtual
      simp only [Option.map_some, Option.some.injEq] at virtual
      exact ⟨ty, rfl, slice_scalar_copy ((storageClass_virtual_iff mir _ _ ty).mp virtual).1⟩

/-- The same Copy restriction holds for the Memory inventory certified by the producer. -/
theorem slice_promotionSound_virtual_copy {slice : Slice} {profile : Profile}
    {mir : MIR (sliceLoweringLanguage slice) profile}
    {memory : Interfaces.Memory (sliceLoweringLanguage slice) profile}
    (promotion : PromotionSound (language := sliceLanguage slice) mir memory)
    {fn : FnId} {classes} {root : PlaceId} (table : (fn, classes) ∈ memory.storage)
    (virtual : (root, .virtual) ∈ classes) :
    ∃ locals graph ty, (fn, locals, graph) ∈ memory.functions ∧ (root, ty) ∈ locals ∧
      (sliceLanguage slice).operands.isCopy ty = true := by
  obtain ⟨ty, _, _, locals, graph, _, _, member, declared, scalar, _⟩ :=
    promotion.2 fn classes root table virtual
  exact ⟨locals, graph, ty, member, declared, slice_scalar_copy scalar⟩

section
variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Looking up a stored block by its unique ID returns that block. -/
theorem findBlock_of_mem {P I T : Type} {blocks : Array (Block P I T)} {b : Block P I T}
    (unique : (blocks.toList.map Block.id).Nodup) (member : b ∈ blocks.toList) :
    blocks.find? (·.id == b.id) = some b := by
  rw [← Array.find?_toList]
  generalize blocks.toList = bs at *
  induction bs with
  | nil => cases member
  | cons a rest ih =>
    obtain ⟨fresh, nd⟩ := List.nodup_cons.mp unique
    rcases List.mem_cons.mp member with rfl | h
    · simp
    · have ne : a.id ≠ b.id := fun eq => fresh (List.mem_map.mpr ⟨_, h, eq.symm⟩)
      simpa [List.find?_cons, ne] using ih nd h

private theorem classifyRead_formationOperand (c : PlaceId → StorageClass) {ty}
    (r : MemoryRead language.operands.Ty lang.literal ty) :
    (classifyRead c r).formationOperand = r.formationOperand := by
  cases r <;> rfl

private theorem classifyArgs_formationOperands (c : PlaceId → StorageClass) {types}
    (args : Args (MemoryRead language.operands.Ty lang.literal) types) :
    (classifyArgs c args).formationOperands MemoryRead.formationOperand =
    args.formationOperands MemoryRead.formationOperand := by
  induction args with
  | nil => rfl
  | cons x xs ih => simp only [classifyArgs, Args.formationOperands, classifyRead_formationOperand, ih]

theorem classifyInst_formationFacts (c : PlaceId → StorageClass) (i : MemoryInst lang) :
    (classifyInst c i).formationFacts = i.formationFacts := by
  cases i <;> simp only [classifyInst, MemoryInst.formationFacts, classifyArgs_formationOperands,
    classifyRead_formationOperand, classifyPlace, classifyParam, classifyArg, List.map_map,
    Function.comp_def, Option.toList_map, Option.map_map]
  all_goals rfl

theorem classifyTerm_formationOperands (c : PlaceId → StorageClass) (t : MemoryTerm lang) :
    (classifyTerm c t).formationOperands = t.formationOperands := by
  cases t <;> simp [classifyTerm, MemoryTerm.formationOperands, classifyEdge,
    classifyArg, Option.toList_map, List.map_map, Function.comp_def, classifyRead_formationOperand]

theorem promotionView_instructionsFormed (mir : MIR lang profile) :
    (mir.promotionView (language := language)).InstructionsFormed language ↔
    (mir.logicalView (language := language)).InstructionsFormed language := by
  rw [← Interfaces.Memory.checkInstructionsFormed_iff, ← Interfaces.Memory.checkInstructionsFormed_iff]
  simp [Interfaces.Memory.checkInstructionsFormed, MIR.promotionView, classifyGraph,
    classifyParam, classifyPlace, classifyInst_formationFacts, classifyTerm_formationOperands]

private theorem classified_read_places (c : PlaceId → StorageClass) {ty} (r : MemoryRead _ lang.literal ty) :
    (classifyRead c r).promotionPlaces = r.promotionPlaces.map (classifyParam c) := by
  cases r <;> rfl

private theorem classified_arg_places (c : PlaceId → StorageClass) {tys} (as : Args (MemoryRead _ lang.literal) tys) :
    (classifyArgs c as).promotionPlaces = as.promotionPlaces.map (classifyParam c) := by
  induction as with
  | nil => rfl
  | cons x xs ih => simp only [classifyArgs, Args.promotionPlaces, classified_read_places, ih, List.map_append]

private theorem classified_inst_places (c : PlaceId → StorageClass) (i : MemoryInst lang) :
    (classifyInst c i).promotionPlaces = i.promotionPlaces.map (classifyParam c) := by
  cases i <;> simp [classifyInst, MemoryInst.promotionPlaces, classified_read_places, classified_arg_places,
    List.map_flatMap, List.flatMap_map, Option.toList_map, classifyArg, classifyParam, Function.comp_def]

private theorem classified_term_places (c : PlaceId → StorageClass) (t : MemoryTerm lang) :
    MemoryTerm.promotionPlaces (classifyTerm c t) = t.promotionPlaces.map (classifyParam c) := by
  cases t <;> simp [classifyTerm, MemoryTerm.promotionPlaces, classifyEdge, classifyArg,
    List.map_flatMap, List.flatMap_map, Option.toList_map, classified_read_places]

private theorem read_places_valid (ls : LocalTypes language.operands.Ty) {ty} (r : MemoryRead _ lang.literal ty)
    (h : r.formationOperand.check language ls = true) :
    ∀ p ∈ r.promotionPlaces, placeValid language ls p.2.logical = true := by
  cases r <;> simp_all [MemoryRead.promotionPlaces, MemoryRead.formationOperand, OperandFact.check]

private theorem arg_places_valid (ls : LocalTypes language.operands.Ty) {tys}
    (as : Args (MemoryRead _ lang.literal) tys)
    (h : ∀ f ∈ as.formationOperands MemoryRead.formationOperand, f.check language ls = true) :
    ∀ p ∈ as.promotionPlaces, placeValid language ls p.2.logical = true := by
  induction as with
  | nil => simp [Args.promotionPlaces]
  | cons x xs ih =>
    simp only [Args.formationOperands, List.forall_mem_cons] at h
    simpa only [Args.promotionPlaces, List.forall_mem_append] using And.intro (read_places_valid ls x h.1) (ih h.2)

private theorem inst_places_valid (ls : LocalTypes language.operands.Ty) {ds target sigs}
    (i : MemoryInst lang) (h : i.formationFacts.check language ds target sigs ls = true) :
    ∀ p ∈ i.promotionPlaces, placeValid language ls p.2.logical = true := by
  cases i <;> simp only [MemoryInst.promotionPlaces, MemoryInst.formationFacts,
    InstructionFacts.check, Bool.and_eq_true, List.all_eq_true, List.forall_mem_cons,
    List.forall_mem_append, List.forall_mem_map, List.forall_mem_flatMap, OperandFact.check] at *
  case bind | assign => exact ⟨h.1.2.1, read_places_valid _ _ h.1.1⟩
  case op d _ args _ ads =>
    exact ⟨h.1.1, arg_places_valid _ args h.1.2, fun p hp =>
      List.all_eq_true.mp (Bool.and_eq_true_iff.mp h.2).2 _ (List.mem_map_of_mem hp)⟩
  case addWithOverflow => exact ⟨h.1.2.2.1, h.1.2.2.2.1, read_places_valid _ _ h.1.1, read_places_valid _ _ h.1.2.1⟩
  case beginLifetime | endLifetime => simp
  case destructure => exact h.1
  case call => exact ⟨h.1.2, fun a ha => read_places_valid ls _ (h.1.1 a ha)⟩

private theorem term_places_valid (ls : LocalTypes language.operands.Ty) (t : MemoryTerm lang)
    (h : ∀ f ∈ t.formationOperands, f.check language ls = true) :
    ∀ p ∈ t.promotionPlaces, placeValid language ls p.2.logical = true := by
  cases t <;> simp only [MemoryTerm.promotionPlaces, MemoryTerm.formationOperands,
    List.forall_mem_cons, List.forall_mem_append, List.forall_mem_map, List.forall_mem_flatMap] at *
  case ret | jump => exact fun a ha => read_places_valid ls _ (h a ha)
  case branch => exact ⟨read_places_valid ls _ h.1, fun a ha => read_places_valid ls _ (h.2.1 a ha),
    fun a ha => read_places_valid ls _ (h.2.2 a ha)⟩
  case trap | invalid => simp

theorem placeValid_lookup {ls : LocalTypes language.operands.Ty} {ty} (p : Place _ ty)
    (h : placeValid language ls p = true) :
    ∃ rootTy, AList.lookup ls p.root = some rootTy ∧ p.path.foldlM language.fieldType rootTy = some ty := by
  letI := language.typeDecidableEq
  unfold placeValid at h
  split at h <;> try contradiction
  rename_i rootTy found
  split at h <;> try contradiction
  rename_i t resolved
  exact ⟨_, found, of_decide_eq_true h ▸ resolved⟩

/-- Shared instruction formation checks every root and path used by promotion. -/
theorem promotionPlace_valid {m : Interfaces.Memory lang profile} (formed : m.InstructionsFormed language)
    {fn ls g} (hf : (fn, ls, g) ∈ m.functions) {b : MemoryBlock lang} (hb : b ∈ g.blocks.toList)
    {p} (hp : p ∈ MemoryBlock.promotionPlaces b) : placeValid language ls p.2.logical = true := by
  obtain ⟨params, body, term⟩ := formed _ hf _ hb
  rcases List.mem_append.mp hp with h | h
  · rcases List.mem_append.mp h with h | h
    · exact params _ h
    · obtain ⟨op, ho, h⟩ := List.mem_flatMap.mp h
      exact inst_places_valid ls _ (body _ ho) _ h
  · exact term_places_valid ls _ term _ h

private theorem slice_place_lookup {slice : Slice} {ls : LocalTypes EarlyTy} {ty}
    (p : Place EarlyTy ty) (valid : placeValid (sliceLanguage slice) ls p = true) :
    p.path = [] ∧ AList.lookup ls p.root = some ty := by
  obtain ⟨rootTy, found, resolved⟩ := placeValid_lookup (language := sliceLanguage slice) p valid
  cases path : p.path with
  | nil =>
    rw [path] at resolved
    change some rootTy = some ty at resolved
    cases resolved
    exact ⟨rfl, found⟩
  | cons _ _ => rw [path] at resolved; contradiction

private theorem classified_block_places {c : PlaceId → StorageClass} (b : MemoryBlock lang) :
    MemoryBlock.promotionPlaces {b with
      params := b.params.map (classifyParam c)
      body := b.body.map fun op => {op with instruction := classifyInst c op.instruction}
      ending := classifyTerm c b.ending} = (MemoryBlock.promotionPlaces b).map (classifyParam c) := by
  simp only [MemoryBlock.promotionPlaces, List.flatMap_map, classified_inst_places, classified_term_places,
    List.map_flatMap, List.map_append]

private theorem classifyLocals_escaping (mir : MIR lang profile) (fn : FnId)
    (ls : LocalTypes language.operands.Ty) {root : PlaceId} (escape : mir.Escapes fn root) :
    (AList.lookup (classifyLocals (language := language) mir fn ls) root).getD .materialized =
      .materialized := by
  cases hit : AList.lookup (classifyLocals (language := language) mir fn ls) root with
  | none => rfl
  | some storage =>
    obtain ⟨⟨place, ty⟩, _, eq⟩ := List.mem_map.mp (AList.lookup_mem hit)
    cases eq
    simp [storageClass, (escapes_iff mir fn root).mpr escape]

private theorem promotionView_addressesMaterialized (mir : MIR lang profile) :
    (mir.promotionView (language := language)).AddressesMaterialized := by
  rintro _ hFn _ hBlock _ hInst addr hAddr
  obtain ⟨⟨fn, ls, oldGraph⟩, src, rfl⟩ := List.mem_map.mp hFn
  obtain ⟨⟨owner, originalLocals, graph⟩, srcFn, eq⟩ := List.mem_map.mp src
  cases eq
  obtain ⟨_, member, rfl⟩ := List.mem_map.mp (Array.toList_map .. ▸ hBlock)
  obtain ⟨block, srcBlock, rfl⟩ := List.mem_map.mp (Array.toList_map .. ▸ member)
  obtain ⟨_, instMember, rfl⟩ := List.mem_map.mp hInst
  obtain ⟨⟨origin, inst⟩, srcInst, rfl⟩ := List.mem_map.mp instMember
  cases inst <;> simp only [MIR.logicalInstruction, classifyInst, MemoryInst.addressOperands] at hAddr
  all_goals try contradiction
  case op opcode types ty dst tag args checks addresses =>
    obtain ⟨_, hLogical, rfl⟩ := List.mem_map.mp hAddr
    obtain ⟨addr, member, rfl⟩ := List.mem_map.mp hLogical
    apply classifyLocals_escaping
    obtain ⟨index, indexed⟩ := List.mem_iff_getElem?.mp srcInst
    let op : MIR.Occurrence _ :=
      ⟨owner, block.id, index, origin, .operator opcode,
        args.identities ++ addresses.map (fun p => (p.1, .address p.2.root p.2.path)), checks⟩
    refine ⟨op, ?_, rfl, addr.1, addr.2.path, List.mem_append_right _ (List.mem_map_of_mem member)⟩
    exact List.mem_flatMap.mpr ⟨_, srcFn, List.mem_flatMap.mpr ⟨_, srcBlock,
      List.mem_filterMap.mpr ⟨(_, index), List.mem_zipIdx_iff_getElem?.mpr indexed, rfl⟩⟩⟩

/-- Classification of every operand uses the storage table chosen for its own function.
In the early slices field lookup rejects nonempty paths. Every declared non-scalar
root has a layout when the program is materializable. -/
theorem promotionView_promotionPlacesWF {slice : Slice} {low : LoweringLanguage EarlyTy}
    (mir : MIR low profile) (tables : (mir.logicalView (language := sliceLanguage slice)).TablesWF)
    (mat : Materializable (language := sliceLanguage slice) mir)
    (formed : (mir.promotionView (language := sliceLanguage slice)).InstructionsFormed (sliceLanguage slice)) :
    (mir.promotionView (language := sliceLanguage slice)).PromotionPlacesWF (sliceLanguage slice) := by
  have places : ∀ fn ∈ (mir.promotionView (language := sliceLanguage slice)).functions,
      ∀ b ∈ fn.2.2.blocks.toList, ∀ p ∈ (MemoryBlock.promotionPlaces b),
        AList.lookup ((AList.lookup (mir.promotionView (language := sliceLanguage slice)).storage fn.1).getD [])
          p.2.logical.root = some p.2.storage ∧ (p.2.storage = .virtual → p.2.logical.path = []) ∧
        typeValid (sliceLanguage slice) mir.declarations profile.memoryTarget p.1 = true := by
    with_unfolding_all
      let lang := sliceLanguage slice
      have logFormed := (promotionView_instructionsFormed (language := lang) mir).mp formed
      rintro _ hFn b hb p hp
      obtain ⟨⟨fn, ls, graph⟩, hm, rfl⟩ := List.mem_map.mp hFn
      let classes := classifyLocals (language := lang) mir fn ls
      let c := fun r => (AList.lookup classes r).getD .materialized
      obtain ⟨old, ho, rfl⟩ := List.mem_map.mp (Array.toList_map .. ▸ hb)
      have allPlaces := classified_block_places (language := lang) (c := c) old
      have fromOld : p ∈ (MemoryBlock.promotionPlaces old).map (classifyParam c) := allPlaces ▸ hp
      obtain ⟨original, member, rfl⟩ := List.mem_map.mp fromOld
      have valid := promotionPlace_valid logFormed hm ho member
      obtain ⟨path, found⟩ := slice_place_lookup _ valid
      have hl := AList.lookup_mem found
      have hcn : (List.map Prod.fst classes).Nodup := by
        simpa [classes, classifyLocals, List.map_map, Function.comp_def] using (tables.2.2.2.2.2.2 fn ls graph hm).1
      have classLookup : AList.lookup classes original.2.logical.root =
          some (storageClass (language := lang) mir fn original.2.logical.root original.1) :=
        AList.lookup_of_mem hcn (List.mem_map_of_mem hl)
      have stored : AList.lookup (mir.promotionView (language := lang)).storage fn = some classes := by
        apply AList.lookup_of_mem
        · simpa [MIR.promotionView, List.map_map, Function.comp_def] using tables.1
        · exact List.mem_map.mpr ⟨(fn, ls, graph), hm, rfl⟩
      refine ⟨?_, fun _ => path, ?_⟩
      · change AList.lookup ((AList.lookup (mir.promotionView (language := lang)).storage fn).getD []) original.2.logical.root =
            some (AList.lookup classes original.2.logical.root |>.getD .materialized)
        simp only [stored, Option.getD_some, classLookup]
      · change typeValid lang mir.declarations profile.memoryTarget original.1 = true
        cases scalar : lang.scalarType original.1 with
        | some _ => simp [typeValid, scalar]
        | none =>
          obtain ⟨⟨_, _, g⟩, hM, hEq⟩ := List.mem_map.mp hm
          cases hEq
          obtain ⟨d, layout, _⟩ := mat _ _ g hM _ _ hl (Or.inl (by rw [show (sliceLanguage slice).scalarType _ = none from scalar]; rfl))
          simp [typeValid, lang, layout]
  exact ⟨fun fn hf b hb p hp => (places fn hf b hb p hp).2.1,
    promotionView_addressesMaterialized (language := sliceLanguage slice) mir,
    fun fn hf b hb p hp => ⟨(places fn hf b hb p hp).1, (places fn hf b hb p hp).2.2⟩⟩

private theorem classifyTerm_origins (classify : PlaceId → StorageClass) (term : MemoryTerm lang) :
    (classifyTerm classify term).origins = term.origins := by
  cases term <;> rfl

private theorem classifyGraph_origins (classes : AList PlaceId StorageClass) (graph : MemoryGraph lang) :
    (classifyGraph classes graph).origins Terminator.origins = graph.origins Terminator.origins := by
  simp only [classifyGraph, Interfaces.CFG.origins, Array.toList_map, List.flatMap_map,
    Function.comp_def, List.map_map, classifyTerm_origins]

/-- A materialized root whose type has no valid layout on the selected profile. -/
structure MissingLayout (Ty : Type) where
  fn : FnId
  root : PlaceId
  ty : Ty

private def rootLayouts (mir : MIR lang profile) (fn : FnId) (locals : LocalTypes language.operands.Ty) :
    Except (MissingLayout language.operands.Ty) (AList PlaceId ConcreteSpec.StageInterface.Layout) := do
  locals.filterMapM fun (root, ty) =>
    match storageClass (language := language) mir fn root ty with
    | .virtual => pure none
    | .materialized =>
      match language.layout mir.declarations profile.memoryTarget ty with
      | some layout => if layout.WellFormed profile.memoryTarget then pure (some (root, layout)) else throw ⟨fn, root, ty⟩
      | none => throw ⟨fn, root, ty⟩

private theorem classifyLocals_keys (mir : MIR lang profile) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) :
    List.map Prod.fst (classifyLocals (language := language) mir fn locals) =
      List.map Prod.fst locals := by
  simp only [classifyLocals, List.map_map]
  rfl

/-- Ordered traversal of a compiler table. Both membership directions matter:
checking just existing outputs would admit a missing layout or block. -/
structure Traversal {α β : Type} (rel : α → β → Prop) (xs : List α) (ys : List β) : Prop where
  forward : ∀ x ∈ xs, ∃ y ∈ ys, rel x y
  backward : ∀ y ∈ ys, ∃ x ∈ xs, rel x y
  keys : ∀ {κ : Type} (left : α → κ) (right : β → κ),
    (∀ x y, rel x y → left x = right y) → xs.map left = ys.map right

theorem traversal_mapM {α β ε : Type} (f : α → Except ε β) {xs ys}
    (ok : xs.mapM f = .ok ys) : Traversal (fun x y => f x = .ok y) xs ys := by
  induction xs generalizing ys with
  | nil =>
    cases ok
    exact ⟨nofun, nofun, fun _ _ _ => rfl⟩
  | cons x xs ih =>
    rw [List.mapM_cons] at ok
    cases head : f x <;> cases tail : xs.mapM f <;>
      simp only [head, tail, bind, Except.bind, pure, Except.pure, reduceCtorEq] at ok
    rename_i y ys'
    cases ok
    obtain ⟨forward, backward, keys⟩ := ih tail
    constructor
    · intro a h
      rcases List.mem_cons.mp h with rfl | h
      · exact ⟨_, .head _, head⟩
      · obtain ⟨b, hb, rel⟩ := forward _ h
        exact ⟨b, .tail _ hb, rel⟩
    · intro b h
      rcases List.mem_cons.mp h with rfl | h
      · exact ⟨_, .head _, head⟩
      · obtain ⟨a, ha, rel⟩ := backward _ h
        exact ⟨a, .tail _ ha, rel⟩
    · intro κ left right same
      simp only [List.map_cons, same _ _ head, keys left right same]

private structure RootLayoutsMatch (mir : MIR lang profile) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (slots : AList PlaceId Layout) : Prop where
  keys : (List.map Prod.fst slots).Sublist (List.map Prod.fst locals)
  complete : ∀ root ty, (root, ty) ∈ locals →
    storageClass (language := language) mir fn root ty = .materialized →
    ∃ d, (root, d) ∈ slots ∧ language.layout mir.declarations profile.memoryTarget ty = some d
  sound : ∀ root d, (root, d) ∈ slots → ∃ ty, (root, ty) ∈ locals ∧
    storageClass (language := language) mir fn root ty = .materialized ∧
    language.layout mir.declarations profile.memoryTarget ty = some d ∧ d.WellFormed profile.memoryTarget

private theorem rootLayouts_match (mir : MIR lang profile) (fn : FnId)
    {locals : LocalTypes language.operands.Ty} {slots}
    (ok : rootLayouts mir fn locals = .ok slots) :
    RootLayoutsMatch (language := language) mir fn locals slots := by
  induction locals generalizing slots with
  | nil =>
    invert_step ok
    exact ⟨.slnil, fun _ _ => nofun, fun _ _ => nofun⟩
  | cons pair rest ih =>
    obtain ⟨root, ty⟩ := pair
    unfold rootLayouts at ok
    rw [List.filterMapM_cons] at ok
    simp only [← rootLayouts.eq_1] at ok
    cases cls : storageClass (language := language) mir fn root ty with
    | virtual =>
      simp only [cls, bind, Except.bind, pure, Except.pure] at ok
      have tail := ih ok
      refine ⟨tail.keys.cons _, ?_, fun p d mem => ?_⟩
      · intro p t mem c
        crush_mem at mem
        · rw [cls] at c; contradiction
        · exact tail.complete p t ‹_› c
      · obtain ⟨t, ht, c, l, wf⟩ := tail.sound p d mem
        exact ⟨t, .tail _ ht, c, l, wf⟩
    | materialized =>
      simp only [cls] at ok
      crush_except
      subst_vars
      have tail := ih ‹_›
      refine ⟨tail.keys.cons_cons _, ?_, ?_⟩
      · intro p t mem c
        crush_mem at mem
        · exact ⟨_, .head _, ‹_›⟩
        · obtain ⟨slot, hm, desc⟩ := tail.complete p t ‹_› c
          exact ⟨slot, .tail _ hm, desc⟩
      · intro p slot mem
        crush_mem at mem
        · exact ⟨ty, .head _, cls, ‹_›, ‹_›⟩
        · obtain ⟨t, hm, c, desc, valid⟩ := tail.sound p slot ‹_›
          exact ⟨t, .tail _ hm, c, desc, valid⟩

/-- Storage-annotated CFGs awaiting lifetime placement. The source MIR
still owns the project, entry and signatures at this point. -/
structure PreparedGraphs (lang : LoweringLanguage language.operands.Ty) (profile : Profile) where
  functions : AList FnId (LocalTypes language.operands.Ty × MemoryGraph lang)
  storage : AList FnId (AList PlaceId StorageClass)
  layouts : AList FnId (AList PlaceId ConcreteSpec.StageInterface.Layout)

def prepareGraph (mir : MIR lang profile) :
    Except (MissingLayout language.operands.Ty) (PreparedGraphs lang profile) := do
  let view := mir.logicalView
  let promoted := mir.promotionView (language := language)
  let layouts ← view.functions.mapM fun (fn, locals, _) => do
    return (fn, ← rootLayouts mir fn locals)
  return {
    functions := promoted.functions
    storage := promoted.storage
    layouts}

/-- When every declared local is virtual, preparation succeeds with no layouts. -/
theorem prepareGraph_of_virtual {mir : MIR lang profile}
    (virtual : ∀ f ∈ (mir.logicalView (language := language)).functions, ∀ l ∈ f.2.1,
      storageClass (language := language) mir f.1 l.1 l.2 = .virtual) :
    prepareGraph (language := language) mir = .ok
      ⟨(mir.promotionView (language := language)).functions,
        (mir.promotionView (language := language)).storage,
        List.map (fun f => (f.1, ([] : AList PlaceId ConcreteSpec.StageInterface.Layout)))
          (mir.logicalView (language := language)).functions⟩ := by
  have empty (fn : FnId) (locals : LocalTypes language.operands.Ty)
      (all : ∀ l ∈ locals, storageClass (language := language) mir fn l.1 l.2 = .virtual) :
      rootLayouts (language := language) mir fn locals = .ok [] := by
    unfold rootLayouts
    induction locals with
    | nil => rfl
    | cons l rest ih =>
      rw [List.filterMapM_cons]
      simp only [all l (.head _), bind, Except.bind, pure, Except.pure]
      exact ih fun m h => all m (.tail _ h)
  have layouts : ∀ fs : List (FnId × LocalTypes language.operands.Ty × MemoryGraph lang),
      (∀ f ∈ fs, ∀ l ∈ f.2.1, storageClass (language := language) mir f.1 l.1 l.2 = .virtual) →
      fs.mapM (fun (fn, locals, _) => do
        return (fn, ← rootLayouts (language := language) mir fn locals)) =
        Except.ok (fs.map fun f => (f.1, ([] : AList PlaceId ConcreteSpec.StageInterface.Layout))) := by
    intro fs all
    induction fs with
    | nil => rfl
    | cons f rest ih =>
      rw [List.mapM_cons, ih fun g h => all g (.tail _ h)]
      simp only [empty f.1 f.2.1 (all f (.head _)), bind, Except.bind, pure, Except.pure,
        List.map_cons]
  unfold prepareGraph
  exact congrArg (· >>= fun tables => Except.ok (PreparedGraphs.mk _ _ tables)) (layouts _ virtual)

/-- MIR handoff and the executable lowering use the same classification, including the
storage tag on each individual place in every function. -/
theorem prepareGraph_promotionView {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs) :
    graphs.functions = (mir.promotionView (language := language)).functions ∧
    graphs.storage = (mir.promotionView (language := language)).storage := by
  unfold prepareGraph at prepared
  simp only [bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · cases prepared
    exact ⟨rfl, rfl⟩

/-! `prepareGraph` classifies every local with `storageClass`, whose `escapes` rebuilds
`mir.operations` (every operand identity of the program) for each local, twice: once in
`MIR.promotionView` and once in `rootLayouts`. The compiled form below collects each function's
address-taken roots in one pass over `mir.operations` for the whole program
(`addressTakenTable`) and classifies from those lists; `prepareGraph_eq_prepareGraphFast`
proves it equal and is `@[csimp]`, so no theorem mentions it. -/

/-- The roots whose address an operation of `fn` takes, from one pass over `mir.operations`. -/
private def addressTaken (mir : MIR lang profile) (fn : FnId) : List PlaceId :=
  mir.operations.flatMap fun op =>
    if op.fn == fn then
      op.operands.filterMap fun operand => match operand.2 with
        | .address place _ => some place
        | _ => none
    else []

private theorem escapes_eq_contains (mir : MIR lang profile) (fn : FnId) (root : PlaceId) :
    escapes (language := language) mir fn root = (addressTaken mir fn).contains root := by
  rw [Bool.eq_iff_iff, escapes, List.any_eq_true, List.contains_iff_mem, addressTaken,
    List.mem_flatMap]
  constructor
  · rintro ⟨op, member, found⟩
    rw [Bool.and_eq_true, beq_iff_eq, takesAddress, List.any_eq_true] at found
    obtain ⟨sameFn, ⟨ty, read⟩, operand, address⟩ := found
    refine ⟨op, member, ?_⟩
    simp only [beq_iff_eq.mpr sameFn, ↓reduceIte, List.mem_filterMap]
    cases read <;> simp only [beq_iff_eq, reduceCtorEq] at address
    exact ⟨_, operand, by rw [address]⟩
  · rintro ⟨op, member, found⟩
    by_cases sameFn : op.fn == fn
    · simp only [sameFn, ↓reduceIte, List.mem_filterMap] at found
      obtain ⟨⟨ty, read⟩, operand, address⟩ := found
      refine ⟨op, member, ?_⟩
      rw [Bool.and_eq_true, takesAddress, List.any_eq_true]
      refine ⟨sameFn, ⟨ty, read⟩, operand, ?_⟩
      cases read <;> simp only [reduceCtorEq, Option.some.injEq] at address
      simp only [address, beq_self_eq_true]
    · simp only [sameFn, Bool.false_eq_true, ↓reduceIte, List.not_mem_nil] at found

/-- A hash of every field of a function identity (its name, its package's name and version, and
its module path), for `addressTakenTable` only. Equal identities hash equally, which is all the
table's lookup lemma needs. Hashing every field lets same-named functions of different modules or
packages hash differently; where their hashes collide they share a bucket, which costs lookup
time, not correctness. -/
private instance : Hashable FnId :=
  ⟨fun fn => fn.module.path.foldl (fun h name => mixHash h (hash name.text))
    (mixHash (mixHash (hash fn.name.text) (hash fn.module.package.name.text))
      (hash fn.module.package.version.token.text))⟩

/-- Every function's address-taken roots, from one pass over `mir.operations`. -/
private def addressTakenTable (mir : MIR lang profile) : Std.HashMap FnId (List PlaceId) :=
  groupTable (mir.operations.flatMap fun op =>
    op.operands.filterMap fun operand => match operand.2 with
      | .address place _ => some (op.fn, place)
      | _ => none)

private theorem addressTakenTable_getD (mir : MIR lang profile) (fn : FnId) :
    (addressTakenTable mir).getD fn [] = addressTaken mir fn := by
  rw [addressTakenTable, groupTable_getD, List.filterMap_flatMap, addressTaken]
  refine congrArg (List.flatMap · _) (funext fun op => ?_)
  rw [List.filterMap_filterMap]
  by_cases same : op.fn == fn
  · simp only [same, ↓reduceIte]
    congr 1
    funext operand
    cases operand.2 <;> simp [eq_of_beq same]
  · simp only [same, Bool.false_eq_true, ↓reduceIte, List.filterMap_eq_nil_iff]
    intro operand _
    cases operand.2 <;> simp [ne_of_beq_false (Bool.eq_false_iff.mpr same)]

/-- `storageClass` with the function's address-taken roots supplied. -/
private def storageClassIn (taken : List PlaceId) (root : PlaceId) (ty : language.operands.Ty) :
    StorageClass :=
  if (language.scalarType ty).isSome && !taken.contains root then .virtual else .materialized

private theorem storageClass_eq_storageClassIn (mir : MIR lang profile) (fn : FnId)
    (root : PlaceId) (ty : language.operands.Ty) :
    storageClass (language := language) mir fn root ty =
      storageClassIn (language := language) (addressTaken mir fn) root ty := by
  rw [storageClass, storageClassIn, escapes_eq_contains]

/-- `rootLayouts` with the function's address-taken roots supplied. -/
private def rootLayoutsIn (mir : MIR lang profile) (fn : FnId) (taken : List PlaceId)
    (locals : LocalTypes language.operands.Ty) :
    Except (MissingLayout language.operands.Ty) (AList PlaceId ConcreteSpec.StageInterface.Layout) := do
  locals.filterMapM fun (root, ty) =>
    match storageClassIn (language := language) taken root ty with
    | .virtual => pure none
    | .materialized =>
      match language.layout mir.declarations profile.memoryTarget ty with
      | some layout => if layout.WellFormed profile.memoryTarget then pure (some (root, layout)) else throw ⟨fn, root, ty⟩
      | none => throw ⟨fn, root, ty⟩

/-- `prepareGraph` with every function's address-taken roots collected in one pass. -/
private def prepareGraphFast (mir : MIR lang profile) :
    Except (MissingLayout language.operands.Ty) (PreparedGraphs lang profile) := do
  let view := mir.logicalView (language := language)
  let takenTable := addressTakenTable mir
  let classified := List.map (fun (fn, locals, graph) =>
    let taken := takenTable.getD fn []
    ((fn, locals, graph), taken,
      List.map (fun (root, ty) => (root, storageClassIn (language := language) taken root ty)) locals))
    view.functions
  let layouts ← classified.mapM fun ((fn, locals, _), taken, _) => do
    return (fn, ← rootLayoutsIn mir fn taken locals)
  return {
    functions := List.map (fun ((fn, locals, graph), _, classes) =>
      (fn, locals, classifyGraph classes graph)) classified
    storage := List.map (fun ((fn, _, _), _, classes) => (fn, classes)) classified
    layouts}

@[csimp] private theorem prepareGraph_eq_prepareGraphFast :
    @prepareGraph = @prepareGraphFast := by
  funext language lang profile mir
  have hClasses : ∀ fn (locals : LocalTypes language.operands.Ty),
      classifyLocals (language := language) mir fn locals =
        List.map (fun (root, ty) =>
          (root, storageClassIn (language := language) (addressTaken mir fn) root ty)) locals := by
    intro fn locals
    simp only [classifyLocals, storageClass_eq_storageClassIn]
  have hLayouts : ∀ fn (locals : LocalTypes language.operands.Ty),
      rootLayouts mir fn locals = rootLayoutsIn mir fn (addressTaken mir fn) locals := by
    intro fn locals
    simp only [rootLayouts, rootLayoutsIn, storageClass_eq_storageClassIn]
  simp only [prepareGraph, prepareGraphFast, MIR.promotionView, List.mapM_map, List.map_map,
    Function.comp_def, hClasses, hLayouts, addressTakenTable_getD]

/-- The prepared layout and storage tables are exact for any placement retaining
the ordered function/local declarations, resolving types in the source environment.
The sublist property also gives layout
key uniqueness, without trusting the layout query to deduplicate a table. -/
theorem prepareGraph_layouts {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    {memory : Interfaces.Memory lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs)
    (storage : memory.storage = graphs.storage) (layouts : memory.layouts = graphs.layouts)
    (decls : (List.map (fun e => (e.1, e.2.1)) memory.functions) =
      (List.map (fun e => (e.1, e.2.1)) graphs.functions))
    (source : mir.logicalView.TablesWF) :
    LayoutsMatch (profile := profile) language.layout {memory with declarations := mir.declarations} ∧
      (List.map Prod.fst memory.layouts = List.map Prod.fst mir.logicalView.functions) ∧
      (∀ fn slots, (fn, slots) ∈ memory.layouts → (List.map Prod.fst slots).Nodup) ∧
      ∀ table ∈ memory.layouts, ∀ slot ∈ table.2, slot.2.WellFormed profile.memoryTarget := by
  unfold prepareGraph MIR.promotionView at prepared
  simp only [bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · rename_i tables ht
    cases prepared
    let view := mir.logicalView (language := language)
    change memory.layouts = tables at layouts
    unfold LayoutsMatch
    rw [layouts]
    have traversed := traversal_mapM _ ht
    have record {x : FnId × LocalTypes language.operands.Ty × MemoryGraph lang}
        {y : FnId × AList PlaceId Layout}
        (rel : (do return (x.1, ← rootLayouts mir x.1 x.2.1)) = (Except.ok y)) :
        x.1 = y.1 ∧ RootLayoutsMatch (language := language) mir x.1 x.2.1 y.2 := by
      cases h : rootLayouts mir x.1 x.2.1 <;> simp [h, bind, Except.bind, pure, Except.pure] at rel
      subst y
      exact ⟨rfl, rootLayouts_match mir x.1 h⟩
    have keys : List.map Prod.fst view.functions = List.map Prod.fst tables :=
      traversed.keys _ _ fun _ _ h => (record h).1
    have tablesUnique := keys ▸ source.1
    have ds : (List.map (fun e => (e.1, e.2.1)) memory.functions) =
        (List.map (fun e => (e.1, e.2.1)) view.functions) := by
      simpa only [List.map_map, Function.comp_def] using decls
    have classes {fn locals graph} (member : (fn, locals, graph) ∈ view.functions) :
        AList.lookup memory.storage fn = some (classifyLocals (language := language) mir fn locals) := by
      rw [storage]
      apply AList.lookup_of_mem
      · simp only [List.map_map]; exact source.1
      · exact List.mem_map_of_mem member
    have localClass {fn locals graph root ty} (member : (fn, locals, graph) ∈ view.functions)
        (declared : (root, ty) ∈ locals) :
        AList.lookup (classifyLocals (language := language) mir fn locals) root =
          some (storageClass (language := language) mir fn root ty) := by
      apply AList.lookup_of_mem
      · rw [classifyLocals_keys]
        exact (source.2.2.2.2.2.2 fn locals graph member).1
      · exact List.mem_map_of_mem declared
    refine ⟨⟨?_, ?_⟩, keys.symm, ?_, ?_⟩
    · intro fn locals graph member root ty declared
      have d := List.mem_map_of_mem (f := fun e => (e.1, e.2.1)) member
      rw [ds] at d
      obtain ⟨⟨_, _, src⟩, hs, eq⟩ := List.mem_map.mp d
      cases eq
      refine ⟨_, classes hs, ?_⟩
      rw [localClass hs declared]
      cases c : storageClass (language := language) mir fn root ty with
      | virtual => exact .inl rfl
      | materialized =>
        obtain ⟨⟨_, slots⟩, ht', rel⟩ := traversed.forward _ hs
        obtain ⟨eq, desc⟩ := record rel
        cases eq
        obtain ⟨layout, hm, hl⟩ := desc.complete _ _ declared c
        exact .inr ⟨rfl, slots, layout, AList.lookup_of_mem tablesUnique ht',
          AList.lookup_of_mem (desc.keys.nodup (source.2.2.2.2.2.2 _ _ _ hs).1) hm, hl⟩
    · intro fn slots root description inTable inSlots
      obtain ⟨⟨_, locals, graph⟩, hs, rel⟩ := traversed.backward _ inTable
      obtain ⟨eq, desc⟩ := record rel
      cases eq
      obtain ⟨ty, declared, classEq, layout, _⟩ := desc.sound _ _ inSlots
      have d := List.mem_map_of_mem (f := fun e => (e.1, e.2.1)) hs
      rw [← ds] at d
      obtain ⟨⟨_, _, placed⟩, member, eq⟩ := List.mem_map.mp d
      cases eq
      exact ⟨locals, placed, ty, _, member, declared, classes hs,
        (localClass hs declared).trans (congrArg some classEq), layout⟩
    · intro fn slots member
      obtain ⟨x, hs, rel⟩ := traversed.backward _ member
      exact (record rel).2.keys.nodup (source.2.2.2.2.2.2 _ _ _ hs).1

    · intro table member slot declared
      obtain ⟨x, _, rel⟩ := traversed.backward _ member
      obtain ⟨_, _, _, _, valid⟩ := (record rel).2.sound slot.1 slot.2 declared
      exact valid

theorem logicalView_origins (mir : MIR lang profile) :
    mir.logicalView.origins = mir.origins := by
  simp only [Interfaces.MIR.logicalView, Interfaces.Memory.origins, Interfaces.MIR.origins,
    AList.map, List.flatMap_map, Function.comp_def, Interfaces.CFG.origins,
    Array.toList_map, List.map_map]
  congr 1
  funext fn
  congr 1
  funext block
  cases block.ending <;> with_unfolding_all rfl

private theorem classifyGraph_wf (classes : AList PlaceId StorageClass) (graph : MemoryGraph lang)
    (wf : graph.WF Terminator.successors Sigma.fst Sigma.fst) :
    (classifyGraph classes graph).WF Terminator.successors Sigma.fst Sigma.fst := by
  let classify := fun root => (AList.lookup classes root).getD .materialized
  have edges (term : MemoryTerm lang) :
      (classifyTerm classify term).successors = term.successors.map (classifyEdge classify) := by
    cases term <;> rfl
  obtain ⟨ids, ⟨entry, he, id⟩, successors⟩ := wf
  simp only [classifyGraph, Interfaces.CFG.WF, Array.toList_map, List.map_map, List.mem_map,
    Function.comp_def]
  refine ⟨ids, ⟨_, ⟨entry, he, rfl⟩, id⟩, ?_⟩
  rintro _ ⟨block, hb, rfl⟩ edge hEdge
  rw [edges] at hEdge
  obtain ⟨e, he, rfl⟩ := List.mem_map.mp hEdge
  obtain ⟨next, hn, id, types⟩ := successors _ hb _ he
  refine ⟨_, ⟨next, hn, rfl⟩, id, ?_⟩
  simpa only [classifyEdge, List.map_map, Function.comp_def, classifyArg, classifyParam] using types

private theorem classifyGraph_signature {src dst : Interfaces.Memory lang profile}
    (signatures : dst.signatures = src.signatures) (fn : FnId)
    (classes : AList PlaceId StorageClass) (graph : MemoryGraph lang)
    (valid : src.SignatureMatches fn graph) :
    dst.SignatureMatches fn (classifyGraph classes graph) := by
  obtain ⟨sig, found, ⟨entry, he, id, params⟩, blockValid⟩ := valid
  simp only [Interfaces.Memory.SignatureMatches, classifyGraph, Array.toList_map, List.mem_map,
    signatures]
  refine ⟨sig, found, ⟨_, ⟨entry, he, rfl⟩, id, ?_⟩, ?_⟩
  · simpa only [List.map_map, Function.comp_def, classifyParam] using params
  · rintro _ ⟨block, hb, rfl⟩
    obtain ⟨term, calls⟩ := blockValid _ hb
    constructor
    · cases h : block.ending <;> simp only [h] at term <;>
        first | exact term | simpa only [classifyTerm, Option.map_map, Function.comp_def, classifyArg] using term
    · intro item member
      obtain ⟨op, hop, rfl⟩ := List.mem_map.mp member
      have call := calls _ hop
      cases h : op.instruction <;> simp only [h] at call <;>
        first | exact call | simpa only [classifyInst, List.map_map, Option.map_map, Function.comp_def, classifyArg, classifyParam] using call

/-- Classification preserves the type of every edge, return and call, including
those of unreachable blocks. -/
theorem prepareGraph_tables {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs)
    (source : mir.logicalView.TablesWF) :
    (List.map Prod.fst graphs.functions = List.map Prod.fst mir.logicalView.functions) ∧
    (List.map Prod.fst graphs.storage = List.map Prod.fst mir.logicalView.functions) ∧
    (∀ fn classes, (fn, classes) ∈ graphs.storage → (List.map Prod.fst classes).Nodup) ∧
    ∀ fn locals graph, (fn, locals, graph) ∈ graphs.functions →
      (List.map Prod.fst locals).Nodup ∧ graph.WF Terminator.successors Sigma.fst Sigma.fst ∧
      mir.logicalView.SignatureMatches fn graph := by
  simp only [prepareGraph, MIR.promotionView, bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · cases prepared
    refine ⟨by simp only [List.map_map]; rfl, by simp only [List.map_map]; rfl, ?_, ?_⟩
    · intro fn classes member
      obtain ⟨⟨_, locals, graph⟩, hs, eq⟩ := List.mem_map.mp member
      cases eq
      rw [classifyLocals_keys]
      exact (source.2.2.2.2.2.2 _ _ _ hs).1
    · intro fn locals graph member
      obtain ⟨⟨_, _, src⟩, hs, eq⟩ := List.mem_map.mp member
      cases eq
      obtain ⟨unique, wf, sig⟩ := source.2.2.2.2.2.2 _ _ _ hs
      exact ⟨unique, classifyGraph_wf _ src wf, classifyGraph_signature rfl _ _ src sig⟩

/-- Classification changes storage tags while preserving logical operation addresses. -/
theorem prepareGraph_opSignatures {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs)
    (source : mir.logicalView.OpSignaturesWF (language := language)) :
    ∀ fn ∈ graphs.functions, ∀ b ∈ fn.2.2.blocks.toList, ∀ op ∈ b.body,
      op.instruction.opSignatureOk (language := language) mir.declarations profile.memoryTarget = true := by
  simp only [prepareGraph, MIR.promotionView, bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · cases prepared
    rintro _ member
    obtain ⟨⟨fn, ls, graph⟩, hf, rfl⟩ := List.mem_map.mp member
    intro b hb
    simp only [classifyGraph, Array.toList_map, List.mem_map] at hb
    obtain ⟨block, hblock, rfl⟩ := hb
    intro op hop
    obtain ⟨old, hold, rfl⟩ := List.mem_map.mp hop
    have valid := source _ hf _ hblock _ hold
    change old.instruction.opSignatureOk (language := language) mir.declarations profile.memoryTarget = true at valid
    cases hi : old.instruction <;> simp only [hi] at valid <;>
      first | rfl | simpa only [classifyInst, MemoryInst.opSignatureOk, List.map_map,
        Function.comp_def, classifyParam, classifyPlace] using valid

theorem prepareGraph_origins {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs) :
    (graphs.functions.flatMap fun (_, _, graph) => graph.origins Terminator.origins) =
      mir.logicalView.origins := by
  simp only [prepareGraph, MIR.promotionView, bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · simp only [pure, Except.pure, Except.ok.injEq] at prepared
    subst graphs
    simp only [Interfaces.Memory.origins, List.flatMap_map, classifyGraph_origins]

/-- Lifetime placement can change the instructions without changing the
declared locals or their classification. These are the only target fields
the promotion contract reads. -/
theorem prepareGraph_promotion {mir : MIR lang profile} {graphs : PreparedGraphs lang profile}
    {memory : Interfaces.Memory lang profile}
    (prepared : prepareGraph (language := language) mir = .ok graphs)
    (sameStorage : memory.storage = graphs.storage)
    (retainsLocals : ∀ fn locals graph, (fn, locals, graph) ∈ graphs.functions →
      ∃ placed, (fn, locals, placed) ∈ memory.functions)
    (functionsUnique : (List.map Prod.fst mir.functions).Nodup)
    (localsUnique : ∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
      (List.map Prod.fst locals).Nodup) :
    PromotionSound (language := language) mir memory := by
  simp only [prepareGraph, MIR.promotionView, bind, Except.bind] at prepared
  split at prepared
  · contradiction
  · simp only [pure, Except.pure, Except.ok.injEq] at prepared
    subst graphs
    unfold PromotionSound
    rw [sameStorage]
    constructor
    · intro fn locals graph member root ty declared
      let classes := classifyLocals (language := language) mir fn locals
      let storage := storageClass (language := language) mir fn root ty
      refine ⟨classes, storage, ?_, ?_, storageClass_virtual_iff mir fn root ty⟩
      · apply AList.lookup_of_mem
        · simp only [Interfaces.MIR.logicalView, AList.map, List.map_map]
          exact functionsUnique
        · simp only [Interfaces.MIR.logicalView, AList.map, List.map_map, List.mem_map]
          exact ⟨(fn, locals, graph), member, rfl⟩
      · apply AList.lookup_of_mem
        · rw [classifyLocals_keys]
          exact localsUnique fn locals graph member
        · exact List.mem_map_of_mem declared
    · intro fn classes root table virtual
      simp only [Interfaces.MIR.logicalView, AList.map, List.map_map, List.mem_map] at table
      obtain ⟨⟨sourceFn, locals, graph⟩, member, same⟩ := table
      simp only [Function.comp_apply, Prod.mk.injEq] at same
      obtain ⟨rfl, rfl⟩ := same
      simp only [classifyLocals, List.mem_map] at virtual
      obtain ⟨⟨sourceRoot, ty⟩, declared, same⟩ := virtual
      simp only [Prod.mk.injEq] at same
      obtain ⟨rfl, classified⟩ := same
      have logicalMember : ∃ logicalGraph, (sourceFn, locals, logicalGraph) ∈ mir.logicalView.functions := by
        unfold Interfaces.MIR.logicalView
        rw [AList.map]
        exact ⟨_, List.mem_map_of_mem member⟩
      obtain ⟨logicalGraph, logicalMember⟩ := logicalMember
      obtain ⟨placed, placedMember⟩ := retainsLocals sourceFn locals
        (classifyGraph (classifyLocals mir sourceFn locals) logicalGraph)
        (List.mem_map_of_mem logicalMember)
      refine ⟨ty, locals, graph, locals, placed, member, declared, placedMember, declared,
        (storageClass_virtual_iff mir sourceFn sourceRoot ty).mp classified⟩

end

end Concrete.Memory

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private def profileControl : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩
private def slice1 : Slice := ⟨⟨1, by decide⟩⟩

open ConcreteSpec.Core.SourcePathSpan

private def controlFn : FnId :=
  ⟨⟨⟨⟨"control"⟩, ⟨⟨"0"⟩⟩⟩, [⟨"control"⟩], by decide⟩, ⟨"main"⟩⟩

private def controlDecl : DeclId := ⟨controlFn.module, ⟨"Empty"⟩⟩

private def nominalRootControl : MIR (sliceLoweringLanguage slice1) profileControl where
  project := Project.singleton mainSourcePath (SourceText.ofBytes [52, 50])
  entry := controlFn
  signatures := [(controlFn, ⟨[], none⟩)]
  functions := [(controlFn, [(⟨0⟩, .nominal controlDecl)],
    ⟨⟨0⟩, #[⟨⟨0⟩, [], [], .ret none, []⟩]⟩)]

example : (sliceLanguage slice1).layout [] profileControl.memoryTarget
    (.nominal controlDecl) = none := rfl

example : prepareGraph (language := sliceLanguage slice1) nominalRootControl =
    .error ⟨controlFn, ⟨0⟩, .nominal controlDecl⟩ := by with_unfolding_all rfl

private def declaredEmpty : Declarations := [(controlDecl, ⟨controlDecl.name, false, []⟩)]

example : (prepareGraph (language := sliceLanguage slice1) (profile := profileControl)
    {nominalRootControl with declarations := declaredEmpty}).toOption.map (·.layouts) =
      some [(controlFn, [(⟨0⟩, .scalar 0 1)])] := by with_unfolding_all rfl

private abbrev controlLang := sliceLoweringLanguage slice1
private abbrev u8Ty : (sliceLanguage slice1).operands.Ty := .scalar (.int .u8)

private def controlOrigin : Origin :=
  ⟨⟨0⟩, ⟨⟨0⟩, 0, 2, 1, 1⟩, ⟨.function controlFn, ⟨[]⟩⟩⟩

/-- The typed binder fixture used on both sides of the Memory handoff. -/
def bindReturnControl (slice : Slice) : MIR (sliceLoweringLanguage slice) profileControl :=
  let root : Place _ u8Ty := ⟨⟨0⟩, []⟩
  { nominalRootControl with
    signatures := [(controlFn, ⟨[], some u8Ty⟩)]
    functions := [(controlFn, [(⟨0⟩, u8Ty)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨controlOrigin, .bind root (.literal ⟨[42]⟩)⟩],
        .ret (some ⟨u8Ty, .copy root⟩), []⟩]⟩)] }

-- Preparation retains the bind and return, but its success cannot supply a
-- program to the frozen execution or handoff contracts.
/--
error: Type mismatch
  prepareGraph (bindReturnControl slice1)
has type
  Except (MissingLayout (sliceLanguage slice1).operands.Ty)
    (PreparedGraphs (sliceLoweringLanguage slice1) profileControl)
but is expected to have type
  Except (MissingLayout (sliceLanguage slice1).operands.Ty) (Memory controlLang profileControl)
-/
#guard_msgs (error, drop info) in
#check (prepareGraph (language := sliceLanguage slice1) (bindReturnControl slice1) :
  Except (MissingLayout (sliceLanguage slice1).operands.Ty) (Interfaces.Memory controlLang profileControl))

example :
    let root : MemoryPlace _ u8Ty := ⟨⟨⟨0⟩, []⟩, .virtual⟩
    (prepareGraph (language := sliceLanguage slice1) (bindReturnControl slice1)).map
      (fun prepared => prepared.functions) =
      .ok [(controlFn, [(⟨0⟩, u8Ty)],
        ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨controlOrigin, .bind root (.literal ⟨[42]⟩)⟩],
          .ret (some ⟨u8Ty, .copy root⟩), []⟩]⟩)] := by
  with_unfolding_all rfl

private def layoutControl : MIR controlLang profileControl :=
  let localRoot : Place _ u8Ty := ⟨⟨0⟩, []⟩
  let addressed : Place _ u8Ty := ⟨⟨1⟩, []⟩
  let probe : MIRInst controlLang := .op (opcode := .read) localRoot () .nil []
    [⟨u8Ty, addressed⟩]
  { nominalRootControl with
    signatures := [(controlFn, ⟨[], some u8Ty⟩)]
    functions := [(controlFn, [(⟨0⟩, u8Ty), (⟨1⟩, u8Ty)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], [⟨controlOrigin, probe⟩], .ret (some ⟨u8Ty, .copy localRoot⟩), []⟩]⟩)] }

example :
    (prepareGraph (language := sliceLanguage slice1) layoutControl).map
      (fun memory => (memory.storage, memory.layouts)) =
      .ok ([(controlFn, [(⟨0⟩, .virtual), (⟨1⟩, .materialized)])],
        [(controlFn, [(⟨1⟩, ⟨1, 1, .nil⟩)])]) := by with_unfolding_all rfl

example :
    (prepareGraph (language := sliceLanguage slice1) layoutControl).map
      (fun prepared => do
        let (_, _, graph) ← prepared.functions.head?
        let block ← graph.blocks[0]?
        let op ← block.body.head?
        match op.instruction with
        | .op dst _ _ _ addresses =>
          some (dst.storage, addresses.map fun address => address.2.storage)
        | _ => none) =
      .ok (some (.virtual, [.materialized])) := by
  with_unfolding_all rfl

/-- A nominal identity missing its declaration cannot be materialized or promoted. -/
theorem nominal_root_blocks_layout
    (memory : Interfaces.Memory (sliceLoweringLanguage slice1) profileControl)
    (lowered : LowersMemory (language := sliceLanguage slice1) nominalRootControl memory)
    (graph : MemoryGraph (sliceLoweringLanguage slice1))
    (retained : (controlFn, [(⟨0⟩, .nominal controlDecl)], graph) ∈ memory.functions) :
    False := by
  obtain ⟨classes, storage, table, classification, eligible⟩ :=
    lowered.2.2.2.2.2.1.1 controlFn _ _ (by exact List.Mem.head _) ⟨0⟩ _ (List.Mem.head _)
  have materialized : storage = .materialized := by
    cases storage with
    | virtual =>
      have scalar := (eligible.mp rfl).1
      contradiction
    | materialized => rfl
  obtain ⟨other, otherTable, valid⟩ :=
    lowered.2.2.2.1.1 controlFn _ graph retained ⟨0⟩ _ (List.Mem.head _)
  rw [table] at otherTable
  cases otherTable
  rw [classification, materialized] at valid
  rcases valid with impossible | ⟨_, _, _, _, _, existsLayout⟩
  · contradiction
  · rw [lowered.2.2.2.2.1.2] at existsLayout
    contradiction

/-- Reading can consume an initialized value or a field, but only a lifetime
instruction (or parameter binding) can change the set of live roots. -/
theorem readValue_live {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) (state next : MemoryRegisters language profile)
    {ty : language.operands.Ty} (src : MemoryRead _ lang.literal ty) {value}
    (read : memory.readValue state src = some (value, next)) : next.live = state.live := by
  cases src with
  | literal lit =>
    simp only [Interfaces.Memory.readValue] at read
    obtain ⟨_, _, eq⟩ := Option.bind_eq_some_iff.mp read
    cases eq
    rfl
  | copy place => rw [((Interfaces.Memory.copyRead_iff ..).mp read).2.2.2]
  | move place =>
    simp only [Interfaces.Memory.readValue, bind, Option.bind] at read
    cases ho : Own.move (memory.ownerView state place.logical.root ty .owned).1
        (memory.ownerView state place.logical.root ty .owned).2 <;>
      cases hv : memory.loadValue state place <;> simp only [ho, hv] at read <;> try contradiction
    split at read <;> obtain ⟨_, rfl⟩ := Prod.mk.inj (Option.some.inj read) <;> rfl

/-- The physical bind rule requires a live destination for every RHS,
including a move from the destination itself. -/
theorem physical_bind_requires_live {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (memory : Interfaces.Memory lang profile) (state next : MemoryRegisters language profile)
    {ty : language.operands.Ty} (dst : MemoryPlace _ ty) (src : MemoryRead _ lang.literal ty)
    (fresh : dst.logical.root ∉ state.live) :
    ¬ memory.InstructionStep state next false (.bind dst src) := by
  rintro ⟨value, afterRead, stored, read, writes, _⟩
  have live := readValue_live memory state afterRead src read
  have store := writes.2.2.1
  simp [Interfaces.Memory.writeValue, live, fresh] at store

end Concrete.Memory

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.bindReturnControl.eq_1
