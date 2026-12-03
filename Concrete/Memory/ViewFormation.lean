import Concrete.Interfaces.Pipeline
import ConcreteSpec.Proofs.Basics
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation

namespace Concrete.Interfaces
open ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-! The following projections expose the individual rows of the shared SSA/BIR decoder. -/
namespace LegacyBIR
private abbrev RegisterGraph {Ty : Type} (lang : LoweringLanguage Ty) (T : Type) :=
  CFG (Sigma (LegacySSAValue Ty)) (LocatedOp (LegacySSAInst lang)) T

/-- Reserve a disjoint namespace for synthetic register roots, including physical lifetime operands. -/
private def registerBase {Ty T : Type} {low : LoweringLanguage Ty} (locals : LocalTypes Ty) (graph : RegisterGraph low T) : Nat :=
  let declaredLimit := List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals
  graph.blocks.foldl (fun limit block => block.body.foldl (fun limit op =>
    match op.instruction with
    | .beginLifetime root | .endLifetime root => max limit (root.id + 1)
    | _ => limit) limit) declaredLimit

private def registerLocals {T : Type} (base : Nat) (graph : RegisterGraph lang T) : LocalTypes language.operands.Ty :=
  graph.blocks.toList.flatMap fun block =>
    (block.params.map fun p => ((register base p.2).logical.root, p.1)) ++
    (block.body.flatMap fun op => registerDeclarations base op.instruction)

private def viewBlock {T : Type} (base : Nat) (lowerTerm : Nat → T → MemoryTerm lang)
    (block : Block (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) T) : MemoryBlock lang :=
  ⟨block.id, block.params.map (fun p => ⟨p.1, register base p.2⟩),
   block.body.map (fun op => ⟨op.origin, instruction base op.instruction⟩),
   lowerTerm base block.ending, block.boundaryOrigins⟩

private def viewRow {T : Type} (lowerTerm : Nat → T → MemoryTerm lang)
    (entry : FnId × LocalTypes language.operands.Ty × RegisterGraph lang T) :=
  let (fn, locals, graph) := entry
  let base := registerBase locals graph
  let regs := registerLocals (language := language) base graph
  let body : MemoryGraph lang := ⟨graph.entry, graph.blocks.map (viewBlock base lowerTerm)⟩
  ((fn, locals ++ regs, body),
   (fn, List.map (fun (p : PlaceId × language.operands.Ty) => (p.1, StorageClass.materialized)) locals ++ List.map (fun (p : PlaceId × language.operands.Ty) => (p.1, StorageClass.virtual)) regs),
   (fn, List.map Prod.fst regs))

end LegacyBIR

private abbrev normalizedBlock (b : LegacySSABlock lang) :
    Block (Sigma (LegacySSAValue language.operands.Ty)) (LocatedOp (LegacySSAInst lang)) (LegacyRegTerminator lang) :=
  ⟨b.id, b.params, b.body, LegacyRegTerminator.ofSSA b.ending, b.boundaryOrigins⟩
private abbrev normalizedGraph (g : LegacySSAGraph lang) : LegacyNormalizedCFG lang :=
  ⟨g.entry, g.blocks.toList.map normalizedBlock⟩

private theorem functionFormed {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language))
    {fn ls g} (mem : (fn, ls, g) ∈ s.functions) :
    LegacyFunctionRegisterFormed language (LegacyRegisterIR.normalize (.ssa s)) fn ls (normalizedGraph g) :=
  reg.2.2.2.2.2.2.2.2.2.2 _ (List.mem_map.mpr ⟨_, mem, rfl⟩)

private theorem fold_ge {α : Type} (f : Nat → α → Nat) (step : ∀ z a, z ≤ f z a) (ls : List α) (z : Nat) :
    z ≤ ls.foldl f z := by
  induction ls generalizing z with
  | nil => exact Nat.le_refl _
  | cons a ls ih => exact Nat.le_trans (step z a) (ih (f z a))

private theorem root_below_base {ls : LocalTypes language.operands.Ty} {root ty}
    (h : (root, ty) ∈ ls) (g : LegacySSAGraph lang) : root.id < LegacyBIR.registerBase ls g := by
  unfold LegacyBIR.registerBase
  apply Nat.lt_of_lt_of_le _ (by
    rw [← Array.foldl_toList]
    apply fold_ge
    intro n b
    apply fold_ge
    intro n op
    cases op.instruction <;> first | exact Nat.le_refl _ | exact Nat.le_max_left ..)
  generalize (0 : Nat) = init
  induction ls generalizing init with
  | nil => cases h
  | cons a ls ih =>
    rcases List.mem_cons.mp h with eq | mem
    · cases eq
      exact Nat.lt_of_lt_of_le (Nat.lt_of_lt_of_le (Nat.lt_succ_self _) (Nat.le_max_right ..))
        (fold_ge _ (fun _ _ => Nat.le_max_left ..) ..)
    · exact ih mem _

private theorem declarationIds (base : Nat) (inst : LegacySSAInst lang) :
    List.map Prod.fst (LegacyBIR.registerDeclarations (language := language) base inst) =
      inst.defs.map (fun d => (⟨base + d.1⟩ : PlaceId)) := by
  cases inst <;> try rfl
  case destructure => simp [LegacyBIR.registerDeclarations, LegacyBIR.register, LegacySSAInst.defs, List.map_map]
  case call _ dst _ => cases dst <;> rfl

private theorem registerIds (base : Nat) (g : LegacySSAGraph lang) :
    List.map Prod.fst (LegacyBIR.registerLocals (language := language) base g) =
      List.map (fun (d : Nat × language.operands.Ty × DefSite) => (⟨base + d.1⟩ : PlaceId)) (functionDefTable (normalizedGraph g)) := by
  simp only [LegacyBIR.registerLocals, functionDefTable, List.flatMap_map, List.map_flatMap]
  apply congrArg (fun f => List.flatMap f g.blocks.toList)
  funext b
  simp only [List.map_append, List.map_map, List.map_flatMap, declarationIds, Function.comp_def]
  congr 1
  change _ = (b.body.zipIdx 0).flatMap (fun pair => pair.1.instruction.defs.map (fun d => (⟨base + d.1⟩ : PlaceId)))
  simpa only [List.flatMap_map, Function.comp_def] using (congrArg (List.flatMap fun op => op.instruction.defs.map (fun d => (⟨base + d.1⟩ : PlaceId))) (List.zipIdx_map_fst 0 b.body)).symm

private theorem viewLocals_unique {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language))
    {fn ls g} (member : (fn, ls, g) ∈ s.functions) :
    (List.map Prod.fst (ls ++ LegacyBIR.registerLocals (language := language) (LegacyBIR.registerBase ls g) g)).Nodup := by
  have facts := functionFormed reg member
  obtain ⟨_, _, _, unique, _⟩ := facts.2.2.2
  rw [List.map_append, registerIds, List.nodup_append]
  refine ⟨facts.1, ?_, ?_⟩
  · let base := LegacyBIR.registerBase ls g
    change (List.map (fun (d : Nat × language.operands.Ty × DefSite) => (⟨base + d.1⟩ : PlaceId)) (functionDefTable (normalizedGraph g))).Nodup
    rw [List.Nodup, List.pairwise_map] at unique ⊢
    exact unique.imp fun {x y} neq eq => neq (Nat.add_left_cancel (congrArg PlaceId.id eq))
  · intro x hx y hy eq
    obtain ⟨⟨_, ty⟩, hl, rfl⟩ := List.mem_map.mp hx
    obtain ⟨d, _, rfl⟩ := List.mem_map.mp hy
    have small := root_below_base hl g
    have same := congrArg PlaceId.id eq
    dsimp only at same
    omega

private abbrev viewB (base : Nat) (b : LegacySSABlock lang) :=
  LegacyBIR.viewBlock (language := language) base LegacySSA.viewTerm b
private abbrev viewG (base : Nat) (g : LegacySSAGraph lang) : MemoryGraph lang :=
  ⟨g.entry, g.blocks.map (viewB (language := language) base)⟩

private theorem view_edges (base : Nat) (t : Terminator (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool)) :
    (LegacySSA.viewTerm (language := language) base t).successors =
      (LegacyRegTerminator.ofSSA t).successors.map (fun e => ⟨e.target, e.arguments.map (LegacyBIR.operand (language := language) base)⟩) := by
  cases t <;> rfl

private theorem graph_view_formed {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language))
    {fn ls g} (member : (fn, ls, g) ∈ s.functions) (base : Nat) :
    (viewG (language := language) base g).WF Terminator.successors Sigma.fst Sigma.fst ∧
    (s.memoryView (language := language)).SignatureMatches fn (viewG (language := language) base g) := by
  letI := language.typeDecidableEq
  have f := functionFormed reg member
  obtain ⟨sig, found, ⟨nb, hnb, idEq, paramTys⟩, _, _, blocks⟩ := f.2.2.2
  obtain ⟨entry, he, rfl⟩ := List.mem_map.mp hnb
  have entryM : viewB (language := language) base entry ∈ (viewG base g).blocks.toList :=
    Array.toList_map .. ▸ List.mem_map.mpr ⟨entry, he, rfl⟩
  have info (b : LegacySSABlock lang) (hb : b ∈ g.blocks.toList) :=
    blocks (normalizedBlock b) (List.mem_map.mpr ⟨b, hb, rfl⟩)
  constructor
  · refine ⟨?_, ⟨_, entryM, idEq⟩, ?_⟩
    · simpa only [viewG, Array.toList_map, normalizedGraph, List.map_map, Function.comp_def,
        normalizedBlock, viewB, LegacyBIR.viewBlock] using f.2.2.1
    · intro b hb e edge
      obtain ⟨orig, ho, rfl⟩ := List.mem_map.mp (Array.toList_map .. ▸ hb)
      change e ∈ (LegacySSA.viewTerm (language := language) base orig.ending).successors at edge
      rw [view_edges] at edge
      obtain ⟨se, hs, rfl⟩ := List.mem_map.mp edge
      obtain ⟨target, ht, idEq, argTys⟩ := (info orig ho).1 se hs
      obtain ⟨old, hm, rfl⟩ := List.mem_map.mp ht
      refine ⟨_, Array.toList_map .. ▸ List.mem_map.mpr ⟨old, hm, rfl⟩, idEq, ?_⟩
      simpa only [viewB, LegacyBIR.viewBlock, List.map_map, Function.comp_def, LegacyBIR.operand] using argTys
  · refine ⟨sig, found, ⟨_, entryM, idEq, ?_⟩, ?_⟩
    · simpa only [viewB, LegacyBIR.viewBlock, List.map_map, Function.comp_def] using paramTys
    · intro b hb
      obtain ⟨orig, ho, rfl⟩ := List.mem_map.mp (Array.toList_map .. ▸ hb)
      have blockInfo := info orig ho
      constructor
      · have ret := blockInfo.2.1
        dsimp only [normalizedBlock, viewB, LegacyBIR.viewBlock] at ret ⊢
        cases eq : orig.ending <;> simp only [eq, LegacySSA.viewTerm, LegacyRegTerminator.ofSSA, Option.map_map,
          Function.comp_def, LegacyBIR.operand] at ret ⊢ <;> exact ret
      · intro op hop
        obtain ⟨original, hm, rfl⟩ := List.mem_map.mp hop
        obtain ⟨idx, hi⟩ := List.mem_iff_getElem?.mp hm
        have ok := (blockInfo.2.2.2.2 (original, idx) (List.mem_zipIdx_iff_getElem?.mpr hi)).1
        cases eq : original.instruction <;> first | trivial | skip
        case call callee dst args =>
          rw [eq] at ok
          simp only [legacyInstLocalOk_eq, Bool.and_eq_true] at ok
          have call := ok.2
          simp only [LegacyBIR.instruction, List.map_map, Option.map_map, Function.comp_def, LegacyBIR.operand]
          split at call <;> try contradiction
          rename_i sig found
          exact ⟨sig, found, of_decide_eq_true (Bool.and_eq_true_iff.mp call).1,
            of_decide_eq_true (Bool.and_eq_true_iff.mp call).2⟩

private abbrev SRow (lang : LoweringLanguage language.operands.Ty) :=
  FnId × LocalTypes language.operands.Ty × LegacySSAGraph lang

private abbrev row (r : SRow lang) := LegacyBIR.viewRow (language := language) LegacySSA.viewTerm r

private theorem ssa_decode (s : LegacySSA lang profile) :
    s.memoryView (language := language) =
      LegacyBIR.registerView s.project s.entry s.signatures s.functions s.layouts s.mutableLocals s.declarations
        (LegacySSA.viewTerm (language := language)) := by
  apply congrArg (LegacyBIR.registerView (language := language) s.project s.entry s.signatures s.functions s.layouts s.mutableLocals s.declarations)
  funext base ending
  cases ending <;> rfl

private theorem viewExpansion (s : LegacySSA lang profile) :
    s.memoryView (language := language) =
      let rows := List.map (row (language := language)) s.functions
      let mutableTable := rows.foldl (fun table (_, _, fn, registers) =>
        if registers.isEmpty then table
        else (fn, registers ++ (AList.lookup table fn).getD []) :: AList.erase table fn) s.mutableLocals
      ⟨s.project, s.entry, s.signatures, rows.map Prod.fst, s.layouts, rows.map (·.2.1), mutableTable, s.declarations⟩ := by
  let pack (rows : List ((FnId × LocalTypes language.operands.Ty × MemoryGraph lang) ×
      (FnId × AList PlaceId StorageClass) × FnId × List PlaceId)) : Memory lang profile :=
    ⟨s.project, s.entry, s.signatures, rows.map Prod.fst, s.layouts, rows.map (·.2.1),
      rows.foldl (fun table (_, _, fn, registers) =>
        if registers.isEmpty then table else (fn, registers ++ (AList.lookup table fn).getD []) :: AList.erase table fn) s.mutableLocals,
      s.declarations⟩
  rw [ssa_decode]
  apply congrArg pack
  apply List.map_congr_left
  rintro ⟨fn, ls, g⟩ _
  dsimp only
  have base_eq (f : Nat → LocatedOp (LegacySSAInst lang) → Nat) (l : Nat → PlaceId × language.operands.Ty → Nat)
      (hf : ∀ n op, f n op = match op.instruction with
        | .beginLifetime root | .endLifetime root => max n (root.id + 1)
        | _ => n)
      (hl : ∀ n x, l n x = max n (x.1.id + 1)) :
      g.blocks.foldl (fun n b => b.body.foldl f n) (List.foldl l 0 ls) = LegacyBIR.registerBase ls g := by
    unfold LegacyBIR.registerBase
    congr 1
    · funext n b
      congr 1
      funext n op
      rw [hf]
      cases op.instruction <;> rfl
    · congr 1
      funext n x
      cases x
      exact hl _ _
  rw [base_eq _ _ (fun _ op => by cases op.instruction <;> rfl) (fun _ ⟨_, _⟩ => rfl)]
  with_unfolding_all rfl

private abbrev norm (r : SRow lang) := (r.1, r.2.1, normalizedGraph r.2.2)

private theorem norm_member {s : LegacySSA lang profile} {r : SRow lang} (h : r ∈ s.functions) :
    norm r ∈ (LegacyRegisterIR.ssa s).normalize.functions := List.mem_map.mpr ⟨r, h, rfl⟩

private theorem viewFn {s : LegacySSA lang profile} {r : SRow lang} (h : r ∈ s.functions) :
    (row (language := language) r).1 ∈ (s.memoryView (language := language)).functions := by
  rw [viewExpansion]
  exact List.mem_map.mpr ⟨_, List.mem_map.mpr ⟨r, h, rfl⟩, rfl⟩

private theorem viewClasses {s : LegacySSA lang profile} {r : SRow lang} (h : r ∈ s.functions) :
    (row (language := language) r).2.1 ∈ (s.memoryView (language := language)).storage := by
  rw [viewExpansion]
  exact List.mem_map.mpr ⟨_, List.mem_map.mpr ⟨r, h, rfl⟩, rfl⟩

private theorem viewFnKeys (s : LegacySSA lang profile) :
    List.map Prod.fst (s.memoryView (language := language)).functions = List.map Prod.fst (LegacyRegisterIR.ssa s).normalize.functions := by
  simp only [LegacySSA.memoryView, LegacyBIR.registerView, LegacyRegisterIR.normalize, List.map_map, Function.comp_def]

private theorem storageKeys (s : LegacySSA lang profile) :
    List.map Prod.fst (s.memoryView (language := language)).storage = List.map Prod.fst (LegacyRegisterIR.ssa s).normalize.functions := by
  simp only [LegacySSA.memoryView, LegacyBIR.registerView, LegacyRegisterIR.normalize, List.map_map, Function.comp_def]

private theorem classKeys (r : SRow lang) :
    List.map Prod.fst (row (language := language) r).2.1.2 = List.map Prod.fst (row (language := language) r).1.2.1 := by
  simp only [row, LegacyBIR.viewRow, List.map_append, List.map_map, Function.comp_def]

private theorem syntheticClasses {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language))
    {r : SRow lang} (hr : r ∈ s.functions) :
    AList.lookup (s.memoryView (language := language)).storage r.1 = some (row (language := language) r).2.1.2 :=
  AList.lookup_of_mem ((storageKeys s).symm ▸ reg.1) (viewClasses hr)

private theorem view_tables {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language)) :
    (s.memoryView (language := language)).TablesWF := by
  refine ⟨viewFnKeys s ▸ reg.1, reg.2.1, storageKeys s ▸ reg.1, reg.2.2.1, ?_, ?_, ?_⟩
  · intro fn classes h
    rw [viewExpansion] at h
    obtain ⟨r, hm, he⟩ := List.mem_map.mp h
    obtain ⟨src, hs, rfl⟩ := List.mem_map.mp hm
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj he
    exact (classKeys src).symm ▸ viewLocals_unique reg hs
  · intro fn layouts h
    exact (reg.2.2.2.2.2.2.2.2.1 (fn, layouts) h).1
  · intro fn ls g h
    rw [viewExpansion] at h
    obtain ⟨r, hm, he⟩ := List.mem_map.mp h
    obtain ⟨src, hs, rfl⟩ := List.mem_map.mp hm
    obtain ⟨rfl, rfl, rfl⟩ := Prod.mk.inj he
    exact ⟨viewLocals_unique reg hs, graph_view_formed reg hs _⟩

private theorem view_layouts {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language)) :
    LayoutsMatch language.layout (s.memoryView (language := language)) := by
  constructor
  · intro fn ls g h p ty hp
    rw [viewExpansion] at h
    obtain ⟨r, hm, he⟩ := List.mem_map.mp h
    obtain ⟨src, hs, rfl⟩ := List.mem_map.mp hm
    obtain ⟨rfl, rfl, rfl⟩ := Prod.mk.inj he
    refine ⟨_, syntheticClasses reg hs, ?_⟩
    have unique := (classKeys src).symm ▸ viewLocals_unique reg hs
    rcases List.mem_append.mp hp with old | syn
    · obtain ⟨slots, l, hslt, hpl, actual, _⟩ := reg.2.2.2.2.2.2.2.1 _ (norm_member hs) (p,ty) old
      exact .inr ⟨AList.lookup_of_mem unique (List.mem_append_left _ (List.mem_map.mpr ⟨(p,ty), old, rfl⟩)),
        slots, l, hslt, hpl, actual⟩
    · exact .inl (AList.lookup_of_mem unique (List.mem_append_right _ (List.mem_map.mpr ⟨(p,ty), syn, rfl⟩)))
  · intro fn slots p l hs hp
    obtain ⟨_, ls, g, found, all⟩ := reg.2.2.2.2.2.2.2.2.1 (fn,slots) hs
    obtain ⟨ty, atLocal, actual, _⟩ := all (p,l) hp
    obtain ⟨src, hm, eq⟩ := List.mem_map.mp (AList.lookup_mem found)
    obtain ⟨rfl, rfl, rfl⟩ := Prod.mk.inj eq
    have old := AList.lookup_mem atLocal
    have unique := (classKeys src).symm ▸ viewLocals_unique reg hm
    exact ⟨_, _, ty, _, viewFn hm, List.mem_append_left _ old, syntheticClasses reg hm,
      AList.lookup_of_mem unique (List.mem_append_left _ (List.mem_map.mpr ⟨(p,ty), old, rfl⟩)), actual⟩

private theorem term_origins (base : Nat) (t : Terminator (Sigma (LegacySSARead _ lang.literal)) (LegacySSARead _ lang.literal lang.bool)) :
    (LegacySSA.viewTerm (language := language) base t).origins = t.origins := by cases t <;> rfl

theorem LegacySSA.memoryView_origins (s : LegacySSA lang profile) :
    (s.memoryView (language := language)).origins = s.origins := by
  simp only [ssa_decode, Memory.origins, LegacySSA.origins, LegacyBIR.registerView, List.flatMap_map,
    CFG.origins, Array.toList_map, List.map_map, term_origins, Function.comp_def]


private theorem erase_sublist {α β : Type} [DecidableEq α] (table : AList α β) (key : α) :
    (AList.erase table key).Sublist table := by
  induction table with
  | nil => exact .slnil
  | cons p tail ih =>
    simp only [AList.erase]
    split
    · exact ih.cons _
    · exact ih.cons_cons _

private theorem extendMutable {Ty G : Type} {fns : AList FnId (LocalTypes Ty × G)}
    (unique : (List.map Prod.fst fns).Nodup) {table} (formed : MutableLocalsWF fns table)
    {fn ls g} (h : (fn, ls, g) ∈ fns) (regs : List PlaceId)
    (declared : ∀ p ∈ regs, ∃ ty, (p, ty) ∈ ls) :
    MutableLocalsWF fns ((fn, regs ++ (AList.lookup table fn).getD []) :: AList.erase table fn) := by
  constructor
  · refine List.nodup_cons.mpr ⟨?_, formed.1.sublist ((erase_sublist table fn).map Prod.fst)⟩
    intro bad
    obtain ⟨⟨_, v⟩, hm, rfl⟩ := List.mem_map.mp bad
    obtain ⟨w, hw⟩ := AList.lookup_isSome_of_mem hm
    simp [AList.lookup_erase] at hw
  · intro k roots member
    rcases List.mem_cons.mp member with eq | old
    · cases eq
      refine ⟨ls, g, h, ?_⟩
      intro p hp
      rcases List.mem_append.mp hp with new | prev
      · exact declared p new
      · cases lookup : AList.lookup table fn with
        | none => simp [lookup] at prev
        | some v =>
          obtain ⟨ls', g', hm, all⟩ := formed.2 fn v (AList.lookup_mem lookup)
          have same := (AList.lookup_of_mem unique hm).symm.trans (AList.lookup_of_mem unique h)
          cases Option.some.inj same
          exact all p (by simpa [lookup] using prev)
    · exact formed.2 k roots (AList.mem_of_mem_erase fn old)

private theorem view_mutable {s : LegacySSA lang profile} (reg : s.RegisterFormation (language := language)) :
    MutableLocalsWF (s.memoryView (language := language)).functions (s.memoryView (language := language)).mutableLocals := by
  let v := s.memoryView (language := language)
  have initial : MutableLocalsWF v.functions s.mutableLocals := by
    refine ⟨reg.2.2.2.1, ?_⟩
    intro fn roots hr
    obtain ⟨ls, g, hf, all⟩ := reg.2.2.2.2.2.2.2.2.2.1 (fn, roots) hr
    obtain ⟨src, hm, eq⟩ := List.mem_map.mp (AList.lookup_mem hf)
    obtain ⟨rfl,rfl,rfl⟩ := Prod.mk.inj eq
    refine ⟨_, _, viewFn hm, ?_⟩
    intro root hroot
    obtain ⟨ty, ht⟩ := Option.isSome_iff_exists.mp (all root hroot)
    exact ⟨ty, List.mem_append_left _ (AList.lookup_mem ht)⟩
  let rows := List.map (row (language := language)) s.functions
  have fold (todo : List _) (subset : ∀ x ∈ todo, x ∈ rows) (table) (ok : MutableLocalsWF v.functions table) :
      MutableLocalsWF v.functions (todo.foldl (fun acc x =>
        if x.2.2.2.isEmpty then acc else
          (x.2.2.1, x.2.2.2 ++ (AList.lookup acc x.2.2.1).getD []) :: AList.erase acc x.2.2.1) table) := by
    induction todo generalizing table with
    | nil => exact ok
    | cons x tail ih =>
      apply ih (fun a ha => subset a (.tail _ ha))
      dsimp only
      split
      · exact ok
      · obtain ⟨src, hm, rfl⟩ := List.mem_map.mp (subset x (.head _))
        apply extendMutable (viewFnKeys s ▸ reg.1) ok (viewFn hm)
        intro p hp
        obtain ⟨⟨_, ty⟩, member, rfl⟩ := List.mem_map.mp hp
        exact ⟨ty, List.mem_append_right _ member⟩
  have same := congrArg Memory.mutableLocals (viewExpansion s (language := language))
  rw [same]
  exact fold rows (fun _ h => h) s.mutableLocals initial

/-- Register formation already determines the structure of the decoded execution view.
Source declaration semantics and lexical origin binding are inherited independently. -/
theorem LegacySSA.RegisterFormation.memoryView_viewWF {s : LegacySSA lang profile}
    (reg : s.RegisterFormation (language := language)) (decl : DeclarationsWF s.declarations)
    (origins : ∀ o ∈ s.origins, ∃ span, o.lexical.Binds s.project span) :
    (s.memoryView (language := language)).ViewWF (language := language) := by
  refine ⟨view_tables reg, ?_, ?_, ?_, decl, view_mutable reg, view_layouts reg,
    reg.memoryView_tablesFormed, reg.memoryView_opSignatures⟩
  · rw [viewFnKeys]
    obtain ⟨r, found⟩ := Option.isSome_iff_exists.mp reg.2.2.2.2.2.1
    exact List.mem_map.mpr ⟨_, AList.lookup_mem found, rfl⟩
  · rw [LegacySSA.memoryView_origins]
    exact origins
  · intro table ht slot hs
    obtain ⟨_, _, _, _, all⟩ := reg.2.2.2.2.2.2.2.2.1 table ht
    obtain ⟨_, _, _, wf⟩ := all slot hs
    exact wf

end Concrete.Interfaces
