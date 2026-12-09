import Concrete.SSA.ZSTErasure.Account
import Concrete.SSA.ZSTErasure.Retained

/-!
# The projection is well formed

`erase_wf` proves that the projection along a valid certificate (`ZSTValid`) of a well-formed SSA
carrier is well formed (`SSA.WF`). `release` (`SSA.ZSTErasure`) therefore does not run
`SSA.checkHandoff` on its output; `ZSTErasure/Release.release_sound` uses this theorem instead.

The proof follows the three parts of `SSA.WF`:
* register formation (`erase_registerFormation`): the header tables and layouts keep their keys
  (`erase_header_formed`, `erase_layouts_formed`), and every function stays register formed
  (`erase_functionRegisterFormed`): definitions stay unique (`erase_graphDefs_nodup`), every kept
  use is defined at a kept site that still dominates it (`erase_def_kept`, from the certificate's
  retention test through `checked_action`, `keptOperation_root_kept` and
  `keptOperation_register_kept`), and kept operations still type against the filtered locals
  (`ssaOpLocalOk_filter_locals`);
* the metadata view (`erase_metaView_viewWF`): the memory metadata of the projection's register
  view is that of the input with the erased roots dropped, so its tables, layouts, mutable locals,
  storage classes and signatures stay well formed;
* bodies (`erase_bodiesFormed`): a body check reads only declarations and signatures, which the
  projection keeps (`opBodyOk_decodeRegOp`).

The decomposition and its proofs were produced with automated provers (Goedel-Prover-V3) and
Claude helpers against commit 1a0dafd5e and kernel-checked; they were ported here unchanged in
meaning, with shared helpers de-duplicated.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}


theorem mem_erase_normalize_functions {certificate : List ZSTComponent} {ir : SSA lang profile}
    {fnEntry : FnId × (LocalTypes language.operands.Ty × NormalizedCFG lang)}
    (h : fnEntry ∈ ((RegisterIR.ssa (erase (language := language) certificate ir)).normalize).functions) :
    ∃ fn locals graph, (fn, locals, graph) ∈ ir.functions ∧
      fnEntry = (fn, locals.filter (fun entry => !(erasedRoots certificate fn).contains entry.1),
        normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }) := by
  simp only [RegisterIR.normalize, AList.map, erase, List.map_map, List.mem_map, Function.comp_def] at h
  obtain ⟨⟨fn, locals, graph⟩, hm, rfl⟩ := h
  exact ⟨fn, locals, graph, hm, rfl⟩

theorem erase_normalize_keys (certificate : List ZSTComponent) (ir : SSA lang profile) :
    let prog := (RegisterIR.ssa (erase (language := language) certificate ir)).normalize
    let orig := (RegisterIR.ssa ir).normalize
    List.map Prod.fst prog.functions = List.map Prod.fst orig.functions ∧
    prog.signatures = orig.signatures ∧ prog.entry = orig.entry ∧
    prog.declarations = orig.declarations ∧
    List.map Prod.fst prog.layouts = List.map Prod.fst orig.layouts ∧
    List.map Prod.fst prog.mutableLocals = List.map Prod.fst orig.mutableLocals := by
  simp [RegisterIR.normalize, AList.map, erase, List.map_map, Function.comp_def]

theorem erase_header_formed {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    let prog := (RegisterIR.ssa (erase (language := language) certificate ir)).normalize
    (List.map Prod.fst prog.functions).Nodup ∧
    (List.map Prod.fst prog.signatures).Nodup ∧
    (List.map Prod.fst prog.layouts).Nodup ∧
    (List.map Prod.fst prog.mutableLocals).Nodup ∧
    (List.map Prod.fst prog.declarations).Nodup ∧
    (AList.lookup prog.functions prog.entry).isSome = true ∧
    TablesFormed language prog.declarations profile.memoryTarget prog.signatures
      (List.map Prod.fst prog.functions) (List.map Prod.fst prog.layouts) := by
  obtain ⟨k1, k2, k3, k4, k5, k6⟩ := erase_normalize_keys (language := language) certificate ir
  obtain ⟨a1, a2, a3, a4, a5, a6, a7, -⟩ := formed
  intro prog
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · rw [k1]; exact a1
  · rw [k2]; exact a2
  · rw [k5]; exact a3
  · rw [k6]; exact a4
  · rw [k4]; exact a5
  · rw [lookup_isSome_iff_mem_keys, k1, k3, ← lookup_isSome_iff_mem_keys]; exact a6
  · rw [k1, k2, k4, k5]; exact a7
theorem lookup_filter_not_removed {β : Type} (removed : List PlaceId) (k : PlaceId) (hk : k ∉ removed) :
    ∀ l : AList PlaceId β,
      AList.lookup (l.filter fun entry => !removed.contains entry.1) k = AList.lookup l k := by
  intro l
  induction l with
  | nil => rfl
  | cons a l ih =>
    obtain ⟨k', v⟩ := a
    by_cases hr : k' ∈ removed
    · have hne : k' ≠ k := fun e => hk (e ▸ hr)
      rw [List.filter_cons_of_neg (by simp [hr])]
      simp only [AList.lookup, ite_eq_right hne]
      exact ih
    · rw [List.filter_cons_of_pos (by simp [hr])]
      simp only [AList.lookup]
      split
      · rfl
      · exact ih

theorem lookup_map_keyed {κ α β : Type} [DecidableEq κ] (f : κ → α → β) (k : κ) :
    ∀ l : AList κ α, AList.lookup (List.map (fun e => (e.1, f e.1 e.2)) l) k = (AList.lookup l k).map (f k) := by
  intro l
  induction l with
  | nil => rfl
  | cons a l ih =>
    obtain ⟨k', v⟩ := a
    simp only [List.map_cons, AList.lookup]
    by_cases h : k' = k
    · subst h; simp
    · simp [h, ih]

theorem erase_layout_lookup (certificate : List ZSTComponent) (ir : SSA lang profile) (fn : FnId)
    (layouts : AList PlaceId Layout) (found : AList.lookup ir.layouts fn = some layouts) :
    AList.lookup (erase (language := language) certificate ir).layouts fn =
      some (layouts.filter fun entry => !(erasedRoots certificate fn).contains entry.1) := by
  have := lookup_map_keyed (fun fn (layouts : AList PlaceId Layout) =>
    layouts.filter fun entry => !(erasedRoots certificate fn).contains entry.1) fn ir.layouts
  simp only [found, Option.map_some] at this
  exact this

theorem erase_normalize_function_lookup (certificate : List ZSTComponent) (ir : SSA lang profile) (fn : FnId) :
    AList.lookup ((RegisterIR.ssa (erase (language := language) certificate ir)).normalize).functions fn =
      (AList.lookup ir.functions fn).map fun row =>
        (row.1.filter (fun entry => !(erasedRoots certificate fn).contains entry.1),
          normalizeSSAGraph { row.2 with blocks := row.2.blocks.map (eraseBlock (language := language) certificate fn) }) := by
  have := lookup_map_keyed (fun fn (row : LocalTypes language.operands.Ty × SSAGraph lang) =>
    (row.1.filter (fun entry => !(erasedRoots certificate fn).contains entry.1),
          normalizeSSAGraph { row.2 with blocks := row.2.blocks.map (eraseBlock (language := language) certificate fn) })) fn ir.functions
  rw [← this]
  simp only [RegisterIR.normalize, AList.map, erase, List.map_map, Function.comp_def]

theorem normalize_function_lookup (ir : SSA lang profile) (fn : FnId) :
    AList.lookup ((RegisterIR.ssa ir).normalize).functions fn =
      (AList.lookup ir.functions fn).map fun row => (row.1, normalizeSSAGraph row.2) := by
  have := lookup_map_keyed (fun _ (row : LocalTypes language.operands.Ty × SSAGraph lang) =>
    (row.1, normalizeSSAGraph row.2)) fn ir.functions
  rw [← this]
  simp only [RegisterIR.normalize, AList.map]

theorem erase_layouts_formed {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : ir.RegisterFormation (language := language)) :
    let prog := (RegisterIR.ssa (erase (language := language) certificate ir)).normalize
    (∀ fnEntry ∈ prog.functions,
      ∀ localEntry ∈ fnEntry.2.1,
        ∃ fnLayouts layout,
          AList.lookup prog.layouts fnEntry.1 = some fnLayouts ∧
          AList.lookup fnLayouts localEntry.1 = some layout ∧
          language.layout prog.declarations profile.memoryTarget localEntry.2 = some layout ∧
          layout.WellFormed profile.memoryTarget = true) ∧
    (∀ layEntry ∈ prog.layouts,
      (List.map Prod.fst layEntry.2).Nodup ∧
      ∃ locals graph,
        AList.lookup prog.functions layEntry.1 = some (locals, graph) ∧
        ∀ slot ∈ layEntry.2,
          ∃ ty, AList.lookup locals slot.1 = some ty ∧
            language.layout prog.declarations profile.memoryTarget ty = some slot.2 ∧
            slot.2.WellFormed profile.memoryTarget = true) ∧
    (∀ mutEntry ∈ prog.mutableLocals,
      ∃ locals graph,
        AList.lookup prog.functions mutEntry.1 = some (locals, graph) ∧
        ∀ root ∈ mutEntry.2, (AList.lookup locals root).isSome = true) := by
  obtain ⟨-, -, -, -, -, -, -, b1, b2, b3, -⟩ := formed
  intro prog
  refine ⟨?_, ?_, ?_⟩
  · intro fnEntry hmem localEntry hloc
    simp only [prog, RegisterIR.normalize, AList.map, erase, List.map_map, List.mem_map, Function.comp_def] at hmem
    obtain ⟨⟨fn, locals, graph⟩, hm, rfl⟩ := hmem
    simp only [List.mem_filter] at hloc
    obtain ⟨hloc, hkeep⟩ := hloc
    have hk : localEntry.1 ∉ erasedRoots certificate fn := by simpa using hkeep
    obtain ⟨fnLayouts, layout, l1, l2, l3, l4⟩ := b1 (fn, locals, normalizeSSAGraph graph)
      (by simp only [RegisterIR.normalize, AList.map]; exact List.mem_map_of_mem (f := fun e => (e.1, e.2.1, normalizeSSAGraph e.2.2)) hm)
      localEntry hloc
    refine ⟨_, layout, erase_layout_lookup (language := language) certificate ir fn fnLayouts l1, ?_, l3, l4⟩
    rw [lookup_filter_not_removed _ _ hk]; exact l2
  · intro layEntry hmem
    simp only [prog, RegisterIR.normalize, erase, List.mem_map] at hmem
    obtain ⟨⟨fn, lays⟩, hm, rfl⟩ := hmem
    obtain ⟨nd, locals, gN, hlook, hslots⟩ := b2 (fn, lays) hm
    rw [normalize_function_lookup] at hlook
    cases hl : AList.lookup ir.functions fn with
    | none => rw [hl] at hlook; cases hlook
    | some row =>
      rw [hl] at hlook
      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hlook
      obtain ⟨rfl, rfl⟩ := hlook
      refine ⟨nd.sublist (List.Sublist.map _ List.filter_sublist), row.1.filter (fun entry => !(erasedRoots certificate fn).contains entry.1), normalizeSSAGraph { row.2 with blocks := row.2.blocks.map (eraseBlock (language := language) certificate fn) }, ?_, ?_⟩
      · rw [erase_normalize_function_lookup, hl]; rfl
      · intro slot hs
        simp only [List.mem_filter] at hs
        obtain ⟨hs, hkeep⟩ := hs
        have hk : slot.1 ∉ erasedRoots certificate fn := by simpa using hkeep
        obtain ⟨ty, t1, t2, t3⟩ := hslots slot hs
        exact ⟨ty, by rw [lookup_filter_not_removed _ _ hk]; exact t1, t2, t3⟩
  · intro mutEntry hmem
    simp only [prog, RegisterIR.normalize, erase, List.mem_map] at hmem
    obtain ⟨⟨fn, roots⟩, hm, rfl⟩ := hmem
    obtain ⟨locals, gN, hlook, hroots⟩ := b3 (fn, roots) hm
    rw [normalize_function_lookup] at hlook
    cases hl : AList.lookup ir.functions fn with
    | none => rw [hl] at hlook; cases hlook
    | some row =>
      rw [hl] at hlook
      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hlook
      obtain ⟨rfl, rfl⟩ := hlook
      refine ⟨row.1.filter (fun entry => !(erasedRoots certificate fn).contains entry.1), normalizeSSAGraph { row.2 with blocks := row.2.blocks.map (eraseBlock (language := language) certificate fn) }, ?_, ?_⟩
      · rw [erase_normalize_function_lookup, hl]; rfl
      · intro root hr
        simp only [List.mem_filter] at hr
        obtain ⟨hr, hkeep⟩ := hr
        have hk : root ∉ erasedRoots certificate fn := by simpa using hkeep
        rw [lookup_filter_not_removed _ _ hk]
        exact hroots root hr
theorem mem_zipIdx_filter {α : Type} (p : α → Bool) :
    ∀ (l : List α) (k : Nat) (pair : α × Nat), pair ∈ (l.filter p).zipIdx k →
      ∃ i, l[i]? = some pair.1 ∧ p pair.1 = true ∧ pair.2 = k + (l.take i).countP p := by
  intro l
  induction l with
  | nil => intro k pair h; simp at h
  | cons a l ih =>
    intro k pair h
    by_cases ha : p a = true
    · rw [List.filter_cons_of_pos ha, List.zipIdx_cons, List.mem_cons] at h
      rcases h with rfl | h
      · exact ⟨0, rfl, ha, by simp⟩
      · obtain ⟨i, h1, h2, h3⟩ := ih (k+1) pair h
        refine ⟨i+1, by simpa using h1, h2, ?_⟩
        simp [List.take_succ_cons, ha, h3]; omega
    · rw [List.filter_cons_of_neg ha] at h
      obtain ⟨i, h1, h2, h3⟩ := ih k pair h
      refine ⟨i+1, by simpa using h1, h2, ?_⟩
      simp [List.take_succ_cons, ha, h3]

theorem getElem?_filter_countP {α : Type} (p : α → Bool) :
    ∀ (l : List α) (i : Nat) (a : α), l[i]? = some a → p a = true →
      (l.filter p)[(l.take i).countP p]? = some a := by
  intro l
  induction l with
  | nil => intro i a h; simp at h
  | cons b l ih =>
    intro i a h hp
    cases i with
    | zero =>
      simp at h; subst h
      simp [List.filter_cons_of_pos hp]
    | succ i =>
      simp only [List.getElem?_cons_succ] at h
      by_cases hb : p b = true
      · simp [List.filter_cons_of_pos hb, List.take_succ_cons, hb, ih i a h hp]
      · simp [List.filter_cons_of_neg hb, List.take_succ_cons, hb, ih i a h hp]

theorem mem_registerFunctionDefTable {Ty : Type} {lang : LoweringLanguage Ty} (g : NormalizedCFG lang)
    (id : Nat) (v : Ty × DefSite) :
    (id, v) ∈ registerFunctionDefTable g ↔ ∃ blk ∈ g.blocks,
      (∃ p ∈ blk.params, id = p.2.id ∧ v = (p.1, ⟨blk.id, .param⟩)) ∨
      (∃ i op, blk.body[i]? = some op ∧ ∃ d ∈ op.defs, id = d.1 ∧ v = (d.2, ⟨blk.id, .inst i⟩)) := by
  simp only [registerFunctionDefTable, List.mem_flatMap, List.mem_append, List.mem_map]
  apply exists_congr; intro blk
  apply and_congr_right; intro _
  apply or_congr
  · constructor
    · rintro ⟨p, hp, he⟩; simp only [Prod.mk.injEq] at he; exact ⟨p, hp, he.1.symm, he.2.symm⟩
    · rintro ⟨p, hp, rfl, rfl⟩; exact ⟨p, hp, rfl⟩
  · constructor
    · rintro ⟨⟨op, i⟩, hm, d, hd, he⟩
      simp only [Prod.mk.injEq] at he
      exact ⟨i, op, List.mem_zipIdx_iff_getElem?.mp hm, d, hd, he.1.symm, he.2.symm⟩
    · rintro ⟨i, op, hi, d, hd, rfl, rfl⟩
      exact ⟨(op, i), List.mem_zipIdx_iff_getElem?.mpr hi, d, hd, rfl⟩
theorem zstAction_defs {env : Declarations}
    {ty : language.operands.Ty} {component : ZSTComponent} {op : SSAOp lang} {action : ZSTAction}
    (acts : zstAction language env ty component op = some action) :
    ∀ d ∈ opDefs op, d.2.id ∈ component.values := by
  intro d hd
  unfold zstAction at acts
  split at acts
  all_goals simp [opDefs, destDefs] at hd
  all_goals simp at acts
  subst hd
  exact acts.1.1.2

/-- A removed op of a valid certificate defines only registers of its owner component. -/
theorem removedOperation_defs {certificate : List ZSTComponent} {ir : SSA lang profile}
    (valid : ZSTValid language ir certificate) {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    (functionFound : AList.lookup ir.functions fn = some (locals, graph))
    {block : SSABlock lang} (blockFound : block ∈ graph.blocks.toList)
    {op : SSAOp lang} (fetched : op ∈ block.body) {component : ZSTComponent}
    (selected : owner (language := language) certificate fn op = some component) :
    ∀ d ∈ opDefs op, d.2.id ∈ component.values := by
  obtain ⟨_, _, ty, hsome⟩ := checked_action valid functionFound blockFound fetched selected
  obtain ⟨action, hact⟩ := Option.isSome_iff_exists.mp hsome
  exact zstAction_defs hact
theorem flatMap_zipIdx_fst {α β : Type} (g : α → List β) (l : List α) :
    (l.zipIdx.flatMap fun a => g a.1) = l.flatMap g := by
  rw [← List.flatMap_map Prod.fst g, List.zipIdx_map_fst]

/-- The keys of the register definition table are the ids of graphDefs. -/
theorem registerFunctionDefTable_keys {Ty : Type} {lang : LoweringLanguage Ty} (graph : SSAGraph lang) :
    List.map Prod.fst (registerFunctionDefTable (normalizeSSAGraph graph)) =
      (graphDefs graph).map (·.2.id) := by
  simp [registerFunctionDefTable, normalizeSSAGraph, graphDefs, blockDefs, List.map_flatMap, SSAOp.defs, Function.comp_def]
  rw [List.flatMap_map]
  congr 1
  funext b
  congr 1
  exact flatMap_zipIdx_fst (fun a => List.map (fun x => x.snd.id) (opDefs a)) b.body
theorem eraseBlock_blockDefs_sublist (certificate : List ZSTComponent) (fn : FnId) (block : SSABlock lang) :
    (blockDefs (eraseBlock (language := language) certificate fn block)).Sublist (blockDefs block) := by
  simp only [blockDefs, eraseBlock]
  apply List.Sublist.append_left
  generalize block.body = body
  induction body with
  | nil => simp
  | cons op rest ih =>
    by_cases h : (owner (language := language) certificate fn op).isNone = true
    · simp only [List.filter_cons, h, List.flatMap_cons]
      exact ih.append_left _
    · simp only [List.filter_cons, h, List.flatMap_cons]
      exact ih.trans (List.sublist_append_right _ _)

/-- Erasing every block keeps register definitions unique. -/
theorem erase_graphDefs_nodup (certificate : List ZSTComponent) (fn : FnId) (graph : SSAGraph lang)
    (unique : ((graphDefs graph).map (·.2.id)).Nodup) :
    ((graphDefs { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).map
      (·.2.id)).Nodup := by
  refine unique.sublist (List.Sublist.map _ ?_)
  simp only [graphDefs, Array.toList_map]
  generalize graph.blocks.toList = blocks
  induction blocks with
  | nil => simp
  | cons b rest ih =>
    simp only [List.map_cons, List.flatMap_cons]
    exact (eraseBlock_blockDefs_sublist certificate fn b).append ih
theorem countP_take_lt {α : Type} (p : α → Bool) (l : List α) (i j : Nat)
    (hi : i < l.length) (keep : p l[i] = true) (hij : i < j) :
    (l.take i).countP p < (l.take j).countP p := by
  have h1 : (l.take (i+1)).countP p = (l.take i).countP p + 1 := by
    rw [List.take_add_one, List.getElem?_eq_getElem hi, Option.toList_some, List.countP_append]
    simp [keep]
  have h2 : (l.take (i+1)).countP p ≤ (l.take j).countP p :=
    (List.take_sublist_take_left (by omega)).countP_le
  omega
theorem placeValid_filter_locals {language : CoreLanguage} (locals : LocalTypes language.operands.Ty)
    (removed : List PlaceId) {ty : language.operands.Ty} (p : Place language.operands.Ty ty)
    (hp : p.root ∉ removed) :
    placeValid language (locals.filter fun entry => !removed.contains entry.1) p =
      placeValid language locals p := by
  unfold placeValid
  rw [lookup_filter_not_removed removed p.root hp]

theorem formationOperands_all_locals (L1 L2 : LocalTypes language.operands.Ty) :
    ∀ {tys : List language.operands.Ty} (args : Args (SSARead language.operands.Ty lang.literal) tys),
      (args.formationOperands SSARead.formationOperand).all (OperandFact.check language L1) =
        (args.formationOperands SSARead.formationOperand).all (OperandFact.check language L2) := by
  intro tys args
  induction args with
  | nil => rfl
  | cons x xs ih =>
    simp only [Args.formationOperands, List.all_cons, ih]
    cases x <;> rfl

theorem all_congr_mem {α : Type} (l : List α) (g h : α → Bool) (H : ∀ x ∈ l, g x = h x) :
    l.all g = l.all h := by
  induction l with
  | nil => rfl
  | cons a l ih =>
    simp only [List.all_cons]
    rw [H a (by simp), ih (fun x hx => H x (by simp [hx]))]

theorem dest_formationOperands_filter_locals {language : CoreLanguage} (locals : LocalTypes language.operands.Ty)
    (removed : List PlaceId) {ty : language.operands.Ty} (d : SSADest language.operands.Ty ty)
    (hd : ∀ root ∈ d.roots, root ∉ removed) :
    d.formationOperands.all (OperandFact.check language (locals.filter fun entry => !removed.contains entry.1)) =
      d.formationOperands.all (OperandFact.check language locals) := by
  cases d with
  | reg _ => rfl
  | place p =>
    simp only [SSADest.formationOperands, List.all_cons, List.all_nil, OperandFact.check]
    rw [placeValid_filter_locals locals removed p (hd _ (by simp [SSADest.roots]))]

/-- Local formation of an op ignores locals it does not name. -/
theorem ssaOpLocalOk_filter_locals (decls : Declarations) (sigs : AList FnId (FunctionSignature language.operands.Ty))
    (locals : LocalTypes language.operands.Ty) (removed : List PlaceId) (op : SSAOp lang)
    (untouched : ∀ root ∈ op.placeRoots, root ∉ removed) :
    ssaOpLocalOk language decls profile.memoryTarget sigs
        (locals.filter fun entry => !removed.contains entry.1) op =
      ssaOpLocalOk language decls profile.memoryTarget sigs locals op := by
  cases op with
  | located o inst =>
    cases inst with
    | op dst f args checks addrs =>
      simp only [SSAOp.placeRoots, List.mem_append, List.mem_map] at untouched
      have hd := dest_formationOperands_filter_locals locals removed dst (fun r hr => untouched r (Or.inl hr))
      have ha : addrs.all (fun p => placeValid language (locals.filter fun entry => !removed.contains entry.1) p.2) =
          addrs.all (fun p => placeValid language locals p.2) :=
        all_congr_mem _ _ _ (fun p hp => placeValid_filter_locals locals removed p.2 (untouched _ (Or.inr ⟨p, hp, rfl⟩)))
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        List.all_append, hd, ha, formationOperands_all_locals (lang := lang) (locals.filter fun entry => !removed.contains entry.1) locals]
    | addWithOverflow t dst flag l r =>
      simp only [SSAOp.placeRoots, List.mem_append] at untouched
      have hd := dest_formationOperands_filter_locals locals removed dst (fun r hr => untouched r (Or.inl hr))
      have hf := dest_formationOperands_filter_locals locals removed flag (fun r hr => untouched r (Or.inr hr))
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        List.all_append, hd, hf]
      cases l <;> cases r <;> rfl
    | destructure src bindings =>
      simp only [SSAOp.placeRoots, List.mem_append, List.mem_flatMap] at untouched
      have hb : (bindings.flatMap fun b => b.2.2.formationOperands).all
            (OperandFact.check language (locals.filter fun entry => !removed.contains entry.1)) =
          (bindings.flatMap fun b => b.2.2.formationOperands).all (OperandFact.check language locals) := by
        rw [List.all_flatMap, List.all_flatMap]
        exact all_congr_mem _ _ _ (fun b hb => dest_formationOperands_filter_locals locals removed b.2.2
          (fun r hr => untouched r (Or.inr ⟨b, hb, hr⟩)))
      cases src with
      | register v =>
        simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
          List.all_append, hb, List.all_nil]
      | materialized p =>
        simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
          List.all_append, hb, List.all_cons, List.all_nil, OperandFact.check,
          placeValid_filter_locals locals removed p (untouched _ (Or.inl (List.mem_singleton_self _)))]
    | assign dst src =>
      simp only [SSAOp.placeRoots, List.mem_singleton] at untouched
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        List.all_cons, List.all_nil, OperandFact.check, placeValid_filter_locals locals removed dst (untouched _ rfl)]
      cases src <;> rfl
    | beginLifetime root =>
      simp only [SSAOp.placeRoots, List.mem_singleton] at untouched
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        lookup_filter_not_removed removed root (untouched _ rfl), List.all_nil]
    | endLifetime root =>
      simp only [SSAOp.placeRoots, List.mem_singleton] at untouched
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        lookup_filter_not_removed removed root (untouched _ rfl), List.all_nil]
    | call fn dst args checks =>
      simp only [SSAOp.placeRoots, List.mem_flatMap] at untouched
      have hd : (dst.toList.flatMap fun d => d.2.formationOperands).all
            (OperandFact.check language (locals.filter fun entry => !removed.contains entry.1)) =
          (dst.toList.flatMap fun d => d.2.formationOperands).all (OperandFact.check language locals) := by
        rw [List.all_flatMap, List.all_flatMap]
        exact all_congr_mem _ _ _ (fun d hd => dest_formationOperands_filter_locals locals removed d.2
          (fun r hr => untouched r ⟨d, hd, hr⟩))
      have ha : (args.map fun a => a.2.formationOperand).all
            (OperandFact.check language (locals.filter fun entry => !removed.contains entry.1)) =
          (args.map fun a => a.2.formationOperand).all (OperandFact.check language locals) := by
        rw [List.all_map, List.all_map]
        exact all_congr_mem _ _ _ (fun a _ => by obtain ⟨_, a⟩ := a; cases a <;> rfl)
      simp only [ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        List.all_append, hd, ha]
  | synthetic site inst =>
    cases inst with
    | transfer dests args =>
      simp only [SSAOp.placeRoots, List.mem_map] at untouched
      have hd : dests.all (fun d => placeValid language (locals.filter fun entry => !removed.contains entry.1) d.2) =
          dests.all (fun d => placeValid language locals d.2) :=
        all_congr_mem _ _ _ (fun d hd => placeValid_filter_locals locals removed d.2 (untouched _ ⟨d, hd, rfl⟩))
      simp only [ssaOpLocalOk, hd]
    | load mode dst src =>
      simp only [ssaOpLocalOk]
      exact placeValid_filter_locals locals removed src (untouched _ (by simp [SSAOp.placeRoots]))

theorem erase_normalize_blocks (certificate : List ZSTComponent) (fn : FnId) (graph : SSAGraph lang) :
    (normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).blocks =
      (normalizeSSAGraph graph).blocks.map (fun nb => { nb with body := nb.body.filter fun op =>
        (owner (language := language) certificate fn op).isNone }) := by
  simp [normalizeSSAGraph, eraseBlock, Array.toList_map, List.map_map, Function.comp_def]

theorem erase_def_kept {certificate : List ZSTComponent} {ir : SSA lang profile}
    (valid : ZSTValid language ir certificate) {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    (functionFound : AList.lookup ir.functions fn = some (locals, graph))
    (unique : ((graphDefs graph).map (·.2.id)).Nodup)
    {id : Nat} {ty : language.operands.Ty} {site : DefSite}
    (kept : id ∉ erasedRegisters certificate fn)
    (found : AList.lookup (registerFunctionDefTable (normalizeSSAGraph graph)) id = some (ty, site)) :
    ∃ site', AList.lookup (registerFunctionDefTable (normalizeSSAGraph
        { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) })) id =
        some (ty, site') ∧ site'.block = site.block ∧
      (site.point = .param → site'.point = .param) ∧
      ∀ i, site.point = .inst i → ∃ blk ∈ (normalizeSSAGraph graph).blocks, blk.id = site.block ∧
        site'.point = .inst ((blk.body.take i).countP fun op =>
          (owner (language := language) certificate fn op).isNone) ∧
        ∃ op, blk.body[i]? = some op ∧ (owner (language := language) certificate fn op).isNone = true := by
  have nd' : (List.map Prod.fst (registerFunctionDefTable (normalizeSSAGraph
      { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }))).Nodup := by
    rw [registerFunctionDefTable_keys]; exact erase_graphDefs_nodup certificate fn graph unique
  have hm := AList.lookup_mem found
  rw [mem_registerFunctionDefTable] at hm
  obtain ⟨blk, hblk, hcase⟩ := hm
  have hblk' : { blk with body := blk.body.filter fun op => (owner (language := language) certificate fn op).isNone } ∈
      (normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).blocks := by
    rw [erase_normalize_blocks]; exact List.mem_map_of_mem hblk
  rcases hcase with ⟨p, hp, rfl, he⟩ | ⟨i, op, hi, d, hd, rfl, he⟩
  · simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl⟩ := he
    refine ⟨⟨blk.id, .param⟩, AList.lookup_of_mem nd' ((mem_registerFunctionDefTable _ _ _).mpr ⟨_, hblk', Or.inl ⟨p, hp, rfl, rfl⟩⟩),
      rfl, fun _ => rfl, fun i h => by cases h⟩
  · simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl⟩ := he
    have hkeep : (owner (language := language) certificate fn op).isNone = true := by
      cases howner : owner (language := language) certificate fn op with
      | none => rfl
      | some c =>
        exfalso
        have hb : ∃ b ∈ graph.blocks.toList, blk = ⟨b.id, b.params, b.body, RegTerminator.ofSSA b.ending, b.boundaryOrigins⟩ := by
          simp only [normalizeSSAGraph, List.mem_map] at hblk
          obtain ⟨b, hb, rfl⟩ := hblk
          exact ⟨b, hb, rfl⟩
        obtain ⟨b, hb, rfl⟩ := hb
        have hop : op ∈ b.body := List.mem_of_getElem? hi
        obtain ⟨hc, hfn, -⟩ := checked_action valid functionFound hb hop howner
        simp only [SSAOp.defs, List.mem_map] at hd
        obtain ⟨d', hd', rfl⟩ := hd
        have hv := removedOperation_defs valid functionFound hb hop howner d' hd'
        apply kept
        simp only [erasedRegisters, List.mem_flatMap, List.mem_filter]
        exact ⟨c, ⟨hc, by simp [hfn]⟩, hv⟩
    refine ⟨⟨blk.id, .inst ((blk.body.take i).countP fun op => (owner (language := language) certificate fn op).isNone)⟩,
      AList.lookup_of_mem nd' ((mem_registerFunctionDefTable _ _ _).mpr ⟨_, hblk', Or.inr ⟨_, op,
        getElem?_filter_countP _ blk.body i op hi hkeep, d, hd, rfl, rfl⟩⟩),
      rfl, (fun h => by cases h), fun i' h => ?_⟩
    cases h
    exact ⟨blk, hblk, rfl, rfl, op, hi, hkeep⟩

theorem strictlyBefore_term (p : DefPoint) : p.strictlyBefore .term = true := by
  cases p <;> rfl

theorem erase_functionRegisterFormed {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : ir.RegisterFormation (language := language))
    (valid : ZSTValid language ir certificate) :
    let prog := (RegisterIR.ssa (erase (language := language) certificate ir)).normalize
    ∀ fnEntry ∈ prog.functions,
      FunctionRegisterFormed language prog fnEntry.1 fnEntry.2.1 fnEntry.2.2 := by
  intro prog fnEntry hmem
  obtain ⟨fn, locals, graph, hm, rfl⟩ := mem_erase_normalize_functions hmem
  have fkeys : (List.map Prod.fst ir.functions).Nodup := (SSA.RegisterFormation.formed formed).functionsNodup
  have found : AList.lookup ir.functions fn = some (locals, graph) := AList.lookup_of_mem fkeys hm
  have unique : ((graphDefs graph).map (·.2.id)).Nodup :=
    (SSA.RegisterFormation.formed formed).defsNodup _ hm
  have orig := formed.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
    (by simp only [RegisterIR.normalize, AList.map]; exact List.mem_map_of_mem (f := fun e => (e.1, e.2.1, normalizeSSAGraph e.2.2)) hm)
  unfold FunctionRegisterFormed at orig ⊢
  dsimp only at orig ⊢
  obtain ⟨o1, o2, o3, sig, osig, oentry, odefs, otv, oblk⟩ := orig
  have hblocks := erase_normalize_blocks (language := language) certificate fn graph
  have hnodes : ((normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).blocks.map Block.id) =
      (normalizeSSAGraph graph).blocks.map Block.id := by
    rw [hblocks, List.map_map]; rfl
  have hedges : ((normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).blocks.flatMap fun blk =>
      blk.ending.successors.map fun edge => (blk.id, edge.target)) =
      ((normalizeSSAGraph graph).blocks.flatMap fun blk =>
      blk.ending.successors.map fun edge => (blk.id, edge.target)) := by
    rw [hblocks, List.flatMap_map]
  have hentry : (normalizeSSAGraph { graph with blocks := graph.blocks.map (eraseBlock (language := language) certificate fn) }).entry =
      (normalizeSSAGraph graph).entry := rfl
  rw [hnodes, hedges, hentry]
  refine ⟨o1.sublist (List.Sublist.map _ List.filter_sublist), fun e he => o2 e (List.mem_filter.mp he).1, o3, sig, osig, ?_, ?_, ?_, ?_⟩
  · obtain ⟨eb, heb, h1, h2⟩ := oentry
    rw [hblocks]
    exact ⟨_, List.mem_map_of_mem heb, h1, h2⟩
  · rw [registerFunctionDefTable_keys]; exact erase_graphDefs_nodup certificate fn graph unique
  · intro d hd
    obtain ⟨id, ty, site⟩ := d
    rw [mem_registerFunctionDefTable, hblocks] at hd
    obtain ⟨blk', hblk', hcase⟩ := hd
    obtain ⟨blk, hblk, rfl⟩ := List.mem_map.mp hblk'
    rcases hcase with ⟨p, hp, rfl, he⟩ | ⟨i, op, hi, d, hd, rfl, he⟩
    · simp only [Prod.mk.injEq] at he; obtain ⟨rfl, rfl⟩ := he
      exact otv (p.2.id, (p.1, ⟨blk.id, .param⟩)) ((mem_registerFunctionDefTable _ _ _).mpr ⟨blk, hblk, Or.inl ⟨p, hp, rfl, rfl⟩⟩)
    · simp only [Prod.mk.injEq] at he; obtain ⟨rfl, rfl⟩ := he
      have hop : op ∈ blk.body := (List.mem_filter.mp (List.mem_of_getElem? hi)).1
      obtain ⟨i0, hi0⟩ := List.mem_iff_getElem?.mp hop
      exact otv (d.1, (d.2, ⟨blk.id, .inst i0⟩)) ((mem_registerFunctionDefTable _ _ _).mpr ⟨blk, hblk, Or.inr ⟨i0, op, hi0, d, hd, rfl, rfl⟩⟩)
  · intro blk' hblk'
    rw [hblocks] at hblk'
    obtain ⟨blk, hblk, rfl⟩ := List.mem_map.mp hblk'
    obtain ⟨s1, s2, s3, s4, s5⟩ := oblk blk hblk
    have hb : ∃ b ∈ graph.blocks.toList, blk = ⟨b.id, b.params, b.body, RegTerminator.ofSSA b.ending, b.boundaryOrigins⟩ := by
      simp only [normalizeSSAGraph, List.mem_map] at hblk
      obtain ⟨b, hb, rfl⟩ := hblk
      exact ⟨b, hb, rfl⟩
    obtain ⟨b, hbmem, hbeq⟩ := hb
    refine ⟨?_, s2, s3, ?_, ?_⟩
    · intro edge he
      obtain ⟨tgt, htgt, t1, t2⟩ := s1 edge he
      exact ⟨{ tgt with body := tgt.body.filter fun op => (owner (language := language) certificate fn op).isNone },
        by rw [hblocks]; exact List.mem_map_of_mem htgt, t1, t2⟩
    · intro use hu
      obtain ⟨site, hs, hdom⟩ := s4 use hu
      have hk : use.1 ∉ erasedRegisters certificate fn := by
        apply terminator_register_kept valid found hbmem
        rw [hbeq] at hu; exact hu
      obtain ⟨site', hs', hblk_eq, -, -⟩ := erase_def_kept valid found unique hk hs
      refine ⟨site', hs', ?_⟩
      unfold DefSite.DominatesUse at hdom ⊢
      simp only [hblk_eq]
      by_cases hbk : site.block = blk.id
      · simp only [hbk, ite_true]; exact strictlyBefore_term _
      · simp only [hbk, ite_false] at hdom ⊢; exact hdom
    · intro pair hp
      obtain ⟨i, hi, hkeep, hidx⟩ := mem_zipIdx_filter _ blk.body 0 pair hp
      obtain ⟨lok, luses⟩ := s5 (pair.1, i) (List.mem_zipIdx_iff_getElem?.mpr hi)
      have hnone : owner (language := language) certificate fn pair.1 = none := Option.isNone_iff_eq_none.mp hkeep
      refine ⟨?_, ?_⟩
      · rw [ssaOpLocalOk_filter_locals (profile := profile)]
        · exact lok
        · intro root hr; exact keptOperation_root_kept hnone hr
      · intro use hu
        obtain ⟨site, hs, hdom⟩ := luses use hu
        have hk : use.1 ∉ erasedRegisters certificate fn := keptOperation_register_kept hnone hu
        obtain ⟨site', hs', hblk_eq, hparam, hinst⟩ := erase_def_kept valid found unique hk hs
        refine ⟨site', hs', ?_⟩
        rw [hidx, Nat.zero_add]
        unfold DefSite.DominatesUse at hdom ⊢
        simp only [hblk_eq]
        by_cases hbk : site.block = blk.id
        · simp only [hbk, ite_true] at hdom ⊢
          cases hpt : site.point with
          | param => rw [hparam hpt]; rfl
          | inst k =>
            obtain ⟨blk2, hblk2, hid2, hpt', op2, hop2, hkeep2⟩ := hinst k hpt
            rw [hpt] at hdom
            have hki : k < i := by simpa [DefPoint.strictlyBefore] using hdom
            have heq : blk2 = blk := eq_of_map_nodup _ Block.id o3 hblk2 hblk (hid2.trans hbk)
            subst heq
            rw [hpt']
            have hklen : k < blk2.body.length := by
              obtain ⟨h1, _⟩ := List.getElem?_eq_some_iff.mp hop2; exact h1
            have hget : blk2.body[k] = op2 := by
              obtain ⟨_, h2⟩ := List.getElem?_eq_some_iff.mp hop2; exact h2
            have := countP_take_lt (fun op => (owner (language := language) certificate fn op).isNone)
              blk2.body k i hklen (by rw [hget]; exact hkeep2) hki
            simpa [DefPoint.strictlyBefore] using this
        · simp only [hbk, ite_false] at hdom ⊢; exact hdom

/-- Erase preserves register formation under a valid certificate. -/
theorem erase_registerFormation {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : ir.RegisterFormation (language := language))
    (valid : ZSTValid language ir certificate) :
    (erase (language := language) certificate ir).RegisterFormation (language := language) := by
  obtain ⟨a1, a2, a3, a4, a5, a6, a7⟩ := erase_header_formed (certificate := certificate) formed
  obtain ⟨b1, b2, b3⟩ := erase_layouts_formed (certificate := certificate) formed
  exact ⟨a1, a2, a3, a4, a5, a6, a7, b1, b2, b3, erase_functionRegisterFormed formed valid⟩

def metaBlockAt (base : Nat) (b : SSABlock lang) : MemoryBlock lang :=
  ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [], lowerSSATerm base b.ending, b.boundaryOrigins⟩

def metaGraphAt (base : Nat) (G : SSAGraph lang) : MemoryGraph lang :=
  ⟨G.entry, G.blocks.map (metaBlockAt (language := language) base)⟩

theorem mem_metaView_functions (s : SSA lang profile) (fn : FnId) (L : LocalTypes language.operands.Ty)
    (g : MemoryGraph lang) :
    (fn, L, g) ∈ (s.regView (language := language)).metaView.functions ↔
      ∃ locals G, (fn, locals, G) ∈ s.functions ∧
        L = locals ++ registerDecls (graphBase locals G) G ∧
        g = metaGraphAt (language := language) (graphBase locals G) G := by
  simp only [SSA.regView, registerView, List.map_map, List.mem_map, Function.comp_def]
  constructor
  · rintro ⟨⟨fn', locals, G⟩, hm, he⟩
    simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl, rfl⟩ := he
    exact ⟨locals, G, hm, rfl, rfl⟩
  · rintro ⟨locals, G, hm, rfl, rfl⟩
    exact ⟨(fn, locals, G), hm, rfl⟩

theorem mem_metaView_storage (s : SSA lang profile) (fn : FnId) (classes : AList PlaceId StorageClass) :
    (fn, classes) ∈ (s.regView (language := language)).metaView.storage ↔
      ∃ locals G, (fn, locals, G) ∈ s.functions ∧
        classes = List.map (fun l => (l.1, StorageClass.materialized)) locals ++
          List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase locals G) G) := by
  simp only [SSA.regView, registerView, List.map_map, List.mem_map, Function.comp_def]
  constructor
  · rintro ⟨⟨fn', locals, G⟩, hm, he⟩
    simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl⟩ := he
    exact ⟨locals, G, hm, rfl⟩
  · rintro ⟨locals, G, hm, rfl⟩
    exact ⟨(fn, locals, G), hm, rfl⟩

theorem mem_erase_functions (certificate : List ZSTComponent) (ir : SSA lang profile) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (G : SSAGraph lang) :
    (fn, locals, G) ∈ (erase (language := language) certificate ir).functions ↔
      ∃ locals0 G0, (fn, locals0, G0) ∈ ir.functions ∧
        locals = locals0.filter (fun entry => !(erasedRoots certificate fn).contains entry.1) ∧
        G = { G0 with blocks := G0.blocks.map (eraseBlock (language := language) certificate fn) } := by
  simp only [erase, List.mem_map]
  constructor
  · rintro ⟨⟨fn', locals0, G0⟩, hm, he⟩
    simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl, rfl⟩ := he
    exact ⟨locals0, G0, hm, rfl, rfl⟩
  · rintro ⟨locals0, G0, hm, rfl, rfl⟩
    exact ⟨(fn, locals0, G0), hm, rfl⟩

theorem metaGraphAt_erase (certificate : List ZSTComponent) (fn : FnId) (base : Nat) (G : SSAGraph lang) :
    metaGraphAt (language := language) base { G with blocks := G.blocks.map (eraseBlock (language := language) certificate fn) } =
      metaGraphAt (language := language) base G := by
  simp only [metaGraphAt, Array.map_map]
  rfl

theorem lowerSSATerm_successors (base : Nat) (t : Terminator (Sigma (SSARead language.operands.Ty lang.literal))
      (SSARead language.operands.Ty lang.literal lang.bool)) :
    Terminator.successors (lowerSSATerm (language := language) base t) =
      (Terminator.successors t).map (lowerEdge (language := language) base) := by
  cases t <;> rfl

theorem metaGraphAt_wf_rebase (b1 b2 : Nat) (G : SSAGraph lang)
    (h : (metaGraphAt (language := language) b1 G).WF Terminator.successors Sigma.fst Sigma.fst) :
    (metaGraphAt (language := language) b2 G).WF Terminator.successors Sigma.fst Sigma.fst := by
  obtain ⟨w1, w2, w3⟩ := h
  refine ⟨?_, ?_, ?_⟩
  · simpa [metaGraphAt, metaBlockAt, Array.toList_map, List.map_map, Function.comp_def] using w1
  · obtain ⟨blk, hblk, he⟩ := w2
    simp only [metaGraphAt, Array.toList_map, List.mem_map] at hblk
    obtain ⟨b, hb, rfl⟩ := hblk
    exact ⟨metaBlockAt b2 b, by simp only [metaGraphAt, Array.toList_map]; exact List.mem_map_of_mem hb, he⟩
  · intro block hb edge he
    simp only [metaGraphAt, Array.toList_map, List.mem_map] at hb
    obtain ⟨b, hb, rfl⟩ := hb
    simp only [metaBlockAt, lowerSSATerm_successors, List.mem_map] at he
    obtain ⟨e, he, rfl⟩ := he
    obtain ⟨next, hn, h1, h2⟩ := w3 (metaBlockAt b1 b)
      (by simp only [metaGraphAt, Array.toList_map]; exact List.mem_map_of_mem hb)
      (lowerEdge b1 e) (by simp only [metaBlockAt, lowerSSATerm_successors]; exact List.mem_map_of_mem he)
    simp only [metaGraphAt, Array.toList_map, List.mem_map] at hn
    obtain ⟨n, hn, rfl⟩ := hn
    refine ⟨metaBlockAt b2 n, by simp only [metaGraphAt, Array.toList_map]; exact List.mem_map_of_mem hn, h1, ?_⟩
    simpa [metaBlockAt, lowerEdge, BIR.operand, List.map_map, Function.comp_def] using h2

theorem metaGraphAt_signatureMatches_rebase (m1 m2 : Memory lang profile) (hsig : m1.signatures = m2.signatures)
    (fn : FnId) (b1 b2 : Nat) (G : SSAGraph lang)
    (h : m1.SignatureMatches fn (metaGraphAt (language := language) b1 G)) :
    m2.SignatureMatches fn (metaGraphAt (language := language) b2 G) := by
  obtain ⟨sig, hs, ⟨eb, heb, e1, e2⟩, hall⟩ := h
  refine ⟨sig, hsig ▸ hs, ?_, ?_⟩
  · simp only [metaGraphAt, Array.toList_map, List.mem_map] at heb
    obtain ⟨b, hb, rfl⟩ := heb
    refine ⟨metaBlockAt b2 b, by simp only [metaGraphAt, Array.toList_map]; exact List.mem_map_of_mem hb, e1, ?_⟩
    simpa [metaBlockAt, List.map_map, Function.comp_def] using e2
  · intro block hb
    simp only [metaGraphAt, Array.toList_map, List.mem_map] at hb
    obtain ⟨b, hb, rfl⟩ := hb
    obtain ⟨r1, -⟩ := hall (metaBlockAt b1 b) (by simp only [metaGraphAt, Array.toList_map]; exact List.mem_map_of_mem hb)
    refine ⟨?_, fun op hop => by simp [metaBlockAt] at hop⟩
    simp only [metaBlockAt] at r1 ⊢
    revert r1
    generalize b.ending = t
    cases t <;> simp [lowerSSATerm, Option.map_map, Function.comp_def, BIR.operand]

theorem registerDecls_keys {T : Type}
    (base : Nat) (G : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T) :
    List.map Prod.fst (registerDecls base G) = ((graphDefs G).map (·.2.id)).map (fun n => (⟨base + n⟩ : PlaceId)) := by
  simp [registerDecls, regDecl, BIR.register, List.map_map, Function.comp_def]

theorem locals_registerDecls_keys_nodup {T : Type}
    (locals : LocalTypes language.operands.Ty) (G : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T)
    (hl : (List.map Prod.fst locals).Nodup) (hd : ((graphDefs G).map (·.2.id)).Nodup) :
    (List.map Prod.fst locals ++ List.map Prod.fst (registerDecls (graphBase locals G) G)).Nodup := by
  rw [List.nodup_append]
  refine ⟨hl, ?_, ?_⟩
  · rw [registerDecls_keys]
    exact hd.map _ (fun a b h e => h (by simpa using e))
  · intro a ha b hb hab
    subst hab
    rw [registerDecls_keys] at hb
    obtain ⟨e, he, rfl⟩ := List.mem_map.mp ha
    obtain ⟨n, -, hn⟩ := List.mem_map.mp hb
    have hlt := local_lt_graphBase (g := G) he
    rw [← hn] at hlt
    have : graphBase locals G + n < graphBase locals G := hlt
    omega

theorem lookup_map_const {κ α β : Type} [DecidableEq κ] (c : β) (k : κ) :
    ∀ l : List (κ × α), AList.lookup (l.map fun x => (x.1, c)) k = if k ∈ List.map Prod.fst l then some c else none := by
  intro l
  induction l with
  | nil => simp [AList.lookup]
  | cons a l ih =>
    simp only [List.map_cons, AList.lookup, List.mem_cons, ih]
    by_cases h : a.1 = k
    · simp [h]
    · have h' : ¬ k = a.1 := fun e => h e.symm
      simp only [h, ↓reduceIte]
      by_cases hk : k ∈ List.map Prod.fst l
      · simp [hk]
      · simp [hk, h']

theorem erase_keys_sublist {κ α : Type} [DecidableEq κ] (k : κ) :
    ∀ T : AList κ α, (List.map Prod.fst (AList.erase T k)).Sublist (List.map Prod.fst T) := by
  intro T
  induction T with
  | nil => simp [AList.erase]
  | cons a T ih =>
    obtain ⟨k', v⟩ := a
    simp only [AList.erase]
    split
    · exact ih.cons _
    · exact ih.cons_cons _

theorem not_mem_keys_erase {κ α : Type} [DecidableEq κ] (k : κ) :
    ∀ T : AList κ α, k ∉ List.map Prod.fst (AList.erase T k) := by
  intro T
  induction T with
  | nil => simp [AList.erase]
  | cons a T ih =>
    obtain ⟨k', v⟩ := a
    simp only [AList.erase]
    split
    · exact ih
    · rename_i h
      simp only [List.map_cons, List.mem_cons, not_or]
      exact ⟨fun e => h e.symm, ih⟩

theorem mutableLocalsWF_foldl {Ty A G : Type} (F : AList FnId (LocalTypes Ty × G)) (hF : (List.map Prod.fst F).Nodup)
    (step : AList FnId (List PlaceId) → (FnId × LocalTypes Ty × A × Nat × LocalTypes Ty) → AList FnId (List PlaceId))
    (hstep : ∀ T e, step T e = if e.2.2.2.2.isEmpty then T else
      (e.1, List.map Prod.fst e.2.2.2.2 ++ (AList.lookup T e.1).getD []) :: AList.erase T e.1) :
    ∀ (E : List (FnId × LocalTypes Ty × A × Nat × LocalTypes Ty)),
      (∀ e ∈ E, ∃ g, (e.1, e.2.1 ++ e.2.2.2.2, g) ∈ F) →
      ∀ T, MutableLocalsWF F T → MutableLocalsWF F (E.foldl step T) := by
  intro E
  induction E with
  | nil => intro _ T h; exact h
  | cons e E ih =>
    intro hE T hT
    rw [List.foldl_cons]
    apply ih (fun e' he' => hE e' (List.mem_cons_of_mem _ he'))
    rw [hstep]
    split
    · exact hT
    · obtain ⟨hk, hm⟩ := hT
      obtain ⟨g, hg⟩ := hE e List.mem_cons_self
      refine ⟨?_, ?_⟩
      · simp only [List.map_cons, List.nodup_cons]
        exact ⟨not_mem_keys_erase _ _, hk.sublist (erase_keys_sublist _ _)⟩
      · intro fn roots hmem
        rcases List.mem_cons.mp hmem with he | hmem
        · simp only [Prod.mk.injEq] at he
          obtain ⟨rfl, rfl⟩ := he
          refine ⟨_, g, hg, ?_⟩
          intro root hr
          rcases List.mem_append.mp hr with hr | hr
          · obtain ⟨r, hr', hre⟩ := List.mem_map.mp hr
            subst hre
            exact ⟨r.2, List.mem_append_right _ hr'⟩
          · cases hl : AList.lookup T e.1 with
            | none => rw [hl] at hr; simp at hr
            | some roots0 =>
              rw [hl] at hr
              obtain ⟨L, g', hL, hroots⟩ := hm e.1 roots0 (AList.lookup_mem hl)
              have h1 := AList.lookup_of_mem hF hL
              have h2 := AList.lookup_of_mem hF hg
              rw [h1] at h2
              simp only [Option.some.injEq, Prod.mk.injEq] at h2
              rw [h2.1] at hroots
              exact hroots root hr
        · exact hm fn roots (AList.mem_of_mem_erase _ hmem)

theorem erase_metaView_entry_mem {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.entry ∈ List.map Prod.fst ((erase (language := language) certificate ir).regView (language := language)).metaView.functions := by
  have h := formed.2.1.entry_mem
  simpa [SSA.regView, registerView, erase, List.map_map, Function.comp_def] using h

/-- The origins of the projection's metadata view bind in the project (erasure removes none of
the boundary or trap origins and only filters instruction origins). -/
theorem erase_metaView_origins_bind {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ∀ origin ∈ ((erase (language := language) certificate ir).regView (language := language)).metaView.origins, ∃ span, origin.lexical.Binds ((erase (language := language) certificate ir).regView (language := language)).metaView.project span := by
  have h := formed.2.1.origins_bind
  intro origin ho
  apply h
  simp only [Memory.origins, CFG.origins, SSA.regView, registerView, erase, List.flatMap_map,
    List.mem_flatMap, Array.toList_map] at ho ⊢
  obtain ⟨x, hx, b, hb, hm⟩ := ho
  have hl : ∀ (b1 b2 : Nat) (t : Terminator (Sigma (SSARead language.operands.Ty lang.literal))
      (SSARead language.operands.Ty lang.literal lang.bool)),
      Terminator.origins (lowerSSATerm b1 t) = Terminator.origins (lowerSSATerm b2 t) := by
    intro b1 b2 t
    cases t <;> rfl
  refine ⟨x, hx, b, hb, ?_⟩
  simp only [eraseBlock] at hm
  rw [hl _ (graphBase x.2.1 x.2.2)] at hm
  exact hm

/-- The projection's layouts are well formed: each is a filtered input layout. -/
theorem erase_metaView_layoutsWF {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.LayoutsWF := by
  have h := formed.2.1.layoutsWF
  intro table ht slot hs
  simp only [SSA.regView, registerView, erase, List.mem_map] at ht
  obtain ⟨⟨fn, lays⟩, hmem, rfl⟩ := ht
  exact h (fn, lays) hmem slot (List.mem_filter.mp hs).1

/-- The projection keeps the input's declarations, so they stay well formed. -/
theorem erase_metaView_declarationsWF {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    DeclarationsWF ((erase (language := language) certificate ir).regView (language := language)).metaView.declarations := by
  exact formed.2.1.declarationsWF

/-- The projection's header tables are formed: erasure keeps their keys and signatures. -/
theorem erase_metaView_tablesFormed {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.TablesFormed (language := language) := by
  have h : Interfaces.TablesFormed language _ _ _ _ _ := formed.2.1.tablesFormed
  show Interfaces.TablesFormed language _ _ _ _ _
  simpa [SSA.regView, registerView, erase, List.map_map, Function.comp_def] using h

/-- Operation signatures of the metadata view are well formed: its block bodies are empty. -/
theorem erase_metaView_opSignaturesWF {certificate : List ZSTComponent} {ir : SSA lang profile} :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.OpSignaturesWF (language := language) := by
  intro fn hf block hb op ho
  simp only [SSA.regView, registerView, List.mem_map] at hf
  obtain ⟨_, _, rfl⟩ := hf
  simp only [Array.toList_map, List.mem_map] at hb
  obtain ⟨_, _, rfl⟩ := hb
  simp at ho

theorem erase_locals_registerDecls_keys_nodup {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) {fn : FnId} {locals0 : LocalTypes language.operands.Ty}
    {G0 : SSAGraph lang} (hm0 : (fn, locals0, G0) ∈ ir.functions) :
    let kept := locals0.filter (fun entry => !(erasedRoots certificate fn).contains entry.1)
    let G := { G0 with blocks := G0.blocks.map (eraseBlock (language := language) certificate fn) }
    (List.map Prod.fst kept ++ List.map Prod.fst (registerDecls (graphBase kept G) G)).Nodup := by
  intro kept G
  have hR := SSA.RegisterFormation.formed formed.1
  obtain ⟨o1, -, -⟩ := formed.2.1.tablesWF.2.2.2.2.2.2 fn _ _
    ((mem_metaView_functions ir fn (locals0 ++ registerDecls (graphBase locals0 G0) G0)
      (metaGraphAt (language := language) (graphBase locals0 G0) G0)).mpr ⟨locals0, G0, hm0, rfl, rfl⟩)
  rw [List.map_append] at o1
  apply locals_registerDecls_keys_nodup
  · exact (List.nodup_append.mp o1).1.sublist (List.Sublist.map _ List.filter_sublist)
  · exact erase_graphDefs_nodup certificate fn G0 (hR.defsNodup _ hm0)

theorem erase_metaView_tablesWF {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.TablesWF := by
  obtain ⟨t1, t2, t3, t4, t5, t6, t7⟩ := formed.2.1.tablesWF
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · simpa [SSA.regView, registerView, erase, List.map_map, Function.comp_def] using t1
  · exact t2
  · simpa [SSA.regView, registerView, erase, List.map_map, Function.comp_def] using t3
  · simpa [SSA.regView, registerView, erase, List.map_map, Function.comp_def] using t4
  · intro fn classes hmem
    obtain ⟨locals, G, hm, rfl⟩ := (mem_metaView_storage _ _ _).mp hmem
    obtain ⟨locals0, G0, hm0, rfl, rfl⟩ := (mem_erase_functions _ _ _ _ _).mp hm
    have := erase_locals_registerDecls_keys_nodup (certificate := certificate) formed hm0
    simpa [List.map_append, List.map_map, Function.comp_def] using this
  · intro fn lays hmem
    simp only [SSA.regView, registerView, erase, List.mem_map] at hmem
    obtain ⟨⟨fn0, lays0⟩, hm, he⟩ := hmem
    simp only [Prod.mk.injEq] at he
    obtain ⟨rfl, rfl⟩ := he
    exact (t6 fn0 lays0 hm).sublist (List.Sublist.map _ List.filter_sublist)
  · intro fn L g hmem
    obtain ⟨locals, G, hm, rfl, rfl⟩ := (mem_metaView_functions _ _ _ _).mp hmem
    obtain ⟨locals0, G0, hm0, rfl, rfl⟩ := (mem_erase_functions _ _ _ _ _).mp hm
    obtain ⟨-, o2, o3⟩ := t7 fn _ _
      ((mem_metaView_functions ir fn (locals0 ++ registerDecls (graphBase locals0 G0) G0)
        (metaGraphAt (language := language) (graphBase locals0 G0) G0)).mpr ⟨locals0, G0, hm0, rfl, rfl⟩)
    refine ⟨?_, ?_, ?_⟩
    · rw [List.map_append]; exact erase_locals_registerDecls_keys_nodup (certificate := certificate) formed hm0
    · rw [metaGraphAt_erase]; exact metaGraphAt_wf_rebase _ _ _ o2
    · rw [metaGraphAt_erase]; exact metaGraphAt_signatureMatches_rebase _ _ rfl _ _ _ _ o3

theorem erase_metaView_mutableLocalsWF {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    MutableLocalsWF ((erase (language := language) certificate ir).regView (language := language)).metaView.functions ((erase (language := language) certificate ir).regView (language := language)).metaView.mutableLocals := by
  have hF := (erase_metaView_tablesWF (certificate := certificate) formed).1
  obtain ⟨-, -, -, a4, -, -, -, -, -, b3, -⟩ := formed.1
  have h0 : MutableLocalsWF ((erase (language := language) certificate ir).regView (language := language)).metaView.functions
      (erase (language := language) certificate ir).mutableLocals := by
    refine ⟨?_, ?_⟩
    · simpa [erase, List.map_map, Function.comp_def, RegisterIR.normalize] using a4
    · intro fn roots' hmem
      simp only [erase, List.mem_map] at hmem
      obtain ⟨⟨fn0, roots⟩, hm, he⟩ := hmem
      simp only [Prod.mk.injEq] at he
      obtain ⟨rfl, rfl⟩ := he
      obtain ⟨locals, gN, hlook, hroots⟩ := b3 (fn0, roots) hm
      rw [normalize_function_lookup] at hlook
      cases hl : AList.lookup ir.functions fn0 with
      | none => rw [hl] at hlook; cases hlook
      | some row =>
        rw [hl] at hlook
        simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hlook
        obtain ⟨rfl, rfl⟩ := hlook
        obtain ⟨locals0, G0⟩ := row
        let kept := locals0.filter (fun entry => !(erasedRoots certificate fn0).contains entry.1)
        let G := { G0 with blocks := G0.blocks.map (eraseBlock (language := language) certificate fn0) }
        refine ⟨kept ++ registerDecls (graphBase kept G) G, metaGraphAt (language := language) (graphBase kept G) G,
          (mem_metaView_functions _ _ _ _).mpr ⟨kept, G, (mem_erase_functions _ _ _ _ _).mpr
            ⟨locals0, G0, AList.lookup_mem hl, rfl, rfl⟩, rfl, rfl⟩, ?_⟩
        intro root hr
        simp only [List.mem_filter] at hr
        obtain ⟨hr, hkeep⟩ := hr
        have hk : root ∉ erasedRoots certificate fn0 := by simpa using hkeep
        obtain ⟨ty, hty⟩ := Option.isSome_iff_exists.mp (hroots root hr)
        refine ⟨ty, List.mem_append_left _ (AList.lookup_mem ?_)⟩
        rw [lookup_filter_not_removed _ _ hk]; exact hty
  unfold SSA.regView registerView
  apply mutableLocalsWF_foldl _ hF
  · intro T e; obtain ⟨fn, l, g, b, r⟩ := e; rfl
  · intro e he
    obtain ⟨fn, l, g, b, r⟩ := e
    exact ⟨_, List.mem_map_of_mem he⟩
  · exact h0

theorem storageClasses_local {T : Type}
    (locals : LocalTypes language.operands.Ty) (G : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T)
    {place : PlaceId} (hp : place ∈ List.map Prod.fst locals) :
    AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals ++
      List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase locals G) G)) place =
      some .materialized := by
  rw [AList.lookup_append, lookup_map_const]
  simp only [hp, ↓reduceIte]

theorem storageClasses_register {T : Type}
    (locals : LocalTypes language.operands.Ty) (G : CFG (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) T)
    {place : PlaceId} (hp : place ∈ List.map Prod.fst (registerDecls (graphBase locals G) G)) :
    AList.lookup (List.map (fun l => (l.1, StorageClass.materialized)) locals ++
      List.map (fun r => (r.1, StorageClass.virtual)) (registerDecls (graphBase locals G) G)) place =
      some .virtual := by
  have hn : place ∉ List.map Prod.fst locals := by
    intro hl
    rw [registerDecls_keys] at hp
    obtain ⟨e, he, rfl⟩ := List.mem_map.mp hl
    obtain ⟨n, -, hn⟩ := List.mem_map.mp hp
    have hlt := local_lt_graphBase (g := G) he
    rw [← hn] at hlt
    have : graphBase locals G + n < graphBase locals G := hlt
    omega
  rw [AList.lookup_append, lookup_map_const]
  simp only [hn, ↓reduceIte]
  rw [lookup_map_const]
  simp only [hp, ↓reduceIte]

theorem erase_metaView_layoutsMatch {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    LayoutsMatch language.layout ((erase (language := language) certificate ir).regView (language := language)).metaView := by
  have hS := (erase_metaView_tablesWF (certificate := certificate) formed).2.2.1
  obtain ⟨i1, i2, -⟩ := erase_layouts_formed (certificate := certificate) formed.1
  refine ⟨?_, ?_⟩
  · intro fn L g hmem place ty hpl
    obtain ⟨locals, G, hm, rfl, rfl⟩ := (mem_metaView_functions _ _ _ _).mp hmem
    have hstor := (mem_metaView_storage (erase (language := language) certificate ir) fn _).mpr ⟨locals, G, hm, rfl⟩
    refine ⟨_, AList.lookup_of_mem hS hstor, ?_⟩
    rcases List.mem_append.mp hpl with hk | hr
    · right
      refine ⟨storageClasses_local locals G (List.mem_map_of_mem (f := Prod.fst) hk), ?_⟩
      obtain ⟨fnLayouts, layout, l1, l2, l3, -⟩ := i1 (fn, locals, normalizeSSAGraph G)
        (by simp only [RegisterIR.normalize, AList.map]; exact List.mem_map_of_mem (f := fun e => (e.1, e.2.1, normalizeSSAGraph e.2.2)) hm)
        (place, ty) hk
      exact ⟨fnLayouts, layout, l1, l2, l3⟩
    · left
      exact storageClasses_register locals G (List.mem_map_of_mem (f := Prod.fst) hr)
  · intro fn slots place desc hmem hslot
    obtain ⟨-, locals, graph, hlook, hsl⟩ := i2 (fn, slots) hmem
    rw [erase_normalize_function_lookup] at hlook
    cases hl : AList.lookup ir.functions fn with
    | none => rw [hl] at hlook; cases hlook
    | some row =>
      rw [hl] at hlook
      simp only [Option.map_some, Option.some.injEq, Prod.mk.injEq] at hlook
      obtain ⟨rfl, rfl⟩ := hlook
      obtain ⟨locals0, G0⟩ := row
      obtain ⟨ty, hty, hlay, -⟩ := hsl (place, desc) hslot
      let kept := locals0.filter (fun entry => !(erasedRoots certificate fn).contains entry.1)
      let G := { G0 with blocks := G0.blocks.map (eraseBlock (language := language) certificate fn) }
      have hm : (fn, kept, G) ∈ (erase (language := language) certificate ir).functions :=
        (mem_erase_functions _ _ _ _ _).mpr ⟨locals0, G0, AList.lookup_mem hl, rfl, rfl⟩
      have hpk : (place, ty) ∈ kept := AList.lookup_mem hty
      refine ⟨kept ++ registerDecls (graphBase kept G) G, metaGraphAt (language := language) (graphBase kept G) G, ty, _,
        (mem_metaView_functions _ _ _ _).mpr ⟨kept, G, hm, rfl, rfl⟩, List.mem_append_left _ hpk,
        AList.lookup_of_mem hS ((mem_metaView_storage _ fn _).mpr ⟨kept, G, hm, rfl⟩),
        storageClasses_local kept G (List.mem_map_of_mem (f := Prod.fst) hpk), hlay⟩

/-- Erase preserves the formation of the register view's metadata. -/
theorem erase_metaView_viewWF {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) :
    ((erase (language := language) certificate ir).regView (language := language)).metaView.ViewWF
      (language := language) :=
  ⟨erase_metaView_tablesWF (certificate := certificate) formed, erase_metaView_entry_mem formed, erase_metaView_origins_bind formed, erase_metaView_layoutsWF formed, erase_metaView_declarationsWF formed, erase_metaView_mutableLocalsWF formed, erase_metaView_layoutsMatch formed, erase_metaView_tablesFormed formed, erase_metaView_opSignaturesWF⟩

theorem opBodyOk_decodeRegOp (left right : RegView lang profile)
    (declarations : left.metaView.declarations = right.metaView.declarations)
    (signatures : left.metaView.signatures = right.metaView.signatures)
    (leftBase rightBase : Nat) (op : SSAOp lang) :
    left.opBodyOk (language := language) (decodeRegOp leftBase op) =
      right.opBodyOk (language := language) (decodeRegOp rightBase op) := by
  cases op with
  | located o inst =>
    cases inst <;>
      simp [decodeRegOp, decodeInst, RegView.opBodyOk, MemoryInst.opSignatureOk, declarations,
        signatures, BIR.operand, List.map_map, Function.comp_def]
    all_goals
      congr 1
      split <;> simp [List.map_map, Function.comp_def, BIR.operand, Option.map_map]
  | synthetic site inst =>
    cases inst <;>
      simp [decodeRegOp, RegView.opBodyOk, BIR.operand, List.map_map, Function.comp_def]

/-- Erase keeps decoded bodies formed. -/
theorem erase_bodiesFormed (certificate : List ZSTComponent) (ir : SSA lang profile)
    (formed : (ir.regView (language := language)).BodiesFormed (language := language)) :
    ((erase (language := language) certificate ir).regView (language := language)).BodiesFormed
      (language := language) := by
  unfold RegView.BodiesFormed at formed ⊢
  intro fn hfn block hblock op hop
  simp only [SSA.regView, registerView, erase, List.map_map, List.mem_map, Function.comp_def] at hfn
  obtain ⟨a, ha, rfl⟩ := hfn
  simp only [Array.toList_map, List.map_map, List.mem_map, Function.comp_def] at hblock
  obtain ⟨b0, hb0, rfl⟩ := hblock
  simp only [List.mem_map] at hop
  obtain ⟨op0, hop0, rfl⟩ := hop
  have hop0' : op0 ∈ b0.body := (List.mem_filter.mp hop0).1
  have hf := formed (a.1, a.2.2.blocks.toList.map fun b =>
      (b.id, b.body.map (decodeRegOp (graphBase a.2.1 a.2.2))))
    (by
      simp only [SSA.regView, registerView, List.map_map, List.mem_map, Function.comp_def]
      exact ⟨a, ha, rfl⟩)
    (b0.id, b0.body.map (decodeRegOp (graphBase a.2.1 a.2.2)))
    (List.mem_map.mpr ⟨b0, hb0, rfl⟩)
    (decodeRegOp (graphBase a.2.1 a.2.2) op0)
    (List.mem_map.mpr ⟨op0, hop0', rfl⟩)
  obtain ⟨hok, hbind⟩ := hf
  refine ⟨?_, ?_⟩
  · rw [opBodyOk_decodeRegOp ((erase (language := language) certificate ir).regView (language := language)) (ir.regView (language := language)) rfl rfl _ (graphBase a.2.1 a.2.2) op0]
    exact hok
  · cases op0 with
    | located o i => exact hbind
    | synthetic site i => cases i <;> trivial

theorem regView_bodyKeysMatch (ir : SSA lang profile) :
    (ir.regView (language := language)).BodyKeysMatch := by
  simp [RegView.BodyKeysMatch, SSA.regView, registerView, List.map_map, Function.comp_def, Array.toList_map]

/-- **The projection is well formed.** Projecting a well-formed SSA carrier along a valid
certificate yields a well-formed carrier. -/
theorem erase_wf {certificate : List ZSTComponent} {ir : SSA lang profile}
    (formed : SSA.WF (language := language) ir) (valid : ZSTValid language ir certificate) :
    SSA.WF (language := language) (erase (language := language) certificate ir) :=
  ⟨erase_registerFormation formed.1 valid, erase_metaView_viewWF formed, erase_bodiesFormed certificate ir formed.2.2.1, regView_bodyKeysMatch _⟩

end Concrete.SSA.ZSTErasure
