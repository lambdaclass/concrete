import Concrete.Interfaces.Pipeline
import Concrete.Interfaces.Contracts
import Concrete.Interfaces.Formation

/-!
# Production SSA-to-BIR formation

Lowers any well-formed `SSA` program into `BIR` by:
1. enforcing the resolved profile's BIR frame-slot ceiling (`profile.maxBIRSlots`),
   returning the exact registered `ResourceRefusal` on `BIR.frameSlots` rev 1 when
   `profile.maxBIRSlots < ssa.frameSlots`;
2. deterministically allocating sequential `TrapIndex` slots in `BIR.sites` for every
   `.trap kind origin` terminator across all functions and blocks in stored order;
3. preserving zero-slot loops (including at `profile.maxBIRSlots = 0`), all block
   parameters, instructions, layouts, declarations, origins, and `mutableLocals`.

All theorems are constructive (no `Classical.choice`, no `sorry`) and validate
`(registry passes).buildBIR` universally over the frozen `SSA.WF` domain for every
slice and profile.
-/

namespace Concrete.BIR.Build

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- Registered resource refusal emitted when `profile.maxBIRSlots < ssa.frameSlots`. -/
def frameSlotRefusal (measured limit : Nat) : ResourceRefusal :=
  ⟨⟨``Concrete.Interfaces.BIR.frameSlots, 1⟩, measured, limit⟩

/-- Rule identifier cited if an off-domain SSA graph with an `.invalid` terminator
is passed directly to `build`. Unreachable on any `SSA.WF` input. -/
def invalidTerminatorRule : RuleId :=
  ⟨``Terminator.invalid, 1⟩

private def allocateTerminator {Arg Cond : Type}
    (ending : Terminator Arg Cond) (sites : TrapTable) :
    Except StageFailure (BIRTerm Arg Cond × TrapTable) :=
  match ending with
  | .jump edge => .ok (.jump edge, sites)
  | .branch test yes no => .ok (.branch test yes no, sites)
  | .ret value => .ok (.ret value, sites)
  | .trap kind origin => .ok (.trap ⟨sites.size⟩, sites.push ⟨kind, origin⟩)
  | .invalid => .error (.invalidInput invalidTerminatorRule)

/-- Tail-recursive block lowering accumulating lowered BIR blocks and trap sites. -/
private def lowerBlockArrayAux {Param Op SrcTerm DstTerm : Type}
    (lower : SrcTerm → TrapTable → Except StageFailure (DstTerm × TrapTable))
    (blocks : List (Block Param Op SrcTerm)) (acc : Array (Block Param Op DstTerm))
    (sites : TrapTable) : Except StageFailure (Array (Block Param Op DstTerm) × TrapTable) :=
  match blocks with
  | [] => .ok (acc, sites)
  | block :: rest =>
    match lower block.ending sites with
    | .error e => .error e
    | .ok (ending, sites') =>
      lowerBlockArrayAux lower rest
        (acc.push ⟨block.id, block.params, block.body, ending, block.boundaryOrigins⟩) sites'

/-- Lower all blocks of an SSA CFG in stored order. -/
private def lowerBlockArray {Param Op SrcTerm DstTerm : Type}
    (lower : SrcTerm → TrapTable → Except StageFailure (DstTerm × TrapTable))
    (blocks : Array (Block Param Op SrcTerm)) (sites : TrapTable) :
    Except StageFailure (Array (Block Param Op DstTerm) × TrapTable) :=
  lowerBlockArrayAux lower blocks.toList #[] sites

/-- Tail-recursive function-table lowering threading the global BIR trap table. -/
private def lowerFunctionTableAux {Locals Param Op SrcTerm DstTerm : Type}
    (lower : SrcTerm → TrapTable → Except StageFailure (DstTerm × TrapTable))
    (fns : AList FnId (Locals × CFG Param Op SrcTerm))
    (revAcc : AList FnId (Locals × CFG Param Op DstTerm)) (sites : TrapTable) :
    Except StageFailure (AList FnId (Locals × CFG Param Op DstTerm) × TrapTable) :=
  match fns with
  | [] => .ok (revAcc.reverse, sites)
  | (fn, locals, graph) :: rest =>
    match lowerBlockArray lower graph.blocks sites with
    | .error e => .error e
    | .ok (blocks', sites') =>
      lowerFunctionTableAux lower rest ((fn, locals, ⟨graph.entry, blocks'⟩) :: revAcc) sites'

/-- Lower an entire SSA function table to BIR graphs plus the allocated trap table. -/
private def lowerFunctionTable {Locals Param Op SrcTerm DstTerm : Type}
    (lower : SrcTerm → TrapTable → Except StageFailure (DstTerm × TrapTable))
    (fns : AList FnId (Locals × CFG Param Op SrcTerm)) (sites : TrapTable) :
    Except StageFailure (AList FnId (Locals × CFG Param Op DstTerm) × TrapTable) :=
  lowerFunctionTableAux lower fns [] sites

/-- Form BIR over the shared register carrier, preserving bodies and allocating trap slots
in function and block order. -/
def build {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (ssa : SSA lang profile) : Except StageFailure (BIR lang profile) := do
  if profile.maxBIRSlots < ssa.frameSlots then
    throw (.resource (frameSlotRefusal ssa.frameSlots profile.maxBIRSlots))
  let (functions, sites) ← lowerFunctionTable allocateTerminator ssa.functions #[]
  return { project := ssa.project
           entry := ssa.entry
           signatures := ssa.signatures
           functions
           layouts := ssa.layouts
           sites
           mutableLocals := ssa.mutableLocals
           declarations := ssa.declarations }

/-! ### Structural specification and relational invariants -/

private inductive ListRel {α β : Type} (R : α → β → Prop) : List α → List β → Prop where
  | nil : ListRel R [] []
  | cons {a : α} {b : β} {as : List α} {bs : List β} :
      R a b → ListRel R as bs → ListRel R (a :: as) (b :: bs)

private theorem listRel_imp {α β : Type} {R S : α → β → Prop}
    (hImp : ∀ a b, R a b → S a b) {xs : List α} {ys : List β}
    (h : ListRel R xs ys) : ListRel S xs ys := by
  induction h with
  | nil => exact .nil
  | cons hab _ ih => exact .cons (hImp _ _ hab) ih

private theorem listRel_map_eq {α β γ : Type} {R : α → β → Prop}
    {xs : List α} {ys : List β} (h : ListRel R xs ys)
    {f : α → γ} {g : β → γ} (heq : ∀ a b, R a b → f a = g b) :
    xs.map f = ys.map g := by
  induction h with
  | nil => rfl
  | cons hab _ ih =>
    simp only [List.map_cons, heq _ _ hab, ih]

private theorem listRel_flatMap_eq {α β γ : Type} {R : α → β → Prop}
    {xs : List α} {ys : List β} (h : ListRel R xs ys)
    {f : α → List γ} {g : β → List γ} (heq : ∀ a b, R a b → f a = g b) :
    xs.flatMap f = ys.flatMap g := by
  induction h with
  | nil => rfl
  | cons hab _ ih =>
    simp only [List.flatMap_cons, heq _ _ hab, ih]

private theorem listRel_foldl_eq {α β σ : Type} {R : α → β → Prop}
    {xs : List α} {ys : List β} (h : ListRel R xs ys)
    {f : σ → α → σ} {g : σ → β → σ} (heq : ∀ s a b, R a b → f s a = g s b)
    (init : σ) :
    xs.foldl f init = ys.foldl g init := by
  induction h generalizing init with
  | nil => rfl
  | cons hab _ ih =>
    simp only [List.foldl_cons, heq init _ _ hab]
    exact ih (g init _)

private theorem listRel_exists_left {α β : Type} {R : α → β → Prop}
    {xs : List α} {ys : List β} (h : ListRel R xs ys) {y : β} (hy : y ∈ ys) :
    ∃ x ∈ xs, R x y := by
  induction h with
  | nil => cases hy
  | cons hab _ ih =>
    cases hy with
    | head => exact ⟨_, List.mem_cons_self, hab⟩
    | tail _ htail =>
      obtain ⟨x, hx, hxy⟩ := ih htail
      exact ⟨x, List.mem_cons_of_mem _ hx, hxy⟩

private theorem listRel_exists_right {α β : Type} {R : α → β → Prop}
    {xs : List α} {ys : List β} (h : ListRel R xs ys) {x : α} (hx : x ∈ xs) :
    ∃ y ∈ ys, R x y := by
  induction h with
  | nil => cases hx
  | cons hab _ ih =>
    cases hx with
    | head => exact ⟨_, List.mem_cons_self, hab⟩
    | tail _ htail =>
      obtain ⟨y, hy, hxy⟩ := ih htail
      exact ⟨y, List.mem_cons_of_mem _ hy, hxy⟩

private theorem lt_size_of_getElem?_eq_some {α : Type} {xs : Array α} {i : Nat} {x : α}
    (h : xs[i]? = some x) : i < xs.size := by
  by_cases hlt : i < xs.size
  · exact hlt
  · rw [Array.getElem?_eq_none (Nat.le_of_not_lt hlt)] at h
    cases h

private def SiteExtends (oldSites newSites : TrapTable) : Prop :=
  ∀ (i : Nat) (entry : TrapEntry), oldSites[i]? = some entry → newSites[i]? = some entry

private theorem siteExtends_refl (sites : TrapTable) : SiteExtends sites sites :=
  fun _ _ h => h

private theorem siteExtends_trans {s₁ s₂ s₃ : TrapTable}
    (h₁ : SiteExtends s₁ s₂) (h₂ : SiteExtends s₂ s₃) : SiteExtends s₁ s₃ :=
  fun i e h => h₂ i e (h₁ i e h)

private theorem siteExtends_push (sites : TrapTable) (entry : TrapEntry) :
    SiteExtends sites (sites.push entry) := by
  intro i e hi
  have hlt := lt_size_of_getElem?_eq_some hi
  rw [Array.getElem?_push_lt hlt, ← Array.getElem?_eq_getElem hlt]
  exact hi

private def restoreTerm {Arg Cond : Type} (sites : TrapTable) :
    BIRTerm Arg Cond → Terminator Arg Cond
  | .jump edge => .jump edge
  | .branch test yes no => .branch test yes no
  | .ret value => .ret value
  | .trap slot =>
    match sites[slot.index]? with
    | some entry => .trap entry.kind entry.origin
    | none => .invalid

private def restoreBlock {Param Op Arg Cond : Type} (sites : TrapTable)
    (block : Block Param Op (BIRTerm Arg Cond)) : Block Param Op (Terminator Arg Cond) :=
  ⟨block.id, block.params, block.body, restoreTerm sites block.ending, block.boundaryOrigins⟩

private def restoreGraph {Param Op Arg Cond : Type} (sites : TrapTable)
    (graph : CFG Param Op (BIRTerm Arg Cond)) : CFG Param Op (Terminator Arg Cond) :=
  ⟨graph.entry, graph.blocks.map (restoreBlock sites)⟩

private theorem restoreTerm_mono {Arg Cond : Type} {sites more : TrapTable}
    (extension : SiteExtends sites more) (term : BIRTerm Arg Cond)
    (valid : restoreTerm sites term ≠ .invalid) :
    restoreTerm more term = restoreTerm sites term := by
  cases term with
  | trap slot =>
    simp only [restoreTerm] at valid ⊢
    cases found : sites[slot.index]? with
    | none => exact (valid (by rw [found])).elim
    | some entry => rw [extension _ _ found]
  | _ => rfl

private theorem allocateTerminator_restores {Arg Cond : Type}
    {term : Terminator Arg Cond} {sites more : TrapTable} {lowered : BIRTerm Arg Cond}
    (allocated : allocateTerminator term sites = .ok (lowered, more)) :
    SiteExtends sites more ∧ restoreTerm more lowered = term ∧ term ≠ .invalid := by
  cases term <;> simp only [allocateTerminator, Except.ok.injEq, Prod.mk.injEq] at allocated
  case jump | branch | ret =>
    rcases allocated with ⟨rfl, rfl⟩
    exact ⟨siteExtends_refl _, rfl, fun h => by cases h⟩
  case trap =>
    rcases allocated with ⟨rfl, rfl⟩
    exact ⟨siteExtends_push _ _, by simp [restoreTerm], fun h => by cases h⟩
  case invalid => cases allocated

private theorem lowerBlockArray_restores {Param Op Arg Cond : Type}
    {blocks : List (Block Param Op (Terminator Arg Cond))}
    {acc out : Array (Block Param Op (BIRTerm Arg Cond))} {sites more : TrapTable}
    (ready : ∀ block ∈ acc.toList, restoreTerm sites block.ending ≠ .invalid)
    (allocated : lowerBlockArrayAux allocateTerminator blocks acc sites = .ok (out, more)) :
    SiteExtends sites more ∧
      out.toList.map (restoreBlock more) = acc.toList.map (restoreBlock sites) ++ blocks ∧
      ∀ block ∈ out.toList, restoreTerm more block.ending ≠ .invalid := by
  induction blocks generalizing acc out sites more with
  | nil =>
    simp only [lowerBlockArrayAux, Except.ok.injEq, Prod.mk.injEq] at allocated
    rcases allocated with ⟨rfl, rfl⟩
    exact ⟨siteExtends_refl _, by simp, ready⟩
  | cons block rest ih =>
    unfold lowerBlockArrayAux at allocated
    cases hTerm : allocateTerminator block.ending sites with
    | error failure => rw [hTerm] at allocated; cases allocated
    | ok result =>
      obtain ⟨ending, sites'⟩ := result
      rw [hTerm] at allocated
      obtain ⟨extension, restores, valid⟩ := allocateTerminator_restores hTerm
      let lower := (⟨block.id, block.params, block.body, ending, block.boundaryOrigins⟩ :
        Block Param Op (BIRTerm Arg Cond))
      have ready' : ∀ b ∈ (acc.push lower).toList, restoreTerm sites' b.ending ≠ .invalid := by
        intro b hb
        rw [Array.toList_push, List.mem_append, List.mem_singleton] at hb
        rcases hb with old | rfl
        · rw [restoreTerm_mono extension _ (ready _ old)]
          exact ready _ old
        · exact restores ▸ valid
      obtain ⟨extension', result, valid'⟩ := ih ready' allocated
      refine ⟨siteExtends_trans extension extension', result.trans ?_, valid'⟩
      rw [Array.toList_push, List.map_append, List.map_cons, List.map_nil, List.append_assoc,
        List.singleton_append]
      have accEq : acc.toList.map (restoreBlock sites') = acc.toList.map (restoreBlock sites) :=
        List.map_congr_left fun b hb => by
          simp only [restoreBlock, restoreTerm_mono extension _ (ready _ hb)]
      have lowerEq : restoreBlock sites' lower = block := by
        cases block
        simp only [restoreBlock, lower] at restores ⊢
        rw [restores]
      rw [accEq, lowerEq]

private def restoreEntry {Locals Param Op Arg Cond : Type} (sites : TrapTable)
    (entry : FnId × Locals × CFG Param Op (BIRTerm Arg Cond)) :
    FnId × Locals × CFG Param Op (Terminator Arg Cond) :=
  (entry.1, entry.2.1, restoreGraph sites entry.2.2)

private theorem restoreEntry_mono {Locals Param Op Arg Cond : Type} {sites more : TrapTable}
    (extension : SiteExtends sites more) (entry : FnId × Locals × CFG Param Op (BIRTerm Arg Cond))
    (ready : ∀ block ∈ entry.2.2.blocks.toList, restoreTerm sites block.ending ≠ .invalid) :
    restoreEntry more entry = restoreEntry sites entry := by
  have same : entry.2.2.blocks.toList.map (restoreBlock more) =
      entry.2.2.blocks.toList.map (restoreBlock sites) :=
    List.map_congr_left fun block member => by
      simp only [restoreBlock, restoreTerm_mono extension _ (ready _ member)]
  have arrays := congrArg List.toArray same
  rw [← Array.toList_map, ← Array.toList_map, Array.toArray_toList, Array.toArray_toList] at arrays
  simp only [restoreEntry, restoreGraph, arrays]

private theorem lowerFunctionTable_restores {Locals Param Op Arg Cond : Type}
    {fns : AList FnId (Locals × CFG Param Op (Terminator Arg Cond))}
    {revAcc out : AList FnId (Locals × CFG Param Op (BIRTerm Arg Cond))}
    {sites more : TrapTable}
    (ready : ∀ entry ∈ revAcc, ∀ block ∈ entry.2.2.blocks.toList,
      restoreTerm sites block.ending ≠ .invalid)
    (allocated : lowerFunctionTableAux allocateTerminator fns revAcc sites = .ok (out, more)) :
    SiteExtends sites more ∧
      List.map (restoreEntry more) out = List.map (restoreEntry sites) revAcc.reverse ++ fns ∧
      ∀ entry ∈ out, ∀ block ∈ entry.2.2.blocks.toList, restoreTerm more block.ending ≠ .invalid := by
  induction fns generalizing revAcc out sites more with
  | nil =>
    simp only [lowerFunctionTableAux, Except.ok.injEq, Prod.mk.injEq] at allocated
    rcases allocated with ⟨rfl, rfl⟩
    exact ⟨siteExtends_refl _, by simp, fun entry member => ready entry (List.mem_reverse.mp member)⟩
  | cons entry rest ih =>
    obtain ⟨fn, locals, graph⟩ := entry
    unfold lowerFunctionTableAux at allocated
    cases hBlocks : lowerBlockArray allocateTerminator graph.blocks sites with
    | error failure => rw [hBlocks] at allocated; cases allocated
    | ok result =>
      obtain ⟨blocks, sites'⟩ := result
      rw [hBlocks] at allocated
      obtain ⟨extension, blockRestore, blockReady⟩ :=
        lowerBlockArray_restores (acc := #[]) (fun _ member => by cases member) hBlocks
      let entry' : FnId × Locals × CFG Param Op (BIRTerm Arg Cond) :=
        (fn, locals, ⟨graph.entry, blocks⟩)
      have ready' : ∀ e ∈ entry' :: revAcc, ∀ b ∈ e.2.2.blocks.toList,
          restoreTerm sites' b.ending ≠ .invalid := by
        intro e member b blockMember
        rcases List.mem_cons.mp member with rfl | tail
        · exact blockReady b blockMember
        · rw [restoreTerm_mono extension _ (ready e tail b blockMember)]
          exact ready e tail b blockMember
      obtain ⟨extension', restored, allReady⟩ := ih ready' allocated
      refine ⟨siteExtends_trans extension extension', restored.trans ?_, allReady⟩
      rw [List.reverse_cons, List.map_append, List.append_assoc, List.map_cons, List.map_nil,
        List.singleton_append]
      have accEq : List.map (restoreEntry sites') revAcc.reverse =
          List.map (restoreEntry sites) revAcc.reverse :=
        List.map_congr_left fun e member =>
          restoreEntry_mono extension e (ready _ (List.mem_reverse.mp member))
      have entryEq : restoreEntry sites' entry' = (fn, locals, graph) := by
        have arrays := congrArg List.toArray blockRestore
        simp only [List.map_nil, List.nil_append] at arrays
        rw [← Array.toList_map, Array.toArray_toList, Array.toArray_toList] at arrays
        cases graph
        simp only [entry', restoreEntry, restoreGraph] at arrays ⊢
        rw [arrays]
      rw [accEq, entryEq]

/-- A successful final-carrier build copies the graph exactly when its trap slots
are interpreted through the allocated table. Every allocated slot in the graph resolves. -/
private theorem build_restores {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    List.map (restoreEntry bir.sites) bir.functions = ssa.functions ∧
      ∀ entry ∈ bir.functions, ∀ block ∈ entry.2.2.blocks.toList,
        restoreTerm bir.sites block.ending ≠ .invalid := by
  unfold build at ok
  split at ok
  · cases ok
  · cases found : lowerFunctionTable allocateTerminator ssa.functions #[] with
    | error failure => simp [found, bind, Except.bind] at ok
    | ok result =>
      obtain ⟨functions, sites⟩ := result
      simp only [found, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst bir
      have h := lowerFunctionTable_restores (revAcc := []) (fun _ member => by cases member) found
      exact h.2

private def restoreSSA {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) : SSA lang profile :=
  ⟨bir.project, bir.entry, bir.signatures, List.map (restoreEntry bir.sites) bir.functions,
    bir.layouts, bir.mutableLocals, bir.declarations⟩

private theorem build_restoreSSA_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    restoreSSA bir = ssa := by
  have functions := (build_restores ok).1
  unfold build at ok
  split at ok
  · cases ok
  · cases found : lowerFunctionTable allocateTerminator ssa.functions #[] with
    | error failure => simp [found, bind, Except.bind] at ok
    | ok result =>
      obtain ⟨output, sites⟩ := result
      simp only [found, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst bir
      cases ssa
      simp only [restoreSSA] at functions ⊢
      rw [functions]

/-- Every function and block of the built program is one of the source's, with the same
parameters and body. The ending is the source's, up to the trap slot. -/
theorem build_blocks {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    ∀ entry ∈ bir.functions, ∃ graph, (entry.1, entry.2.1, graph) ∈ ssa.functions ∧
      ∀ block ∈ entry.2.2.blocks.toList, ∃ source ∈ graph.blocks.toList,
        source.params = block.params ∧ source.body = block.body ∧
        match block.ending with
        | .jump edge => source.ending = .jump edge
        | .branch test yes no => source.ending = .branch test yes no
        | .ret value => source.ending = .ret value
        | .trap _ => True := by
  intro entry member
  refine ⟨restoreGraph bir.sites entry.2.2,
    (build_restores ok).1 ▸ List.mem_map_of_mem (f := restoreEntry bir.sites) member,
    fun block inBlocks => ⟨restoreBlock bir.sites block, ?_, rfl, rfl, ?_⟩⟩
  · simp only [restoreGraph, Array.toList_map]
    exact List.mem_map_of_mem inBlocks
  · simp only [restoreBlock]
    cases block.ending <;> first | rfl | trivial

theorem build_signatures {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    bir.signatures = ssa.signatures :=
  congrArg SSA.signatures (build_restoreSSA_eq ok)

theorem build_trapSlotsWF {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    bir.TrapSlotsWF := by
  intro entry member block blockMember slot trap
  have valid := (build_restores ok).2 _ member _ blockMember
  rw [trap] at valid
  cases found : bir.sites[slot.index]? with
  | none => exact (valid (by simp [restoreTerm, found])).elim
  | some site => exact ⟨site, rfl⟩

private theorem graphBase_restore {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    (sites : TrapTable) (locals : LocalTypes language.operands.Ty) (graph : BIRGraph lang) :
    graphBase locals (restoreGraph sites graph) = graphBase locals graph := by
  simp only [graphBase, restoreGraph, Array.toList_map, List.flatMap_map, restoreBlock]

private theorem graphDefs_restore {Ty : Type} {lang : LoweringLanguage Ty}
    (sites : TrapTable) (graph : BIRGraph lang) :
    graphDefs (restoreGraph sites graph) = graphDefs graph := by
  simp only [graphDefs, restoreGraph, Array.toList_map, List.flatMap_map, restoreBlock, blockDefs]
  rfl

private theorem restoreGraph_entry {Param Op Arg Cond : Type} (sites : TrapTable)
    (graph : CFG Param Op (BIRTerm Arg Cond)) : (restoreGraph sites graph).entry = graph.entry := rfl

private theorem restoreGraph_blocks {Param Op Arg Cond : Type} (sites : TrapTable)
    (graph : CFG Param Op (BIRTerm Arg Cond)) :
    (restoreGraph sites graph).blocks = graph.blocks.map (restoreBlock sites) := rfl

private def lowerRestoredTerm {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    (base : Nat) :
    Terminator (Sigma (SSARead _ lang.literal)) (SSARead _ lang.literal lang.bool) → MemoryTerm lang
  | .jump edge => .jump (lowerEdge base edge)
  | .branch test yes no => .branch (BIR.registerRead base test) (lowerEdge base yes) (lowerEdge base no)
  | .ret value => .ret (value.map (BIR.operand base))
  | .trap kind origin => .trap kind origin
  | .invalid => .invalid

private theorem regView_restoreSSA_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} (bir : BIR lang profile) :
    ((restoreSSA bir).regView (language := language)) = (bir.regView (language := language)) := by
  change registerView bir.project bir.entry bir.signatures
    (List.map (restoreEntry bir.sites) bir.functions) bir.layouts bir.mutableLocals bir.declarations
    (lowerRestoredTerm (language := language)) = _
  unfold BIR.regView registerView
  simp only [List.map_map, Function.comp_def, restoreEntry, graphBase_restore, registerDecls,
    graphDefs_restore, restoreGraph_entry, restoreGraph_blocks, restoreBlock,
    Array.toList_map, Array.map_map, List.foldl_map]
  have termEq (base : Nat)
      (term : BIRTerm (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool)) :
      lowerRestoredTerm base (restoreTerm bir.sites term) =
      match term with
      | .jump edge => .jump (lowerEdge base edge)
      | .branch test yes no => .branch (BIR.registerRead base test) (lowerEdge base yes) (lowerEdge base no)
      | .ret value => .ret (value.map (BIR.operand base))
      | .trap slot => match bir.sites[slot.index]? with
        | some entry => .trap entry.kind entry.origin
        | none => .invalid := by
    cases term with
    | trap slot =>
      simp only [restoreTerm]
      cases bir.sites[slot.index]? <;> rfl
    | _ => rfl
  simp only [termEq]
  rfl

/-- Allocating BIR trap slots leaves the register view, including the decoded bodies,
identical to the source SSA view. -/
theorem build_regView_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    (ssa.regView (language := language)) = (bir.regView (language := language)) :=
  build_restoreSSA_eq ok ▸ regView_restoreSSA_eq bir

theorem build_preservesProgram {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    BIR.PreservesProgram (language := language) ssa bir :=
  BIR.refinesOfViewEq (build_regView_eq ok)

private theorem build_trapsMatch {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    bir.TrapsMatch ssa := by
  intro fn fnFound block blockFound kind origin trapped
  rw [← (build_restores ok).1] at fnFound
  obtain ⟨after, afterFound, rfl⟩ := List.mem_map.mp fnFound
  change block ∈ ((restoreGraph bir.sites after.2.2).blocks).toList at blockFound
  rw [restoreGraph_blocks, Array.toList_map] at blockFound
  obtain ⟨next, nextFound, rfl⟩ := List.mem_map.mp blockFound
  refine ⟨after, afterFound, rfl, next, nextFound, rfl, ?_⟩
  change restoreTerm bir.sites next.ending = .trap kind origin at trapped
  cases ending : next.ending <;> simp only [ending, restoreTerm] at trapped
  case jump | branch | ret => cases trapped
  case trap slot =>
    cases found : bir.sites[slot.index]? with
    | none => simp [found] at trapped
    | some site =>
      have equal : Terminator.trap (Arg := Sigma (SSARead Ty lang.literal))
          (Cond := SSARead Ty lang.literal lang.bool) site.kind site.origin = .trap kind origin := by
        simpa only [found] using trapped
      cases equal
      exact ⟨slot, rfl, site, found, rfl, rfl⟩

private theorem restoredTerm_origins {Arg Cond : Type} (sites : TrapTable)
    (term : BIRTerm Arg Cond) :
    (restoreTerm sites term).origins =
      match term with
      | .trap slot => (sites[slot.index]?.map TrapEntry.origin).toList
      | _ => [] := by
  cases term with
  | trap slot =>
    simp only [restoreTerm]
    cases sites[slot.index]? <;> rfl
  | _ => rfl

private theorem build_origins_eq_register {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    ssa.origins = bir.origins := by
  delta SSA.origins BIR.origins
  rw [← (build_restores ok).1]
  conv =>
    lhs
    simp only [List.flatMap_map, restoreEntry, CFG.registerOrigins, restoreGraph_blocks,
      Array.toList_map, restoreBlock, restoredTerm_origins]
  delta CFG.registerOrigins
  congr 1
  funext entry
  congr 1
  funext block
  cases block.ending <;> rfl

private theorem build_frameSlots_eq_register {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    ssa.frameSlots = bir.frameSlots := by
  unfold SSA.frameSlots BIR.frameSlots
  rw [← (build_restores ok).1]
  change (List.map (restoreEntry bir.sites) bir.functions).foldl _ 0 =
    bir.functions.foldl _ 0
  simp only [List.foldl_map, restoreEntry, restoreGraph_blocks, Array.foldl_map, restoreBlock]

theorem build_buildsBIR {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    BuildsBIR (language := language) ssa bir := by
  have restored := build_restoreSSA_eq ok
  have project : bir.project = ssa.project := congrArg SSA.project restored
  have entry : bir.entry = ssa.entry := congrArg SSA.entry restored
  have declarations : bir.declarations = ssa.declarations := congrArg SSA.declarations restored
  have view := build_regView_eq (language := language) ok
  have within : ssa.frameSlots ≤ profile.maxBIRSlots := by
    unfold build at ok
    split at ok
    · cases ok
    next outside => exact Nat.le_of_not_gt outside
  refine ⟨project, build_trapSlotsWF ok, build_trapsMatch ok, ?_, ?_, ?_,
    BIR.refinesOfViewEq view⟩
  · rw [build_origins_eq_register ok]
    exact ⟨fun _ h => h, fun _ h => h⟩
  · exact build_frameSlots_eq_register ok ▸ within
  · exact ⟨entry, declarations⟩

/-- The registered builder re-encodes the entry graph exactly: the decoded entry graph and
entry bodies agree. This shape fact is internal to the builder's proof; the sealed
`BIR.EntryMatches` states only the entry and declarations. -/
theorem build_entryGraph_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    (ssa.regView (language := language)).metaView.graphAt ssa.entry =
      (bir.regView (language := language)).metaView.graphAt bir.entry ∧
    AList.lookup (ssa.regView (language := language)).bodies ssa.entry =
      AList.lookup (bir.regView (language := language)).bodies bir.entry := by
  have view := build_regView_eq (language := language) ok
  have entry : bir.entry = ssa.entry := congrArg SSA.entry (build_restoreSSA_eq ok)
  exact ⟨by rw [view, entry], by rw [view, entry]⟩

private theorem restoreTerm_normalizes {Ty : Type} {lang : LoweringLanguage Ty} (sites : TrapTable)
    (term : BIRTerm (Sigma (SSARead Ty lang.literal)) (SSARead Ty lang.literal lang.bool)) :
    RegTerminator.ofSSA (restoreTerm sites term) = RegTerminator.ofBIR sites.size term := by
  cases term with
  | trap slot =>
    delta RegTerminator.ofBIR
    simp only [restoreTerm]
    by_cases within : slot.index < sites.size
    · rw [Array.getElem?_eq_getElem within, ite_eq_left within]
      rfl
    · rw [Array.getElem?_eq_none (Nat.le_of_not_lt within), ite_eq_right within]
      rfl
  | _ => rfl

private theorem normalize_restoreSSA_eq {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    (bir : BIR lang profile) :
    (RegisterIR.ssa (restoreSSA bir)).normalize = (RegisterIR.bir bir).normalize := by
  have functions :
      (RegisterIR.ssa (restoreSSA bir)).normalize.functions = (RegisterIR.bir bir).normalize.functions := by
    unfold RegisterIR.normalize
    dsimp only [restoreSSA]
    unfold AList.map
    simp only [List.map_map, Function.comp_def, restoreEntry]
    apply List.map_congr_left
    intro entry _
    congr 2
    unfold normalizeSSAGraph
    simp only [restoreGraph_entry, restoreGraph_blocks, Array.toList_map, List.map_map,
      Function.comp_def, restoreBlock, restoreTerm_normalizes]
  let target := (RegisterIR.bir bir).normalize
  change { target with functions := (RegisterIR.ssa (restoreSSA bir)).normalize.functions } = target
  rw [functions]

theorem build_registerFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir)
    (formed : ssa.RegisterFormation (language := language)) :
    bir.RegisterFormation (language := language) := by
  change (RegisterIR.ssa ssa).normalize.Formed language at formed
  change (RegisterIR.bir bir).normalize.Formed language
  rw [← normalize_restoreSSA_eq, build_restoreSSA_eq ok]
  exact formed

private theorem allocateTerminator_sites {Arg Cond : Type}
    {term : Terminator Arg Cond} {sites more : TrapTable} {lowered : BIRTerm Arg Cond}
    (allocated : allocateTerminator term sites = .ok (lowered, more)) :
    ∀ site ∈ more.toList, site ∈ sites.toList ∨ term = .trap site.kind site.origin := by
  cases term <;> simp only [allocateTerminator, Except.ok.injEq, Prod.mk.injEq] at allocated
  case jump | branch | ret =>
    rcases allocated with ⟨rfl, rfl⟩
    exact fun _ found => Or.inl found
  case trap =>
    rcases allocated with ⟨rfl, rfl⟩
    intro site member
    rw [Array.toList_push, List.mem_append, List.mem_singleton] at member
    rcases member with old | rfl
    · exact Or.inl old
    · exact Or.inr rfl
  case invalid => cases allocated

private theorem lowerBlockArray_sites {Param Op Arg Cond : Type}
    {blocks : List (Block Param Op (Terminator Arg Cond))}
    {acc out : Array (Block Param Op (BIRTerm Arg Cond))} {sites more : TrapTable}
    (allocated : lowerBlockArrayAux allocateTerminator blocks acc sites = .ok (out, more)) :
    ∀ site ∈ more.toList, site ∈ sites.toList ∨
      ∃ block ∈ blocks, block.ending = .trap site.kind site.origin := by
  induction blocks generalizing acc out sites more with
  | nil =>
    simp only [lowerBlockArrayAux, Except.ok.injEq, Prod.mk.injEq] at allocated
    rcases allocated with ⟨rfl, rfl⟩
    exact fun _ found => Or.inl found
  | cons block rest ih =>
    unfold lowerBlockArrayAux at allocated
    cases hTerm : allocateTerminator block.ending sites with
    | error failure => rw [hTerm] at allocated; cases allocated
    | ok result =>
      obtain ⟨ending, sites'⟩ := result
      rw [hTerm] at allocated
      intro site found
      rcases ih allocated site found with old | ⟨source, sourceFound, trapped⟩
      · rcases allocateTerminator_sites hTerm site old with prior | trapped
        · exact Or.inl prior
        · exact Or.inr ⟨block, List.mem_cons_self, trapped⟩
      · exact Or.inr ⟨source, List.mem_cons_of_mem _ sourceFound, trapped⟩

private theorem lowerFunctionTable_sites {Locals Param Op Arg Cond : Type}
    {fns : AList FnId (Locals × CFG Param Op (Terminator Arg Cond))}
    {revAcc out : AList FnId (Locals × CFG Param Op (BIRTerm Arg Cond))}
    {sites more : TrapTable}
    (allocated : lowerFunctionTableAux allocateTerminator fns revAcc sites = .ok (out, more)) :
    ∀ site ∈ more.toList, site ∈ sites.toList ∨
      ∃ fn ∈ fns, ∃ block ∈ fn.2.2.blocks.toList, block.ending = .trap site.kind site.origin := by
  induction fns generalizing revAcc out sites more with
  | nil =>
    simp only [lowerFunctionTableAux, Except.ok.injEq, Prod.mk.injEq] at allocated
    rcases allocated with ⟨rfl, rfl⟩
    exact fun _ found => Or.inl found
  | cons entry rest ih =>
    obtain ⟨fn, locals, graph⟩ := entry
    unfold lowerFunctionTableAux at allocated
    cases hBlocks : lowerBlockArray allocateTerminator graph.blocks sites with
    | error failure => rw [hBlocks] at allocated; cases allocated
    | ok result =>
      obtain ⟨blocks, sites'⟩ := result
      rw [hBlocks] at allocated
      intro site found
      rcases ih allocated site found with old | ⟨source, sourceFound, trapped⟩
      · rcases lowerBlockArray_sites hBlocks site old with prior | trapped
        · exact Or.inl prior
        · exact Or.inr ⟨(fn, locals, graph), List.mem_cons_self, trapped⟩
      · exact Or.inr ⟨source, List.mem_cons_of_mem _ sourceFound, trapped⟩

private theorem build_sites_from_ssa {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir) :
    ∀ site ∈ bir.sites.toList, site.origin ∈ ssa.origins := by
  unfold build at ok
  split at ok
  · cases ok
  · cases found : lowerFunctionTable allocateTerminator ssa.functions #[] with
    | error failure => simp [found, bind, Except.bind] at ok
    | ok result =>
      obtain ⟨output, sites⟩ := result
      simp only [found, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst bir
      intro site siteFound
      rcases lowerFunctionTable_sites found site siteFound with empty | ⟨fn, hf, block, hb, trap⟩
      · cases empty
      · apply List.mem_flatMap.mpr
        refine ⟨fn, hf, List.mem_flatMap.mpr ⟨block, hb, ?_⟩⟩
        simp [trap, Terminator.origins]

private theorem ssa_origins_bound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {ssa : SSA lang profile} (wf : ssa.WF (language := language))
    (origin : Origin) (occurs : origin ∈ ssa.origins) :
    ∃ span, origin.lexical.Binds ssa.project span := by
  obtain ⟨⟨fn, locals, graph⟩, fnFound, inGraph⟩ := List.mem_flatMap.mp occurs
  obtain ⟨block, blockFound, inBlock⟩ := List.mem_flatMap.mp inGraph
  have inMetadata (inBoundary : origin ∈ block.boundaryOrigins ++ block.ending.origins) :
      origin ∈ (ssa.regView (language := language)).metaView.origins := by
    let metadata (funEntry : FnId × LocalTypes language.operands.Ty × SSAGraph lang) :
        FnId × LocalTypes language.operands.Ty × MemoryGraph lang :=
      let (key, roots, cfg) := funEntry
      let base := graphBase roots cfg
      (key, roots ++ registerDecls base cfg, ⟨cfg.entry, cfg.blocks.map fun b =>
        ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register base p.2⟩), [],
          lowerRestoredTerm base b.ending, b.boundaryOrigins⟩⟩)
    apply List.mem_flatMap.mpr
    refine ⟨metadata (fn, locals, graph), ?_, ?_⟩
    · simp only [SSA.regView, registerView, List.map_map, Function.comp_def]
      exact List.mem_map.mpr ⟨(fn, locals, graph), fnFound, rfl⟩
    · apply List.mem_flatMap.mpr
      have toListEq : (metadata (fn, locals, graph)).2.2.blocks.toList =
          graph.blocks.toList.map (fun b =>
            ⟨b.id, b.params.map (fun p => ⟨p.1, BIR.register (graphBase locals graph) p.2⟩),
              [], lowerRestoredTerm (graphBase locals graph) b.ending, b.boundaryOrigins⟩) := by
        dsimp only [metadata]
        rw [Array.toList_map]
      rw [toListEq]
      refine ⟨_, List.mem_map_of_mem blockFound, ?_⟩
      simp only [List.map_nil, List.nil_append]
      have same : (lowerRestoredTerm (graphBase locals graph) block.ending).origins =
          block.ending.origins := by cases block.ending <;> rfl
      rwa [same]
  rw [List.append_assoc] at inBlock
  rcases List.mem_append.mp inBlock with fromBody | fromMetadata
  · obtain ⟨op, opFound, opOrigin⟩ := List.mem_filterMap.mp fromBody
    cases op with
    | synthetic => cases opOrigin
    | located source inst =>
      have originEq : source = origin := Option.some.inj opOrigin
      subst source
      let lowerBody := fun (b : SSABlock lang) => (b.id, b.body.map (decodeRegOp (graphBase locals graph)))
      have fnMem : (fn, graph.blocks.toList.map lowerBody) ∈
          (ssa.regView (language := language)).bodies := by
        simp only [SSA.regView, registerView, List.map_map, Function.comp_def]
        exact List.mem_map.mpr ⟨(fn, locals, graph), fnFound, rfl⟩
      have blockMem := List.mem_map_of_mem (f := lowerBody) blockFound
      have instMem : decodeRegOp (graphBase locals graph) (.located origin inst) ∈ (lowerBody block).2 :=
        List.mem_map_of_mem opFound
      exact (wf.2.2.1 _ fnMem _ blockMem _ instMem).2
  · exact wf.2.1.origins_bind _ (inMetadata fromMetadata)

theorem build_wf_register {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (ok : build ssa = .ok bir)
    (wf : ssa.WF (language := language)) : bir.WF (language := language) := by
  obtain ⟨project, traps, _, origins, slots, _, _⟩ := build_buildsBIR (language := language) ok
  refine ⟨build_registerFormation ok wf.1, traps, slots, ?_, ?_, ?_⟩
  · rw [project]
    exact fun origin h => ssa_origins_bound wf origin (origins.1 origin h)
  · rw [project]
    exact fun site h => ssa_origins_bound wf site.origin (build_sites_from_ssa ok site h)
  · rw [← build_regView_eq ok]
    exact wf.2

private theorem lowerBlockArray_total {Param Op Arg Cond : Type}
    (blocks : List (Block Param Op (Terminator Arg Cond)))
    (valid : ∀ block ∈ blocks, block.ending ≠ .invalid)
    (acc : Array (Block Param Op (BIRTerm Arg Cond))) (sites : TrapTable) :
    ∃ out more, lowerBlockArrayAux allocateTerminator blocks acc sites = .ok (out, more) := by
  induction blocks generalizing acc sites with
  | nil => exact ⟨acc, sites, rfl⟩
  | cons block rest ih =>
    have ending : ∃ lowered more, allocateTerminator block.ending sites = .ok (lowered, more) := by
      have validHead := valid block List.mem_cons_self
      cases h : block.ending
      case invalid => exact (validHead h).elim
      all_goals exact ⟨_, _, rfl⟩
    obtain ⟨term, sites', lowered⟩ := ending
    obtain ⟨out, more, restOk⟩ := ih (fun b hb => valid b (List.mem_cons_of_mem _ hb))
      (acc.push ⟨block.id, block.params, block.body, term, block.boundaryOrigins⟩) sites'
    refine ⟨out, more, ?_⟩
    rw [lowerBlockArrayAux, lowered]
    exact restOk

private theorem lowerFunctionTable_total {Locals Param Op Arg Cond : Type}
    (fns : AList FnId (Locals × CFG Param Op (Terminator Arg Cond)))
    (valid : ∀ fn ∈ fns, ∀ block ∈ fn.2.2.blocks.toList, block.ending ≠ .invalid)
    (revAcc : AList FnId (Locals × CFG Param Op (BIRTerm Arg Cond))) (sites : TrapTable) :
    ∃ out more, lowerFunctionTableAux allocateTerminator fns revAcc sites = .ok (out, more) := by
  induction fns generalizing revAcc sites with
  | nil => exact ⟨revAcc.reverse, sites, rfl⟩
  | cons fn rest ih =>
    obtain ⟨key, locals, graph⟩ := fn
    obtain ⟨blocks, sites', okBlocks⟩ :=
      lowerBlockArray_total graph.blocks.toList (valid _ List.mem_cons_self) #[] sites
    obtain ⟨out, more, restOk⟩ := ih (fun e he => valid e (List.mem_cons_of_mem _ he))
      ((key, locals, ⟨graph.entry, blocks⟩) :: revAcc) sites'
    refine ⟨out, more, ?_⟩
    rw [lowerFunctionTableAux, lowerBlockArray, okBlocks]
    exact restOk

private theorem formed_no_invalid {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language)) :
    ∀ fn ∈ ssa.functions, ∀ block ∈ fn.2.2.blocks.toList, block.ending ≠ .invalid := by
  intro fn fnFound block blockFound invalid
  let normalized := (fn.1, fn.2.1, normalizeSSAGraph fn.2.2)
  have fnNorm : normalized ∈ (RegisterIR.ssa ssa).normalize.functions :=
    List.mem_map.mpr ⟨fn, fnFound, by cases fn; rfl⟩
  have fnFormed := formed.2.2.2.2.2.2.2.2.2.2 normalized fnNorm
  obtain ⟨_, _, _, _, _, blocksFormed⟩ := fnFormed.2.2.2
  let blockNorm : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang) (RegTerminator lang) :=
    ⟨block.id, block.params, block.body, RegTerminator.ofSSA block.ending, block.boundaryOrigins⟩
  have blockNormFound : blockNorm ∈ normalized.2.2.blocks :=
    List.mem_map_of_mem blockFound
  have ending := (blocksFormed blockNorm blockNormFound).2.1
  dsimp only [blockNorm] at ending
  rw [invalid] at ending
  exact ending

/-- The final BIR builder succeeds on every formed SSA input within the profile's frame budget. -/
theorem build_ok_of_wf {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {ssa : SSA lang profile}
    (wf : ssa.WF (language := language)) (within : ssa.frameSlots ≤ profile.maxBIRSlots) :
    ∃ bir, build ssa = .ok bir := by
  obtain ⟨functions, sites, built⟩ := lowerFunctionTable_total ssa.functions (formed_no_invalid wf.1) [] #[]
  unfold build
  rw [ite_eq_right (Nat.not_lt_of_ge within)]
  unfold lowerFunctionTable
  rw [built]
  exact ⟨_, rfl⟩

theorem build_refusal_of_gt {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} (over : profile.maxBIRSlots < ssa.frameSlots) :
    build ssa = .error (.resource (frameSlotRefusal ssa.frameSlots profile.maxBIRSlots)) := by
  unfold build
  rw [ite_eq_left over]
  rfl

/-- Final-carrier success obligations for the registry's build edge. -/
theorem build_success {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile}
    (wf : ssa.WF (language := language)) (ok : build ssa = .ok bir) :
    bir.WF (language := language) ∧ BuildsBIR (language := language) ssa bir ∧
      bir.mutableLocals = ssa.mutableLocals :=
  ⟨build_wf_register ok wf, build_buildsBIR ok,
    congrArg SSA.mutableLocals (build_restoreSSA_eq ok)⟩

theorem build_error_spec {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile} {failure : StageFailure}
    (hWF : SSA.WF (language := language) ssa)
    (hErr : build ssa = .error failure) :
    ∃ bound, failure = .resource bound ∧
      bound.rule = ⟨``Concrete.Interfaces.BIR.frameSlots, 1⟩ ∧
      bound.limit = profile.maxBIRSlots ∧
      bound.measured = ssa.frameSlots ∧
      bound.limit < bound.measured := by
  by_cases hGt : profile.maxBIRSlots < ssa.frameSlots
  · have hRef := build_refusal_of_gt hGt
    rw [hRef] at hErr
    cases Except.error.inj hErr
    exact ⟨frameSlotRefusal ssa.frameSlots profile.maxBIRSlots, rfl, rfl, rfl, rfl, hGt⟩
  · obtain ⟨bir, hOk⟩ := build_ok_of_wf hWF (Nat.le_of_not_lt hGt)
    rw [hOk] at hErr
    cases hErr

/-- Any well-formed zero-slot SSA program (including a one-block zero-slot self-loop)
succeeds under `build` at every profile, including `profile.maxBIRSlots = 0`. -/
theorem build_zero_slot_ok {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile}
    (hWF : SSA.WF (language := language) ssa)
    (hZero : ssa.frameSlots = 0) :
    ∃ bir, build ssa = .ok bir ∧
      bir.frameSlots = 0 ∧
      BIR.WF (language := language) bir ∧
      BuildsBIR (language := language) ssa bir := by
  obtain ⟨bir, hOk⟩ := build_ok_of_wf hWF (hZero ▸ Nat.zero_le _)
  exact ⟨bir, hOk, (build_frameSlots_eq_register hOk).symm.trans hZero,
    build_wf_register hOk hWF, build_buildsBIR hOk⟩

/-! ### Filtering bodies commutes with the build

An intra-IR pass that only filters block bodies and local declarations (`filterBodies`, the
zero-sized erasure) keeps every terminator in order, so the build allocates the same trap
slots. -/

private theorem lowerBlockArrayAux_filter {Param Op Arg Cond : Type} (keep : Op → Bool)
    (blocks : List (Block Param Op (Terminator Arg Cond)))
    (acc : Array (Block Param Op (BIRTerm Arg Cond))) (sites : TrapTable) :
    lowerBlockArrayAux allocateTerminator
        (blocks.map fun block => { block with body := block.body.filter keep })
        (acc.map fun block => { block with body := block.body.filter keep }) sites =
      (lowerBlockArrayAux allocateTerminator blocks acc sites).map fun result =>
        (result.1.map fun block => { block with body := block.body.filter keep }, result.2) := by
  induction blocks generalizing acc sites with
  | nil => rfl
  | cons block rest ih =>
    simp only [List.map_cons, lowerBlockArrayAux]
    cases allocateTerminator block.ending sites with
    | error failure => rfl
    | ok result =>
      obtain ⟨ending, sites'⟩ := result
      dsimp only
      rw [← ih]
      simp only [Array.map_push]

private theorem lowerFunctionTableAux_filter {Locals Param Op Arg Cond : Type}
    (locals : FnId → Locals → Locals) (keep : FnId → Op → Bool)
    (fns : AList FnId (Locals × CFG Param Op (Terminator Arg Cond)))
    (revAcc : AList FnId (Locals × CFG Param Op (BIRTerm Arg Cond))) (sites : TrapTable) :
    lowerFunctionTableAux allocateTerminator (List.map (filterBodies locals keep) fns)
        (List.map (filterBodies locals keep) revAcc) sites =
      (lowerFunctionTableAux allocateTerminator fns revAcc sites).map
        fun (result : AList FnId (Locals × CFG Param Op (BIRTerm Arg Cond)) × TrapTable) =>
          (List.map (filterBodies locals keep) result.1, result.2) := by
  induction fns generalizing revAcc sites with
  | nil => simp only [List.map_nil, lowerFunctionTableAux, Except.map, List.map_reverse]
  | cons entry rest ih =>
    obtain ⟨fn, locals', graph⟩ := entry
    simp only [List.map_cons, lowerFunctionTableAux, filterBodies, lowerBlockArray]
    have blocks := lowerBlockArrayAux_filter (keep fn) graph.blocks.toList #[] sites
    simp only [Array.map_empty] at blocks
    rw [Array.toList_map, blocks]
    cases lowerBlockArrayAux allocateTerminator graph.blocks.toList #[] sites with
    | error failure => rfl
    | ok result =>
      obtain ⟨blocks', sites'⟩ := result
      dsimp only [Except.map]
      have := ih ((fn, locals', ⟨graph.entry, blocks'⟩) :: revAcc) sites'
      simp only [List.map_cons, filterBodies] at this
      exact this

/-- **Filtering bodies commutes with the build.** When `ssa` builds, the program with its
bodies and locals filtered builds to the BIR with the same bodies and locals filtered, the same
trap table, and the given layouts and mutable locals, provided it fits the frame limit. -/
theorem build_filterBodies {Ty : Type} {lang : LoweringLanguage Ty} {profile : Profile}
    {ssa : SSA lang profile} {bir : BIR lang profile} (built : build ssa = .ok bir)
    (locals : FnId → LocalTypes Ty → LocalTypes Ty) (keep : FnId → SSAOp lang → Bool)
    (layouts : AList FnId (AList PlaceId Layout)) (mutableLocals : AList FnId (List PlaceId))
    (fits : ({ ssa with
        functions := List.map (filterBodies locals keep) ssa.functions
        layouts := layouts
        mutableLocals := mutableLocals } : SSA lang profile).frameSlots ≤ profile.maxBIRSlots) :
    build ({ ssa with
        functions := List.map (filterBodies locals keep) ssa.functions
        layouts := layouts
        mutableLocals := mutableLocals } : SSA lang profile) =
      .ok ({ bir with
        functions := List.map (filterBodies locals keep) bir.functions
        layouts := layouts
        mutableLocals := mutableLocals } : BIR lang profile) := by
  unfold build at built ⊢
  rw [ite_eq_right (Nat.not_lt.mpr fits)]
  split at built
  · cases built
  · have table := lowerFunctionTableAux_filter locals keep ssa.functions [] #[]
    simp only [List.map_nil] at table
    unfold lowerFunctionTable at built ⊢
    rw [table]
    cases found : lowerFunctionTableAux allocateTerminator ssa.functions [] #[] with
    | error failure => rw [found] at built; cases built
    | ok result =>
      rw [found] at built
      obtain ⟨functions, sites⟩ := result
      simp only [bind, Except.bind, pure, Except.pure, Except.ok.injEq] at built
      subst bir
      rfl

/-- Build stage over the final carriers. -/
def buildEntry {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} : Stage (SSA lang profile) StageFailure (BIR lang profile) where
  run := build
  kind := .provedValidator
  inputInvariant := SSA.WF (language := language)
  outputInvariant := BIR.WF (language := language)
  success ssa bir := BuildsBIR (language := language) ssa bir ∧ bir.mutableLocals = ssa.mutableLocals
  refusal ssa
    | .resource bound =>
      bound.rule = ⟨``Concrete.Interfaces.BIR.frameSlots, 1⟩ ∧ bound.limit = profile.maxBIRSlots ∧
        bound.measured = ssa.frameSlots ∧ bound.limit < bound.measured
    | _ => False

theorem build_validated {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} : (buildEntry (language := language) (lang := lang) (profile := profile)).Validated := by
  constructor
  · intro ssa bir wf ok
    exact build_success wf ok
  · intro ssa failure wf error
    obtain ⟨bound, rfl, rule, limit, measured, over⟩ := build_error_spec wf error
    exact ⟨rule, limit, measured, over⟩

/-- The registered BIR edge runs the final build on the SSA carrier, ignoring the work left beside
it, and uses its proved validator. -/
theorem build_registered_validated {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (builds : passes.buildBIR = build) :
    (registry passes).buildBIR.Validated := by
  have entry := build_validated (language := sliceLanguage slice)
    (lang := sliceLoweringLanguage slice) (profile := profile)
  constructor
  · intro ssa bir wf ran
    change passes.buildBIR ssa.1 = .ok bir at ran
    rw [builds] at ran
    exact entry.1 ssa.1 bir wf ran
  · intro ssa failure wf ran
    change passes.buildBIR ssa.1 = .error failure at ran
    rw [builds] at ran
    exact entry.2 ssa.1 failure wf ran

theorem build_registered_sound {slice : Slice} {profile : Profile}
    (passes : Passes slice profile) (builds : passes.buildBIR = build) :
    Stage.Sound passes .buildBIR :=
  ⟨build_registered_validated passes builds, fun _ _ _ _ => trivial⟩

end Concrete.BIR.Build
