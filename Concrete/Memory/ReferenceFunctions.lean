import Concrete.Memory.ReferenceBindings
import Concrete.Memory.Promotion

/-! Total construction of a function table from total lowering of each regular block body. -/

namespace Concrete.Memory.ReferenceSSA
open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {slice : Slice} {profile : Profile}

theorem incomingSlot_valid {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn, ls, g) ∈ m.functions) {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList)
    {r t} (mem : (r,t) ∈ incomingSlots g b) :
    AList.lookup ((AList.lookup m.storage fn).getD []) r = some .virtual ∧
    typeValid (sliceLanguage slice) m.declarations profile.memoryTarget t = true := by
  have source : ∃ block ∈ g.blocks.toList, ∃ p : MemoryPlace EarlyTy t,
      ⟨t,p⟩ ∈ MemoryBlock.promotionPlaces block ∧ p.storage = .virtual ∧ p.logical.root = r := by
    rcases List.mem_append.mp mem with par | input
    · obtain ⟨⟨ty, ⟨pl, cls⟩⟩, hp, eq⟩ := List.mem_filterMap.mp par
      cases cls <;> cases eq
      exact ⟨b,hb,_, List.mem_append_left _ (List.mem_append_left _ hp),rfl,rfl⟩
    · exact MemoryGraph.incomingBindings_source (List.mem_filter.mp input).1
  obtain ⟨blk,hblk,p,hp,vir,rfl⟩ := source
  obtain ⟨tag, valid⟩ := wf.promotion.2.2.2.2.2 _ hf _ hblk _ hp
  exact ⟨tag.trans (congrArg some vir), valid⟩

theorem makePlan_stored {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    {fn ls g} (hf : (fn, ls, g) ∈ m.functions) {b : EarlyMemBlock slice} (hb : b ∈ g.blocks.toList)
    (r t) (need : BindingEvent.after (fun k u => (k,u) ∈ MemoryGraph.incomingBindings g (sliceLanguage slice).operands.isCopy b.id)
      (b.params.reverse.flatMap fun p => p.2.bindingWrites) r t) :
    AList.lookup ((AList.lookup m.storage fn).getD []) r = some .virtual :=
  (incomingSlot_valid wf hf hb ((incomingSlots_iff wf hf hb r t).mpr need)).1

theorem makePlan_literalsFormed (g : EarlyMemGraph slice) (b : EarlyMemBlock slice) (first : Nat) :
    (makePlan g b first).1.env.LiteralsFormed (language := sliceLanguage slice) := by
  intro r t v h
  obtain ⟨_, _, rfl, _, _⟩ := envFromSlots_some (allocFreshParams_types _ _) h
  rfl

/-- The block-body constructor accepts each production block plan and any fresh
register and block counters. -/
def RegularBodiesTotal (m : EarlyMem slice profile) : Prop :=
  ∀ fn ls g, (fn,ls,g) ∈ m.functions → ∀ b ∈ g.blocks.toList, ∀ origin nr nb first,
    ∃ seg, lowerInsts ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1 (some origin)
      (makePlan g b first).1.env b.body b.ending nr nb = .ok seg

private theorem fallback_some (origin : Origin) (b : EarlyMemBlock slice) :
    ∃ o, blockFallbackOrigin (some origin) b = some o := by
  unfold blockFallbackOrigin
  cases b.boundaryOrigins.head? <;> cases b.body.head? <;> cases b.ending.origins.head? <;> exact ⟨_, rfl⟩

theorem lowerBlocks_total {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    (bodies : RegularBodiesTotal m) {fn ls g} (hf : (fn, ls, g) ∈ m.functions)
    (blocks : List (EarlyMemBlock slice)) (members : ∀ b ∈ blocks, b ∈ g.blocks.toList)
    (fallback : Origin) (nr nb : Nat) :
    ∃ result, lowerBlocks ((AList.lookup m.storage fn).getD []) g (computeBlockPlans g).1 (some fallback)
      blocks nr nb = .ok result := by
  induction blocks generalizing nr nb with
  | nil => exact ⟨_, rfl⟩
  | cons b rest ih =>
    have hb := members b (.head _)
    have nodes : (g.blocks.toList.map Block.id).Nodup := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.1.1
    obtain ⟨first, lookup⟩ := lookupPlan_buildBlockPlansAux nodes hb 0 (g := g)
    obtain ⟨o, fb⟩ := fallback_some fallback b
    obtain ⟨seg, ran⟩ := bodies _ _ _ hf b hb o nr nb first
    obtain ⟨⟨bs, nr', nb'⟩, tail⟩ := ih (fun b h => members b (.tail _ h)) seg.nextReg seg.nextBlock
    simp only [lowerBlocks, show lookupPlan (computeBlockPlans g).1 b.id = _ from lookup, fb,
      ran, tail, bind, Except.bind, pure, Except.pure]
    exact ⟨_, rfl⟩

private theorem prologue_total (entry : EarlyMemBlock slice) (o : Origin) (nr nb : Nat) :
    ∃ pro, lowerPrologue entry (some o) nr nb = .ok pro := by
  obtain ⟨loc,hloc⟩ := fallback_some o entry
  let regs := (allocFreshParams (entry.params.map Sigma.fst) nr).1
  obtain ⟨ops,hs⟩ := lowerParamStores_total (slice := slice) loc true entry.params (paramReads regs)
    (by simp [paramReads,regs,List.map_map,Function.comp_def,allocFreshParams_types])
  unfold lowerPrologue
  dsimp only
  rw [hloc]
  change ∃ _, (lowerParamStores (some loc) true entry.params (paramReads regs) >>= _) = _
  rw [hs]
  exact ⟨_,rfl⟩

theorem lowerFunction_total {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    (bodies : RegularBodiesTotal m) {fn ls g} (hf : (fn,ls,g) ∈ m.functions)
    (fallback : Option Origin) : ∃ output, lowerFunction m.storage fallback (fn,ls,g) = .ok output := by
  simp only [lowerFunction]
  obtain ⟨b,hb,eid⟩ := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.1.2.1
  have nd := (wf.tablesWF.2.2.2.2.2.2 fn ls g hf).2.1.1
  have lookup : g.blocks.find? (·.id == g.entry) = some b := eid ▸ findBlock_of_mem nd hb
  simp only [lookup]
  by_cases mode : (fallback.isNone && (g.origins Terminator.origins).isEmpty) = true
  · simp [mode, pure, Except.pure]
  · simp only [Bool.not_eq_true] at mode
    simp only [mode,Bool.false_eq_true,↓reduceIte]
    have hasOrigin : ∃ o, (g.origins Terminator.origins).head?.orElse (fun _ => fallback) = some o := by
      cases h : g.origins Terminator.origins <;> cases fallback <;> simp_all
    obtain ⟨o, ho⟩ := hasOrigin
    obtain ⟨⟨blocks, nr, nb⟩, ran⟩ := lowerBlocks_total wf bodies hf g.blocks.toList (fun _ => id) o
      (computeBlockPlans g).2 (g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) 0)
    obtain ⟨pro,hpro⟩ := prologue_total b o nr nb
    simp only [ho,ran,hpro,bind,Except.bind,pure,Except.pure]
    exact ⟨_,rfl⟩

theorem lowerFunctions_total {m : EarlyMem slice profile} (wf : m.HandoffWF (language := sliceLanguage slice))
    (bodies : RegularBodiesTotal m) (fallback : Option Origin) :
    ∃ functions, lowerFunctions m.storage fallback m.functions = .ok functions := by
  suffices ∀ entries : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice),
      (∀ e ∈ entries, e ∈ m.functions) →
      ∃ functions, lowerFunctions m.storage fallback entries = .ok functions by
    exact this m.functions (fun _ => id)
  intro entries
  induction entries with
  | nil => exact fun _ => ⟨[], rfl⟩
  | cons e es ih =>
    intro members
    obtain ⟨fn, ls, g⟩ := e
    obtain ⟨out, ran⟩ := lowerFunction_total wf bodies (members _ (.head _)) fallback
    obtain ⟨rest, tail⟩ := ih (fun e he => members e (.tail _ he))
    exact ⟨out :: rest, by simp [lowerFunctions, ran, tail, bind, Except.bind, pure, Except.pure]⟩

end Concrete.Memory.ReferenceSSA
