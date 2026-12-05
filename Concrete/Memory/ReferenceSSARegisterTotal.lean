import Concrete.Memory.ReferenceSSALowering
import Concrete.Memory.Lowering

namespace Concrete.Memory.ReferenceSSA.Register

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {slice : Slice} {profile : Profile}

theorem allocFreshParams_types (types : List EarlyTy) (next : Nat) :
    (allocFreshParams types next).1.map Sigma.fst = types := by
  induction types generalizing next with
  | nil => rfl
  | cons ty rest ih => simp [allocFreshParams, ih]

private theorem lowerParams_total (env : Env slice) (params : List (Sigma (MemoryPlace EarlyTy)))
    (args : List (TypedRead slice)) (types : params.map Sigma.fst = args.map Sigma.fst)
    (whole : WholeVirtual params) : ∃ result, lowerParams env params args = .ok result := by
  induction params generalizing args with
  | nil =>
    cases args
    · exact ⟨_, rfl⟩
    · cases types
  | cons param rest ih =>
    cases args with
    | nil => cases types
    | cons arg args =>
      obtain ⟨ty, place⟩ := param
      obtain ⟨_, value⟩ := arg
      simp only [List.map_cons, List.cons.injEq] at types
      obtain ⟨rfl, types⟩ := types
      obtain ⟨⟨updated, dests, reads⟩, tail⟩ := ih args types (fun p hp => whole p (.tail _ hp))
      cases storage : place.storage with
      | materialized =>
        simp [lowerParams, storage, tail, bind, Except.bind, pure, Except.pure]
      | virtual =>
        have path : place.logical.path = [] := whole ⟨ty, place⟩ (.head _) storage
        simp [lowerParams, storage, path, tail, bind, Except.bind, pure, Except.pure]

private theorem lowerPrologue_total (fn : FnId) (entry : EarlyMemBlock slice) (nr nb : Nat)
    (whole : WholeVirtual entry.params) : ∃ pro, lowerPrologue fn entry nr nb = .ok pro := by
  let regs := (allocFreshParams (entry.params.map Sigma.fst) nr).1
  obtain ⟨⟨updated, dests, reads⟩, ran⟩ := lowerParams_total (slice := slice) Env.empty
    entry.params (paramReads regs)
    (by simp [regs, paramReads, List.map_map, Function.comp_def, allocFreshParams_types]) whole
  simp only [lowerPrologue, show (allocFreshParams (entry.params.map Sigma.fst) nr).1 = regs from rfl,
    ran, bind, Except.bind, pure, Except.pure]
  exact ⟨_, rfl⟩

private theorem lookupPlan_buildBlockPlansAux {g : EarlyMemGraph slice}
    {blocks : List (EarlyMemBlock slice)} (unique : (blocks.map Block.id).Nodup)
    {b : EarlyMemBlock slice} (member : b ∈ blocks) (next : Nat) :
    ∃ first, lookupPlan (buildBlockPlansAux g blocks next).1 b.id = some (makePlan g b first).1 := by
  have id (block : EarlyMemBlock slice) (reg : Nat) : (makePlan g block reg).1.blockId = block.id := rfl
  induction blocks generalizing next with
  | nil => cases member
  | cons head tail ih =>
    have unique := List.nodup_cons.mp unique
    rcases List.mem_cons.mp member with rfl | mem
    · exact ⟨next, by simp [lookupPlan, buildBlockPlansAux, buildBlockPlansWith, id]⟩
    · have ne : head.id ≠ b.id := fun eq => unique.1 (eq ▸ List.mem_map.mpr ⟨b, mem, rfl⟩)
      obtain ⟨first, ran⟩ := ih unique.2 mem (makePlan g head next).2
      exact ⟨first, by simpa [buildBlockPlansAux, buildBlockPlansWith, lookupPlan, id, ne] using ran⟩

/-- Local body construction, factored out of function-table totality. -/
def RegularBodiesTotal (memory : EarlyMem slice profile) : Prop :=
  ∀ fn locals graph, (fn, locals, graph) ∈ memory.functions →
    ∀ block ∈ graph.blocks.toList, ∀ nr nb first,
      ∃ segment, lowerInsts ((AList.lookup memory.storage fn).getD []) graph (computeBlockPlans graph).1
        fn block.id 0 (makePlan graph block first).1.env block.body block.ending nr nb = .ok segment

private theorem lowerBlocks_total {memory : EarlyMem slice profile}
    (wf : memory.HandoffWF (language := EarlyLang slice)) (bodies : RegularBodiesTotal memory)
    {fn locals graph} (member : (fn, locals, graph) ∈ memory.functions) (blocks : List (EarlyMemBlock slice))
    (stored : ∀ b ∈ blocks, b ∈ graph.blocks.toList) (nr nb : Nat) :
    ∃ result, lowerBlocks ((AList.lookup memory.storage fn).getD []) graph (computeBlockPlans graph).1
      fn blocks nr nb = .ok result := by
  induction blocks generalizing nr nb with
  | nil => exact ⟨_, rfl⟩
  | cons b rest ih =>
    have hb := stored b (.head _)
    have nodes := (wf.tablesWF.2.2.2.2.2.2 fn locals graph member).2.1.1
    obtain ⟨first, lookup⟩ := lookupPlan_buildBlockPlansAux (g := graph) nodes hb 0
    obtain ⟨seg, ran⟩ := bodies _ _ _ member b hb nr nb first
    obtain ⟨⟨bs, nr', nb'⟩, tail⟩ := ih (fun block h => stored block (.tail _ h)) seg.nextReg seg.nextBlock
    simp only [lowerBlocks, show lookupPlan (computeBlockPlans graph).1 b.id = _ from computeBlockPlans_eq graph ▸ lookup,
      ran, tail, bind, Except.bind, pure, Except.pure]
    exact ⟨_, rfl⟩

private theorem lowerFunction_total {memory : EarlyMem slice profile}
    (wf : memory.HandoffWF (language := EarlyLang slice)) (bodies : RegularBodiesTotal memory)
    {fn locals graph} (member : (fn, locals, graph) ∈ memory.functions) :
    ∃ output, lowerFunction memory.storage (fn, locals, graph) = .ok output := by
  have cfg := (wf.tablesWF.2.2.2.2.2.2 fn locals graph member).2.1
  obtain ⟨b, hb, entry⟩ := cfg.2.1
  have lookup : graph.blocks.find? (·.id == graph.entry) = some b := entry ▸ findBlock_of_mem cfg.1 hb
  have whole : WholeVirtual b.params :=
    fun p hp => wf.promotion.2.2.2.1.1 _ member b hb p (List.mem_append_left _ (List.mem_append_left _ hp))
  obtain ⟨⟨blocks, nr, nb⟩, ran⟩ := lowerBlocks_total wf bodies member graph.blocks.toList (fun _ => id)
    (computeBlockPlans graph).2 (freshEdgeId graph 0).id
  obtain ⟨pro, proRan⟩ := lowerPrologue_total fn b nr nb whole
  simp only [lowerFunction, lookup, ran, proRan, bind, Except.bind, pure, Except.pure]
  exact ⟨_, rfl⟩

/-- With each stored body lowerable under its block plan, final-carrier construction
produces a function table, including a fresh prologue for each source entry. -/
theorem lowerFunctions_total {memory : EarlyMem slice profile}
    (wf : memory.HandoffWF (language := EarlyLang slice)) (bodies : RegularBodiesTotal memory) :
    ∃ functions, lowerFunctions memory.storage memory.functions = .ok functions := by
  suffices ∀ entries : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice),
      (∀ e ∈ entries, e ∈ memory.functions) →
      ∃ functions, lowerFunctions memory.storage entries = .ok functions by
    exact this memory.functions (fun _ => id)
  intro entries
  induction entries with
  | nil => exact fun _ => ⟨[], rfl⟩
  | cons entry rest ih =>
    intro members
    obtain ⟨fn, locals, graph⟩ := entry
    obtain ⟨out, ran⟩ := lowerFunction_total wf bodies (members _ (.head _))
    obtain ⟨tail, tailRan⟩ := ih (fun e h => members e (.tail _ h))
    exact ⟨out :: tail, by simp [lowerFunctions, ran, tailRan, bind, Except.bind, pure, Except.pure]⟩

end Concrete.Memory.ReferenceSSA.Register
