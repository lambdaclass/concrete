import Concrete.Memory.ReferenceSSARegisterTotal
import Concrete.Memory.ReferenceSSAResidualCoverage

namespace Concrete.Memory.ReferenceSSA

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

/-- The reference producer reports residual-check and validation failures. -/
theorem buildSSA_ne_resource {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile)
    (bound : ResourceRefusal) : buildSSA memory ≠ .error (.resource bound) := by
  unfold buildSSA
  by_cases supported : memory.SSAResidualChecksSupported
  · by_cases lifetimes : SSALifetimes.check memory
    · simp only [bind, Except.bind, preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        ↓reduceIte]
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [Except.mapError]
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) <;>
          cases adds : Register.checkAdds memory (Register.candidate memory functions) <;>
          simp [formed, adds, Except.mapError, throw, throwThe, MonadExceptOf.throw, pure, Except.pure]
    · simp [preflightResidualChecks, supported, preflightLifetimes, lifetimes,
        lifetimeRefusal, bind, Except.bind]
  · simp [preflightResidualChecks, supported, residualCheckRefusal, bind, Except.bind]

/-- Every result of the reference producer has passed final-carrier handoff validation. -/
private theorem buildSSA_result {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions ∧ ssa.WF (language := EarlyLang slice) := by
  unfold buildSSA at built
  cases pre : preflightResidualChecks memory with
  | error => simp [pre, bind, Except.bind] at built
  | ok ready =>
    cases lifetimes : preflightLifetimes memory with
    | error => simp [pre, lifetimes, bind, Except.bind] at built
    | ok =>
      cases lowered : Register.lowerFunctions memory.storage memory.functions with
      | error => simp [pre, lifetimes, lowered, Except.mapError, bind, Except.bind] at built
      | ok functions =>
        cases formed : Concrete.SSA.checkHandoff (language := EarlyLang slice)
            (Register.candidate memory functions) with
        | false =>
          simp [pre, lifetimes, lowered, formed, Except.mapError, bind, Except.bind, throw] at built
        | true =>
          cases adds : Register.checkAdds memory (Register.candidate memory functions) with
          | false =>
            simp [pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, throw] at built
          | true =>
            simp [pre, lifetimes, lowered, formed, adds, Except.mapError, bind, Except.bind, pure, Except.pure] at built
            exact ⟨functions, rfl, built.symm, built ▸ (Concrete.SSA.checkHandoff_iff _).mp formed⟩

theorem buildSSA_wf {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ssa.WF (language := EarlyLang slice) :=
  (buildSSA_result built).choose_spec.2.2

/-- Invert successful production to recover the function table actually
passed to the handoff checker. -/
theorem buildSSA_lowered {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    ∃ functions, Register.lowerFunctions memory.storage memory.functions = .ok functions ∧
      ssa = Register.candidate memory functions := by
  obtain ⟨functions, lowered, stored, _⟩ := buildSSA_result built
  exact ⟨functions, lowered, stored⟩

private theorem lowerFunctions_pair {slice : Slice} {storage source target}
    (lowered : Register.lowerFunctions (slice := slice) storage source = .ok target) :
    source.length = target.length ∧
      ∀ pair ∈ source.zip target, Register.lowerFunction storage pair.1 = .ok pair.2 := by
  induction source generalizing target with
  | nil =>
    cases lowered
    exact ⟨rfl, nofun⟩
  | cons entry rest ih =>
    cases head : Register.lowerFunction storage entry with
    | error rule => simp [Register.lowerFunctions, head, bind, Except.bind] at lowered
    | ok first =>
      cases tail : Register.lowerFunctions storage rest with
      | error rule => simp [Register.lowerFunctions, head, tail, bind, Except.bind] at lowered
      | ok more =>
        simp [Register.lowerFunctions, head, tail, bind, Except.bind, pure, Except.pure] at lowered
        subst target
        obtain ⟨length, pairs⟩ := ih tail
        refine ⟨congrArg Nat.succ length, ?_⟩
        intro pair member
        rcases List.mem_cons.mp member with rfl | member
        · exact head
        · exact pairs pair member

theorem buildSSA_functions {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    memory.functions.length = ssa.functions.length ∧
      ∀ pair ∈ memory.functions.zip ssa.functions, Register.lowerFunction memory.storage pair.1 = .ok pair.2 := by
  obtain ⟨functions, lowered, rfl⟩ := buildSSA_lowered built
  exact lowerFunctions_pair lowered

namespace Register

/-- The next lowering segment either stays in the same target block or
starts an emitted continuation. Its auxiliary blocks remain in the graph. -/
def LoweredSegment.ContainsSegment {slice : Slice} (outer inner : LoweredSegment slice) : Prop :=
  ((∃ before, outer.body = before ++ inner.body ∧ outer.ending = inner.ending) ∨
    ∃ stored ∈ outer.extraBlocks, ∃ before,
      stored.body = before ++ inner.body ∧ stored.ending = inner.ending) ∧
  ∀ block ∈ inner.extraBlocks, block ∈ outer.extraBlocks

theorem LoweredSegment.ContainsSegment.trans {slice : Slice}
    {outer middle inner : LoweredSegment slice}
    (first : outer.ContainsSegment middle) (second : middle.ContainsSegment inner) :
    outer.ContainsSegment inner := by
  refine ⟨?_, fun block member => first.2 block (second.2 block member)⟩
  rcases second.1 with ⟨pre, body, ending⟩ | ⟨block, member, pre, body, ending⟩
  · rcases first.1 with ⟨earlier, defined, term⟩ | ⟨block, member, earlier, defined, term⟩
    · exact .inl ⟨earlier ++ pre, by rw [defined, body, List.append_assoc], term.trans ending⟩
    · exact .inr ⟨block, member, earlier ++ pre, by rw [defined, body, List.append_assoc], term.trans ending⟩
  · exact .inr ⟨block, first.2 block member, pre, body, ending⟩

private theorem suffix_self {α : Type} (body : List α) :
    ∃ before, body = before ++ body :=
  ⟨[], rfl⟩

private theorem suffix_cons {α : Type} {inner outer : List α} {op : α}
    (suffix : ∃ before, outer = before ++ inner) :
    ∃ before, op :: outer = before ++ inner := by
  obtain ⟨before, rfl⟩ := suffix
  exact ⟨op :: before, rfl⟩

private theorem suffix_append {α : Type} {inner outer prelude : List α}
    (suffix : ∃ before, outer = before ++ inner) :
    ∃ before, prelude ++ outer = before ++ inner := by
  obtain ⟨before, rfl⟩ := suffix
  exact ⟨prelude ++ before, (List.append_assoc ..).symm⟩

private theorem suffix_with {α : Type} {inner outer : List α} {P : Prop}
    (suffix : ∃ before, outer = before ++ inner) (other : P) :
    ∃ before, outer = before ++ inner ∧ P := by
  obtain ⟨before, eq⟩ := suffix
  exact ⟨before, eq, other⟩

theorem lowerInsts_tail {slice : Slice} {classes graph plans fn block idx} {env : Env slice}
    {op rest ending fresh blockFresh segment}
    (lowered : lowerInsts classes graph plans fn block idx env (op :: rest) ending fresh blockFresh = .ok segment) :
    ∃ after nr nb tail,
      lowerInsts classes graph plans fn block (idx + 1) after rest ending nr nb = .ok tail ∧
      segment.ContainsSegment tail := by
  obtain ⟨origin, inst⟩ := op
  rw [lowerInsts.eq_def] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  (repeat' split at lowered) <;> cases lowered
  all_goals
    refine ⟨_, _, _, _, by assumption, ?_⟩
    refine ⟨?_, ?_⟩
    · first
      | exact .inl (suffix_with (by solve_by_elim only [suffix_self, suffix_cons, suffix_append]) rfl)
      | exact .inr ⟨_, .tail _ (.head _),
          suffix_with (by solve_by_elim only [suffix_self, suffix_cons, suffix_append]) rfl⟩
    · intro block member
      first | exact member | exact .tail _ (.tail _ member)

theorem lowerInsts_drop {slice : Slice} {classes graph plans fn block idx} {env : Env slice}
    {body ending fresh blockFresh segment} {offset : Nat} (inside : offset ≤ body.length)
    (lowered : lowerInsts classes graph plans fn block idx env body ending fresh blockFresh = .ok segment) :
    ∃ after nr nb tail,
      lowerInsts classes graph plans fn block (idx + offset) after (body.drop offset) ending nr nb = .ok tail ∧
      segment.ContainsSegment tail := by
  induction offset generalizing idx env body fresh blockFresh segment with
  | zero => exact ⟨env, fresh, blockFresh, segment, lowered, .inl ⟨[], rfl, rfl⟩, fun _ member => member⟩
  | succ offset ih =>
    cases body with
    | nil => simp at inside
    | cons op rest =>
      obtain ⟨env', nr', nb', first, lowerTail, includes⟩ := lowerInsts_tail lowered
      obtain ⟨after, nr, nb, tail, lowered, retained⟩ := ih (by simpa using inside) lowerTail
      refine ⟨after, nr, nb, tail, ?_, includes.trans retained⟩
      simpa only [List.drop_succ_cons, show idx + (offset + 1) = idx + 1 + offset by omega] using lowered

end Register

open Register in
/-- A source block has a body head in the emitted function. Recover the
exact input to segment lowering, including its entry environment and counters. -/
theorem lowerBlocks_head {slice : Slice} {classes graph plans fn}
    {blocks : List (EarlyMemBlock slice)} {fresh blockFresh stored finalReg finalBlock}
    (lowered : lowerBlocks classes graph plans fn blocks fresh blockFresh = .ok (stored, finalReg, finalBlock))
    {block : EarlyMemBlock slice} (member : block ∈ blocks) :
    ∃ plan nr nb segment,
      lookupPlan plans block.id = some plan ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      (⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ :
        EarlySSABlock slice) ∈ stored ∧ ∀ extra ∈ segment.extraBlocks, extra ∈ stored := by
  induction blocks generalizing fresh blockFresh stored finalReg finalBlock with
  | nil => cases member
  | cons head rest ih =>
    rw [lowerBlocks.eq_2] at lowered
    cases planFound : lookupPlan plans head.id with
    | none => simp [planFound, throw] at lowered
    | some plan =>
      simp only [planFound, bind, Except.bind] at lowered
      cases body : lowerInsts classes graph plans fn head.id 0 plan.env head.body head.ending fresh blockFresh with
      | error rule => simp [body] at lowered
      | ok segment =>
        rw [body] at lowered
        dsimp only at lowered
        cases tail : lowerBlocks classes graph plans fn rest segment.nextReg segment.nextBlock with
        | error rule => rw [tail] at lowered; cases lowered
        | ok result =>
          obtain ⟨restBlocks, nr, nb⟩ := result
          rw [tail] at lowered
          cases lowered
          rcases List.mem_cons.mp member with rfl | inRest
          · exact ⟨plan, fresh, blockFresh, segment, planFound, body, .head _,
              fun extra member => .tail _ (List.mem_append_left _ member)⟩
          · obtain ⟨otherPlan, otherReg, otherBlock, otherSegment, found, lowered, inTail, extras⟩ := ih tail inRest
            exact ⟨otherPlan, otherReg, otherBlock, otherSegment, found, lowered,
              .tail _ (List.mem_append_right _ inTail),
              fun extra member => .tail _ (List.mem_append_right _ (extras extra member))⟩

open Register in
theorem lowerFunction_head {slice : Slice} {storage fn locals graph}
    {stored : FnId × LocalTypes EarlyTy × EarlySSAGraph slice}
    (lowered : lowerFunction storage (fn, locals, graph) = .ok stored)
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList) :
    let plans := (computeBlockPlans graph).1
    let classes := (AList.lookup storage fn).getD []
    ∃ plan nr nb segment,
      lookupPlan plans block.id = some plan ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      (⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ :
        EarlySSABlock slice) ∈ stored.2.2.blocks.toList ∧
      ∀ extra ∈ segment.extraBlocks, extra ∈ stored.2.2.blocks.toList := by
  dsimp only
  unfold lowerFunction at lowered
  dsimp only at lowered
  cases entry : graph.blocks.find? (·.id == graph.entry) with
  | none => simp [entry, throw] at lowered
  | some entryBlock =>
    simp only [entry, bind, Except.bind] at lowered
    cases body : lowerBlocks ((AList.lookup storage fn).getD []) graph (computeBlockPlans graph).1 fn
        graph.blocks.toList (computeBlockPlans graph).2 (freshEdgeId graph 0).id with
    | error rule => simp [body] at lowered
    | ok result =>
      obtain ⟨blocks, nr, nb⟩ := result
      rw [body] at lowered
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        obtain ⟨plan, reg, next, segment, found, lowered, inBlocks, extras⟩ := lowerBlocks_head body member
        exact ⟨plan, reg, next, segment, found, lowered, .tail _ inBlocks,
          fun extra member => .tail _ (extras extra member)⟩

theorem buildSSA_blockIdsNodup {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (member : (fn, locals, graph) ∈ ssa.functions) :
    (graph.blocks.toList.map (fun block => block.id)).Nodup := by
  have formed : (RegisterIR.ssa ssa).normalize.Formed (EarlyLang slice) := (buildSSA_wf built).1
  have row := formed.2.2.2.2.2.2.2.2.2.2 (fn, locals, normalizeSSAGraph graph)
    (List.mem_map_of_mem member)
  have same : (normalizeSSAGraph graph).blocks.map Block.id = graph.blocks.toList.map Block.id := by
    simp only [normalizeSSAGraph, List.map_map]
    apply List.map_congr_left
    intro block _
    rfl
  exact same ▸ row.2.2.1

/-- Promotion keeps exactly the source function keys, in table order. -/
theorem buildSSA_functionKeys {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    List.map Prod.fst ssa.functions = List.map Prod.fst memory.functions := by
  obtain ⟨length, paired⟩ := buildSSA_functions built
  generalize sourceEq : memory.functions = source at length paired ⊢
  generalize targetEq : ssa.functions = target at length paired ⊢
  clear sourceEq targetEq built
  induction source generalizing target with
  | nil =>
    cases target with
    | nil => rfl
    | cons _ _ => simp at length
  | cons head rest ih =>
    cases target with
    | nil => simp at length
    | cons first more =>
      have firstKey : first.1 = head.1 := (Register.lowerFunction_metadata (paired _ (.head _))).1
      simp only [List.map_cons, firstKey,
        ih more (Nat.succ.inj length) (fun p member => paired p (.tail _ member))]

open Register in
private theorem loweredFunction_lookup {slice : Slice} {storage}
    {source : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice)}
    {target : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)}
    (sameLength : source.length = target.length)
    (paired : ∀ p ∈ source.zip target, lowerFunction storage p.1 = .ok p.2)
    {fn locals graph} (found : AList.lookup source fn = some (locals, graph)) :
    ∃ physical stored, AList.lookup target fn = some (physical, stored) ∧
      lowerFunction storage (fn, locals, graph) = .ok (fn, physical, stored) := by
  induction source generalizing target with
  | nil => cases found
  | cons head rest ih =>
    cases target with
    | nil => simp at sameLength
    | cons first more =>
      obtain ⟨srcFn, srcLocals, srcGraph⟩ := head
      obtain ⟨dstFn, dstLocals, dstGraph⟩ := first
      have lowerHead := paired _ (.head _)
      have same := (lowerFunction_metadata lowerHead).1
      change dstFn = srcFn at same
      subst dstFn
      by_cases key : srcFn = fn
      · subst srcFn
        have pairEq : (srcLocals, srcGraph) = (locals, graph) :=
          Option.some.inj (by simpa [AList.lookup_cons] using found)
        cases pairEq
        exact ⟨dstLocals, dstGraph, (by simp [AList.lookup_cons]), lowerHead⟩
      · obtain ⟨physical, stored, found, lowered⟩ := ih (by simpa using sameLength)
          (fun p member => paired p (.tail _ member))
          (by simpa only [AList.lookup_cons, ite_eq_right key] using found)
        exact ⟨physical, stored, by simpa only [AList.lookup_cons, ite_eq_right key] using found, lowered⟩

open Register in
theorem buildSSA_function_lookup {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph)) :
    ∃ physical stored, AList.lookup ssa.functions fn = some (physical, stored) ∧
      lowerFunction memory.storage (fn, locals, graph) = .ok (fn, physical, stored) := by
  obtain ⟨length, paired⟩ := buildSSA_functions built
  exact loweredFunction_lookup length paired source

open Register in
theorem buildSSA_stored_head {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList) :
    let classes := (AList.lookup memory.storage fn).getD []
    let plans := (computeBlockPlans graph).1
    ∃ physical stored plan nr nb segment,
      AList.lookup ssa.functions fn = some (physical, stored) ∧
      lookupPlan plans block.id = some plan ∧
      lowerInsts classes graph plans fn block.id 0 plan.env block.body block.ending nr nb = .ok segment ∧
      stored.blocks.find? (·.id == block.id) = some
        ⟨block.id, plan.params, segment.body, segment.ending, block.boundaryOrigins ++ segment.boundaryOrigins⟩ ∧
      ∀ extra ∈ segment.extraBlocks, extra ∈ stored.blocks.toList := by
  obtain ⟨physical, stored, found, lowered⟩ := buildSSA_function_lookup built source
  obtain ⟨plan, nr, nb, segment, selected, emitted, inGraph, extras⟩ := lowerFunction_head lowered member
  have unique := buildSSA_blockIdsNodup built (AList.lookup_mem found)
  exact ⟨physical, stored, plan, nr, nb, segment, found, selected, emitted, findBlock_of_mem unique inGraph, extras⟩

open Register in
/-- Find the lowering for any instruction suffix, including a suffix resumed
in a residual continuation. The suffix occupies the end of a stored block
and has that block's terminator. -/
theorem buildSSA_stored_suffix {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : EarlySSA slice profile} (built : buildSSA memory = .ok ssa)
    {fn locals graph} (source : AList.lookup memory.functions fn = some (locals, graph))
    {block : EarlyMemBlock slice} (member : block ∈ graph.blocks.toList)
    {offset : Nat} (inside : offset ≤ block.body.length) :
    ∃ (physical : LocalTypes EarlyTy) (stored : EarlySSAGraph slice)
        (block' : EarlySSABlock slice) (env : Env slice) (nr nb : Nat)
        (segment : LoweredSegment slice) (prelude : Body slice),
      AList.lookup ssa.functions fn = some (physical, stored) ∧
      stored.blocks.find? (·.id == block'.id) = some block' ∧
      lowerInsts ((AList.lookup memory.storage fn).getD []) graph (computeBlockPlans graph).1
        fn block.id offset env (block.body.drop offset) block.ending nr nb = .ok segment ∧
      block'.body = prelude ++ segment.body ∧ block'.ending = segment.ending ∧
      ∀ extra ∈ segment.extraBlocks, extra ∈ stored.blocks.toList := by
  obtain ⟨physical, stored, plan, nr, nb, headSegment, found, _, lowered, head, extras⟩ :=
    buildSSA_stored_head built source member
  obtain ⟨env, nr, nb, segment, tail, included⟩ := lowerInsts_drop inside lowered
  simp only [Nat.zero_add] at tail
  have valid := buildSSA_blockIdsNodup built (AList.lookup_mem found)
  have aux := fun extra member => extras extra (included.2 extra member)
  rcases included.1 with ⟨prelude, body, ending⟩ | ⟨continuation, inExtras, prelude, body, ending⟩
  · exact ⟨_, _, ⟨block.id, plan.params, headSegment.body, headSegment.ending,
      block.boundaryOrigins ++ headSegment.boundaryOrigins⟩, env, nr, nb, segment, prelude, found, head, tail,
      body, ending, aux⟩
  · exact ⟨_, _, continuation, env, nr, nb, segment, prelude, found,
      findBlock_of_mem valid (extras continuation inExtras), tail, body, ending, aux⟩

theorem buildSSA_checkedResidual {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    memory.SSAResidualChecksSupported = true := by
  cases verdict : memory.SSAResidualChecksSupported
  · have refused := (preflightResidualChecks_refuses_iff memory).mpr verdict
    simp [buildSSA, refused, bind, Except.bind] at built
  · rfl

/-- A successful build has checked the original Memory body before promotion. -/
theorem buildSSA_checkedLifetime {slice : Slice} {profile : Profile} {memory : EarlyMem slice profile}
    {ssa : Register.EarlySSA slice profile} (built : buildSSA memory = .ok ssa) :
    SSALifetimes.check memory = true := by
  cases checked : SSALifetimes.check memory with
  | true => rfl
  | false =>
    have refused := (preflightLifetimes_refuses_iff memory).mpr checked
    cases residual : preflightResidualChecks memory with
    | error => simp [buildSSA, residual, bind, Except.bind] at built
    | ok => simp [buildSSA, residual, refused, bind, Except.bind] at built

end Concrete.Memory.ReferenceSSA
