import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Memory.SSARenamingCheck.Work

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA

variable {slice : Slice} {α : Type}

private def expand [DecidableEq α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (reached : List α) :
    CheckM { result : List α // result = expandGraph nodes edges none reached } :=
  meteredFilter site _ (fun node => do
    let known ← meteredContains site reached node
    if h : known.val = true then
      return ⟨true, by
        change true = (reached.contains node || _)
        rw [← known.property, h, Bool.true_or]⟩
    else
      let pred ← meteredAny site (fun e => reached.contains e.1 && e.2 == node) (fun e => do
        let found ← meteredContains site reached e.1
        return ⟨found.val && e.2 == node, by rw [found.property]⟩) edges
      return ⟨pred.val, by
        change pred.val = (reached.contains node || _)
        rw [← known.property, Bool.eq_false_iff.mpr h, Bool.false_or, pred.property]⟩) nodes

private def reachLoop [DecidableEq α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) :
    (fuel : Nat) → (reached : List α) →
      CheckM { result : List α // result = reachGraphLoop nodes edges none fuel reached }
  | 0, reached => pure ⟨reached, rfl⟩
  | fuel + 1, reached => do
    let next ← expand site nodes edges reached
    chargeRows site next.val
    if h : (next.val == reached) = true then
      return ⟨reached, by simp [reachGraphLoop, ← next.property, h]⟩
    else
      let tail ← reachLoop site nodes edges fuel next.val
      return ⟨tail.val, by simp [reachGraphLoop, ← next.property, h, tail.property]⟩

private def reach [DecidableEq α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (entry : α) :
    CheckM { result : List α // result = reachGraph nodes edges none entry } := do
  chargeRows site nodes
  reachLoop site nodes edges nodes.length (nodes.filter fun v => v == entry && notAvoided none v)

private def starts (site : Occurrence) (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) : CheckM { result : List BlockId // result = cfgBindingStarts nodes edges entry } := do
  let fromEntry ← reach site nodes edges entry
  let missing ← meteredAny site (fun id => !(fromEntry.val.contains id)) (fun id => do
    let found ← meteredContains site fromEntry.val id
    return ⟨!found.val, by rw [found.property]⟩) nodes
  have allEq : (!missing.val) = nodes.all fromEntry.val.contains := by
    rw [missing.property, List.all_eq_not_any_not]
  if h : (!missing.val) = true then
    return ⟨[entry], by simp [cfgBindingStarts, ← fromEntry.property, ← allEq, h]⟩
  else
    let paths ← meteredMap site (fun id => (id, reachGraph nodes edges none id)) (fun id => do
      let reachable ← reach site nodes edges id
      return ⟨(id, reachable.val), by rw [reachable.property]⟩) nodes
    let selected ← meteredFilter site (fun id => id == entry ||
      (!fromEntry.val.contains id && paths.val.all fun (other, seen) =>
        !seen.contains id || (((AList.lookup paths.val id).getD []).contains other &&
          decide (id.id ≤ other.id)))) (fun id => do
      if same : (id == entry) = true then
        return ⟨true, by simp only [same, Bool.true_or]⟩
      else
        let reachable ← meteredContains site fromEntry.val id
        if present : reachable.val = true then
          return ⟨false, by
            simp only [← reachable.property, present, Bool.not_true, Bool.false_and, Bool.or_false]
            exact (Bool.eq_false_iff.mpr same).symm⟩
        else
          chargeRows site paths.val
          let successors := (AList.lookup paths.val id).getD []
          let excluded ← meteredAny site
            (fun (other, seen) => !(!seen.contains id ||
              (successors.contains other && decide (id.id ≤ other.id))))
            (fun (other, seen) => do
              let back ← meteredContains site seen id
              if found : back.val = true then
                let forward ← meteredContains site successors other
                return ⟨!(forward.val && decide (id.id ≤ other.id)), by
                  simp only [← back.property, found, Bool.not_true, Bool.false_or, forward.property]⟩
              else
                return ⟨false, by simp only [← back.property, Bool.eq_false_iff.mpr found, Bool.not_false, Bool.true_or, Bool.not_true]⟩) paths.val
          return ⟨!excluded.val, by
            simp only [Bool.eq_false_iff.mpr same, ← reachable.property, Bool.eq_false_iff.mpr present,
              Bool.not_false, Bool.true_and, Bool.false_or, excluded.property, List.all_eq_not_any_not,
              successors]⟩) nodes
    return ⟨selected.val, by
      simp [cfgBindingStarts, ← fromEntry.property, ← allEq, h, ← paths.property, selected.property]⟩

-- Recover the components of the sealed specification by definitional equality.
-- The equations pin the decomposition without depending on generated private names.
private structure BindingSpec (Ty : Type) (lang : LoweringLanguage Ty) where
  Node : Type
  nodeEq : DecidableEq Node
  block : BlockId → Node
  closure : List BindingRequirement → List Node
  reqs : MemoryGraph lang → (Ty → Bool) → List BlockId → PlaceId → Ty → List BindingRequirement
  facts : MemoryGraph lang → (Ty → Bool) → List (PlaceId × Ty)

private def bindingSpec {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { spec : BindingSpec Ty lang // ∀ graph isCopy id,
      graph.incomingBindings isCopy id = (spec.facts graph isCopy).filter fun fact =>
        @List.contains spec.Node (@instBEqOfDecidableEq _ spec.nodeEq)
          (spec.closure (spec.reqs graph isCopy graph.bindingStarts fact.1 fact.2)) (spec.block id) } := by
  refine' ⟨⟨_, _, _, _, _, _⟩, _⟩
  rotate_left 6
  intro graph isCopy id
  dsimp [MemoryGraph.incomingBindings]
  rfl
private abbrev BindingNode := (bindingSpec (Ty := EarlyTy) (lang := EarlyLowering slice0)).val.Node
private instance : DecidableEq BindingNode :=
  (bindingSpec (Ty := EarlyTy) (lang := EarlyLowering slice0)).val.nodeEq
private abbrev bindingClosure := (bindingSpec (Ty := EarlyTy) (lang := EarlyLowering slice0)).val.closure

private structure ClosureParts where
  start : BindingNode
  failure : BindingNode
  edge : BindingRequirement → BindingNode × BindingNode

private def closureParts :
    { parts : ClosureParts // ∀ reqs, bindingClosure reqs =
      let edges := reqs.map parts.edge
      let nodes := (parts.start :: parts.failure :: edges.flatMap fun e => [e.1, e.2]).eraseDups
      reachGraph nodes edges none parts.start } := by
  refine' ⟨⟨_, _, _⟩, _⟩
  rotate_left 3
  intro reqs
  dsimp only
  with_unfolding_all rfl

private abbrev readFacts {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :=
  (bindingSpec (Ty := Ty) (lang := lang)).val.facts

private def obs {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { events : MemoryBlock lang → (Ty → Bool) → List (BindingEvent Ty) // ∀ graph isCopy,
      readFacts graph isCopy = ((graph.blocks.toList.flatMap fun b => events b isCopy).filterMap fun
        | .read root ty => some (root, ty)
        | _ => none).eraseDups } := by
  refine' ⟨_, _⟩
  rotate_left
  intro graph isCopy
  with_unfolding_all rfl

private abbrev bindingStart := closureParts.val.start
private abbrev bindingFailure := closureParts.val.failure
private abbrev bindingEdge := closureParts.val.edge
private abbrev bindingBlock :=
  (bindingSpec (Ty := EarlyTy) (lang := EarlyLowering slice0)).val.block

private abbrev requirements {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :=
  (bindingSpec (Ty := Ty) (lang := lang)).val.reqs

private abbrev observedEvents {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :=
  (obs (Ty := Ty) (lang := lang)).val

private def closure (site : Occurrence) (reqs : List BindingRequirement) :
    CheckM { result : List BindingNode // result = bindingClosure reqs } := do
  chargeRows site reqs
  let edges := reqs.map bindingEdge
  let nodes ← meteredDedup site (bindingStart :: bindingFailure ::
    edges.flatMap fun e => [e.1, e.2])
  let reached ← reach site nodes.val edges bindingStart
  return ⟨reached.val, by rw [reached.property, nodes.property]; rfl⟩

private def chargeArgs (site : Occurrence) {F : EarlyTy → Type} :
    {types : List EarlyTy} → Args F types → CheckM Unit
  | _, .nil => pure ()
  | _, .cons _ rest => do
    tick site
    chargeArgs site rest

-- Each parameter, instruction operand, and edge argument contributes only
-- a bounded number of binding events or requirements.
private def chargeBlock (site : Occurrence) (block : EarlyMemBlock slice) : CheckM Unit := do
  tick site
  chargeRows site block.params
  for op in block.body do
    tick site
    match op.instruction with
    | .op _ _ args _ _ => chargeArgs site args
    | .call _ _ args _ => chargeRows site args
    | .destructure _ bindings => chargeRows site bindings
    | _ => pure ()
  for edge in block.ending.successors do
    tick site
    chargeRows site edge.arguments

private abbrev Fact := PlaceId × EarlyTy

private def closures (graph : EarlyMemGraph slice) (isCopy : EarlyTy → Bool) (facts : List Fact) :=
  let roots := graph.bindingStarts
  facts.map fun fact => (fact, bindingClosure (requirements graph isCopy roots fact.1 fact.2))

private def collectFacts {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (site : Occurrence) (graph : MemoryGraph lang) (isCopy : Ty → Bool) :
    CheckM { facts : List (PlaceId × Ty) // facts = readFacts graph isCopy } := do
  let events := graph.blocks.toList.flatMap fun b => observedEvents b isCopy
  chargeRows site events
  meteredDedup site (events.filterMap fun
    | .read root ty => some (root, ty)
    | _ => none)

/-- One ordered table of binding closures for the entire function. Each edge
uses its projection, which agrees with the sealed incoming-binding specification. -/
structure IncomingAnalysis (graph : EarlyMemGraph slice) where
  rows : List (Fact × List BindingNode)
  exactRows : rows = closures graph (sliceLanguage slice).operands.isCopy
    (readFacts graph (sliceLanguage slice).operands.isCopy)

/-- Candidate construction shares the same closures before validation starts. -/
def incomingAnalysis (graph : EarlyMemGraph slice) : IncomingAnalysis graph :=
  ⟨_, rfl⟩

def IncomingAnalysis.bindings {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (id : BlockId) : List Fact :=
  (analysis.rows.filter fun row => row.2.contains (bindingBlock id)).map Prod.fst

theorem IncomingAnalysis.bindings_eq {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (id : BlockId) :
    analysis.bindings id = graph.incomingBindings (sliceLanguage slice).operands.isCopy id := by
  rw [IncomingAnalysis.bindings, analysis.exactRows]
  simp [closures, MemoryGraph.incomingBindings, List.filter_map, List.map_map, Function.comp_def]
  with_unfolding_all rfl

def checkIncoming (site : Occurrence) (graph : EarlyMemGraph slice) : CheckM (IncomingAnalysis graph) := do
  let isCopy := (sliceLanguage slice).operands.isCopy
  let blocks := graph.blocks.toList
  for block in blocks do chargeBlock site block
  let facts ← collectFacts site graph isCopy
  let roots ← starts site (blocks.map Block.id)
    (blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target)) graph.entry
  let table ← meteredMap site (fun (fact : Fact) =>
    (fact, bindingClosure (requirements graph isCopy graph.bindingStarts fact.1 fact.2))) (fun (fact : Fact) => do
    chargeRows site roots.val
    for block in blocks do chargeBlock site block
    let result ← closure site (requirements graph isCopy roots.val fact.1 fact.2)
    return ⟨(fact, result.val), by rw [result.property, roots.property]; rfl⟩) facts.val
  return ⟨table.val, by rw [table.property, facts.property]; rfl⟩

def IncomingAnalysis.atBlock {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (site : Occurrence) (id : BlockId) :
    CheckM { facts : List Fact //
      facts = graph.incomingBindings (sliceLanguage slice).operands.isCopy id } := do
  let live ← meteredFilter site (fun row => row.2.contains (bindingBlock id))
    (fun row => meteredContains site row.2 (bindingBlock id)) analysis.rows
  return ⟨live.val.map Prod.fst, by rw [live.property]; exact analysis.bindings_eq id⟩

def checkIncomingSlots (site : Occurrence) (params : List (Sigma (MemoryPlace EarlyTy)))
    (live : List Fact) : CheckM { slots : List Fact // slots = mergeIncomingSlots (virtualParamsOf params) live } := do
  chargeRows site params
  let virtual := virtualParamsOf params
  let inherited ← meteredFilter site (fun fact => !(virtual.any (·.1 == fact.1)))
    (fun fact => do
      let shadowed ← meteredAny site (·.1 == fact.1) (fun _ => pure ⟨_, rfl⟩) virtual
      return ⟨!shadowed.val, by rw [shadowed.property]⟩) live
  return ⟨virtual ++ inherited.val, by rw [inherited.property]; rfl⟩

end Concrete.Memory.SSARenamingCheck
