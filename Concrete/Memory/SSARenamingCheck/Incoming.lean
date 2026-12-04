import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Memory.SSARenamingCheck.Work

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA

variable {slice : Slice} {α : Type}

private def successors [DecidableEq α] (edges : List (α × α)) (node : α) : List α :=
  (edges.filter fun edge => edge.1 == node).map Prod.snd

private theorem mem_successors [DecidableEq α] {edges : List (α × α)} {node next : α} :
    next ∈ successors edges node ↔ (node, next) ∈ edges := by
  simp only [successors, List.mem_map, List.mem_filter, beq_iff_eq]
  constructor
  · rintro ⟨⟨src, dst⟩, ⟨edge, rfl⟩, rfl⟩
    exact edge
  · intro edge
    exact ⟨(node, next), ⟨edge, rfl⟩, rfl⟩

private def adjacency [DecidableEq α] (site : Occurrence)
    (nodes : List α) (edges : List (α × α)) :
    CheckM { table : AList α (List α) // table = nodes.map fun n => (n, successors edges n) } :=
  meteredMap site _ (fun node => do
    let outgoing ← meteredFilter site (fun edge => edge.1 == node)
      (fun _ => pure ⟨_, rfl⟩) edges
    let targets ← meteredMap site Prod.snd (fun _ => pure ⟨_, rfl⟩) outgoing.val
    return ⟨(node, targets.val), by rw [targets.property, outgoing.property]; rfl⟩) nodes

private theorem lookup_adjacency [DecidableEq α] {nodes : List α} (edges : List (α × α))
    {node : α} (member : node ∈ nodes) :
    AList.lookup (nodes.map fun n => (n, successors edges n)) node =
      some (successors edges node) := by
  induction nodes with
  | nil => cases member
  | cons head rest ih =>
    by_cases same : head = node
    · simp [same, AList.lookup]
    · simp [AList.lookup, same, ih ((List.mem_cons.mp member).resolve_left (Ne.symm same))]

private structure FloodResult (nodes : List α) (edges : List (α × α)) (entry : α) where
  visited : List α
  sound : ∀ x ∈ visited, Reachable nodes edges entry x
  complete : ∀ x, Reachable nodes edges entry x → x ∈ visited

/-- The pending list contains the entry or a successor of a visited node.
Remaining nodes bound the number of expansions, even when a cycle enqueues
a vertex more than once. -/
private def flood [DecidableEq α] (site : Occurrence) (nodes : List α) (edges : List (α × α))
    (entry : α) (table : AList α (List α))
    (tableEq : table = nodes.map fun n => (n, successors edges n))
    (fuel : Nat) (remaining pending visited : List α)
    (budget : remaining.length * (edges.length + 1) + pending.length ≤ fuel)
    (available : ∀ x ∈ nodes, x ∈ remaining ∨ x ∈ visited)
    (remainingNodes : ∀ x ∈ remaining, x ∈ nodes)
    (sound : ∀ x ∈ visited, Reachable nodes edges entry x)
    (pendingSound : ∀ x ∈ pending, x ∈ nodes → Reachable nodes edges entry x)
    (root : entry ∈ nodes → entry ∈ visited ∨ entry ∈ pending)
    (closed : ∀ a ∈ visited, ∀ b ∈ nodes, (a, b) ∈ edges → b ∈ visited ∨ b ∈ pending) :
    CheckM (FloodResult nodes edges entry) :=
  match fuel, pending with
  | _, [] => pure ⟨visited, sound, fun _ path => by
      induction path with
      | refl member _ => exact (root member).resolve_right (by simp)
      | snoc _ edge member _ ih => exact (closed _ ih _ member edge).resolve_right (by simp)⟩
  | 0, _ :: _ => False.elim (by simp only [List.length_cons] at budget; omega)
  | fuel + 1, node :: rest => do
    tick site
    let present ← meteredContains site remaining node
    if found : present.val = true then
      have member := List.contains_iff_mem.mp (present.property.symm.trans found)
      have inNodes := remainingNodes node member
      have reachable := pendingSound node List.mem_cons_self inNodes
      let row ← meteredLookup site node table
      let outgoing := row.val.getD []
      have outgoingEq : outgoing = successors edges node := by
        simp [outgoing, row.property, tableEq, lookup_adjacency edges inNodes]
      let unseen ← meteredEraseFirst site node remaining
      chargeRows site outgoing
      flood site nodes edges entry table tableEq fuel unseen.val (outgoing ++ rest) (node :: visited)
        (by
          have bound : outgoing.length ≤ edges.length := by
            rw [outgoingEq, successors, List.length_map]
            exact List.length_filter_le ..
          have positive := List.length_pos_of_mem member
          rw [unseen.property, List.length_erase_of_mem member, List.length_append]
          have factor : remaining.length = (remaining.length - 1) + 1 := by omega
          have expanded : remaining.length * (edges.length + 1) =
              (remaining.length - 1) * (edges.length + 1) + (edges.length + 1) := by
            conv => lhs; rw [factor, Nat.add_mul, Nat.one_mul]
          simp only [List.length_cons, expanded] at budget
          omega)
        (by
          intro x hx
          by_cases same : x = node
          · exact .inr (same ▸ List.mem_cons_self)
          · rcases available x hx with left | right
            · apply Or.inl
              rw [unseen.property]
              exact (List.mem_erase_of_ne same).mpr left
            · exact .inr (List.mem_cons_of_mem node right))
        (fun x hx => remainingNodes x (List.mem_of_mem_erase (unseen.property ▸ hx)))
        (by
          intro x hx
          rcases List.mem_cons.mp hx with rfl | prior
          · exact reachable
          · exact sound x prior)
        (by
          intro x hx valid
          rcases List.mem_append.mp hx with edge | queued
          · exact .snoc reachable (mem_successors.mp (outgoingEq ▸ edge)) valid (by simp)
          · exact pendingSound x (List.mem_cons_of_mem _ queued) valid)
        (by
          intro valid
          rcases root valid with done | queued
          · exact .inl (List.mem_cons_of_mem _ done)
          · rcases List.mem_cons.mp queued with same | later
            · exact .inl (List.mem_cons.mpr (.inl same))
            · exact .inr (List.mem_append_right _ later))
        (by
          intro a ha b hb edge
          rcases List.mem_cons.mp ha with rfl | old
          · exact .inr (List.mem_append_left _ (outgoingEq.symm ▸ mem_successors.mpr edge))
          · rcases closed a old b hb edge with done | queued
            · exact .inl (List.mem_cons_of_mem _ done)
            · rcases List.mem_cons.mp queued with same | later
              · exact .inl (List.mem_cons.mpr (.inl same))
              · exact .inr (List.mem_append_right _ later))
    else
      have absent : node ∉ remaining := by
        intro member
        exact found (present.property.trans (List.contains_iff_mem.mpr member))
      have stay : ∀ x ∈ nodes, x ∈ visited ∨ x ∈ node :: rest → x ∈ visited ∨ x ∈ rest := by
        intro x valid covered
        rcases covered with done | queued
        · exact .inl done
        · rcases List.mem_cons.mp queued with rfl | later
          · exact .inl ((available _ valid).resolve_left absent)
          · exact .inr later
      flood site nodes edges entry table tableEq fuel remaining rest visited
        (by simp only [List.length_cons] at budget; omega) available remainingNodes sound
        (fun x hx => pendingSound x (List.mem_cons_of_mem _ hx))
        (fun valid => stay entry valid (root valid))
        (fun a ha b hb edge => stay b hb (closed a ha b hb edge))
termination_by structural fuel

private theorem reachLoop_filter [DecidableEq α] (nodes : List α) (edges : List (α × α))
    (fuel : Nat) (p : α → Bool) :
    ∃ q, reachGraphLoop nodes edges none fuel (nodes.filter p) = nodes.filter q := by
  induction fuel generalizing p with
  | zero => exact ⟨p, rfl⟩
  | succ fuel ih =>
    rw [reachGraphLoop]
    split
    · exact ⟨p, rfl⟩
    · exact ih _

private def reachUsing [DecidableEq α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (entry : α)
    (table : { rows : AList α (List α) // rows = nodes.map fun n => (n, successors edges n) }) :
    CheckM { result : List α // result = reachGraph nodes edges none entry } := do
  chargeRows site nodes
  chargeRows site edges
  let result ← flood site nodes edges entry table.val table.property
    (nodes.length * (edges.length + 1) + 1) nodes [entry] [] (Nat.le_refl _)
    (fun _ h => .inl h) (fun _ h => h) (by simp)
    (by intro x hx valid; obtain rfl : x = entry := List.mem_singleton.mp hx; exact .refl valid (by simp))
    (fun _ => .inr List.mem_cons_self) (by simp)
  let ordered ← meteredFilter site result.visited.contains
    (fun node => meteredContains site result.visited node) nodes
  return ⟨ordered.val, by
    obtain ⟨q, projection⟩ := reachLoop_filter nodes edges nodes.length
      (fun v => v == entry && notAvoided none v)
    have spec : reachGraph nodes edges none entry = nodes.filter q := projection
    rw [ordered.property, spec]
    apply List.filter_congr
    intro x hx
    apply Bool.eq_iff_iff.mpr
    rw [List.contains_iff_mem, ← and_iff_right (b := q x = true) hx, ← List.mem_filter, ← spec, mem_reachGraph_iff]
    exact ⟨result.sound x, result.complete x⟩⟩

private def reach [DecidableEq α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (entry : α) :
    CheckM { result : List α // result = reachGraph nodes edges none entry } := do
  reachUsing site nodes edges entry (← adjacency site nodes edges)

private def starts (site : Occurrence) (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) : CheckM { result : List BlockId // result = cfgBindingStarts nodes edges entry } := do
  let table ← adjacency site nodes edges
  let fromEntry ← reachUsing site nodes edges entry table
  let missing ← meteredAny site (fun id => !(fromEntry.val.contains id)) (fun id => do
    let found ← meteredContains site fromEntry.val id
    return ⟨!found.val, by rw [found.property]⟩) nodes
  have allEq : (!missing.val) = nodes.all fromEntry.val.contains := by
    rw [missing.property, List.all_eq_not_any_not]
  if h : (!missing.val) = true then
    return ⟨[entry], by simp [cfgBindingStarts, ← fromEntry.property, ← allEq, h]⟩
  else
    let paths ← meteredMap site (fun id => (id, reachGraph nodes edges none id)) (fun id => do
      let reachable ← reachUsing site nodes edges id table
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
          let path ← meteredLookup site id paths.val
          let successors := path.val.getD []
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
              successors, path.property]⟩) nodes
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

private def argumentEventsSpec {Ty : Type} {Lit : Ty → Type} :
    {types : List Ty} → Args (MemoryRead Ty Lit) types → List (BindingEvent Ty)
  | _, .nil => []
  | _, .cons read rest => read.bindingEvents ++ argumentEventsSpec rest

private def argumentEvents {Ty : Type} {Lit : Ty → Type}
    (site : Occurrence) : {types : List Ty} → (args : Args (MemoryRead Ty Lit) types) →
    CheckM { events : List (BindingEvent Ty) // events = argumentEventsSpec args }
  | _, .nil => pure ⟨[], rfl⟩
  | _, .cons read rest => do
    tick site
    let tail ← argumentEvents site rest
    return ⟨read.bindingEvents ++ tail.val, by rw [tail.property]; rfl⟩

private def instructionEvents {Ty : Type} {lang : LoweringLanguage Ty}
    (site : Occurrence) (isCopy : Ty → Bool) : (inst : MemoryInst lang) →
    CheckM { events : List (BindingEvent Ty) // events = inst.bindingEvents isCopy }
  | .op dst _ args _ _ => do
    let reads ← argumentEvents site args
    let events ← meteredAppend site (MemoryPlace.bindingWrites dst) reads.val
    return ⟨events.val, by
      rw [events.property, reads.property]
      simp only [MemoryInst.bindingEvents]
      congr 1
      rename_i opcode types ty operation checks addresses
      clear events reads operation checks addresses dst
      induction args with
      | nil => rfl
      | cons read rest ih =>
        change read.bindingEvents ++ argumentEventsSpec rest = _
        rw [ih]
        rfl⟩
  | .call _ dst args _ => do
    let reads ← meteredFlatMap site (fun p => p.2.bindingEvents) (fun _ => pure ⟨_, rfl⟩) args
    let events ← meteredAppend site (dst.toList.flatMap fun d => MemoryPlace.bindingWrites d.2) reads.val
    return ⟨events.val, by rw [events.property, reads.property]; rfl⟩
  | .destructure (ty := ty) src bindings => do
    let writes ← meteredFlatMap site (fun binding => MemoryPlace.bindingWrites binding.2.2)
      (fun _ => pure ⟨_, rfl⟩) bindings
    let read : MemoryRead Ty lang.literal ty := if isCopy ty then .copy src else .move src
    return ⟨read.bindingEvents ++ writes.val, by rw [writes.property]; rfl⟩
  | .bind dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .assign dst src => pure ⟨src.bindingEvents ++ MemoryPlace.bindingWrites dst, rfl⟩
  | .addWithOverflow _ dst flag lhs rhs =>
    pure ⟨lhs.bindingEvents ++ rhs.bindingEvents ++
      MemoryPlace.bindingWrites dst ++ MemoryPlace.bindingWrites flag, rfl⟩
  | .beginLifetime _ => pure ⟨[], rfl⟩
  | .endLifetime root => pure ⟨[.forget root], rfl⟩

private def terminatorEvents {Ty : Type} {lang : LoweringLanguage Ty} :
    MemoryTerm lang → List (BindingEvent Ty)
  | .ret arg => arg.toList.flatMap (fun p => p.2.bindingEvents)
  | .branch test _ _ => test.bindingEvents
  | _ => []

private theorem observedEvents_eq {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (block : MemoryBlock lang) (isCopy : Ty → Bool) :
    observedEvents block isCopy =
      (block.body.flatMap fun op => op.instruction.bindingEvents isCopy) ++
      terminatorEvents block.ending ++
      block.ending.successors.flatMap (fun edge => edge.arguments.flatMap fun p => p.2.bindingEvents) := by
  cases block
  rename_i ending
  cases ending <;> with_unfolding_all rfl

private def blockEvents {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (site : Occurrence) (isCopy : Ty → Bool) (block : MemoryBlock lang) :
    CheckM { events : List (BindingEvent Ty) // events = observedEvents block isCopy } := do
  let body ← meteredFlatMap site (fun op => op.instruction.bindingEvents isCopy)
    (fun op => instructionEvents site isCopy op.instruction) block.body
  let edges ← meteredFlatMap site (fun edge => edge.arguments.flatMap fun p => p.2.bindingEvents)
    (fun edge => meteredFlatMap site (fun p => p.2.bindingEvents) (fun _ => pure ⟨_, rfl⟩)
      edge.arguments) block.ending.successors
  let prefixEvents ← meteredAppend site (terminatorEvents block.ending) body.val
  let events ← meteredAppend site edges.val prefixEvents.val
  return ⟨events.val, by
    rw [observedEvents_eq, events.property, prefixEvents.property, body.property, edges.property]⟩

private def collectFacts {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (site : Occurrence) (graph : MemoryGraph lang) (isCopy : Ty → Bool)
    (blocks : { rows : List (MemoryBlock lang) // rows = graph.blocks.toList }) :
    CheckM { facts : List (PlaceId × Ty) // facts = readFacts graph isCopy } := do
  let events ← meteredFlatMap site (fun b => observedEvents b isCopy)
    (blockEvents site isCopy) blocks.val
  let reads ← meteredFilterMap site (fun
    | .read root ty => some (root, ty)
    | _ => none) events.val
  let facts ← meteredDedup site reads.val
  return ⟨facts.val, by rw [facts.property, reads.property, events.property, blocks.property]; rfl⟩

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
  let graphRows ← meteredArrayRows site graph.blocks
  let blocks := graphRows.val
  let facts ← collectFacts site graph isCopy graphRows
  let roots ← starts site (blocks.map Block.id)
    (blocks.flatMap fun b => b.ending.successors.map fun e => (b.id, e.target)) graph.entry
  let table ← meteredMap site (fun (fact : Fact) =>
    (fact, bindingClosure (requirements graph isCopy graph.bindingStarts fact.1 fact.2))) (fun (fact : Fact) => do
    chargeRows site roots.val
    for block in blocks do chargeBlock site block
    let result ← closure site (requirements graph isCopy roots.val fact.1 fact.2)
    return ⟨(fact, result.val), by
      rw [result.property, roots.property]
      simp only [blocks, graphRows.property]
      rfl⟩) facts.val
  return ⟨table.val, by rw [table.property, facts.property]; rfl⟩

def IncomingAnalysis.atBlock {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (site : Occurrence) (id : BlockId) :
    CheckM { facts : List Fact //
      facts = graph.incomingBindings (sliceLanguage slice).operands.isCopy id } := do
  let live ← meteredFilter site (fun row => row.2.contains (bindingBlock id))
    (fun row => meteredContains site row.2 (bindingBlock id)) analysis.rows
  let slots ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) live.val
  return ⟨slots.val, by rw [slots.property, live.property]; exact analysis.bindings_eq id⟩

def checkIncomingSlots (site : Occurrence) (params : List (Sigma (MemoryPlace EarlyTy)))
    (live : List Fact) : CheckM { slots : List Fact // slots = mergeIncomingSlots (virtualParamsOf params) live } := do
  chargeRows site params
  let virtual := virtualParamsOf params
  let inherited ← meteredFilter site (fun fact => !(virtual.any (·.1 == fact.1)))
    (fun fact => do
      let shadowed ← meteredAny site (·.1 == fact.1) (fun _ => pure ⟨_, rfl⟩) virtual
      return ⟨!shadowed.val, by rw [shadowed.property]⟩) live
  chargeRows site virtual
  return ⟨virtual ++ inherited.val, by rw [inherited.property]; rfl⟩

end Concrete.Memory.SSARenamingCheck
