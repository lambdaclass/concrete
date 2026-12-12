import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Memory.SSARenamingCheck.KeyIndex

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

private structure FloodResult (nodes : List α) (edges : List (α × α)) (entry : α) where
  visited : List α
  sound : ∀ x ∈ visited, Reachable nodes edges entry x
  complete : ∀ x, Reachable nodes edges entry x → x ∈ visited

/-- The pending list contains the entry or a successor of a visited node.
Remaining nodes bound the number of expansions, even when a cycle enqueues
a vertex more than once. -/
private def flood [DecidableEq α] [EqualityWork α] [DistinctKey α]
    (site : Occurrence) (nodes : List α) (edges : List (α × α))
    (entry : α) (table : KeyBuckets edges) (domain : KeySet nodes)
    (fuel : Nat) (pending : List α) {visited : List α} (seen : KeySet visited)
    (count capacity : Nat)
    (countEq : count = visited.length) (capacityEq : capacity = nodes.length)
    (unique : visited.Nodup) (subset : visited ⊆ nodes)
    (budget : (capacity - count) * (edges.length + 1) + pending.length ≤ fuel)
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
    let valid ← domain.contains site node
    let done ← seen.contains site node
    if found : valid.val = true ∧ done.val = false then
      have inNodes := List.contains_iff_mem.mp (valid.property.symm.trans found.1)
      have new : node ∉ visited := by
        intro member
        have hit := done.property.trans (List.contains_iff_mem.mpr member)
        rw [found.2] at hit
        contradiction
      have reachable := pendingSound node List.mem_cons_self inNodes
      let row ← table.find site node
      let outgoing := row.val
      have outgoingEq : outgoing = successors edges node := row.property
      let reached ← seen.insert site node
      let pending ← meteredAppend site rest outgoing
      have nextUnique : (node :: visited).Nodup := List.nodup_cons.mpr ⟨new, unique⟩
      have nextSubset : node :: visited ⊆ nodes := by
        intro x hx
        rcases List.mem_cons.mp hx with rfl | old
        · exact inNodes
        · exact subset old
      flood site nodes edges entry table domain fuel pending.val reached (count + 1) capacity
        (by simp [countEq, List.length_cons]) capacityEq nextUnique nextSubset
        (by
          rw [pending.property]
          have bound : outgoing.length ≤ edges.length := by
            rw [outgoingEq, successors, List.length_map]
            exact List.length_filter_le ..
          have fits := nextUnique.length_le_of_subset nextSubset
          simp only [List.length_cons, ← countEq, ← capacityEq] at fits
          have factor : capacity - count = (capacity - (count + 1)) + 1 := by omega
          rw [factor, Nat.add_mul, Nat.one_mul, List.length_cons] at budget
          rw [List.length_append]
          omega)
        (by
          intro x hx
          rcases List.mem_cons.mp hx with rfl | prior
          · exact reachable
          · exact sound x prior)
        (by
          rw [pending.property]
          intro x hx valid
          rcases List.mem_append.mp hx with edge | queued
          · exact .snoc reachable (mem_successors.mp (outgoingEq ▸ edge)) valid (by simp)
          · exact pendingSound x (List.mem_cons_of_mem _ queued) valid)
        (by
          rw [pending.property]
          intro valid
          rcases root valid with done | queued
          · exact .inl (List.mem_cons_of_mem _ done)
          · rcases List.mem_cons.mp queued with same | later
            · exact .inl (List.mem_cons.mpr (.inl same))
            · exact .inr (List.mem_append_right _ later))
        (by
          rw [pending.property]
          intro a ha b hb edge
          rcases List.mem_cons.mp ha with rfl | old
          · exact .inr (List.mem_append_left _ (outgoingEq.symm ▸ mem_successors.mpr edge))
          · rcases closed a old b hb edge with done | queued
            · exact .inl (List.mem_cons_of_mem _ done)
            · rcases List.mem_cons.mp queued with same | later
              · exact .inl (List.mem_cons.mpr (.inl same))
              · exact .inr (List.mem_append_right _ later))
    else
      have stay : ∀ x ∈ nodes, x ∈ visited ∨ x ∈ node :: rest → x ∈ visited ∨ x ∈ rest := by
        intro x validNode covered
        rcases covered with finished | queued
        · exact .inl finished
        · rcases List.mem_cons.mp queued with rfl | later
          · apply Or.inl
            apply List.contains_iff_mem.mp
            rw [← done.property]
            have hit : valid.val = true := valid.property.trans (List.contains_iff_mem.mpr validNode)
            cases result : done.val with
            | true => rfl
            | false => exact (found ⟨hit, result⟩).elim
          · exact .inr later
      flood site nodes edges entry table domain fuel rest seen count capacity countEq capacityEq unique subset
        (by simp only [List.length_cons] at budget; omega) sound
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

private def reachUsing [DecidableEq α] [EqualityWork α] [DistinctKey α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (entry : α)
    (table : KeyBuckets edges) (domain : KeySet nodes) :
    CheckM { result : List α // result = reachGraph nodes edges none entry } := do
  let nodeCount ← meteredLength site nodes
  let edgeCount ← meteredLength site edges
  let result ← flood site nodes edges entry table domain
    (nodeCount.val * (edgeCount.val + 1) + 1) [entry] KeySet.empty 0 nodeCount.val
    rfl nodeCount.property .nil (by simp)
    (by rw [edgeCount.property]; simp)
    (by simp)
    (by intro x hx valid; obtain rfl : x = entry := List.mem_singleton.mp hx; exact .refl valid (by simp))
    (fun _ => .inr List.mem_cons_self) (by simp)
  let visited ← KeySet.build site result.visited
  let ordered ← meteredFilter site result.visited.contains (visited.contains site) nodes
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

private def reach [DecidableEq α] [EqualityWork α] [DistinctKey α] (site : Occurrence) (nodes : List α)
    (edges : List (α × α)) (entry : α) :
    CheckM { result : List α // result = reachGraph nodes edges none entry } := do
  reachUsing site nodes edges entry (← KeyBuckets.build site edges) (← KeySet.build site nodes)

private theorem reach_trans {nodes : List BlockId} {edges : List (BlockId × BlockId)}
    {a b c : BlockId} (first : Reachable nodes edges a b) (second : Reachable nodes edges b c) :
    Reachable nodes edges a c := by
  induction second with
  | refl => exact first
  | snoc _ edge member avoid ih => exact .snoc ih edge member avoid

private theorem lookup_node_map {nodes : List BlockId} (f : BlockId → α) {id : BlockId}
    (member : id ∈ nodes) :
    AList.lookup (nodes.map fun key => (key, f key)) id = some (f id) := by
  induction nodes with
  | nil => cases member
  | cons key tail ih =>
    by_cases same : key = id
    · simp [AList.lookup, same]
    · simp [AList.lookup, same, ih ((List.mem_cons.mp member).resolve_left (Ne.symm same))]

private def sparsePaths (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (fromEntry : List BlockId) : AList BlockId (List BlockId) :=
  nodes.map fun id => (id, if fromEntry.contains id then [] else reachGraph nodes edges none id)

private def startCandidate (paths : AList BlockId (List BlockId)) (id : BlockId) : Bool :=
  paths.all fun (other, seen) =>
    !seen.contains id || (((AList.lookup paths id).getD []).contains other && decide (id.id ≤ other.id))

private theorem sparseCandidate {nodes : List BlockId} {edges : List (BlockId × BlockId)}
    {entry id : BlockId} (member : id ∈ nodes) (unseen : id ∉ reachGraph nodes edges none entry) :
    startCandidate (sparsePaths nodes edges (reachGraph nodes edges none entry)) id =
      startCandidate (nodes.map fun key => (key, reachGraph nodes edges none key)) id := by
  have absent : (reachGraph nodes edges none entry).contains id = false :=
    Bool.eq_false_iff.mpr (fun h => unseen (List.contains_iff_mem.mp h))
  unfold startCandidate sparsePaths
  rw [lookup_node_map _ member, lookup_node_map _ member]
  simp only [absent, Bool.false_eq_true, ↓reduceIte, Option.getD_some]
  apply Bool.eq_iff_iff.mpr
  simp only [List.all_eq_true, List.mem_map, forall_exists_index, and_imp,
    forall_apply_eq_imp_iff₂]
  apply forall_congr'
  intro other
  apply imp_congr_right
  intro _
  by_cases hit : (reachGraph nodes edges none entry).contains other = true
  · have noPath : id ∉ reachGraph nodes edges none other := by
      intro h
      exact unseen ((mem_reachGraph_iff nodes edges none entry id).mpr (reach_trans
        ((mem_reachGraph_iff nodes edges none entry other).mp (List.contains_iff_mem.mp hit))
        ((mem_reachGraph_iff nodes edges none other id).mp h)))
    simp [noPath]
  · have unreachable : other ∉ reachGraph nodes edges none entry :=
      fun member => hit (List.contains_iff_mem.mpr member)
    simp [unreachable]

private def starts (site : Occurrence) (nodes : List BlockId) (edges : List (BlockId × BlockId))
    (entry : BlockId) : CheckM { result : List BlockId // result = cfgBindingStarts nodes edges entry } := do
  let table ← KeyBuckets.build site edges
  let domain ← KeySet.build site nodes
  let fromEntry ← reachUsing site nodes edges entry table domain
  let reached ← KeySet.build site fromEntry.val
  let missing ← meteredAny site (fun id => !(fromEntry.val.contains id)) (fun id => do
    let found ← reached.contains site id
    return ⟨!found.val, by rw [found.property]⟩) nodes
  have allEq : (!missing.val) = nodes.all fromEntry.val.contains := by
    rw [missing.property, List.all_eq_not_any_not]
  if h : (!missing.val) = true then
    return ⟨[entry], by simp [cfgBindingStarts, ← fromEntry.property, ← allEq, h]⟩
  else
    let paths ← meteredMap site
      (fun id => (id, if fromEntry.val.contains id then [] else reachGraph nodes edges none id))
      (fun id => do
        let hit ← reached.contains site id
        if found : hit.val = true then
          return ⟨(id, []), by simp only [← hit.property, found, ite_true]⟩
        else
          let reachable ← reachUsing site nodes edges id table domain
          return ⟨(id, reachable.val), by simp only [← hit.property, found, Bool.false_eq_true, ite_false, reachable.property]⟩) nodes
    let selected ← meteredFilter site (fun id => id == entry ||
      (!fromEntry.val.contains id && paths.val.all fun (other, seen) =>
        !seen.contains id || (((AList.lookup paths.val id).getD []).contains other &&
          decide (id.id ≤ other.id)))) (fun id => do
      EqualityWork.charge site (id, entry)
      if same : (id == entry) = true then
        return ⟨true, by simp only [same, Bool.true_or]⟩
      else
        let reachable ← reached.contains site id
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
                EqualityWork.charge site (id, other)
                return ⟨!(forward.val && decide (id.id ≤ other.id)), by
                  simp only [← back.property, found, Bool.not_true, Bool.false_or, forward.property]⟩
              else
                return ⟨false, by simp only [← back.property, Bool.eq_false_iff.mpr found, Bool.not_false, Bool.true_or, Bool.not_true]⟩) paths.val
          return ⟨!excluded.val, by
            simp only [Bool.eq_false_iff.mpr same, ← reachable.property, Bool.eq_false_iff.mpr present,
              Bool.not_false, Bool.true_and, Bool.false_or, excluded.property, List.all_eq_not_any_not,
              successors, path.property]⟩) nodes
    return ⟨selected.val, by
      rw [selected.property]
      simp only [cfgBindingStarts, ← fromEntry.property, ← allEq, h]
      apply List.filter_congr
      intro id member
      change (id == entry || (!fromEntry.val.contains id && startCandidate paths.val id)) =
        (id == entry || (!fromEntry.val.contains id &&
          startCandidate (nodes.map fun key => (key, reachGraph nodes edges none key)) id))
      cases present : fromEntry.val.contains id with
      | true => simp
      | false =>
        have notSeen : id ∉ reachGraph nodes edges none entry := by
          rw [← fromEntry.property]
          intro inside
          have hit := List.contains_iff_mem.mpr inside
          rw [present] at hit
          contradiction
        have pathEq : paths.val = sparsePaths nodes edges (reachGraph nodes edges none entry) :=
          paths.property.trans (congrArg (sparsePaths nodes edges) fromEntry.property)
        rw [pathEq, sparseCandidate member notSeen]⟩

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

private def readEventFact {Ty : Type} : BindingEvent Ty → Option (PlaceId × Ty)
  | .read root ty => some (root, ty)
  | _ => none

private def obs {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :
    { events : MemoryBlock lang → (Ty → Bool) → List (BindingEvent Ty) // ∀ graph isCopy,
      readFacts graph isCopy = ((graph.blocks.toList.flatMap fun b => events b isCopy).filterMap readEventFact).eraseDups } := by
  refine' ⟨_, _⟩
  rotate_left
  intro graph isCopy
  with_unfolding_all rfl

private abbrev bindingStart := closureParts.val.start
private abbrev bindingFailure := closureParts.val.failure
private abbrev bindingEdge := closureParts.val.edge

private abbrev requirements {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :=
  (bindingSpec (Ty := Ty) (lang := lang)).val.reqs

private abbrev observedEvents {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty} :=
  (obs (Ty := Ty) (lang := lang)).val

private def closure (site : Occurrence) (reqs : List BindingRequirement) :
    CheckM { result : List BindingNode // result = bindingClosure reqs } := do
  let edges ← mapRows site bindingEdge reqs
  let endpoints ← meteredFlatMap site (fun e => [e.1, e.2]) (fun _ => pure ⟨_, rfl⟩) edges.val
  let nodes ← dedupIndexed site (bindingStart :: bindingFailure :: endpoints.val)
  let reached ← reach site nodes.val edges.val bindingStart
  return ⟨reached.val, by rw [reached.property, nodes.property, endpoints.property, edges.property]; rfl⟩

private abbrev Fact := PlaceId × EarlyTy

/-- The closure table of `facts`: each fact with the closure of its requirements from `roots`. -/
private abbrev closureTable (graph : EarlyMemGraph slice) (roots : List BlockId) (facts : List Fact) :=
  facts.map fun (fact : Fact) =>
    (fact, bindingClosure (requirements graph (sliceLanguage slice).operands.isCopy roots fact.1 fact.2))

private theorem observedEvents_eq {Ty : Type} [DecidableEq Ty] {lang : LoweringLanguage Ty}
    (block : MemoryBlock lang) (isCopy : Ty → Bool) :
    observedEvents block isCopy =
      (block.body.flatMap fun op => op.instruction.bindingEvents isCopy) ++
      terminatorEvents block.ending ++
      block.ending.successors.flatMap (fun edge => edge.arguments.flatMap fun p => p.2.bindingEvents) := by
  cases block
  rename_i ending
  cases ending <;> with_unfolding_all rfl

private def blockEvents {lang : LoweringLanguage EarlyTy}
    (site : Occurrence) (isCopy : EarlyTy → Bool) (block : MemoryBlock lang) :
    CheckM { events : List (BindingEvent EarlyTy) // events = observedEvents block isCopy } := do
  let body ← meteredFlatMap site (fun op => op.instruction.bindingEvents isCopy)
    (fun op => instructionEvents site isCopy op.instruction) block.body
  let edges ← meteredFlatMap site (fun edge => edge.arguments.flatMap fun p => p.2.bindingEvents)
    (fun edge => meteredFlatMap site (fun p => p.2.bindingEvents) (fun _ => pure ⟨_, rfl⟩)
      edge.arguments) block.ending.successors
  let prefixEvents ← meteredAppend site (terminatorEvents block.ending) body.val
  let events ← meteredAppend site edges.val prefixEvents.val
  return ⟨events.val, by
    rw [observedEvents_eq, events.property, prefixEvents.property, body.property, edges.property]⟩

private def collectFacts {lang : LoweringLanguage EarlyTy}
    (site : Occurrence) (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool)
    (blocks : { rows : List (MemoryBlock lang) // rows = graph.blocks.toList }) :
    CheckM { facts : List (PlaceId × EarlyTy) // facts = readFacts graph isCopy } := do
  let events ← meteredFlatMap site (fun b => observedEvents b isCopy)
    (blockEvents site isCopy) blocks.val
  let reads ← meteredFilterMap site readEventFact events.val
  let facts ← meteredDedupFacts site reads.val
  return ⟨facts.val, by
    rw [facts.property, reads.property, events.property, blocks.property]
    exact ((obs (lang := lang)).property graph isCopy).symm⟩

private abbrev CheckedClosureRows :=
  List (Fact × Sigma (fun keys : List BindingNode => KeySet keys))

private def CheckedClosureRows.original (rows : CheckedClosureRows) : List (Fact × List BindingNode) :=
  rows.map fun (fact, index) => (fact, index.1)

/-- One ordered table of binding closures for the entire function. Each edge
uses its projection, which agrees with the sealed incoming-binding specification. -/
structure IncomingAnalysis (graph : EarlyMemGraph slice) where
  rows : List (Fact × List BindingNode)
  exactRows : rows = closureTable graph graph.bindingStarts
    (readFacts graph (sliceLanguage slice).operands.isCopy)
  indexed : Option { index : CheckedClosureRows // index.original = rows } := none

/-- Candidate construction shares the same closures before validation starts. -/
def incomingAnalysis (graph : EarlyMemGraph slice) : IncomingAnalysis graph :=
  ⟨_, rfl, none⟩

def IncomingAnalysis.bindings {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (id : BlockId) : List Fact :=
  (analysis.rows.filter fun row => row.2.contains (bindingBlock id)).map Prod.fst

theorem IncomingAnalysis.bindings_eq {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (id : BlockId) :
    analysis.bindings id = graph.incomingBindings (sliceLanguage slice).operands.isCopy id := by
  rw [IncomingAnalysis.bindings, analysis.exactRows]
  simp [closureTable, MemoryGraph.incomingBindings, List.filter_map, List.map_map, Function.comp_def]
  with_unfolding_all rfl

private def indexClosureRows (site : Occurrence) :
    (rows : List (Fact × List BindingNode)) →
    CheckM { index : CheckedClosureRows // index.original = rows }
  | [] => pure ⟨[], rfl⟩
  | (fact, keys) :: rest => do
    tick site
    let index ← KeySet.build site keys
    let tail ← indexClosureRows site rest
    return ⟨(fact, ⟨keys, index⟩) :: tail.val, by
      change (fact, keys) :: tail.val.original = _
      rw [tail.property]⟩

/-- One row of the closure table, with the fact's requirements and their reservation from
`reserve`. -/
private def closureRow (site : Occurrence) (graph : EarlyMemGraph slice) (roots : List BlockId)
    (reserve : (root : PlaceId) → (ty : EarlyTy) →
      CheckM { result : List BindingRequirement // result =
        requirements graph (sliceLanguage slice).operands.isCopy roots root ty })
    (fact : Fact) :
    CheckM { row : Fact × List BindingNode // row =
      (fact, bindingClosure (requirements graph (sliceLanguage slice).operands.isCopy roots fact.1 fact.2)) } := do
  let required ← reserve fact.1 fact.2
  let result ← closure site required.val
  return ⟨(fact, result.val), by rw [result.property, required.property]⟩

/-- The incoming-binding analysis of `graph`, with its closure table from `table`. -/
def checkIncomingWith (site : Occurrence) (graph : EarlyMemGraph slice)
    (table : (roots : List BlockId) → (facts : List Fact) →
      CheckM { rows : List (Fact × List BindingNode) // rows = closureTable graph roots facts }) :
    CheckM (IncomingAnalysis graph) := do
  let isCopy := (sliceLanguage slice).operands.isCopy
  let graphRows ← meteredArrayRows site graph.blocks
  let blocks := graphRows.val
  let facts ← collectFacts site graph isCopy graphRows
  let ids ← mapRows site Block.id blocks
  let edges ← meteredFlatMap site (fun b => b.ending.successors.map fun e => (b.id, e.target))
    (fun b => mapRows site (fun e => (b.id, e.target)) b.ending.successors) blocks
  let roots ← starts site ids.val edges.val graph.entry
  let rows ← table roots.val facts.val
  let index ← indexClosureRows site rows.val
  return ⟨rows.val, by
    rw [rows.property, facts.property, roots.property, ids.property, edges.property]
    simp only [blocks, graphRows.property]
    rfl, some index⟩

/-- The closure table, reserving each fact's requirements with `bindingRequirementsMetered`.
`checkIncomingWith site graph (meteredTable site graph)` runs this reference even in compiled code,
where calls to `checkIncoming` run `checkIncomingFast`. -/
def meteredTable (site : Occurrence) (graph : EarlyMemGraph slice) (roots : List BlockId)
    (facts : List Fact) :
    CheckM { rows : List (Fact × List BindingNode) // rows = closureTable graph roots facts } :=
  meteredMap site _ (closureRow site graph roots
    (bindingRequirementsMetered site graph (sliceLanguage slice).operands.isCopy roots)) facts

/-- The incoming-binding analysis, reserving each fact's requirements with
`bindingRequirementsMetered`. -/
def checkIncoming (site : Occurrence) (graph : EarlyMemGraph slice) : CheckM (IncomingAnalysis graph) :=
  checkIncomingWith site graph (meteredTable site graph)

/-- The first fact's closure row, reserving with `bindingRequirementsFirst`, and the
`BindingCache` that reservation built. -/
private def firstRow (site : Occurrence) (graph : EarlyMemGraph slice) (roots : List BlockId)
    (fact : Fact) :
    CheckM ({ row : Fact × List BindingNode // row =
      (fact, bindingClosure (requirements graph (sliceLanguage slice).operands.isCopy roots fact.1 fact.2)) } ×
      BindingCache graph (sliceLanguage slice).operands.isCopy) := do
  let first ← bindingRequirementsFirst site graph (sliceLanguage slice).operands.isCopy roots fact.1 fact.2
  let result ← closure site first.val.1
  return (⟨(fact, result.val), by rw [result.property, first.property]⟩, first.val.2)

private theorem firstRow_row (site : Occurrence) (graph : EarlyMemGraph slice) (roots : List BlockId)
    (fact : Fact) :
    Prod.fst <$> firstRow site graph roots fact = closureRow site graph roots
      (bindingRequirementsMetered site graph (sliceLanguage slice).operands.isCopy roots) fact := by
  unfold firstRow closureRow
  simp only [bindingRequirementsMetered_eq_first site graph (sliceLanguage slice).operands.isCopy roots,
    map_bind, map_pure, bind_map_left]

/-- `meteredTable` with one pass over the graph's binding events. The first fact reserves with
`bindingRequirementsFirst`, which charges what `bindingRequirementsMetered` charges while it builds
every block's event rows and the reservation tally, each event list once, and returns them as the
graph's `BindingCache`. Every later fact reserves the same units from the cache
(`bindingRequirementsCharged`) and reads its requirements from the cached rows.
`meteredTable_eq_cachedTable` proves the two tables equal. `checkIncomingFast` passes exactly this
table to `checkIncomingWith`. That no cache is built before the first reservation is an
evaluation-order property of the compiled code, checked (not proved) by
`scripts/checks/compiler/ssa_zero_budget.lean`, which compares the runtime's allocation counts
of the whole check and of this table with the metered reference's. -/
def cachedTable (site : Occurrence) (graph : EarlyMemGraph slice) (roots : List BlockId) :
    (facts : List Fact) →
    CheckM { rows : List (Fact × List BindingNode) // rows = closureTable graph roots facts }
  | [] => pure ⟨[], rfl⟩
  | fact :: rest => do
    tick site
    let first ← firstRow site graph roots fact
    let tail ← meteredMap site _ (closureRow site graph roots
      (bindingRequirementsCharged site graph (sliceLanguage slice).operands.isCopy first.2 roots)) rest
    return ⟨first.1.val :: tail.val, by rw [first.1.property, tail.property]; rfl⟩

private theorem meteredTable_eq_cachedTable (site : Occurrence) (graph : EarlyMemGraph slice)
    (roots : List BlockId) (facts : List Fact) :
    meteredTable site graph roots facts = cachedTable site graph roots facts := by
  cases facts with
  | nil => rfl
  | cons fact rest =>
    unfold meteredTable cachedTable
    rw [meteredMap]
    simp only [← bindingRequirementsMetered_eq_charged site graph (sliceLanguage slice).operands.isCopy]
    congr 1
    funext _
    rw [← firstRow_row, bind_map_left]

/-- `checkIncoming` with the closure table `cachedTable`: the first fact's reservation builds the
graph's `BindingCache`, and every later fact reserves from it. `checkIncoming_eq_checkIncomingFast` proves the two checks equal (same
analysis, same units, same failures) and is `@[csimp]`, so no theorem mentions this one. -/
private def checkIncomingFast (site : Occurrence) (graph : EarlyMemGraph slice) :
    CheckM (IncomingAnalysis graph) :=
  checkIncomingWith site graph (cachedTable site graph)

@[csimp] private theorem checkIncoming_eq_checkIncomingFast :
    @checkIncoming = @checkIncomingFast := by
  funext slice site graph
  unfold checkIncoming checkIncomingFast
  congr 1
  funext roots facts
  exact meteredTable_eq_cachedTable site graph roots facts

def IncomingAnalysis.atBlock {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph)
    (site : Occurrence) (id : BlockId) :
    CheckM { facts : List Fact //
      facts = graph.incomingBindings (sliceLanguage slice).operands.isCopy id } := do
  let index ← match analysis.indexed with
    | some index => pure index
    | none => indexClosureRows site analysis.rows
  let live ← meteredFilter site (fun row => row.2.1.contains (bindingBlock id))
    (fun row => row.2.2.contains site (bindingBlock id)) index.val
  let slots ← mapRows site Prod.fst live.val
  return ⟨slots.val, by
    rw [slots.property, live.property, ← analysis.bindings_eq id, IncomingAnalysis.bindings]
    calc
      _ = (index.val.original.filter fun row => row.2.contains (bindingBlock id)).map Prod.fst := by
        simp only [CheckedClosureRows.original, List.filter_map, List.map_map, Function.comp_def]
      _ = _ := congrArg (fun rows =>
        (rows.filter fun (row : Fact × List BindingNode) => row.2.contains (bindingBlock id)).map Prod.fst)
        index.property⟩

def checkIncomingSlots (site : Occurrence) (params : List (Sigma (MemoryPlace EarlyTy)))
    (live : List Fact) : CheckM { slots : List Fact // slots = mergeIncomingSlots (virtualParamsOf params) live } := do
  let projected ← meteredFilterMap site (fun (p : Sigma (MemoryPlace EarlyTy)) =>
    match p.2.storage with
    | .virtual => some (p.2.logical.root, p.1)
    | .materialized => none) params
  let virtual := projected.val
  let inherited ← meteredFilter site (fun fact => !(virtual.any (·.1 == fact.1)))
    (fun fact => do
      let shadowed ← meteredAny site (·.1 == fact.1) (fun param => do
        EqualityWork.charge site (param.1, fact.1)
        return ⟨_, rfl⟩) virtual
      return ⟨!shadowed.val, by rw [shadowed.property]⟩) live
  let slots ← meteredAppend site inherited.val virtual
  return ⟨slots.val, by
    rw [slots.property, inherited.property, show virtual = virtualParamsOf params from projected.property]
    rfl⟩

end Concrete.Memory.SSARenamingCheck
