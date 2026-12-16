import Concrete.Memory.SSARenamingComplete.Keys
import Concrete.Memory.SSARenamingCheck.Incoming
import Concrete.Memory.SSARenamingCheck.Interface

/-!
# The binding analysis and the environments never refuse

The incoming-binding analysis (`checkIncoming`), its rows at a block, the slots of a block and the
operations on a `CheckEnv` compute values their types pin by equations. None of them requires
anything of the graph, so each passes on every input.
-/

namespace Concrete.Memory.SSARenamingCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open ReferenceSSA

variable {slice : Slice} (site : Occurrence)

section Reach

variable {α : Type} [DecidableEq α] [EqualityWork α] [DistinctKey α] [ChargesOnly α] [EncodesOnly α]

theorem passes_flood (nodes : List α) (edges : List (α × α)) (entry : α) (table : KeyBuckets edges)
    (domain : KeySet nodes) : (fuel : Nat) → (pending : List α) → {visited : List α} → (seen : KeySet visited) →
    (count capacity : Nat) → (countEq : count = visited.length) → (capacityEq : capacity = nodes.length) →
    (unique : visited.Nodup) → (subset : visited ⊆ nodes) →
    (budget : (capacity - count) * (edges.length + 1) + pending.length ≤ fuel) →
    (sound : ∀ x ∈ visited, Reachable nodes edges entry x) →
    (pendingSound : ∀ x ∈ pending, x ∈ nodes → Reachable nodes edges entry x) →
    (root : entry ∈ nodes → entry ∈ visited ∨ entry ∈ pending) →
    (closed : ∀ a ∈ visited, ∀ b ∈ nodes, (a, b) ∈ edges → b ∈ visited ∨ b ∈ pending) →
    Passes (flood site nodes edges entry table domain fuel pending seen count capacity countEq capacityEq
      unique subset budget sound pendingSound root closed)
  | 0, [], _, _, _, _, _, _, _, _, _, _, _, _, _ => .pure trivial
  | _ + 1, [], _, _, _, _, _, _, _, _, _, _, _, _, _ => .pure trivial
  | 0, _ :: _, _, _, _, _, _, _, _, _, budget, _, _, _, _ => by simp at budget
  | fuel + 1, node :: rest, _, seen, _, _, _, _, _, _, _, _, _, _, _ => by
    refine (passes_tick site).seq fun _ => (passes_setContains site domain node).seq fun _ =>
      (passes_setContains site seen node).seq fun _ => ?_
    split
    · exact (passes_bucketFind site table node).seq fun _ => (passes_setInsert site seen node).seq fun _ =>
        (passes_meteredAppend site _ _).seq fun _ => passes_flood nodes edges entry table domain fuel ..
    · exact passes_flood nodes edges entry table domain fuel ..

theorem passes_reachUsing (nodes : List α) (edges : List (α × α)) (entry : α) (table : KeyBuckets edges)
    (domain : KeySet nodes) : Passes (reachUsing site nodes edges entry table domain) :=
  (passes_meteredLength site nodes).seq fun _ => (passes_meteredLength site edges).seq fun _ =>
    (passes_flood site nodes edges entry table domain ..).seq fun _ => (passes_setBuild site _).seq fun visited =>
    (passes_meteredFilter site fun a _ => passes_setContains site visited a).seq fun _ => .pure trivial

theorem passes_reach (nodes : List α) (edges : List (α × α)) (entry : α) : Passes (reach site nodes edges entry) :=
  (passes_buckets site edges).seq fun table => (passes_setBuild site nodes).seq fun domain =>
    passes_reachUsing site nodes edges entry table domain

end Reach

theorem passes_starts (nodes : List BlockId) (edges : List (BlockId × BlockId)) (entry : BlockId) :
    Passes (starts site nodes edges entry) := by
  refine (passes_buckets site edges).seq fun table => (passes_setBuild site nodes).seq fun domain =>
    (passes_reachUsing site nodes edges entry table domain).seq fun _ => (passes_setBuild site _).seq fun reached =>
    (passes_meteredAny site fun id _ => (passes_setContains site reached id).seq fun _ => .pure trivial).seq fun _ => ?_
  split
  · exact .pure trivial
  · refine (passes_meteredMap site fun id _ => (passes_setContains site reached id).seq fun _ => ?_).seq fun paths =>
      (passes_meteredFilter site fun id _ => (ChargesOnly.passes site (id, entry)).seq fun _ => ?_).seq
          fun _ => .pure trivial
    · split
      · exact .pure trivial
      · exact (passes_reachUsing site nodes edges id table domain).seq fun _ => .pure trivial
    · split
      · exact .pure trivial
      · refine (passes_setContains site reached id).seq fun _ => ?_
        split
        · exact .pure trivial
        · refine (passes_meteredLookup site id paths.val).seq fun path =>
            (passes_meteredAny site fun row _ => (passes_meteredContains site row.2 id).seq fun _ => ?_).seq
              fun _ => .pure trivial
          split
          · exact (passes_meteredContains site _ row.1).seq fun _ => (ChargesOnly.passes site (id, row.1)).seq fun _ =>
              .pure trivial
          · exact .pure trivial

theorem passes_closure (reqs : List BindingRequirement) : Passes (closure site reqs) :=
  (passes_mapRows site _ reqs).seq fun _ => (passes_meteredFlatMap site fun _ _ => .pure trivial).seq fun _ =>
    (passes_dedupIndexed site _).seq fun _ => (passes_reach site _ _ _).seq fun _ => .pure trivial

theorem passes_instructionEvents {Ty : Type} {lang : LoweringLanguage Ty} (isCopy : Ty → Bool)
    (inst : MemoryInst lang) : Passes (instructionEvents site isCopy inst) :=
  (spends_instructionEvents site isCopy inst).passes.total

theorem passes_blockEvents {lang : LoweringLanguage EarlyTy} (isCopy : EarlyTy → Bool) (block : MemoryBlock lang) :
    Passes (blockEvents site isCopy block) :=
  (passes_meteredFlatMap site fun op _ => passes_instructionEvents site isCopy op.instruction).seq fun _ =>
    (passes_meteredFlatMap site fun _ _ => passes_meteredFlatMap site fun _ _ => .pure trivial).seq fun _ =>
    (passes_meteredAppend site _ _).seq fun _ => (passes_meteredAppend site _ _).seq fun _ => .pure trivial

theorem passes_collectFacts {lang : LoweringLanguage EarlyTy} (graph : MemoryGraph lang) (isCopy : EarlyTy → Bool)
    (blocks : { rows : List (MemoryBlock lang) // rows = graph.blocks.toList }) :
    Passes (collectFacts site graph isCopy blocks) :=
  (passes_meteredFlatMap site fun block _ => passes_blockEvents site isCopy block).seq fun _ =>
    (passes_meteredFilterMap site _ _).seq fun _ => (passes_meteredDedup site _).seq fun _ => .pure trivial

theorem passes_indexClosureRows : (rows : List (Fact × List BindingNode)) → Passes (indexClosureRows site rows)
  | [] => .pure trivial
  | (_, keys) :: rest => (passes_tick site).seq fun _ => (passes_setBuild site keys).seq fun _ =>
      (passes_indexClosureRows rest).seq fun _ => .pure trivial

theorem passes_checkIncoming (graph : EarlyMemGraph slice) : Passes (checkIncoming site graph) :=
  (passes_meteredArrayRows site graph.blocks).seq fun rows => (passes_collectFacts site graph _ rows).seq fun _ =>
    (passes_mapRows site _ _).seq fun _ => (passes_meteredFlatMap site fun _ _ => passes_mapRows site _ _).seq fun _ =>
    (passes_starts site _ _ _).seq fun roots => (passes_meteredMap site fun fact _ =>
      ((spends_bindingRequirementsMetered site graph _ roots.val fact.1 fact.2).passes.total).seq fun _ =>
        (passes_closure site _).seq fun _ => .pure trivial).seq fun _ =>
    (passes_indexClosureRows site _).seq fun _ => .pure trivial

theorem passes_atBlock {graph : EarlyMemGraph slice} (analysis : IncomingAnalysis graph) (id : BlockId) :
    Passes (analysis.atBlock site id) := by
  unfold IncomingAnalysis.atBlock
  split
  all_goals
    first
    | refine (passes_indexClosureRows site _).seq fun _ => ?_
    | refine Passes.seq (.pure trivial) fun _ => ?_
    exact (passes_meteredFilter site fun (row : Fact × Sigma fun keys : List BindingNode => KeySet keys) _ =>
      passes_setContains site row.2.2 _).seq fun _ => (passes_mapRows site _ _).seq fun _ => .pure trivial

theorem passes_checkIncomingSlots (params : List (Sigma (MemoryPlace EarlyTy))) (live : List Fact) :
    Passes (checkIncomingSlots site params live) :=
  (passes_meteredFilterMap site _ params).seq fun _ => (passes_meteredFilter site fun fact _ =>
    (passes_meteredAny site fun param _ => (ChargesOnly.passes site (param.1, fact.1)).seq fun _ => .pure trivial).seq
      fun _ => .pure trivial).seq fun _ => (passes_meteredAppend site _ _).seq fun _ => .pure trivial

namespace CheckEnv

variable (env : CheckEnv slice) (root : PlaceId)

theorem passes_erase : Passes (env.eraseMetered site root) :=
  (passes_meteredErase site root env.bindings).seq fun _ => .pure trivial

theorem passes_insert (value : ReferenceSSA.Register.TypedRead slice) : Passes (env.insertMetered site root value) :=
  (passes_tick site).seq fun _ => (passes_meteredErase site root env.bindings).seq fun _ => .pure trivial

theorem passes_eraseWhen (erase : Bool) : Passes (env.eraseWhenMetered site root erase) := by
  unfold eraseWhenMetered
  split
  · exact (passes_erase site env root).seq fun _ => .pure trivial
  · exact .pure trivial

theorem passes_lookupTyped (ty : EarlyTy) : Passes (env.lookupTypedMetered site root ty) := by
  refine (passes_meteredLookup site root env.bindings).seq fun _ => ?_
  dsimp only
  split
  · exact .pure trivial
  · exact (passes_meteredEq site _ ty).seq fun
      | .isTrue _ => .pure trivial
      | .isFalse _ => .pure trivial

theorem passes_ofSlots : (slots : List (PlaceId × EarlyTy)) → (params : List (Sigma (SSAValue EarlyTy))) →
    Passes (ofSlotsMetered (slice := slice) site slots params)
  | (root, _) :: slots, _ :: params => (passes_ofSlots slots params).seq fun tail =>
      (passes_insert site tail.val root _).seq fun _ => .pure trivial
  | [], _ => .pure trivial
  | _ :: _, [] => .pure trivial

end CheckEnv

end Concrete.Memory.SSARenamingCheck
