import Concrete.Memory.Lifetimes

/-! The Memory-to-SSA preflight follows the lifetime of each written root
through the stored CFG. Facts describe liveness, independently of whether
a live slot currently contains an owned value. -/

namespace Concrete.Memory.SSALifetimes

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {Ty : Type} {lang : LoweringLanguage Ty}

/-- An ordinary Memory write needs a live destination. The two results of
checked addition are both ordinary writes in source Memory. -/
def needsLive : MemoryInst lang → List PlaceId
  | .bind dst _ | .assign dst _ | .op dst .. => [dst.logical.root]
  | .addWithOverflow _ dst flag .. => [dst.logical.root, flag.logical.root]
  | _ => []

private def writesRoot (root : PlaceId) (params : List (Sigma (MemoryPlace Ty))) : Bool :=
  params.any (fun p => p.2.logical.root == root)

/-- Facts immediately after a normal instruction or a completed call. -/
private def afterInstruction (root : PlaceId) (live : Bool) : MemoryInst lang → Bool
  | .beginLifetime dst => live || dst == root
  | .endLifetime dst => live && dst != root
  | .destructure _ bindings => live || writesRoot root (bindings.map Prod.snd)
  | .call _ dst .. => live || writesRoot root dst.toList
  | _ => live

private def bodyLive (root : PlaceId) (body : List (LocatedOp (MemoryInst lang))) (live : Bool) : Bool :=
  body.foldl (fun fact op => afterInstruction root fact op.instruction) live

private def bodyChecks (root : PlaceId) : List (LocatedOp (MemoryInst lang)) → Bool → Bool
  | [], _ => true
  | op :: rest, live =>
    (!((needsLive op.instruction).contains root) || live) &&
      bodyChecks root rest (afterInstruction root live op.instruction)

private abbrev Arrival := BlockId × Bool

private def arrivals (graph : MemoryGraph lang) : List Arrival :=
  graph.blocks.toList.flatMap fun block => [(block.id, false), (block.id, true)]

private def nextArrivals (graph : MemoryGraph lang) (root : PlaceId) (key : Arrival) : List Arrival :=
  match graph.blocks.find? (·.id == key.1) with
  | none => []
  | some block =>
    let entryLive := key.2 || writesRoot root block.params
    let outgoing := bodyLive root block.body entryLive
    block.ending.successors.map (fun edge => (edge.target, outgoing))

/-- Skip already expanded facts and spend one unit of fuel per new fact. -/
private def visit (next : Arrival → List Arrival) : Nat → List Arrival → List Arrival → List Arrival
  | 0, _, _ => []
  | fuel + 1, remaining, pending =>
    match pending.dropWhile (· ∉ remaining) with
    | [] => []
    | key :: rest => key :: visit next fuel (remaining.erase key) (next key ++ rest)

private def reached (graph : MemoryGraph lang) (root : PlaceId) : List Arrival :=
  let domain := arrivals graph
  visit (nextArrivals graph root) domain.length domain [(graph.entry, false)]

private def checkRoot (graph : MemoryGraph lang) (root : PlaceId) : Bool :=
  (reached graph root).all fun (id, incoming) =>
    match graph.blocks.find? (·.id == id) with
    | none => false
    | some block => bodyChecks root block.body (incoming || writesRoot root block.params)

/-- Check the stored Memory bodies before virtual lifetime markers are erased. -/
def check {profile : Profile} (memory : Memory lang profile) : Bool :=
  memory.functions.all fun (_, _, graph) =>
    let roots := graph.blocks.toList.flatMap fun block =>
      block.body.flatMap fun op => needsLive op.instruction
    roots.eraseDups.all (checkRoot graph)

private theorem bodyChecks_opened {ι : Type} (origin : ι → Origin) (root : ι → PlaceId)
    (inst : ι → MemoryInst lang) (needs : ∀ x, needsLive (inst x) = [root x]) (target : PlaceId) :
    ∀ (xs : List ι) (live : Bool), bodyChecks target (xs.flatMap fun x =>
      [⟨origin x, .beginLifetime (root x)⟩, ⟨origin x, inst x⟩]) live = true
  | [], _ => rfl
  | x :: rest, live => by
    have keeps (fact : Bool) : afterInstruction target fact (inst x) = fact := by
      have here := needs x
      cases h : inst x <;> rw [h] at here <;> first | rfl | cases here
    simp only [List.flatMap_cons, List.cons_append, List.nil_append, bodyChecks,
      bodyChecks_opened origin root inst needs target rest, needs, Bool.and_true]
    by_cases same : root x = target
    · simp [needsLive, afterInstruction, same]
    · simp [needsLive, afterInstruction, Ne.symm same]

/-- A one-block program whose every write directly follows its root's lifetime start passes. -/
theorem check_opened {profile : Profile} {memory : Memory lang profile} {fn : FnId}
    {locals : LocalTypes Ty} {block : MemoryBlock lang}
    (single : memory.functions = [(fn, locals, ⟨block.id, #[block]⟩)])
    (noSuccessors : block.ending.successors = [])
    {ι : Type} {xs : List ι} (origin : ι → Origin) (root : ι → PlaceId)
    (inst : ι → MemoryInst lang) (needs : ∀ x, needsLive (inst x) = [root x])
    (body : block.body = xs.flatMap fun x =>
      [⟨origin x, .beginLifetime (root x)⟩, ⟨origin x, inst x⟩]) :
    check memory = true := by
  have reach (target : PlaceId) :
      checkRoot (⟨block.id, #[block]⟩ : MemoryGraph lang) target = true := by
    have visited : reached (⟨block.id, #[block]⟩ : MemoryGraph lang) target = [(block.id, false)] := by
      simp [reached, arrivals, visit, nextArrivals, noSuccessors]
    simp only [checkRoot, visited, List.all_cons, List.all_nil, Bool.and_true]
    simp [body, bodyChecks_opened origin root inst needs target]
  simp only [check, single, List.all_cons, List.all_nil, Bool.and_true, List.all_eq_true]
  exact fun target _ => reach target

end Concrete.Memory.SSALifetimes
