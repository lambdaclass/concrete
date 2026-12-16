import Concrete.Memory.Lowering

namespace Concrete.Memory

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {Ty : Type} {lang : LoweringLanguage Ty}

/-- Roots whose lifetime can start at this instruction. Block arguments, calls and
destructures already use WriteParams on both machines. Only bind and op need a prefix. -/
def definitionRoot (locals : LocalTypes Ty) (inst : MemoryInst lang) : Option PlaceId :=
  let dest := match inst with
    | .bind dst _ | .op dst .. => some dst.logical.root
    | _ => none
  -- A trapping operator does not write its result. An undeclared result cannot
  -- begin on MIR's normal path either. Keep the trap reachable in Memory.
  dest.filter fun root => (AList.lookup locals root).isSome

private def lifetimeChange (instruction : MemoryInst lang) (root : PlaceId) : Option Bool :=
  match instruction with
  | .bind dst _ | .op dst .. => if dst.logical.root = root then some true else none
  | .beginLifetime id => if id = root then some true else none
  | .endLifetime id => if id = root then some false else none
  | .call _ dst .. => if dst.any (·.2.logical.root == root) then some true else none
  | .destructure _ bindings =>
    if bindings.any (·.2.2.logical.root == root) then some true else none
  | .addWithOverflow _ dst flag _ _ =>
    if dst.logical.root = root || flag.logical.root = root then some true else none
  | .assign .. => none

private abbrev Entry := BlockId × Bool

private def nextEntries (graph : MemoryGraph lang) (root : PlaceId) (key : Entry) : List Entry :=
  match graph.blocks.find? (·.id == key.1) with
  | none => []
  | some block =>
    let live := key.2 || block.params.any (·.2.logical.root == root)
    let outgoing := block.body.foldl (fun fact op =>
      (lifetimeChange op.instruction root).getD fact) live
    block.ending.successors.map fun edge => (edge.target, outgoing)

private theorem length_erase_lt_of_mem {α : Type} [BEq α] [LawfulBEq α] :
    ∀ {xs : List α} {x : α}, x ∈ xs → (xs.erase x).length < xs.length
  | [], _, h => nomatch h
  | a :: rest, x, h => by
    simp only [List.erase_cons]
    cases hax : (a == x)
    · rcases List.mem_cons.mp h with rfl | h'
      · simp at hax
      · exact Nat.succ_lt_succ (length_erase_lt_of_mem h')
    · exact Nat.lt_succ_self _

private theorem mem_erase_of_ne_constructive {α : Type} [BEq α] [LawfulBEq α] :
    ∀ {xs : List α} {x y : α}, x ≠ y → x ∈ xs → x ∈ xs.erase y
  | [], _, _, _, h => nomatch h
  | a :: rest, x, y, hne, h => by
    simp only [List.erase_cons]
    cases hay : (a == y)
    · rcases List.mem_cons.mp h with rfl | h'
      · exact .head _
      · exact .tail _ (mem_erase_of_ne_constructive hne h')
    · rcases List.mem_cons.mp h with rfl | h'
      · exact (hne (eq_of_beq hay)).elim
      · exact h'

/-- Follow both branch successors. For one queried root there are at most two
distinct entry facts per block, including on back edges. Each expansion removes
one fact from the remaining domain. -/
def walkEntries (next : Entry → List Entry)
    (remaining pending : List Entry) : List Entry :=
  match pending with
  | [] => []
  | key :: rest =>
    if _h : key ∈ remaining then
      key :: walkEntries next (remaining.erase key) (next key ++ rest)
    else walkEntries next remaining rest
termination_by (remaining.length, pending.length)
decreasing_by
  · exact Prod.Lex.left _ _ (length_erase_lt_of_mem _h)
  · exact Prod.Lex.right _ (Nat.lt_succ_self _)

private abbrev reachableEntries (graph : MemoryGraph lang) (root : PlaceId) :=
  walkEntries (nextEntries graph root)

/-- A definition at a join may need to start a lifetime on just some incoming
edges. Report that block and root until those edges are specialized. -/
structure LifetimeJoin where
  fn : FnId
  block : BlockId
  root : PlaceId

private def entryDomain (graph : MemoryGraph lang) : List Entry :=
  graph.blocks.toList.flatMap fun b => [(b.id, false), (b.id, true)]

private def entryLifetime (graph : MemoryGraph lang) (block : MemoryBlock lang) (root : PlaceId) :
    Option Bool := Id.run do
  if block.params.any (·.2.logical.root == root) then return some true
  -- An activation starts empty. Without a predecessor the only other way this
  -- block can acquire a live root on entry is parameter binding (handled above).
  if !graph.blocks.any (fun b => b.ending.successors.any (·.target == block.id)) then
    return some false
  let entries := reachableEntries graph root (entryDomain graph) [(graph.entry, false)]
  let live := entries.contains (block.id, true)
  if live && entries.contains (block.id, false) then return none
  return some live

/-- The worklist contains every pending fact and is closed under the actual
transfer function within its remaining domain. -/
theorem walkEntries_closed (next : Entry → List Entry)
    (remaining pending : List Entry) :
    let reached := walkEntries next remaining pending
    (∀ x ∈ pending, x ∈ remaining → x ∈ reached) ∧
    ∀ x ∈ reached, ∀ y ∈ next x, y ∈ remaining → y ∈ reached := by
  fun_induction walkEntries with
  | case1 => simp
  | case2 remaining key rest member ih =>
    obtain ⟨pending', closed⟩ := ih
    have cover {x} (hx : x ∈ remaining) (h : x ∈ next key ++ rest) :
        x ∈ key :: walkEntries next (remaining.erase key) (next key ++ rest) := by
      by_cases eq : x = key
      · exact List.mem_cons.mpr (.inl eq)
      · exact .tail _ (pending' x h (mem_erase_of_ne_constructive eq hx))
    constructor
    · intro x hx hr
      rcases List.mem_cons.mp hx with rfl | hx
      · exact .head _
      · exact cover hr (List.mem_append_right _ hx)
    · intro x hx y edge hr
      rcases List.mem_cons.mp hx with rfl | hx
      · exact cover hr (List.mem_append_left _ edge)
      · by_cases eq : y = key
        · exact List.mem_cons.mpr (.inl eq)
        · exact .tail _ (closed x hx y edge (mem_erase_of_ne_constructive eq hr))
  | case3 remaining key rest absent ih =>
    exact ⟨fun x hx hr => ih.1 x (by
      rcases List.mem_cons.mp hx with rfl | h
      · exact (absent hr).elim
      · exact h) hr, ih.2⟩

private theorem reachableEntries_closed (graph : MemoryGraph lang) (root : PlaceId)
    (remaining pending : List Entry) :
    let reached := reachableEntries graph root remaining pending
    (∀ x ∈ pending, x ∈ remaining → x ∈ reached) ∧
    ∀ x ∈ reached, ∀ y ∈ nextEntries graph root x, y ∈ remaining → y ∈ reached :=
  walkEntries_closed (nextEntries graph root) remaining pending

/-- A syntactic path follows the same transfer used in the worklist. Keeping the
root as an index distinguishes the value on a back edge from activation entry. -/
inductive EntryPath (graph : MemoryGraph lang) (root : PlaceId) : Entry → Prop
  | initial : (graph.entry, false) ∈ entryDomain graph → EntryPath graph root (graph.entry, false)
  | edge {x y} : EntryPath graph root x → y ∈ nextEntries graph root x → y ∈ entryDomain graph →
      EntryPath graph root y

theorem entryLifetime_on_path (graph : MemoryGraph lang) (block : MemoryBlock lang)
    (root : PlaceId) {incoming selected}
    (path : EntryPath graph root (block.id, incoming))
    (chosen : entryLifetime graph block root = some selected) :
    selected = (incoming || block.params.any (·.2.logical.root == root)) := by
  let reached := reachableEntries graph root (entryDomain graph) [(graph.entry, false)]
  have covers := reachableEntries_closed graph root (entryDomain graph) [(graph.entry, false)]
  have all {key} (p : EntryPath graph root key) : key ∈ reached := by
    induction p with
    | initial mem => exact covers.1 _ (.head _) mem
    | edge _ step mem ih => exact covers.2 _ ih _ step mem
  have noIncoming {key} (p : EntryPath graph root key)
      (noEdge : graph.blocks.any (fun b => b.ending.successors.any (·.target == key.1)) = false) :
      key.2 = false := by
    cases p with
    | initial => rfl
    | edge _ edge _ =>
      unfold nextEntries at edge
      split at edge
      · contradiction
      · rename_i block found
        obtain ⟨e, he, rfl⟩ := List.mem_map.mp edge
        have existsEdge : graph.blocks.any (fun b => b.ending.successors.any (·.target == e.target)) :=
          Array.any_eq_true'.mpr ⟨block, Array.mem_of_find?_eq_some found,
            List.any_eq_true.mpr ⟨e, he, by simp⟩⟩
        rw [noEdge] at existsEdge
        contradiction
  have mem := all path
  cases param : block.params.any (·.2.logical.root == root) with
  | true => simpa [entryLifetime, param, eq_comm] using chosen
  | false =>
    cases edge : graph.blocks.any (fun b => b.ending.successors.any (·.target == block.id)) with
    | false =>
      have dead : incoming = false := noIncoming path edge
      rw [dead]
      simpa [entryLifetime, param, edge, eq_comm] using chosen
    | true =>
      change (block.id, incoming) ∈ reachableEntries graph root (entryDomain graph) [(graph.entry, false)] at mem
      have member := List.contains_iff_mem.mpr mem
      cases incoming <;>
        cases ht : (reachableEntries graph root (entryDomain graph) [(graph.entry, false)]).contains (block.id, true) <;>
        cases hf : (reachableEntries graph root (entryDomain graph) [(graph.entry, false)]).contains (block.id, false) <;>
        simp_all only [entryLifetime, Bool.false_eq_true, Bool.or_self, ite_false, Bool.not_true,
          Bool.and_self, Bool.and_false, Bool.false_and, Bool.or_false, ite_true,
          Id.run_pure, Option.some.injEq, reduceCtorEq]

/-- In a block the most recent lifetime change takes precedence over the
incoming fact. Reads, including whole-root moves, leave the lifetime open. -/
private def placeBody (locals : LocalTypes Ty) (fn : FnId) (block : BlockId) (live : PlaceId → Option Bool) :
    List (LocatedOp (MemoryInst lang)) →
      Except LifetimeJoin (List (LocatedOp (MemoryInst lang)))
  | [] => pure []
  | op :: rest => do
    let prefixOps ← match definitionRoot locals op.instruction with
      | none => pure []
      | some root =>
        match live root with
        | some false => pure [⟨op.origin, .beginLifetime root⟩]
        | some true => pure []
        | none => throw ⟨fn, block, root⟩
    let next := fun root => (lifetimeChange op.instruction root).orElse (fun _ => live root)
    return prefixOps ++ op :: (← placeBody locals fn block next rest)

private def placeGraph (locals : LocalTypes Ty) (fn : FnId) (graph : MemoryGraph lang) : Except LifetimeJoin (MemoryGraph lang) := do
  let blocks ← graph.blocks.toList.mapM fun block => do
    let body ← placeBody locals fn block.id (entryLifetime graph block) block.body
    return {block with body}
  return {graph with blocks := blocks.toArray}

/-- A prefix belongs to exactly the definition it opens. This also fixes the
source PC for the intermediate checkpoint between the begin and the write. -/
inductive BodyPlacement (locals : LocalTypes Ty) : (PlaceId → Option Bool) →
    List (LocatedOp (MemoryInst lang)) → List (LocatedOp (MemoryInst lang)) → Prop
  | nil {live} : BodyPlacement locals live [] []
  | keep {live op src dst} :
      (∀ root, definitionRoot locals op.instruction = some root → live root = some true) →
      BodyPlacement locals (fun p => (lifetimeChange op.instruction p).orElse (fun _ => live p)) src dst →
      BodyPlacement locals live (op :: src) (op :: dst)
  | start {live op src dst root} : definitionRoot locals op.instruction = some root → live root = some false →
      BodyPlacement locals (fun p => (lifetimeChange op.instruction p).orElse (fun _ => live p)) src dst →
      BodyPlacement locals live (op :: src) (⟨op.origin, .beginLifetime root⟩ :: op :: dst)

private theorem placeBody_placement (locals : LocalTypes Ty) (fn : FnId) (block : BlockId) (live : PlaceId → Option Bool)
    {src dst : List (LocatedOp (MemoryInst lang))}
    (ok : placeBody locals fn block live src = .ok dst) : BodyPlacement locals live src dst := by
  induction src generalizing dst live with
  | nil => cases ok; exact .nil
  | cons op rest ih =>
    simp only [placeBody] at ok
    generalize tail : placeBody locals fn block _ rest = result at ok
    cases hd : definitionRoot locals op.instruction with
    | none =>
      cases result <;> simp [hd, bind, Except.bind, pure, Except.pure] at ok
      subst dst
      exact .keep (by simp [hd]) (ih _ tail)
    | some root =>
      cases fact : live root with
      | none => simp [hd, fact, bind, Except.bind, throw] at ok
      | some value =>
        cases result <;> cases value <;>
          simp [hd, fact, bind, Except.bind, pure, Except.pure] at ok
        · subst dst; exact .start hd fact (ih _ tail)
        · subst dst; exact .keep (by simp [hd, fact]) (ih _ tail)

private theorem BodyPlacement.origins {locals : LocalTypes Ty} {live : PlaceId → Option Bool} {xs ys : List (LocatedOp (MemoryInst lang))}
    (placed : BodyPlacement locals live xs ys) (origin : Origin) :
    origin ∈ ys.map LocatedOp.origin ↔ origin ∈ xs.map LocatedOp.origin := by
  induction placed <;> simp_all

private theorem BodyPlacement.forall_of_definition {locals : LocalTypes Ty} {live : PlaceId → Option Bool}
    {xs ys : List (LocatedOp (MemoryInst lang))} (placed : BodyPlacement locals live xs ys)
    (p : MemoryInst lang → Prop)
    (beginOk : ∀ (inst : MemoryInst lang) root, definitionRoot locals inst = some root → p (.beginLifetime root))
    (all : ∀ x ∈ xs, p x.instruction) : ∀ y ∈ ys, p y.instruction := by
  induction placed <;> simp_all
  exact beginOk _ _ ‹definitionRoot _ _ = some _›

private theorem BodyPlacement.forall {locals : LocalTypes Ty} {live : PlaceId → Option Bool} {xs ys : List (LocatedOp (MemoryInst lang))}
    (placed : BodyPlacement locals live xs ys) (p : MemoryInst lang → Prop)
    (beginOk : ∀ root, p (.beginLifetime root)) (all : ∀ x ∈ xs, p x.instruction) :
    ∀ y ∈ ys, p y.instruction :=
  placed.forall_of_definition p (fun _ root _ => beginOk root) all

/-- Inserting a lifetime begin contributes no read, write or kill to the binding analysis. -/
theorem BodyPlacement.bindingEvents {locals : LocalTypes Ty} {live : PlaceId → Option Bool}
    {xs ys : List (LocatedOp (MemoryInst lang))} (placed : BodyPlacement locals live xs ys)
    (isCopy : Ty → Bool) :
    ys.flatMap (fun op => op.instruction.bindingEvents isCopy) =
    xs.flatMap (fun op => op.instruction.bindingEvents isCopy) := by
  induction placed <;> simp_all [MemoryInst.bindingEvents]

structure PlacedBlock (locals : LocalTypes Ty) (source : MemoryGraph lang) (a b : MemoryBlock lang) : Prop where
  id : a.id = b.id
  params : a.params = b.params
  ending : a.ending = b.ending
  boundary : a.boundaryOrigins = b.boundaryOrigins
  body : BodyPlacement locals (entryLifetime source a) a.body b.body

structure PlacedGraph (locals : LocalTypes Ty) (a b : MemoryGraph lang) : Prop where
  entry : a.entry = b.entry
  blocks : Traversal (PlacedBlock locals a) a.blocks.toList b.blocks.toList

private theorem placeGraph_placed {locals : LocalTypes Ty} {fn : FnId} {a b : MemoryGraph lang}
    (ok : placeGraph locals fn a = .ok b) : PlacedGraph locals a b := by
  unfold placeGraph at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  · rename_i blocks hb
    cases ok
    have walk := traversal_mapM _ hb
    have rel (x y : MemoryBlock lang)
        (h : (do let body ← placeBody locals fn x.id (entryLifetime a x) x.body
                 return {x with body}) = Except.ok y) : PlacedBlock locals a x y := by
      cases e : placeBody locals fn x.id (entryLifetime a x) x.body <;>
        simp [e, bind, Except.bind, pure, Except.pure] at h
      subst y
      exact ⟨rfl, rfl, rfl, rfl, placeBody_placement _ _ _ _ e⟩
    refine ⟨rfl, ?_⟩
    constructor
    · intro x hx
      obtain ⟨y, hy, h⟩ := walk.forward _ hx
      exact ⟨y, hy, rel _ _ h⟩
    · intro y hy
      obtain ⟨x, hx, h⟩ := walk.backward _ hy
      exact ⟨x, hx, rel _ _ h⟩
    · intro κ left right h
      exact walk.keys _ _ fun x y xy => h x y (rel x y xy)

private theorem PlacedGraph.wf {locals : LocalTypes Ty} {a b : MemoryGraph lang} (placed : PlacedGraph locals a b)
    (wf : a.WF Terminator.successors Sigma.fst Sigma.fst) :
    b.WF Terminator.successors Sigma.fst Sigma.fst := by
  obtain ⟨ids, ⟨entry, he, eid⟩, edges⟩ := wf
  obtain ⟨eb, heb, erel⟩ := placed.blocks.forward _ he
  refine ⟨placed.blocks.keys _ _ (fun _ _ => PlacedBlock.id) ▸ ids,
    ⟨eb, heb, erel.id.symm.trans (eid.trans placed.entry)⟩, ?_⟩
  intro block hb edge mem
  obtain ⟨src, hs, rel⟩ := placed.blocks.backward _ hb
  obtain ⟨succ, hn, id, types⟩ := edges src hs _ (rel.ending ▸ mem)
  obtain ⟨next, hn', link⟩ := placed.blocks.forward _ hn
  exact ⟨next, hn', link.id.symm.trans id, link.params ▸ types⟩

private theorem PlacedGraph.signature {locals : LocalTypes Ty} {profile : Profile} {a b : MemoryGraph lang} (placed : PlacedGraph locals a b)
    {src dst : Interfaces.Memory lang profile} (sigs : dst.signatures = src.signatures)
    {fn : FnId} (valid : src.SignatureMatches fn a) : dst.SignatureMatches fn b := by
  obtain ⟨sig, found, ⟨entry, he, eid, types⟩, blocks⟩ := valid
  obtain ⟨eb, heb, erel⟩ := placed.blocks.forward _ he
  refine ⟨sig, sigs ▸ found,
    ⟨eb, heb, erel.id.symm.trans (eid.trans placed.entry), erel.params ▸ types⟩, ?_⟩
  intro block hb
  obtain ⟨source, hs, rel⟩ := placed.blocks.backward _ hb
  obtain ⟨term, calls⟩ := blocks _ hs
  constructor
  · rw [← rel.ending]; exact term
  · rw [sigs]
    exact rel.body.forall (fun inst => match inst with
      | .call callee destination args _ => ∃ target,
        AList.lookup src.signatures callee = some target ∧
        args.map Sigma.fst = target.parameters ∧ destination.map Sigma.fst = target.result
      | _ => True) (fun _ => True.intro) calls

private theorem PlacedGraph.origins {locals : LocalTypes Ty} {a b : MemoryGraph lang} (placed : PlacedGraph locals a b) (o : Origin) :
    o ∈ b.origins Terminator.origins ↔ o ∈ a.origins Terminator.origins := by
  have member {x y : MemoryBlock lang} (rel : PlacedBlock locals a x y) :
      o ∈ y.body.map LocatedOp.origin ++ y.boundaryOrigins ++ y.ending.origins ↔
        o ∈ x.body.map LocatedOp.origin ++ x.boundaryOrigins ++ x.ending.origins := by
    simp only [List.mem_append, rel.body.origins, rel.boundary, rel.ending]
  simp only [Interfaces.CFG.origins, List.mem_flatMap]
  constructor
  · rintro ⟨y, hy, mem⟩
    obtain ⟨x, hx, h⟩ := placed.blocks.backward _ hy
    exact ⟨x, hx, (member h).mp mem⟩
  · rintro ⟨x, hx, mem⟩
    obtain ⟨y, hy, h⟩ := placed.blocks.forward _ hx
    exact ⟨y, hy, (member h).mpr mem⟩

private def placeFunction (entry : FnId × LocalTypes Ty × MemoryGraph lang) :
    Except LifetimeJoin (FnId × LocalTypes Ty × MemoryGraph lang) := do
  return (entry.1, entry.2.1, ← placeGraph entry.2.1 entry.1 entry.2.2)

inductive GraphFailure (Ty : Type) where
  | layout (missing : MissingLayout Ty)
  | lifetime (join : LifetimeJoin)

variable {language : CoreLanguage} {lowering : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- ISS-0119. Produce the typed Memory carrier executed by Memory.Execution.
Function and block parameters start their own lifetimes through WriteParams. -/
def lowerGraph (mir : MIR lowering profile) :
    Except (GraphFailure language.operands.Ty) (Interfaces.Memory lowering profile) := do
  let prepared ← (prepareGraph (language := language) mir).mapError GraphFailure.layout
  let functions ← (prepared.functions.mapM placeFunction).mapError GraphFailure.lifetime
  return {
    project := mir.project
    entry := mir.entry
    signatures := mir.signatures
    functions
    storage := prepared.storage
    layouts := prepared.layouts
    mutableLocals := mir.mutableLocals
    declarations := mir.declarations}

private theorem placeFunction_shape {x y : FnId × LocalTypes Ty × MemoryGraph lang}
    (h : placeFunction x = .ok y) :
    x.1 = y.1 ∧ x.2.1 = y.2.1 ∧ PlacedGraph x.2.1 x.2.2 y.2.2 := by
  unfold placeFunction at h
  cases placed : placeGraph x.2.1 x.1 x.2.2 <;> simp [placed, bind, Except.bind, pure, Except.pure] at h
  subst y
  exact ⟨rfl, rfl, placeGraph_placed placed⟩

/-- A stored Memory instruction is either an inserted lifetime begin or the classified
logical image of an instruction stored in the MIR input. -/
theorem lowerGraph_instruction_cases {mir : MIR lowering profile}
    {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (pred : MemoryInst lowering → Prop)
    (beginOk : ∀ root, pred (.beginLifetime root))
    (sourceOk : ∀ (classes : PlaceId → StorageClass) fn, fn ∈ mir.functions →
      ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
        pred (classifyInst (language := language) classes (MIR.logicalInstruction op.instruction))) :
    ∀ fn ∈ memory.functions, ∀ block ∈ fn.2.2.blocks.toList, ∀ op ∈ block.body,
      pred op.instruction := by
  unfold lowerGraph at ok
  cases prepared : prepareGraph (language := language) mir with
  | error err => simp [prepared, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases placed : graphs.functions.mapM placeFunction with
    | error err => simp [prepared, placed, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prepared, placed, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      rintro ⟨fn, locals, graph⟩ hf block hb
      obtain ⟨⟨_, _, srcGraph⟩, hs, rel⟩ := (traversal_mapM placeFunction placed).backward _ hf
      obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
      obtain ⟨old, ho, link⟩ := placement.blocks.backward _ hb
      apply link.body.forall pred beginOk
      rw [(prepareGraph_promotionView prepared).1] at hs
      simp only [MIR.promotionView, MIR.logicalView, AList.map, List.map_map, Function.comp_apply, List.mem_map] at hs
      obtain ⟨⟨sourceFn, sourceLocals, sourceGraph⟩, hSource, eq⟩ := hs
      cases eq
      simp only [classifyGraph, Array.toList_map, List.map_map, Function.comp_apply, List.mem_map] at ho
      obtain ⟨sourceBlock, hBlock, rfl⟩ := ho
      simp only [Function.comp_apply, List.forall_mem_map]
      intro op hOp
      exact sourceOk _ _ hSource sourceBlock hBlock op hOp

/-- Every inserted lifetime begin names the declared root whose definition it precedes.
The other instruction facts, block parameters and terminator operands are preserved. -/
theorem lowerGraph_instructionsFormed {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (formed : (mir.promotionView (language := language)).InstructionsFormed language) :
    memory.InstructionsFormed language := by
  unfold lowerGraph at ok
  cases prepared : prepareGraph (language := language) mir with
  | error err => simp [prepared, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases placed : graphs.functions.mapM placeFunction with
    | error err => simp [prepared, placed, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prepared, placed, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      rintro ⟨fn, locals, graph⟩ hf block hb
      obtain ⟨⟨_, _, srcGraph⟩, hs, rel⟩ := (traversal_mapM placeFunction placed).backward _ hf
      obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
      obtain ⟨old, ho, link⟩ := placement.blocks.backward _ hb
      rw [(prepareGraph_promotionView prepared).1] at hs
      obtain ⟨params, body, term⟩ := formed _ hs _ ho
      refine ⟨link.params ▸ params, ?_, link.ending ▸ term⟩
      refine link.body.forall_of_definition (fun inst =>
        inst.formationFacts.check language mir.declarations profile.memoryTarget mir.signatures _ = true) ?_ body
      intro inst root selects
      unfold definitionRoot at selects
      exact (Option.filter_eq_some_iff.mp selects).2

private theorem BodyPlacement.promotionPlaces {locals : LocalTypes Ty} {live : PlaceId → Option Bool}
    {xs ys : List (LocatedOp (MemoryInst lang))} (placement : BodyPlacement locals live xs ys) :
    ys.flatMap (fun op => op.instruction.promotionPlaces) = xs.flatMap (fun op => op.instruction.promotionPlaces) := by
  induction placement <;> simp_all [MemoryInst.promotionPlaces]

private theorem PlacedBlock.promotionPlaces {locals : LocalTypes Ty} {graph : MemoryGraph lang}
    {old new : MemoryBlock lang} (placed : PlacedBlock locals graph old new) :
    MemoryBlock.promotionPlaces new = MemoryBlock.promotionPlaces old := by
  simp only [MemoryBlock.promotionPlaces, placed.params, placed.ending, placed.body.promotionPlaces]

private theorem BodyPlacement.addressOperands {locals : LocalTypes Ty} {live : PlaceId → Option Bool}
    {xs ys : List (LocatedOp (MemoryInst lang))} (placement : BodyPlacement locals live xs ys) :
    ys.flatMap (fun op => op.instruction.addressOperands) =
      xs.flatMap (fun op => op.instruction.addressOperands) := by
  induction placement <;> simp_all [MemoryInst.addressOperands]

/-- The only inserted instructions are lifetime markers, which carry no promoted places. -/
theorem lowerGraph_promotionPlacesWF {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (formed : mir.promotionView.PromotionPlacesWF language) : memory.PromotionPlacesWF language := by
  unfold lowerGraph at ok
  cases prepared : prepareGraph (language := language) mir with
  | error err => simp [prepared, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases placed : graphs.functions.mapM placeFunction with
    | error err => simp [prepared, placed, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prepared, placed, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      obtain ⟨functionsEq, storageEq⟩ := prepareGraph_promotionView prepared
      have sourceBlock (fn locals graph) (hf : (fn, locals, graph) ∈ functions)
          (block : MemoryBlock lowering) (hb : block ∈ graph.blocks.toList) :
          ∃ srcGraph, (fn, locals, srcGraph) ∈ (mir.promotionView (language := language)).functions ∧
            ∃ old ∈ srcGraph.blocks.toList, PlacedBlock locals srcGraph old block := by
        obtain ⟨⟨_, _, srcGraph⟩, hs, rel⟩ := (traversal_mapM placeFunction placed).backward _ hf
        obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
        exact ⟨srcGraph, functionsEq ▸ hs, placement.blocks.backward _ hb⟩
      refine ⟨?_, ?_, ?_⟩
      · rintro ⟨fn, locals, graph⟩ hf block hb p hp
        obtain ⟨srcGraph, hs, old, ho, link⟩ := sourceBlock fn locals graph hf block hb
        exact formed.1 _ hs old ho p (link.promotionPlaces ▸ hp)
      · rintro ⟨fn, locals, graph⟩ hf block hb op hop addr ha
        obtain ⟨srcGraph, hs, old, ho, link⟩ := sourceBlock fn locals graph hf block hb
        have member : addr ∈ block.body.flatMap (fun op => op.instruction.addressOperands) :=
          List.mem_flatMap.mpr ⟨op, hop, ha⟩
        rw [link.body.addressOperands] at member
        obtain ⟨source, member, hAddr⟩ := List.mem_flatMap.mp member
        exact formed.2.1 _ hs old ho source member addr hAddr
      · rintro ⟨fn, locals, graph⟩ hf block hb p hp
        obtain ⟨srcGraph, hs, old, ho, link⟩ := sourceBlock fn locals graph hf block hb
        have decls : (mir.promotionView (language := language)).declarations = mir.declarations := rfl
        simpa only [storageEq, decls] using formed.2.2 _ hs old ho p (link.promotionPlaces ▸ hp)

/-- Lifetime placement preserves the physically classified parameter destinations. -/
theorem lowerGraph_virtualParamsWF {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (formed : (mir.promotionView (language := language)).VirtualParamsWF) :
    memory.VirtualParamsWF := by
  unfold lowerGraph at ok
  cases prepared : prepareGraph (language := language) mir with
  | error err => simp [prepared, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases placed : graphs.functions.mapM placeFunction with
    | error err => simp [prepared, placed, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prepared, placed, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      rintro ⟨fn, locals, graph⟩ hf block hb
      obtain ⟨⟨_, _, srcGraph⟩, hs, rel⟩ := (traversal_mapM placeFunction placed).backward _ hf
      obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
      obtain ⟨old, ho, link⟩ := placement.blocks.backward _ hb
      rw [(prepareGraph_promotionView prepared).1] at hs
      exact link.params ▸ formed _ hs _ ho

private theorem PlacedGraph.bindingProjection {locals : LocalTypes Ty} {a b : MemoryGraph lang}
    (placed : PlacedGraph locals a b) (isCopy : Ty → Bool) :
    MemoryGraph.BindingProjection isCopy id a b := by
  constructor
  · have ids := placed.blocks.keys _ _ fun _ _ => PlacedBlock.id
    let edges (block : MemoryBlock lang) := block.ending.successors.map fun e => (block.id, e.target)
    have edgeLists := placed.blocks.keys edges edges fun _ _ rel => by simp only [edges, rel.ending, rel.id]
    have eq : a.bindingStarts = b.bindingStarts := by
      unfold MemoryGraph.bindingStarts
      change cfgBindingStarts _ (a.blocks.toList.flatMap edges) _ = cfgBindingStarts _ (b.blocks.toList.flatMap edges) _
      rw [List.flatMap_def, List.flatMap_def, ids, edgeLists, placed.entry]
    exact fun _ h => eq ▸ h
  · intro block hb
    obtain ⟨old, ho, rel⟩ := placed.blocks.backward _ hb
    refine ⟨old, ho, rel.id, rel.params, (rel.body.bindingEvents isCopy).symm, ?_⟩
    rw [rel.ending]
    cases block.ending <;> rfl

/-- Both the ordered operand events and the empty binding starts survive insertion of lifetime markers. -/
theorem lowerGraph_definitelyBound {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (bound : mir.promotionView.DefinitelyBound (language := language)) :
    memory.DefinitelyBound (language := language) := by
  unfold lowerGraph at ok
  cases prepared : prepareGraph (language := language) mir with
  | error err => simp [prepared, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases placed : graphs.functions.mapM placeFunction with
    | error err => simp [prepared, placed, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prepared, placed, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      rintro ⟨fn, locals, graph⟩ hf
      obtain ⟨⟨_, _, srcGraph⟩, hs, rel⟩ := (traversal_mapM placeFunction placed).backward _ hf
      obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
      rw [(prepareGraph_promotionView prepared).1] at hs
      letI := language.typeDecidableEq
      exact (placement.bindingProjection _).definitelyBound (bound _ hs)

/-- Static part of the frozen contract on the actual result of lowering.
The source handoff is the input invariant of the registry edge. -/
structure GraphFormation (mir : MIR lowering profile) (memory : Interfaces.Memory lowering profile) : Prop where
  project : memory.project = mir.project
  entry : memory.entry = mir.entry
  signatures : memory.signatures = mir.signatures
  declarations : memory.declarations = mir.declarations
  mutability : memory.mutableLocals = mir.mutableLocals
  origins : PreservesOrigins mir.origins memory.origins
  layouts : LayoutsMatch language.layout memory
  promotion : PromotionSound (language := language) mir memory
  retainedRoots : RetainsTypedRoots mir memory
  viewWF : memory.ViewWF (language := language)
  placement : ∃ prepared, prepareGraph (language := language) mir = .ok prepared ∧
    ∀ fn locals graph, (fn, locals, graph) ∈ prepared.functions →
      ∃ placed, (fn, locals, placed) ∈ memory.functions ∧ PlacedGraph locals graph placed

theorem lowerGraph_formation {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (source : mir.logicalView.ViewWF (language := language)) : GraphFormation (language := language) mir memory := by
  unfold lowerGraph at ok
  cases prep : prepareGraph (language := language) mir with
  | error err => simp [prep, Except.mapError, bind, Except.bind] at ok
  | ok graphs =>
    cases body : graphs.functions.mapM placeFunction with
    | error err => simp [prep, body, Except.mapError, bind, Except.bind] at ok
    | ok functions =>
      simp only [prep, body, Except.mapError, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
      subst memory
      let memory : Interfaces.Memory lowering profile := {
        project := mir.project, entry := mir.entry, signatures := mir.signatures
        functions, layouts := graphs.layouts, storage := graphs.storage, mutableLocals := mir.mutableLocals
        declarations := mir.declarations }
      have walk := traversal_mapM placeFunction body
      have ids := walk.keys Prod.fst Prod.fst fun _ _ h => (placeFunction_shape h).1
      have decls := walk.keys (fun e => (e.1, e.2.1)) (fun e => (e.1, e.2.1))
        fun _ _ h => Prod.ext (placeFunction_shape h).1 (placeFunction_shape h).2.1
      obtain ⟨layouts, layoutKeys, slots, geometry⟩ := prepareGraph_layouts (memory := memory)
        prep rfl rfl decls.symm source.tablesWF
      obtain ⟨keys, storageKeys, storage, valid⟩ := prepareGraph_tables prep source.tablesWF
      have retained fn locals graph (h : (fn, locals, graph) ∈ graphs.functions) :
          ∃ placed, (fn, locals, placed) ∈ memory.functions := by
        obtain ⟨⟨_, _, placed⟩, hm, rel⟩ := walk.forward _ h
        obtain ⟨rfl, rfl, _⟩ := placeFunction_shape rel
        exact ⟨placed, hm⟩
      have sourceLocals fn locals graph (h : (fn, locals, graph) ∈ mir.functions) :
          (List.map Prod.fst locals).Nodup := by
        have m : ∃ logical, (fn, locals, logical) ∈ mir.logicalView.functions :=
          ⟨_, List.mem_map_of_mem (f := fun (e : FnId × _ × MIRGraph lowering) => (e.1, _)) h⟩
        obtain ⟨_, hm⟩ := m
        exact (source.tablesWF.2.2.2.2.2.2 _ _ _ hm).1
      have promoted := prepareGraph_promotion (memory := memory) prep rfl retained
        (show (List.map Prod.fst mir.functions).Nodup from by
          simpa only [Interfaces.MIR.logicalView, AList.map, List.map_map, Function.comp_def] using source.tablesWF.1) sourceLocals
      have origins (o : Origin) : o ∈ memory.origins ↔ o ∈ mir.logicalView.origins := by
        rw [← prepareGraph_origins prep]
        change o ∈ functions.flatMap _ ↔ _
        simp only [List.mem_flatMap]
        constructor
        · rintro ⟨y, hy, member⟩
          obtain ⟨x, hx, rel⟩ := walk.backward _ hy
          exact ⟨x, hx, ((placeFunction_shape rel).2.2.origins o).mp member⟩
        · rintro ⟨x, hx, member⟩
          obtain ⟨y, hy, rel⟩ := walk.forward _ hx
          exact ⟨y, hy, ((placeFunction_shape rel).2.2.origins o).mpr member⟩
      have fnKeys := ids.symm.trans keys
      have prepDecls : List.map (fun e => (e.1, e.2.1)) graphs.functions =
          List.map (fun e => (e.1, e.2.1)) (mir.logicalView (language := language)).functions := by
        unfold prepareGraph MIR.promotionView at prep
        simp only [bind, Except.bind] at prep
        split at prep
        · cases prep
        · cases prep
          simp [List.map_map, Function.comp_def]
      have invEq : List.map (fun e => (e.1, e.2.1)) memory.functions =
          List.map (fun e => (e.1, e.2.1)) (mir.logicalView (language := language)).functions :=
        decls.symm.trans prepDecls
      have hRetained : RetainsTypedRoots mir memory :=
        RetainsTypedRoots.of_logicalView_inventories_eq invEq source.tablesWF
      have hMut : MutableLocalsWF memory.functions memory.mutableLocals := by
        refine ⟨source.mutableLocalsWF.1, fun fn roots hmem => ?_⟩
        obtain ⟨locals, _, hlogFn, hroots⟩ := source.mutableLocalsWF.2 fn roots hmem
        have hpair : (fn, locals) ∈ List.map (fun e => (e.1, e.2.1)) memory.functions := by
          rw [invEq]
          exact List.mem_map.mpr ⟨(fn, locals, _), hlogFn, rfl⟩
        obtain ⟨⟨fn', locals', graph'⟩, hmemFn, heq⟩ := List.mem_map.mp hpair
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj heq
        exact ⟨locals', graph', hmemFn, hroots⟩
      refine ⟨rfl, rfl, rfl, rfl, rfl, ?_, layouts, promoted, hRetained, ?_, ?_⟩
      · rw [← logicalView_origins mir]
        exact ⟨fun o => (origins o).mp, fun o => (origins o).mpr⟩
      · refine ⟨⟨fnKeys ▸ source.tablesWF.1, source.tablesWF.2.1, storageKeys ▸ source.tablesWF.1,
            layoutKeys ▸ source.tablesWF.1, storage, slots, ?_⟩,
          fnKeys ▸ source.entry_mem, fun o h => source.origins_bind o ((origins o).mp h), geometry,
          source.declarationsWF, hMut, layouts, ?_, ?_⟩
        · intro fn locals graph hm
          obtain ⟨⟨oldFn, oldLocals, src⟩, hs, rel⟩ := walk.backward _ hm
          obtain ⟨rfl, rfl, placement⟩ := placeFunction_shape rel
          obtain ⟨unique, cfg, sig⟩ := valid oldFn oldLocals src hs
          exact ⟨unique, placement.wf cfg, placement.signature rfl sig⟩
        · change memory.TablesFormed (language := language)
          unfold Interfaces.Memory.TablesFormed
          rw [fnKeys, layoutKeys]
          exact ⟨source.tablesFormed.signatureTypes, fun _ h => h,
            source.tablesFormed.functionSignatures⟩
        · intro entry he block hb
          obtain ⟨src, hs, rel⟩ := walk.backward _ he
          obtain ⟨old, ho, placed⟩ := (placeFunction_shape rel).2.2.blocks.backward _ hb
          exact placed.body.forall (fun inst => inst.opSignatureOk (language := language)
            mir.declarations profile.memoryTarget = true) (fun _ => rfl)
            (prepareGraph_opSignatures prep source.opSignaturesWF _ hs _ ho)
      · refine ⟨graphs, prep, ?_⟩
        intro fn locals graph h
        obtain ⟨⟨_, _, placed⟩, hm, rel⟩ := walk.forward _ h
        obtain ⟨rfl, rfl, certificate⟩ := placeFunction_shape rel
        exact ⟨placed, hm, certificate⟩

/-- The execution facts and the promotion certificate of the physically placed graph. -/
structure GraphHandoff (mir : MIR lowering profile) (memory : Interfaces.Memory lowering profile) : Prop where
  project : memory.project = mir.project
  entry : memory.entry = mir.entry
  signatures : memory.signatures = mir.signatures
  declarations : memory.declarations = mir.declarations
  mutability : memory.mutableLocals = mir.mutableLocals
  origins : PreservesOrigins mir.origins memory.origins
  layouts : LayoutsMatch language.layout memory
  promotion : PromotionSound (language := language) mir memory
  retainedRoots : RetainsTypedRoots mir memory
  handoff : memory.HandoffWF (language := language)
  placement : ∃ prepared, prepareGraph (language := language) mir = .ok prepared ∧
    ∀ fn locals graph, (fn, locals, graph) ∈ prepared.functions →
      ∃ placed, (fn, locals, placed) ∈ memory.functions ∧ PlacedGraph locals graph placed

theorem lowerGraph_handoff {mir : MIR lowering profile} {memory : Interfaces.Memory lowering profile}
    (ok : lowerGraph (language := language) mir = .ok memory)
    (source : mir.logicalView.ViewWF (language := language))
    (promotion : mir.promotionView.PromotionWF (language := language)) : GraphHandoff (language := language) mir memory := by
  let formed := lowerGraph_formation ok source
  refine { formed with handoff := ⟨formed.viewWF, lowerGraph_instructionsFormed ok promotion.1,
    lowerGraph_virtualParamsWF ok promotion.2.1, lowerGraph_definitelyBound ok promotion.2.2.1,
    lowerGraph_promotionPlacesWF ok promotion.2.2.2.1, ?_⟩ }
  apply (virtualRootsCopy_iff_mem formed.viewWF.tablesWF).mpr
  intro fn classes root table virtual
  obtain ⟨ty, locals, graph, targetLocals, targetGraph, member, declared, targetMember, targetDeclared, scalar, noEscape⟩ :=
    formed.promotion.2 fn classes root table virtual
  have logicalMember : ∃ logicalGraph, (fn, locals, logicalGraph) ∈ mir.logicalView.functions := by
    unfold MIR.logicalView
    rw [AList.map]
    exact ⟨_, List.mem_map_of_mem member⟩
  obtain ⟨logicalGraph, logicalMember⟩ := logicalMember
  have row := AList.lookup_of_mem source.tablesWF.1 logicalMember
  have unique := (source.tablesWF.2.2.2.2.2.2 _ _ _ logicalMember).1
  have typed := AList.lookup_of_mem unique declared
  have classified : mir.promotionView.classAt fn root = some .virtual := by
    unfold Interfaces.Memory.classAt
    simp only [MIR.promotionView]
    rw [lookup_map_of_key _ (fun ⟨_, _, _⟩ => rfl), row]
    simp only [Option.map_some, Option.bind_eq_bind, Option.bind_some]
    unfold classifyLocals
    rw [lookup_map_of_key _ (fun ⟨_, _⟩ => rfl), typed]
    simp only [Option.map_some]
    exact congrArg some ((storageClass_virtual_iff mir fn root ty).mpr ⟨scalar, noEscape⟩)
  obtain ⟨copyTy, copyDeclared, copy⟩ := promotion.2.2.2.2 fn root classified
  have rooted : mir.promotionView.rootType fn root = some ty := by
    unfold Interfaces.Memory.rootType
    simp only [MIR.promotionView]
    rw [lookup_map_of_key _ (fun ⟨_, _, _⟩ => rfl), row]
    exact typed
  cases rooted.symm.trans copyDeclared
  exact ⟨targetLocals, targetGraph, ty, targetMember, targetDeclared, copy⟩

section UnambiguousPlacement

variable {Ty : Type} {lang : LoweringLanguage Ty}

private theorem mem_of_mem_erase_constructive {α : Type} [BEq α] [LawfulBEq α] :
    ∀ {xs : List α} {x y : α}, x ∈ xs.erase y → x ∈ xs
  | [], _, _, h => nomatch h
  | a :: rest, x, y, h => by
    simp only [List.erase_cons] at h
    cases hay : (a == y)
    · rw [hay] at h
      rcases List.mem_cons.mp h with rfl | h'
      · exact .head _
      · exact .tail _ (mem_of_mem_erase_constructive h')
    · rw [hay] at h
      exact .tail _ h

/-- Induction over a multi-source lifetime worklist. The step only needs to cover
states in its finite domain. -/
theorem walkEntries_invariant (next : Entry → List Entry) (domain : List Entry) (P : Entry → Prop)
    (step : ∀ x, P x → ∀ y ∈ next x, y ∈ domain → P y)
    (remaining pending : List Entry)
    (hrem : ∀ x ∈ remaining, x ∈ domain)
    (hpend : ∀ x ∈ pending, x ∈ domain → P x) :
    ∀ x ∈ walkEntries next remaining pending, P x := by
  fun_induction walkEntries with
  | case1 => intro _ h; cases h
  | case2 remaining key rest member ih =>
    intro x hx
    have hkey : P key := hpend key (.head _) (hrem key member)
    rcases List.mem_cons.mp hx with rfl | hx
    · exact hkey
    · refine ih (fun y hy => hrem y (mem_of_mem_erase_constructive hy)) ?_ x hx
      intro y hy hdom
      rcases List.mem_append.mp hy with hnext | hrest
      · exact step key hkey y hnext hdom
      · exact hpend y (.tail _ hrest) hdom
  | case3 remaining key rest _ ih =>
    exact ih hrem (fun y hy hdom => hpend y (.tail _ hy) hdom)

private theorem reachableEntries_sound (graph : MemoryGraph lang) (root : PlaceId)
    (remaining pending : List Entry)
    (hrem : ∀ x ∈ remaining, x ∈ entryDomain graph)
    (hpend : ∀ x ∈ pending, x ∈ entryDomain graph → EntryPath graph root x) :
    ∀ x ∈ reachableEntries graph root remaining pending, EntryPath graph root x := by
  exact walkEntries_invariant _ _ _ (fun _ path _ h d => .edge path h d) _ _ hrem hpend

/-- Exact condition under which `entryLifetime graph block root` succeeds (`some _`). -/
def RootUnambiguousAt (graph : MemoryGraph lang) (block : MemoryBlock lang) (root : PlaceId) : Prop :=
  block.params.any (·.2.logical.root == root) = true ∨
  graph.blocks.any (fun b => b.ending.successors.any (·.target == block.id)) = false ∨
  ¬ (EntryPath graph root (block.id, true) ∧ EntryPath graph root (block.id, false))

/-- Decidable check for whether `root` has an ambiguous lifetime join at any block of `graph`. -/
def hasAmbiguousJoin (graph : MemoryGraph lang) (root : PlaceId) : Bool :=
  graph.blocks.any fun block => (entryLifetime graph block root).isNone

theorem rootUnambiguousAt_of_hasAmbiguousJoin_false {graph : MemoryGraph lang} {root : PlaceId}
    (h : hasAmbiguousJoin graph root = false) {block : MemoryBlock lang}
    (hmem : block ∈ graph.blocks.toList) :
    RootUnambiguousAt graph block root := by
  have hnotNone : (entryLifetime graph block root).isNone = false := by
    cases hval : (entryLifetime graph block root).isNone
    · rfl
    · have hany : hasAmbiguousJoin graph root = true :=
        Array.any_eq_true'.mpr ⟨block, Array.mem_toList_iff.mp hmem, hval⟩
      rw [h] at hany
      cases hany
  cases hparam : block.params.any (·.2.logical.root == root) with
  | true => exact .inl hparam
  | false =>
    cases hedge : graph.blocks.any (fun b => b.ending.successors.any (·.target == block.id)) with
    | false => exact .inr (.inl hedge)
    | true =>
      refine .inr (.inr ?_)
      rintro ⟨htrue, hfalse⟩
      have covers := reachableEntries_closed graph root (entryDomain graph) [(graph.entry, false)]
      have all : ∀ {key}, EntryPath graph root key →
          key ∈ reachableEntries graph root (entryDomain graph) [(graph.entry, false)] := by
        intro key p
        induction p with
        | initial mem => exact covers.1 _ (.head _) mem
        | edge _ step mem ih => exact covers.2 _ ih _ step mem
      have ht := List.contains_iff_mem.mpr (all htrue)
      have hf := List.contains_iff_mem.mpr (all hfalse)
      have hnone : entryLifetime graph block root = none := by
        simp only [entryLifetime, hparam, hedge, ht, hf, Bool.false_eq_true, ite_false,
          Bool.not_true, Bool.and_self, ite_true, Id.run_pure]
      rw [hnone] at hnotNone
      cases hnotNone

private theorem entryLifetime_isSome_of_rootUnambiguousAt {graph : MemoryGraph lang}
    {block : MemoryBlock lang} {root : PlaceId}
    (h : RootUnambiguousAt graph block root) :
    (entryLifetime graph block root).isSome = true := by
  cases hparam : block.params.any (·.2.logical.root == root) with
  | true => simp only [entryLifetime, hparam, ite_true, Id.run_pure, Option.isSome_some]
  | false =>
    cases hedge : graph.blocks.any (fun b => b.ending.successors.any (·.target == block.id)) with
    | false =>
      simp only [entryLifetime, hparam, hedge, Bool.false_eq_true, ite_false,
        Bool.not_false, ite_true, Id.run_pure, Option.isSome_some]
    | true =>
      have hnotBoth : ¬ (EntryPath graph root (block.id, true) ∧ EntryPath graph root (block.id, false)) := by
        rcases h with hp | he | hnb
        · rw [hparam] at hp; cases hp
        · rw [hedge] at he; cases he
        · exact hnb
      have hsound := reachableEntries_sound graph root (entryDomain graph) [(graph.entry, false)]
        (fun _ hx => hx) (fun x hx hdom => by
          cases List.mem_singleton.mp hx
          exact .initial hdom)
      cases ht : (reachableEntries graph root (entryDomain graph) [(graph.entry, false)]).contains (block.id, true) with
      | false =>
        simp only [entryLifetime, hparam, hedge, ht, Bool.false_eq_true, ite_false,
          Bool.not_true, Bool.false_and, Id.run_pure, Option.isSome_some]
      | true =>
        cases hf : (reachableEntries graph root (entryDomain graph) [(graph.entry, false)]).contains (block.id, false) with
        | false =>
          simp only [entryLifetime, hparam, hedge, ht, hf, Bool.false_eq_true, ite_false,
            Bool.not_true, Bool.and_false, Id.run_pure, Option.isSome_some]
        | true =>
          exact (hnotBoth ⟨hsound _ (List.contains_iff_mem.mp ht),
            hsound _ (List.contains_iff_mem.mp hf)⟩).elim

/-- Public structural induction principle for `EntryPath`, independent of private worklist helpers. -/
theorem EntryPath.ind_step {graph : MemoryGraph lang} {root : PlaceId}
    (P : BlockId → Bool → Prop)
    (hInit : P graph.entry false)
    (hEdge : ∀ (src : MemoryBlock lang) (prev : Bool) (edge : CFGEdge (Sigma (MemoryRead Ty lang.literal))),
      graph.blocks.find? (·.id == src.id) = some src →
      EntryPath graph root (src.id, prev) → P src.id prev →
      edge ∈ src.ending.successors →
      P edge.target (src.body.foldl (fun fact op =>
        (match op.instruction with
          | .bind dst _ | .op dst .. => if dst.logical.root = root then some true else none
          | .beginLifetime id => if id = root then some true else none
          | .endLifetime id => if id = root then some false else none
          | .call _ dst .. => if dst.any (fun p : Sigma (MemoryPlace Ty) => p.2.logical.root == root) then some true else none
          | .destructure _ bindings => if bindings.any (fun b : FieldId × Sigma (MemoryPlace Ty) => b.2.2.logical.root == root) then some true else none
          | .addWithOverflow _ dst flag _ _ =>
            if dst.logical.root = root || flag.logical.root = root then some true else none
          | .assign .. => none).getD fact)
        (prev || src.params.any (fun p : Sigma (MemoryPlace Ty) => p.2.logical.root == root))))
    {bid : BlockId} {inc : Bool} (h : EntryPath graph root (bid, inc)) :
    P bid inc := by
  have aux : ∀ {key}, EntryPath graph root key → P key.1 key.2 := by
    intro key hp
    induction hp with
    | initial _ => exact hInit
    | @edge x y hp' hnext _ ih =>
      rcases x with ⟨srcId, prev⟩
      rcases y with ⟨tgtId, outLive⟩
      unfold nextEntries at hnext
      split at hnext
      · cases hnext
      · rename_i src hfind
        have hbeq : (src.id == srcId) = true :=
          Array.find?_some (p := fun b : MemoryBlock lang => b.id == srcId) hfind
        have hid : src.id = srcId := eq_of_beq hbeq
        subst hid
        obtain ⟨edge, hedge, hpair⟩ := List.mem_map.mp hnext
        obtain ⟨htgt, hout⟩ := Prod.mk.inj hpair
        subst htgt hout
        exact hEdge src prev edge hfind hp' ih hedge
  exact aux h

theorem EntryPath.mk_initial {graph : MemoryGraph lang} {root : PlaceId}
    {block : MemoryBlock lang} (hmem : block ∈ graph.blocks.toList) (hid : block.id = graph.entry) :
    EntryPath graph root (graph.entry, false) :=
  .initial (List.mem_flatMap.mpr ⟨block, hmem, by rw [hid]; exact .head _⟩)

theorem EntryPath.mk_edge {graph : MemoryGraph lang} {root : PlaceId}
    {src dst : MemoryBlock lang} {prev : Bool} {edge}
    (hp : EntryPath graph root (src.id, prev))
    (hfind : graph.blocks.find? (·.id == src.id) = some src)
    (hedge : edge ∈ src.ending.successors)
    (hdst : dst ∈ graph.blocks.toList) (hid : dst.id = edge.target) :
    EntryPath graph root (dst.id, src.body.foldl (fun fact op =>
      (match op.instruction with
        | .bind dst _ | .op dst .. => if dst.logical.root = root then some true else none
        | .beginLifetime id => if id = root then some true else none
        | .endLifetime id => if id = root then some false else none
        | .call _ dst .. => if dst.any (fun p : Sigma (MemoryPlace Ty) => p.2.logical.root == root) then some true else none
        | .destructure _ bindings => if bindings.any (fun b : FieldId × Sigma (MemoryPlace Ty) => b.2.2.logical.root == root) then some true else none
        | .addWithOverflow _ dst flag _ _ =>
          if dst.logical.root = root || flag.logical.root = root then some true else none
        | .assign .. => none).getD fact)
      (prev || src.params.any (fun p : Sigma (MemoryPlace Ty) => p.2.logical.root == root))) := by
  refine .edge hp ?_ ?_
  · unfold nextEntries
    rw [hfind]
    exact List.mem_map.mpr ⟨edge, hedge, Prod.ext hid.symm rfl⟩
  · refine List.mem_flatMap.mpr ⟨dst, hdst, ?_⟩
    cases src.body.foldl _ _
    · exact .head _
    · exact .tail _ (.head _)

private theorem placeBody_ok_of_isSome (locals : LocalTypes Ty) (fn : FnId) (block : BlockId)
    (live : PlaceId → Option Bool) (body : List (LocatedOp (MemoryInst lang)))
    (h : ∀ op ∈ body, ∀ root, definitionRoot locals op.instruction = some root → (live root).isSome = true) :
    ∃ placed, placeBody locals fn block live body = .ok placed := by
  induction body generalizing live with
  | nil => exact ⟨[], rfl⟩
  | cons op rest ih =>
    have hNext : ∀ op' ∈ rest, ∀ root, definitionRoot locals op'.instruction = some root →
        ((lifetimeChange op.instruction root).orElse (fun _ => live root)).isSome = true := by
      intro op' hop' root hdef
      have hl := h op' (.tail _ hop') root hdef
      cases hc : lifetimeChange op.instruction root with
      | some _ => rfl
      | none => simpa [Option.orElse] using hl
    obtain ⟨tail, htail⟩ := ih _ hNext
    cases hd : definitionRoot locals op.instruction with
    | none =>
      refine ⟨op :: tail, ?_⟩
      unfold placeBody
      rw [hd]
      dsimp only
      simp only [bind, Except.bind, pure, Except.pure, List.nil_append]
      rw [htail]
    | some root =>
      have hl := h op (.head _) root hd
      cases hlv : live root with
      | none => rw [hlv] at hl; cases hl
      | some b =>
        cases b
        · refine ⟨⟨op.origin, .beginLifetime root⟩ :: op :: tail, ?_⟩
          unfold placeBody
          rw [hd]
          dsimp only
          rw [hlv]
          dsimp only
          simp only [bind, Except.bind, pure, Except.pure, List.cons_append, List.nil_append]
          rw [htail]
        · refine ⟨op :: tail, ?_⟩
          unfold placeBody
          rw [hd]
          dsimp only
          rw [hlv]
          dsimp only
          simp only [bind, Except.bind, pure, Except.pure, List.nil_append]
          rw [htail]

private theorem list_mapM_ok_of_forall {α β ε : Type} (f : α → Except ε β) (xs : List α)
    (h : ∀ x ∈ xs, ∃ y, f x = .ok y) : ∃ ys, xs.mapM f = .ok ys := by
  induction xs with
  | nil => exact ⟨[], rfl⟩
  | cons x rest ih =>
    obtain ⟨y, hy⟩ := h x (.head _)
    obtain ⟨ys, hys⟩ := ih (fun a ha => h a (.tail _ ha))
    refine ⟨y :: ys, ?_⟩
    rw [List.mapM_cons, hy, hys]
    rfl

/-- When every `bind`/`op` definition root in every block of every prepared function is
unambiguous (`RootUnambiguousAt`), `lowerGraph` is guaranteed to succeed. -/
theorem lowerGraph_ok_of_unambiguous {language : CoreLanguage}
    {lowering : LoweringLanguage language.operands.Ty} {profile : Profile}
    {mir : MIR lowering profile} {prepared : PreparedGraphs lowering profile}
    (hprep : prepareGraph (language := language) mir = .ok prepared)
    (hunambig : ∀ fn locals graph, (fn, locals, graph) ∈ prepared.functions →
      ∀ block ∈ graph.blocks.toList, ∀ op ∈ block.body, ∀ root,
        definitionRoot locals op.instruction = some root →
        RootUnambiguousAt graph block root) :
    ∃ memory, lowerGraph (language := language) mir = .ok memory := by
  have hFns : ∃ fns, prepared.functions.mapM placeFunction = .ok fns := by
    apply list_mapM_ok_of_forall
    rintro ⟨fn, locals, graph⟩ hmem
    have hBlks : ∃ blks, graph.blocks.toList.mapM (fun block => do
        let body ← placeBody locals fn block.id (entryLifetime graph block) block.body
        return {block with body}) = .ok blks := by
      apply list_mapM_ok_of_forall
      intro block hb
      obtain ⟨placed, hp⟩ := placeBody_ok_of_isSome locals fn block.id (entryLifetime graph block) block.body
        (fun op hop root hdef =>
          entryLifetime_isSome_of_rootUnambiguousAt (hunambig fn locals graph hmem block hb op hop root hdef))
      refine ⟨{block with body := placed}, ?_⟩
      change (placeBody locals fn block.id (entryLifetime graph block) block.body).bind _ = _
      rw [hp]
      rfl
    obtain ⟨blks, hblks⟩ := hBlks
    refine ⟨(fn, locals, {graph with blocks := blks.toArray}), ?_⟩
    unfold placeFunction placeGraph
    rw [hblks]
    rfl
  obtain ⟨fns, hfns⟩ := hFns
  refine ⟨{
    project := mir.project
    entry := mir.entry
    signatures := mir.signatures
    functions := fns
    storage := prepared.storage
    layouts := prepared.layouts
    mutableLocals := mir.mutableLocals
    declarations := mir.declarations }, ?_⟩
  unfold lowerGraph
  rw [hprep]
  simp only [Except.mapError, bind, Except.bind, pure, Except.pure]
  rw [hfns]

private theorem placeBody_definitions (locals : LocalTypes Ty) (fn : FnId) (block : BlockId)
    {live : PlaceId → Option Bool} {body : List (LocatedOp (MemoryInst lang))}
    {root : LocatedOp (MemoryInst lang) → PlaceId}
    (defines : ∀ op ∈ body, definitionRoot locals op.instruction = some (root op))
    (fresh : (body.map root).Nodup) (dead : ∀ op ∈ body, live (root op) = some false) :
    placeBody locals fn block live body =
      .ok (body.flatMap fun op => [⟨op.origin, .beginLifetime (root op)⟩, op]) := by
  induction body generalizing live with
  | nil => rfl
  | cons op rest ih =>
    obtain ⟨apart, fresh⟩ := List.nodup_cons.mp fresh
    have here := defines op (.head _)
    have kept (p : PlaceId) (ne : p ≠ root op) : lifetimeChange op.instruction p = none := by
      generalize op.instruction = inst at here
      cases inst <;> simp only [definitionRoot, Option.filter_none, reduceCtorEq] at here
      all_goals
        have same := Option.some.inj (Option.filter_eq_some_iff.mp here).1
        simp only [lifetimeChange, same, Ne.symm ne, ite_false]
    have tail := ih (live := fun p => (lifetimeChange op.instruction p).orElse fun _ => live p)
      (fun o m => defines o (.tail _ m)) fresh (fun o m => by
        have ne : root o ≠ root op := fun same => apart (same ▸ List.mem_map_of_mem m)
        simp only [kept _ ne, Option.orElse_none]
        exact dead o (.tail _ m))
    simp only [placeBody, here, dead op (.head _), tail, bind, Except.bind, pure, Except.pure]
    rfl

/-- **Placement in a program of one straight-line block.** When every instruction defines its own
declared root, each definition is preceded by that root's lifetime start, and nothing else
changes. -/
theorem lowerGraph_straightLine {mir : MIR lowering profile}
    {prepared : PreparedGraphs lowering profile}
    (prep : prepareGraph (language := language) mir = .ok prepared)
    {fn : FnId} {locals : LocalTypes language.operands.Ty} {entry : BlockId}
    {block : MemoryBlock lowering}
    (single : prepared.functions = [(fn, locals, ⟨entry, #[block]⟩)])
    (noParams : block.params = []) (noSuccessors : block.ending.successors = [])
    {root : LocatedOp (MemoryInst lowering) → PlaceId}
    (defines : ∀ op ∈ block.body, definitionRoot locals op.instruction = some (root op))
    (fresh : (block.body.map root).Nodup) :
    lowerGraph (language := language) mir = .ok {
      project := mir.project
      entry := mir.entry
      signatures := mir.signatures
      functions := [(fn, locals, ⟨entry, #[{block with
        body := block.body.flatMap fun op => [⟨op.origin, .beginLifetime (root op)⟩, op]}]⟩)]
      storage := prepared.storage
      layouts := prepared.layouts
      mutableLocals := mir.mutableLocals
      declarations := mir.declarations} := by
  have dead (p : PlaceId) : entryLifetime ⟨entry, #[block]⟩ block p = some false := by
    simp [entryLifetime, noParams, noSuccessors]
  have placed := placeBody_definitions locals fn block.id (live := entryLifetime ⟨entry, #[block]⟩ block)
    defines fresh fun _ _ => dead _
  unfold lowerGraph
  rw [prep]
  simp only [Except.mapError, bind, Except.bind, single, List.mapM_cons, List.mapM_nil,
    placeFunction, placeGraph, placed, pure, Except.pure]

end UnambiguousPlacement

end Concrete.Memory

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.definitionRoot.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.entryDomain.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.hasAmbiguousJoin.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.lifetimeChange.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.nextEntries.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.walkEntries.eq_1
