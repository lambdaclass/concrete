import Concrete.Interfaces.Pipeline
import Concrete.Validation.RegisterFormation
import Concrete.Memory.SSARenamingCheck.KeyIndex

/-!
# Zero-sized representation erasure: metered candidate discovery

Discovery proposes the zero-sized components of an SSA carrier (`ZSTComponent`). Nothing here is
trusted: the formation checker `checkZST` (`Interfaces/Formation`) decides every proposal.

Discovery runs in the SSA checker's budgeted monad (`SSARenamingCheck.CheckM`) and is charged
against `profile.maxSSAWork` (`proposal`, `candidates`). Running out of budget gives the empty
proposal, so the pass declines.

For each function:
1. One pass over the blocks records every operation shaped like a component action
   (`shapeAction`), with its block.
2. The seeds are the locals whose layout is empty, read from a key index of the layout table.
3. The whole-root move links between seeds and registers are bucketed by root and by register.
   Each component is the connected component of a seed, found by a breadth-first search that
   marks each root and register once.
4. The recorded actions are bucketed by component and then by block. Each component's claimed
   block typestates are propagated from the entry block along successor edges. The typestate is
   held in key tries, and each claim is materialized once in the checker's representation.

**Work.** Every visited block, operation, local, link, action and edge costs one tick. Each
index or trie operation additionally costs one tick per key bit (`DistinctKey.pathM`, one
visited trie node per bit). Steps 1–3 and the action bucketing are therefore linear in the
carrier's size times the key width: `O(n log n)` for `n` operations, locals and links with
identifiers below `n`. Step 4 visits each claimed block of each component once, and every
claim materializes the component's roots and registers. Its work is linear in the size of the
certificate it emits, times the key width. The certificate format holds one typestate per
component and claimed block, so no discovery emitting it can do less.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.SSARenamingCheck

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-! ## Key tries with an update -/

/-- The value at `path` in `trie`. -/
def trieGet {α : Type} : KeyTrie α → List Bool → Option α
  | .empty, _ => none
  | .node value _ _, [] => value
  | .node _ zero one, bit :: rest => trieGet (if bit then one else zero) rest

/-- Read the value at `path`, one tick per visited node. -/
def trieRead {α : Type} (site : Occurrence) :
    (trie : KeyTrie α) → (path : List Bool) → CheckM { found // found = trieGet trie path }
  | .empty, path => do
    tick site
    return ⟨none, by cases path <;> rfl⟩
  | .node value _ _, [] => do
    tick site
    return ⟨value, rfl⟩
  | .node _ zero one, bit :: rest => do
    tick site
    let found ← trieRead site (if bit then one else zero) rest
    return ⟨found.val, found.property⟩

/-- Replace the value at `path`, one tick per visited node. -/
def trieWrite {α : Type} (site : Occurrence) (value : α) :
    KeyTrie α → List Bool → CheckM (KeyTrie α)
  | .empty, [] => do
    tick site
    return .node (some value) .empty .empty
  | .node _ zero one, [] => do
    tick site
    return .node (some value) zero one
  | .empty, bit :: rest => do
    tick site
    let next ← trieWrite site value .empty rest
    return if bit then .node none .empty next else .node none next .empty
  | .node old zero one, bit :: rest => do
    tick site
    if bit then
      let next ← trieWrite site value one rest
      return .node old zero next
    else
      let next ← trieWrite site value zero rest
      return .node old next one

/-! ## Operation shapes -/

/-- The root of a whole-root place. -/
def wholeRoot {Ty : Type} {ty : Ty} (place : Place Ty ty) : Option PlaceId :=
  match place.path with
  | [] => some place.root
  | _ :: _ => none

/-- Whether a list has no rows, by its outer constructor. -/
def noRows {α : Type} : List α → Bool
  | [] => true
  | _ :: _ => false

/-- Whether an operand list has no operands, by its outer constructor. -/
def noArgs {Ty : Type} {Read : Ty → Type} {types : List Ty} : Args Read types → Bool
  | .nil => true
  | .cons .. => false

/-- The component action `op` would be, judged by its shape alone: constructor tags and the
emptiness of its field paths, operands, checks, addresses and bindings. The checker
(`zstAction`) also requires membership, the nominal type and a recognized constructor. -/
def shapeAction : SSAOp lang → Option ZSTAction
  | .located _ (.beginLifetime root) => some (.begin root)
  | .located _ (.endLifetime root) => some (.finish root)
  | .located _ (.op (.place place) _ args checks addresses) =>
    if noArgs args && noRows checks && noRows addresses then (wholeRoot place).map .construct
    else none
  | .synthetic _ (.load .move token place) => (wholeRoot place).map (.load token.id)
  | .located _ (.assign place (.value token)) => (wholeRoot place).map (.store · token.id)
  | .located _ (.destructure (.materialized place) bindings) =>
    if noRows bindings then (wholeRoot place).map .destructRoot else none
  | .located _ (.destructure (.register token) bindings) =>
    if noRows bindings then some (.destructToken token.id) else none
  | _ => none

/-- The whole-root move link of an action, between a root and a register. -/
def actionLink : ZSTAction → Option (PlaceId × Nat)
  | .load token root | .store root token => some (root, token)
  | _ => none

/-- The member an action is filed under: its root, or the register of a register destructure. -/
def actionMember : ZSTAction → Sum PlaceId Nat
  | .begin root | .finish root | .construct root | .destructRoot root
  | .load _ root | .store root _ => .inl root
  | .destructToken token => .inr token

/-! ## One function -/

/-- Record the shaped actions of `ops`, newest first, after `acc`. -/
def scanOps (site : Occurrence) (block : BlockId) :
    List (SSAOp lang) → List (BlockId × ZSTAction) → CheckM (List (BlockId × ZSTAction))
  | [], acc => pure acc
  | op :: rest, acc => do
    tick site
    match shapeAction op with
    | some action => scanOps site block rest ((block, action) :: acc)
    | none => scanOps site block rest acc

/-- Record the shaped actions of every block, newest first, after `acc`. -/
def scanBlocks (site : Occurrence) :
    List (Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool))) →
    List (BlockId × ZSTAction) → CheckM (List (BlockId × ZSTAction))
  | [], acc => pure acc
  | block :: rest, acc => do
    tick site
    let acc ← scanOps site block.id block.body acc
    scanBlocks site rest acc

/-- The locals of `locals` whose layout in `layouts` is empty, newest first, after `acc`. -/
def seedRoots {Ty : Type} (site : Occurrence) {layouts : AList PlaceId Layout}
    (index : KeyIndex layouts) : LocalTypes Ty → List PlaceId → CheckM (List PlaceId)
  | [], acc => pure acc
  | (root, _) :: rest, acc => do
    tick site
    let layout ← index.find site root
    match layout.val with
    | some found =>
      if Nat.ble found.size 0 then seedRoots site index rest (root :: acc)
      else seedRoots site index rest acc
    | none => seedRoots site index rest acc

/-- The move links of `actions` whose root is a seed, newest first, after `acc`. -/
def seedLinks (site : Occurrence) {seeds : List PlaceId} (seeded : KeySet seeds) :
    List (BlockId × ZSTAction) → List (PlaceId × Nat) → CheckM (List (PlaceId × Nat))
  | [], acc => pure acc
  | (_, action) :: rest, acc => do
    tick site
    match actionLink action with
    | some (root, token) =>
      let member ← seeded.contains site root
      if member.val then seedLinks site seeded rest ((root, token) :: acc)
      else seedLinks site seeded rest acc
    | none => seedLinks site seeded rest acc

/-- The state of the component search of one function. Roots and registers are marked when
they are first reached; `roots` and `values` hold the current component, newest first. -/
structure Search where
  seenRoots : (rows : List PlaceId) × KeySet rows
  seenTokens : (rows : List Nat) × KeySet rows
  roots : List PlaceId
  values : List Nat
  pending : List PlaceId

/-- Mark the unmarked roots among `found`, adding them to the component and the frontier. -/
def reachRoots (site : Occurrence) : List PlaceId → Search → CheckM Search
  | [], search => pure search
  | root :: rest, search => do
    tick site
    let seen ← search.seenRoots.2.contains site root
    if seen.val then reachRoots site rest search
    else
      let marked ← search.seenRoots.2.insert site root
      reachRoots site rest { search with
        seenRoots := ⟨_, marked⟩, roots := root :: search.roots,
        pending := root :: search.pending }

/-- Mark the unmarked registers among `found`, adding them to the component, and reach every
seed linked to each. -/
def reachTokens (site : Occurrence) {links : List (Nat × PlaceId)}
    (byToken : KeyBuckets links) : List Nat → Search → CheckM Search
  | [], search => pure search
  | token :: rest, search => do
    tick site
    let seen ← search.seenTokens.2.contains site token
    if seen.val then reachTokens site byToken rest search
    else
      let marked ← search.seenTokens.2.insert site token
      let linked ← byToken.find site token
      let search ← reachRoots site linked.val { search with
        seenTokens := ⟨_, marked⟩, values := token :: search.values }
      reachTokens site byToken rest search

/-- Expand the frontier for at most `fuel` roots. Each root enters the frontier once, when it is
marked, so the number of seeds bounds the expansions. -/
def expand (site : Occurrence) {links : List (PlaceId × Nat)} {swapped : List (Nat × PlaceId)}
    (byRoot : KeyBuckets links) (byToken : KeyBuckets swapped) : Nat → Search → CheckM Search
  | 0, search => pure search
  | fuel + 1, search =>
    match search.pending with
    | [] => pure search
    | root :: rest => do
      tick site
      let linked ← byRoot.find site root
      let search ← reachTokens site byToken linked.val { search with pending := rest }
      expand site byRoot byToken fuel search

/-- The components of the seeds `seeds`, in seed order, newest first, after `acc`. Each
component lists its seed first, then its roots and registers in the order they were reached. -/
def components (site : Occurrence) {links : List (PlaceId × Nat)}
    {swapped : List (Nat × PlaceId)} (byRoot : KeyBuckets links) (byToken : KeyBuckets swapped)
    (fuel : Nat) : List PlaceId → Search → List (List PlaceId × List Nat) →
      CheckM (List (List PlaceId × List Nat))
  | [], _, acc => pure acc
  | seed :: rest, search, acc => do
    tick site
    let seen ← search.seenRoots.2.contains site seed
    if seen.val then components site byRoot byToken fuel rest search acc
    else
      let marked ← search.seenRoots.2.insert site seed
      let search ← expand site byRoot byToken fuel
        { search with seenRoots := ⟨_, marked⟩, roots := [seed], values := [], pending := [seed] }
      let roots ← reverseRows site search.roots
      let values ← reverseRows site search.values
      components site byRoot byToken fuel rest search ((roots.val, values.val) :: acc)

/-- File each root and register of `groups` under its component number, starting at `next`. -/
def memberRows (site : Occurrence) :
    Nat → List (List PlaceId × List Nat) → AList PlaceId Nat × AList Nat Nat →
      CheckM (AList PlaceId Nat × AList Nat Nat)
  | _, [], acc => pure acc
  | next, (roots, values) :: rest, (rootRows, tokenRows) => do
    tick site
    let keyedRoots ← mapRows site (·, next) roots
    let keyedValues ← mapRows site (·, next) values
    let rootRows ← prependReversed site keyedRoots.val rootRows
    let tokenRows ← prependReversed site keyedValues.val tokenRows
    memberRows site (next + 1) rest (rootRows.val, tokenRows.val)

/-- File each action under the number of the component of its member, newest first. -/
def fileActions (site : Occurrence) {rootRows : AList PlaceId Nat} {tokenRows : AList Nat Nat}
    (rootOf : KeyIndex rootRows) (tokenOf : KeyIndex tokenRows) :
    List (BlockId × ZSTAction) → List (Nat × BlockId × ZSTAction) →
      CheckM (List (Nat × BlockId × ZSTAction))
  | [], acc => pure acc
  | (block, action) :: rest, acc => do
    tick site
    let owner ← match actionMember action with
      | .inl root => do
        let found ← rootOf.find site root
        pure found.val
      | .inr token => do
        let found ← tokenOf.find site token
        pure found.val
    match owner with
    | some index => fileActions site rootOf tokenOf rest ((index, block, action) :: acc)
    | none => fileActions site rootOf tokenOf rest acc

/-! ## Typestate propagation -/

/-- A component typestate during propagation, held in key tries. -/
structure TrieState where
  roots : KeyTrie ZSTRootState
  tokens : KeyTrie ZSTTokenState

def rootSame : ZSTRootState → ZSTRootState → Bool
  | .dead, .dead | .uninitialized, .uninitialized | .initialized, .initialized => true
  | _, _ => false

def tokenSame : ZSTTokenState → ZSTTokenState → Bool
  | .unset, .unset | .held, .held | .spent, .spent => true
  | _, _ => false

/-- Move `root` from `pre` to `post`; an unrecorded root is dead. -/
def TrieState.moveRoot (site : Occurrence) (state : TrieState) (root : PlaceId)
    (pre post : ZSTRootState) : CheckM (Option TrieState) := do
  let path ← DistinctKey.pathM site root
  let current ← trieRead site state.roots path.val
  if rootSame (current.val.getD .dead) pre then
    let roots ← trieWrite site post state.roots path.val
    return some { state with roots }
  else return none

/-- Move `token` from `pre` to `post`; an unrecorded register is unset. -/
def TrieState.moveToken (site : Occurrence) (state : TrieState) (token : Nat)
    (pre post : ZSTTokenState) : CheckM (Option TrieState) := do
  let path ← DistinctKey.pathM site token
  let current ← trieRead site state.tokens path.val
  if tokenSame (current.val.getD .unset) pre then
    let tokens ← trieWrite site post state.tokens path.val
    return some { state with tokens }
  else return none

/-- The typestate after one action, as `ZSTTypestate.apply` computes it. -/
def TrieState.apply (site : Occurrence) (state : TrieState) :
    ZSTAction → CheckM (Option TrieState)
  | .begin root => state.moveRoot site root .dead .uninitialized
  | .finish root => state.moveRoot site root .uninitialized .dead
  | .construct root => state.moveRoot site root .uninitialized .initialized
  | .load token root => do
    match ← state.moveRoot site root .initialized .uninitialized with
    | none => return none
    | some state => state.moveToken site token .unset .held
  | .store root token => do
    match ← state.moveToken site token .held .spent with
    | none => return none
    | some state => state.moveRoot site root .uninitialized .initialized
  | .destructRoot root => state.moveRoot site root .initialized .uninitialized
  | .destructToken token => state.moveToken site token .held .spent

/-- Replay the actions of one block in order. -/
def replayActions (site : Occurrence) :
    List ZSTAction → TrieState → CheckM (Option TrieState)
  | [], state => pure (some state)
  | action :: rest, state => do
    tick site
    match ← state.apply site action with
    | none => return none
    | some state => replayActions site rest state

/-- The states of `roots`, newest first, after `acc`. -/
def rootStates (site : Occurrence) (state : KeyTrie ZSTRootState) :
    List PlaceId → AList PlaceId ZSTRootState → CheckM (AList PlaceId ZSTRootState)
  | [], acc => pure acc
  | root :: rest, acc => do
    tick site
    let path ← DistinctKey.pathM site root
    let current ← trieRead site state path.val
    rootStates site state rest ((root, current.val.getD .dead) :: acc)

/-- The states of `tokens`, newest first, after `acc`. -/
def tokenStates (site : Occurrence) (state : KeyTrie ZSTTokenState) :
    List Nat → AList Nat ZSTTokenState → CheckM (AList Nat ZSTTokenState)
  | [], acc => pure acc
  | token :: rest, acc => do
    tick site
    let path ← DistinctKey.pathM site token
    let current ← trieRead site state path.val
    tokenStates site state rest ((token, current.val.getD .unset) :: acc)

/-- The checker's representation of `state` for a component with roots `roots` and registers
`values`, in their order. -/
def TrieState.materialize (site : Occurrence) (roots : List PlaceId) (values : List Nat)
    (state : TrieState) : CheckM ZSTTypestate := do
  let rootRows ← rootStates site state.roots roots []
  let tokenRows ← tokenStates site state.tokens values []
  let rootRows ← reverseRows site rootRows
  let tokenRows ← reverseRows site tokenRows
  return ⟨rootRows.val, tokenRows.val⟩

/-- The claims of one component under construction: the claimed blocks, the claims newest
first, and the frontier of claimed blocks still to replay. -/
structure Claims where
  claimed : (rows : List BlockId) × KeySet rows
  states : AList BlockId ZSTTypestate
  pending : List (BlockId × TrieState)

/-- Claim each unclaimed target with `state`. -/
def claimTargets (site : Occurrence) (roots : List PlaceId) (values : List Nat)
    (state : TrieState) : List BlockId → Claims → CheckM Claims
  | [], claims => pure claims
  | target :: rest, claims => do
    tick site
    let seen ← claims.claimed.2.contains site target
    if seen.val then claimTargets site roots values state rest claims
    else
      let marked ← claims.claimed.2.insert site target
      let claim ← state.materialize site roots values
      claimTargets site roots values state rest
        { claimed := ⟨_, marked⟩, states := (target, claim) :: claims.states,
          pending := (target, state) :: claims.pending }

/-- Replay claimed blocks from the frontier, for at most `fuel` blocks. Each block enters the
frontier once, when it is claimed, so the number of blocks bounds the replays. A failed replay
stops the propagation, and the checker then refuses the component. -/
def claimFrom (site : Occurrence) (roots : List PlaceId) (values : List Nat)
    {graph : SSAGraph lang} (blocks : BlockIndex graph.blocks)
    {acts : List (BlockId × ZSTAction)} (byBlock : KeyBuckets acts) :
    Nat → Claims → CheckM Claims
  | 0, claims => pure claims
  | fuel + 1, claims =>
    match claims.pending with
    | [] => pure claims
    | (id, state) :: rest => do
      tick site
      let block ← blocks.find site id
      match block.val with
      | none => return claims
      | some block =>
        let actions ← byBlock.find site id
        match ← replayActions site actions.val state with
        | none => return claims
        | some final =>
          let targets ← mapRows site CFGEdge.target block.ending.successors
          let claims ← claimTargets site roots values final targets.val
            { claims with pending := rest }
          claimFrom site roots values blocks byBlock fuel claims

/-- The components of one function with their claimed typestates, newest first, after `acc`. -/
def claimComponents (site : Occurrence) (fn : FnId) {graph : SSAGraph lang}
    (blocks : BlockIndex graph.blocks) {filed : List (Nat × BlockId × ZSTAction)}
    (byComponent : KeyBuckets filed) (fuel : Nat) :
    Nat → List (List PlaceId × List Nat) → List ZSTComponent → CheckM (List ZSTComponent)
  | _, [], acc => pure acc
  | index, (roots, values) :: rest, acc => do
    tick site
    let acts ← byComponent.find site index
    let byBlock ← KeyBuckets.build site acts.val
    let start : TrieState := ⟨.empty, .empty⟩
    let entry ← start.materialize site roots values
    let claimed ← KeySet.empty.insert site graph.entry
    let claims ← claimFrom site roots values blocks byBlock fuel
      ⟨⟨_, claimed⟩, [(graph.entry, entry)], [(graph.entry, start)]⟩
    let states ← reverseRows site claims.states
    claimComponents site fn blocks byComponent fuel (index + 1) rest
      (⟨fn, roots, values, states.val⟩ :: acc)

/-- The proposed components of one function, in seed order. -/
def functionProposal (site : Occurrence) (fn : FnId) (layouts : Option (AList PlaceId Layout))
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang) :
    CheckM (List ZSTComponent) := do
  let blockRows ← meteredArrayRows site graph.blocks
  let actions ← scanBlocks (language := language) site blockRows.val []
  let actions ← reverseRows site actions
  let seeds ← match layouts with
    | none => pure []
    | some table => do
      let index ← KeyIndex.build site table
      let seeds ← seedRoots site index locals []
      let seeds ← reverseRows site seeds
      pure seeds.val
  let seeded ← KeySet.build site seeds
  let links ← seedLinks site seeded actions.val []
  let swapped ← mapRows site (fun (root, token) => (token, root)) links
  let byRoot ← KeyBuckets.build site links
  let byToken ← KeyBuckets.build site swapped.val
  let seedCount ← meteredLength site seeds
  let groups ← components site byRoot byToken (seedCount.val + 1) seeds
    ⟨⟨_, KeySet.empty⟩, ⟨_, KeySet.empty⟩, [], [], []⟩ []
  let groups ← reverseRows site groups
  let (rootRows, tokenRows) ← memberRows site 0 groups.val ([], [])
  let rootOf ← KeyIndex.build site rootRows
  let tokenOf ← KeyIndex.build site tokenRows
  let filed ← fileActions site rootOf tokenOf actions.val []
  let filed ← reverseRows site filed
  let byComponent ← KeyBuckets.build site filed.val
  let blocks ← BlockIndex.build site graph.blocks
  let blockCount ← meteredLength site blockRows.val
  let proposed ← claimComponents site fn blocks byComponent (blockCount.val + 1) 0
    groups.val []
  let proposed ← reverseRows site proposed
  return proposed.val

/-- The proposals of the functions `functions`, newest first, after `acc`. -/
def functionsProposal (site : Occurrence) {table : AList FnId (AList PlaceId Layout)}
    (layouts : KeyIndex table) :
    AList FnId (LocalTypes language.operands.Ty × SSAGraph lang) → List ZSTComponent →
      CheckM (List ZSTComponent)
  | [], acc => pure acc
  | (fn, locals, graph) :: rest, acc => do
    tick site
    let found ← layouts.find site fn
    let proposed ← functionProposal (language := language) ⟨fn, graph.entry, .boundary 0⟩ fn
      found.val locals graph
    let acc ← prependReversed site proposed acc
    functionsProposal site layouts rest acc.val

/-- **Metered discovery**: every proposed component of every function of `ir`, in function
and seed order. -/
def proposal (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : CheckM (List ZSTComponent) := do
  let site : Occurrence := ⟨ir.entry, ⟨0⟩, .boundary 0⟩
  let layouts ← KeyIndex.build site ir.layouts
  let proposed ← functionsProposal (language := language) site layouts ir.functions []
  let proposed ← reverseRows site proposed
  return proposed.val

/-- The proposal of `ir` within `profile.maxSSAWork`, or none when the budget runs out. -/
def candidates (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : List ZSTComponent :=
  match (proposal language ir).run profile.maxSSAWork with
  | .ok (proposed, _) => proposed
  | .error _ => []

end Concrete.SSA.ZSTErasure
