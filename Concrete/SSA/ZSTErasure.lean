import Concrete.Interfaces.Formation

/-!
# Zero-sized representation erasure: candidate discovery

Discovery proposes the zero-sized components of an SSA carrier (`ZSTComponent`). The formation
checker `checkZST` (`Interfaces/Formation`) decides their validity, so nothing here is trusted:
a wrong proposal is refused by the checker.

For each function, the seeds are the materialized roots whose layout is empty. A seed's
component is closed under whole-root move links: a move load of a root into a register, and a
store of a register into a root. The component's nominal type is that of its first root. Its
claimed block typestates are propagated from the entry block along successor edges by the same
replay the checker runs. The first claim of a block wins, and the checker compares every later
edge against it.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- The whole-root move link of one operation, between a root and a register. -/
def link : SSAOp lang → Option (PlaceId × Nat)
  | .synthetic _ (.load .move token ⟨root, []⟩) => some (root, token.id)
  | .located _ (.assign ⟨root, []⟩ (.value token)) => some (root, token.id)
  | _ => none

/-- Every whole-root move link of a CFG, in block and body order. -/
def links (graph : SSAGraph lang) : List (PlaceId × Nat) :=
  graph.blocks.toList.flatMap fun block => block.body.filterMap link

/-- One round of closure: add every register linked to a member root, then every candidate root
linked to a member register. -/
def closeStep (candidates : List PlaceId) (links : List (PlaceId × Nat))
    (members : List PlaceId × List Nat) : List PlaceId × List Nat :=
  let values := links.foldl (fun values (root, token) =>
    if members.1.contains root && !values.contains token then values ++ [token] else values) members.2
  let roots := links.foldl (fun roots (root, token) =>
    if values.contains token && candidates.contains root && !roots.contains root then roots ++ [root]
    else roots) members.1
  (roots, values)

/-- Close `members` under `links`, for at most `fuel` rounds. Each round that changes the
members adds one of the finitely many linked roots or registers. -/
def close (candidates : List PlaceId) (links : List (PlaceId × Nat)) :
    Nat → List PlaceId × List Nat → List PlaceId × List Nat
  | 0, members => members
  | fuel + 1, members =>
    let next := closeStep candidates links members
    if next.1.length == members.1.length && next.2.length == members.2.length then members
    else close candidates links fuel next

/-- Propagate claimed block typestates from the worklist `work`, for at most `fuel` blocks. A
block whose replay fails stops the propagation; the checker then refuses the component. -/
def propagate (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (ty : language.operands.Ty) (component : ZSTComponent)
    (graph : SSAGraph lang) :
    Nat → List BlockId → AList BlockId ZSTTypestate → AList BlockId ZSTTypestate
  | 0, _, states => states
  | _, [], states => states
  | fuel + 1, id :: work, states =>
    match AList.lookup states id, graph.blocks.toList.find? (·.id == id) with
    | some state, some block =>
      match zstReplay language env ty component state block.body with
      | none => states
      | some final =>
        let (states, fresh) := (block.ending.successors.map CFGEdge.target).foldl
          (fun (states, fresh) target =>
            match AList.lookup states target with
            | some _ => (states, fresh)
            | none => (states ++ [(target, final)], fresh ++ [target])) (states, [])
        propagate language env ty component graph fuel (work ++ fresh) states
    | _, _ => states

/-- The candidate components of one function. -/
def functionCandidates (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout)) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang) : List ZSTComponent :=
  let candidates := (List.map Prod.fst locals).filter fun root =>
    (ZSTComponent.rootLayout layouts root).any (·.size == 0)
  let moves := links graph
  let groups := candidates.foldl (fun groups seed =>
    if groups.any (·.1.contains seed) then groups
    else groups ++ [close candidates moves (2 * moves.length + 1) ([seed], [])]) []
  groups.filterMap fun (roots, values) => do
    let shape : ZSTComponent := ⟨fn, roots, values, []⟩
    let ty ← shape.typeIn locals
    let initial := ZSTTypestate.initial shape
    some { shape with
      blockStates := propagate language env ty shape graph (graph.blocks.size + 1)
        [graph.entry] [(graph.entry, initial)] }

/-- Every proposed component of every function of `ir`, before the component check. -/
def candidates (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : List ZSTComponent :=
  ir.functions.flatMap fun (fn, locals, graph) =>
    functionCandidates language ir.declarations (AList.lookup ir.layouts fn) fn locals graph

/-- **Candidate discovery**: the proposed components of `ir` that pass the component check. A
root whose uses are not those of a zero-sized token is left in place. The certificate as a whole
is still decided by `checkZST`. -/
def discover (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : List ZSTComponent :=
  (candidates language ir).filter (checkZSTComponent language ir)

end Concrete.SSA.ZSTErasure
