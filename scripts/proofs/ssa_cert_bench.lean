import Lean
import Concrete.Memory.ReferenceSSAValidation
import Concrete.Memory.Lowering
import Concrete.Validation.Trie

/-! A closed scalar fragment for the timing spike. Projection rejects instructions outside
this fragment. The checker consumes the actual projected target stream, including edge blocks,
overflow traps and continuations, and uses only the entry plans as its witness. -/

namespace Concrete.Validation.Spike

open Lean ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces
open Concrete.Memory.ReferenceSSA Concrete.Memory.ReferenceSSA.Register

private abbrev L := EarlyLowering slice0
private abbrev ty := EarlyTy.scalar (.int .u8)

inductive Value where
  | reg (id : Nat)
  | lit (bytes : List Nat)
  deriving BEq, ToExpr

inductive Operand where
  | virtual (root : Nat)
  | physical (root : Nat)
  | lit (bytes : List Nat)
  deriving ToExpr

inductive Destination where
  | virtual (root : Nat)
  | physical (root : Nat)
  deriving ToExpr

abbrev Site := List Nat

inductive SourceOp where
  | lifetime (origin root : Nat) (begin physical : Bool)
  | write (origin : Nat) (dest : Destination) (src : Operand)
  | checked (origin dest flag : Nat) (left right : Operand)
  | add (origin : Nat) (dest : Destination) (left right : Operand)
  deriving ToExpr

inductive TargetOp where
  | lifetime (origin root : Nat) (begin : Bool)
  | load (site : Site) (root reg : Nat)
  | write (origin root : Nat) (src : Value)
  | add (origin dst flag : Nat) (left right : Value)
  deriving ToExpr

structure Edge where
  target : Nat
  args : List Value
  deriving ToExpr

inductive SourceTerm where
  | jump (target : Nat)
  | branch (test : Operand) (yes no : Nat)
  | ret (value : Operand)
  deriving ToExpr

inductive TargetTerm where
  | jump (edge : Edge)
  | branch (test : Value) (yes no : Edge)
  | ret (value : Value)
  | trap (origin : Nat)
  deriving ToExpr

structure SourceBlock where
  id : Nat
  body : List SourceOp
  ending : SourceTerm
  deriving ToExpr

structure TargetBlock where
  id : Nat
  params : List Nat
  body : List TargetOp
  ending : TargetTerm
  boundaries : List Nat
  deriving ToExpr

structure Entry where
  head : Nat
  slots : List (Nat × Nat)
  deriving ToExpr

structure Payload where
  source : List SourceBlock
  target : List TargetBlock
  entries : List (Nat × Entry)
  roots : List Nat
  entry : Nat
  prologue : Nat
  deriving ToExpr

structure EnvOps (α : Type) where
  empty : α
  lookup : α → Nat → Option Value
  set : α → Nat → Option Value → α

def assocOps : EnvOps (List (Nat × Option Value)) :=
  ⟨[], fun env root => (Trie.assocLookup root env).join,
    fun env root value => (root, value) :: env⟩

def trieOps : EnvOps (Trie (Option Value)) :=
  ⟨.empty, fun env root => (env.lookup root).join, Trie.insert⟩

private def install {α : Type} (ops : EnvOps α) (slots : List (Nat × Nat)) : α :=
  slots.foldl (fun env (root, reg) => ops.set env root (some (.reg reg))) ops.empty

private def read {α : Type} (ops : EnvOps α) (env : α) (site : Site)
    (operand : Operand) (body : List TargetOp) : Option (Value × List TargetOp) :=
  match operand, body with
  | .virtual root, _ => (ops.lookup env root).map (·, body)
  | .lit bytes, _ => some (.lit bytes, body)
  | .physical root, .load actual stored reg :: rest =>
    if actual == site && stored == root then some (.reg reg, rest) else none
  | .physical _, _ => none

private def write {α : Type} (ops : EnvOps α) (env : α) (origin : Nat) (dest : Destination)
    (value : Value) (body : List TargetOp) : Option (α × List TargetOp × List Nat) :=
  match dest, body with
  | .virtual root, _ => some (ops.set env root (some value), body, [origin])
  | .physical root, .write actual stored rhs :: rest =>
    if actual == origin && stored == root && value == rhs then some (env, rest, []) else none
  | .physical _, _ => none

private def bindings {α : Type} (ops : EnvOps α) (env : α) (roots regs : List Nat)
    (args : List Value) : Bool :=
  match roots, regs, args with
  | [], [], [] => true
  | root :: roots, _ :: regs, arg :: args =>
    ops.lookup env root == some arg && bindings ops env roots regs args
  | _, _, _ => false

/-- The first edge carries predecessor values into the glue block. The second forwards
its local parameters to the shared entry slots of the Memory successor. -/
private def checkEdge {α : Type} (ops : EnvOps α) (entries : Trie Entry) (env : α)
    (dest : Nat) (edge : Edge) (blocks : List TargetBlock) : Option (List TargetBlock) := do
  let target ← entries.lookup dest
  let block :: rest := blocks | none
  let .jump final := block.ending | none
  if edge.target == block.id && final.target == target.head &&
      block.body.isEmpty && block.boundaries.isEmpty &&
      bindings ops env (target.slots.map Prod.fst) block.params edge.args &&
      final.args == block.params.map Value.reg then
    some rest
  else none

private def checkTerm {α : Type} (ops : EnvOps α) (entries : Trie Entry) (env : α)
    (source : Nat) (term : SourceTerm) (body : List TargetOp) (ending : TargetTerm)
    (boundaries : List Nat) (blocks : List TargetBlock) : Option (List TargetBlock) := do
  if !boundaries.isEmpty then none else
    match term, ending with
    | .jump dest, .jump edge =>
      if body.isEmpty then checkEdge ops entries env dest edge blocks else none
    | .branch test yes no, .branch actual y n => do
      let (value, []) ← read ops env [1, source] test body | none
      if value != actual then none else
        let rest ← checkEdge ops entries env yes y blocks
        checkEdge ops entries env no n rest
    | .ret operand, .ret actual => do
      let (value, []) ← read ops env [2, source] operand body | none
      if value == actual then some blocks else none
    | _, _ => none

private def checkBody {α : Type} (ops : EnvOps α) (entries : Trie Entry) (roots : List Nat)
    (source : Nat) (term : SourceTerm) :
    List SourceOp → Nat → α → List TargetOp → TargetTerm → List Nat →
      List TargetBlock → Option (List TargetBlock)
  | [], _, env, body, ending, boundaries, blocks =>
    checkTerm ops entries env source term body ending boundaries blocks
  | op :: tail, index, env, body, ending, boundaries, blocks => do
    let site := fun operand => [0, source, index, operand]
    match op with
    | .lifetime origin root begin physical =>
      let updated := if begin then env else ops.set env root none
      if physical then
        let .lifetime actual stored opening :: rest := body | none
        if actual != origin || stored != root || opening != begin then none else
          checkBody ops entries roots source term tail (index + 1) updated rest ending boundaries blocks
      else
        let actual :: remaining := boundaries | none
        if actual != origin then none else
          checkBody ops entries roots source term tail (index + 1) updated body ending remaining blocks
    | .write origin dest operand =>
      let (value, body) ← read ops env (site 0) operand body
      let (updated, body, dropped) ← write ops env origin dest value body
      if boundaries.take dropped.length != dropped then none else
        checkBody ops entries roots source term tail (index + 1) updated body ending
          (boundaries.drop dropped.length) blocks
    | .checked origin dest flagRoot left right =>
      let (lhs, body) ← read ops env (site 0) left body
      let (rhs, .add actual dst flag leftRead rightRead :: body) ←
        read ops env (site 1) right body | none
      if origin != actual || lhs != leftRead || rhs != rightRead || dst == flag then none else
        let updated := ops.set (ops.set env dest (some (.reg dst))) flagRoot (some (.reg flag))
        checkBody ops entries roots source term tail (index + 1) updated body ending boundaries blocks
    | .add origin dest left right =>
      let (lhs, body) ← read ops env (site 0) left body
      let (rhs, [.add actual dst flag leftRead rightRead]) ← read ops env (site 1) right body | none
      let .branch (.reg test) yes no := ending | none
      let trap :: cont :: rest := blocks | none
      let .trap trapOrigin := trap.ending | none
      let wrapped :: params := cont.params | none
      let arg :: args := no.args | none
      if !(origin == actual && origin == trapOrigin && lhs == leftRead && rhs == rightRead &&
          dst != flag && test == flag && arg == .reg dst && yes.target == trap.id &&
          yes.args.isEmpty && trap.body.isEmpty && trap.params.isEmpty && trap.boundaries.isEmpty &&
          no.target == cont.id && cont.id != trap.id && boundaries.isEmpty) then none else
        let carried := roots.filter fun root =>
          (match dest with | .virtual dst => root != dst | .physical _ => true) &&
            (ops.lookup env root).isSome
        if !bindings ops env carried params args then none else
          let updated := install ops (carried.zip params)
          match dest with
          | .virtual root =>
            checkBody ops entries roots source term tail (index + 1)
              (ops.set updated root (some (.reg wrapped))) cont.body cont.ending cont.boundaries rest
          | .physical _ =>
            let (_, body, _) ← write ops updated origin dest (.reg wrapped) cont.body
            checkBody ops entries roots source term tail (index + 1) updated body cont.ending
              cont.boundaries rest

private def checkBlocks {α : Type} (ops : EnvOps α) (entries : Trie Entry) (roots : List Nat) :
    List SourceBlock → List TargetBlock → Bool
  | [], blocks => blocks.isEmpty
  | source :: tail, blocks =>
    (do
      let entry ← entries.lookup source.id
      let block :: rest := blocks | none
      if entry.head != block.id || entry.slots.map Prod.snd != block.params then none else
        checkBody ops entries roots source.id source.ending source.body 0
          (install ops entry.slots) block.body block.ending block.boundaries rest).elim false
        (checkBlocks ops entries roots tail)

def check {α : Type} (ops : EnvOps α) (p : Payload) : Bool :=
  let entries := Trie.ofAssoc p.entries
  match p.target, entries.lookup p.entry with
  | prologue :: blocks, some entry =>
    match prologue.ending with
    | .jump edge =>
      prologue.id == p.prologue && edge.target == entry.head && edge.args.isEmpty &&
      entry.slots.isEmpty && prologue.params.isEmpty && prologue.body.isEmpty &&
      prologue.boundaries.isEmpty && checkBlocks ops entries p.roots p.source blocks
    | _ => false
  | _, _ => false

def checkAssoc (program : List Payload) : Bool := program.all (check assocOps)
def checkTrie (program : List Payload) : Bool := program.all (check trieOps)

/-- Change exactly one stored overflow trap's origin. Other occurrences sharing its
origin and the entire witness stay intact. -/
def changeTrapOrigin (payload : Payload) : Option Payload := do
  let rec change : List TargetBlock → Option (List TargetBlock)
    | [] => none
    | block :: tail =>
      match block.ending with
      | .trap 0 => some ({block with ending := .trap 1} :: tail)
      | _ => (change tail).map (block :: ·)
  return {payload with target := ← change payload.target}

private def typeCode (t : EarlyTy) : Option Nat :=
  if t == ty then some 0 else if t == .scalar .bool then some 1 else none

private def projectValue {t : EarlyTy} (value : SSARead EarlyTy L.literal t) : Option Value := do
  let _ ← typeCode t
  match value with
  | .value reg => some (.reg reg.id)
  | .literal lit => some (.lit (lit.encoding.map UInt8.toNat))

private def projectRead {t : EarlyTy} (value : MemoryRead EarlyTy L.literal t) : Option Operand := do
  let _ ← typeCode t
  match value with
  | .literal lit => some (.lit (lit.encoding.map UInt8.toNat))
  | .move _ => none
  | .copy place =>
    if !place.logical.path.isEmpty then none else
      some (if place.storage == .virtual then .virtual place.logical.root.id
        else .physical place.logical.root.id)

private def projectDest (place : MemoryPlace EarlyTy ty) : Option Destination :=
  if !place.logical.path.isEmpty then none else
    some (if place.storage == .virtual then .virtual place.logical.root.id
      else .physical place.logical.root.id)

private def sourceOp (originCode : Origin → Option Nat) (classes : AList PlaceId StorageClass)
    (op : LocatedOp (MemoryInst L)) : Option SourceOp := do
  let origin ← originCode op.origin
  match op.instruction with
  | .op (opcode := .arithmetic (.plain .add)) (types := [.scalar (.int .u8), .scalar (.int .u8)])
      (ty := .scalar (.int .u8)) dst _ (.cons lhs (.cons rhs .nil)) [check] [] =>
    if check.disposition == .residual && check.trap == .overflow then
      return .add origin (← projectDest dst) (← projectRead lhs) (← projectRead rhs)
    else none
  | .addWithOverflow .u8 dst flag lhs rhs =>
    if dst.storage == .virtual && flag.storage == .virtual &&
        dst.logical.path.isEmpty && flag.logical.path.isEmpty then
      return .checked origin dst.logical.root.id flag.logical.root.id
        (← projectRead lhs) (← projectRead rhs)
    else none
  | .beginLifetime root | .endLifetime root =>
    let cls ← AList.lookup classes root
    let begin := match op.instruction with | .beginLifetime _ => true | _ => false
    return .lifetime origin root.id begin (cls == .materialized)
  | .bind (ty := .scalar (.int .u8)) dst src | .assign (ty := .scalar (.int .u8)) dst src =>
    return .write origin (← projectDest dst) (← projectRead src)
  | _ => none

private def sourceTerm (term : MemoryTerm L) : Option SourceTerm :=
  match term with
  | .ret (some ⟨t, value⟩) => if t == ty then (projectRead value).map .ret else none
  | .jump edge => if edge.arguments.isEmpty then some (.jump edge.target.id) else none
  | .branch test yes no =>
    if yes.arguments.isEmpty && no.arguments.isEmpty then
      (projectRead test).map fun value => .branch value yes.target.id no.target.id
    else none
  | _ => none

private def targetOp (originCode : Origin → Option Nat) (fn : FnId) (op : SSAOp L) :
    Option TargetOp := do
  match op with
  | .located origin inst =>
    let origin ← originCode origin
    match inst with
    | .beginLifetime root => return .lifetime origin root.id true
    | .endLifetime root => return .lifetime origin root.id false
    | .assign (ty := .scalar (.int .u8)) place read =>
      if !place.path.isEmpty then none else return .write origin place.root.id (← projectValue read)
    | .addWithOverflow .u8 (.reg dst) (.reg flag) lhs rhs =>
      return .add origin dst.id flag.id (← projectValue lhs) (← projectValue rhs)
    | _ => none
  | .synthetic site (.load .copy (ty := .scalar (.int .u8)) reg place) =>
    if !place.path.isEmpty then none else
      let key ← match site with
        | .instOperand f source inst arg => if f == fn then some [0, source.id, inst, arg] else none
        | .branchCond f source => if f == fn then some [1, source.id] else none
        | .returnVal f source => if f == fn then some [2, source.id] else none
        | _ => none
      return .load key place.root.id reg.id
  | _ => none

private def targetEdge (edge : CFGEdge (TypedRead slice0)) : Option Edge := do
  return ⟨edge.target.id, ← edge.arguments.mapM fun ⟨t, r⟩ =>
    if t == ty then projectValue r else none⟩

private def targetTerm (originCode : Origin → Option Nat) (term : EarlySSATerm slice0) :
    Option TargetTerm := do
  match term with
  | .jump edge => return .jump (← targetEdge edge)
  | .branch test yes no =>
    return .branch (← projectValue test) (← targetEdge yes) (← targetEdge no)
  | .ret (some ⟨t, value⟩) => if t == ty then (projectValue value).map .ret else none
  | .trap .overflow origin => return .trap (← originCode origin)
  | _ => none

private def projectFunction (originCode : Origin → Option Nat) (fn : FnId)
    (classes : AList PlaceId StorageClass) (graph : EarlyMemGraph slice0)
    (lowered : EarlySSAGraph slice0) : Option Payload := do
  let source ← graph.blocks.toList.mapM fun block => do
    if !block.params.isEmpty || !block.boundaryOrigins.isEmpty then none else
      return ⟨block.id.id, ← block.body.mapM (sourceOp originCode classes), ← sourceTerm block.ending⟩
  let target ← lowered.blocks.toList.mapM fun block => do
    let params ← block.params.mapM fun ⟨t, r⟩ => if t == ty then some r.id else none
    return ⟨block.id.id, params, ← block.body.mapM (targetOp originCode fn),
      ← targetTerm originCode block.ending, ← block.boundaryOrigins.mapM originCode⟩
  -- The plans are the same producer plans consumed by lowerFunction. The stored
  -- head/parameter correspondence is supplied by buildSSA_stored_head.
  let entries ← (computeBlockPlans graph).1.mapM fun plan => do
    let slots ← (plan.virtSlots.zip plan.params).mapM fun ((root, t), ⟨u, reg⟩) =>
      if t == ty && u == ty then some (root.id, reg.id) else none
    return (plan.blockId.id, ⟨plan.blockId.id, slots⟩)
  return ⟨source, target, entries, List.map (·.1.id) classes, graph.entry.id, lowered.entry.id⟩

private abbrev benchProfile : Profile := ⟨.lcb, .x86_64Linux, 0, 4096, 1000000⟩

private def fixture (functions diamonds width : Nat) : Option (EarlyMem slice0 benchProfile × List Origin) := do
  let base := Concrete.Memory.bindReturnControl slice0
  let (_, _, graph) ← base.functions[0]?
  let block ← graph.blocks[0]?
  let op ← block.body[0]?
  let origin := op.origin
  let second := {origin with operation := ⟨origin.operation.id + 1⟩}
  let entries := (List.range functions).map fun i =>
    let fn := if i == 0 then base.entry else {base.entry with name := ⟨s!"bench{i}"⟩}
    -- Distinct roots and blocks prevent conversion-cache reuse of identical function terms.
    let root := fun (slot : Nat) => (⟨i * (width + 2) + slot⟩ : PlaceId)
    let physical : MemoryPlace EarlyTy ty := ⟨⟨root width, []⟩, .materialized⟩
    let virtual := fun (slot : Nat) => (⟨⟨root slot, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
    let flag : MemoryPlace EarlyTy (.scalar .bool) := ⟨⟨root (width + 1), []⟩, .virtual⟩
    let branchAdd : MemoryInst L :=
      .addWithOverflow .u8 (virtual 0) flag (.copy (virtual 0)) (.literal ⟨[0]⟩)
    let init : List (LocatedOp (MemoryInst L)) := (List.range width).flatMap fun slot =>
      [⟨origin, .beginLifetime (root slot)⟩, ⟨origin, .bind (virtual slot) (.literal ⟨[0]⟩)⟩]
    let add : MemoryInst L := .op (opcode := .arithmetic (.plain .add)) (types := [ty, ty])
      (virtual 0) () (.cons (.copy physical) (.cons (.copy (virtual 0)) .nil))
      [⟨0, .overflow, .residual⟩] []
    let arm : List (LocatedOp (MemoryInst L)) :=
      (List.range width).map (fun root => ⟨second, .assign physical (.copy (virtual root))⟩) ++
        [⟨origin, add⟩]
    let blockId := fun (slot : Nat) => (⟨i * (3 * diamonds + 2) + slot⟩ : BlockId)
    let entry : EarlyMemBlock slice0 :=
      ⟨blockId 0, [], init ++ [⟨origin, .beginLifetime (root width)⟩, ⟨origin, .beginLifetime (root (width + 1))⟩], .jump ⟨blockId 1, []⟩, []⟩
    let cells : List (EarlyMemBlock slice0) := (List.range diamonds).flatMap fun i =>
      let head := i * 3 + 1
      [⟨blockId head, [], [⟨second, branchAdd⟩], .branch (.copy flag) ⟨blockId (head + 1), []⟩ ⟨blockId (head + 2), []⟩, []⟩,
       ⟨blockId (head + 1), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩,
       ⟨blockId (head + 2), [], arm, .jump ⟨blockId (head + 3), []⟩, []⟩]
    let last : EarlyMemBlock slice0 :=
      ⟨blockId (diamonds * 3 + 1), [], [], .ret (some ⟨ty, .copy (virtual 0)⟩), []⟩
    let graph : EarlyMemGraph slice0 := ⟨blockId 0, (entry :: cells ++ [last]).toArray⟩
    let locals : LocalTypes EarlyTy := (List.range (width + 1)).map (fun slot => (root slot, ty)) ++
      [(root (width + 1), .scalar .bool)]
    let classes := (List.range width).map (fun slot => (root slot, StorageClass.virtual)) ++
      [(root width, .materialized), (root (width + 1), .virtual)]
    (fn, locals, graph, classes, root)
  let memory : EarlyMem slice0 benchProfile := {base.logicalView with
    functions := entries.map fun (fn, locals, graph, _, _) => (fn, locals, graph)
    signatures := entries.map fun (fn, _, _, _, _) => (fn, ⟨[], some ty⟩)
    storage := entries.map fun (fn, _, _, classes, _) => (fn, classes)
    layouts := entries.map fun (fn, _, _, _, root) => (fn, [(root width, .scalar 1 1)])
    mutableLocals := entries.map fun (fn, _, _, _, root) => (fn, [root 0, root width, root (width + 1)]) }
  return (memory, [origin, second])

def produce (functions diamonds width : Nat) : IO (List Payload) := do
  let some (memory, origins) := fixture functions diamonds width
    | throw (IO.userError "missing fixture origin")
  match built : buildSSA memory with
  | .error (.invalidInput rule) | .error (.validationFailed rule _) =>
    throw (IO.userError s!"buildSSA rejected fixture: {rule.name}")
  | .error _ => throw (IO.userError "buildSSA rejected fixture")
  | .ok ssa =>
    let source := memory.functions.toArray
    let target := ssa.functions.toArray
    have sameSize : source.size = target.size := by
      simpa [source, target] using (buildSSA_functions built).1
    let payload := (List.finRange source.size).mapM fun i => do
      let (fn, _, graph) := source[i]
      let (targetFn, _, lowered) := target[i.val]'(Nat.lt_of_lt_of_le i.isLt (Nat.le_of_eq sameSize))
      if fn != targetFn then none else
        let classes ← AList.lookup memory.storage fn
        projectFunction (origins.idxOf? ·) fn classes graph lowered
    let some payload := payload | throw (IO.userError "scalar projection refused")
    return payload

end Concrete.Validation.Spike
