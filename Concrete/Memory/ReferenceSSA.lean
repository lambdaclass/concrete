import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Memory.SSALifetimes
import Concrete.Memory.SSAStaticCheck

/-! The reference Memory-to-SSA producer uses typed destinations, synthetic operand
loads and simultaneous parameter transfers. Calls enter a fresh prologue. -/

namespace Concrete.Memory.ReferenceSSA.Register

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

/-- The virtual root environment used while emitting register operations. -/
abbrev Env (slice : Slice) := PlaceId → Option (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))

def Env.empty {slice : Slice} : Env slice := fun _ => none

def Env.set {slice : Slice} (env : Env slice) (root : PlaceId)
    (read : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) : Env slice :=
  fun key => if key = root then some read else env key

def Env.erase {slice : Slice} (env : Env slice) (root : PlaceId) : Env slice :=
  fun key => if key = root then none else env key

/-- Track ownership of virtual roots independently of their underlying SSA register. -/
def Env.afterRead {slice : Slice} (env : Env slice) {ty : EarlyTy}
    (read : MemoryRead EarlyTy (EarlyLowering slice).literal ty) : Env slice :=
  match read with
  | .move place => if place.storage = .virtual then env.erase place.logical.root else env
  | _ => env

@[simp] theorem Env.erase_self {slice : Slice} (env : Env slice) (root : PlaceId) :
    env.erase root root = none := by simp [Env.erase]

theorem Env.erase_other {slice : Slice} (env : Env slice) {root key : PlaceId}
    (different : key ≠ root) : env.erase root key = env key := by
  simp [Env.erase, different]

abbrev EarlySSA (slice : Slice) (profile : Profile) := SSA (EarlyLowering slice) profile
abbrev EarlySSABlock (slice : Slice) := SSABlock (EarlyLowering slice)
abbrev EarlySSAGraph (slice : Slice) := SSAGraph (EarlyLowering slice)
abbrev EarlySSATerm (slice : Slice) :=
  Terminator (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
    (SSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool)
abbrev Body (slice : Slice) := List (SSAOp (EarlyLowering slice))

/-- Look up a virtual root at the operand's type. -/
def lookupTyped {slice : Slice} (env : Env slice) (root : PlaceId) (ty : EarlyTy) :
    Option (SSARead EarlyTy (EarlyLowering slice).literal ty) :=
  match env root with
  | some ⟨ty', read⟩ =>
    if h : ty' = ty then some (h ▸ read) else none
  | none => none

/-- Per-block SSA parameter allocation plan computed before lowering block bodies. -/
structure BlockPlan (slice : Slice) where
  blockId : BlockId
  params : List (Sigma (SSAValue EarlyTy))
  /-- The exact `(root, ty)` slot list parallel to `params`. -/
  virtSlots : List (PlaceId × EarlyTy)
  env : Env slice
  /-- Cached live-in roots, before the destination parameters are installed. -/
  incomingRoots : List PlaceId

def allocFreshParams (types : List EarlyTy) (nextReg : Nat) :
    List (Sigma (SSAValue EarlyTy)) × Nat :=
  match types with
  | [] => ([], nextReg)
  | ty :: rest =>
    let (tail, next') := allocFreshParams rest (nextReg + 1)
    (⟨ty, ⟨nextReg⟩⟩ :: tail, next')

def envFromSlots {slice : Slice} :
    List (PlaceId × EarlyTy) → List (Sigma (SSAValue EarlyTy)) → Env slice
  | [], _ => Env.empty
  | _, [] => Env.empty
  | (root, _) :: rRest, ⟨ty, v⟩ :: vRest =>
    (envFromSlots rRest vRest).set root ⟨ty, .value v⟩

def makePlan {slice : Slice} (graph : EarlyMemGraph slice) (b : EarlyMemBlock slice)
    (nextReg : Nat) : BlockPlan slice × Nat :=
  let incoming := graph.incomingBindings (sliceLanguage slice).operands.isCopy b.id
  let slots := incomingSlots graph b
  let (params, nr) := allocFreshParams (slots.map Prod.snd) nextReg
  (⟨b.id, params, slots, envFromSlots slots params, incoming.map Prod.fst⟩, nr)

def buildBlockPlansAux {slice : Slice} (graph : EarlyMemGraph slice) :
    List (EarlyMemBlock slice) → Nat → List (BlockPlan slice) × Nat
  | [], nextReg => ([], nextReg)
  | blk :: rest, nextReg =>
    let plan := makePlan graph blk nextReg
    let tail := buildBlockPlansAux graph rest plan.2
    (plan.1 :: tail.1, tail.2)

def computeBlockPlans {slice : Slice} (graph : EarlyMemGraph slice) : List (BlockPlan slice) × Nat :=
  buildBlockPlansAux graph graph.blocks.toList 0

def lookupPlan {slice : Slice} (plans : List (BlockPlan slice)) (id : BlockId) :
    Option (BlockPlan slice) :=
  plans.find? fun p => p.blockId == id

/-- Read a physical operand at its structural source site, preserving copy and move mode. -/
def lowerRead {slice : Slice} (site : CFGSite) (env : Env slice)
    {ty : EarlyTy} (read : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (nextReg : Nat) :
    Except RuleId (Body slice × SSARead EarlyTy (EarlyLowering slice).literal ty × Nat) :=
  let lowerPlace (mode : ReadMode) (place : MemoryPlace EarlyTy ty) :=
    match place.storage with
    | .virtual =>
      if place.logical.path.isEmpty then
        match lookupTyped env place.logical.root ty with
        | some value => .ok ([], value, nextReg)
        | none => .error invalidMemoryRule
      else .error invalidMemoryRule
    | .materialized =>
      let value : SSAValue EarlyTy ty := ⟨nextReg⟩
      .ok ([.synthetic site (.load mode value place.logical)], .value value, nextReg + 1)
  match read with
  | .literal lit => .ok ([], .literal lit, nextReg)
  | .copy place => lowerPlace .copy place
  | .move place => lowerPlace .move place

def lowerArgs {slice : Slice} (site : Nat → CFGSite) :
    Env slice → {types : List EarlyTy} → Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types →
    Nat → Nat → Except RuleId (Body slice ×
      Args (SSARead EarlyTy (EarlyLowering slice).literal) types × Env slice × Nat)
  | env, _, .nil, nextReg, _ => .ok ([], .nil, env, nextReg)
  | env, _, .cons arg rest, nextReg, index => do
    let (loads, value, next) ← lowerRead (site index) env arg nextReg
    let (tail, values, after, final) ← lowerArgs site (env.afterRead arg) rest next (index + 1)
    return (loads ++ tail, .cons value values, after, final)

abbrev TypedRead (slice : Slice) := Sigma (SSARead EarlyTy (EarlyLowering slice).literal)

def lowerOperands {slice : Slice} (site : Nat → CFGSite) :
    Env slice → List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)) → Nat → Nat →
    Except RuleId (Body slice × List (TypedRead slice) × Env slice × Nat)
  | env, [], nextReg, _ => .ok ([], [], env, nextReg)
  | env, ⟨ty, arg⟩ :: rest, nextReg, index => do
    let (loads, value, next) ← lowerRead (site index) env arg nextReg
    let (tail, values, after, final) ← lowerOperands site (env.afterRead arg) rest next (index + 1)
    return (loads ++ tail, ⟨ty, value⟩ :: values, after, final)

#guard_msgs (drop info) in #print axioms lowerArgs.eq_1
#guard_msgs (drop info) in #print axioms lowerArgs.eq_2
#guard_msgs (drop info) in #print axioms lowerArgs.eq_def
#guard_msgs (drop info) in #print axioms lowerOperands.eq_1
#guard_msgs (drop info) in #print axioms lowerOperands.eq_2
#guard_msgs (drop info) in #print axioms lowerOperands.eq_def

/-- A located instruction writes directly to its destination. Only virtual destinations
allocate a register and update the renaming environment. -/
def lowerDest {slice : Slice} (env : Env slice) {ty : EarlyTy}
    (dst : MemoryPlace EarlyTy ty) (nextReg : Nat) :
    Except RuleId (SSADest EarlyTy ty × Env slice × Nat) :=
  match dst.storage with
  | .materialized => .ok (.place dst.logical, env, nextReg)
  | .virtual =>
    if dst.logical.path.isEmpty then
      let value : SSAValue EarlyTy ty := ⟨nextReg⟩
      .ok (.reg value, env.set dst.logical.root ⟨ty, .value value⟩, nextReg + 1)
    else .error invalidMemoryRule

def lowerDestructureBindings {slice : Slice} (env : Env slice) :
    List (FieldId × Sigma (MemoryPlace EarlyTy)) → Nat →
    Except RuleId (List (FieldId × Sigma (SSADest EarlyTy)) × Env slice × Nat)
  | [], nextReg => .ok ([], env, nextReg)
  | (field, ⟨ty, dst⟩) :: rest, nextReg => do
    let (value, updated, next) ← lowerDest env dst nextReg
    let (bindings, finalEnv, finalReg) ← lowerDestructureBindings updated rest next
    return ((field, ⟨ty, value⟩) :: bindings, finalEnv, finalReg)

/-- Split one simultaneous parameter assignment into virtual bindings and a single
physical transfer, in destination order. -/
def lowerParams {slice : Slice} (env : Env slice) :
    List (Sigma (MemoryPlace EarlyTy)) → List (TypedRead slice) →
    Except RuleId (Env slice × List (Sigma (Place EarlyTy)) × List (TypedRead slice))
  | [], [] => .ok (env, [], [])
  | ⟨ty, dst⟩ :: rest, ⟨argTy, arg⟩ :: args => do
    if h : argTy = ty then
      let value : SSARead EarlyTy (EarlyLowering slice).literal ty := h ▸ arg
      let (updated, dests, reads) ← lowerParams env rest args
      match dst.storage with
      | .virtual =>
        if dst.logical.path.isEmpty then
          return (updated.set dst.logical.root ⟨ty, value⟩, dests, reads)
        else throw invalidMemoryRule
      | .materialized => return (updated, ⟨ty, dst.logical⟩ :: dests, ⟨ty, value⟩ :: reads)
    else throw invalidMemoryRule
  | _, _ => .error invalidMemoryRule

def transferOps {slice : Slice} (site : CFGSite) (dests : List (Sigma (Place EarlyTy)))
    (args : List (TypedRead slice)) : Body slice :=
  if dests.isEmpty then [] else [.synthetic site (.transfer dests args)]

/-- Collect the SSA edge arguments required by `plan.virtSlots` from `envAfter`. -/
def gatherSlotArgs {slice : Slice} (envAfter : Env slice) :
    List (PlaceId × EarlyTy) →
    Except RuleId (List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
  | [] => .ok []
  | (root, ty) :: rest => do
    match lookupTyped envAfter root ty with
    | none => .error invalidMemoryRule
    | some argRead =>
      let tail ← gatherSlotArgs envAfter rest
      return ⟨ty, argRead⟩ :: tail

/-- Lower one Memory CFG edge `mEdge` into `(opLoads ++ paramStores, sEdge, nextReg')`. -/
def lowerEdge {slice : Slice} (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (site : CFGSite) (argSite : Nat → CFGSite) (env : Env slice)
    (mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (nextReg : Nat) :
    Except RuleId
      (Body slice ×
        CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) × Nat) := do
  let some mTarget := mGraph.blocks.find? (·.id == mEdge.target)
    | throw invalidMemoryRule
  let some targetPlan := lookupPlan plans mEdge.target
    | throw invalidMemoryRule
  let (opLoads, sArgReads, afterReads, nextReg₁) ← lowerOperands argSite env mEdge.arguments nextReg 0
  let (envAfter, dests, values) ← lowerParams afterReads mTarget.params sArgReads
  let sEdgeArgs ← gatherSlotArgs envAfter targetPlan.virtSlots
  return (opLoads ++ transferOps site dests values, ⟨mEdge.target, sEdgeArgs⟩, nextReg₁)

/-- Output of lowering a Memory block tail `(mBody, mEnding)` starting in the current SSA block.
Every residual plain addition splits into a trap block and a continuation block placed in
`extraBlocks`, leaving the current block ending with `addWithOverflow` + `.branch`. -/
structure LoweredSegment (slice : Slice) where
  body : Body slice
  ending : EarlySSATerm slice
  boundaryOrigins : List Origin
  extraBlocks : List (EarlySSABlock slice)
  nextReg : Nat
  nextBlock : Nat

/-- A continuation receives its wrapped value in the first slot. All other renamed
roots travel through explicit block arguments, so its uses have local definitions. -/
structure ContinuationPlan (slice : Slice) where
  params : List (Sigma (SSAValue EarlyTy))
  arguments : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
  env : Env slice
  nextReg : Nat

def carryBindings {slice : Slice} (classes : AList PlaceId StorageClass) (env : Env slice)
    (skip : Option PlaceId) : List (PlaceId × Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) :=
  classes.filterMap fun (root, _) =>
    if skip == some root then none else (env root).map (root, ·)

theorem carryBindings_lookup {slice : Slice} {classes : AList PlaceId StorageClass}
    {env : Env slice} {skip : Option PlaceId} {root : PlaceId} {read : TypedRead slice}
    (member : (root, read) ∈ carryBindings classes env skip) : env root = some read := by
  obtain ⟨⟨key, storage⟩, _, selected⟩ := List.mem_filterMap.mp member
  change (if skip == some key then none else (env key).map (key, ·)) = some (root, read) at selected
  split at selected
  · contradiction
  · cases found : env key with
    | none => simp [found] at selected
    | some value =>
      simp only [found, Option.map_some, Option.some.injEq, Prod.mk.injEq] at selected
      obtain ⟨rfl, rfl⟩ := selected
      exact found

def continuationPlan {slice : Slice} (classes : AList PlaceId StorageClass) (env : Env slice)
    {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (wrapped : SSAValue EarlyTy ty) (first : Nat) :
    ContinuationPlan slice :=
  let skip := if dst.storage = .virtual then some dst.logical.root else none
  let carried := carryBindings classes env skip
  let slots := carried.map fun (r, v) => (r, v.1)
  let extra := allocFreshParams (slots.map Prod.snd) (first + 1)
  let restEnv := envFromSlots slots extra.1
  let contVal : SSAValue EarlyTy ty := ⟨first⟩
  let contEnv := if dst.storage = .virtual then restEnv.set dst.logical.root ⟨ty, .value contVal⟩ else restEnv
  ⟨⟨ty, contVal⟩ :: extra.1, ⟨ty, .value wrapped⟩ :: carried.map Prod.snd, contEnv, extra.2⟩

def captureBindings {slice : Slice} (roots : List PlaceId) (env : Env slice) :
    List (PlaceId × Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) :=
  roots.eraseDups.filterMap fun r => (env r).map (r, ·)

/-- Give each captured predecessor root one fresh local parameter. -/
def edgePlan {slice : Slice} (roots : List PlaceId) (env : Env slice) (first : Nat) : ContinuationPlan slice :=
  let carried := captureBindings roots env
  let slots := carried.map fun (r, v) => (r, v.1)
  let (params, next) := allocFreshParams (slots.map Prod.snd) first
  ⟨params, carried.map Prod.snd, envFromSlots slots params, next⟩

def edgeInputs {slice : Slice} (plans : List (BlockPlan slice))
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) : List PlaceId :=
  let reads := edge.arguments.flatMap fun a => a.2.bindingEvents
  reads.filterMap (fun e => match e with | .read r _ => some r | _ => none) ++
    match lookupPlan plans edge.target with
    | none => []
    | some plan => plan.incomingRoots.filter fun r => (plan.env r).isSome

structure LoweredEdge (slice : Slice) where
  incoming : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
  block : EarlySSABlock slice
  nextReg : Nat

def LoweredEdge.mkBlock {slice : Slice} (id : BlockId) (plan : ContinuationPlan slice)
    (ops : Body slice)
    (outgoing : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))) (nr : Nat) :
    LoweredEdge slice :=
  ⟨⟨id, plan.arguments⟩, ⟨id, plan.params, ops, .jump outgoing, []⟩, nr⟩

def lowerEdgeBlock {slice : Slice}
    (g : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (site : CFGSite) (argSite : Nat → CFGSite) (env : Env slice)
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (nextReg nextBlock : Nat) : Except RuleId (LoweredEdge slice) := do
  let plan := edgePlan (edgeInputs plans edge) env nextReg
  let (ops, outgoing, nr) ← lowerEdge g plans site argSite plan.env edge plan.nextReg
  return .mkBlock ⟨nextBlock⟩ plan ops outgoing nr

/-- End the current segment at the control decision. Each successor owns one
edge block, including jumps and edges with empty preparation. -/
def lowerTerm {slice : Slice}
    (g : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fn : FnId) (source : BlockId) (env : Env slice)
    (ending : MemoryTerm (EarlyLowering slice)) (nr nb : Nat) :
    Except RuleId (LoweredSegment slice) :=
  match ending with
  | .ret none => .ok ⟨[], .ret none, [], [], nr, nb⟩
  | .ret (some ⟨ty, r⟩) => do
    let (ops, read, next) ← lowerRead (.returnVal fn source) env r nr
    return ⟨ops, .ret (some ⟨ty, read⟩), [], [], next, nb⟩
  | .trap k o => .ok ⟨[], .trap k o, [], [], nr, nb⟩
  | .invalid => .error invalidTerminatorRule
  | .jump edge => do
    let e ← lowerEdgeBlock g plans (.jumpEdge fn source edge.target) (.jumpArg fn source edge.target) env edge nr nb
    return ⟨[], .jump e.incoming, [], [e.block], e.nextReg, e.block.id.id + 1⟩
  | .branch t y n => do
    let (ops, test, next) ← lowerRead (.branchCond fn source) env t nr
    let afterTest := env.afterRead t
    let yes ← lowerEdgeBlock g plans (.branchYes fn source y.target) (.branchYesArg fn source y.target) afterTest y next nb
    let no ← lowerEdgeBlock g plans (.branchNo fn source n.target) (.branchNoArg fn source n.target)
      afterTest n yes.nextReg (yes.block.id.id + 1)
    return ⟨ops, .branch test yes.incoming no.incoming, [], [yes.block, no.block],
      no.nextReg, no.block.id.id + 1⟩

def lowerInsts {slice : Slice} (classes : AList PlaceId StorageClass)
    (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fn : FnId) (source : BlockId) (instIndex : Nat) (env : Env slice)
    (mBody : List (LocatedOp (MemoryInst (EarlyLowering slice))))
    (mEnding : MemoryTerm (EarlyLowering slice))
    (nextReg nextBlock : Nat) :
    Except RuleId (LoweredSegment slice) :=
  match mBody with
  | [] => lowerTerm mGraph plans fn source env mEnding nextReg nextBlock
  | ⟨mOrigin, mInst⟩ :: mPost =>
    let operandSite := CFGSite.instOperand fn source instIndex
    match classifyResidualAdd mInst with
    | .malformed _ => .error malformedResidualAddRule
    | .residual t mDst mLhs mRhs .. => do
        let (lhsLoads, sLhs, nr1) ← lowerRead (operandSite 0) env mLhs nextReg
        let afterLhs := env.afterRead mLhs
        let (rhsLoads, sRhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1
        let opLoads := lhsLoads ++ rhsLoads
        let sDst : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
        let contVal : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2 + 2⟩
        let trapId : BlockId := ⟨nextBlock⟩
        let contId : BlockId := ⟨nextBlock + 1⟩
        let cont := continuationPlan classes (afterLhs.afterRead mRhs) mDst sDst (nr2 + 2)
        let contStores ←
          match mDst.storage with
          | .virtual =>
            if !mDst.logical.path.isEmpty then throw invalidMemoryRule
            else pure []
          | .materialized => pure [.located mOrigin (.assign mDst.logical (.value contVal))]
        let contSeg ← lowerInsts classes mGraph plans fn source (instIndex + 1) cont.env mPost mEnding
          cont.nextReg (nextBlock + 2)
        let trapBlock : EarlySSABlock slice :=
          ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
        let contBlock : EarlySSABlock slice :=
          ⟨contId, cont.params,
            contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
        let addOp : SSAOp (EarlyLowering slice) :=
          .located mOrigin (.addWithOverflow t (.reg sDst) (.reg sFlag) sLhs sRhs)
        let guardTerm : EarlySSATerm slice :=
          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, cont.arguments⟩
        return ⟨opLoads ++ [addOp], guardTerm, [],
          trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩
    | .other _ =>
      match mInst with
      | .bind mDst mSrc | .assign mDst mSrc => do
        let (loads, value, nr1) ← lowerRead (operandSite 0) env mSrc nextReg
        let afterRead := env.afterRead mSrc
        let (ops, env') ←
          match mDst.storage with
          | .materialized => pure ([.located mOrigin (.assign mDst.logical value)], afterRead)
          | .virtual =>
            if mDst.logical.path.isEmpty then pure ([], afterRead.set mDst.logical.root ⟨_, value⟩)
            else throw invalidMemoryRule
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nr1 nextBlock
        let dropped := if ops.isEmpty then [mOrigin] else []
        return ⟨loads ++ ops ++ seg.body, seg.ending, dropped ++ seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .op mDst op mArgs checks addresses => do
        let (loads, args, afterReads, nr1) ← lowerArgs operandSite env mArgs nextReg 0
        let (dst, env', nr2) ← lowerDest afterReads mDst nr1
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nr2 nextBlock
        let op : SSAOp (EarlyLowering slice) :=
          .located mOrigin (.op dst op args checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))
        return ⟨loads ++ op :: seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .addWithOverflow t mDst mFlag mLhs mRhs => do
        let (lhsLoads, lhs, nr1) ← lowerRead (operandSite 0) env mLhs nextReg
        let afterLhs := env.afterRead mLhs
        let (rhsLoads, rhs, nr2) ← lowerRead (operandSite 1) afterLhs mRhs nr1
        let (dst, envMid, nr3) ← lowerDest (afterLhs.afterRead mRhs) mDst nr2
        let (flag, env', nr4) ← lowerDest envMid mFlag nr3
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nr4 nextBlock
        let addOp : SSAOp (EarlyLowering slice) :=
          .located mOrigin (.addWithOverflow t dst flag lhs rhs)
        return ⟨lhsLoads ++ rhsLoads ++ addOp :: seg.body,
          seg.ending, seg.boundaryOrigins, seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .beginLifetime place => do
        let some cls := AList.lookup classes place
          | throw invalidMemoryRule
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env mPost mEnding nextReg nextBlock
        match cls with
        | .virtual =>
          return ⟨seg.body, seg.ending, mOrigin :: seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
        | .materialized =>
          return ⟨(.located mOrigin (.beginLifetime place)) :: seg.body, seg.ending, seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .endLifetime place => do
        let some cls := AList.lookup classes place
          | throw invalidMemoryRule
        let env' := env.erase place
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nextReg nextBlock
        match cls with
        | .virtual =>
          return ⟨seg.body, seg.ending, mOrigin :: seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
        | .materialized =>
          return ⟨(.located mOrigin (.endLifetime place)) :: seg.body, seg.ending, seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .destructure (ty := ty) mSrc mBindings => do
        let sAgg : SSAAggregate EarlyTy ty ←
          match mSrc.storage with
          | .virtual =>
            if !mSrc.logical.path.isEmpty then
              throw invalidMemoryRule
            else
              match lookupTyped env mSrc.logical.root ty with
              | some (.value v) => pure (.register v)
              | _ => throw invalidMemoryRule
          | .materialized => pure (.materialized mSrc.logical)
        let afterRead := if (sliceLanguage slice).operands.isCopy ty then env else env.afterRead (.move mSrc)
        let (sBindings, env', nr1) ←
          lowerDestructureBindings afterRead mBindings nextReg
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nr1 nextBlock
        let destrOp : SSAOp (EarlyLowering slice) :=
          .located mOrigin (.destructure sAgg sBindings)
        return ⟨destrOp :: seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .call callee mDst mArgs checks => do
        let (loads, args, afterReads, nr1) ← lowerOperands operandSite env mArgs nextReg 0
        let (dst, env', nr2) ←
          match mDst with
          | none => pure (none, afterReads, nr1)
          | some ⟨ty, place⟩ =>
            let (dst, updated, next) ← lowerDest afterReads place nr1
            pure (some ⟨ty, dst⟩, updated, next)
        let seg ← lowerInsts classes mGraph plans fn source (instIndex + 1) env' mPost mEnding nr2 nextBlock
        let callOp : SSAOp (EarlyLowering slice) := .located mOrigin (.call callee dst args checks)
        return ⟨loads ++ callOp :: seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩

def lowerBlocks {slice : Slice} (classes : AList PlaceId StorageClass)
    (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fn : FnId) :
    List (EarlyMemBlock slice) → Nat → Nat →
    Except RuleId (List (EarlySSABlock slice) × Nat × Nat)
  | [], nextReg, nextBlock => .ok ([], nextReg, nextBlock)
  | mBlock :: rest, nextReg, nextBlock => do
    let some plan := lookupPlan plans mBlock.id
      | throw invalidMemoryRule
    let seg ← lowerInsts classes mGraph plans fn mBlock.id 0 plan.env
      mBlock.body mBlock.ending nextReg nextBlock
    let headBlock : EarlySSABlock slice :=
      ⟨mBlock.id, plan.params, seg.body, seg.ending,
        mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
    let (restBlocks, nrFinal, nbFinal) ←
      lowerBlocks classes mGraph plans fn rest seg.nextReg seg.nextBlock
    return (headBlock :: (seg.extraBlocks ++ restBlocks), nrFinal, nbFinal)

def paramReads {slice : Slice} (ps : List (Sigma (SSAValue EarlyTy))) : List (TypedRead slice) :=
  ps.map fun p => ⟨p.1,.value p.2⟩

def forwardedParams {slice : Slice} (ps : List (Sigma (MemoryPlace EarlyTy))) (args : List (TypedRead slice)) :=
  (ps.zip args).filterMap fun (p,a) => if p.2.storage == .virtual then some a else none

/-- Calls enter this fresh block. Source edges target the original body-head ID. -/
def lowerPrologue {slice : Slice} (fn : FnId) (entry : EarlyMemBlock slice)
    (nr nb : Nat) : Except RuleId (EarlySSABlock slice) := do
  let params := (allocFreshParams (entry.params.map Sigma.fst) nr).1
  let args := paramReads (slice := slice) params
  let (_, dests, values) ← lowerParams Env.empty entry.params args
  let outgoing := forwardedParams entry.params args
  return ⟨⟨nb⟩, params, transferOps (.entryPrologue fn) dests values, .jump ⟨entry.id, outgoing⟩, []⟩

/-- Lower one function `(fn, mLocals, mGraph)` into `(fn, materializedLocals, sGraph)`. -/
def lowerFunction {slice : Slice} (storage : AList FnId (AList PlaceId StorageClass))
    (entry : FnId × LocalTypes EarlyTy × EarlyMemGraph slice) :
    Except RuleId (FnId × LocalTypes EarlyTy × EarlySSAGraph slice) := do
  let (fn, mLocals, mGraph) := entry
  let classes := (AList.lookup storage fn).getD []
  let matLocals := physicalLocals storage fn mLocals
  let some entry := mGraph.blocks.find? (·.id == mGraph.entry)
    | throw invalidMemoryRule
  let plans := computeBlockPlans mGraph
  let nextBlock0 := (freshEdgeId mGraph 0).id
  let (blocks, nr, nb) ← lowerBlocks classes mGraph plans.1 fn mGraph.blocks.toList plans.2 nextBlock0
  let prologue ← lowerPrologue fn entry nr nb
  return (fn, matLocals, ⟨prologue.id, (prologue :: blocks).toArray⟩)

theorem lowerFunction_metadata {slice : Slice} {storage}
    {source : FnId × LocalTypes EarlyTy × EarlyMemGraph slice} {target}
    (lowered : lowerFunction storage source = .ok target) :
    target.1 = source.1 ∧ target.2.1 = physicalLocals storage source.1 source.2.1 := by
  obtain ⟨fn, locals, graph⟩ := source
  unfold lowerFunction at lowered
  dsimp only at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  (repeat' split at lowered) <;> cases lowered <;> exact ⟨rfl, rfl⟩

/-- Lower an entire Memory function table into an SSA function table. -/
def lowerFunctions {slice : Slice} (storage : AList FnId (AList PlaceId StorageClass)) :
    AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice) →
    Except RuleId (AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice))
  | [] => .ok []
  | entry :: rest => do
    let lowered ← lowerFunction storage entry
    let tail ← lowerFunctions storage rest
    return lowered :: tail

/-- The register graph changes code and locals. The global tables are copied,
with the source mutability list filtered by the same storage classification. -/
def candidate {slice : Slice} {profile : Profile} (m : EarlyMem slice profile)
    (functions : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)) : EarlySSA slice profile :=
  ⟨m.project, m.entry, m.signatures, functions, m.layouts, m.materializedMutableLocals, m.declarations⟩

/-- Source additions are counted by origin and type inside their own function.
A residual plain add also requires a guard, while an existing checked add only
requires a checked destination pair. -/
private inductive AddKind where
  | plain (ty : EarlyTy)
  | checked (width : IntTy)
  deriving BEq

private def sourceAdd {slice : Slice} (inst : MemoryInst (EarlyLowering slice)) :
    Option (Option (AddKind × Bool)) :=
  match classifyResidualAdd inst with
  | .residual t .. => some (some (.checked t, true))
  | .malformed _ => none
  | .other _ =>
    match inst with
    | .op (opcode := .arithmetic (.plain .add)) (ty := ty) _ _ _ checks _ =>
      if checks.all (·.disposition != .residual) then some (some (.plain ty, false)) else none
    | .addWithOverflow t .. => some (some (.checked t, false))
    | _ => some none

private def targetAdd {slice : Slice} : SSAInst (EarlyLowering slice) → Option AddKind
  | .op (opcode := .arithmetic (.plain .add)) (ty := ty) .. => some (.plain ty)
  | .addWithOverflow t .. => some (.checked t)
  | _ => none

private def readsReg {slice : Slice} {ty : EarlyTy} (reg : Nat) :
    SSARead EarlyTy (EarlyLowering slice).literal ty → Bool
  | .value value => value.id == reg
  | .literal _ => false

private def guardKey {slice : Slice} (graph : EarlySSAGraph slice) (block : EarlySSABlock slice) :
    Option (Origin × AddKind) := do
  let .located origin (.addWithOverflow t (.reg dst) (.reg flag) ..) ← block.body.getLast?
    | none
  let .branch test yes no := block.ending | none
  let trap ← graph.blocks.find? (·.id == yes.target)
  let cont ← graph.blocks.find? (·.id == no.target)
  let .trap .overflow trapOrigin := trap.ending | none
  if dst.id != flag.id && readsReg flag.id test && yes.arguments.isEmpty &&
      trap.params.isEmpty && trap.body.isEmpty && decide (trapOrigin = origin) &&
      cont.id != trap.id && no.arguments.map Sigma.fst == cont.params.map Sigma.fst &&
      no.arguments.any (fun arg => arg.1 == (EarlyLowering slice).intTy t && readsReg dst.id arg.2) then
    return (origin, .checked t)
  else none

/-- Count a distinct stored target operation for each source addition in formed SSA. Reserve distinct
guards for residual adds first, including when several additions share one origin. -/
def checkAdds {slice : Slice} {profile : Profile} (memory : EarlyMem slice profile)
    (ssa : EarlySSA slice profile) : Bool :=
  letI : BEq Origin := ⟨fun a b => decide (a = b)⟩
  memory.functions.length == ssa.functions.length &&
    (memory.functions.zip ssa.functions).all fun ((sourceFn, _, source), (targetFn, _, target)) =>
      let keys := (source.blocks.toList.flatMap Block.body).filterMapM fun op =>
        (sourceAdd op.instruction).map (Option.map fun (kind, guard) => ((op.origin, kind), guard))
      match keys with
      | none => false
      | some sourceKeys =>
        let targetKeys := target.blocks.toList.flatMap fun block =>
          block.body.filterMap fun
            | .located origin op => (targetAdd op).map (origin, ·)
            | .synthetic .. => none
        let guards := target.blocks.toList.filterMap (guardKey target)
        let requested := sourceKeys.filterMap fun (key, guard) => if guard then some key else none
        sourceFn == targetFn && (sourceKeys.map Prod.fst).isPerm targetKeys &&
          (requested.foldlM (m := Option) (fun remaining key =>
            if remaining.contains key then some (remaining.erase key) else none) guards).isSome

#guard_msgs (drop info) in #print axioms Env.set.eq_1
#guard_msgs (drop info) in #print axioms Env.afterRead.eq_1
#guard_msgs (drop info) in #print axioms Env.afterRead.eq_2
#guard_msgs (drop info) in #print axioms Env.afterRead._sparseCasesOn_1.else_eq
#guard_msgs (drop info) in #print axioms continuationPlan.eq_1
#guard_msgs (drop info) in #print axioms allocFreshParams.eq_1
#guard_msgs (drop info) in #print axioms lowerParams.eq_1
#guard_msgs (drop info) in #print axioms lowerPrologue.eq_1
#guard_msgs (drop info) in #print axioms lookupPlan.eq_1
#guard_msgs (drop info) in #print axioms buildBlockPlansAux.eq_1
#guard_msgs (drop info) in #print axioms lowerRead.eq_1
#guard_msgs (drop info) in #print axioms lowerRead.eq_2
#guard_msgs (drop info) in #print axioms lowerRead.eq_3
#guard_msgs (drop info) in #print axioms lowerDest.eq_1
#guard_msgs (drop info) in #print axioms lowerDestructureBindings.eq_1
#guard_msgs (drop info) in #print axioms lowerDestructureBindings.eq_2
#guard_msgs (drop info) in #print axioms lowerDestructureBindings.eq_def
#guard_msgs (drop info) in #print axioms lowerTerm.eq_def
#guard_msgs (drop info) in #print axioms lowerInsts.eq_def
#guard_msgs (drop info) in #print axioms lowerInsts.eq_3
#guard_msgs (drop info) in #print axioms lowerInsts.eq_7
#guard_msgs (drop info) in #print axioms lowerInsts.eq_8
#guard_msgs (drop info) in #print axioms lowerInsts.eq_10
#guard_msgs (drop info) in #print axioms lowerBlocks.eq_1
#guard_msgs (drop info) in #print axioms lowerBlocks.eq_2
#guard_msgs (drop info) in #print axioms lowerFunction.eq_1
#guard_msgs (drop info) in #print axioms lowerFunctions.eq_1
#guard_msgs (drop info) in #print axioms paramReads.eq_1

end Concrete.Memory.ReferenceSSA.Register

namespace Concrete.Memory.ReferenceSSA

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

def residualCheckRefusal : StageFailure :=
  .invalidInput ⟨``Memory.SSAResidualChecksSupported, 1⟩

def preflightResidualChecks {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if memory.SSAResidualChecksSupported then .ok () else .error residualCheckRefusal

theorem preflightResidualChecks_refuses_iff {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    preflightResidualChecks memory = .error residualCheckRefusal ↔
      memory.SSAResidualChecksSupported = false := by
  cases h : memory.SSAResidualChecksSupported <;> simp [preflightResidualChecks, h]

def lifetimeRefusal : StageFailure :=
  .validationFailed ⟨``SSALifetimes.check, 1⟩ .program

def preflightLifetimes {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure Unit :=
  if SSALifetimes.check memory then .ok () else .error lifetimeRefusal

theorem preflightLifetimes_refuses_iff {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) :
    preflightLifetimes memory = .error lifetimeRefusal ↔ SSALifetimes.check memory = false := by
  cases verdict : SSALifetimes.check memory <;> simp [preflightLifetimes, verdict]

def staticRefusal : StageFailure :=
  .validationFailed ⟨``SSAStaticCheck.checkStatic, 1⟩ .program

/-- Construct SSA and validate formation and checked-add accounting. -/
def buildSSA {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (Register.EarlySSA slice profile) := do
  preflightResidualChecks memory
  preflightLifetimes memory
  let functions ← (Register.lowerFunctions memory.storage memory.functions).mapError fun rule =>
    .validationFailed rule .program
  let ssa := Register.candidate memory functions
  unless Concrete.SSA.checkHandoff (language := EarlyLang slice) ssa do
    throw (.validationFailed ⟨``SSA.WF, 1⟩ .program)
  unless Register.checkAdds memory ssa do
    throw (.validationFailed ⟨``ResidualAddsMatch, 1⟩ .program)
  unless SSAStaticCheck.checkStatic memory ssa do
    throw staticRefusal
  return ssa

#guard_msgs (drop info) in #print axioms residualCheckRefusal.eq_1
#guard_msgs (drop info) in #print axioms lifetimeRefusal.eq_1
#guard_msgs (drop info) in #print axioms staticRefusal.eq_1
#guard_msgs (drop info) in #print axioms buildSSA.eq_1

end Concrete.Memory.ReferenceSSA
