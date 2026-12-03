import Concrete.Interfaces.Pipeline
import Concrete.Interfaces.Contracts

/-!
# Typed Memory-to-SSA construction

Virtual roots become SSA values. Reads and writes of materialized roots become loads
and stores. A residual plain add ends its block with a two-result checked add and a
branch to either an overflow trap or a continuation taking the wrapped value.

Block parameters carry the incoming facts of the all-block binding certificate.
The constructor emits a head for each Memory block, a block for each selected edge’s work,
and a trap and continuation for each residual addition.
-/

namespace Concrete.Memory.ReferenceSSA
open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

/-! ### Abbreviations and failure rules -/

abbrev EarlyLang (slice : Slice) : CoreLanguage := sliceLanguage slice
abbrev EarlyLowering (slice : Slice) : LoweringLanguage EarlyTy := sliceLoweringLanguage slice
abbrev EarlyMem (slice : Slice) (profile : Profile) := Memory (EarlyLowering slice) profile
abbrev EarlySSA (slice : Slice) (profile : Profile) := LegacySSA (EarlyLowering slice) profile
abbrev EarlyMemBlock (slice : Slice) := MemoryBlock (EarlyLowering slice)
abbrev EarlyMemGraph (slice : Slice) := MemoryGraph (EarlyLowering slice)
abbrev EarlySSABlock (slice : Slice) := LegacySSABlock (EarlyLowering slice)
abbrev EarlySSAGraph (slice : Slice) := LegacySSAGraph (EarlyLowering slice)
abbrev EarlySSAEnv (slice : Slice) := LegacySSAEnv EarlyTy (EarlyLowering slice)
abbrev EarlySSATerm (slice : Slice) :=
  Terminator (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))
    (LegacySSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool)

/-- Rule cited when an off-domain Memory program with an `.invalid` terminator is passed. -/
def invalidTerminatorRule : RuleId := ⟨``Terminator.invalid, 1⟩

/-- Rule cited when the graph cannot be promoted or the candidate fails register formation. -/
def invalidMemoryRule : RuleId := ⟨``Memory.HandoffWF, 1⟩

/-- Rule cited when a residual plain add does not have `[intTy t, intTy t] -> intTy t` shape. -/
def malformedResidualAddRule : RuleId := ⟨``MemoryInst.ResidualPlainAdd, 1⟩

/-! ### Typed environment lookup and residual-add view -/

/-- Type-checked lookup in an `LegacySSAEnv` using `DecidableEq EarlyTy`. -/
def lookupTyped {slice : Slice} (env : EarlySSAEnv slice) (root : PlaceId) (ty : EarlyTy) :
    Option (LegacySSARead EarlyTy (EarlyLowering slice).literal ty) :=
  match env root with
  | some ⟨ty', read⟩ =>
    if h : ty' = ty then some (h ▸ read) else none
  | none => none

theorem lookupTyped_eq_some_iff {slice : Slice} {env : EarlySSAEnv slice}
    {root : PlaceId} {ty : EarlyTy}
    {read : LegacySSARead EarlyTy (EarlyLowering slice).literal ty} :
    lookupTyped env root ty = some read ↔ env root = some ⟨ty, read⟩ := by
  unfold lookupTyped
  cases h : env root with
  | none => simp
  | some pair =>
    rcases pair with ⟨ty', r'⟩
    dsimp only
    by_cases heq : ty' = ty
    · subst heq
      simp only [↓reduceDIte, Option.some.injEq, Sigma.mk.injEq, heq_eq_eq, true_and]
    · simp only [heq, ↓reduceDIte, reduceCtorEq, false_iff, Option.some.injEq, Sigma.mk.injEq]
      intro hpair
      exact hpair.1

/-- Boolean test for whether a check list carries a residual overflow check. -/
def hasResidualOverflow (checks : List OperationCheck) : Bool :=
  checks.any fun c => c.disposition == .residual && c.trap == .overflow

theorem hasResidualOverflow_eq_true_iff (checks : List OperationCheck) :
    hasResidualOverflow checks = true ↔
      ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow := by
  unfold hasResidualOverflow
  rw [List.any_eq_true]
  constructor
  · rintro ⟨c, hc, hcond⟩
    have hb := Bool.and_eq_true_iff.mp hcond
    exact ⟨c, hc, eq_of_beq hb.1, eq_of_beq hb.2⟩
  · rintro ⟨c, hc, hd, ht⟩
    exact ⟨c, hc, by simp [hd, ht]⟩

/-- Boolean test matching `MemoryInst.HasResidualAdd`. -/
def hasResidualAddBool {slice : Slice} : MemoryInst (EarlyLowering slice) → Bool
  | @MemoryInst.op _ _ (.arithmetic (.plain .add)) _ _ _ _ _ checks _ =>
    hasResidualOverflow checks
  | _ => false

theorem hasResidualAddBool_eq_true_iff {slice : Slice} (inst : MemoryInst (EarlyLowering slice)) :
    hasResidualAddBool inst = true ↔ inst.HasResidualAdd := by
  cases inst with
  | @op opcode _ _ _ _ _ checks _ =>
    cases opcode with
    | read => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
    | named _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
    | arithmetic mop =>
      cases mop with
      | wrapping _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
      | saturating _ => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
      | plain aop =>
        cases aop with
        | add => exact hasResidualOverflow_eq_true_iff checks
        | sub | mul | div | rem | shl | shr => simp [hasResidualAddBool, MemoryInst.HasResidualAdd]
  | bind _ _ | assign _ _ | addWithOverflow _ _ _ _ _ | beginLifetime _ | endLifetime _
  | destructure _ _ | call _ _ _ _ =>
    simp [hasResidualAddBool, MemoryInst.HasResidualAdd]

/-- Classify residual checks by the opcode and operand signature. The malformed branch covers off-domain operation signatures. -/
inductive ResidualPlainAddView (slice : Slice) :
    MemoryInst (EarlyLowering slice) → Type where
  | residual (t : IntTy)
      (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
      (lhs rhs : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
      (op : (EarlyLowering slice).operation (.arithmetic (.plain .add))
        [(EarlyLowering slice).intTy t, (EarlyLowering slice).intTy t]
        ((EarlyLowering slice).intTy t))
      (checks : List OperationCheck)
      (addresses : List (Sigma (MemoryPlace EarlyTy)))
      (hRes : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow) :
      ResidualPlainAddView slice
        (.op (opcode := .arithmetic (.plain .add))
          (types := [(EarlyLowering slice).intTy t, (EarlyLowering slice).intTy t])
          (ty := (EarlyLowering slice).intTy t)
          dst op (.cons lhs (.cons rhs .nil)) checks addresses)
  | other {inst : MemoryInst (EarlyLowering slice)}
      (hNot : ¬ inst.HasResidualAdd) :
      ResidualPlainAddView slice inst
  | malformed {inst : MemoryInst (EarlyLowering slice)}
      (hRes : inst.HasResidualAdd) :
      ResidualPlainAddView slice inst

/-- Classify a `MemoryInst` into a well-typed residual plain add, a non-residual
instruction, or a malformed residual add. -/
def classifyResidualAdd {slice : Slice} :
    (inst : MemoryInst (EarlyLowering slice)) → ResidualPlainAddView slice inst
  | @MemoryInst.op _ _ (.arithmetic (.plain .add)) types ty dst op args checks addresses =>
    if h : hasResidualOverflow checks = true then
      have hRes : ∃ c ∈ checks, c.disposition = .residual ∧ c.trap = .overflow :=
        (hasResidualOverflow_eq_true_iff checks).mp h
      match types, ty, dst, op, args with
      | [.scalar (.int t1), .scalar (.int t2)], .scalar (.int t3), dst, op,
          .cons lhs (.cons rhs .nil) =>
        if h1 : t1 = t3 then
          if h2 : t2 = t3 then
            match t1, t2, h1, h2, op, lhs, rhs with
            | _, _, rfl, rfl, op, lhs, rhs =>
              .residual t3 dst lhs rhs op checks addresses hRes
          else .malformed hRes
        else .malformed hRes
      | _, _, _, _, _ => .malformed hRes
    else
      .other (fun hRes => h ((hasResidualOverflow_eq_true_iff checks).mpr hRes))
  | .bind .. => .other (by intro h; exact h)
  | .assign .. => .other (by intro h; exact h)
  | .op (opcode := .read) .. => .other (by intro h; exact h)
  | .op (opcode := .named _) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .sub)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .mul)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .div)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .rem)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .shl)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.plain .shr)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.wrapping _)) .. => .other (by intro h; exact h)
  | .op (opcode := .arithmetic (.saturating _)) .. => .other (by intro h; exact h)
  | .addWithOverflow .. => .other (by intro h; exact h)
  | .beginLifetime .. => .other (by intro h; exact h)
  | .endLifetime .. => .other (by intro h; exact h)
  | .destructure .. => .other (by intro h; exact h)
  | .call .. => .other (by intro h; exact h)

def virtualParamsOf (params : List (Sigma (MemoryPlace EarlyTy))) :
    List (PlaceId × EarlyTy) :=
  params.filterMap fun ⟨ty, p⟩ =>
    match p.storage with
    | .virtual => some (p.logical.root, ty)
    | .materialized => none

/-- Per-block SSA parameter allocation plan computed before lowering block bodies. -/
structure BlockPlan (slice : Slice) where
  blockId : BlockId
  params : List (Sigma (LegacySSAValue EarlyTy))
  /-- The exact `(root, ty)` slot list parallel to `params`. -/
  virtSlots : List (PlaceId × EarlyTy)
  env : EarlySSAEnv slice
  /-- Cached live-in roots, before the destination parameters are installed. -/
  incomingRoots : List PlaceId

def allocFreshParams (types : List EarlyTy) (nextReg : Nat) :
    List (Sigma (LegacySSAValue EarlyTy)) × Nat :=
  match types with
  | [] => ([], nextReg)
  | ty :: rest =>
    let (tail, next') := allocFreshParams rest (nextReg + 1)
    (⟨ty, ⟨nextReg⟩⟩ :: tail, next')

def envFromSlots {slice : Slice} :
    List (PlaceId × EarlyTy) → List (Sigma (LegacySSAValue EarlyTy)) → EarlySSAEnv slice
  | [], _ => LegacySSAEnv.empty
  | _, [] => LegacySSAEnv.empty
  | (root, _) :: rRest, ⟨ty, v⟩ :: vRest =>
    (envFromSlots rRest vRest).set root ⟨ty, .value v⟩

private def mergeIncomingSlots (params live : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  params ++ live.filter fun fact => !(params.any (·.1 == fact.1))

/-- Inline the slot projection so planning shares the live-in analysis with the root list. -/
@[inline] def incomingSlots {slice : Slice} (graph : EarlyMemGraph slice) (b : EarlyMemBlock slice) :
    List (PlaceId × EarlyTy) :=
  let params := virtualParamsOf b.params
  let incoming := MemoryGraph.incomingBindings graph (sliceLanguage slice).operands.isCopy b.id
  mergeIncomingSlots params incoming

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

/-! ### Instruction, terminator, and block lowering -/

/-- Lower one `MemoryRead` into an immediately preceding `opLoads` list (at most one
`LegacySSAInst.load` when materialized) and the resulting `LegacySSARead`. -/
def lowerRead {slice : Slice} (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    {ty : EarlyTy} (mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (nextReg : Nat) :
    Except StageFailure
      (List (LocatedOp (LegacySSAInst (EarlyLowering slice))) ×
        LegacySSARead EarlyTy (EarlyLowering slice).literal ty × Nat) :=
  match mRead with
  | .literal lit => .ok ([], .literal lit, nextReg)
  | .copy place | .move place =>
    match place.storage with
    | .virtual =>
      if !place.logical.path.isEmpty then
        .error (.invalidInput invalidMemoryRule)
      else
        match lookupTyped env place.logical.root ty with
        | some sRead => .ok ([], sRead, nextReg)
        | none => .error (.invalidInput invalidMemoryRule)
    | .materialized =>
      match fallbackOrigin with
      | none => .error (.invalidInput invalidMemoryRule)
      | some origin =>
        let v : LegacySSAValue EarlyTy ty := ⟨nextReg⟩
        .ok ([⟨origin, .load v place.logical⟩], .value v, nextReg + 1)

/-- Lower typed `Args` left-to-right, collecting their operand loads in order. -/
def lowerArgs {slice : Slice} (origin : Origin) (env : EarlySSAEnv slice) :
    {types : List EarlyTy} →
    Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types → Nat →
    Except StageFailure
      (List (LocatedOp (LegacySSAInst (EarlyLowering slice))) ×
        Args (LegacySSARead EarlyTy (EarlyLowering slice).literal) types × Nat)
  | _, .nil, nextReg => .ok ([], .nil, nextReg)
  | _, .cons arg rest, nextReg => do
    let (l1, sArg, nr1) ← lowerRead (some origin) env arg nextReg
    let (l2, sRest, nr2) ← lowerArgs origin env rest nr1
    return (l1 ++ l2, .cons sArg sRest, nr2)

/-- Lower a sigma-typed operand list left-to-right, collecting their operand loads in order. -/
def lowerOperands {slice : Slice} (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice) :
    List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)) → Nat →
    Except StageFailure
      (List (LocatedOp (LegacySSAInst (EarlyLowering slice))) ×
        List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) × Nat)
  | [], nextReg => .ok ([], [], nextReg)
  | ⟨ty, arg⟩ :: rest, nextReg => do
    let (l1, sArg, nr1) ← lowerRead fallbackOrigin env arg nextReg
    let (l2, sRest, nr2) ← lowerOperands fallbackOrigin env rest nr1
    return (l1 ++ l2, ⟨ty, sArg⟩ :: sRest, nr2)

/-- Lower one destination write into `stores` (empty for virtual, singleton `.store`
for materialized) and the updated virtual renaming environment. -/
def lowerWrite {slice : Slice} (origin : Origin) (env : EarlySSAEnv slice)
    {ty : EarlyTy} (mDst : MemoryPlace EarlyTy ty)
    (sRead : LegacySSARead EarlyTy (EarlyLowering slice).literal ty) :
    Except StageFailure (List (LocatedOp (LegacySSAInst (EarlyLowering slice))) × EarlySSAEnv slice) :=
  match mDst.storage with
  | .virtual =>
    if !mDst.logical.path.isEmpty then
      .error (.invalidInput invalidMemoryRule)
    else
      .ok ([], env.set mDst.logical.root ⟨ty, sRead⟩)
  | .materialized =>
    .ok ([⟨origin, .store mDst.logical sRead⟩], env)

/-- Lower destructure destination bindings in order. -/
def lowerDestructureBindings {slice : Slice} (origin : Origin) (env : EarlySSAEnv slice) :
    List (FieldId × Sigma (MemoryPlace EarlyTy)) → Nat →
    Except StageFailure
      (List (FieldId × Sigma (LegacySSAValue EarlyTy)) ×
        List (LocatedOp (LegacySSAInst (EarlyLowering slice))) × EarlySSAEnv slice × Nat)
  | [], nextReg => .ok ([], [], env, nextReg)
  | (field, ⟨ty, mDst⟩) :: rest, nextReg => do
    let sVal : LegacySSAValue EarlyTy ty := ⟨nextReg⟩
    let (s1, envMid) ← lowerWrite origin env mDst (.value sVal)
    let (restBindings, s2, envFinal, nrFinal) ←
      lowerDestructureBindings origin envMid rest (nextReg + 1)
    return ((field, ⟨ty, sVal⟩) :: restBindings, s1 ++ s2, envFinal, nrFinal)

/-- Lower materialized parameter writes in `LegacyParamStores` shape.
When `beginLife = true` (function entry), emits `[beginLifetime, store]`;
otherwise emits `[store]`. -/
def lowerParamStores {slice : Slice} (fallbackOrigin : Option Origin) (beginLife : Bool) :
    List (Sigma (MemoryPlace EarlyTy)) →
    List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) →
    Except StageFailure (List (LocatedOp (LegacySSAInst (EarlyLowering slice))))
  | [], [] => .ok []
  | ⟨ty, mParam⟩ :: mRest, ⟨ty', sArg⟩ :: sRest =>
    if h : ty' = ty then
      match mParam.storage with
      | .virtual => lowerParamStores fallbackOrigin beginLife mRest sRest
      | .materialized =>
        match fallbackOrigin with
        | none => .error (.invalidInput invalidMemoryRule)
        | some origin => do
          let sArg' : LegacySSARead EarlyTy (EarlyLowering slice).literal ty := h ▸ sArg
          let prefixOps : List (LocatedOp (LegacySSAInst (EarlyLowering slice))) :=
            if beginLife then
              [⟨origin, .beginLifetime mParam.logical.root⟩, ⟨origin, .store mParam.logical sArg'⟩]
            else
              [⟨origin, .store mParam.logical sArg'⟩]
          let restStores ← lowerParamStores fallbackOrigin beginLife mRest sRest
          return prefixOps ++ restStores
    else .error (.invalidInput invalidMemoryRule)
  | _, _ => .error (.invalidInput invalidMemoryRule)

/-- Collect the SSA edge arguments required by `plan.virtSlots` from `envAfter`. -/
def gatherSlotArgs {slice : Slice} (envAfter : EarlySSAEnv slice) :
    List (PlaceId × EarlyTy) →
    Except StageFailure (List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)))
  | [] => .ok []
  | (root, ty) :: rest => do
    match lookupTyped envAfter root ty with
    | none => .error (.invalidInput invalidMemoryRule)
    | some argRead =>
      let tail ← gatherSlotArgs envAfter rest
      return ⟨ty, argRead⟩ :: tail

/-- Lower one Memory CFG edge `mEdge` into `(opLoads ++ paramStores, sEdge, nextReg')`. -/
def lowerEdge {slice : Slice} (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    (mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (nextReg : Nat) :
    Except StageFailure
      (List (LocatedOp (LegacySSAInst (EarlyLowering slice))) ×
        CFGEdge (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) × Nat) := do
  let some mTarget := mGraph.blocks.find? (·.id == mEdge.target)
    | throw (.invalidInput invalidMemoryRule)
  let some targetPlan := lookupPlan plans mEdge.target
    | throw (.invalidInput invalidMemoryRule)
  let (opLoads, sArgReads, nextReg₁) ← lowerOperands fallbackOrigin env mEdge.arguments nextReg
  let stores ← lowerParamStores fallbackOrigin false mTarget.params sArgReads
  let envAfter := LegacySSAEnv.bindParams env mTarget.params sArgReads
  let sEdgeArgs ← gatherSlotArgs envAfter targetPlan.virtSlots
  return (opLoads ++ stores, ⟨mEdge.target, sEdgeArgs⟩, nextReg₁)

/-- Output of lowering a Memory block tail `(mBody, mEnding)` starting in the current SSA block.
Every residual plain addition splits into a trap block and a continuation block placed in
`extraBlocks`, leaving the current block ending with `addWithOverflow` + `.branch`. -/
structure LoweredSegment (slice : Slice) where
  body : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))
  ending : EarlySSATerm slice
  boundaryOrigins : List Origin
  extraBlocks : List (EarlySSABlock slice)
  nextReg : Nat
  nextBlock : Nat

/-- A continuation receives its wrapped value in the first slot. All other renamed
roots travel through explicit block arguments, so its uses have local definitions. -/
structure ContinuationPlan (slice : Slice) where
  params : List (Sigma (LegacySSAValue EarlyTy))
  arguments : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))
  env : EarlySSAEnv slice
  nextReg : Nat

def carryBindings {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    (skip : Option PlaceId) : List (PlaceId × Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) :=
  classes.filterMap fun (root, _) =>
    if skip == some root then none else (env root).map (root, ·)

def continuationPlan {slice : Slice} (classes : AList PlaceId StorageClass) (env : EarlySSAEnv slice)
    {ty : EarlyTy} (dst : MemoryPlace EarlyTy ty) (wrapped : LegacySSAValue EarlyTy ty) (first : Nat) :
    ContinuationPlan slice :=
  let skip := if dst.storage = .virtual then some dst.logical.root else none
  let carried := carryBindings classes env skip
  let slots := carried.map fun (r, v) => (r, v.1)
  let extra := allocFreshParams (slots.map Prod.snd) (first + 1)
  let restEnv := envFromSlots slots extra.1
  let contVal : LegacySSAValue EarlyTy ty := ⟨first⟩
  let contEnv := if dst.storage = .virtual then restEnv.set dst.logical.root ⟨ty, .value contVal⟩ else restEnv
  ⟨⟨ty, contVal⟩ :: extra.1, ⟨ty, .value wrapped⟩ :: carried.map Prod.snd, contEnv, extra.2⟩

def captureBindings {slice : Slice} (roots : List PlaceId) (env : EarlySSAEnv slice) :
    List (PlaceId × Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)) :=
  roots.eraseDups.filterMap fun r => (env r).map (r, ·)

/-- Give each captured predecessor root one fresh local parameter. -/
def edgePlan {slice : Slice} (roots : List PlaceId) (env : EarlySSAEnv slice) (first : Nat) : ContinuationPlan slice :=
  let carried := captureBindings roots env
  let slots := carried.map fun (r, v) => (r, v.1)
  let (params, next) := allocFreshParams (slots.map Prod.snd) first
  ⟨params, carried.map Prod.snd, envFromSlots slots params, next⟩

/-- Capture a root only if this edge reads it or the destination needs its
incoming binding. Forwarding a stale non-Copy register would itself be a move. -/
def edgeInputs {slice : Slice} (plans : List (BlockPlan slice))
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) : List PlaceId :=
  let reads := edge.arguments.flatMap fun a => a.2.bindingEvents
  reads.filterMap (fun e => match e with | .read r _ => some r | _ => none) ++
    match lookupPlan plans edge.target with
    | none => []
    | some plan => plan.incomingRoots.filter fun r => (plan.env r).isSome

def freshEdgeId {slice : Slice} (g : EarlyMemGraph slice) (next : Nat) : BlockId :=
  ⟨g.blocks.toList.foldl (fun n b => max n (b.id.id + 1)) next⟩

structure LoweredEdge (slice : Slice) where
  incoming : CFGEdge (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))
  block : EarlySSABlock slice
  nextReg : Nat

def LoweredEdge.mkBlock {slice : Slice} (id : BlockId) (plan : ContinuationPlan slice)
    (ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice))))
    (outgoing : CFGEdge (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))) (nr : Nat) :
    LoweredEdge slice :=
  ⟨⟨id, plan.arguments⟩, ⟨id, plan.params, ops, .jump outgoing, []⟩, nr⟩

def lowerEdgeBlock {slice : Slice}
    (g : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (origin : Option Origin) (env : EarlySSAEnv slice)
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)))
    (nextReg nextBlock : Nat) : Except StageFailure (LoweredEdge slice) := do
  let plan := edgePlan (edgeInputs plans edge) env nextReg
  let (ops, outgoing, nr) ← lowerEdge g plans origin plan.env edge plan.nextReg
  let id := freshEdgeId g nextBlock
  return .mkBlock id plan ops outgoing nr

/-- End the current segment at the control decision. Each successor owns one
edge block, including jumps and edges with empty preparation. -/
def lowerTerm {slice : Slice}
    (g : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (origin : Option Origin) (env : EarlySSAEnv slice)
    (ending : MemoryTerm (EarlyLowering slice)) (nr nb : Nat) :
    Except StageFailure (LoweredSegment slice) :=
  match ending with
  | .ret none => .ok ⟨[], .ret none, [], [], nr, nb⟩
  | .ret (some ⟨ty, r⟩) => do
    let (ops, read, next) ← lowerRead origin env r nr
    return ⟨ops, .ret (some ⟨ty, read⟩), [], [], next, nb⟩
  | .trap k o => .ok ⟨[], .trap k o, [], [], nr, nb⟩
  | .invalid => .error (.invalidInput invalidTerminatorRule)
  | .jump edge => do
    let e ← lowerEdgeBlock g plans origin env edge nr nb
    return ⟨[], .jump e.incoming, [], [e.block], e.nextReg, e.block.id.id + 1⟩
  | .branch t y n => do
    let (ops, test, next) ← lowerRead origin env t nr
    let yes ← lowerEdgeBlock g plans origin env y next nb
    let no ← lowerEdgeBlock g plans origin env n yes.nextReg (yes.block.id.id + 1)
    return ⟨ops, .branch test yes.incoming no.incoming, [], [yes.block, no.block],
      no.nextReg, no.block.id.id + 1⟩

theorem lowerEdgeBlock_result {slice : Slice} {g plans origin} {env : EarlySSAEnv slice}
    {edge nr nb e} (run : lowerEdgeBlock g plans origin env edge nr nb = .ok e) :
    let p := edgePlan (edgeInputs plans edge) env nr
    ∃ ops outgoing next, lowerEdge g plans origin p.env edge p.nextReg = .ok (ops,outgoing,next) ∧
      e = .mkBlock (freshEdgeId g nb) p ops outgoing next := by
  simp only [lowerEdgeBlock, bind, Except.bind, pure, Except.pure] at run
  split at run <;> try contradiction
  rename_i result h
  obtain ⟨ops, outgoing, next⟩ := result
  exact ⟨ops,outgoing,next,h,(Except.ok.inj run).symm⟩

/-- Inversion of a successful terminator emission, shared by the independent
trace, origin, register-allocation and local-formation proofs. -/
inductive TermEmission {slice : Slice}
    (g : EarlyMemGraph slice) (plans : List (BlockPlan slice)) (o : Option Origin)
    (env : EarlySSAEnv slice) (nr nb : Nat) :
    MemoryTerm (EarlyLowering slice) → LoweredSegment slice → Prop where
  | void : TermEmission g plans o env nr nb (.ret none) ⟨[], .ret none, [], [], nr, nb⟩
  | ret {ty r ops s next} : lowerRead o env r nr = .ok (ops,s,next) →
      TermEmission g plans o env nr nb (.ret (some ⟨ty,r⟩)) ⟨ops,.ret (some ⟨ty,s⟩),[],[],next,nb⟩
  | trap {k origin} : TermEmission g plans o env nr nb (.trap k origin) ⟨[],.trap k origin,[],[],nr,nb⟩
  | jump {edge e} : lowerEdgeBlock g plans o env edge nr nb = .ok e →
      TermEmission g plans o env nr nb (.jump edge)
        ⟨[],.jump e.incoming,[],[e.block],e.nextReg,e.block.id.id+1⟩
  | branch {t y n ops test next yes no} : lowerRead o env t nr = .ok (ops,test,next) →
      lowerEdgeBlock g plans o env y next nb = .ok yes →
      lowerEdgeBlock g plans o env n yes.nextReg (yes.block.id.id+1) = .ok no →
      TermEmission g plans o env nr nb (.branch t y n)
        ⟨ops,.branch test yes.incoming no.incoming,[],[yes.block,no.block],no.nextReg,no.block.id.id+1⟩

theorem lowerTerm_emits {slice : Slice} {g plans o} {env : EarlySSAEnv slice}
    {nr nb t seg} (run : lowerTerm g plans o env t nr nb = .ok seg) :
    TermEmission g plans o env nr nb t seg := by
  cases t with
  | invalid => cases run
  | trap => cases run; exact .trap
  | ret x =>
    cases x with
    | none => cases run; exact .void
    | some x =>
      simp only [lowerTerm,bind,Except.bind,pure,Except.pure] at run
      split at run <;> try contradiction
      cases run; exact .ret (by assumption)
  | jump =>
    simp only [lowerTerm,bind,Except.bind,pure,Except.pure] at run
    split at run <;> try contradiction
    cases run; exact .jump (by assumption)
  | branch =>
    simp only [lowerTerm,bind,Except.bind,pure,Except.pure] at run
    repeat' first | contradiction | split at run
    cases run; exact .branch (by assumption) (by assumption) (by assumption)

/-- Structural lowering of a Memory block tail `(mBody, mEnding)` matching `LegacySSAGraph.InstsLower`
by construction. -/
def lowerInsts {slice : Slice} (classes : AList PlaceId StorageClass)
    (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    (mBody : List (LocatedOp (MemoryInst (EarlyLowering slice))))
    (mEnding : MemoryTerm (EarlyLowering slice))
    (nextReg nextBlock : Nat) :
    Except StageFailure (LoweredSegment slice) :=
  match mBody with
  | [] => lowerTerm mGraph plans fallbackOrigin env mEnding nextReg nextBlock
  | ⟨mOrigin, mInst⟩ :: mPost =>
    match classifyResidualAdd mInst with
    | .malformed _ => .error (.invalidInput malformedResidualAddRule)
    | .residual t mDst mLhs mRhs _ _ _ _ =>
      do
        let (lhsLoads, sLhs, nr1) ← lowerRead (some mOrigin) env mLhs nextReg
        let (rhsLoads, sRhs, nr2) ← lowerRead (some mOrigin) env mRhs nr1
        let opLoads := lhsLoads ++ rhsLoads
        let sDst : LegacySSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
        let sFlag : LegacySSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
        let contVal : LegacySSAValue EarlyTy (.scalar (.int t)) := ⟨nr2 + 2⟩
        let trapId : BlockId := ⟨nextBlock⟩
        let contId : BlockId := ⟨nextBlock + 1⟩
        let cont := continuationPlan classes env mDst sDst (nr2 + 2)
        let contStores ←
          match mDst.storage with
          | .virtual =>
            if !mDst.logical.path.isEmpty then throw (.invalidInput invalidMemoryRule)
            else pure []
          | .materialized => pure [⟨mOrigin, .store mDst.logical (.value contVal)⟩]
        let contSeg ← lowerInsts classes mGraph plans fallbackOrigin cont.env mPost mEnding
          cont.nextReg (nextBlock + 2)
        let trapBlock : EarlySSABlock slice :=
          ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
        let contBlock : EarlySSABlock slice :=
          ⟨contId, cont.params,
            contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
        let addOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩
        let guardTerm : EarlySSATerm slice :=
          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, cont.arguments⟩
        return ⟨opLoads ++ [addOp], guardTerm, [],
          trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩
    | .other _ =>
      match mInst with
      | .bind mDst mSrc => do
        let (opLoads, sRead, nr1) ← lowerRead (some mOrigin) env mSrc nextReg
        let (stores, env') ← lowerWrite mOrigin env mDst sRead
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
        let dropped := if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []
        return ⟨opLoads ++ stores ++ seg.body, seg.ending, dropped ++ seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .assign mDst mSrc => do
        let (opLoads, sRead, nr1) ← lowerRead (some mOrigin) env mSrc nextReg
        let (stores, env') ← lowerWrite mOrigin env mDst sRead
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
        let dropped := if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []
        return ⟨opLoads ++ stores ++ seg.body, seg.ending, dropped ++ seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .op (ty := ty) mDst op mArgs _ addresses => do
        let (opLoads, sArgs, nr1) ← lowerArgs mOrigin env mArgs nextReg
        let sDst : LegacySSAValue EarlyTy ty := ⟨nr1⟩
        let (stores, env') ← lowerWrite mOrigin env mDst (.value sDst)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr1 + 1) nextBlock
        let sOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .op sDst op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
        return ⟨opLoads ++ [sOp] ++ stores ++ seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .addWithOverflow t mDst mFlag mLhs mRhs => do
        let (lhsLoads, sLhs, nr1) ← lowerRead (some mOrigin) env mLhs nextReg
        let (rhsLoads, sRhs, nr2) ← lowerRead (some mOrigin) env mRhs nr1
        let sDst : LegacySSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
        let sFlag : LegacySSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
        let (dstStores, envMid) ← lowerWrite mOrigin env mDst (.value sDst)
        let (flagStores, env') ← lowerWrite mOrigin envMid mFlag (.value sFlag)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr2 + 2) nextBlock
        let addOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩
        return ⟨lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores ++ seg.body,
          seg.ending, seg.boundaryOrigins, seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .beginLifetime place => do
        let some cls := AList.lookup classes place
          | throw (.invalidInput invalidMemoryRule)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env mPost mEnding nextReg nextBlock
        match cls with
        | .virtual =>
          return ⟨seg.body, seg.ending, mOrigin :: seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
        | .materialized =>
          return ⟨⟨mOrigin, .beginLifetime place⟩ :: seg.body, seg.ending, seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .endLifetime place => do
        let some cls := AList.lookup classes place
          | throw (.invalidInput invalidMemoryRule)
        let env' : EarlySSAEnv slice := fun p => if p = place then none else env p
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nextReg nextBlock
        match cls with
        | .virtual =>
          return ⟨seg.body, seg.ending, mOrigin :: seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
        | .materialized =>
          return ⟨⟨mOrigin, .endLifetime place⟩ :: seg.body, seg.ending, seg.boundaryOrigins,
            seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .destructure (ty := ty) mSrc mBindings => do
        let sAgg : LegacySSAAggregate EarlyTy ty ←
          match mSrc.storage with
          | .virtual =>
            if !mSrc.logical.path.isEmpty then
              throw (.invalidInput invalidMemoryRule)
            else
              match lookupTyped env mSrc.logical.root ty with
              | some (.value v) => pure (.register v)
              | _ => throw (.invalidInput invalidMemoryRule)
          | .materialized => pure (.materialized mSrc.logical)
        let (sBindings, stores, env', nr1) ←
          lowerDestructureBindings mOrigin env mBindings nextReg
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
        let destrOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .destructure sAgg sBindings⟩
        return ⟨destrOp :: (stores ++ seg.body), seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .call callee mDst mArgs _ => do
        let (opLoads, sArgs, nr1) ← lowerOperands (some mOrigin) env mArgs nextReg
        let (sDst, stores, env', nr2) ←
          match mDst with
          | none => pure (none, [], env, nr1)
          | some ⟨ty, dstPlace⟩ =>
            let sVal : LegacySSAValue EarlyTy ty := ⟨nr1⟩
            let (st, envNext) ← lowerWrite mOrigin env dstPlace (.value sVal)
            pure (some ⟨ty, sVal⟩, st, envNext, nr1 + 1)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
        let callOp : LocatedOp (LegacySSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .call callee sDst sArgs⟩
        return ⟨opLoads ++ [callOp] ++ stores ++ seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩

/-- Pick an existing origin from `block`, `graph`, or `fallback` when lowering a
materialized entry parameter or terminator operand requires one. -/
def blockFallbackOrigin {slice : Slice} (globalFallback : Option Origin)
    (mBlock : EarlyMemBlock slice) : Option Origin :=
  mBlock.boundaryOrigins.head?
    |>.orElse (fun _ => mBlock.body.head?.map LocatedOp.origin)
    |>.orElse (fun _ => mBlock.ending.origins.head?)
    |>.orElse (fun _ => globalFallback)

/-- Lower all blocks of a function CFG in stored order, threading fresh register
and fresh block-ID counters. -/
def lowerBlocks {slice : Slice} (classes : AList PlaceId StorageClass)
    (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (globalFallback : Option Origin) :
    List (EarlyMemBlock slice) → Nat → Nat →
    Except StageFailure (List (EarlySSABlock slice) × Nat × Nat)
  | [], nextReg, nextBlock => .ok ([], nextReg, nextBlock)
  | mBlock :: rest, nextReg, nextBlock => do
    let some plan := lookupPlan plans mBlock.id
      | throw (.invalidInput invalidMemoryRule)
    let fallback := blockFallbackOrigin globalFallback mBlock
    let seg ← lowerInsts classes mGraph plans fallback plan.env
      mBlock.body mBlock.ending nextReg nextBlock
    let headBlock : EarlySSABlock slice :=
      ⟨mBlock.id, plan.params, seg.body, seg.ending,
        mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
    let (restBlocks, nrFinal, nbFinal) ←
      lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock
    return (headBlock :: (seg.extraBlocks ++ restBlocks), nrFinal, nbFinal)

/-! An origin-free function contains only block parameters and terminators. Its
values come from the entry parameters and from literals occurring on outgoing
edges, tests, or returns. The registered slice languages have no field paths.
We can therefore forward whole roots through block parameters without emitting
loads or stores that would require an invented source location. -/

abbrev TypedRead (slice : Slice) := Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal)

def terminatorReads {slice : Slice} :
    MemoryTerm (EarlyLowering slice) → List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))
  | .jump e => e.arguments
  | .branch t y n => ⟨_, t⟩ :: (y.arguments ++ n.arguments)
  | .ret r => r.toList
  | .trap .. | .invalid => []

def literalSource {slice : Slice} :
    Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal) → Option (TypedRead slice)
  | ⟨_, .literal l⟩ => some ⟨_, .literal l⟩
  | _ => none

def wholeRootRead {slice : Slice} (env : EarlySSAEnv slice) {ty : EarlyTy} :
    MemoryRead EarlyTy (EarlyLowering slice).literal ty → Option (LegacySSARead EarlyTy (EarlyLowering slice).literal ty)
  | .literal lit => some (.literal lit)
  | .copy place | .move place => lookupTyped env place.logical.root ty

def bindWholeRoots {slice : Slice} (env : EarlySSAEnv slice)
    (params : List (Sigma (MemoryPlace EarlyTy))) (args : List (TypedRead slice)) : EarlySSAEnv slice :=
  (params.zip args).foldl (fun acc (param, arg) => acc.set param.2.logical.root arg) env

def originlessEdge {slice : Slice} (graph : EarlyMemGraph slice)
    (roots : List (PlaceId × EarlyTy)) (env : EarlySSAEnv slice)
    (edge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))) :
    Option (CFGEdge (TypedRead slice)) := do
  let target ← graph.blocks.find? (·.id == edge.target)
  let args ← edge.arguments.mapM fun p => return ⟨p.1, ← wholeRootRead env p.2⟩
  let updated := bindWholeRoots env target.params args
  let forwarded ← roots.mapM fun (root, ty) => return ⟨ty, ← lookupTyped updated root ty⟩
  return ⟨⟨edge.target.id + 1⟩, forwarded⟩

def originlessTerm {slice : Slice} (graph : EarlyMemGraph slice)
    (roots : List (PlaceId × EarlyTy)) (env : EarlySSAEnv slice) (unbound : CFGEdge (TypedRead slice)) :
    MemoryTerm (EarlyLowering slice) → EarlySSATerm slice
  | .jump edge => .jump ((originlessEdge graph roots env edge).getD unbound)
  | .branch t y n =>
    match wholeRootRead env t with
    | none => .jump unbound
    | some test => .branch test ((originlessEdge graph roots env y).getD unbound)
        ((originlessEdge graph roots env n).getD unbound)
  | .ret none => .ret none
  | .ret (some ⟨ty, src⟩) =>
    match wholeRootRead env src with
    | some r => .ret (some ⟨ty, r⟩)
    | none => .jump unbound
  | .trap .. | .invalid => .jump unbound

def originlessSeeds {slice : Slice} (graph : EarlyMemGraph slice) (locals : LocalTypes EarlyTy)
    (args : List (TypedRead slice)) : List (PlaceId × TypedRead slice) :=
  let sources := args ++ (graph.blocks.toList.flatMap fun b => terminatorReads b.ending).filterMap literalSource
  -- If a source read would be stuck, a value of its type may fill the unused
  -- slot. Every reachable initialization replaces it.
  locals.filterMap fun (root, ty) =>
    (sources.find? (fun p => p.1 == ty)).map fun v => (root, v)

def originlessHead {slice : Slice} (graph : EarlyMemGraph slice) (roots : List (PlaceId × EarlyTy))
    (first : Nat) (sink : CFGEdge (TypedRead slice)) (item : EarlyMemBlock slice × Nat) : EarlySSABlock slice :=
  let params := (allocFreshParams (roots.map Prod.snd) (first + item.2 * roots.length)).1
  ⟨⟨item.1.id.id + 1⟩, params, [], originlessTerm graph roots (envFromSlots roots params) sink item.1.ending, []⟩

def originlessGraph {slice : Slice} (graph : EarlyMemGraph slice)
    (locals : LocalTypes EarlyTy) (entry : EarlyMemBlock slice) : EarlySSAGraph slice :=
  let blocks := graph.blocks.toList
  let (entryParams, first) := allocFreshParams (entry.params.map Sigma.fst) 0
  let args : List (TypedRead slice) := entryParams.map fun p => ⟨p.1, .value p.2⟩
  let seeds := originlessSeeds graph locals args
  let roots := seeds.map fun (root, v) => (root, v.1)
  let initial := bindWholeRoots (fun root => AList.lookup seeds root) entry.params args
  let entryArgs : List (TypedRead slice) := seeds.map fun (root, fallback) =>
    ⟨fallback.1, (lookupTyped initial root fallback.1).getD fallback.2⟩
  let begin : EarlySSABlock slice :=
    ⟨⟨0⟩, entryParams, [], .jump ⟨⟨graph.entry.id + 1⟩, entryArgs⟩, []⟩
  let sinkId : BlockId := ⟨blocks.foldl (fun n b => max n (b.id.id + 2)) 1⟩
  let sink : CFGEdge (TypedRead slice) := ⟨sinkId, []⟩
  let heads := blocks.zipIdx.map (originlessHead graph roots first sink)
  -- An edge reading an uninhabited local has no defined source successor.
  let exit : List (EarlySSABlock slice) :=
    if heads.any (fun b => b.ending.successors.any (·.target == sinkId)) then
      [⟨sinkId, [], [], .jump sink, []⟩]
    else []
  ⟨⟨0⟩, (begin :: (heads ++ exit)).toArray⟩

/-- Physical locals retain their source order when virtual slots leave the frame. -/
def physicalLocals (storage : AList FnId (AList PlaceId StorageClass)) (fn : FnId) (ls : LocalTypes EarlyTy) :=
  ls.filter fun p => AList.lookup ((AList.lookup storage fn).getD []) p.1 == some .materialized

def paramReads {slice : Slice} (ps : List (Sigma (LegacySSAValue EarlyTy))) : List (TypedRead slice) :=
  ps.map fun p => ⟨p.1,.value p.2⟩

def forwardedParams {slice : Slice} (ps : List (Sigma (MemoryPlace EarlyTy))) (args : List (TypedRead slice)) :=
  (ps.zip args).filterMap fun (p,a) => if p.2.storage == .virtual then some a else none

/-- Reserve the call parameters after all head and instruction registers. Only
virtual parameter values cross the jump. The materialized arguments are consumed
by the prologue stores. -/
def lowerPrologue {slice : Slice} (entry : EarlyMemBlock slice) (fallback : Option Origin)
    (nr nb : Nat) : Except StageFailure (EarlySSABlock slice) := do
  let params := (allocFreshParams (entry.params.map Sigma.fst) nr).1
  let args := paramReads (slice := slice) params
  let stores ← lowerParamStores (blockFallbackOrigin fallback entry) true entry.params args
  let outgoing := forwardedParams entry.params args
  return ⟨⟨nb⟩, params, stores, .jump ⟨entry.id, outgoing⟩, []⟩

theorem lowerPrologue_result {slice : Slice} {entry : EarlyMemBlock slice} {fb nr nb pro}
    (ok : lowerPrologue entry fb nr nb = .ok pro) :
    pro.id = ⟨nb⟩ ∧ pro.params = (allocFreshParams (entry.params.map Sigma.fst) nr).1 ∧
    lowerParamStores (blockFallbackOrigin fb entry) true entry.params (paramReads pro.params) = .ok pro.body ∧
    pro.ending = .jump ⟨entry.id,forwardedParams entry.params (paramReads pro.params)⟩ ∧ pro.boundaryOrigins = [] := by
  simp only [lowerPrologue,bind,Except.bind,pure,Except.pure] at ok
  split at ok <;> try contradiction
  cases Except.ok.inj ok
  exact ⟨rfl,rfl,by assumption,rfl,rfl⟩

/-- Lower one function `(fn, mLocals, mGraph)` into `(fn, materializedLocals, sGraph)`. -/
def lowerFunction {slice : Slice} (storage : AList FnId (AList PlaceId StorageClass))
    (globalFallback : Option Origin)
    (entry : FnId × LocalTypes EarlyTy × EarlyMemGraph slice) :
    Except StageFailure (FnId × LocalTypes EarlyTy × EarlySSAGraph slice) := do
  let (fn, mLocals, mGraph) := entry
  let classes := (AList.lookup storage fn).getD []
  let matLocals := physicalLocals storage fn mLocals
  let some entry := mGraph.blocks.find? (·.id == mGraph.entry)
    | throw (.invalidInput invalidMemoryRule)
  if globalFallback.isNone && (mGraph.origins Terminator.origins).isEmpty then
    return (fn, matLocals, originlessGraph mGraph mLocals entry)
  else
    let plans := computeBlockPlans mGraph
    let nextBlock0 := mGraph.blocks.toList.foldl (fun acc b => max acc (b.id.id + 1)) 0
    let fnFallback := (mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback)
    let (blocks, nr, nb) ← lowerBlocks classes mGraph plans.1 fnFallback mGraph.blocks.toList plans.2 nextBlock0
    let prologue ← lowerPrologue entry fnFallback nr nb
    return (fn, matLocals, ⟨prologue.id, (prologue :: blocks).toArray⟩)

/-- Lower an entire Memory function table into an SSA function table. -/
def lowerFunctions {slice : Slice} (storage : AList FnId (AList PlaceId StorageClass))
    (globalFallback : Option Origin) :
    AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice) →
    Except StageFailure (AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice))
  | [] => .ok []
  | entry :: rest => do
    let lowered ← lowerFunction storage globalFallback entry
    let tail ← lowerFunctions storage globalFallback rest
    return lowered :: tail

/-- The register graph changes code and locals. The global tables are copied,
with the source mutability list filtered by the same storage classification. -/
def candidate {slice : Slice} {profile : Profile} (m : EarlyMem slice profile)
    (functions : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)) : EarlySSA slice profile :=
  ⟨m.project, m.entry, m.signatures, functions, m.layouts, m.materializedMutableLocals, m.declarations⟩

/-- Construct a typed SSA candidate and check its register formation. -/
def buildSSA {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (EarlySSA slice profile) := do
  let globalFallback := memory.origins.head?
  let functions ← lowerFunctions memory.storage globalFallback memory.functions
  let ssa := candidate memory functions
  if ssa.checkRegisterFormation (language := EarlyLang slice) then
    return ssa
  else
    throw (.validationFailed ⟨`Concrete.Interfaces.SSA.RegisterFormation, 1⟩ .program)

theorem buildSSA_registerFormation {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    ssa.RegisterFormation (language := sliceLanguage slice) := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · rename_i hCheck
      cases Except.ok.inj hOk
      exact (LegacySSA.checkRegisterFormation_eq_true_iff _).mp hCheck
    · cases hOk

/-- Successful construction preserves the source tables shared across the SSA edge. -/
theorem buildSSA_metadata {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    ssa.project = memory.project ∧ ssa.entry = memory.entry ∧ ssa.layouts = memory.layouts ∧
    ssa.signatures = memory.signatures ∧ ssa.declarations = memory.declarations ∧
    ssa.mutableLocals = memory.materializedMutableLocals := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · cases Except.ok.inj hOk; exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
    · cases hOk

/-- A successful read prepends exactly the load associated with its source. The
tail parameter lets argument and operand-list proofs compose without weakening
the order or multiplicity of the emitted loads. -/
theorem lowerRead_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {ty : EarlyTy}
    {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {nextReg : Nat}
    {ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))}
    {sRead : LegacySSARead EarlyTy (EarlyLowering slice).literal ty} {nextReg' : Nat}
    (h : lowerRead fallbackOrigin env mRead nextReg = .ok (ops, sRead, nextReg')) :
    ∀ {ms ss tail}, LegacyOperandLoads env ms ss tail →
      LegacyOperandLoads env (⟨ty, mRead⟩ :: ms) (⟨ty, sRead⟩ :: ss) (ops ++ tail) := by
  intro ms ss tail tailOK
  unfold lowerRead at h
  cases mRead with
  | literal lit =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact .direct rfl tailOK
  | copy p | move p =>
    cases hst : p.storage with
    | virtual =>
      simp only [hst] at h
      split at h
      · cases h
      · rename_i hPath
        have hPathEmpty : p.logical.path = [] := by
          cases hp : p.logical.path with
          | nil => rfl
          | cons _ _ => simp [hp] at hPath
        cases hlk : lookupTyped env p.logical.root ty with
        | none => simp [hlk] at h
        | some sr =>
          simp only [hlk, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, rfl, _⟩
          exact .direct (by simp [LegacyReadImage, hst, hPathEmpty, (lookupTyped_eq_some_iff).mp hlk]) tailOK
    | materialized =>
      simp only [hst] at h
      cases hfb : fallbackOrigin with
      | none => simp [hfb] at h
      | some o =>
        simp only [hfb, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        exact .load (by simp [MemoryRead.loadSource, hst]) tailOK
theorem lowerArgs_sound {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {types : List EarlyTy}
    {mArgs : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types} {nextReg : Nat}
    {ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))}
    {sArgs : Args (LegacySSARead EarlyTy (EarlyLowering slice).literal) types} {nextReg' : Nat}
    (h : lowerArgs origin env mArgs nextReg = .ok (ops, sArgs, nextReg')) :
    LegacyOperandLoads env mArgs.memoryReads sArgs.toReads ops := by
  induction mArgs generalizing nextReg ops nextReg' with
  | nil =>
    simp only [lowerArgs] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact .nil
  | cons arg rest ih =>
    simp only [lowerArgs, bind, Except.bind] at h
    cases h1 : lowerRead (some origin) env arg nextReg with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨l1, sArg, nr1⟩
      simp only [h1] at h
      cases h2 : lowerArgs origin env rest nr1 with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨l2, sRest, nr2⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        exact lowerRead_sound h1 (ih h2)

theorem lowerOperands_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {mArgs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {ops : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))}
    {sArgs : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerOperands fallbackOrigin env mArgs nextReg = .ok (ops, sArgs, nextReg')) :
    LegacyOperandLoads env mArgs sArgs ops := by
  induction mArgs generalizing nextReg ops sArgs nextReg' with
  | nil =>
    simp only [lowerOperands] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact .nil
  | cons hd rest ih =>
    rcases hd with ⟨ty, arg⟩
    simp only [lowerOperands, bind, Except.bind] at h
    cases h1 : lowerRead fallbackOrigin env arg nextReg with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨l1, sArg, nr1⟩
      simp only [h1] at h
      cases h2 : lowerOperands fallbackOrigin env rest nr1 with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨l2, sRest, nr2⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        exact lowerRead_sound h1 (ih h2)

/-- Auxiliary preparations cannot contribute an operator to either add trace. -/
def Auxiliary {slice : Slice} : LegacySSAInst (EarlyLowering slice) → Prop
  | .op .. | .addWithOverflow .. => False
  | _ => True

theorem lowerWrite_sound {slice : Slice} {origin : Origin} {env : EarlySSAEnv slice}
    {ty : EarlyTy} {mDst : MemoryPlace EarlyTy ty}
    {sRead : LegacySSARead EarlyTy (EarlyLowering slice).literal ty}
    {stores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    (h : lowerWrite origin env mDst sRead = .ok (stores, env')) :
    LegacyWriteDest origin mDst sRead env env' stores ∧
    ∀ op ∈ stores, Auxiliary op.instruction := by
  unfold lowerWrite at h
  cases hst : mDst.storage with
  | virtual =>
    simp only [hst] at h
    split at h
    · cases h
    · rename_i hPath
      have hPathEmpty : mDst.logical.path = [] := by
        cases hp : mDst.logical.path with
        | nil => rfl
        | cons _ _ => simp [hp] at hPath
      rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, rfl⟩
      exact ⟨by simp [LegacyWriteDest, hst, hPathEmpty], fun _ hm => (List.not_mem_nil hm).elim⟩
  | materialized =>
    simp only [hst] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, rfl⟩
    refine ⟨by simp [LegacyWriteDest, hst], fun op hm => ?_⟩
    rcases List.mem_singleton.mp hm with rfl
    trivial

theorem lowerDestructureBindings_sound {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {bindings : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {nextReg : Nat} {sBindings : List (FieldId × Sigma (LegacySSAValue EarlyTy))}
    {stores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    {nextReg' : Nat}
    (h : lowerDestructureBindings origin env bindings nextReg = .ok (sBindings, stores, env', nextReg')) :
    LegacyWriteBindings origin bindings sBindings env env' stores ∧
    ∀ op ∈ stores, Auxiliary op.instruction := by
  induction bindings generalizing env nextReg sBindings stores env' nextReg' with
  | nil =>
    simp only [lowerDestructureBindings] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, h3⟩
    rcases Prod.mk.inj h3 with ⟨rfl, _⟩
    exact ⟨.nil env, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons hd rest ih =>
    rcases hd with ⟨field, ⟨ty, mDst⟩⟩
    simp only [lowerDestructureBindings, bind, Except.bind] at h
    cases h1 : lowerWrite origin env mDst (.value ⟨nextReg⟩) with
    | error e => simp [h1] at h
    | ok r1 =>
      rcases r1 with ⟨s1, envMid⟩
      simp only [h1] at h
      cases h2 : lowerDestructureBindings origin envMid rest (nextReg + 1) with
      | error e => simp [h2] at h
      | ok r2 =>
        rcases r2 with ⟨rb, s2, ef, nr⟩
        simp only [h2, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, rfl, _⟩
        obtain ⟨hw1, hna1⟩ := lowerWrite_sound h1
        obtain ⟨hw2, hna2⟩ := ih h2
        refine ⟨.cons hw1 hw2, fun op hm => ?_⟩
        rcases List.mem_append.mp hm with hL | hR
        · exact hna1 op hL
        · exact hna2 op hR

theorem lowerParamStores_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {beginLife : Bool} {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sArgs : List (Sigma (LegacySSARead EarlyTy (EarlyLowering slice).literal))}
    {stores : List (LocatedOp (LegacySSAInst (EarlyLowering slice)))}
    (h : lowerParamStores fallbackOrigin beginLife mParams sArgs = .ok stores) :
    LegacyParamStores mParams sArgs stores ∧
    ∀ op ∈ stores, Auxiliary op.instruction := by
  induction mParams generalizing fallbackOrigin sArgs stores with
  | nil =>
    cases sArgs with
    | nil =>
      simp only [lowerParamStores] at h
      cases Except.ok.inj h
      exact ⟨.nil, fun _ hm => (List.not_mem_nil hm).elim⟩
    | cons _ _ => simp [lowerParamStores] at h
  | cons mp mRest ih =>
    cases sArgs with
    | nil => simp [lowerParamStores] at h
    | cons sa sRest =>
      rcases mp with ⟨ty, mParam⟩
      rcases sa with ⟨ty', sArg⟩
      simp only [lowerParamStores] at h
      split at h
      · rename_i hTyEq
        subst hTyEq
        cases hst : mParam.storage with
        | virtual =>
          simp only [hst] at h
          obtain ⟨hps, hna⟩ := ih h
          exact ⟨.consVirtual hst hps, hna⟩
        | materialized =>
          simp only [hst] at h
          cases hfb : fallbackOrigin with
          | none => simp [hfb] at h
          | some o =>
            simp only [hfb, bind, Except.bind] at h
            cases h2 : lowerParamStores (some o) beginLife mRest sRest with
            | error e => simp [h2] at h
            | ok restStores =>
              simp only [h2, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨hps, hna⟩ := ih h2
              let preOps : List (LocatedOp (LegacySSAInst (EarlyLowering slice))) :=
                if beginLife = true then
                  [⟨o, .beginLifetime mParam.logical.root⟩, ⟨o, .store mParam.logical sArg⟩]
                else [⟨o, .store mParam.logical sArg⟩]
              have hPref : preOps = [⟨o, .store mParam.logical sArg⟩] ∨
                  preOps = [⟨o, .beginLifetime mParam.logical.root⟩, ⟨o, .store mParam.logical sArg⟩] := by
                cases beginLife <;> simp [preOps]
              refine ⟨.consMaterialized hst hPref hps, fun op hm => ?_⟩
              rcases List.mem_append.mp hm with hL | hR
              · cases beginLife with
                | true =>
                  simp only [↓reduceIte, List.mem_cons, List.not_mem_nil, or_false] at hL
                  rcases hL with rfl | rfl <;> trivial
                | false =>
                  simp only [Bool.false_eq_true, ↓reduceIte, List.mem_singleton] at hL
                  rcases hL with rfl; trivial
              · exact hna op hR
      · cases h

end Concrete.Memory.ReferenceSSA

-- Equation-lemma owner (ISS-0085; rule and gate in scripts/checks/compiler/import_fidelity.sh):
-- this module realizes the equation lemmas of its definitions, once, so every importer shares one realization.
-- One line per lemma family that any module uses; `eq_1` realizes every `eq_<n>`.
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.LoweredEdge.mkBlock.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.malformed.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.other.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.ResidualPlainAddView.residual.congr_simp
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.allocFreshParams.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.buildBlockPlansAux.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.candidate.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.carryBindings.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.computeBlockPlans.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.continuationPlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.edgePlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.envFromSlots.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.forwardedParams.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.gatherSlotArgs.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lookupPlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerBlocks.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerFunction.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerFunctions.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerInsts.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerRead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.lowerWrite.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.makePlan.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.originlessEdge.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.originlessGraph.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.originlessHead.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.originlessTerm.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.paramReads.eq_1
#guard_msgs (drop info) in #print axioms Concrete.Memory.ReferenceSSA.virtualParamsOf.eq_1
