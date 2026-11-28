import Concrete.Interfaces.Pipeline

/-!
# Typed Memory-to-SSA construction

Virtual roots become SSA values. Reads and writes of materialized roots become loads
and stores. A residual plain add ends its block with a two-result checked add and a
branch to either an overflow trap or a continuation taking the wrapped value.

The proofs below concern successful construction. The sealed registry requires success
on every `Memory.HandoffWF` input. The P3 counterexamples in `D5SSA` preclude that theorem.
-/

namespace Concrete.SSA.Build

open ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Interfaces

/-! ### Abbreviations and failure rules -/

abbrev EarlyLang (slice : Slice) : CoreLanguage := sliceLanguage slice
abbrev EarlyLowering (slice : Slice) : LoweringLanguage EarlyTy := sliceLoweringLanguage slice
abbrev EarlyMem (slice : Slice) (profile : Profile) := Memory (EarlyLowering slice) profile
abbrev EarlySSA (slice : Slice) (profile : Profile) := SSA (EarlyLowering slice) profile
abbrev EarlyMemBlock (slice : Slice) := MemoryBlock (EarlyLowering slice)
abbrev EarlyMemGraph (slice : Slice) := MemoryGraph (EarlyLowering slice)
abbrev EarlySSABlock (slice : Slice) := SSABlock (EarlyLowering slice)
abbrev EarlySSAGraph (slice : Slice) := SSAGraph (EarlyLowering slice)
abbrev EarlySSAEnv (slice : Slice) := SSAEnv EarlyTy (EarlyLowering slice)
abbrev EarlySSATerm (slice : Slice) :=
  Terminator (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
    (SSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool)

/-- Rule cited when an off-domain Memory program with an `.invalid` terminator is passed. -/
def invalidTerminatorRule : RuleId := ⟨``Terminator.invalid, 1⟩

/-- Rule cited when the graph cannot be promoted or the candidate fails register formation. -/
def invalidMemoryRule : RuleId := ⟨``Memory.HandoffWF, 1⟩

/-- Rule cited when a residual plain add does not have `[intTy t, intTy t] -> intTy t` shape. -/
def malformedResidualAddRule : RuleId := ⟨``MemoryInst.ResidualPlainAdd, 1⟩

/-! ### Typed environment lookup and residual-add view -/

/-- Type-checked lookup in an `SSAEnv` using `DecidableEq EarlyTy`. -/
def lookupTyped {slice : Slice} (env : EarlySSAEnv slice) (root : PlaceId) (ty : EarlyTy) :
    Option (SSARead EarlyTy (EarlyLowering slice).literal ty) :=
  match env root with
  | some ⟨ty', read⟩ =>
    if h : ty' = ty then some (h ▸ read) else none
  | none => none

theorem lookupTyped_eq_some_iff {slice : Slice} {env : EarlySSAEnv slice}
    {root : PlaceId} {ty : EarlyTy}
    {read : SSARead EarlyTy (EarlyLowering slice).literal ty} :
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

/-- Classify residual checks by the opcode and operand signature. The handoff
invariant permits a residual marker on an addition with a malformed signature. -/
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

/-! ### Live-in virtual local planning for multi-block CFGs -/

private def addFact (facts : List (PlaceId × EarlyTy)) (root : PlaceId) (ty : EarlyTy) :
    List (PlaceId × EarlyTy) :=
  (root, ty) :: facts.filter fun e => e.1 != root

private def removeFact (facts : List (PlaceId × EarlyTy)) (root : PlaceId) :
    List (PlaceId × EarlyTy) :=
  facts.filter fun e => e.1 != root

private def dedupFactsAux : List PlaceId → List (PlaceId × EarlyTy) → List (PlaceId × EarlyTy)
  | _, [] => []
  | seen, (r, ty) :: rest =>
    if seen.contains r then dedupFactsAux seen rest
    else (r, ty) :: dedupFactsAux (r :: seen) rest

private def dedupFacts (facts : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  dedupFactsAux [] facts

private def removeReadMoves {slice : Slice} (facts : List (PlaceId × EarlyTy))
    {ty : EarlyTy} : MemoryRead EarlyTy (EarlyLowering slice).literal ty → List (PlaceId × EarlyTy)
  | .move p =>
    match p.storage with
    | .virtual => removeFact facts p.logical.root
    | .materialized => facts
  | .copy _ | .literal _ => facts

private def removeArgsMoves {slice : Slice} (facts : List (PlaceId × EarlyTy)) :
    {types : List EarlyTy} → Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types →
    List (PlaceId × EarlyTy)
  | _, .nil => facts
  | _, .cons arg rest => removeArgsMoves (removeReadMoves facts arg) rest

private def removeOperandsMoves {slice : Slice} (facts : List (PlaceId × EarlyTy)) :
    List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)) → List (PlaceId × EarlyTy)
  | [] => facts
  | ⟨_, arg⟩ :: rest => removeOperandsMoves (removeReadMoves facts arg) rest

private def bindParamFacts (base : List (PlaceId × EarlyTy)) :
    List (Sigma (MemoryPlace EarlyTy)) → List (PlaceId × EarlyTy)
  | [] => base
  | ⟨ty, p⟩ :: rest =>
    let tail := bindParamFacts base rest
    match p.storage with
    | .virtual => addFact tail p.logical.root ty
    | .materialized => tail

private def stepInstFacts {slice : Slice} (facts : List (PlaceId × EarlyTy))
    (inst : MemoryInst (EarlyLowering slice)) : List (PlaceId × EarlyTy) :=
  match inst with
  | .bind (ty := ty) dst src | .assign (ty := ty) dst src =>
    let f0 := removeReadMoves facts src
    match dst.storage with
    | .virtual => addFact f0 dst.logical.root ty
    | .materialized => f0
  | .op (ty := ty) dst _ args _ _ =>
    let f0 := removeArgsMoves facts args
    match dst.storage with
    | .virtual => addFact f0 dst.logical.root ty
    | .materialized => f0
  | .addWithOverflow t dst flag lhs rhs =>
    let f0 := removeReadMoves (removeReadMoves facts lhs) rhs
    let f1 := match dst.storage with
      | .virtual => addFact f0 dst.logical.root (.scalar (.int t))
      | .materialized => f0
    match flag.storage with
    | .virtual => addFact f1 flag.logical.root (.scalar .bool)
    | .materialized => f1
  | .beginLifetime _ => facts
  | .endLifetime root => removeFact facts root
  | .destructure (ty := ty) src bindings =>
    let f0 := match src.storage with
      | .virtual =>
        if (EarlyLang slice).operands.isCopy ty then facts
        else removeFact facts src.logical.root
      | .materialized => facts
    bindings.foldl (fun acc (_, ⟨bty, dst⟩) =>
      match dst.storage with
      | .virtual => addFact acc dst.logical.root bty
      | .materialized => acc) f0
  | .call _ dst args _ =>
    let f0 := removeOperandsMoves facts args
    match dst with
    | none => f0
    | some ⟨ty, p⟩ =>
      match p.storage with
      | .virtual => addFact f0 p.logical.root ty
      | .materialized => f0

private def transferBlockFacts {slice : Slice} (block : EarlyMemBlock slice)
    (incoming : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  block.body.foldl (fun acc op => stepInstFacts acc op.instruction) incoming

private def transferEdgeFacts {slice : Slice} (pred : EarlyMemBlock slice)
    (targetId : BlockId) (predOut : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  match pred.ending with
  | .jump edge =>
    if edge.target == targetId then removeOperandsMoves predOut edge.arguments else predOut
  | .branch test yes no =>
    let f0 := removeReadMoves predOut test
    if yes.target == targetId && no.target == targetId then
      removeOperandsMoves (removeOperandsMoves f0 yes.arguments) no.arguments
    else if yes.target == targetId then
      removeOperandsMoves f0 yes.arguments
    else if no.target == targetId then
      removeOperandsMoves f0 no.arguments
    else f0
  | _ => predOut

private def intersectFacts (xs ys : List (PlaceId × EarlyTy)) : List (PlaceId × EarlyTy) :=
  xs.filter fun (r, ty) => ys.any fun (r', ty') => r == r' && ty == ty'

private def virtualParamsOf (params : List (Sigma (MemoryPlace EarlyTy))) :
    List (PlaceId × EarlyTy) :=
  dedupFacts (params.filterMap fun ⟨ty, p⟩ =>
    match p.storage with
    | .virtual => some (p.logical.root, ty)
    | .materialized => none)

private def computeReachableBlocks {slice : Slice} (graph : EarlyMemGraph slice) : List BlockId :=
  let nodes := graph.blocks.toList.map Block.id
  let edges := graph.blocks.toList.flatMap fun blk =>
    blk.ending.successors.map fun edge => (blk.id, edge.target)
  reachGraph nodes edges none graph.entry

private def iterateInFacts {slice : Slice} (graph : EarlyMemGraph slice)
    (reachable : List BlockId) :
    Nat → AList BlockId (Option (List (PlaceId × EarlyTy))) →
    AList BlockId (Option (List (PlaceId × EarlyTy)))
  | 0, table => table
  | fuel + 1, table =>
    let nextTable := graph.blocks.toList.map fun blk =>
      if blk.id == graph.entry then
        (blk.id, some (bindParamFacts [] blk.params))
      else if !reachable.contains blk.id then
        (blk.id, none)
      else
        let preds := graph.blocks.toList.filter fun pred =>
          reachable.contains pred.id &&
            pred.ending.successors.any fun e => e.target == blk.id
        let joined := preds.foldl (fun (acc : Option (List (PlaceId × EarlyTy))) pred =>
          match AList.lookup table pred.id with
          | none | some none => acc
          | some (some predIn) =>
            let predEdge := transferEdgeFacts pred blk.id (transferBlockFacts pred predIn)
            let predOut := bindParamFacts predEdge blk.params
            match acc with
            | none => some predOut
            | some cur => some (intersectFacts cur predOut)) none
        (blk.id, joined)
    if nextTable == table then table
    else iterateInFacts graph reachable fuel nextTable

/-- Per-block SSA parameter allocation plan computed before lowering block bodies. -/
structure BlockPlan (slice : Slice) where
  blockId : BlockId
  params : List (Sigma (SSAValue EarlyTy))
  /-- For non-entry blocks, the exact `(root, ty)` slot list parallel to `params`. -/
  virtSlots : List (PlaceId × EarlyTy)
  env : EarlySSAEnv slice

private def allocFreshParams (types : List EarlyTy) (nextReg : Nat) :
    List (Sigma (SSAValue EarlyTy)) × Nat :=
  match types with
  | [] => ([], nextReg)
  | ty :: rest =>
    let (tail, next') := allocFreshParams rest (nextReg + 1)
    (⟨ty, ⟨nextReg⟩⟩ :: tail, next')

private def envFromSlots {slice : Slice} :
    List (PlaceId × EarlyTy) → List (Sigma (SSAValue EarlyTy)) → EarlySSAEnv slice
  | [], _ => SSAEnv.empty
  | _, [] => SSAEnv.empty
  | (root, _) :: rRest, ⟨ty, v⟩ :: vRest =>
    (envFromSlots rRest vRest).set root ⟨ty, .value v⟩

private def buildBlockPlansAux {slice : Slice} (graph : EarlyMemGraph slice)
    (inTable : AList BlockId (Option (List (PlaceId × EarlyTy))))
    (blocks : List (EarlyMemBlock slice)) (nextReg : Nat) :
    List (BlockPlan slice) × Nat :=
  match blocks with
  | [] => ([], nextReg)
  | blk :: rest =>
    let (plan, nextReg₁) :=
      if blk.id == graph.entry then
        let (params, nr) := allocFreshParams (blk.params.map Sigma.fst) nextReg
        let env := SSAEnv.bindParams SSAEnv.empty blk.params
          (params.map fun p => ⟨p.1, .value p.2⟩)
        (⟨blk.id, params, [], env⟩, nr)
      else
        let paramVirts := virtualParamsOf blk.params
        let hasPred := graph.blocks.toList.any fun b =>
          b.ending.successors.any fun e => e.target == blk.id
        let extraVirts :=
          if !hasPred then []
          else
            match AList.lookup inTable blk.id with
            | some (some liveIn) =>
              dedupFacts (liveIn.filter fun (r, _) => !(paramVirts.any fun (r', _) => r' == r))
            | _ => []
        let slots := paramVirts ++ extraVirts
        let (params, nr) := allocFreshParams (slots.map Prod.snd) nextReg
        let env := envFromSlots slots params
        (⟨blk.id, params, slots, env⟩, nr)
    let (tailPlans, nextReg₂) := buildBlockPlansAux graph inTable rest nextReg₁
    (plan :: tailPlans, nextReg₂)

/-- Build the per-block SSA parameter plans and initial virtual renaming environments
for one function CFG. -/
def computeBlockPlans {slice : Slice} (locals : LocalTypes EarlyTy)
    (graph : EarlyMemGraph slice) : List (BlockPlan slice) × Nat :=
  let reachable := computeReachableBlocks graph
  let initTable := graph.blocks.toList.map fun blk =>
    if blk.id == graph.entry then (blk.id, some (bindParamFacts [] blk.params))
    else (blk.id, none)
  let fuel := graph.blocks.size * (locals.length + 2) + 2
  let inTable := iterateInFacts graph reachable fuel initTable
  buildBlockPlansAux graph inTable graph.blocks.toList 0

private def lookupPlan {slice : Slice} (plans : List (BlockPlan slice)) (id : BlockId) :
    Option (BlockPlan slice) :=
  plans.find? fun p => p.blockId == id

/-! ### Instruction, terminator, and block lowering -/

/-- Lower one `MemoryRead` into an immediately preceding `opLoads` list (at most one
`SSAInst.load` when materialized) and the resulting `SSARead`. -/
def lowerRead {slice : Slice} (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    {ty : EarlyTy} (mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty)
    (nextReg : Nat) :
    Except StageFailure
      (List (LocatedOp (SSAInst (EarlyLowering slice))) ×
        SSARead EarlyTy (EarlyLowering slice).literal ty × Nat) :=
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
        let v : SSAValue EarlyTy ty := ⟨nextReg⟩
        .ok ([⟨origin, .load v place.logical⟩], .value v, nextReg + 1)

/-- Lower typed `Args` left-to-right, collecting their operand loads in order. -/
def lowerArgs {slice : Slice} (origin : Origin) (env : EarlySSAEnv slice) :
    {types : List EarlyTy} →
    Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types → Nat →
    Except StageFailure
      (List (LocatedOp (SSAInst (EarlyLowering slice))) ×
        Args (SSARead EarlyTy (EarlyLowering slice).literal) types × Nat)
  | _, .nil, nextReg => .ok ([], .nil, nextReg)
  | _, .cons arg rest, nextReg => do
    let (l1, sArg, nr1) ← lowerRead (some origin) env arg nextReg
    let (l2, sRest, nr2) ← lowerArgs origin env rest nr1
    return (l1 ++ l2, .cons sArg sRest, nr2)

/-- Lower a sigma-typed operand list left-to-right, collecting their operand loads in order. -/
def lowerOperands {slice : Slice} (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice) :
    List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal)) → Nat →
    Except StageFailure
      (List (LocatedOp (SSAInst (EarlyLowering slice))) ×
        List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) × Nat)
  | [], nextReg => .ok ([], [], nextReg)
  | ⟨ty, arg⟩ :: rest, nextReg => do
    let (l1, sArg, nr1) ← lowerRead fallbackOrigin env arg nextReg
    let (l2, sRest, nr2) ← lowerOperands fallbackOrigin env rest nr1
    return (l1 ++ l2, ⟨ty, sArg⟩ :: sRest, nr2)

/-- Lower one destination write into `stores` (empty for virtual, singleton `.store`
for materialized) and the updated virtual renaming environment. -/
def lowerWrite {slice : Slice} (origin : Origin) (env : EarlySSAEnv slice)
    {ty : EarlyTy} (mDst : MemoryPlace EarlyTy ty)
    (sRead : SSARead EarlyTy (EarlyLowering slice).literal ty) :
    Except StageFailure (List (LocatedOp (SSAInst (EarlyLowering slice))) × EarlySSAEnv slice) :=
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
      (List (FieldId × Sigma (SSAValue EarlyTy)) ×
        List (LocatedOp (SSAInst (EarlyLowering slice))) × EarlySSAEnv slice × Nat)
  | [], nextReg => .ok ([], [], env, nextReg)
  | (field, ⟨ty, mDst⟩) :: rest, nextReg => do
    let sVal : SSAValue EarlyTy ty := ⟨nextReg⟩
    let (s1, envMid) ← lowerWrite origin env mDst (.value sVal)
    let (restBindings, s2, envFinal, nrFinal) ←
      lowerDestructureBindings origin envMid rest (nextReg + 1)
    return ((field, ⟨ty, sVal⟩) :: restBindings, s1 ++ s2, envFinal, nrFinal)

/-- Lower materialized parameter writes in `ParamStores` shape.
When `beginLife = true` (function entry), emits `[beginLifetime, store]`;
otherwise emits `[store]`. -/
def lowerParamStores {slice : Slice} (fallbackOrigin : Option Origin) (beginLife : Bool) :
    List (Sigma (MemoryPlace EarlyTy)) →
    List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) →
    Except StageFailure (List (LocatedOp (SSAInst (EarlyLowering slice))))
  | [], [] => .ok []
  | ⟨ty, mParam⟩ :: mRest, ⟨ty', sArg⟩ :: sRest =>
    if h : ty' = ty then
      match mParam.storage with
      | .virtual => lowerParamStores fallbackOrigin beginLife mRest sRest
      | .materialized =>
        match fallbackOrigin with
        | none => .error (.invalidInput invalidMemoryRule)
        | some origin => do
          let sArg' : SSARead EarlyTy (EarlyLowering slice).literal ty := h ▸ sArg
          let prefixOps : List (LocatedOp (SSAInst (EarlyLowering slice))) :=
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
    Except StageFailure (List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)))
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
      (List (LocatedOp (SSAInst (EarlyLowering slice))) ×
        CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) × Nat) := do
  let some mTarget := mGraph.blocks.find? (·.id == mEdge.target)
    | throw (.invalidInput invalidMemoryRule)
  let some targetPlan := lookupPlan plans mEdge.target
    | throw (.invalidInput invalidMemoryRule)
  let (opLoads, sArgReads, nextReg₁) ← lowerOperands fallbackOrigin env mEdge.arguments nextReg
  let stores ← lowerParamStores fallbackOrigin false mTarget.params sArgReads
  let sEdgeArgs ←
    if mEdge.target == mGraph.entry then
      if sArgReads.map Sigma.fst == targetPlan.params.map Sigma.fst then
        pure sArgReads
      else
        throw (.invalidInput invalidMemoryRule)
    else
      let envAfter := SSAEnv.bindParams env mTarget.params sArgReads
      gatherSlotArgs envAfter targetPlan.virtSlots
  return (opLoads ++ stores, ⟨mEdge.target, sEdgeArgs⟩, nextReg₁)

/-- Lower one Memory block terminator into `(sRem, sEnding, nextReg')`. -/
def lowerTerm {slice : Slice} (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    (mEnding : MemoryTerm (EarlyLowering slice)) (nextReg : Nat) :
    Except StageFailure
      (List (LocatedOp (SSAInst (EarlyLowering slice))) × EarlySSATerm slice × Nat) :=
  match mEnding with
  | .ret none => .ok ([], .ret none, nextReg)
  | .ret (some ⟨ty, mRead⟩) => do
    let (opLoads, sRead, nr) ← lowerRead fallbackOrigin env mRead nextReg
    return (opLoads, .ret (some ⟨ty, sRead⟩), nr)
  | .trap kind origin => .ok ([], .trap kind origin, nextReg)
  | .invalid => .error (.invalidInput invalidTerminatorRule)
  | .jump mEdge => do
    let (sRem, sEdge, nr) ← lowerEdge mGraph plans fallbackOrigin env mEdge nextReg
    return (sRem, .jump sEdge, nr)
  | .branch mTest mYes mNo => do
    let (testLoads, sTest, nr1) ← lowerRead fallbackOrigin env mTest nextReg
    let (yesPrefix, sYes, nr2) ← lowerEdge mGraph plans fallbackOrigin env mYes nr1
    let (noPrefix, sNo, nr3) ← lowerEdge mGraph plans fallbackOrigin env mNo nr2
    return (testLoads ++ yesPrefix ++ noPrefix, .branch sTest sYes sNo, nr3)

/-- Output of lowering a Memory block tail `(mBody, mEnding)` starting in the current SSA block.
Every residual plain addition splits into a trap block and a continuation block placed in
`extraBlocks`, leaving the current block ending with `addWithOverflow` + `.branch`. -/
structure LoweredSegment (slice : Slice) where
  body : List (LocatedOp (SSAInst (EarlyLowering slice)))
  ending : EarlySSATerm slice
  boundaryOrigins : List Origin
  extraBlocks : List (EarlySSABlock slice)
  nextReg : Nat
  nextBlock : Nat

/-- Structural lowering of a Memory block tail `(mBody, mEnding)` matching `SSAGraph.InstsLower`
by construction. -/
def lowerInsts {slice : Slice} (classes : AList PlaceId StorageClass)
    (mGraph : EarlyMemGraph slice) (plans : List (BlockPlan slice))
    (fallbackOrigin : Option Origin) (env : EarlySSAEnv slice)
    (mBody : List (LocatedOp (MemoryInst (EarlyLowering slice))))
    (mEnding : MemoryTerm (EarlyLowering slice))
    (nextReg nextBlock : Nat) :
    Except StageFailure (LoweredSegment slice) :=
  match mBody with
  | [] => do
    let (sRem, sEnding, nr) ← lowerTerm mGraph plans fallbackOrigin env mEnding nextReg
    return ⟨sRem, sEnding, [], [], nr, nextBlock⟩
  | ⟨mOrigin, mInst⟩ :: mPost =>
    match classifyResidualAdd mInst with
    | .malformed _ => .error (.invalidInput malformedResidualAddRule)
    | .residual t mDst mLhs mRhs _ _ addresses _ =>
      if !addresses.isEmpty then
        .error (.invalidInput malformedResidualAddRule)
      else do
        let (lhsLoads, sLhs, nr1) ← lowerRead (some mOrigin) env mLhs nextReg
        let (rhsLoads, sRhs, nr2) ← lowerRead (some mOrigin) env mRhs nr1
        let opLoads := lhsLoads ++ rhsLoads
        let sDst : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
        let contVal : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2 + 2⟩
        let trapId : BlockId := ⟨nextBlock⟩
        let contId : BlockId := ⟨nextBlock + 1⟩
        let (contStores, envCont) ←
          match mDst.storage with
          | .virtual =>
            if !mDst.logical.path.isEmpty then
              throw (.invalidInput invalidMemoryRule)
            else
              pure ([], env.set mDst.logical.root ⟨.scalar (.int t), .value contVal⟩)
          | .materialized =>
            pure ([⟨mOrigin, .store mDst.logical (.value contVal)⟩], env)
        let contSeg ← lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
          (nr2 + 3) (nextBlock + 2)
        let trapBlock : EarlySSABlock slice :=
          ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
        let contBlock : EarlySSABlock slice :=
          ⟨contId, [⟨.scalar (.int t), contVal⟩],
            contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
        let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩
        let guardTerm : EarlySSATerm slice :=
          .branch (.value sFlag) ⟨trapId, []⟩ ⟨contId, [⟨.scalar (.int t), .value sDst⟩]⟩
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
        let sDst : SSAValue EarlyTy ty := ⟨nr1⟩
        let (stores, env') ← lowerWrite mOrigin env mDst (.value sDst)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr1 + 1) nextBlock
        let sOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .op sDst op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
        return ⟨opLoads ++ [sOp] ++ stores ++ seg.body, seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .addWithOverflow t mDst mFlag mLhs mRhs => do
        let (lhsLoads, sLhs, nr1) ← lowerRead (some mOrigin) env mLhs nextReg
        let (rhsLoads, sRhs, nr2) ← lowerRead (some mOrigin) env mRhs nr1
        let sDst : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
        let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
        let (dstStores, envMid) ← lowerWrite mOrigin env mDst (.value sDst)
        let (flagStores, env') ← lowerWrite mOrigin envMid mFlag (.value sFlag)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr2 + 2) nextBlock
        let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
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
        let sAgg : SSAAggregate EarlyTy ty ←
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
        let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
          ⟨mOrigin, .destructure sAgg sBindings⟩
        return ⟨destrOp :: (stores ++ seg.body), seg.ending, seg.boundaryOrigins,
          seg.extraBlocks, seg.nextReg, seg.nextBlock⟩
      | .call callee mDst mArgs _ => do
        let (opLoads, sArgs, nr1) ← lowerOperands (some mOrigin) env mArgs nextReg
        let (sDst, stores, env', nr2) ←
          match mDst with
          | none => pure (none, [], env, nr1)
          | some ⟨ty, dstPlace⟩ =>
            let sVal : SSAValue EarlyTy ty := ⟨nr1⟩
            let (st, envNext) ← lowerWrite mOrigin env dstPlace (.value sVal)
            pure (some ⟨ty, sVal⟩, st, envNext, nr1 + 1)
        let seg ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
        let callOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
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
    let entryStores ←
      if mBlock.id == mGraph.entry then
        lowerParamStores fallback true mBlock.params
          (plan.params.map fun p => ⟨p.1, .value p.2⟩)
      else pure []
    let seg ← lowerInsts classes mGraph plans fallback plan.env
      mBlock.body mBlock.ending nextReg nextBlock
    let headBlock : EarlySSABlock slice :=
      ⟨mBlock.id, plan.params, entryStores ++ seg.body, seg.ending,
        mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
    let (restBlocks, nrFinal, nbFinal) ←
      lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock
    return (headBlock :: (seg.extraBlocks ++ restBlocks), nrFinal, nbFinal)

/-- Check that every virtual block parameter has empty path and distinct roots. -/
private def blockVirtualParamsOk (params : List (Sigma (MemoryPlace EarlyTy))) : Bool :=
  let virtRoots := params.filterMap fun ⟨_, p⟩ =>
    match p.storage with
    | .virtual => some p.logical.root
    | .materialized => none
  params.all (fun ⟨_, p⟩ => match p.storage with | .virtual => p.logical.path.isEmpty | .materialized => true) &&
  decide virtRoots.Nodup

/-- Check that no unguarded `SSAInst.op (.arithmetic (.plain .add))` in `sGraph` shares an
origin with any residual plain addition in `mGraph`. -/
private def noResidualAddOriginCollision {slice : Slice}
    (mGraph : EarlyMemGraph slice) (sGraph : EarlySSAGraph slice) : Bool :=
  let resOrigins := mGraph.blocks.toList.flatMap fun blk =>
    blk.body.filterMap fun op =>
      if hasResidualAddBool op.instruction then some op.origin else none
  sGraph.blocks.toList.all fun sBlk =>
    sBlk.body.all fun sOp =>
      match sOp.instruction with
      | @SSAInst.op _ _ (.arithmetic (.plain .add)) .. => !resOrigins.contains sOp.origin
      | _ => true

/-- Lower one function `(fn, mLocals, mGraph)` into `(fn, materializedLocals, sGraph)`. -/
def lowerFunction {slice : Slice} (storage : AList FnId (AList PlaceId StorageClass))
    (globalFallback : Option Origin)
    (entry : FnId × LocalTypes EarlyTy × EarlyMemGraph slice) :
    Except StageFailure (FnId × LocalTypes EarlyTy × EarlySSAGraph slice) := do
  let (fn, mLocals, mGraph) := entry
  let some classes := AList.lookup storage fn
    | throw (.invalidInput invalidMemoryRule)
  if !decide (mGraph.blocks.toList.map Block.id).Nodup then
    throw (.invalidInput invalidMemoryRule)
  if !mGraph.blocks.toList.all (fun b => blockVirtualParamsOk b.params) then
    throw (.invalidInput invalidMemoryRule)
  let matLocals := mLocals.filter fun (place, _) =>
    AList.lookup classes place == some .materialized
  let (plans, nextReg0) := computeBlockPlans mLocals mGraph
  let nextBlock0 := mGraph.blocks.toList.foldl (fun acc b => max acc (b.id.id + 1)) 0
  let fnFallback := (mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback)
  let (blocks, _, _) ← lowerBlocks classes mGraph plans fnFallback mGraph.blocks.toList nextReg0 nextBlock0
  let sGraph : EarlySSAGraph slice := ⟨mGraph.entry, blocks.toArray⟩
  if !noResidualAddOriginCollision mGraph sGraph then
    throw (.invalidInput malformedResidualAddRule)
  return (fn, matLocals, sGraph)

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

/-- Construct a typed SSA candidate and check its register formation. -/
def buildSSA {slice : Slice} {profile : Profile}
    (memory : EarlyMem slice profile) : Except StageFailure (EarlySSA slice profile) := do
  let globalFallback := memory.origins.head?
  let functions ← lowerFunctions memory.storage globalFallback memory.functions
  let ssa : EarlySSA slice profile :=
    { project := memory.project
      entry := memory.entry
      signatures := memory.signatures
      functions := functions
      layouts := memory.layouts
      mutableLocals := memory.mutableLocals
      declarations := memory.declarations }
  if ssa.checkRegisterFormation (language := EarlyLang slice) then
    return ssa
  else
    throw (.invalidInput invalidMemoryRule)

/-! ### Constructive list and `AList` helpers -/

private theorem alist_lookup_mem {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ} {v : α}
    (h : AList.lookup l k = some v) : (k, v) ∈ l := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup] at h
    by_cases heq : k' = k
    · subst heq
      simp only [↓reduceIte, Option.some.injEq] at h
      subst h
      exact List.mem_cons_self
    · simp only [heq, ↓reduceIte] at h
      exact List.mem_cons_of_mem _ (ih h)

private theorem alist_lookup_of_mem {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ} {v : α}
    (hnd : (List.map Prod.fst l).Nodup) (hmem : (k, v) ∈ l) : AList.lookup l k = some v := by
  induction l with
  | nil => cases hmem
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [List.map_cons, List.nodup_cons] at hnd
    rcases List.mem_cons.mp hmem with hhead | htail
    · rcases Prod.mk.inj hhead with ⟨rfl, rfl⟩
      simp [AList.lookup]
    · have hne : k' ≠ k := by
        intro heq
        subst heq
        exact hnd.1 (List.mem_map.mpr ⟨(k', v), htail, rfl⟩)
      simp only [AList.lookup, hne, ↓reduceIte]
      exact ih hnd.2 htail

private theorem alist_lookup_isSome_iff {κ α : Type} [DecidableEq κ] (l : AList κ α) (k : κ) :
    (AList.lookup l k).isSome = true ↔ ∃ v, (k, v) ∈ l := by
  induction l with
  | nil => simp [AList.lookup]
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.lookup]
    by_cases heq : k' = k
    · subst heq
      simp only [↓reduceIte, Option.isSome_some, true_iff]
      exact ⟨v', List.mem_cons_self⟩
    · simp only [heq, ↓reduceIte, ih]
      constructor
      · rintro ⟨v, hv⟩; exact ⟨v, List.mem_cons_of_mem _ hv⟩
      · rintro ⟨v, hv⟩
        rcases List.mem_cons.mp hv with hhd | htl
        · exact absurd (Prod.mk.inj hhd).1.symm heq
        · exact ⟨v, htl⟩

private theorem alist_lookup_mem_fst {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ}
    (h : (AList.lookup l k).isSome = true) : k ∈ List.map Prod.fst l := by
  obtain ⟨v, hv⟩ := (alist_lookup_isSome_iff l k).mp h
  exact List.mem_map.mpr ⟨(k, v), hv, rfl⟩

private theorem alist_erase_mem {κ α : Type} [DecidableEq κ] {l : AList κ α} {k : κ}
    {e : κ × α} (h : e ∈ AList.erase l k) : e ∈ l ∧ e.1 ≠ k := by
  induction l with
  | nil => cases h
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [AList.erase] at h
    by_cases heq : k' = k
    · simp only [heq, ↓reduceIte] at h
      obtain ⟨h1, h2⟩ := ih h
      exact ⟨List.mem_cons_of_mem _ h1, h2⟩
    · simp only [heq, ↓reduceIte] at h
      rcases List.mem_cons.mp h with rfl | htl
      · exact ⟨List.mem_cons_self, heq⟩
      · obtain ⟨h1, h2⟩ := ih htl
        exact ⟨List.mem_cons_of_mem _ h1, h2⟩

private theorem alist_erase_nodup {κ α : Type} [DecidableEq κ] {l : AList κ α} (k : κ)
    (hnd : (List.map Prod.fst l).Nodup) : (List.map Prod.fst (AList.erase l k)).Nodup := by
  induction l with
  | nil => exact List.nodup_nil
  | cons hd tl ih =>
    rcases hd with ⟨k', v'⟩
    simp only [List.map_cons, List.nodup_cons] at hnd
    simp only [AList.erase]
    by_cases heq : k' = k
    · simp only [heq, ↓reduceIte]
      exact ih hnd.2
    · simp only [heq, ↓reduceIte, List.map_cons, List.nodup_cons]
      refine ⟨?_, ih hnd.2⟩
      intro hmem
      obtain ⟨e, he, hf⟩ := List.mem_map.mp hmem
      exact hnd.1 (List.mem_map.mpr ⟨e, (alist_erase_mem he).1, hf⟩)

private theorem nodup_map_of_inj {α β : Type} {f : α → β} (hinj : Function.Injective f)
    {xs : List α} (hnd : xs.Nodup) : (xs.map f).Nodup := by
  induction xs with
  | nil => exact List.nodup_nil
  | cons a rest ih =>
    rcases List.nodup_cons.mp hnd with ⟨hnot, hrest⟩
    refine List.nodup_cons.mpr ⟨?_, ih hrest⟩
    intro hmem
    obtain ⟨b, hb, heq⟩ := List.mem_map.mp hmem
    exact hnot (hinj heq ▸ hb)

private theorem foldl_max_ge {α : Type} (f : α → Nat) (xs : List α) (init : Nat) :
    init ≤ xs.foldl (fun acc x => max acc (f x)) init := by
  induction xs generalizing init with
  | nil => exact Nat.le_refl init
  | cons a rest ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (Nat.le_max_left _ _) (ih _)

private theorem foldl_max_mem_le {α : Type} (f : α → Nat) (xs : List α) (init : Nat)
    {x : α} (hx : x ∈ xs) :
    f x ≤ xs.foldl (fun acc y => max acc (f y)) init := by
  induction xs generalizing init with
  | nil => cases hx
  | cons a rest ih =>
    simp only [List.foldl_cons]
    rcases List.mem_cons.mp hx with rfl | hrest
    · exact Nat.le_trans (Nat.le_max_right _ _) (foldl_max_ge f rest _)
    · exact ih _ hrest

private theorem foldl_mono {α : Type} (step : Nat → α → Nat)
    (hstep : ∀ acc x, acc ≤ step acc x) (xs : List α) (init : Nat) :
    init ≤ xs.foldl step init := by
  induction xs generalizing init with
  | nil => exact Nat.le_refl init
  | cons a rest ih =>
    simp only [List.foldl_cons]
    exact Nat.le_trans (hstep init a) (ih (step init a))

/-! ### Constructive bridge from `SSA.RegisterFormation` to `SSA.WF` -/

/-- `SSA.memoryView` preserves the exact origin list of `ssa`. -/
theorem ssa_memoryView_origins_eq {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    (ssa : SSA lang profile) :
    (ssa.memoryView (language := language)).origins = ssa.origins := by
  unfold Memory.origins SSA.origins CFG.origins
  conv => lhs; arg 2; whnf
  rw [List.flatMap_map, List.flatMap_map]
  congr 1
  funext fn
  rcases fn with ⟨fnId, locals, graph⟩
  dsimp only
  rw [Array.toList_map, List.flatMap_map]
  congr 1
  funext blk
  dsimp only
  rw [List.map_map]
  cases blk.ending <;> rfl

/-- Constructive bridge: any `SSA` satisfying `SSA.RegisterFormation`, project-bound
origins, and `DeclarationsWF` satisfies the full `SSA.WF` contract (including
`(ssa.memoryView).HandoffWF`). Zero `Classical.choice`. -/
theorem ssa_wf_of_registerFormation {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {ssa : SSA lang profile}
    (hReg : ssa.RegisterFormation (language := language))
    (hOrigins : ∀ origin ∈ ssa.origins, ∃ span, origin.lexical.Binds ssa.project span)
    (hDecl : DeclarationsWF ssa.declarations) :
    ssa.WF (language := language) := by
  refine ⟨hReg, ?_⟩
  rcases hReg with
    ⟨hFnNd, hSigNd, hLayNd, hMutNd, _, hEntryLook, _, _, hLayInv, hMutInv, hFns⟩
  have hFnNdSsa : (List.map Prod.fst ssa.functions).Nodup := by
    simpa [RegisterIR.normalize, List.map_map, Function.comp_def] using hFnNd
  have hEntryMemSsa : ssa.entry ∈ List.map Prod.fst ssa.functions := by
    have h := alist_lookup_mem_fst hEntryLook
    simpa [RegisterIR.normalize, List.map_map, Function.comp_def] using h
  -- Unpack the `RegisterFormation` guarantee for any `(fn, locals, graph) ∈ ssa.functions`.
  have hFnFormed : ∀ fn locals graph, (fn, locals, graph) ∈ ssa.functions →
      FunctionRegisterFormed language (RegisterIR.ssa ssa).normalize fn locals
        ⟨graph.entry, graph.blocks.toList.map fun blk =>
          ⟨blk.id, blk.params, blk.body, RegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩ := by
    intro fn locals graph hMem
    exact hFns (fn, locals, ⟨graph.entry, graph.blocks.toList.map fun blk =>
        ⟨blk.id, blk.params, blk.body, RegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩)
      (List.mem_map.mpr ⟨(fn, locals, graph), hMem, rfl⟩)
  -- Key helper: `registers` of a function in `memoryView` has `Nodup` roots, all `≥ base`,
  -- while every local in `locals` has `root.id < base`.
  have hRegRoots : ∀ (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
      (base : Nat)
      (hLocalNd : (List.map Prod.fst locals).Nodup)
      (hBaseGe : ∀ p ∈ locals, p.1.id < base)
      (hDefNd : (List.map Prod.fst (functionDefTable
        ⟨graph.entry, graph.blocks.toList.map fun blk =>
          ⟨blk.id, blk.params, blk.body, RegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩)).Nodup),
      let regs : LocalTypes language.operands.Ty := graph.blocks.toList.flatMap fun blk =>
        (blk.params.map fun p => (⟨base + p.2.id⟩, p.1)) ++
        (blk.body.flatMap fun op => match op.instruction with
          | .op (ty := ty) dst .. | .load (ty := ty) dst .. => [(⟨base + dst.id⟩, ty)]
          | .addWithOverflow t dst flag .. =>
            [(⟨base + dst.id⟩, lang.intTy t), (⟨base + flag.id⟩, lang.bool)]
          | .destructure _ bindings =>
            bindings.map fun (_, dst) => (⟨base + dst.2.id⟩, dst.1)
          | .call _ (some ⟨ty, dst⟩) _ => [(⟨base + dst.id⟩, ty)]
          | _ => [])
      (List.map Prod.fst (locals ++ regs)).Nodup := by
    intro locals graph base hLocalNd hBaseGe hDefNd regs
    have hMapEq : List.map Prod.fst regs =
        (List.map Prod.fst (functionDefTable
          ⟨graph.entry, graph.blocks.toList.map fun blk =>
            ⟨blk.id, blk.params, blk.body, RegTerminator.ofSSA blk.ending, blk.boundaryOrigins⟩⟩)).map
          fun id => (⟨base + id⟩ : PlaceId) := by
      unfold regs functionDefTable
      simp only [List.map_flatMap, List.flatMap_map, List.map_append, List.map_map]
      congr 1
      funext blk
      congr 1
      have hZip : ∀ (xs : List (LocatedOp (SSAInst lang))) (n : Nat),
          (xs.zipIdx n).flatMap (fun a =>
            List.map ((fun id => PlaceId.mk (base + id)) ∘ Prod.fst ∘
              fun x => (x.1, x.2, DefSite.mk blk.id (.inst a.2))) a.1.instruction.defs) =
          xs.flatMap (fun op => op.instruction.defs.map fun d => PlaceId.mk (base + d.1)) := by
        intro xs
        induction xs with
        | nil => intro _; rfl
        | cons op rest ih =>
          intro n
          simp only [List.zipIdx_cons, List.flatMap_cons]
          rw [ih (n + 1)]
          rfl
      have hInstDefs : ∀ inst : SSAInst lang,
          (match inst with
            | .op (ty := ty) dst .. | .load (ty := ty) dst .. => [(PlaceId.mk (base + dst.id), ty)]
            | .addWithOverflow t dst flag .. =>
              [(PlaceId.mk (base + dst.id), lang.intTy t), (PlaceId.mk (base + flag.id), lang.bool)]
            | .destructure _ bindings =>
              bindings.map fun (p : FieldId × Sigma (SSAValue language.operands.Ty)) =>
                (PlaceId.mk (base + p.2.2.id), p.2.1)
            | .call _ (some ⟨ty, dst⟩) _ => [(PlaceId.mk (base + dst.id), ty)]
            | _ => []).map Prod.fst =
          inst.defs.map (fun d => PlaceId.mk (base + d.1)) := by
        intro inst
        cases inst with
        | op _ _ _ _ => rfl
        | addWithOverflow _ _ _ _ _ => rfl
        | load _ _ => rfl
        | store _ _ => rfl
        | beginLifetime _ => rfl
        | endLifetime _ => rfl
        | destructure _ bindings => simp [SSAInst.defs, List.map_map, Function.comp_def]
        | call _ dst _ => cases dst <;> rfl
      rw [hZip blk.body 0]
      congr 1
      funext op
      exact hInstDefs op.instruction
    have hInj : Function.Injective (fun id : Nat => (⟨base + id⟩ : PlaceId)) := by
      intro a b hab
      have h1 := PlaceId.mk.inj hab
      omega
    have hRegsNd : (List.map Prod.fst regs).Nodup := by
      rw [hMapEq]
      exact nodup_map_of_inj hInj hDefNd
    rw [List.map_append]
    refine List.nodup_append.mpr ⟨hLocalNd, hRegsNd, ?_⟩
    intro r hrLoc r' hrReg hEq
    subst hEq
    obtain ⟨p, hpMem, rfl⟩ := List.mem_map.mp hrLoc
    have hLt := hBaseGe p hpMem
    rw [hMapEq] at hrReg
    obtain ⟨id, _, hid⟩ := List.mem_map.mp hrReg
    have hGe : base ≤ p.1.id := by
      rw [← hid]
      exact Nat.le_add_right base id
    omega
  -- Helper showing `base` computed by `BIR.registerView` is strictly above every local root ID.
  have hBaseAbove : ∀ (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang)
      (p : PlaceId × language.operands.Ty), p ∈ locals →
      p.1.id < graph.blocks.foldl (fun limit block =>
        block.body.foldl (fun limit op =>
          match op.instruction with
          | .beginLifetime root | .endLifetime root => max limit (root.id + 1)
          | _ => limit) limit)
        (List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals) := by
    intro locals graph p hp
    have h1 : p.1.id + 1 ≤
        List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals :=
      foldl_max_mem_le (fun e : PlaceId × language.operands.Ty => e.1.id + 1) locals 0 hp
    have h2 : List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals ≤
        graph.blocks.foldl (fun limit block =>
          block.body.foldl (fun limit op =>
            match op.instruction with
            | .beginLifetime root | .endLifetime root => max limit (root.id + 1)
            | _ => limit) limit)
          (List.foldl (fun limit (root, _) => max limit (root.id + 1)) 0 locals) := by
      rw [← Array.foldl_toList]
      refine foldl_mono _ (fun acc blk => ?_) graph.blocks.toList _
      refine foldl_mono _ (fun acc' op => ?_) blk.body _
      cases op.instruction <;> first | exact Nat.le_refl _ | exact Nat.le_max_left _ _
    omega
  -- Now prove each component of `(ssa.memoryView (language := language)).HandoffWF`.
  refine ⟨?hTables, ?hEntry, ?hOrig, ?hLayWF, hDecl, ?hMut⟩
  case hTables =>
    refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
    · -- `(map Prod.fst view.functions).Nodup`
      have hEq : List.map Prod.fst (ssa.memoryView (language := language)).functions =
          List.map Prod.fst ssa.functions := by
        conv => lhs; arg 2; whnf
        simp [List.map_map]
      rw [hEq]; exact hFnNdSsa
    · -- `(map Prod.fst view.signatures).Nodup`
      exact hSigNd
    · -- `(map Prod.fst view.storage).Nodup`
      have hEq : List.map Prod.fst (ssa.memoryView (language := language)).storage =
          List.map Prod.fst ssa.functions := by
        conv => lhs; arg 2; whnf
        simp [List.map_map]
      rw [hEq]; exact hFnNdSsa
    · -- `(map Prod.fst view.layouts).Nodup`
      exact hLayNd
    · -- `∀ fn classes, (fn, classes) ∈ view.storage → (map Prod.fst classes).Nodup`
      intro fn classes hMem
      conv at hMem => arg 1; whnf
      rw [List.map_map] at hMem
      obtain ⟨⟨fn', locals, graph⟩, hFnMem, hEq⟩ := List.mem_map.mp hMem
      rcases Prod.mk.inj hEq with ⟨rfl, rfl⟩
      have hF := hFnFormed fn' locals graph hFnMem
      obtain ⟨hLocalNd, _, _, _, _, _, hDefNd, _, _⟩ := hF
      have hKeysEq : ∀ regs : LocalTypes language.operands.Ty,
          List.map Prod.fst
            (List.map (fun (p : PlaceId × language.operands.Ty) => (p.1, StorageClass.materialized)) locals ++
              List.map (fun (p : PlaceId × language.operands.Ty) => (p.1, StorageClass.virtual)) regs) =
          List.map Prod.fst (locals ++ regs) := by
        intro regs
        simp [List.map_append, List.map_map, Function.comp_def]
      rw [hKeysEq]
      exact hRegRoots locals graph _ hLocalNd (hBaseAbove locals graph) hDefNd
    · -- `∀ fn layouts, (fn, layouts) ∈ view.layouts → (map Prod.fst layouts).Nodup`
      intro fn layouts hMem
      exact (hLayInv (fn, layouts) hMem).1
    · -- `∀ fn locals graph, (fn, locals, graph) ∈ view.functions → ...`
      intro fn vLocals vGraph hMem
      conv at hMem => arg 1; whnf
      rw [List.map_map] at hMem
      obtain ⟨⟨fn', locals, graph⟩, hFnMem, hEq⟩ := List.mem_map.mp hMem
      rcases Prod.mk.inj hEq with ⟨rfl, hPair⟩
      rcases Prod.mk.inj hPair with ⟨rfl, rfl⟩
      have hF := hFnFormed fn' locals graph hFnMem
      obtain ⟨hLocalNd, _, hNodesNd, sig, hSigLook, ⟨entryBlk, hEntryBlkMem, hEntryBlkId, hEntryParams⟩,
        hDefNd, _, hBlks⟩ := hF
      dsimp only at hEntryBlkId
      refine ⟨?_, ?_, ?_⟩
      · exact hRegRoots locals graph _ hLocalNd (hBaseAbove locals graph) hDefNd
      · -- `CFG.WF`
        refine ⟨?_, ?_, ?_⟩
        · have hIds : ∀ (f : SSABlock lang → MemoryBlock lang), (∀ b, (f b).id = b.id) →
              (graph.blocks.map f).toList.map Block.id =
              (graph.blocks.toList.map fun blk =>
                Block.mk blk.id blk.params blk.body (RegTerminator.ofSSA blk.ending) blk.boundaryOrigins).map Block.id := by
            intro f hf
            rw [Array.toList_map, List.map_map, List.map_map]
            congr 1; funext b; exact hf b
          rw [hIds _ (fun _ => rfl)]; exact hNodesNd
        · obtain ⟨origEntry, hOrigMem, hOrigEq⟩ := List.mem_map.mp hEntryBlkMem
          rw [Array.toList_map]
          refine ⟨_, List.mem_map.mpr ⟨origEntry, hOrigMem, rfl⟩, ?_⟩
          rw [← hOrigEq] at hEntryBlkId
          exact hEntryBlkId
        · intro vBlk hvBlk edge hedge
          rw [Array.toList_map] at hvBlk
          obtain ⟨sBlk, hsBlk, rfl⟩ := List.mem_map.mp hvBlk
          have hBlkForm := hBlks
            ⟨sBlk.id, sBlk.params, sBlk.body, RegTerminator.ofSSA sBlk.ending, sBlk.boundaryOrigins⟩
            (List.mem_map.mpr ⟨sBlk, hsBlk, rfl⟩)
          have hSucc : ∃ sEdge ∈ (RegTerminator.ofSSA sBlk.ending).successors,
              edge.target = sEdge.target ∧ edge.arguments.map Sigma.fst = sEdge.arguments.map Sigma.fst := by
            cases he : sBlk.ending with
            | jump e =>
              rw [he] at hedge
              simp only [Terminator.successors, List.mem_singleton] at hedge
              rcases hedge with rfl
              exact ⟨e, by simp [RegTerminator.ofSSA, RegTerminator.successors], rfl,
                by simp only [List.map_map]; rfl⟩
            | branch test yes no =>
              rw [he] at hedge
              simp only [Terminator.successors, List.mem_cons, List.not_mem_nil, or_false] at hedge
              rcases hedge with rfl | rfl
              · exact ⟨yes, by simp [RegTerminator.ofSSA, RegTerminator.successors], rfl,
                  by simp only [List.map_map]; rfl⟩
              · exact ⟨no, by simp [RegTerminator.ofSSA, RegTerminator.successors], rfl,
                  by simp only [List.map_map]; rfl⟩
            | ret _ => rw [he] at hedge; cases hedge
            | trap _ _ => rw [he] at hedge; cases hedge
            | invalid => rw [he] at hedge; cases hedge
          obtain ⟨sEdge, hsEdge, hTgtEq, hArgsEq⟩ := hSucc
          obtain ⟨normTgt, hNormTgtMem, hNormTgtId, hNormArgs⟩ := hBlkForm.1 sEdge hsEdge
          obtain ⟨sTgt, hsTgtMem, hsTgtEq⟩ := List.mem_map.mp hNormTgtMem
          rw [Array.toList_map]
          refine ⟨_, List.mem_map.mpr ⟨sTgt, hsTgtMem, rfl⟩, ?_, ?_⟩
          · rw [hTgtEq, ← hNormTgtId, ← hsTgtEq]
          · rw [hArgsEq, hNormArgs, ← hsTgtEq]
            simp [List.map_map]
      · -- `SignatureMatches`
        refine ⟨sig, hSigLook, ?_, ?_⟩
        · obtain ⟨origEntry, hOrigMem, hOrigEq⟩ := List.mem_map.mp hEntryBlkMem
          rw [Array.toList_map]
          refine ⟨_, List.mem_map.mpr ⟨origEntry, hOrigMem, rfl⟩, ?_, ?_⟩
          · rw [← hOrigEq] at hEntryBlkId; exact hEntryBlkId
          · rw [← hEntryParams, ← hOrigEq]
            simp [List.map_map]
        · intro vBlk hvBlk
          rw [Array.toList_map] at hvBlk
          obtain ⟨sBlk, hsBlk, rfl⟩ := List.mem_map.mp hvBlk
          have hBlkForm := hBlks
            ⟨sBlk.id, sBlk.params, sBlk.body, RegTerminator.ofSSA sBlk.ending, sBlk.boundaryOrigins⟩
            (List.mem_map.mpr ⟨sBlk, hsBlk, rfl⟩)
          obtain ⟨_, hEndForm, _, _, hBodyForm⟩ := hBlkForm
          refine ⟨?_, ?_⟩
          · cases he : sBlk.ending with
            | ret opt =>
              rw [he] at hEndForm
              cases opt with
              | none => exact hEndForm
              | some p => exact hEndForm
            | invalid => rw [he] at hEndForm; exact hEndForm
            | jump _ | branch _ _ _ | trap _ _ => trivial
          · intro vOp hvOp
            obtain ⟨sOp, hsOp, rfl⟩ := List.mem_map.mp hvOp
            obtain ⟨idx, hZipMem⟩ : ∃ idx, (sOp, idx) ∈ sBlk.body.zipIdx := by
              obtain ⟨i, hi, hget⟩ := List.getElem_of_mem hsOp
              exact ⟨i, List.mem_iff_getElem.mpr ⟨i, by simp [hi], by simp [hget]⟩⟩
            have hInstOk := (hBodyForm (sOp, idx) hZipMem).1
            cases hi : sOp.instruction with
            | call callee dst args =>
              letI := language.typeDecidableEq
              rw [hi] at hInstOk
              simp only [instLocalOk, Bool.and_eq_true] at hInstOk
              have hCallOk : (match AList.lookup ssa.signatures callee with
                | none => false
                | some calleeSig =>
                  decide (args.map Sigma.fst = calleeSig.parameters) &&
                  decide (dst.map Sigma.fst = calleeSig.result)) = true := hInstOk.2
              cases hLook : AList.lookup ssa.signatures callee with
              | none => rw [hLook] at hCallOk; cases hCallOk
              | some cSig =>
                rw [hLook] at hCallOk
                simp only [Bool.and_eq_true, decide_eq_true_eq] at hCallOk
                refine ⟨cSig, hLook, ?_, ?_⟩
                · simp only [List.map_map]; exact hCallOk.1
                · cases dst with
                  | none => exact hCallOk.2
                  | some p => exact hCallOk.2
            | op _ _ _ _ | addWithOverflow _ _ _ _ _ | load _ _ | store _ _
            | beginLifetime _ | endLifetime _ | destructure _ _ =>
              trivial
  case hEntry =>
    have hEq : List.map Prod.fst (ssa.memoryView (language := language)).functions =
        List.map Prod.fst ssa.functions := by
      conv => lhs; arg 2; whnf
      simp [List.map_map]
    rw [hEq]; exact hEntryMemSsa
  case hOrig =>
    intro origin ho
    rw [ssa_memoryView_origins_eq (language := language) ssa] at ho
    exact hOrigins origin ho
  case hLayWF =>
    intro table hTable slot hSlot
    obtain ⟨_, locals, graph, _, hSlots⟩ := hLayInv table hTable
    obtain ⟨_, _, _, hwf⟩ := hSlots slot hSlot
    exact hwf
  case hMut =>
    -- Prove `MutableLocalsWF view.functions view.mutableLocals` by induction over the
    -- `views.foldl` that prepends synthetic virtual register lists onto `ssa.mutableLocals`.
    have hInit : MutableLocalsWF (ssa.memoryView (language := language)).functions ssa.mutableLocals := by
      refine ⟨hMutNd, fun fn roots hMem => ?_⟩
      obtain ⟨normLocals, normGraph, hLook, hRoots⟩ := hMutInv (fn, roots) hMem
      have hPairMem := alist_lookup_mem hLook
      obtain ⟨⟨fn', locals, graph⟩, hFnMem, hEq⟩ := List.mem_map.mp hPairMem
      rcases Prod.mk.inj hEq with ⟨rfl, hPair⟩
      rcases Prod.mk.inj hPair with ⟨rfl, _⟩
      have hViewFn : ∃ regs body, (fn', locals ++ regs, body) ∈ (ssa.memoryView (language := language)).functions := by
        conv => arg 1; intro regs; arg 1; intro body; arg 1; whnf
        rw [List.map_map]
        exact ⟨_, _, List.mem_map.mpr ⟨(fn', locals, graph), hFnMem, rfl⟩⟩
      obtain ⟨regs, body, hViewMem⟩ := hViewFn
      refine ⟨locals ++ regs, body, hViewMem, fun root hRoot => ?_⟩
      obtain ⟨ty, hTy⟩ := (alist_lookup_isSome_iff locals root).mp (hRoots root hRoot)
      exact ⟨ty, List.mem_append_left _ hTy⟩
    -- Helper: folding register-mutability updates preserves `MutableLocalsWF`.
    have hFold :
        ∀ (vs : List ((FnId × LocalTypes language.operands.Ty × MemoryGraph lang) ×
            (FnId × AList PlaceId StorageClass) × (FnId × List PlaceId)))
          (table : AList FnId (List PlaceId)),
          (∀ v ∈ vs, ∃ locals graph,
            (v.2.2.1, locals, graph) ∈ (ssa.memoryView (language := language)).functions ∧
            ∀ r ∈ v.2.2.2, ∃ ty, (r, ty) ∈ locals) →
          MutableLocalsWF (ssa.memoryView (language := language)).functions table →
          MutableLocalsWF (ssa.memoryView (language := language)).functions
            (vs.foldl (fun tbl (_, _, fn, regs) =>
              if regs.isEmpty then tbl
              else (fn, regs ++ (AList.lookup tbl fn).getD []) :: AList.erase tbl fn) table) := by
      intro vs
      induction vs with
      | nil => intro table _ hwf; exact hwf
      | cons v rest ih =>
        intro table hvs hwf
        rcases v with ⟨vFn, vStor, fn, regs⟩
        simp only [List.foldl_cons]
        refine ih _ (fun w hw => hvs w (List.mem_cons_of_mem _ hw)) ?_
        cases hEmp : regs.isEmpty
        · simp only [Bool.false_eq_true, ↓reduceIte]
          refine ⟨?_, ?_⟩
          · simp only [List.map_cons, List.nodup_cons]
            refine ⟨?_, alist_erase_nodup fn hwf.1⟩
            intro hmem
            obtain ⟨e, he, hf⟩ := List.mem_map.mp hmem
            exact (alist_erase_mem he).2 hf
          · intro fn' roots' hMem'
            rcases List.mem_cons.mp hMem' with hHd | hTl
            · rcases Prod.mk.inj hHd with ⟨rfl, rfl⟩
              obtain ⟨locals, graph, hFnMem, hRegsIn⟩ := hvs (vFn, vStor, fn', regs) List.mem_cons_self
              refine ⟨locals, graph, hFnMem, fun r hr => ?_⟩
              rcases List.mem_append.mp hr with hrReg | hrOld
              · exact hRegsIn r hrReg
              · cases hOldLook : AList.lookup table fn' with
                | none => simp [hOldLook] at hrOld
                | some oldRoots =>
                  simp only [hOldLook, Option.getD_some] at hrOld
                  obtain ⟨locals', graph', hFnMem', hOldIn⟩ := hwf.2 fn' oldRoots (alist_lookup_mem hOldLook)
                  have hViewFnNd : (List.map Prod.fst (ssa.memoryView (language := language)).functions).Nodup := by
                    have hEq : List.map Prod.fst (ssa.memoryView (language := language)).functions =
                        List.map Prod.fst ssa.functions := by
                      conv => lhs; arg 2; whnf
                      simp [List.map_map]
                    rw [hEq]; exact hFnNdSsa
                  have hSameFn : (locals', graph') = (locals, graph) := by
                    have h1 := alist_lookup_of_mem hViewFnNd hFnMem'
                    have h2 := alist_lookup_of_mem hViewFnNd hFnMem
                    exact Option.some.inj (h1.symm.trans h2)
                  rcases Prod.mk.inj hSameFn with ⟨rfl, rfl⟩
                  exact hOldIn r hrOld
            · exact hwf.2 fn' roots' (alist_erase_mem hTl).1
        · exact hwf
    conv => arg 2; whnf
    refine hFold _ ssa.mutableLocals (fun v hv => ?_) hInit
    refine ⟨v.1.2.1, v.1.2.2, ?_, ?_⟩
    · obtain ⟨⟨fn, locals, graph⟩, hFnMem, rfl⟩ := List.mem_map.mp hv
      conv => arg 1; whnf
      rw [List.map_map]
      exact List.mem_map.mpr ⟨(fn, locals, graph), hFnMem, rfl⟩
    · obtain ⟨⟨fn, locals, graph⟩, _, rfl⟩ := List.mem_map.mp hv
      intro r hr
      dsimp only at hr ⊢
      obtain ⟨pair, hpMem, rfl⟩ := List.mem_map.mp hr
      exact ⟨pair.2, List.mem_append_right _ hpMem⟩

/-! ### Unconditional `SSA.RegisterFormation`, `PreservesOrigins`, `SSA.WF`, and `mutableLocals` -/

/-- Every successful `buildSSA` output satisfies `SSA.RegisterFormation` unconditionally. -/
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
      exact (SSA.checkRegisterFormation_eq_true_iff _).mp hCheck
    · cases hOk

/-- Helper: every origin emitted by `lowerRead` equals the supplied `fallbackOrigin`. -/
private theorem lowerRead_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {ty : EarlyTy}
    {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty} {nextReg' : Nat}
    (h : lowerRead fallbackOrigin env mRead nextReg = .ok (ops, sRead, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  unfold lowerRead at h
  cases mRead with
  | literal _ =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
  | copy p | move p =>
    cases hst : p.storage with
    | virtual =>
      simp only [hst] at h
      split at h
      · cases h
      · cases hlook : lookupTyped env p.logical.root ty with
        | none => simp [hlook] at h
        | some sr =>
          simp only [hlook] at h
          rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
          intro _ hmem; cases hmem
    | materialized =>
      simp only [hst] at h
      cases hfb : fallbackOrigin with
      | none => simp [hfb] at h
      | some o =>
        simp only [hfb] at h
        rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_singleton.mp hmem with rfl
        exact ⟨o, rfl, rfl⟩

private theorem lowerArgs_origins {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {types : List EarlyTy}
    {args : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : Args (SSARead EarlyTy (EarlyLowering slice).literal) types} {nextReg' : Nat}
    (h : lowerArgs origin env args nextReg = .ok (ops, sArgs, nextReg')) :
    ∀ op ∈ ops, op.origin = origin := by
  induction args generalizing nextReg ops nextReg' with
  | nil =>
    simp only [lowerArgs] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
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
        rcases h with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · obtain ⟨o, hEq, hOp⟩ := lowerRead_origins h1 op hL
          exact hOp.trans (Option.some.inj hEq).symm
        · exact ih h2 op hR

private theorem lowerOperands_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {args : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerOperands fallbackOrigin env args nextReg = .ok (ops, sArgs, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  induction args generalizing nextReg ops sArgs nextReg' with
  | nil =>
    simp only [lowerOperands] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro _ hmem; cases hmem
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
        rcases h with ⟨rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · exact lowerRead_origins h1 op hL
        · exact ih h2 op hR

private theorem lowerWrite_origins {slice : Slice} {origin : Origin} {env : EarlySSAEnv slice}
    {ty : EarlyTy} {mDst : MemoryPlace EarlyTy ty}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    (h : lowerWrite origin env mDst sRead = .ok (stores, env')) :
    ∀ op ∈ stores, op.origin = origin := by
  unfold lowerWrite at h
  cases hst : mDst.storage with
  | virtual =>
    simp only [hst] at h
    split at h
    · cases h
    · rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
      intro _ hmem; cases hmem
  | materialized =>
    simp only [hst] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    intro op hmem
    rcases List.mem_singleton.mp hmem with rfl
    rfl

private theorem lowerDestructureBindings_origins {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {bindings : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {nextReg : Nat} {sBindings : List (FieldId × Sigma (SSAValue EarlyTy))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    {nextReg' : Nat}
    (h : lowerDestructureBindings origin env bindings nextReg = .ok (sBindings, stores, env', nextReg')) :
    ∀ op ∈ stores, op.origin = origin := by
  induction bindings generalizing env nextReg sBindings stores env' nextReg' with
  | nil =>
    simp only [lowerDestructureBindings] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨_, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    intro _ hmem; cases hmem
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
        rcases h with ⟨_, rfl, _⟩
        intro op hmem
        rcases List.mem_append.mp hmem with hL | hR
        · exact lowerWrite_origins h1 op hL
        · exact ih h2 op hR

private theorem lowerParamStores_origins {slice : Slice} {fallbackOrigin : Option Origin}
    {beginLife : Bool} {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (h : lowerParamStores fallbackOrigin beginLife mParams sArgs = .ok stores) :
    ∀ op ∈ stores, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  induction mParams generalizing fallbackOrigin sArgs stores with
  | nil =>
    cases sArgs with
    | nil =>
      simp only [lowerParamStores] at h
      cases Except.ok.inj h
      intro _ hmem; cases hmem
    | cons _ _ => simp [lowerParamStores] at h
  | cons mp mRest ih =>
    cases sArgs with
    | nil => simp [lowerParamStores] at h
    | cons sa sRest =>
      rcases mp with ⟨ty, mParam⟩
      rcases sa with ⟨ty', sArg⟩
      simp only [lowerParamStores] at h
      split at h
      · cases hst : mParam.storage with
        | virtual =>
          simp only [hst] at h
          exact ih h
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
              intro op hmem
              rcases List.mem_append.mp hmem with hL | hR
              · cases beginLife with
                | true =>
                  simp only [↓reduceIte, List.mem_cons, List.not_mem_nil, or_false] at hL
                  rcases hL with rfl | rfl <;> exact ⟨o, rfl, rfl⟩
                | false =>
                  simp only [Bool.false_eq_true, ↓reduceIte, List.mem_singleton] at hL
                  rcases hL with rfl; exact ⟨o, rfl, rfl⟩
              · exact ih h2 op hR
      · cases h

private theorem lowerEdge_origins {slice : Slice} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {nextReg : Nat} {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sEdge : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg = .ok (ops, sEdge, nextReg')) :
    ∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o := by
  unfold lowerEdge at h
  cases hTgt : mGraph.blocks.find? (·.id == mEdge.target) with
  | none => simp [hTgt] at h
  | some mTarget =>
    simp only [hTgt, bind, Except.bind] at h
    cases hPlan : lookupPlan plans mEdge.target with
    | none => simp [hPlan] at h
    | some targetPlan =>
      simp only [hPlan] at h
      cases hOps : lowerOperands fallbackOrigin env mEdge.arguments nextReg with
      | error e => simp [hOps] at h
      | ok rOps =>
        rcases rOps with ⟨opLoads, sArgReads, nr1⟩
        simp only [hOps] at h
        cases hSt : lowerParamStores fallbackOrigin false mTarget.params sArgReads with
        | error e => simp [hSt] at h
        | ok stores =>
          simp only [hSt] at h
          have hSplit : ops = opLoads ++ stores := by
            split at h
            · split at h
              · simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                exact h.1.symm
              · cases h
            · cases hG : gatherSlotArgs (SSAEnv.bindParams env mTarget.params sArgReads) targetPlan.virtSlots with
              | error e => simp [hG] at h
              | ok sEdgeArgs =>
                simp only [hG, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                exact h.1.symm
          subst hSplit
          intro op hmem
          rcases List.mem_append.mp hmem with hL | hR
          · exact lowerOperands_origins hOps op hL
          · exact lowerParamStores_origins hSt op hR

private theorem lowerTerm_origins {slice : Slice} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))} {sEnding : EarlySSATerm slice}
    {nextReg' : Nat}
    (h : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg = .ok (ops, sEnding, nextReg')) :
    (∀ op ∈ ops, ∃ o, fallbackOrigin = some o ∧ op.origin = o) ∧
    sEnding.origins = mEnding.origins := by
  unfold lowerTerm at h
  cases mEnding with
  | ret opt =>
    cases opt with
    | none =>
      rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
      rcases Prod.mk.inj h2 with ⟨rfl, _⟩
      exact ⟨fun _ hm => (List.not_mem_nil hm).elim, rfl⟩
    | some p =>
      rcases p with ⟨ty, mRead⟩
      simp only [bind, Except.bind] at h
      cases hr : lowerRead fallbackOrigin env mRead nextReg with
      | error e => simp [hr] at h
      | ok r =>
        rcases r with ⟨opLoads, sRead, nr⟩
        simp only [hr, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        exact ⟨lowerRead_origins hr, rfl⟩
  | trap kind origin =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, rfl⟩
  | invalid => cases h
  | jump mEdge =>
    simp only [bind, Except.bind] at h
    cases he : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg with
    | error e => simp [he] at h
    | ok r =>
      rcases r with ⟨sRem, sEdge, nr⟩
      simp only [he, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
      rcases h with ⟨rfl, rfl, _⟩
      exact ⟨lowerEdge_origins he, rfl⟩
  | branch mTest mYes mNo =>
    simp only [bind, Except.bind] at h
    cases ht : lowerRead fallbackOrigin env mTest nextReg with
    | error e => simp [ht] at h
    | ok rt =>
      rcases rt with ⟨testLoads, sTest, nr1⟩
      simp only [ht] at h
      cases hy : lowerEdge mGraph plans fallbackOrigin env mYes nr1 with
      | error e => simp [hy] at h
      | ok ry =>
        rcases ry with ⟨yesPrefix, sYes, nr2⟩
        simp only [hy] at h
        cases hn : lowerEdge mGraph plans fallbackOrigin env mNo nr2 with
        | error e => simp [hn] at h
        | ok rn =>
          rcases rn with ⟨noPrefix, sNo, nr3⟩
          simp only [hn, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, rfl, _⟩
          refine ⟨fun op hm => ?_, rfl⟩
          rcases List.mem_append.mp hm with hLY | hN
          · rcases List.mem_append.mp hLY with hT | hY
            · exact lowerRead_origins ht op hT
            · exact lowerEdge_origins hy op hY
          · exact lowerEdge_origins hn op hN

private def segmentOrigins {slice : Slice} (seg : LoweredSegment slice) : List Origin :=
  seg.body.map LocatedOp.origin ++ seg.boundaryOrigins ++ seg.ending.origins ++
    seg.extraBlocks.flatMap fun blk =>
      blk.body.map LocatedOp.origin ++ blk.boundaryOrigins ++ blk.ending.origins

private theorem segmentOrigins_prepend {slice : Slice} {mOrigin : Origin}
    {mInst : MemoryInst (EarlyLowering slice)}
    {mPost : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {fallbackOrigin : Option Origin}
    {preOps : List (LocatedOp (SSAInst (EarlyLowering slice)))} {preBound : List Origin}
    {seg' : LoweredSegment slice}
    (hPreOps : ∀ op ∈ preOps, op.origin = mOrigin)
    (hPreBound : ∀ o ∈ preBound, o = mOrigin)
    (hWitness : mOrigin ∈ preOps.map LocatedOp.origin ∨ mOrigin ∈ preBound)
    (ihBack : ∀ o ∈ segmentOrigins seg',
      o ∈ mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o)
    (ihFwd : ∀ o, o ∈ mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg') :
    let seg : LoweredSegment slice :=
      ⟨preOps ++ seg'.body, seg'.ending, preBound ++ seg'.boundaryOrigins,
        seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩
    (∀ o ∈ segmentOrigins seg,
      o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o) ∧
    (∀ o, o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg) := by
  intro seg
  have liftBack : ∀ o, o ∈ segmentOrigins seg' →
      o ∈ (⟨mOrigin, mInst⟩ :: mPost).map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o := by
    intro o ho
    rcases ihBack o ho with hP | hE | hF
    · exact .inl (List.mem_cons_of_mem _ hP)
    · exact .inr (.inl hE)
    · exact .inr (.inr hF)
  have liftFwd : ∀ o, o ∈ segmentOrigins seg' → o ∈ segmentOrigins seg := by
    intro o ho
    unfold segmentOrigins at ho ⊢
    simp only [seg, List.map_append, List.mem_append] at ho ⊢
    rcases ho with ((h1 | h2) | h3) | h4
    · exact .inl (.inl (.inl (.inr h1)))
    · exact .inl (.inl (.inr (.inr h2)))
    · exact .inl (.inr h3)
    · exact .inr h4
  constructor
  · intro o ho
    unfold segmentOrigins at ho
    simp only [seg, List.map_append, List.mem_append] at ho
    rcases ho with ((((hPO | hB) | (hPB | hBO)) | hEnd) | hEx)
    · obtain ⟨op, hop, rfl⟩ := List.mem_map.mp hPO
      exact .inl (by rw [hPreOps op hop]; exact List.mem_cons_self)
    · exact liftBack o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hB)))
    · exact .inl (by rw [hPreBound o hPB]; exact List.mem_cons_self)
    · exact liftBack o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hBO)))
    · exact liftBack o (List.mem_append_left _ (List.mem_append_right _ hEnd))
    · exact liftBack o (List.mem_append_right _ hEx)
  · intro o ho
    rcases ho with hBody | hEndO
    · rcases List.mem_cons.mp hBody with rfl | hTail
      · unfold segmentOrigins
        simp only [seg, List.map_append, List.mem_append]
        rcases hWitness with hW | hW
        · exact .inl (.inl (.inl (.inl hW)))
        · exact .inl (.inl (.inr (.inl hW)))
      · exact liftFwd o (ihFwd o (.inl hTail))
    · exact liftFwd o (ihFwd o (.inr hEndO))

private theorem lowerInsts_origins {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mBody : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg nextBlock : Nat}
    {seg : LoweredSegment slice}
    (h : lowerInsts classes mGraph plans fallbackOrigin env mBody mEnding nextReg nextBlock = .ok seg) :
    (∀ o ∈ segmentOrigins seg,
      o ∈ mBody.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o) ∧
    (∀ o, o ∈ mBody.map LocatedOp.origin ∨ o ∈ mEnding.origins → o ∈ segmentOrigins seg) := by
  induction mBody generalizing env nextReg nextBlock seg with
  | nil =>
    simp only [lowerInsts, bind, Except.bind] at h
    cases ht : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg with
    | error e => simp [ht] at h
    | ok r =>
      rcases r with ⟨sRem, sEnding, nr⟩
      simp only [ht, pure, Except.pure, Except.ok.injEq] at h
      subst h
      obtain ⟨hOps, hEnd⟩ := lowerTerm_origins ht
      constructor
      · intro o ho
        simp only [segmentOrigins, List.flatMap_nil, List.append_nil, List.mem_append] at ho
        rcases ho with hBody | hEndO
        · obtain ⟨op, hop, rfl⟩ := List.mem_map.mp hBody
          obtain ⟨o', hfb, heq⟩ := hOps op hop
          exact .inr (.inr (heq ▸ hfb))
        · exact .inr (.inl (hEnd ▸ hEndO))
      · intro o ho
        rcases ho with hNil | hEndO
        · cases hNil
        · simp only [segmentOrigins, List.flatMap_nil, List.append_nil, List.mem_append]
          exact .inr (hEnd.symm ▸ hEndO)
  | cons hd mPost ih =>
    rcases hd with ⟨mOrigin, mInst⟩
    simp only [lowerInsts] at h
    cases hCls : classifyResidualAdd mInst with
    | malformed _ =>
      rw [hCls] at h; cases h
    | residual t mDst mLhs mRhs op checks addresses hRes =>
      rw [hCls] at h
      dsimp only at h
      split at h
      · cases h
      · simp only [bind, Except.bind] at h
        cases hl : lowerRead (some mOrigin) env mLhs nextReg with
        | error e => simp [hl] at h
        | ok rl =>
          rcases rl with ⟨lhsLoads, sLhs, nr1⟩
          simp only [hl] at h
          cases hr : lowerRead (some mOrigin) env mRhs nr1 with
          | error e => simp [hr] at h
          | ok rr =>
            rcases rr with ⟨rhsLoads, sRhs, nr2⟩
            simp only [hr] at h
            have hContRes : ∃ (contStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
                (envCont : EarlySSAEnv slice),
                (∀ x ∈ contStores, x.origin = mOrigin) ∧
                (do
                  let contSeg ← lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
                    (nr2 + 3) (nextBlock + 2)
                  let trapBlock : EarlySSABlock slice :=
                    ⟨⟨nextBlock⟩, [], [], .trap .overflow mOrigin, []⟩
                  let contBlock : EarlySSABlock slice :=
                    ⟨⟨nextBlock + 1⟩, [⟨.scalar (.int t), ⟨nr2 + 2⟩⟩],
                      contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
                  let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                    ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                  let guardTerm : EarlySSATerm slice :=
                    .branch (.value ⟨nr2 + 1⟩) ⟨⟨nextBlock⟩, []⟩ ⟨⟨nextBlock + 1⟩, [⟨.scalar (.int t), .value ⟨nr2⟩⟩]⟩
                  return (⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                    trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
              cases hst : mDst.storage with
              | virtual =>
                simp only [hst] at h
                split at h
                · cases h
                · exact ⟨[], env.set mDst.logical.root ⟨.scalar (.int t), .value ⟨nr2 + 2⟩⟩,
                    fun _ hm => (List.not_mem_nil hm).elim, h⟩
              | materialized =>
                simp only [hst] at h
                exact ⟨[⟨mOrigin, .store mDst.logical (.value ⟨nr2 + 2⟩)⟩], env,
                  fun x hx => by rcases List.mem_singleton.mp hx with rfl; rfl, h⟩
            obtain ⟨contStores, envCont, hContStoreOrig, h⟩ := hContRes
            simp only [bind, Except.bind] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
                (nr2 + 3) (nextBlock + 2) with
            | error e => simp [hSeg] at h
            | ok contSeg =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              have liftCont : ∀ o, o ∈ segmentOrigins contSeg →
                  o ∈ mOrigin :: mPost.map LocatedOp.origin ∨ o ∈ mEnding.origins ∨ fallbackOrigin = some o := by
                intro o ho
                rcases ihBack o ho with hP | hE | hF
                · exact .inl (List.mem_cons_of_mem _ hP)
                · exact .inr (.inl hE)
                · exact .inr (.inr hF)
              constructor
              · intro o ho
                simp only [segmentOrigins, List.flatMap_cons, List.map_append, List.map_cons,
                  List.map_nil, Terminator.origins, List.append_nil, List.mem_append,
                  List.mem_singleton] at ho
                rcases ho with (((hL | hR) | rfl) | hTrap | (((hCS | hCB) | hCBO) | hCE) | hRest)
                · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hL
                  obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hl op' hop'
                  exact .inl (by rw [hOp, ← Option.some.inj hEq]; exact List.mem_cons_self)
                · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hR
                  obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op' hop'
                  exact .inl (by rw [hOp, ← Option.some.inj hEq]; exact List.mem_cons_self)
                · exact .inl List.mem_cons_self
                · rcases hTrap with hNil | rfl
                  · cases hNil
                  · exact .inl List.mem_cons_self
                · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hCS
                  exact .inl (by rw [hContStoreOrig op' hop']; exact List.mem_cons_self)
                · exact liftCont o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hCB)))
                · exact liftCont o (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hCBO)))
                · exact liftCont o (List.mem_append_left _ (List.mem_append_right _ hCE))
                · exact liftCont o (List.mem_append_right _ hRest)
              · intro o ho
                simp only [segmentOrigins, List.flatMap_cons, List.map_append, List.map_cons,
                  List.map_nil, Terminator.origins, List.append_nil, List.mem_append,
                  List.mem_singleton]
                rcases ho with hBody | hEndO
                · rcases List.mem_cons.mp hBody with rfl | hTail
                  · exact .inl (.inr rfl)
                  · have hCSeg := ihFwd o (.inl hTail)
                    simp only [segmentOrigins, List.mem_append] at hCSeg
                    rcases hCSeg with ((h1 | h2) | h3) | h4
                    · exact .inr (.inr (.inl (.inl (.inl (.inr h1)))))
                    · exact .inr (.inr (.inl (.inl (.inr h2))))
                    · exact .inr (.inr (.inl (.inr h3)))
                    · exact .inr (.inr (.inr h4))
                · have hCSeg := ihFwd o (.inr hEndO)
                  simp only [segmentOrigins, List.mem_append] at hCSeg
                  rcases hCSeg with ((h1 | h2) | h3) | h4
                  · exact .inr (.inr (.inl (.inl (.inl (.inr h1)))))
                  · exact .inr (.inr (.inl (.inl (.inr h2))))
                  · exact .inr (.inr (.inl (.inr h3)))
                  · exact .inr (.inr (.inr h4))
    | other hNotRes =>
      rw [hCls] at h
      dsimp only at h
      cases mInst with
      | bind mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              have hPre : ∀ op ∈ opLoads ++ stores, op.origin = mOrigin := by
                intro op hop
                rcases List.mem_append.mp hop with hL | hR
                · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · exact lowerWrite_origins hw op hR
              have hWit : mOrigin ∈ (opLoads ++ stores).map LocatedOp.origin ∨
                  mOrigin ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []) := by
                cases opLoads with
                | nil =>
                  cases stores with
                  | nil => exact .inr (by simp)
                  | cons st _ => exact .inl (List.mem_map.mpr ⟨st, List.mem_cons_self, hPre st List.mem_cons_self⟩)
                | cons ld _ => exact .inl (List.mem_map.mpr ⟨ld, List.mem_cons_self, hPre ld List.mem_cons_self⟩)
              have hDrop : ∀ o ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []), o = mOrigin := by
                intro o ho
                split at ho
                · exact List.mem_singleton.mp ho
                · cases ho
              simpa only [List.append_assoc] using
                segmentOrigins_prepend (mInst := .bind mDst mSrc) hPre hDrop
                  hWit ihBack ihFwd
      | assign mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              have hPre : ∀ op ∈ opLoads ++ stores, op.origin = mOrigin := by
                intro op hop
                rcases List.mem_append.mp hop with hL | hR
                · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr op hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · exact lowerWrite_origins hw op hR
              have hWit : mOrigin ∈ (opLoads ++ stores).map LocatedOp.origin ∨
                  mOrigin ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []) := by
                cases opLoads with
                | nil =>
                  cases stores with
                  | nil => exact .inr (by simp)
                  | cons st _ => exact .inl (List.mem_map.mpr ⟨st, List.mem_cons_self, hPre st List.mem_cons_self⟩)
                | cons ld _ => exact .inl (List.mem_map.mpr ⟨ld, List.mem_cons_self, hPre ld List.mem_cons_self⟩)
              have hDrop : ∀ o ∈ (if opLoads.isEmpty && stores.isEmpty then [mOrigin] else []), o = mOrigin := by
                intro o ho
                split at ho
                · exact List.mem_singleton.mp ho
                · cases ho
              simpa only [List.append_assoc] using
                segmentOrigins_prepend (mInst := .assign mDst mSrc) hPre hDrop
                  hWit ihBack ihFwd
      | op mDst op mArgs checks addresses =>
        simp only [bind, Except.bind] at h
        cases ha : lowerArgs mOrigin env mArgs nextReg with
        | error e => simp [ha] at h
        | ok ra =>
          rcases ra with ⟨opLoads, sArgs, nr1⟩
          simp only [ha] at h
          cases hw : lowerWrite mOrigin env mDst (.value ⟨nr1⟩) with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr1 + 1) nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨ihBack, ihFwd⟩ := ih hSeg
              let sOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                ⟨mOrigin, .op ⟨nr1⟩ op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
              have hPre : ∀ x ∈ opLoads ++ [sOp] ++ stores, x.origin = mOrigin := by
                intro x hx
                rcases List.mem_append.mp hx with hLS | hSt
                · rcases List.mem_append.mp hLS with hL | hS
                  · exact lowerArgs_origins ha x hL
                  · rcases List.mem_singleton.mp hS with rfl; rfl
                · exact lowerWrite_origins hw x hSt
              have hWit : mOrigin ∈ (opLoads ++ [sOp] ++ stores).map LocatedOp.origin ∨ mOrigin ∈ [] :=
                .inl (List.mem_map.mpr ⟨sOp, List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self), rfl⟩)
              simpa only [List.append_assoc, List.nil_append] using
                segmentOrigins_prepend (mInst := .op mDst op mArgs checks addresses) (preBound := [])
                  hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd
      | addWithOverflow t mDst mFlag mLhs mRhs =>
        simp only [bind, Except.bind] at h
        cases hl : lowerRead (some mOrigin) env mLhs nextReg with
        | error e => simp [hl] at h
        | ok rl =>
          rcases rl with ⟨lhsLoads, sLhs, nr1⟩
          simp only [hl] at h
          cases hr : lowerRead (some mOrigin) env mRhs nr1 with
          | error e => simp [hr] at h
          | ok rr =>
            rcases rr with ⟨rhsLoads, sRhs, nr2⟩
            simp only [hr] at h
            split at h
            · cases h
            · rename_i _ rw1 hw1
              rcases rw1 with ⟨dstStores, envMid⟩
              split at h
              · cases h
              · rename_i _ rw2 hw2
                rcases rw2 with ⟨flagStores, env'⟩
                cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr2 + 2) nextBlock with
                | error e => simp [hSeg] at h
                | ok seg' =>
                  simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
                  subst h
                  obtain ⟨ihBack, ihFwd⟩ := ih hSeg
                  let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                    ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                  have hPre : ∀ x ∈ lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores, x.origin = mOrigin := by
                    intro x hx
                    rcases List.mem_append.mp hx with h1 | hF
                    · rcases List.mem_append.mp h1 with h2 | hD
                      · rcases List.mem_append.mp h2 with h3 | hA
                        · rcases List.mem_append.mp h3 with hL | hR
                          · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hl x hL
                            exact hOp.trans (Option.some.inj hEq).symm
                          · obtain ⟨o', hEq, hOp⟩ := lowerRead_origins hr x hR
                            exact hOp.trans (Option.some.inj hEq).symm
                        · rcases List.mem_singleton.mp hA with rfl; rfl
                      · exact lowerWrite_origins hw1 x hD
                    · exact lowerWrite_origins hw2 x hF
                  have hWit : mOrigin ∈ (lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores).map LocatedOp.origin ∨
                      mOrigin ∈ [] :=
                    .inl (List.mem_map.mpr ⟨addOp,
                      List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self)), rfl⟩)
                  have hRes := segmentOrigins_prepend (mInst := .addWithOverflow t mDst mFlag mLhs mRhs)
                    (preBound := []) hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd
                  simp only [addOp, List.append_assoc, List.nil_append] at hRes ⊢
                  exact hRes
      | beginLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .beginLifetime place) (preOps := []) (preBound := [mOrigin])
                  (fun _ hm => (List.not_mem_nil hm).elim) (fun _ hm => List.mem_singleton.mp hm)
                  (.inr List.mem_cons_self) ihBack ihFwd
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .beginLifetime place)
                  (preOps := [⟨mOrigin, .beginLifetime place⟩]) (preBound := [])
                  (fun _ hm => by rcases List.mem_singleton.mp hm with rfl; rfl)
                  (fun _ hm => (List.not_mem_nil hm).elim)
                  (.inl List.mem_cons_self) ihBack ihFwd
      | endLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin
              (fun p => if p = place then none else env p) mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .endLifetime place) (preOps := []) (preBound := [mOrigin])
                  (fun _ hm => (List.not_mem_nil hm).elim) (fun _ hm => List.mem_singleton.mp hm)
                  (.inr List.mem_cons_self) ihBack ihFwd
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              simpa only [List.nil_append, List.cons_append] using
                segmentOrigins_prepend (mInst := .endLifetime place)
                  (preOps := [⟨mOrigin, .endLifetime place⟩]) (preBound := [])
                  (fun _ hm => by rcases List.mem_singleton.mp hm with rfl; rfl)
                  (fun _ hm => (List.not_mem_nil hm).elim)
                  (.inl List.mem_cons_self) ihBack ihFwd
      | @destructure ty mSrc mBindings =>
        simp only [bind, Except.bind] at h
        have hAggRes : ∃ sAgg : SSAAggregate EarlyTy ty,
            (do
              let (sBindings, stores, env', nr1) ← lowerDestructureBindings mOrigin env mBindings nextReg
              let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
              let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
              return (⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
          cases hst : mSrc.storage with
          | virtual =>
            simp only [hst] at h
            split at h
            · cases h
            · cases hlk : lookupTyped env mSrc.logical.root ty with
              | none => simp [hlk] at h
              | some sr =>
                simp only [hlk] at h
                cases sr with
                | literal _ => cases h
                | value v => exact ⟨.register v, h⟩
          | materialized =>
            simp only [hst] at h
            exact ⟨.materialized mSrc.logical, h⟩
        obtain ⟨sAgg, h⟩ := hAggRes
        simp only [bind, Except.bind] at h
        cases hDb : lowerDestructureBindings mOrigin env mBindings nextReg with
        | error e => simp [hDb] at h
        | ok rDb =>
          rcases rDb with ⟨sBindings, stores, env', nr1⟩
          simp only [hDb] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
            have hPre : ∀ x ∈ destrOp :: stores, x.origin = mOrigin := by
              intro x hx
              rcases List.mem_cons.mp hx with rfl | hS
              · rfl
              · exact lowerDestructureBindings_origins hDb x hS
            simpa only [List.cons_append, List.nil_append] using
              segmentOrigins_prepend (mInst := .destructure mSrc mBindings) (preOps := destrOp :: stores)
                (preBound := []) hPre (fun _ hm => (List.not_mem_nil hm).elim)
                (.inl List.mem_cons_self) ihBack ihFwd
      | call callee mDst mArgs checks =>
        simp only [bind, Except.bind] at h
        cases hOps : lowerOperands (some mOrigin) env mArgs nextReg with
        | error e => simp [hOps] at h
        | ok rOps =>
          rcases rOps with ⟨opLoads, sArgs, nr1⟩
          simp only [hOps] at h
          have hDstRes : ∃ (sDst : Option (Sigma (SSAValue EarlyTy)))
              (stores : List (LocatedOp (SSAInst (EarlyLowering slice))))
              (env' : EarlySSAEnv slice) (nr2 : Nat),
              (∀ x ∈ stores, x.origin = mOrigin) ∧
              (do
                let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
                let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
                return (⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases mDst with
            | none => exact ⟨none, [], env, nr1, fun _ hm => (List.not_mem_nil hm).elim, h⟩
            | some p =>
              rcases p with ⟨ty, dstPlace⟩
              cases hw : lowerWrite mOrigin env dstPlace (.value ⟨nr1⟩) with
              | error e => simp [hw] at h
              | ok rw' =>
                rcases rw' with ⟨st, envNext⟩
                simp only [hw] at h
                exact ⟨some ⟨ty, ⟨nr1⟩⟩, st, envNext, nr1 + 1, lowerWrite_origins hw, h⟩
          obtain ⟨sDst, stores, env', nr2, hDstOrig, h⟩ := hDstRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨ihBack, ihFwd⟩ := ih hSeg
            let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
            have hPre : ∀ x ∈ opLoads ++ [callOp] ++ stores, x.origin = mOrigin := by
              intro x hx
              rcases List.mem_append.mp hx with hLC | hSt
              · rcases List.mem_append.mp hLC with hL | hC
                · obtain ⟨o', hEq, hOp⟩ := lowerOperands_origins hOps x hL
                  exact hOp.trans (Option.some.inj hEq).symm
                · rcases List.mem_singleton.mp hC with rfl; rfl
              · exact hDstOrig x hSt
            have hWit : mOrigin ∈ (opLoads ++ [callOp] ++ stores).map LocatedOp.origin ∨ mOrigin ∈ [] :=
              .inl (List.mem_map.mpr ⟨callOp, List.mem_append_left _ (List.mem_append_right _ List.mem_cons_self), rfl⟩)
            simpa only [List.append_assoc, List.nil_append] using
              segmentOrigins_prepend (mInst := .call callee mDst mArgs checks) (preBound := [])
                hPre (fun _ hm => (List.not_mem_nil hm).elim) hWit ihBack ihFwd

private theorem blockFallbackOrigin_mem {slice : Slice} {globalFallback : Option Origin}
    {mBlock : EarlyMemBlock slice} {o : Origin}
    (h : blockFallbackOrigin globalFallback mBlock = some o) :
    o ∈ (mBlock.body.map LocatedOp.origin ++ mBlock.boundaryOrigins ++ mBlock.ending.origins) ∨
      globalFallback = some o := by
  unfold blockFallbackOrigin at h
  cases h1 : mBlock.boundaryOrigins with
  | cons b _ =>
    simp only [h1, List.head?_cons, Option.orElse_some, Option.some.injEq] at h
    subst h
    exact .inl (by simp)
  | nil =>
    simp only [h1, List.head?_nil, Option.orElse_none] at h
    cases h2 : mBlock.body with
    | cons op _ =>
      simp only [h2, List.head?_cons, Option.map_some, Option.orElse_some, Option.some.injEq] at h
      subst h
      exact .inl (by simp)
    | nil =>
      simp only [h2, List.head?_nil, Option.map_none, Option.orElse_none] at h
      cases h3 : mBlock.ending.origins with
      | cons e _ =>
        simp only [h3, List.head?_cons, Option.orElse_some, Option.some.injEq] at h
        subst h
        exact .inl (by simp)
      | nil =>
        simp only [h3, List.head?_nil, Option.orElse_none] at h
        exact .inr h

private theorem lowerBlocks_origins {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {globalFallback : Option Origin}
    {mBlocks : List (EarlyMemBlock slice)} {nextReg nextBlock : Nat}
    {sBlocks : List (EarlySSABlock slice)} {nr nb : Nat}
    (h : lowerBlocks classes mGraph plans globalFallback mBlocks nextReg nextBlock = .ok (sBlocks, nr, nb)) :
    (∀ o ∈ sBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins),
      o ∈ mBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins) ∨
      globalFallback = some o) ∧
    (∀ o ∈ mBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins),
      o ∈ sBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins)) := by
  induction mBlocks generalizing nextReg nextBlock sBlocks nr nb with
  | nil =>
    simp only [lowerBlocks] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, _⟩
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons mBlock rest ih =>
    simp only [lowerBlocks, bind, Except.bind] at h
    cases hp : lookupPlan plans mBlock.id with
    | none => simp [hp] at h
    | some plan =>
      simp only [hp] at h
      have hEntryRes : ∃ entryStores,
          (∀ op ∈ entryStores, ∃ o, blockFallbackOrigin globalFallback mBlock = some o ∧ op.origin = o) ∧
          (do
            let seg ← lowerInsts classes mGraph plans (blockFallbackOrigin globalFallback mBlock)
              plan.env mBlock.body mBlock.ending nextReg nextBlock
            let headBlock : EarlySSABlock slice :=
              ⟨mBlock.id, plan.params, entryStores ++ seg.body, seg.ending,
                mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
            let (restBlocks, nrFinal, nbFinal) ←
              lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock
            return (headBlock :: (seg.extraBlocks ++ restBlocks), nrFinal, nbFinal)) = .ok (sBlocks, nr, nb) := by
        split at h
        · split at h
          · cases h
          · rename_i entryStores he
            exact ⟨entryStores, lowerParamStores_origins he, h⟩
        · exact ⟨[], fun _ hm => (List.not_mem_nil hm).elim, h⟩
      obtain ⟨entryStores, hEntryOrig, h⟩ := hEntryRes
      simp only [bind, Except.bind] at h
      cases hSeg : lowerInsts classes mGraph plans (blockFallbackOrigin globalFallback mBlock)
          plan.env mBlock.body mBlock.ending nextReg nextBlock with
      | error e => simp [hSeg] at h
      | ok seg =>
        simp only [hSeg] at h
        cases hRest : lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock with
        | error e => simp [hRest] at h
        | ok rRest =>
          rcases rRest with ⟨restBlocks, nrF, nbF⟩
          simp only [hRest, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, _⟩
          obtain ⟨segBack, segFwd⟩ := lowerInsts_origins hSeg
          obtain ⟨restBack, restFwd⟩ := ih hRest
          have liftSeg : ∀ o, o ∈ segmentOrigins seg →
              o ∈ mBlock.body.map LocatedOp.origin ++ mBlock.boundaryOrigins ++ mBlock.ending.origins ∨
              globalFallback = some o := by
            intro o ho
            rcases segBack o ho with hB | hE | hFb
            · exact .inl (List.mem_append_left _ (List.mem_append_left _ hB))
            · exact .inl (List.mem_append_right _ hE)
            · exact blockFallbackOrigin_mem hFb
          constructor
          · intro o ho
            rw [List.flatMap_cons, List.flatMap_append, List.map_append] at ho
            rw [List.flatMap_cons, List.mem_append]
            have hIn : o ∈ entryStores.map LocatedOp.origin ∨ o ∈ mBlock.boundaryOrigins ∨
                o ∈ segmentOrigins seg ∨
                o ∈ restBlocks.flatMap (fun b => b.body.map LocatedOp.origin ++ b.boundaryOrigins ++ b.ending.origins) := by
              simp only [List.mem_append] at ho
              rcases ho with ((((hES | hSB) | (hMBO | hSBO)) | hSEnd) | (hEx | hR))
              · exact .inl hES
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_left _ hSB)))))
              · exact .inr (.inl hMBO)
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_left _ (List.mem_append_right _ hSBO)))))
              · exact .inr (.inr (.inl (List.mem_append_left _ (List.mem_append_right _ hSEnd))))
              · exact .inr (.inr (.inl (List.mem_append_right _ hEx)))
              · exact .inr (.inr (.inr hR))
            rcases hIn with hES | hMBO | hSegO | hR
            · obtain ⟨op', hop', rfl⟩ := List.mem_map.mp hES
              obtain ⟨o', hFb, hOp⟩ := hEntryOrig op' hop'
              rcases blockFallbackOrigin_mem (hOp ▸ hFb) with hMB | hGF
              · exact .inl (.inl hMB)
              · exact .inr hGF
            · exact .inl (.inl (List.mem_append_left _ (List.mem_append_right _ hMBO)))
            · rcases liftSeg o hSegO with hMB | hGF
              · exact .inl (.inl hMB)
              · exact .inr hGF
            · rcases restBack o hR with hRM | hGF
              · exact .inl (.inr hRM)
              · exact .inr hGF
          · intro o ho
            simp only [List.flatMap_cons, List.flatMap_append, List.map_append, List.mem_append] at ho ⊢
            rcases ho with (((hMB | hMBO) | hME) | hRM)
            · have hS := segFwd o (.inl hMB)
              simp only [segmentOrigins, List.mem_append] at hS
              rcases hS with ((h1 | h2) | h3) | h4
              · exact .inl (.inl (.inl (.inr h1)))
              · exact .inl (.inl (.inr (.inr h2)))
              · exact .inl (.inr h3)
              · exact .inr (.inl h4)
            · exact .inl (.inl (.inr (.inl hMBO)))
            · have hS := segFwd o (.inr hME)
              simp only [segmentOrigins, List.mem_append] at hS
              rcases hS with ((h1 | h2) | h3) | h4
              · exact .inl (.inl (.inl (.inr h1)))
              · exact .inl (.inl (.inr (.inr h2)))
              · exact .inl (.inr h3)
              · exact .inr (.inl h4)
            · exact .inr (.inr (restFwd o hRM))

private theorem lowerFunction_origins {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {fn : FnId} {mLocals : LocalTypes EarlyTy} {mGraph : EarlyMemGraph slice}
    {fn' : FnId} {sLocals : LocalTypes EarlyTy} {sGraph : EarlySSAGraph slice}
    (h : lowerFunction storage globalFallback (fn, mLocals, mGraph) = .ok (fn', sLocals, sGraph)) :
    fn' = fn ∧
    (∀ o ∈ sGraph.origins Terminator.origins,
      o ∈ mGraph.origins Terminator.origins ∨ globalFallback = some o) ∧
    (∀ o ∈ mGraph.origins Terminator.origins, o ∈ sGraph.origins Terminator.origins) := by
  unfold lowerFunction at h
  cases hcls : AList.lookup storage fn with
  | none => simp [hcls] at h
  | some classes =>
    simp only [hcls, bind, Except.bind] at h
    split at h
    · cases h
    · split at h
      · cases h
      · split at h
        · cases h
        · rename_i blocks nr nb hb
          split at h
          · cases h
          · simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
            rcases h with ⟨rfl, rfl, rfl⟩
            obtain ⟨hBack, hFwd⟩ := lowerBlocks_origins hb
            refine ⟨rfl, ?_, ?_⟩
            · intro o ho
              unfold CFG.origins at ho ⊢
              rcases hBack o ho with hM | hFnFb
              · exact .inl hM
              · cases hHead : mGraph.origins Terminator.origins with
                | nil =>
                  simp only [hHead, List.head?_nil, Option.orElse_none] at hFnFb
                  exact .inr hFnFb
                | cons o0 _ =>
                  simp only [hHead, List.head?_cons, Option.orElse_some, Option.some.injEq] at hFnFb
                  subst hFnFb
                  exact .inl (by unfold CFG.origins at hHead; rw [hHead]; exact List.mem_cons_self)
            · intro o ho
              unfold CFG.origins at ho ⊢
              exact hFwd o ho

private theorem lowerFunctions_origins {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {mFns : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice)}
    {sFns : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)}
    (h : lowerFunctions storage globalFallback mFns = .ok sFns) :
    (∀ o ∈ sFns.flatMap (fun f => f.2.2.origins Terminator.origins),
      o ∈ mFns.flatMap (fun f => f.2.2.origins Terminator.origins) ∨ globalFallback = some o) ∧
    (∀ o ∈ mFns.flatMap (fun f => f.2.2.origins Terminator.origins),
      o ∈ sFns.flatMap (fun f => f.2.2.origins Terminator.origins)) := by
  induction mFns generalizing sFns with
  | nil =>
    simp only [lowerFunctions] at h
    cases Except.ok.inj h
    exact ⟨fun _ hm => (List.not_mem_nil hm).elim, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons hd rest ih =>
    rcases hd with ⟨fn, mLocals, mGraph⟩
    simp only [lowerFunctions, bind, Except.bind] at h
    cases h1 : lowerFunction storage globalFallback (fn, mLocals, mGraph) with
    | error e => simp [h1] at h
    | ok lf =>
      rcases lf with ⟨fn', sLocals, sGraph⟩
      simp only [h1] at h
      cases h2 : lowerFunctions storage globalFallback rest with
      | error e => simp [h2] at h
      | ok tail =>
        simp only [h2, pure, Except.pure, Except.ok.injEq] at h
        subst h
        obtain ⟨_, hBack1, hFwd1⟩ := lowerFunction_origins h1
        obtain ⟨hBack2, hFwd2⟩ := ih h2
        constructor
        · intro o ho
          simp only [List.flatMap_cons, List.mem_append] at ho ⊢
          rcases ho with hL | hR
          · rcases hBack1 o hL with hM | hGF
            · exact .inl (.inl hM)
            · exact .inr hGF
          · rcases hBack2 o hR with hM | hGF
            · exact .inl (.inr hM)
            · exact .inr hGF
        · intro o ho
          simp only [List.flatMap_cons, List.mem_append] at ho ⊢
          rcases ho with hL | hR
          · exact .inl (hFwd1 o hL)
          · exact .inr (hFwd2 o hR)

/-- `buildSSA` preserves the exact set of origins unconditionally (`PreservesOrigins`). -/
theorem buildSSA_preservesOrigins {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    PreservesOrigins memory.origins ssa.origins := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · cases Except.ok.inj hOk
      obtain ⟨hBack, hFwd⟩ := lowerFunctions_origins hFns
      constructor
      · intro o ho
        rcases hBack o ho with hM | hHead
        · exact hM
        · cases hOrig : memory.origins with
          | nil => simp [hOrig] at hHead
          | cons o0 _ =>
            simp only [hOrig, List.head?_cons, Option.some.injEq] at hHead
            subst hHead
            exact List.mem_cons_self
      · exact hFwd
    · cases hOk

/-- Successful construction preserves the source tables shared across the SSA edge. -/
theorem buildSSA_metadata {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    ssa.project = memory.project ∧ ssa.entry = memory.entry ∧ ssa.layouts = memory.layouts ∧
    ssa.signatures = memory.signatures ∧ ssa.declarations = memory.declarations ∧
    ssa.mutableLocals = memory.mutableLocals := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · cases Except.ok.inj hOk; exact ⟨rfl, rfl, rfl, rfl, rfl, rfl⟩
    · cases hOk

/-- Successful construction on a well-formed Memory input gives a well-formed SSA output. -/
theorem buildSSA_wf {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hWf : memory.HandoffWF) (hOk : buildSSA memory = .ok ssa) :
    ssa.WF (language := sliceLanguage slice) := by
  obtain ⟨project, _, _, _, declarations, _⟩ := buildSSA_metadata hOk
  refine ssa_wf_of_registerFormation (buildSSA_registerFormation hOk) ?_
    (declarations ▸ hWf.declarationsWF)
  intro origin ho
  rw [project]
  exact hWf.origins_bind origin ((buildSSA_preservesOrigins hOk).1 origin ho)

/-! ### Unconditional `SSAGraph.LowersFrom` and `ResidualAddsMatch` -/

private theorem allLoads_append {slice : Slice}
    {xs ys : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hx : AllLoads xs) (hy : AllLoads ys) : AllLoads (xs ++ ys) := by
  induction xs with
  | nil => exact hy
  | cons op rest ih => exact ⟨hx.1, ih hx.2⟩

private theorem allLoads_no_addWithOverflow {slice : Slice}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))} (h : AllLoads ops)
    {op : LocatedOp (SSAInst (EarlyLowering slice))} (hMem : op ∈ ops) :
    match op.instruction with
    | .addWithOverflow .. => False
    | _ => True := by
  induction ops with
  | nil => cases hMem
  | cons hd tl ih =>
    rcases List.mem_cons.mp hMem with rfl | hTl
    · obtain ⟨ty, dst, src, heq⟩ := h.1
      rw [heq]; trivial
    · exact ih h.2 hTl

private theorem readImage_mono {slice : Slice} {env : EarlySSAEnv slice}
    {xs ys : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hSub : ∀ op ∈ xs, op ∈ ys) {ty : EarlyTy}
    {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    (hImg : ReadImage env xs mRead sRead) : ReadImage env ys mRead sRead := by
  cases mRead with
  | literal _ => exact hImg
  | copy p | move p =>
    cases hst : p.storage with
    | virtual => simpa [ReadImage, hst] using hImg
    | materialized =>
      simp only [ReadImage, hst] at hImg ⊢
      obtain ⟨v, hv, lo, hlo, hinst⟩ := hImg
      exact ⟨v, hv, lo, hSub lo hlo, hinst⟩

private theorem argsImage_mono {slice : Slice} {env : EarlySSAEnv slice}
    {xs ys : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hSub : ∀ op ∈ xs, op ∈ ys) {types : List EarlyTy}
    {mArgs : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {sArgs : Args (SSARead EarlyTy (EarlyLowering slice).literal) types}
    (hImg : ArgsImage env xs mArgs sArgs) : ArgsImage env ys mArgs sArgs := by
  induction hImg with
  | nil => exact .nil
  | cons hr _ ih => exact .cons (readImage_mono hSub hr) ih

private theorem operandsImage_mono {slice : Slice} {env : EarlySSAEnv slice}
    {xs ys : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hSub : ∀ op ∈ xs, op ∈ ys)
    {mArgs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    (hImg : OperandsImage env xs mArgs sArgs) : OperandsImage env ys mArgs sArgs := by
  induction hImg with
  | nil => exact .nil
  | cons hr _ ih => exact .cons (readImage_mono hSub hr) ih

private theorem lowerRead_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {ty : EarlyTy}
    {mRead : MemoryRead EarlyTy (EarlyLowering slice).literal ty} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty} {nextReg' : Nat}
    (h : lowerRead fallbackOrigin env mRead nextReg = .ok (ops, sRead, nextReg')) :
    AllLoads ops ∧ ReadImage env ops mRead sRead := by
  unfold lowerRead at h
  cases mRead with
  | literal lit =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨trivial, rfl⟩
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
          exact ⟨trivial, by simp [ReadImage, hst, hPathEmpty, (lookupTyped_eq_some_iff).mp hlk]⟩
    | materialized =>
      simp only [hst] at h
      cases hfb : fallbackOrigin with
      | none => simp [hfb] at h
      | some o =>
        simp only [hfb, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        refine ⟨⟨⟨ty, ⟨nextReg⟩, p.logical, rfl⟩, trivial⟩, ?_⟩
        simp only [ReadImage, hst]
        exact ⟨⟨nextReg⟩, rfl, ⟨o, .load ⟨nextReg⟩ p.logical⟩, List.mem_cons_self, rfl⟩

private theorem lowerArgs_sound {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {types : List EarlyTy}
    {mArgs : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : Args (SSARead EarlyTy (EarlyLowering slice).literal) types} {nextReg' : Nat}
    (h : lowerArgs origin env mArgs nextReg = .ok (ops, sArgs, nextReg')) :
    AllLoads ops ∧ ArgsImage env ops mArgs sArgs := by
  induction mArgs generalizing nextReg ops nextReg' with
  | nil =>
    simp only [lowerArgs] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨trivial, .nil⟩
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
        obtain ⟨hL1, hI1⟩ := lowerRead_sound h1
        obtain ⟨hL2, hI2⟩ := ih h2
        exact ⟨allLoads_append hL1 hL2,
          .cons (readImage_mono (fun _ hx => List.mem_append_left _ hx) hI1)
            (argsImage_mono (fun _ hx => List.mem_append_right _ hx) hI2)⟩

private theorem lowerOperands_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {mArgs : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (h : lowerOperands fallbackOrigin env mArgs nextReg = .ok (ops, sArgs, nextReg')) :
    AllLoads ops ∧ OperandsImage env ops mArgs sArgs := by
  induction mArgs generalizing nextReg ops sArgs nextReg' with
  | nil =>
    simp only [lowerOperands] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨trivial, .nil⟩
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
        obtain ⟨hL1, hI1⟩ := lowerRead_sound h1
        obtain ⟨hL2, hI2⟩ := ih h2
        exact ⟨allLoads_append hL1 hL2,
          .cons (readImage_mono (fun _ hx => List.mem_append_left _ hx) hI1)
            (operandsImage_mono (fun _ hx => List.mem_append_right _ hx) hI2)⟩

private theorem lowerWrite_sound {slice : Slice} {origin : Origin} {env : EarlySSAEnv slice}
    {ty : EarlyTy} {mDst : MemoryPlace EarlyTy ty}
    {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    (h : lowerWrite origin env mDst sRead = .ok (stores, env')) :
    WriteDest origin mDst sRead env env' stores ∧
    ∀ op ∈ stores, match op.instruction with | .addWithOverflow .. => False | _ => True := by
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
      exact ⟨by simp [WriteDest, hst, hPathEmpty], fun _ hm => (List.not_mem_nil hm).elim⟩
  | materialized =>
    simp only [hst] at h
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, rfl⟩
    refine ⟨by simp [WriteDest, hst], fun op hm => ?_⟩
    rcases List.mem_singleton.mp hm with rfl
    trivial

private theorem lowerDestructureBindings_sound {slice : Slice} {origin : Origin}
    {env : EarlySSAEnv slice} {bindings : List (FieldId × Sigma (MemoryPlace EarlyTy))}
    {nextReg : Nat} {sBindings : List (FieldId × Sigma (SSAValue EarlyTy))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))} {env' : EarlySSAEnv slice}
    {nextReg' : Nat}
    (h : lowerDestructureBindings origin env bindings nextReg = .ok (sBindings, stores, env', nextReg')) :
    WriteBindings origin bindings sBindings env env' stores ∧
    ∀ op ∈ stores, match op.instruction with | .addWithOverflow .. => False | _ => True := by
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

private theorem lowerParamStores_sound {slice : Slice} {fallbackOrigin : Option Origin}
    {beginLife : Bool} {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sArgs : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    {stores : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (h : lowerParamStores fallbackOrigin beginLife mParams sArgs = .ok stores) :
    ParamStores mParams sArgs stores ∧
    ∀ op ∈ stores, match op.instruction with | .addWithOverflow .. => False | _ => True := by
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
              let preOps : List (LocatedOp (SSAInst (EarlyLowering slice))) :=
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

private theorem dedupFactsAux_nodup (seen : List PlaceId) (xs : List (PlaceId × EarlyTy)) :
    (∀ e ∈ dedupFactsAux seen xs, e.1 ∉ seen) ∧
    (List.map Prod.fst (dedupFactsAux seen xs)).Nodup ∧
    (∀ e ∈ dedupFactsAux seen xs, e ∈ xs) := by
  induction xs generalizing seen with
  | nil => exact ⟨fun _ hm => (List.not_mem_nil hm).elim, List.nodup_nil, fun _ hm => (List.not_mem_nil hm).elim⟩
  | cons hd rest ih =>
    rcases hd with ⟨r, ty⟩
    unfold dedupFactsAux
    cases hc : seen.contains r with
    | true =>
      obtain ⟨h1, h2, h3⟩ := ih seen
      exact ⟨h1, h2, fun e he => List.mem_cons_of_mem _ (h3 e he)⟩
    | false =>
      simp only [Bool.false_eq_true, ↓reduceIte]
      have hNotIn : r ∉ seen := by
        intro hmem
        have : seen.contains r = true := by rw [List.contains_eq_mem]; exact decide_eq_true hmem
        rw [hc] at this; cases this
      obtain ⟨h1, h2, h3⟩ := ih (r :: seen)
      refine ⟨?_, ?_, ?_⟩
      · intro e he
        rcases List.mem_cons.mp he with rfl | hTl
        · exact hNotIn
        · exact fun hs => h1 e hTl (List.mem_cons_of_mem _ hs)
      · simp only [List.map_cons, List.nodup_cons]
        refine ⟨?_, h2⟩
        intro hmem
        obtain ⟨e, he, hf⟩ := List.mem_map.mp hmem
        exact h1 e he (hf ▸ List.mem_cons_self)
      · intro e he
        rcases List.mem_cons.mp he with rfl | hTl
        · exact List.mem_cons_self
        · exact List.mem_cons_of_mem _ (h3 e hTl)

private theorem dedupFacts_nodup (xs : List (PlaceId × EarlyTy)) :
    (List.map Prod.fst (dedupFacts xs)).Nodup :=
  (dedupFactsAux_nodup [] xs).2.1

private theorem dedupFacts_sub (xs : List (PlaceId × EarlyTy)) {e : PlaceId × EarlyTy}
    (he : e ∈ dedupFacts xs) : e ∈ xs :=
  (dedupFactsAux_nodup [] xs).2.2 e he

private theorem dedupFactsAux_of_nodup (seen : List PlaceId) (xs : List (PlaceId × EarlyTy))
    (hDisj : ∀ e ∈ xs, e.1 ∉ seen) (hNd : (List.map Prod.fst xs).Nodup) :
    dedupFactsAux seen xs = xs := by
  induction xs generalizing seen with
  | nil => rfl
  | cons hd rest ih =>
    rcases hd with ⟨r, ty⟩
    simp only [List.map_cons, List.nodup_cons] at hNd
    have hNotIn : r ∉ seen := hDisj (r, ty) List.mem_cons_self
    have hc : seen.contains r = false := by
      cases h : seen.contains r with
      | false => rfl
      | true =>
        rw [List.contains_eq_mem] at h
        exact absurd (of_decide_eq_true h) hNotIn
    unfold dedupFactsAux
    simp only [hc, Bool.false_eq_true, ↓reduceIte]
    congr 1
    refine ih (r :: seen) ?_ hNd.2
    intro e he hIn
    rcases List.mem_cons.mp hIn with rfl | hSeen
    · exact hNd.1 (List.mem_map.mpr ⟨e, he, rfl⟩)
    · exact hDisj e (List.mem_cons_of_mem _ he) hSeen

private theorem allocFreshParams_types (types : List EarlyTy) (nextReg : Nat) :
    (allocFreshParams types nextReg).1.map Sigma.fst = types := by
  induction types generalizing nextReg with
  | nil => rfl
  | cons ty rest ih =>
    simp only [allocFreshParams, List.map_cons, ih (nextReg + 1)]

private theorem envFromSlots_some {slice : Slice}
    {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))}
    (hTypes : params.map Sigma.fst = slots.map Prod.snd)
    {root : PlaceId} {ty : EarlyTy} {sRead : SSARead EarlyTy (EarlyLowering slice).literal ty}
    (hEq : envFromSlots (slice := slice) slots params root = some ⟨ty, sRead⟩) :
    ∃ (idx : Nat) (v : SSAValue EarlyTy ty),
      sRead = .value v ∧ slots[idx]? = some (root, ty) ∧ params[idx]? = some ⟨ty, v⟩ := by
  induction slots generalizing params with
  | nil =>
    cases params <;> simp [envFromSlots, SSAEnv.empty] at hEq
  | cons sl sRest ih =>
    cases params with
    | nil => cases hTypes
    | cons pa pRest =>
      rcases sl with ⟨r, sty⟩
      rcases pa with ⟨pty, v⟩
      simp only [List.map_cons, List.cons.injEq] at hTypes
      rcases hTypes with ⟨rfl, hTailTypes⟩
      unfold envFromSlots SSAEnv.set at hEq
      by_cases hr : root = r
      · subst hr
        simp only [↓reduceIte, Option.some.injEq, Sigma.mk.injEq] at hEq
        rcases hEq with ⟨rfl, hReadEq⟩
        cases eq_of_heq hReadEq
        exact ⟨0, v, rfl, rfl, rfl⟩
      · simp only [hr, ↓reduceIte] at hEq
        obtain ⟨idx, v', hsr, hsGet, hpGet⟩ := ih hTailTypes hEq
        exact ⟨idx + 1, v', hsr, hsGet, hpGet⟩

private theorem envFromSlots_getElem {slice : Slice}
    {slots : List (PlaceId × EarlyTy)} {params : List (Sigma (SSAValue EarlyTy))}
    (hNd : (List.map Prod.fst slots).Nodup)
    (hTypes : params.map Sigma.fst = slots.map Prod.snd)
    {idx : Nat} {root : PlaceId} {ty : EarlyTy}
    (hGet : slots[idx]? = some (root, ty)) :
    ∃ v : SSAValue EarlyTy ty,
      params[idx]? = some ⟨ty, v⟩ ∧
      envFromSlots (slice := slice) slots params root = some ⟨ty, .value v⟩ := by
  induction slots generalizing params idx with
  | nil => simp at hGet
  | cons sl sRest ih =>
    cases params with
    | nil => cases hTypes
    | cons pa pRest =>
      rcases sl with ⟨r, sty⟩
      rcases pa with ⟨pty, v⟩
      simp only [List.map_cons, List.cons.injEq] at hTypes
      rcases hTypes with ⟨rfl, hTailTypes⟩
      simp only [List.map_cons, List.nodup_cons] at hNd
      cases idx with
      | zero =>
        simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at hGet
        rcases hGet with ⟨rfl, rfl⟩
        exact ⟨v, rfl, by simp [envFromSlots, SSAEnv.set]⟩
      | succ k =>
        simp only [List.getElem?_cons_succ] at hGet
        obtain ⟨v', hpGet, hEnv⟩ := ih hNd.2 hTailTypes hGet
        have hNe : root ≠ r := by
          intro heq
          subst heq
          have hMem : (root, ty) ∈ sRest := List.mem_of_getElem? hGet
          exact hNd.1 (List.mem_map.mpr ⟨(root, ty), hMem, rfl⟩)
        exact ⟨v', hpGet, by simp [envFromSlots, SSAEnv.set, hNe, hEnv]⟩

private theorem gatherSlotArgs_sound {slice : Slice} {envAfter : EarlySSAEnv slice}
    {slots : List (PlaceId × EarlyTy)}
    {args : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    (h : gatherSlotArgs envAfter slots = .ok args) :
    args.map Sigma.fst = slots.map Prod.snd ∧
    ∀ (idx : Nat) (root : PlaceId) (ty : EarlyTy), slots[idx]? = some (root, ty) →
      ∃ argRead : SSARead EarlyTy (EarlyLowering slice).literal ty,
        args[idx]? = some (⟨ty, argRead⟩ : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) ∧
        envAfter root = some ⟨ty, argRead⟩ := by
  induction slots generalizing args with
  | nil =>
    simp only [gatherSlotArgs] at h
    cases Except.ok.inj h
    exact ⟨rfl, fun _ _ _ hGet => by cases hGet⟩
  | cons sl sRest ih =>
    rcases sl with ⟨r, sty⟩
    simp only [gatherSlotArgs] at h
    cases hlk : lookupTyped envAfter r sty with
    | none => simp [hlk] at h
    | some argRead =>
      simp only [hlk, bind, Except.bind] at h
      cases hTail : gatherSlotArgs envAfter sRest with
      | error e => simp [hTail] at h
      | ok tail =>
        simp only [hTail, pure, Except.pure, Except.ok.injEq] at h
        subst h
        obtain ⟨hTypes, hElem⟩ := ih hTail
        refine ⟨by simp [hTypes], fun idx root ty hGet => ?_⟩
        cases idx with
        | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq, Prod.mk.injEq] at hGet
          rcases hGet with ⟨rfl, rfl⟩
          exact ⟨argRead, rfl, (lookupTyped_eq_some_iff).mp hlk⟩
        | succ k =>
          exact hElem k root ty hGet

private theorem bindParams_entry_transfer {slice : Slice}
    {env : EarlySSAEnv slice}
    {mParams : List (Sigma (MemoryPlace EarlyTy))}
    {sParams : List (Sigma (SSAValue EarlyTy))}
    {sArgReads : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))}
    (hOk : blockVirtualParamsOk mParams = true)
    (hParTypes : sParams.map Sigma.fst = mParams.map Sigma.fst)
    (hArgTypes : sArgReads.map Sigma.fst = sParams.map Sigma.fst)
    {sTarget : EarlySSABlock slice} {targetId : BlockId}
    (hId : sTarget.id = targetId) (hPar : sTarget.params = sParams) :
    EdgeTransfersEnv (SSAEnv.bindParams env mParams sArgReads) ⟨targetId, sArgReads⟩ sTarget
      (SSAEnv.bindParams SSAEnv.empty mParams (sParams.map fun p => ⟨p.1, .value p.2⟩)) := by
  refine ⟨hId, by rw [hPar]; exact hArgTypes, ?_⟩
  rw [hPar]
  intro root ty targetRead hLook
  left
  have hAux : ∀ (mp : List (Sigma (MemoryPlace EarlyTy)))
      (sp : List (Sigma (SSAValue EarlyTy)))
      (sa : List (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))),
      (mp.filterMap fun ⟨_, p⟩ => match p.storage with | .virtual => some p.logical.root | .materialized => none).Nodup →
      sp.map Sigma.fst = mp.map Sigma.fst →
      sa.map Sigma.fst = sp.map Sigma.fst →
      SSAEnv.bindParams SSAEnv.empty mp (sp.map fun p => ⟨p.1, .value p.2⟩) root = some ⟨ty, targetRead⟩ →
      ∃ (idx : Nat) (paramVal : SSAValue EarlyTy ty)
        (argRead : SSARead EarlyTy (EarlyLowering slice).literal ty),
        targetRead = .value paramVal ∧
        sp[idx]? = some ⟨ty, paramVal⟩ ∧
        sa[idx]? = some ⟨ty, argRead⟩ ∧
        SSAEnv.bindParams env mp sa root = some ⟨ty, argRead⟩ := by
    intro mp
    induction mp with
    | nil =>
      intro sp sa _ _ _ hL
      cases sp <;> simp [SSAEnv.bindParams, SSAEnv.empty] at hL
    | cons mHd mTl ih =>
      intro sp sa hNd hPT hAT hL
      cases sp with
      | nil => cases hPT
      | cons sHd sTl =>
        cases sa with
        | nil => cases hAT
        | cons aHd aTl =>
          rcases mHd with ⟨mty, mPlace⟩
          rcases sHd with ⟨sty, sVal⟩
          rcases aHd with ⟨aty, aRead⟩
          simp only [List.map_cons, List.cons.injEq] at hPT hAT
          rcases hPT with ⟨rfl, hPTtl⟩
          rcases hAT with ⟨rfl, hATtl⟩
          cases hst : mPlace.storage with
          | materialized =>
            simp only [List.filterMap_cons, hst] at hNd
            simp only [SSAEnv.bindParams, hst, List.map_cons] at hL ⊢
            obtain ⟨idx, pv, ar, htr, hsp, hsa, hba⟩ := ih sTl aTl hNd hPTtl hATtl hL
            exact ⟨idx + 1, pv, ar, htr, hsp, hsa, hba⟩
          | virtual =>
            simp only [List.filterMap_cons, hst, List.nodup_cons] at hNd
            simp only [SSAEnv.bindParams, hst, List.map_cons, SSAEnv.set] at hL ⊢
            by_cases hr : root = mPlace.logical.root
            · subst hr
              simp only [↓reduceIte, Option.some.injEq, Sigma.mk.injEq] at hL ⊢
              rcases hL with ⟨rfl, hReadEq⟩
              cases eq_of_heq hReadEq
              exact ⟨0, sVal, aRead, rfl, rfl, rfl, by simp⟩
            · simp only [hr, ↓reduceIte] at hL ⊢
              obtain ⟨idx, pv, ar, htr, hsp, hsa, hba⟩ := ih sTl aTl hNd.2 hPTtl hATtl hL
              exact ⟨idx + 1, pv, ar, htr, hsp, hsa, hba⟩
  unfold blockVirtualParamsOk at hOk
  simp only [Bool.and_eq_true, decide_eq_true_eq] at hOk
  exact hAux mParams sParams sArgReads hOk.2 hParTypes hArgTypes hLook

private theorem lookupPlan_buildBlockPlansAux {slice : Slice}
    {mGraph : EarlyMemGraph slice}
    {inTable : AList BlockId (Option (List (PlaceId × EarlyTy)))}
    {blocks : List (EarlyMemBlock slice)} {nextReg : Nat}
    (hNd : (blocks.map Block.id).Nodup)
    {mBlock : EarlyMemBlock slice} (hMem : mBlock ∈ blocks) :
    ∃ plan,
      lookupPlan (buildBlockPlansAux mGraph inTable blocks nextReg).1 mBlock.id = some plan ∧
      plan.blockId = mBlock.id ∧
      (mBlock.id = mGraph.entry →
        plan.params.map Sigma.fst = mBlock.params.map Sigma.fst ∧
        plan.env = SSAEnv.bindParams SSAEnv.empty mBlock.params
          (plan.params.map fun p => ⟨p.1, .value p.2⟩)) ∧
      (mBlock.id ≠ mGraph.entry →
        (List.map Prod.fst plan.virtSlots).Nodup ∧
        plan.params.map Sigma.fst = plan.virtSlots.map Prod.snd ∧
        plan.env = envFromSlots plan.virtSlots plan.params ∧
        (∃ extraVirts, plan.virtSlots = virtualParamsOf mBlock.params ++ extraVirts ∧
          ((∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mBlock.id) →
            extraVirts = []))) := by
  induction blocks generalizing nextReg with
  | nil => cases hMem
  | cons blk rest ih =>
    simp only [List.map_cons, List.nodup_cons] at hNd
    unfold buildBlockPlansAux
    dsimp only
    rcases List.mem_cons.mp hMem with rfl | hRest
    · by_cases hEntry : mBlock.id = mGraph.entry
      · let pl : BlockPlan slice :=
          let (params, _) := allocFreshParams (mBlock.params.map Sigma.fst) nextReg
          ⟨mBlock.id, params, [], SSAEnv.bindParams SSAEnv.empty mBlock.params
            (params.map fun p => ⟨p.1, .value p.2⟩)⟩
        refine ⟨pl, ?_, rfl, ?_, fun hNe => absurd hEntry hNe⟩
        · unfold lookupPlan
          simp only [hEntry, beq_self_eq_true, ↓reduceIte]
          rw [← hEntry]
          exact List.find?_cons_of_pos (beq_self_eq_true mBlock.id)
        · intro _
          exact ⟨allocFreshParams_types (mBlock.params.map Sigma.fst) nextReg, rfl⟩
      · have hBeq : (mBlock.id == mGraph.entry) = false := beq_false_of_ne hEntry
        let paramVirts := virtualParamsOf mBlock.params
        let hasPred := mGraph.blocks.toList.any fun b =>
          b.ending.successors.any fun e => e.target == mBlock.id
        let extraVirts :=
          if !hasPred then []
          else
            match AList.lookup inTable mBlock.id with
            | some (some liveIn) =>
              dedupFacts (liveIn.filter fun (r, _) => !(paramVirts.any fun (r', _) => r' == r))
            | _ => []
        let slots := paramVirts ++ extraVirts
        let params := (allocFreshParams (slots.map Prod.snd) nextReg).1
        let pl : BlockPlan slice := ⟨mBlock.id, params, slots, envFromSlots slots params⟩
        refine ⟨pl, ?_, rfl, fun hEq => absurd hEq hEntry, fun _ => ?_⟩
        · unfold lookupPlan
          simp only [hBeq, Bool.false_eq_true, ↓reduceIte]
          exact List.find?_cons_of_pos (beq_self_eq_true mBlock.id)
        have hSlotsNd : (List.map Prod.fst slots).Nodup := by
          unfold slots
          rw [List.map_append]
          refine List.nodup_append.mpr ⟨dedupFacts_nodup _, ?_, ?_⟩
          · unfold extraVirts
            split
            · exact List.nodup_nil
            · split
              · exact dedupFacts_nodup _
              · exact List.nodup_nil
          · intro r1 hr1 r2 hr2 hEq
            subst hEq
            unfold extraVirts at hr2
            split at hr2
            · cases hr2
            · split at hr2
              · obtain ⟨⟨r', ty'⟩, hMemEx, rfl⟩ := List.mem_map.mp hr2
                have hFilt := dedupFacts_sub _ hMemEx
                have hCond := (List.mem_filter.mp hFilt).2
                obtain ⟨⟨r0, ty0⟩, hMemP, rfl⟩ := List.mem_map.mp hr1
                have hAny : (paramVirts.any fun (r', _) => r' == r0) = true :=
                  List.any_eq_true.mpr ⟨(r0, ty0), hMemP, beq_self_eq_true r0⟩
                simp [hAny] at hCond
              · cases hr2
        have hNoPred : (∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mBlock.id) →
            extraVirts = [] := by
          intro hNone
          have hHP : hasPred = false := by
            cases hh : hasPred with
            | false => rfl
            | true =>
              obtain ⟨b, hb, heAny⟩ := List.any_eq_true.mp hh
              obtain ⟨e, he, hTgt⟩ := List.any_eq_true.mp heAny
              exact absurd (eq_of_beq hTgt) (hNone b hb e he)
          simp [extraVirts, hHP]
        exact ⟨hSlotsNd, allocFreshParams_types _ nextReg, rfl, ⟨extraVirts, rfl, hNoPred⟩⟩
    · have hNe : blk.id ≠ mBlock.id := by
        intro heq
        exact hNd.1 (heq ▸ List.mem_map.mpr ⟨mBlock, hRest, rfl⟩)
      have hBeq : (blk.id == mBlock.id) = false := beq_false_of_ne hNe
      obtain ⟨plan, hLook, hSpec⟩ := ih hNd.2 hRest (nextReg := (if blk.id == mGraph.entry then
          (allocFreshParams (blk.params.map Sigma.fst) nextReg).2
        else
          let paramVirts := virtualParamsOf blk.params
          let hasPred := mGraph.blocks.toList.any fun b =>
            b.ending.successors.any fun e => e.target == blk.id
          let extraVirts :=
            if !hasPred then []
            else
              match AList.lookup inTable blk.id with
              | some (some liveIn) =>
                dedupFacts (liveIn.filter fun (r, _) => !(paramVirts.any fun (r', _) => r' == r))
              | _ => []
          (allocFreshParams ((paramVirts ++ extraVirts).map Prod.snd) nextReg).2))
      refine ⟨plan, ?_, hSpec⟩
      by_cases hE : blk.id = mGraph.entry
      · unfold lookupPlan
        simp only [hE, beq_self_eq_true, ↓reduceIte]
        rw [List.find?_cons_of_neg (by dsimp only; rw [← hE, hBeq]; decide)]
        simpa [hE, lookupPlan] using hLook
      · have hE' : (blk.id == mGraph.entry) = false := beq_false_of_ne hE
        unfold lookupPlan
        simp only [hE', Bool.false_eq_true, ↓reduceIte]
        rw [List.find?_cons_of_neg (by simp [hBeq])]
        simpa [hE', lookupPlan] using hLook

private theorem lowerBlocks_has_heads {slice : Slice}
    {classes : AList PlaceId StorageClass} {mGraph : EarlyMemGraph slice}
    {plans : List (BlockPlan slice)} {globalFallback : Option Origin}
    {mBlocks : List (EarlyMemBlock slice)} {nextReg nextBlock : Nat}
    {sBlocks : List (EarlySSABlock slice)} {nr nb : Nat}
    (h : lowerBlocks classes mGraph plans globalFallback mBlocks nextReg nextBlock = .ok (sBlocks, nr, nb)) :
    ∀ mBlock ∈ mBlocks, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sBlocks ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params := by
  induction mBlocks generalizing nextReg nextBlock sBlocks nr nb with
  | nil => intro _ hm; cases hm
  | cons hd rest ih =>
    simp only [lowerBlocks, bind, Except.bind] at h
    cases hp : lookupPlan plans hd.id with
    | none => simp [hp] at h
    | some plan =>
      simp only [hp] at h
      have hStep : ∃ (entryStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
          (seg : LoweredSegment slice) (restBlocks : List (EarlySSABlock slice)),
          sBlocks = ⟨hd.id, plan.params, entryStores ++ seg.body, seg.ending,
            hd.boundaryOrigins ++ seg.boundaryOrigins⟩ :: (seg.extraBlocks ++ restBlocks) ∧
          lowerBlocks classes mGraph plans globalFallback rest seg.nextReg seg.nextBlock = .ok (restBlocks, nr, nb) := by
        split at h
        · split at h
          · cases h
          · rename_i _ entryStores _
            split at h
            · cases h
            · rename_i _ seg _
              split at h
              · cases h
              · rename_i _ restRes hRest
                rcases restRes with ⟨restBlocks, nrF, nbF⟩
                simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
                rcases h with ⟨rfl, rfl, rfl⟩
                exact ⟨entryStores, seg, restBlocks, rfl, hRest⟩
        · simp only [pure, Except.pure] at h
          split at h
          · cases h
          · rename_i _ seg _
            split at h
            · cases h
            · rename_i _ restRes hRest
              rcases restRes with ⟨restBlocks, nrF, nbF⟩
              simp only [Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, rfl⟩
              exact ⟨[], seg, restBlocks, rfl, hRest⟩
      obtain ⟨entryStores, seg, restBlocks, rfl, hRest⟩ := hStep
      intro mBlock hMem
      rcases List.mem_cons.mp hMem with rfl | hTail
      · exact ⟨plan, _, hp, List.mem_cons_self, rfl, rfl⟩
      · obtain ⟨plan', sb', hp', hsb', hid', hpar'⟩ := ih hRest mBlock hTail
        exact ⟨plan', sb', hp', List.mem_cons_of_mem _ (List.mem_append_right _ hsb'), hid', hpar'⟩

private theorem lowerEdge_sound {slice : Slice}
    {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {inTable : AList BlockId (Option (List (PlaceId × EarlyTy)))}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice}
    {mEdge : CFGEdge (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))} {nextReg : Nat}
    {sPrefix : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {sEdge : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))} {nextReg' : Nat}
    (hPlans : plans = (buildBlockPlansAux mGraph inTable mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hVirtOk : ∀ b ∈ mGraph.blocks.toList, blockVirtualParamsOk b.params = true)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    (h : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg = .ok (sPrefix, sEdge, nextReg')) :
    EdgeLowers mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      env sPrefix mEdge sEdge ∧
    ∀ op ∈ sPrefix, match op.instruction with | .addWithOverflow .. => False | _ => True := by
  unfold lowerEdge at h
  cases hTgt : mGraph.blocks.find? (·.id == mEdge.target) with
  | none => simp [hTgt] at h
  | some mTarget =>
    simp only [hTgt, bind, Except.bind] at h
    have hTgtMem : mTarget ∈ mGraph.blocks.toList := by
      have h1 := Array.mem_of_find?_eq_some hTgt
      exact Array.mem_def.mp h1
    have hTgtId : mTarget.id = mEdge.target := by
      have h1 := Array.find?_some hTgt
      exact eq_of_beq h1
    cases hPlan : lookupPlan plans mEdge.target with
    | none => simp [hPlan] at h
    | some targetPlan =>
      simp only [hPlan] at h
      cases hOps : lowerOperands fallbackOrigin env mEdge.arguments nextReg with
      | error e => simp [hOps] at h
      | ok rOps =>
        rcases rOps with ⟨opLoads, sArgReads, nr1⟩
        simp only [hOps] at h
        cases hSt : lowerParamStores fallbackOrigin false mTarget.params sArgReads with
        | error e => simp [hSt] at h
        | ok stores =>
          simp only [hSt] at h
          obtain ⟨hAllL, hOpsImg⟩ := lowerOperands_sound hOps
          obtain ⟨hPSt, hStNoAdd⟩ := lowerParamStores_sound hSt
          obtain ⟨plan', sTarget, hLook', hSTgtMem, hSTgtId, hSTgtParams⟩ := hHeads mTarget hTgtMem
          rw [hTgtId, hPlan] at hLook'
          cases Option.some.inj hLook'
          obtain ⟨plan2, hLook2, _, hEntrySpec, hNonEntrySpec⟩ :=
            lookupPlan_buildBlockPlansAux (inTable := inTable) (nextReg := 0) hNd hTgtMem
          rw [← hPlans, hTgtId, hPlan] at hLook2
          cases Option.some.inj hLook2
          by_cases hIsEntry : mEdge.target = mGraph.entry
          · simp only [hIsEntry, beq_self_eq_true, ↓reduceIte] at h
            split at h
            · rename_i hTypesEq
              simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, _⟩
              obtain ⟨hParTy, hEnvEq⟩ := hEntrySpec (hTgtId.trans hIsEntry)
              have hTrans : EdgeTransfersEnv (SSAEnv.bindParams env mTarget.params sArgReads)
                  ⟨mEdge.target, sArgReads⟩ sTarget targetPlan.env := by
                rw [hEnvEq]
                exact bindParams_entry_transfer (hVirtOk mTarget hTgtMem) hParTy (eq_of_beq hTypesEq)
                  (hSTgtId.trans hTgtId) hSTgtParams
              refine ⟨⟨mTarget, hTgtMem, hTgtId, opLoads, stores, sArgReads,
                rfl, hAllL, hOpsImg, hPSt, sTarget, hSTgtMem, hSTgtId.trans hTgtId, ?_⟩, ?_⟩
              · dsimp only
                rw [hPlan, ← hIsEntry]
                exact hTrans
              · intro op hm
                rcases List.mem_append.mp hm with hL | hR
                · exact allLoads_no_addWithOverflow hAllL hL
                · exact hStNoAdd op hR
            · cases h
          · have hBeq : (mEdge.target == mGraph.entry) = false := beq_false_of_ne hIsEntry
            simp only [hBeq, Bool.false_eq_true, ↓reduceIte] at h
            cases hG : gatherSlotArgs (SSAEnv.bindParams env mTarget.params sArgReads) targetPlan.virtSlots with
            | error e => simp [hG] at h
            | ok sEdgeArgs =>
              simp only [hG, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
              rcases h with ⟨rfl, rfl, _⟩
              obtain ⟨_, hParTy, hEnvEq, _⟩ := hNonEntrySpec (fun he => hIsEntry (hTgtId.symm.trans he))
              obtain ⟨hArgTy, hArgElem⟩ := gatherSlotArgs_sound hG
              have hTrans : EdgeTransfersEnv (SSAEnv.bindParams env mTarget.params sArgReads)
                  ⟨mEdge.target, sEdgeArgs⟩ sTarget targetPlan.env := by
                refine ⟨hSTgtId.trans hTgtId, by rw [hSTgtParams, hArgTy, hParTy], ?_⟩
                intro root ty targetRead hLookEnv
                rw [hEnvEq] at hLookEnv
                obtain ⟨idx, v, hsr, hsGet, hpGet⟩ := envFromSlots_some hParTy hLookEnv
                obtain ⟨argRead, haGet, hEnvAfter⟩ := hArgElem idx root ty hsGet
                exact .inl ⟨idx, v, argRead, hsr, hSTgtParams.symm ▸ hpGet, haGet, hEnvAfter⟩
              refine ⟨⟨mTarget, hTgtMem, hTgtId, opLoads, stores, sArgReads,
                rfl, hAllL, hOpsImg, hPSt, sTarget, hSTgtMem, hSTgtId.trans hTgtId, ?_⟩, ?_⟩
              · dsimp only
                rw [hPlan]
                exact hTrans
              · intro op hm
                rcases List.mem_append.mp hm with hL | hR
                · exact allLoads_no_addWithOverflow hAllL hL
                · exact hStNoAdd op hR

private theorem lowerTerm_sound {slice : Slice}
    {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {inTable : AList BlockId (Option (List (PlaceId × EarlyTy)))}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    {env : EarlySSAEnv slice} {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg : Nat}
    {sRem : List (LocatedOp (SSAInst (EarlyLowering slice)))} {sEnding : EarlySSATerm slice}
    {nextReg' : Nat}
    (hPlans : plans = (buildBlockPlansAux mGraph inTable mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hVirtOk : ∀ b ∈ mGraph.blocks.toList, blockVirtualParamsOk b.params = true)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    (h : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg = .ok (sRem, sEnding, nextReg')) :
    TermLowers mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      env sRem mEnding sEnding ∧
    ∀ op ∈ sRem, match op.instruction with | .addWithOverflow .. => False | _ => True := by
  unfold lowerTerm at h
  cases mEnding with
  | ret opt =>
    cases opt with
    | none =>
      rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
      rcases Prod.mk.inj h2 with ⟨rfl, _⟩
      exact ⟨⟨rfl, rfl⟩, fun _ hm => (List.not_mem_nil hm).elim⟩
    | some p =>
      rcases p with ⟨ty, mRead⟩
      simp only [bind, Except.bind] at h
      cases hr : lowerRead fallbackOrigin env mRead nextReg with
      | error e => simp [hr] at h
      | ok r =>
        rcases r with ⟨opLoads, sRead, nr⟩
        simp only [hr, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
        rcases h with ⟨rfl, rfl, _⟩
        obtain ⟨hAllL, hImg⟩ := lowerRead_sound hr
        exact ⟨⟨sRead, hAllL, hImg, rfl⟩, fun op hm => allLoads_no_addWithOverflow hAllL hm⟩
  | trap kind origin =>
    rcases Prod.mk.inj (Except.ok.inj h) with ⟨rfl, h2⟩
    rcases Prod.mk.inj h2 with ⟨rfl, _⟩
    exact ⟨⟨rfl, rfl⟩, fun _ hm => (List.not_mem_nil hm).elim⟩
  | invalid => cases h
  | jump mEdge =>
    simp only [bind, Except.bind] at h
    cases he : lowerEdge mGraph plans fallbackOrigin env mEdge nextReg with
    | error e => simp [he] at h
    | ok r =>
      rcases r with ⟨ops, sEdge, nr⟩
      simp only [he, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
      rcases h with ⟨rfl, rfl, _⟩
      obtain ⟨hEL, hNoAdd⟩ := lowerEdge_sound hPlans hNd hVirtOk hHeads he
      exact ⟨⟨sEdge, rfl, hEL⟩, hNoAdd⟩
  | branch mTest mYes mNo =>
    simp only [bind, Except.bind] at h
    cases ht : lowerRead fallbackOrigin env mTest nextReg with
    | error e => simp [ht] at h
    | ok rt =>
      rcases rt with ⟨testLoads, sTest, nr1⟩
      simp only [ht] at h
      cases hy : lowerEdge mGraph plans fallbackOrigin env mYes nr1 with
      | error e => simp [hy] at h
      | ok ry =>
        rcases ry with ⟨yesPrefix, sYes, nr2⟩
        simp only [hy] at h
        cases hn : lowerEdge mGraph plans fallbackOrigin env mNo nr2 with
        | error e => simp [hn] at h
        | ok rn =>
          rcases rn with ⟨noPrefix, sNo, nr3⟩
          simp only [hn, pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
          rcases h with ⟨rfl, rfl, _⟩
          obtain ⟨hTL, hTI⟩ := lowerRead_sound ht
          obtain ⟨hYL, hYNA⟩ := lowerEdge_sound hPlans hNd hVirtOk hHeads hy
          obtain ⟨hNL, hNNA⟩ := lowerEdge_sound hPlans hNd hVirtOk hHeads hn
          refine ⟨⟨sTest, sYes, sNo, testLoads, yesPrefix, noPrefix, rfl, hTL, hTI, rfl, hYL, hNL⟩, ?_⟩
          intro op hm
          rcases List.mem_append.mp hm with hTY | hN
          · rcases List.mem_append.mp hTY with hT | hY
            · exact allLoads_no_addWithOverflow hTL hT
            · exact hYNA op hY
          · exact hNNA op hN

private def addOpsOfBody {slice : Slice} (sBlock : EarlySSABlock slice)
    (ops : List (LocatedOp (SSAInst (EarlyLowering slice)))) :
    List (EarlySSABlock slice × LocatedOp (SSAInst (EarlyLowering slice))) :=
  ops.filterMap fun op =>
    match op.instruction with
    | .addWithOverflow .. => some (sBlock, op)
    | _ => none

private def segmentAddOps {slice : Slice} (sBlock : EarlySSABlock slice)
    (seg : LoweredSegment slice) :
    List (EarlySSABlock slice × LocatedOp (SSAInst (EarlyLowering slice))) :=
  addOpsOfBody sBlock seg.body ++
    seg.extraBlocks.flatMap fun eb => addOpsOfBody eb eb.body

private theorem addOpsOfBody_append {slice : Slice} (sBlock : EarlySSABlock slice)
    (xs ys : List (LocatedOp (SSAInst (EarlyLowering slice)))) :
    addOpsOfBody sBlock (xs ++ ys) = addOpsOfBody sBlock xs ++ addOpsOfBody sBlock ys :=
  List.filterMap_append

private theorem addOpsOfBody_eq_nil {slice : Slice} (sBlock : EarlySSABlock slice)
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hNo : ∀ op ∈ ops, match op.instruction with | .addWithOverflow .. => False | _ => True) :
    addOpsOfBody sBlock ops = [] := by
  induction ops with
  | nil => rfl
  | cons hd tl ih =>
    have hHd := hNo hd List.mem_cons_self
    have hTl := ih (fun x hx => hNo x (List.mem_cons_of_mem _ hx))
    unfold addOpsOfBody
    cases hi : hd.instruction with
    | addWithOverflow _ _ _ _ _ => rw [hi] at hHd; exact hHd.elim
    | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
    | destructure _ _ | call _ _ _ =>
      simpa [addOpsOfBody, hi] using hTl

private theorem lowerInsts_lowers {slice : Slice}
    {classes : AList PlaceId StorageClass}
    {mGraph : EarlyMemGraph slice} {sGraph : EarlySSAGraph slice}
    {inTable : AList BlockId (Option (List (PlaceId × EarlyTy)))}
    {plans : List (BlockPlan slice)} {fallbackOrigin : Option Origin}
    (hPlans : plans = (buildBlockPlansAux mGraph inTable mGraph.blocks.toList 0).1)
    (hNd : (mGraph.blocks.toList.map Block.id).Nodup)
    (hVirtOk : ∀ b ∈ mGraph.blocks.toList, blockVirtualParamsOk b.params = true)
    (hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
      lookupPlan plans mBlock.id = some plan ∧
      sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params)
    {env : EarlySSAEnv slice}
    {mBody : List (LocatedOp (MemoryInst (EarlyLowering slice)))}
    {mEnding : MemoryTerm (EarlyLowering slice)} {nextReg nextBlock : Nat}
    {seg : LoweredSegment slice}
    (h : lowerInsts classes mGraph plans fallbackOrigin env mBody mEnding nextReg nextBlock = .ok seg)
    {sBlock : EarlySSABlock slice} {preOps : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    (hBodyEq : sBlock.body = preOps ++ seg.body)
    (hEndEq : sBlock.ending = seg.ending)
    (hExtraIn : ∀ eb ∈ seg.extraBlocks, eb ∈ sGraph.blocks.toList) :
    SSAGraph.InstsLower mGraph sGraph id
      (fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty)
      sBlock env mBody mEnding seg.body (segmentAddOps sBlock seg) := by
  let envAt : BlockId → EarlySSAEnv slice :=
    fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty
  induction mBody generalizing env nextReg nextBlock seg sBlock preOps with
  | nil =>
    simp only [lowerInsts, bind, Except.bind] at h
    cases ht : lowerTerm mGraph plans fallbackOrigin env mEnding nextReg with
    | error e => simp [ht] at h
    | ok r =>
      rcases r with ⟨sRem, sEnding, nr⟩
      simp only [ht, pure, Except.pure, Except.ok.injEq] at h
      subst h
      obtain ⟨hTL, hNoAdd⟩ := lowerTerm_sound hPlans hNd hVirtOk hHeads ht
      have hEmNil : segmentAddOps sBlock ⟨sRem, sEnding, [], [], nr, nextBlock⟩ = [] := by
        simp [segmentAddOps, addOpsOfBody_eq_nil sBlock hNoAdd]
      rw [hEmNil]
      exact .nil (hEndEq.symm ▸ hTL)
  | cons hd mPost ih =>
    rcases hd with ⟨mOrigin, mInst⟩
    simp only [lowerInsts] at h
    cases hCls : classifyResidualAdd mInst with
    | malformed _ => rw [hCls] at h; cases h
    | residual t mDst mLhs mRhs op checks addresses hRes =>
      rw [hCls] at h
      dsimp only at h
      split at h
      · cases h
      · simp only [bind, Except.bind] at h
        cases hl : lowerRead (some mOrigin) env mLhs nextReg with
        | error e => simp [hl] at h
        | ok rl =>
          rcases rl with ⟨lhsLoads, sLhs, nr1⟩
          simp only [hl] at h
          cases hr : lowerRead (some mOrigin) env mRhs nr1 with
          | error e => simp [hr] at h
          | ok rr =>
            rcases rr with ⟨rhsLoads, sRhs, nr2⟩
            simp only [hr] at h
            let sDst : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2⟩
            let sFlag : SSAValue EarlyTy (.scalar .bool) := ⟨nr2 + 1⟩
            let contVal : SSAValue EarlyTy (.scalar (.int t)) := ⟨nr2 + 2⟩
            let trapId : BlockId := ⟨nextBlock⟩
            let contId : BlockId := ⟨nextBlock + 1⟩
            let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
              ⟨mOrigin, .addWithOverflow t sDst sFlag sLhs sRhs⟩
            let noEdge : CFGEdge (Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) :=
              ⟨contId, [⟨.scalar (.int t), .value sDst⟩]⟩
            let guardTerm : EarlySSATerm slice :=
              .branch (.value sFlag) ⟨trapId, []⟩ noEdge
            have hContRes : ∃ (contStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
                (envCont : EarlySSAEnv slice),
                (∀ op ∈ contStores, match op.instruction with | .addWithOverflow .. => False | _ => True) ∧
                (match mDst.storage with
                 | .virtual =>
                   mDst.logical.path = [] ∧
                   contStores = [] ∧
                   envCont = env.set mDst.logical.root ⟨.scalar (.int t), .value contVal⟩
                 | .materialized =>
                   contStores = [⟨mOrigin, .store mDst.logical (.value contVal)⟩] ∧
                   envCont = env) ∧
                (do
                  let contSeg ← lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
                    (nr2 + 3) (nextBlock + 2)
                  let trapBlock : EarlySSABlock slice :=
                    ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
                  let contBlock : EarlySSABlock slice :=
                    ⟨contId, [⟨.scalar (.int t), contVal⟩],
                      contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
                  return (⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                    trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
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
                  exact ⟨[], env.set mDst.logical.root ⟨.scalar (.int t), .value contVal⟩,
                    fun _ hm => (List.not_mem_nil hm).elim, ⟨hPathEmpty, rfl, rfl⟩, h⟩
              | materialized =>
                simp only [hst] at h
                exact ⟨[⟨mOrigin, .store mDst.logical (.value contVal)⟩], env,
                  fun x hx => by rcases List.mem_singleton.mp hx with rfl; trivial, ⟨rfl, rfl⟩, h⟩
            obtain ⟨contStores, envCont, hCSNoAdd, hCSMatch, h⟩ := hContRes
            simp only [bind, Except.bind] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin envCont mPost mEnding
                (nr2 + 3) (nextBlock + 2) with
            | error e => simp [hSeg] at h
            | ok contSeg =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨hLL, hLI⟩ := lowerRead_sound hl
              obtain ⟨hRL, hRI⟩ := lowerRead_sound hr
              let trapBlock : EarlySSABlock slice := ⟨trapId, [], [], .trap .overflow mOrigin, []⟩
              let contBlock : EarlySSABlock slice :=
                ⟨contId, [⟨.scalar (.int t), contVal⟩],
                  contStores ++ contSeg.body, contSeg.ending, contSeg.boundaryOrigins⟩
              have hTrapIn : trapBlock ∈ sGraph.blocks.toList := hExtraIn trapBlock List.mem_cons_self
              have hContIn : contBlock ∈ sGraph.blocks.toList :=
                hExtraIn contBlock (List.mem_cons_of_mem _ List.mem_cons_self)
              have hContExtraIn : ∀ eb ∈ contSeg.extraBlocks, eb ∈ sGraph.blocks.toList :=
                fun eb heb => hExtraIn eb (List.mem_cons_of_mem _ (List.mem_cons_of_mem _ heb))
              have hGuard : sGraph.BlockGuardsAddWithOverflow sBlock t mOrigin sDst sFlag sLhs sRhs
                  noEdge contBlock contVal := by
                refine ⟨by intro heq; dsimp only [sDst, sFlag] at heq; omega, ?_, ⟨trapId, []⟩, trapBlock,
                  hEndEq, rfl, hTrapIn, rfl, rfl, rfl, rfl, hContIn, rfl,
                  by intro heq; have h1 := BlockId.mk.inj heq; omega,
                  rfl, 0, rfl, rfl⟩
                rw [hBodyEq, ← List.append_assoc]
                exact List.getLast?_concat
              have hContLowers := ih hSeg (sBlock := contBlock) (preOps := contStores) rfl rfl hContExtraIn
              have hEmEq : segmentAddOps sBlock
                  ⟨lhsLoads ++ rhsLoads ++ [addOp], guardTerm, [],
                    trapBlock :: contBlock :: contSeg.extraBlocks, contSeg.nextReg, contSeg.nextBlock⟩ =
                  (sBlock, addOp) :: segmentAddOps contBlock contSeg := by
                unfold segmentAddOps
                dsimp only
                rw [addOpsOfBody_append, addOpsOfBody_append,
                  addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hLL hm),
                  addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hRL hm)]
                simp only [List.nil_append, List.flatMap_cons, trapBlock, contBlock,
                  addOpsOfBody_append, addOpsOfBody_eq_nil _ hCSNoAdd]
                rfl
              rw [hEmEq]
              cases hst : mDst.storage with
              | virtual =>
                simp only [hst] at hCSMatch
                rcases hCSMatch with ⟨hPath, hCSNil, hEnvEq⟩
                have hTrans : EdgeTransfersEnv (env.set mDst.logical.root ⟨.scalar (.int t), .value sDst⟩)
                    noEdge contBlock (env.set mDst.logical.root ⟨.scalar (.int t), .value contVal⟩) := by
                  refine ⟨rfl, rfl, fun root rty targetRead hLook => ?_⟩
                  by_cases hr : root = mDst.logical.root
                  · subst hr
                    simp only [SSAEnv.set, ↓reduceIte, Option.some.injEq, Sigma.mk.injEq] at hLook
                    rcases hLook with ⟨rfl, hReadEq⟩
                    cases eq_of_heq hReadEq
                    exact .inl ⟨0, contVal, .value sDst, rfl, rfl, rfl, by simp [SSAEnv.set]⟩
                  · simp only [SSAEnv.set, hr, ↓reduceIte] at hLook
                    exact .inr (by simp [SSAEnv.set, hr, hLook])
                exact SSAGraph.InstsLower.residualAdd (.mk hRes) (allLoads_append hLL hRL)
                  (readImage_mono (fun _ hm => List.mem_append_left _ hm) hLI)
                  (readImage_mono (fun _ hm => List.mem_append_right _ hm) hRI)
                  hGuard (by
                    rw [hst, hEnvEq, hCSNil]
                    exact ⟨hPath, rfl, hTrans, by simp only [SSAEnv.set, ↓reduceIte]; rfl, rfl⟩) rfl hContLowers
              | materialized =>
                simp only [hst] at hCSMatch
                rcases hCSMatch with ⟨hCSEq, hEnvEq⟩
                have hTrans : EdgeTransfersEnv env noEdge contBlock env :=
                  ⟨rfl, rfl, fun _ _ _ hLook => .inr hLook⟩
                exact SSAGraph.InstsLower.residualAdd (.mk hRes) (allLoads_append hLL hRL)
                  (readImage_mono (fun _ hm => List.mem_append_left _ hm) hLI)
                  (readImage_mono (fun _ hm => List.mem_append_right _ hm) hRI)
                  hGuard (by rw [hst, hEnvEq, hCSEq]; exact ⟨rfl, hTrans, rfl⟩) rfl hContLowers
    | other hNotRes =>
      rw [hCls] at h
      dsimp only at h
      cases mInst with
      | bind mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨hAllL, hImg⟩ := lowerRead_sound hr
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              have hEmEq : ∀ bo, segmentAddOps sBlock
                  ⟨opLoads ++ stores ++ seg'.body, seg'.ending, bo, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := by
                intro bo
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hAllL hm),
                  addOpsOfBody_eq_nil sBlock hStNoAdd, List.nil_append]
              rw [hEmEq]
              exact .bind hAllL hImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ stores)
                  (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | assign mDst mSrc =>
        simp only [bind, Except.bind] at h
        cases hr : lowerRead (some mOrigin) env mSrc nextReg with
        | error e => simp [hr] at h
        | ok rr =>
          rcases rr with ⟨opLoads, sRead, nr1⟩
          simp only [hr] at h
          cases hw : lowerWrite mOrigin env mDst sRead with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨hAllL, hImg⟩ := lowerRead_sound hr
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              have hEmEq : ∀ bo, segmentAddOps sBlock
                  ⟨opLoads ++ stores ++ seg'.body, seg'.ending, bo, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := by
                intro bo
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hAllL hm),
                  addOpsOfBody_eq_nil sBlock hStNoAdd, List.nil_append]
              rw [hEmEq]
              exact .assign hAllL hImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ stores)
                  (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | op mDst op mArgs checks addresses =>
        simp only [bind, Except.bind] at h
        cases ha : lowerArgs mOrigin env mArgs nextReg with
        | error e => simp [ha] at h
        | ok ra =>
          rcases ra with ⟨opLoads, sArgs, nr1⟩
          simp only [ha] at h
          cases hw : lowerWrite mOrigin env mDst (.value ⟨nr1⟩) with
          | error e => simp [hw] at h
          | ok rw' =>
            rcases rw' with ⟨stores, env'⟩
            simp only [hw] at h
            cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr1 + 1) nextBlock with
            | error e => simp [hSeg] at h
            | ok seg' =>
              simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
              subst h
              obtain ⟨hAllL, hArgsImg⟩ := lowerArgs_sound ha
              obtain ⟨hWD, hStNoAdd⟩ := lowerWrite_sound hw
              let sOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                ⟨mOrigin, .op ⟨nr1⟩ op sArgs (addresses.map fun p => ⟨p.1, p.2.logical⟩)⟩
              have hEmEq : segmentAddOps sBlock
                  ⟨opLoads ++ [sOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := by
                simp only [segmentAddOps, addOpsOfBody_append,
                  addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hAllL hm),
                  addOpsOfBody_eq_nil sBlock hStNoAdd, List.nil_append]
                simp [sOp, addOpsOfBody]
              rw [hEmEq]
              exact .op hNotRes hAllL hArgsImg hWD
                (ih hSeg (preOps := preOps ++ opLoads ++ [sOp] ++ stores)
                  (by simpa [sOp, List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | addWithOverflow t mDst mFlag mLhs mRhs =>
        simp only [bind, Except.bind] at h
        cases hl : lowerRead (some mOrigin) env mLhs nextReg with
        | error e => simp [hl] at h
        | ok rl =>
          rcases rl with ⟨lhsLoads, sLhs, nr1⟩
          simp only [hl] at h
          cases hr : lowerRead (some mOrigin) env mRhs nr1 with
          | error e => simp [hr] at h
          | ok rr =>
            rcases rr with ⟨rhsLoads, sRhs, nr2⟩
            simp only [hr] at h
            split at h
            · cases h
            · rename_i _ rw1 hw1
              rcases rw1 with ⟨dstStores, envMid⟩
              split at h
              · cases h
              · rename_i _ rw2 hw2
                rcases rw2 with ⟨flagStores, env'⟩
                cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding (nr2 + 2) nextBlock with
                | error e => simp [hSeg] at h
                | ok seg' =>
                  simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
                  subst h
                  obtain ⟨hLL, hLI⟩ := lowerRead_sound hl
                  obtain ⟨hRL, hRI⟩ := lowerRead_sound hr
                  obtain ⟨hWD1, hNA1⟩ := lowerWrite_sound hw1
                  obtain ⟨hWD2, hNA2⟩ := lowerWrite_sound hw2
                  let addOp : LocatedOp (SSAInst (EarlyLowering slice)) :=
                    ⟨mOrigin, .addWithOverflow t ⟨nr2⟩ ⟨nr2 + 1⟩ sLhs sRhs⟩
                  have hEmEq : segmentAddOps sBlock
                      ⟨lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores ++ seg'.body,
                        seg'.ending, seg'.boundaryOrigins, seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                      (sBlock, addOp) :: segmentAddOps sBlock seg' := by
                    simp only [segmentAddOps, addOpsOfBody_append,
                      addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hLL hm),
                      addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hRL hm),
                      addOpsOfBody_eq_nil sBlock hNA1,
                      addOpsOfBody_eq_nil sBlock hNA2, List.nil_append]
                    rfl
                  have hLow := SSAGraph.InstsLower.addWithOverflow
                    (sDst := (⟨nr2⟩ : SSAValue EarlyTy (.scalar (.int t))))
                    (sFlag := (⟨nr2 + 1⟩ : SSAValue EarlyTy (.scalar .bool)))
                    (by intro hEq; dsimp only at hEq; omega) (allLoads_append hLL hRL)
                    (readImage_mono (fun _ hm => List.mem_append_left _ hm) hLI)
                    (readImage_mono (fun _ hm => List.mem_append_right _ hm) hRI)
                    hWD1 hWD2
                    (ih hSeg (preOps := preOps ++ lhsLoads ++ rhsLoads ++ [addOp] ++ dstStores ++ flagStores)
                      (by
                        rw [hBodyEq]
                        simp only [addOp, List.append_assoc]
                        rfl) hEndEq hExtraIn)
                  exact hEmEq ▸ hLow
      | beginLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq : segmentAddOps sBlock
                  ⟨seg'.body, seg'.ending, mOrigin :: seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := rfl
              rw [hEmEq]
              have hL := SSAGraph.InstsLower.beginLifetime (mOrigin := mOrigin) (place := place)
                (sPrefix := []) (.inl rfl)
                (ih hSeg (preOps := preOps) hBodyEq hEndEq hExtraIn)
              simpa only [List.nil_append] using hL
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq : segmentAddOps sBlock
                  ⟨⟨mOrigin, .beginLifetime place⟩ :: seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := by
                simp [segmentAddOps, addOpsOfBody]
              rw [hEmEq]
              simpa only [List.singleton_append] using
                SSAGraph.InstsLower.beginLifetime (.inr rfl)
                  (ih hSeg (preOps := preOps ++ [⟨mOrigin, .beginLifetime place⟩])
                    (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | endLifetime place =>
        cases hcls : AList.lookup classes place with
        | none => simp [hcls] at h
        | some cls =>
          simp only [hcls, bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin
              (fun p => if p = place then none else env p) mPost mEnding nextReg nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg] at h
            cases cls with
            | virtual =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq : segmentAddOps sBlock
                  ⟨seg'.body, seg'.ending, mOrigin :: seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := rfl
              rw [hEmEq]
              have hL := SSAGraph.InstsLower.endLifetime (mOrigin := mOrigin) (place := place)
                (sPrefix := []) (.inl rfl)
                (ih hSeg (preOps := preOps) hBodyEq hEndEq hExtraIn)
              simpa only [List.nil_append] using hL
            | materialized =>
              simp only [pure, Except.pure, Except.ok.injEq] at h
              subst h
              have hEmEq : segmentAddOps sBlock
                  ⟨⟨mOrigin, .endLifetime place⟩ :: seg'.body, seg'.ending, seg'.boundaryOrigins,
                    seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                  segmentAddOps sBlock seg' := by
                simp [segmentAddOps, addOpsOfBody]
              rw [hEmEq]
              simpa only [List.singleton_append] using
                SSAGraph.InstsLower.endLifetime (.inr rfl)
                  (ih hSeg (preOps := preOps ++ [⟨mOrigin, .endLifetime place⟩])
                    (by simpa [List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | @destructure ty mSrc mBindings =>
        simp only [bind, Except.bind] at h
        have hAggRes : ∃ sAgg : SSAAggregate EarlyTy ty,
            (match mSrc.storage with
             | .virtual =>
               mSrc.logical.path = [] ∧
               ∃ v, env mSrc.logical.root = some ⟨ty, .value v⟩ ∧ sAgg = .register v
             | .materialized => sAgg = .materialized mSrc.logical) ∧
            (do
              let (sBindings, stores, env', nr1) ← lowerDestructureBindings mOrigin env mBindings nextReg
              let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock
              let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
              return (⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
          cases hst : mSrc.storage with
          | virtual =>
            simp only [hst] at h
            split at h
            · cases h
            · rename_i hPath
              have hPathEmpty : mSrc.logical.path = [] := by
                cases hp : mSrc.logical.path with
                | nil => rfl
                | cons _ _ => simp [hp] at hPath
              cases hlk : lookupTyped env mSrc.logical.root ty with
              | none => simp [hlk] at h
              | some sr =>
                simp only [hlk] at h
                cases sr with
                | literal _ => cases h
                | value v =>
                  exact ⟨.register v, by simp [hPathEmpty, (lookupTyped_eq_some_iff).mp hlk], h⟩
          | materialized =>
            simp only [hst] at h
            exact ⟨.materialized mSrc.logical, by simp, h⟩
        obtain ⟨sAgg, hAggCond, h⟩ := hAggRes
        simp only [bind, Except.bind] at h
        cases hDb : lowerDestructureBindings mOrigin env mBindings nextReg with
        | error e => simp [hDb] at h
        | ok rDb =>
          rcases rDb with ⟨sBindings, stores, env', nr1⟩
          simp only [hDb] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr1 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨hWB, hStNoAdd⟩ := lowerDestructureBindings_sound hDb
            let destrOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .destructure sAgg sBindings⟩
            have hEmEq : segmentAddOps sBlock
                ⟨destrOp :: (stores ++ seg'.body), seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                segmentAddOps sBlock seg' := by
              unfold segmentAddOps
              dsimp only
              have hHead : addOpsOfBody sBlock (destrOp :: (stores ++ seg'.body)) =
                  addOpsOfBody sBlock (stores ++ seg'.body) := rfl
              rw [hHead, addOpsOfBody_append, addOpsOfBody_eq_nil sBlock hStNoAdd, List.nil_append]
            rw [hEmEq]
            exact .destructure hAggCond hWB
              (ih hSeg (preOps := preOps ++ (destrOp :: stores))
                (by simpa [destrOp, List.append_assoc] using hBodyEq) hEndEq hExtraIn)
      | call callee mDst mArgs checks =>
        simp only [bind, Except.bind] at h
        cases hOps : lowerOperands (some mOrigin) env mArgs nextReg with
        | error e => simp [hOps] at h
        | ok rOps =>
          rcases rOps with ⟨opLoads, sArgs, nr1⟩
          simp only [hOps] at h
          have hDstRes : ∃ (sDst : Option (Sigma (SSAValue EarlyTy)))
              (stores : List (LocatedOp (SSAInst (EarlyLowering slice))))
              (env' : EarlySSAEnv slice) (nr2 : Nat),
              (∀ op ∈ stores, match op.instruction with | .addWithOverflow .. => False | _ => True) ∧
              (match mDst with
               | none => sDst = none ∧ stores = [] ∧ env' = env
               | some ⟨ty, dstPlace⟩ =>
                 ∃ sVal : SSAValue EarlyTy ty, sDst = some ⟨ty, sVal⟩ ∧
                   WriteDest mOrigin dstPlace (.value sVal) env env' stores) ∧
              (do
                let seg' ← lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock
                let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
                return (⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ : LoweredSegment slice)) = .ok seg := by
            cases mDst with
            | none => exact ⟨none, [], env, nr1, fun _ hm => (List.not_mem_nil hm).elim, ⟨rfl, rfl, rfl⟩, h⟩
            | some p =>
              rcases p with ⟨ty, dstPlace⟩
              cases hw : lowerWrite mOrigin env dstPlace (.value ⟨nr1⟩) with
              | error e => simp [hw] at h
              | ok rw' =>
                rcases rw' with ⟨st, envNext⟩
                simp only [hw] at h
                obtain ⟨hWD, hNA⟩ := lowerWrite_sound hw
                exact ⟨some ⟨ty, ⟨nr1⟩⟩, st, envNext, nr1 + 1, hNA, ⟨⟨nr1⟩, rfl, hWD⟩, h⟩
          obtain ⟨sDst, stores, env', nr2, hStNoAdd, hDstCond, h⟩ := hDstRes
          simp only [bind, Except.bind] at h
          cases hSeg : lowerInsts classes mGraph plans fallbackOrigin env' mPost mEnding nr2 nextBlock with
          | error e => simp [hSeg] at h
          | ok seg' =>
            simp only [hSeg, pure, Except.pure, Except.ok.injEq] at h
            subst h
            obtain ⟨hAllL, hOpsImg⟩ := lowerOperands_sound hOps
            let callOp : LocatedOp (SSAInst (EarlyLowering slice)) := ⟨mOrigin, .call callee sDst sArgs⟩
            have hEmEq : segmentAddOps sBlock
                ⟨opLoads ++ [callOp] ++ stores ++ seg'.body, seg'.ending, seg'.boundaryOrigins,
                  seg'.extraBlocks, seg'.nextReg, seg'.nextBlock⟩ =
                segmentAddOps sBlock seg' := by
              simp only [segmentAddOps, addOpsOfBody_append,
                addOpsOfBody_eq_nil sBlock (fun op hm => allLoads_no_addWithOverflow hAllL hm),
                addOpsOfBody_eq_nil sBlock hStNoAdd, List.nil_append]
              simp [callOp, addOpsOfBody]
            rw [hEmEq]
            cases mDst with
            | none =>
              exact SSAGraph.InstsLower.call hAllL hOpsImg hDstCond
                (ih hSeg (preOps := preOps ++ opLoads ++ [callOp] ++ stores)
                  (by rw [hBodyEq]; simp only [callOp, List.append_assoc]) hEndEq hExtraIn)
            | some p =>
              exact SSAGraph.InstsLower.call hAllL hOpsImg hDstCond
                (ih hSeg (preOps := preOps ++ opLoads ++ [callOp] ++ stores)
                  (by rw [hBodyEq]; simp only [callOp, List.append_assoc]) hEndEq hExtraIn)

private theorem mem_addOpsOfBody_of_addWithOverflow {slice : Slice} (sBlock : EarlySSABlock slice)
    {ops : List (LocatedOp (SSAInst (EarlyLowering slice)))}
    {op : LocatedOp (SSAInst (EarlyLowering slice))} (hMem : op ∈ ops)
    {t dst flag lhs rhs} (hInst : op.instruction = .addWithOverflow t dst flag lhs rhs) :
    (sBlock, op) ∈ addOpsOfBody sBlock ops := by
  unfold addOpsOfBody
  exact List.mem_filterMap.mpr ⟨op, hMem, by rw [hInst]⟩

private def countVirtsBefore : List (Sigma (MemoryPlace EarlyTy)) → Nat → Nat
  | [], _ => 0
  | _, 0 => 0
  | ⟨_, p⟩ :: tl, n + 1 =>
    (match p.storage with | .virtual => 1 | .materialized => 0) + countVirtsBefore tl n

private theorem virtualParamSlot_exists (params : List (Sigma (MemoryPlace EarlyTy)))
    (hOk : blockVirtualParamsOk params = true)
    (extraVirts : List (PlaceId × EarlyTy)) :
    ∃ slot : Nat → Nat,
      (∀ i j, i < params.length → j < params.length → slot i = slot j → i = j) ∧
      ∀ i ty (mParam : MemoryPlace EarlyTy ty),
        params[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
        mParam.logical.path = [] ∧
        (virtualParamsOf params ++ extraVirts)[slot i]? = some (mParam.logical.root, ty) := by
  unfold blockVirtualParamsOk at hOk
  simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at hOk
  obtain ⟨hPaths, hVirtNd⟩ := hOk
  let rawVirts : List (PlaceId × EarlyTy) := params.filterMap fun ⟨ty, p⟩ =>
    match p.storage with
    | .virtual => some (p.logical.root, ty)
    | .materialized => none
  have hRawNd : (List.map Prod.fst rawVirts).Nodup := by
    have hEq : ∀ ps : List (Sigma (MemoryPlace EarlyTy)),
        List.map Prod.fst (ps.filterMap fun ⟨ty, p⟩ =>
          match p.storage with | .virtual => some (p.logical.root, ty) | .materialized => none) =
        ps.filterMap fun ⟨_, p⟩ =>
          match p.storage with | .virtual => some p.logical.root | .materialized => none := by
      intro ps
      induction ps with
      | nil => rfl
      | cons hd tl ih =>
        rcases hd with ⟨ty, p⟩
        cases hst : p.storage <;> simp [hst, ih]
    rw [hEq params]; exact hVirtNd
  have hVirtEq : virtualParamsOf params = rawVirts :=
    dedupFactsAux_of_nodup [] rawVirts (fun _ _ h => nomatch h) hRawNd
  have hCountGet : ∀ (ps : List (Sigma (MemoryPlace EarlyTy))) (i : Nat) (ty : EarlyTy)
      (mParam : MemoryPlace EarlyTy ty),
      ps[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
      countVirtsBefore ps i <
        (ps.filterMap fun ⟨ty, p⟩ => match p.storage with | .virtual => some (p.logical.root, ty) | .materialized => none).length ∧
      (ps.filterMap fun ⟨ty, p⟩ => match p.storage with | .virtual => some (p.logical.root, ty) | .materialized => none)[countVirtsBefore ps i]? =
        some (mParam.logical.root, ty) := by
    intro ps
    induction ps with
    | nil => intro i _ _ hGet; simp at hGet
    | cons hd tl ih =>
      intro i ty mParam hGet hVirt
      rcases hd with ⟨ty', p'⟩
      cases i with
      | zero =>
        simp only [List.getElem?_cons_zero, Option.some.injEq, Sigma.mk.injEq] at hGet
        rcases hGet with ⟨rfl, hpEq⟩
        cases eq_of_heq hpEq
        simp [countVirtsBefore, hVirt]
      | succ k =>
        simp only [List.getElem?_cons_succ] at hGet
        obtain ⟨hLt, hG⟩ := ih k ty mParam hGet hVirt
        cases hst : p'.storage with
        | virtual =>
          simp only [countVirtsBefore, List.filterMap_cons, hst, List.length_cons]
          refine ⟨by rw [Nat.add_comm 1]; exact Nat.add_lt_add_right hLt 1, ?_⟩
          rw [Nat.add_comm 1]
          exact hG
        | materialized =>
          simp only [countVirtsBefore, List.filterMap_cons, hst, Nat.zero_add]
          exact ⟨hLt, hG⟩
  have hCountStrict : ∀ (ps : List (Sigma (MemoryPlace EarlyTy))) (i j : Nat)
      (tyi : EarlyTy) (pi : MemoryPlace EarlyTy tyi),
      i < j → ps[i]? = some ⟨tyi, pi⟩ → pi.storage = .virtual →
      countVirtsBefore ps i < countVirtsBefore ps j := by
    intro ps
    induction ps with
    | nil => intro i _ _ _ _ hGet; simp at hGet
    | cons hd tl ih =>
      intro i j tyi pi hLt hGet hVirt
      rcases hd with ⟨ty', p'⟩
      cases j with
      | zero => omega
      | succ j' =>
        cases i with
        | zero =>
          simp only [List.getElem?_cons_zero, Option.some.injEq, Sigma.mk.injEq] at hGet
          rcases hGet with ⟨rfl, hpEq⟩
          cases eq_of_heq hpEq
          simp only [countVirtsBefore, hVirt]
          omega
        | succ i' =>
          simp only [List.getElem?_cons_succ] at hGet
          have hSub := ih i' j' tyi pi (by omega) hGet hVirt
          simp only [countVirtsBefore]
          omega
  let slot : Nat → Nat := fun i =>
    match params[i]? with
    | some ⟨_, p⟩ =>
      match p.storage with
      | .virtual => countVirtsBefore params i
      | .materialized => rawVirts.length + i
    | none => rawVirts.length + i
  refine ⟨slot, ?_, ?_⟩
  · intro i j hi hj hEq
    have hSlotCase : ∀ k, k < params.length →
        (∃ (ty : EarlyTy) (p : MemoryPlace EarlyTy ty), params[k]? = some ⟨ty, p⟩ ∧ p.storage = .virtual ∧
          slot k = countVirtsBefore params k ∧ slot k < rawVirts.length) ∨
        slot k = rawVirts.length + k := by
      intro k hk
      have hGet : params[k]? = some params[k] := List.getElem?_eq_getElem hk
      rcases hP : params[k] with ⟨ty, p⟩
      have hG' : params[k]? = some ⟨ty, p⟩ := by rw [hGet, hP]
      cases hst : p.storage with
      | virtual =>
        have hLt := (hCountGet params k ty p hG' hst).1
        have hSlotK : slot k = countVirtsBefore params k := by simp [slot, hG', hst]
        exact .inl ⟨ty, p, hG', hst, hSlotK, hSlotK.symm ▸ hLt⟩
      | materialized =>
        exact .inr (by simp [slot, hG', hst])
    rcases hSlotCase i hi with ⟨tyi, pi, hGi, hVi, hSi, hLti⟩ | hSi
    · rcases hSlotCase j hj with ⟨tyj, pj, hGj, hVj, hSj, hLtj⟩ | hSj
      · cases Nat.lt_trichotomy i j with
        | inl hLt =>
          have h := hCountStrict params i j tyi pi hLt hGi hVi
          omega
        | inr hGe =>
          cases hGe with
          | inl hE => exact hE
          | inr hGt =>
            have h := hCountStrict params j i tyj pj hGt hGj hVj
            omega
      · omega
    · rcases hSlotCase j hj with ⟨_, _, _, _, _, hLtj⟩ | hSj
      · omega
      · omega
  · intro i ty mParam hGet hVirt
    have hPath : mParam.logical.path = [] := by
      have hMem := List.mem_of_getElem? hGet
      have hP := hPaths ⟨ty, mParam⟩ hMem
      simp only [hVirt] at hP
      cases hp : mParam.logical.path with
      | nil => rfl
      | cons _ _ => simp [hp] at hP
    obtain ⟨hLt, hRawGet⟩ := hCountGet params i ty mParam hGet hVirt
    refine ⟨hPath, ?_⟩
    have hSlotEq : slot i = countVirtsBefore params i := by simp [slot, hGet, hVirt]
    rw [hSlotEq, hVirtEq, List.getElem?_append_left hLt]
    exact hRawGet

/-- Every function lowered by `lowerFunction` satisfies the full `SSAGraph.LowersFrom`
structural correspondence unconditionally (zero `Classical.choice`). -/
theorem lowerFunction_lowersFrom {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {fn : FnId} {mLocals : LocalTypes EarlyTy} {mGraph : EarlyMemGraph slice}
    {fn' : FnId} {sLocals : LocalTypes EarlyTy} {sGraph : EarlySSAGraph slice}
    (h : lowerFunction storage globalFallback (fn, mLocals, mGraph) = .ok (fn', sLocals, sGraph)) :
    fn' = fn ∧ sGraph.LowersFrom mGraph ∧
    (∀ mBlock ∈ mGraph.blocks.toList, ∀ mOp ∈ mBlock.body,
      mOp.instruction.HasResidualAdd →
      ∀ sBlock ∈ sGraph.blocks.toList, ∀ sOp ∈ sBlock.body,
        sOp.origin = mOp.origin →
        match sOp.instruction with
        | @SSAInst.op _ _ (.arithmetic (.plain .add)) .. => False
        | _ => True) := by
  unfold lowerFunction at h
  cases hcls : AList.lookup storage fn with
  | none => simp [hcls] at h
  | some classes =>
    simp only [hcls, bind, Except.bind] at h
    split at h
    · cases h
    · rename_i hNdBool
      have hNd : (mGraph.blocks.toList.map Block.id).Nodup := by
        cases hd : decide (mGraph.blocks.toList.map Block.id).Nodup with
        | true => exact of_decide_eq_true hd
        | false => simp [hd] at hNdBool
      split at h
      · cases h
      · rename_i hVirtBool
        have hVirtOk : ∀ b ∈ mGraph.blocks.toList, blockVirtualParamsOk b.params = true := by
          have hall : mGraph.blocks.toList.all (fun b => blockVirtualParamsOk b.params) = true := by
            cases ha : mGraph.blocks.toList.all (fun b => blockVirtualParamsOk b.params) with
            | true => rfl
            | false => simp [ha] at hVirtBool
          exact List.all_eq_true.mp hall
        split at h
        · cases h
        · rename_i _ rb hb
          rcases rb with ⟨blocks, nr, nb⟩
          split at h
          · cases h
          · rename_i hNoColl
            simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at h
            rcases h with ⟨rfl, rfl, rfl⟩
            let reachable := computeReachableBlocks mGraph
            let initTable := mGraph.blocks.toList.map fun blk =>
              if blk.id == mGraph.entry then (blk.id, some (bindParamFacts [] blk.params))
              else (blk.id, none)
            let inTable := iterateInFacts mGraph reachable (mGraph.blocks.size * (mLocals.length + 2) + 2) initTable
            let plans := (buildBlockPlansAux mGraph inTable mGraph.blocks.toList 0).1
            let sGraph : EarlySSAGraph slice := ⟨mGraph.entry, blocks.toArray⟩
            have hHeads : ∀ mBlock ∈ mGraph.blocks.toList, ∃ plan sBlock,
                lookupPlan plans mBlock.id = some plan ∧
                sBlock ∈ sGraph.blocks.toList ∧ sBlock.id = mBlock.id ∧ sBlock.params = plan.params :=
              lowerBlocks_has_heads hb
            let envAt : BlockId → EarlySSAEnv slice :=
              fun bid => match lookupPlan plans bid with | some p => p.env | none => SSAEnv.empty
            -- Inductively build the finite `emittedTable` and verify every block and every `addWithOverflow`.
            have hBlksLowers :
                ∀ (mBlocks : List (EarlyMemBlock slice)) (nReg nBlk : Nat)
                  (sBlks : List (EarlySSABlock slice)) (nrF nbF : Nat),
                  (mBlocks.map Block.id).Nodup →
                  (∀ b ∈ mBlocks, b ∈ mGraph.blocks.toList) →
                  (∀ sb ∈ sBlks, sb ∈ sGraph.blocks.toList) →
                  lowerBlocks classes mGraph plans
                    ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback))
                    mBlocks nReg nBlk = .ok (sBlks, nrF, nbF) →
                  ∃ table : AList BlockId (List (EarlySSABlock slice × LocatedOp (SSAInst (EarlyLowering slice)))),
                    (List.map Prod.fst table = mBlocks.map Block.id) ∧
                    (∀ mBlock ∈ mBlocks,
                      ∃ sBlock ∈ sBlks, sBlock.id = mBlock.id ∧
                        (mBlock.id = mGraph.entry →
                          mBlock.params.map Sigma.fst = sBlock.params.map Sigma.fst ∧
                          envAt mBlock.id = SSAEnv.bindParams SSAEnv.empty mBlock.params
                            (sBlock.params.map fun p => ⟨p.1, .value p.2⟩) ∧
                          ∃ entryStores restBody,
                            ParamStores mBlock.params (sBlock.params.map fun p => ⟨p.1, .value p.2⟩) entryStores ∧
                            sBlock.body = entryStores ++ restBody ∧
                            SSAGraph.InstsLower mGraph sGraph id envAt sBlock (envAt mBlock.id)
                              mBlock.body mBlock.ending restBody ((AList.lookup table mBlock.id).getD [])) ∧
                        (mBlock.id ≠ mGraph.entry →
                          (∃ slot : Nat → Nat,
                            (∀ i j, i < mBlock.params.length → j < mBlock.params.length → slot i = slot j → i = j) ∧
                            ∀ i ty (mParam : MemoryPlace EarlyTy ty),
                              mBlock.params[i]? = some ⟨ty, mParam⟩ → mParam.storage = .virtual →
                              mParam.logical.path = [] ∧
                              ∃ v : SSAValue EarlyTy ty, sBlock.params[slot i]? = some ⟨ty, v⟩ ∧
                                envAt mBlock.id mParam.logical.root = some ⟨ty, .value v⟩) ∧
                          ((∀ b ∈ mGraph.blocks.toList, ∀ e ∈ b.ending.successors, e.target ≠ mBlock.id) →
                            ∀ root val, envAt mBlock.id root = some val →
                              ∃ p ∈ mBlock.params, p.2.storage = .virtual ∧ p.2.logical.root = root) ∧
                          SSAGraph.InstsLower mGraph sGraph id envAt sBlock (envAt mBlock.id)
                            mBlock.body mBlock.ending sBlock.body ((AList.lookup table mBlock.id).getD []))) ∧
                    (∀ sBlock ∈ sBlks, ∀ sOp ∈ sBlock.body,
                      match sOp.instruction with
                      | .addWithOverflow .. =>
                        ∃ mBlock ∈ mBlocks, (sBlock, sOp) ∈ (AList.lookup table mBlock.id).getD []
                      | _ => True) := by
              intro mBlocks
              induction mBlocks with
              | nil =>
                intro nReg nBlk sBlks nrF nbF _ _ _ hLB
                simp only [lowerBlocks] at hLB
                rcases Prod.mk.inj (Except.ok.inj hLB) with ⟨rfl, _⟩
                exact ⟨[], rfl, fun _ hm => (List.not_mem_nil hm).elim, fun _ hm => (List.not_mem_nil hm).elim⟩
              | cons mBlock rest ih =>
                intro nReg nBlk sBlks nrF nbF hSubNd hSubIn hSBlksIn hLB
                simp only [List.map_cons, List.nodup_cons] at hSubNd
                have hMIn : mBlock ∈ mGraph.blocks.toList := hSubIn mBlock List.mem_cons_self
                simp only [lowerBlocks, bind, Except.bind] at hLB
                cases hp : lookupPlan plans mBlock.id with
                | none => simp [hp] at hLB
                | some plan =>
                  simp only [hp] at hLB
                  have hStep : ∃ (entryStores : List (LocatedOp (SSAInst (EarlyLowering slice))))
                      (seg : LoweredSegment slice) (restBlks : List (EarlySSABlock slice)),
                      (mBlock.id = mGraph.entry →
                        ParamStores mBlock.params (plan.params.map fun p => ⟨p.1, .value p.2⟩) entryStores) ∧
                      (mBlock.id ≠ mGraph.entry → entryStores = []) ∧
                      (∀ op ∈ entryStores, match op.instruction with | .addWithOverflow .. => False | _ => True) ∧
                      lowerInsts classes mGraph plans
                        (blockFallbackOrigin ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback)) mBlock)
                        plan.env mBlock.body mBlock.ending nReg nBlk = .ok seg ∧
                      lowerBlocks classes mGraph plans
                        ((mGraph.origins Terminator.origins).head?.orElse (fun _ => globalFallback))
                        rest seg.nextReg seg.nextBlock = .ok (restBlks, nrF, nbF) ∧
                      sBlks = ⟨mBlock.id, plan.params, entryStores ++ seg.body, seg.ending,
                        mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩ :: (seg.extraBlocks ++ restBlks) := by
                    by_cases hE : mBlock.id = mGraph.entry
                    · simp only [hE, beq_self_eq_true, ↓reduceIte] at hLB
                      split at hLB
                      · cases hLB
                      · rename_i _ entryStores hES
                        obtain ⟨hPS, hNA⟩ := lowerParamStores_sound hES
                        split at hLB
                        · cases hLB
                        · rename_i _ seg hSeg
                          split at hLB
                          · cases hLB
                          · rename_i _ restRes hRest
                            rcases restRes with ⟨restBlks, nrF', nbF'⟩
                            simp only [pure, Except.pure, Except.ok.injEq, Prod.mk.injEq] at hLB
                            rcases hLB with ⟨rfl, rfl, rfl⟩
                            exact ⟨entryStores, seg, restBlks, fun _ => hPS, fun hNe => absurd hE hNe, hNA, hSeg, hRest, by rw [hE]⟩
                    · have hBeq : (mBlock.id == mGraph.entry) = false := beq_false_of_ne hE
                      simp only [hBeq, Bool.false_eq_true, ↓reduceIte, pure, Except.pure] at hLB
                      split at hLB
                      · cases hLB
                      · rename_i _ seg hSeg
                        split at hLB
                        · cases hLB
                        · rename_i _ restRes hRest
                          rcases restRes with ⟨restBlks, nrF', nbF'⟩
                          simp only [Except.ok.injEq, Prod.mk.injEq] at hLB
                          rcases hLB with ⟨rfl, rfl, rfl⟩
                          exact ⟨[], seg, restBlks, fun hEq => absurd hEq hE, fun _ => rfl,
                            fun _ hm => (List.not_mem_nil hm).elim, hSeg, hRest, rfl⟩
                  obtain ⟨entryStores, seg, restBlks, hPSEntry, hESNonEntry, hESNoAdd, hSeg, hRest, rfl⟩ := hStep
                  let headBlock : EarlySSABlock slice :=
                    ⟨mBlock.id, plan.params, entryStores ++ seg.body, seg.ending,
                      mBlock.boundaryOrigins ++ seg.boundaryOrigins⟩
                  have hExtraIn : ∀ eb ∈ seg.extraBlocks, eb ∈ sGraph.blocks.toList :=
                    fun eb heb => hSBlksIn eb (List.mem_cons_of_mem _ (List.mem_append_left _ heb))
                  have hRestIn : ∀ sb ∈ restBlks, sb ∈ sGraph.blocks.toList :=
                    fun sb hsb => hSBlksIn sb (List.mem_cons_of_mem _ (List.mem_append_right _ hsb))
                  obtain ⟨restTable, hRestKeys, hRestLowers, hRestAcc⟩ :=
                    ih seg.nextReg seg.nextBlock restBlks nrF nbF hSubNd.2
                      (fun b hb => hSubIn b (List.mem_cons_of_mem _ hb)) hRestIn hRest
                  have hHeadLowers : SSAGraph.InstsLower mGraph sGraph id envAt headBlock plan.env
                      mBlock.body mBlock.ending seg.body (segmentAddOps headBlock seg) :=
                    lowerInsts_lowers (inTable := inTable) rfl hNd hVirtOk hHeads hSeg
                      (sBlock := headBlock) (preOps := entryStores) rfl rfl hExtraIn
                  obtain ⟨plan2, hLook2, _, hEntrySpec, hNonEntrySpec⟩ :=
                    lookupPlan_buildBlockPlansAux (inTable := inTable) (nextReg := 0) hNd hMIn
                  rw [hp] at hLook2
                  cases Option.some.inj hLook2
                  let table := (mBlock.id, segmentAddOps headBlock seg) :: restTable
                  refine ⟨table, by simp [table, hRestKeys], ?_, ?_⟩
                  · intro mb hmb
                    rcases List.mem_cons.mp hmb with rfl | hMbRest
                    · refine ⟨headBlock, List.mem_cons_self, rfl, ?_, ?_⟩
                      · intro hEq
                        obtain ⟨hParTy, hEnvEq⟩ := hEntrySpec hEq
                        refine ⟨hParTy.symm, by simp [envAt, hp, hEnvEq, headBlock], entryStores, seg.body,
                          hPSEntry hEq, rfl, ?_⟩
                        simpa [table, AList.lookup, envAt, hp] using hHeadLowers
                      · intro hNe
                        obtain ⟨hSlotsNd, hParTy, hEnvEq, extraVirts, hSlotsEq, hNoPred⟩ := hNonEntrySpec hNe
                        obtain ⟨slot, hSlotInj, hSlotGet⟩ :=
                          virtualParamSlot_exists mb.params (hVirtOk mb hMIn) extraVirts
                        refine ⟨⟨slot, hSlotInj, fun i ty mParam hGet hVirt => ?_⟩, ?_, ?_⟩
                        · obtain ⟨hPath, hSlotAt⟩ := hSlotGet i ty mParam hGet hVirt
                          rw [← hSlotsEq] at hSlotAt
                          obtain ⟨v, hParGet, hEnvGet⟩ := envFromSlots_getElem hSlotsNd hParTy hSlotAt
                          refine ⟨hPath, v, hParGet, ?_⟩
                          dsimp only [envAt]
                          rw [hp]
                          dsimp only
                          rw [hEnvEq]
                          exact hEnvGet
                        · intro hNone root val hEnvVal
                          simp only [envAt, hp, hEnvEq] at hEnvVal
                          rcases val with ⟨vty, sRead⟩
                          obtain ⟨idx, v, _, hSlGet, _⟩ := envFromSlots_some hParTy hEnvVal
                          rw [hSlotsEq, hNoPred hNone, List.append_nil] at hSlGet
                          have hMemVP := List.mem_of_getElem? hSlGet
                          have hMemRaw := dedupFacts_sub _ hMemVP
                          obtain ⟨⟨pty, p⟩, hPMem, hCond⟩ := List.mem_filterMap.mp hMemRaw
                          cases hst : p.storage with
                          | virtual =>
                            simp only [hst, Option.some.injEq, Prod.mk.injEq] at hCond
                            exact ⟨⟨pty, p⟩, hPMem, hst, hCond.1⟩
                          | materialized => simp [hst] at hCond
                        · have hESNil := hESNonEntry hNe
                          have hBodyEq : headBlock.body = seg.body := by simp [headBlock, hESNil]
                          rw [hBodyEq]
                          simpa [table, AList.lookup, envAt, hp] using hHeadLowers
                    · obtain ⟨sb, hsbMem, hsbId, hsbE, hsbNE⟩ := hRestLowers mb hMbRest
                      have hMbNe : mBlock.id ≠ mb.id := by
                        intro heq
                        exact hSubNd.1 (heq ▸ List.mem_map.mpr ⟨mb, hMbRest, rfl⟩)
                      have hTblEq : AList.lookup table mb.id = AList.lookup restTable mb.id := by
                        simp [table, AList.lookup, hMbNe]
                      refine ⟨sb, List.mem_cons_of_mem _ (List.mem_append_right _ hsbMem), hsbId, ?_, ?_⟩
                      · rw [hTblEq]; exact hsbE
                      · rw [hTblEq]; exact hsbNE
                  · intro sb hsb sOp hsOp
                    rcases List.mem_cons.mp hsb with rfl | hSbTail
                    · cases hi : sOp.instruction with
                      | addWithOverflow t dst flag lhs rhs =>
                        refine ⟨mBlock, List.mem_cons_self, ?_⟩
                        simp only [table, AList.lookup, ↓reduceIte, Option.getD_some, segmentAddOps]
                        rcases List.mem_append.mp hsOp with hES | hSB
                        · have hNo := hESNoAdd sOp hES
                          rw [hi] at hNo; exact hNo.elim
                        · exact List.mem_append_left _ (mem_addOpsOfBody_of_addWithOverflow headBlock hSB hi)
                      | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
                      | destructure _ _ | call _ _ _ => trivial
                    · rcases List.mem_append.mp hSbTail with hEx | hR
                      · cases hi : sOp.instruction with
                        | addWithOverflow t dst flag lhs rhs =>
                          refine ⟨mBlock, List.mem_cons_self, ?_⟩
                          simp only [table, AList.lookup, ↓reduceIte, Option.getD_some, segmentAddOps]
                          exact List.mem_append_right _
                            (List.mem_flatMap.mpr ⟨sb, hEx, mem_addOpsOfBody_of_addWithOverflow sb hsOp hi⟩)
                        | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
                        | destructure _ _ | call _ _ _ => trivial
                      · have hRA := hRestAcc sb hR sOp hsOp
                        cases hi : sOp.instruction with
                        | addWithOverflow t dst flag lhs rhs =>
                          rw [hi] at hRA
                          obtain ⟨mb, hmb, hInEm⟩ := hRA
                          have hMbNe : mBlock.id ≠ mb.id := by
                            intro heq
                            exact hSubNd.1 (heq ▸ List.mem_map.mpr ⟨mb, hmb, rfl⟩)
                          exact ⟨mb, List.mem_cons_of_mem _ hmb, by simpa [table, AList.lookup, hMbNe] using hInEm⟩
                        | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
                        | destructure _ _ | call _ _ _ => trivial
            obtain ⟨table, _, hAllBlks, hAllAcc⟩ :=
              hBlksLowers mGraph.blocks.toList (computeBlockPlans mLocals mGraph).2
                (mGraph.blocks.toList.foldl (fun acc (b : EarlyMemBlock slice) => max acc (b.id.id + 1)) 0)
                blocks nr nb hNd (fun _ h => h) (fun _ h => by simpa [sGraph] using h) hb
            refine ⟨rfl, ⟨id, envAt, fun bid => (AList.lookup table bid).getD [], rfl,
              fun mBlock hMB => by
                obtain ⟨sb, hsb, hid, hE, hNE⟩ := hAllBlks mBlock hMB
                exact ⟨sb, by simpa [sGraph] using hsb, hid, hE, hNE⟩,
              fun sBlock hSB sOp hSOp => by
                have hA := hAllAcc sBlock (by simpa [sGraph] using hSB) sOp hSOp
                cases hi : sOp.instruction with
                | addWithOverflow _ _ _ _ _ =>
                  rw [hi] at hA
                  exact hA
                | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
                | destructure _ _ | call _ _ _ => trivial⟩, ?_⟩
            intro mBlock hMBlk mOp hMOp hRes sBlock hSBlk sOp hSOp hOrigEq
            have hNoCollTrue : noResidualAddOriginCollision mGraph sGraph = true := by
              cases hc : noResidualAddOriginCollision mGraph sGraph with
              | true => rfl
              | false =>
                dsimp only [sGraph] at hc
                rw [hc] at hNoColl
                cases hNoColl rfl
            unfold noResidualAddOriginCollision at hNoCollTrue
            have hBlkAll := List.all_eq_true.mp hNoCollTrue sBlock hSBlk
            have hOpOk := List.all_eq_true.mp hBlkAll sOp hSOp
            cases hi : sOp.instruction with
            | @op opcode _ _ _ _ _ _ =>
              cases opcode with
              | arithmetic mop =>
                cases mop with
                | plain aop =>
                  cases aop with
                  | add =>
                    rw [hi] at hOpOk
                    have hInRes : sOp.origin ∈ mGraph.blocks.toList.flatMap fun blk =>
                        blk.body.filterMap fun op =>
                          if hasResidualAddBool op.instruction then some op.origin else none := by
                      refine List.mem_flatMap.mpr ⟨mBlock, hMBlk, List.mem_filterMap.mpr ⟨mOp, hMOp, ?_⟩⟩
                      rw [(hasResidualAddBool_eq_true_iff mOp.instruction).mpr hRes, hOrigEq]
                      rfl
                    have hContains : (mGraph.blocks.toList.flatMap fun blk =>
                        blk.body.filterMap fun op =>
                          if hasResidualAddBool op.instruction then some op.origin else none).contains sOp.origin = true := by
                      rw [List.contains_eq_mem]
                      exact decide_eq_true hInRes
                    rw [hContains] at hOpOk
                    cases hOpOk
                  | sub | mul | div | rem | shl | shr => trivial
                | wrapping _ | saturating _ => trivial
              | read | named _ => trivial
            | addWithOverflow _ _ _ _ _ | load _ _ | store _ _
            | beginLifetime _ | endLifetime _ | destructure _ _ | call _ _ _ => trivial

private theorem lowerFunctions_pair_mem {slice : Slice}
    {storage : AList FnId (AList PlaceId StorageClass)} {globalFallback : Option Origin}
    {mFns : AList FnId (LocalTypes EarlyTy × EarlyMemGraph slice)}
    {sFns : AList FnId (LocalTypes EarlyTy × EarlySSAGraph slice)}
    (h : lowerFunctions storage globalFallback mFns = .ok sFns) :
    (∀ fn mLocals mGraph, (fn, mLocals, mGraph) ∈ mFns →
      ∃ sLocals sGraph, (fn, sLocals, sGraph) ∈ sFns ∧
        lowerFunction storage globalFallback (fn, mLocals, mGraph) = .ok (fn, sLocals, sGraph)) ∧
    (∀ fn sLocals sGraph, (fn, sLocals, sGraph) ∈ sFns →
      ∃ mLocals mGraph, (fn, mLocals, mGraph) ∈ mFns ∧
        lowerFunction storage globalFallback (fn, mLocals, mGraph) = .ok (fn, sLocals, sGraph)) := by
  induction mFns generalizing sFns with
  | nil =>
    simp only [lowerFunctions] at h
    cases Except.ok.inj h
    exact ⟨fun _ _ _ hm => (List.not_mem_nil hm).elim, fun _ _ _ hm => (List.not_mem_nil hm).elim⟩
  | cons hd rest ih =>
    rcases hd with ⟨fn0, ml0, mg0⟩
    simp only [lowerFunctions, bind, Except.bind] at h
    cases h1 : lowerFunction storage globalFallback (fn0, ml0, mg0) with
    | error e => simp [h1] at h
    | ok lf =>
      rcases lf with ⟨fn', sl', sg'⟩
      simp only [h1] at h
      cases h2 : lowerFunctions storage globalFallback rest with
      | error e => simp [h2] at h
      | ok tail =>
        simp only [h2, pure, Except.pure, Except.ok.injEq] at h
        subst h
        obtain ⟨hFnEq, _, _⟩ := lowerFunction_origins h1
        subst hFnEq
        obtain ⟨ihF, ihB⟩ := ih h2
        constructor
        · intro fn ml mg hm
          rcases List.mem_cons.mp hm with hEq | hTl
          · rcases Prod.mk.inj hEq with ⟨rfl, hP⟩
            rcases Prod.mk.inj hP with ⟨rfl, rfl⟩
            exact ⟨sl', sg', List.mem_cons_self, h1⟩
          · obtain ⟨sl, sg, hIn, hLF⟩ := ihF fn ml mg hTl
            exact ⟨sl, sg, List.mem_cons_of_mem _ hIn, hLF⟩
        · intro fn sl sg hm
          rcases List.mem_cons.mp hm with hEq | hTl
          · rcases Prod.mk.inj hEq with ⟨rfl, hP⟩
            rcases Prod.mk.inj hP with ⟨rfl, rfl⟩
            exact ⟨ml0, mg0, List.mem_cons_self, h1⟩
          · obtain ⟨ml, mg, hIn, hLF⟩ := ihB fn sl sg hTl
            exact ⟨ml, mg, List.mem_cons_of_mem _ hIn, hLF⟩

/-- Every successful `buildSSA` output satisfies `ResidualAddsMatch` unconditionally
(constructively, zero `Classical.choice`). -/
theorem buildSSA_residualAddsMatch {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (hOk : buildSSA memory = .ok ssa) :
    ResidualAddsMatch memory ssa := by
  unfold buildSSA at hOk
  cases hFns : lowerFunctions memory.storage memory.origins.head? memory.functions with
  | error e => simp [hFns, bind, Except.bind] at hOk
  | ok functions =>
    simp only [hFns, bind, Except.bind] at hOk
    split at hOk
    · cases Except.ok.inj hOk
      obtain ⟨hFwd, hBwd⟩ := lowerFunctions_pair_mem hFns
      constructor
      · intro fn mLocals mGraph hMFn _
        obtain ⟨sLocals, sGraph, hSFn, hLF⟩ := hFwd fn mLocals mGraph hMFn
        obtain ⟨_, hLow, hNoColl⟩ := lowerFunction_lowersFrom hLF
        refine ⟨sLocals, sGraph, hSFn, hLow, fun mb hmb mo hmo hres sb hsb so hso horig => ?_⟩
        have hF := hNoColl mb hmb mo hmo hres sb hsb so hso horig
        cases hi : so.instruction with
        | @op opcode _ _ _ _ _ _ =>
          cases opcode with
          | arithmetic mop =>
            cases mop with
            | plain aop =>
              cases aop with
              | add => rw [hi] at hF; exact hF
              | sub | mul | div | rem | shl | shr => trivial
            | wrapping _ | saturating _ => trivial
          | read | named _ => trivial
        | addWithOverflow _ _ _ _ _ | load _ _ | store _ _
        | beginLifetime _ | endLifetime _ | destructure _ _ | call _ _ _ => trivial
      · intro fn sLocals sGraph hSFn sBlock hSBlk sOp hSOp
        cases hi : sOp.instruction with
        | addWithOverflow t dst flag lhs rhs =>
          obtain ⟨mLocals, mGraph, hMFn, hLF⟩ := hBwd fn sLocals sGraph hSFn
          obtain ⟨_, hLow, _⟩ := lowerFunction_lowersFrom hLF
          have hSOp' : ⟨sOp.origin, .addWithOverflow t dst flag lhs rhs⟩ ∈ sBlock.body := by
            rcases sOp with ⟨orig, inst⟩
            dsimp only at hi
            subst hi
            exact hSOp
          obtain ⟨hNe, mBlock, hMBlk, mOp, hMOp, hOrigEq, hCase⟩ :=
            hLow.addWithOverflow_accounted hSBlk hSOp'
          refine ⟨hNe, mLocals, mGraph, hMFn, ?_⟩
          rcases hCase with ⟨mDst, mLhs, mRhs, _, _, _, _, _, hRes, _⟩ | ⟨mDst, mFlag, mLhs, mRhs, _, _, hAddEq, _⟩
          · exact .inl ⟨⟨mBlock, hMBlk, mOp, hMOp, hRes.hasResidualAdd⟩, hLow⟩
          · -- Constructively decide `mGraph.HasResidualAdd` using `hasResidualAddBool`.
            cases hAny : mGraph.blocks.toList.any (fun b => b.body.any fun op => hasResidualAddBool op.instruction) with
            | true =>
              obtain ⟨rb, hrb, hOpsAny⟩ := List.any_eq_true.mp hAny
              obtain ⟨ro, hro, hRoBool⟩ := List.any_eq_true.mp hOpsAny
              exact .inl ⟨⟨rb, hrb, ro, hro, (hasResidualAddBool_eq_true_iff ro.instruction).mp hRoBool⟩, hLow⟩
            | false =>
              have hNoRes : ¬ mGraph.HasResidualAdd := by
                rintro ⟨rb, hrb, ro, hro, hResRo⟩
                have hTrue : mGraph.blocks.toList.any (fun b => b.body.any fun op => hasResidualAddBool op.instruction) = true :=
                  List.any_eq_true.mpr ⟨rb, hrb,
                    List.any_eq_true.mpr ⟨ro, hro, (hasResidualAddBool_eq_true_iff ro.instruction).mpr hResRo⟩⟩
                rw [hAny] at hTrue; cases hTrue
              exact .inr ⟨hNoRes, mBlock, hMBlk, mOp, hMOp, hOrigEq, by rw [hAddEq]⟩
        | op _ _ _ _ | load _ _ | store _ _ | beginLifetime _ | endLifetime _
        | destructure _ _ | call _ _ _ => trivial
    · cases hOk

/-- After successful construction the remaining `BuildsSSA` obligation is precisely
execution refinement, including traces, divergence, and safety. -/
theorem buildSSA_buildsSSA_iff {slice : Slice} {profile : Profile}
    {memory : EarlyMem slice profile} {ssa : EarlySSA slice profile}
    (ok : buildSSA memory = .ok ssa) :
    BuildsSSA (language := sliceLanguage slice) memory ssa ↔
      BehaviorRefinement (Memory.Execution (language := sliceLanguage slice))
        (SSA.Execution (language := sliceLanguage slice))
        (Memory.Execution (language := sliceLanguage slice)).result
        (SSA.Execution (language := sliceLanguage slice)).result memory ssa := by
  constructor
  · exact fun built => built.2.2.2.2.2.2
  · intro refines
    obtain ⟨project, entry, layouts, signatures, declarations, _⟩ := buildSSA_metadata ok
    exact ⟨project, entry, layouts, ⟨signatures, declarations⟩, buildSSA_preservesOrigins ok,
      buildSSA_residualAddsMatch ok, refines⟩

end Concrete.SSA.Build
