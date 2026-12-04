import Concrete.Memory.SSARenamingCheck.Work
import Concrete.Memory.ReferenceSSAAnalysis
import Concrete.Interfaces.Pipeline
import Concrete.Validation.RegisterFormation

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

/-- Register placement preserves declared materialized locals. The source
storage table can also contain unused keys without a local declaration. -/
structure FrameCompat (memory : Memory lang profile) (ssa : SSA lang profile) (fn : FnId) : Prop where
  types : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.rootType fn p = some ty
  classes : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.classAt fn p = some .materialized
  layouts : ∀ p, (ssa.regView (language := language)).metaView.layoutAt fn p = memory.layoutAt fn p
  mutable : ∀ p ty, memory.rootType fn p = some ty → memory.classAt fn p = some .materialized →
    ((AList.lookup (ssa.regView (language := language)).metaView.mutableLocals fn).getD []).contains p =
      ((AList.lookup memory.mutableLocals fn).getD []).contains p

end Concrete.Memory.SSARenaming

namespace Concrete.Memory.SSAStaticCheck

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.Core.SourcePathSpan ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (FrameCompat)
open Concrete.Memory.SSARenamingCheck

abbrev Mem (slice : Slice) (profile : Profile) := Memory (sliceLoweringLanguage slice) profile
abbrev Reg (slice : Slice) (profile : Profile) := SSA (sliceLoweringLanguage slice) profile

variable {slice : Slice} {profile : Profile}

open ReferenceSSA (EarlyLowering classifyResidualAdd)

universe u
variable {P I T : Type} {A B : Type u}

private structure InstructionRow (P I T : Type) where
  fn : FnId
  locals : LocalTypes EarlyTy
  graph : CFG P I T
  block : Block P I T
  index : Nat
  op : I

private def InstructionRow.occ (row : InstructionRow P I T) : Occurrence :=
  ⟨row.fn, row.block.id, .instruction row.index⟩

private def instructionRows (functions : AList FnId (LocalTypes EarlyTy × CFG P I T)) :
    List (InstructionRow P I T) :=
  functions.flatMap fun (fn, locals, graph) =>
    graph.blocks.toList.flatMap fun block =>
      block.body.zipIdx.map fun (op, idx) => ⟨fn, locals, graph, block, idx, op⟩

private theorem mem_instructionRows {functions : AList FnId (LocalTypes EarlyTy × CFG P I T)}
    {row : InstructionRow P I T} :
    row ∈ instructionRows functions ↔
      (row.fn, row.locals, row.graph) ∈ functions ∧ row.block ∈ row.graph.blocks.toList ∧
        row.block.body[row.index]? = some row.op := by
  obtain ⟨fn, locals, graph, block, idx, op⟩ := row
  simp only [instructionRows, List.mem_flatMap, List.mem_map]
  constructor
  · rintro ⟨⟨f, ls, cfg⟩, hf, b, hb, ⟨i, n⟩, hn, eq⟩
    cases eq
    exact ⟨hf, hb, List.mem_zipIdx_iff_getElem?.mp hn⟩
  · rintro ⟨hf, hb, atIdx⟩
    exact ⟨_, hf, _, hb, _, List.mk_mem_zipIdx_iff_getElem?.mpr atIdx, rfl⟩

private inductive AddKind where
  | plain (ty : EarlyTy)
  | checked (width : IntTy)
  deriving DecidableEq

private inductive SourceAdd (inst : MemoryInst (EarlyLowering slice)) : Type where
  | plain (ty : EarlyTy) (valid : inst.IsNonResidualPlainAddAt ty)
  | checked (t : IntTy)
      (valid : ∃ dst flag lhs rhs, inst = .addWithOverflow t dst flag lhs rhs)
  | residual (t : IntTy) (valid : inst.IsResidualPlainAdd t)

private def sourceAdd (inst : MemoryInst (EarlyLowering slice)) : Option (Option (SourceAdd inst)) :=
  match classifyResidualAdd inst with
  | .residual t dst lhs rhs _ _ _ active => some (some (.residual t ⟨dst, lhs, rhs, .mk active⟩))
  | .malformed _ => none
  | .other _ =>
    match inst with
    | .op (opcode := .arithmetic (.plain .add)) (ty := ty) _ _ _ checks _ =>
      if h : checks.all (·.disposition != .residual) = true then
        some (some (.plain ty ⟨rfl, rfl, h⟩))
      else none
    | .addWithOverflow t dst flag lhs rhs => some (some (.checked t ⟨dst, flag, lhs, rhs, rfl⟩))
    | _ => some none

private theorem sourceAdd_residual {inst : MemoryInst (EarlyLowering slice)} {result : Option (SourceAdd inst)}
    (residual : inst.HasResidualAdd) (accepted : sourceAdd inst = some result) :
    ∃ t valid, result = some (SourceAdd.residual t valid) := by
  unfold sourceAdd at accepted
  generalize classifyResidualAdd inst = view at accepted
  cases view with
  | residual => cases accepted; exact ⟨_, _, rfl⟩
  | malformed => contradiction
  | other absent => exact False.elim (absent residual)

private def destDisjoint {a b : EarlyTy} (dst : SSADest EarlyTy a) (flag : SSADest EarlyTy b) :
    Decidable (dst.Disjoint flag) := by
  cases dst <;> cases flag <;> unfold SSADest.Disjoint <;> infer_instance

private def readsValue {ty : EarlyTy} (val : SSAValue EarlyTy ty) :
    (read : SSARead EarlyTy (EarlyLowering slice).literal ty) → Decidable (read = .value val)
  | .value other => decidable_of_iff (other.id = val.id) (by cases other; cases val; simp)
  | .literal _ => isFalse (by intro h; cases h)

private def argReadsValue {ty : EarlyTy} (val : SSAValue EarlyTy ty)
    (arg : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) :
    Decidable (arg = ⟨ty, .value val⟩) := by
  obtain ⟨actual, read⟩ := arg
  if h : actual = ty then
    subst actual
    letI := readsValue (slice := slice) val read
    exact decidable_of_iff (read = .value val) (by simp)
  else exact isFalse (fun eq => h (congrArg Sigma.fst eq))

private def guardShape (graph : SSAGraph (EarlyLowering slice))
    (block : SSABlock (EarlyLowering slice)) (idx : Nat) (origin : Origin) (t : IntTy)
    (dst : SSAValue EarlyTy ((EarlyLowering slice).intTy t))
    (flag : SSAValue EarlyTy (EarlyLowering slice).bool) (lhs rhs)
    (fetched : block.body[idx]? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs))) :
    Option (PLift (idx + 1 = block.body.length ∧ ∃ no cont param,
      graph.BlockGuardsAddWithOverflow block t origin dst flag lhs rhs no cont param)) := do
  if h : idx + 1 = block.body.length ∧ dst.id ≠ flag.id then
    match ending : block.ending with
    | .branch test yes no => do
      let _ : Decidable (test = .value flag) := readsValue (slice := slice) flag test
      let trap ← (graph.blocks.toList.find? (fun b => b.id == yes.target)).attach
      let cont ← (graph.blocks.toList.find? (fun b => b.id == no.target)).attach
      have trapSpec := List.find?_some trap.property
      have contSpec := List.find?_some cont.property
      match trapEnd : trap.val.ending with
      | .trap .overflow trapOrigin => do
        if shape : test = .value flag ∧ yes.arguments.isEmpty = true ∧
            trap.val.params.isEmpty = true ∧ trap.val.body.isEmpty = true ∧ trapOrigin = origin ∧
            cont.val.id ≠ trap.val.id ∧ no.arguments.map Sigma.fst = cont.val.params.map Sigma.fst then do
          let arg ← (no.arguments.zipIdx.find? fun (arg, _) =>
            letI := argReadsValue (slice := slice) dst arg
            decide (arg = ⟨_, .value dst⟩)).attach
          let param ← (cont.val.params[arg.val.2]?).attach
          have argEq : arg.val.1 = ⟨_, .value dst⟩ := by
            have found := List.find?_some arg.property
            let _ := argReadsValue (slice := slice) dst arg.val.1
            exact of_decide_eq_true found
          have argAt : no.arguments[arg.val.2]? = some ⟨_, .value dst⟩ := by
            have member := List.mem_zipIdx_iff_getElem?.mp (List.mem_of_find?_eq_some arg.property)
            simpa [argEq] using member
          return ⟨by
            have types := congrArg (fun types : List EarlyTy => types[arg.val.2]?) shape.2.2.2.2.2.2
            simp [List.getElem?_map, argAt, param.property] at types
            generalize paramEq : param.val = value at types
            obtain ⟨ty, val⟩ := value
            change (EarlyLowering slice).intTy t = ty at types
            subst ty
            have last : block.body.getLast? =
                some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs)) := by
              rw [List.getLast?_eq_getElem?, ← h.1, Nat.add_sub_cancel]
              exact fetched
            exact ⟨h.1, no, cont.val, val, h.2, last, yes, trap.val,
              shape.1 ▸ ending, List.isEmpty_iff.mp shape.2.1,
              List.mem_of_find?_eq_some trap.property, eq_of_beq trapSpec,
              List.isEmpty_iff.mp shape.2.2.1, List.isEmpty_iff.mp shape.2.2.2.1,
              shape.2.2.2.2.1 ▸ trapEnd, List.mem_of_find?_eq_some cont.property,
              eq_of_beq contSpec, shape.2.2.2.2.2.1, shape.2.2.2.2.2.2,
              arg.val.2, argAt, param.property.trans (congrArg some paramEq)⟩⟩
        else none
      | _ => none
    | _ => none
  else none

private theorem filterMapM_spec {f : A → Option (Option B)} {rows : List A} {out : List B}
    (accepted : rows.filterMapM f = some out) :
    (∀ a ∈ rows, ∃ result, f a = some result) ∧
      ∀ b, b ∈ out ↔ ∃ a ∈ rows, f a = some (some b) := by
  induction rows generalizing out with
  | nil =>
    cases accepted
    simp
  | cons a rows ih =>
    cases ha : f a with
    | none => simp [List.filterMapM_cons, ha] at accepted
    | some result =>
      cases result with
      | none =>
        simp [List.filterMapM_cons, ha] at accepted
        obtain ⟨valid, members⟩ := ih accepted
        simp [List.mem_cons, exists_eq_or_imp, ha, members]
        exact valid
      | some b =>
        cases tail : rows.filterMapM f with
        | none => simp [List.filterMapM_cons, ha, tail] at accepted
        | some rest =>
          simp [List.filterMapM_cons, ha, tail] at accepted
          subst out
          obtain ⟨valid, members⟩ := ih tail
          constructor
          · intro row member
            rcases List.mem_cons.mp member with rfl | member
            · exact ⟨_, ha⟩
            · exact valid _ member
          · simp [List.mem_cons, ha, members, eq_comm]

private abbrev SourceRow (slice : Slice) :=
  InstructionRow (Sigma (MemoryPlace EarlyTy)) (LocatedOp (MemoryInst (EarlyLowering slice)))
    (MemoryTerm (EarlyLowering slice))

private abbrev TargetRow (slice : Slice) :=
  InstructionRow (Sigma (SSAValue EarlyTy)) (SSAOp (EarlyLowering slice))
    (Terminator (Sigma (SSARead EarlyTy (EarlyLowering slice).literal))
      (SSARead EarlyTy (EarlyLowering slice).literal (EarlyLowering slice).bool))

private structure SourceEntry (m : Mem slice profile) where
  occ : Occurrence
  op : LocatedOp (MemoryInst (EarlyLowering slice))
  atOp : m.InstructionAt occ op
  add : SourceAdd op.instruction

variable {m : Mem slice profile} {s : Reg slice profile}

private def sourceEntry {m : Mem slice profile}
    (row : {r : SourceRow slice // r ∈ instructionRows m.functions}) :
    Option (Option (SourceEntry m)) := do
  let classification ← sourceAdd row.val.op.instruction
  let ⟨fn, block, fetched⟩ := mem_instructionRows.mp row.property
  return classification.map fun add =>
    ⟨row.val.occ, row.val.op, ⟨_, _, _, _, fn, block, rfl, rfl, fetched⟩, add⟩

private def SourceEntry.priority (entry : SourceEntry m) : Nat :=
  match entry.add with
  | .residual .. => 0
  | .checked .. => 1
  | .plain .. => 2

private def SourceEntry.kind (entry : SourceEntry m) : AddKind :=
  match entry.add with
  | .residual t _ | .checked t _ => .checked t
  | .plain ty _ => .plain ty

private structure TargetEntry (s : Reg slice profile) where
  occ : Occurrence
  origin : Origin
  kind : AddKind
  evidence : match kind with
    | .plain ty => ∃ inst, s.InstructionAt occ (.located origin inst) ∧ inst.IsPlainAddAt ty
    | .checked t => ∃ dst flag lhs rhs,
        s.InstructionAt occ (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧ dst.Disjoint flag
  guard : match kind with
    | .checked t => Option (PLift (s.GuardAt occ t origin))
    | .plain _ => Unit

private def TargetEntry.isGuard (entry : TargetEntry s) : Bool :=
  match entry with
  | ⟨_, _, .checked _, _, guard⟩ => guard.isSome
  | ⟨_, _, .plain _, _, _⟩ => false

private def targetEntryAt {s : Reg slice profile} (row : TargetRow slice)
    (inFunction : (row.fn, row.locals, row.graph) ∈ s.functions)
    (inGraph : row.block ∈ row.graph.blocks.toList) (op : SSAOp (EarlyLowering slice))
    (fetched : row.block.body[row.index]? = some op) :
    Option (Option (TargetEntry s)) :=
  match op with
  | .located origin (.op (opcode := opcode) (ty := ty) dst operation args checks addresses) =>
    if plain : opcode = .arithmetic (.plain .add) then
      some (some ⟨row.occ, origin, .plain ty,
        ⟨.op dst operation args checks addresses,
          ⟨_, _, _, _, inFunction, inGraph, rfl, rfl, fetched⟩, plain, rfl⟩, ()⟩)
    else some none
  | .located origin (.addWithOverflow t dst flag lhs rhs) =>
    letI := destDisjoint dst flag
    if valid : dst.Disjoint flag then
      let guard := match dst, flag with
        | .reg sum, .reg overflow =>
          (guardShape row.graph row.block row.index origin t sum overflow lhs rhs fetched).map
            (fun proof => ⟨by
              obtain ⟨last, no, cont, param, guarded⟩ := proof.down
              exact ⟨_, _, _, _, _, _, _, _, no, cont, param, inFunction, inGraph, rfl, rfl, last, fetched, guarded⟩⟩)
        | _, _ => none
      some (some ⟨row.occ, origin, .checked t,
        ⟨dst, flag, lhs, rhs, ⟨_, _, _, _, inFunction, inGraph, rfl, rfl, fetched⟩, valid⟩, guard⟩)
    else none
  | _ => some none

private def targetEntry {s : Reg slice profile}
    (row : {r : TargetRow slice // r ∈ instructionRows s.functions}) :
    Option (Option (TargetEntry s)) :=
  let facts := mem_instructionRows.mp row.property
  targetEntryAt row.val facts.1 facts.2.1 row.val.op facts.2.2

private def eligible (src : SourceEntry m) (dst : TargetEntry s) : Bool :=
  decide (src.occ.fn = dst.occ.fn ∧ src.op.origin = dst.origin ∧ src.kind = dst.kind) &&
    (src.priority != 0 || dst.isGuard)

private def Paired {m : Mem slice profile} {s : Reg slice profile} (src : SourceEntry m) (dst : TargetEntry s) : Prop :=
  (src.priority = 0 → CheckedAddPair m s src.occ dst.occ) ∧
    match dst.kind with
    | .checked _ => CheckedAddPair m s src.occ dst.occ
    | .plain _ => PlainAddPair m s src.occ dst.occ

private theorem eligible_sound {m : Mem slice profile} {s : Reg slice profile}
    {src : SourceEntry m} {dst : TargetEntry s} (ok : eligible src dst = true) : Paired src dst := by
  obtain ⟨fn, op, atOp, add⟩ := src
  obtain ⟨occ, origin, kind, evidence, guard⟩ := dst
  cases add with
  | plain ty valid => ?_
  | checked width valid => ?_
  | residual width valid => ?_
  all_goals cases kind <;>
    simp [eligible, SourceEntry.kind, SourceEntry.priority, TargetEntry.isGuard, and_assoc] at ok
  · obtain ⟨sameFn, rfl, rfl⟩ := ok
    obtain ⟨inst, atInst, plain⟩ := evidence
    exact ⟨by simp [SourceEntry.priority], sameFn, _, _, op.instruction, inst, atOp, atInst, valid, plain⟩
  · obtain ⟨sameFn, rfl, rfl⟩ := ok
    obtain ⟨md, mf, ml, mr, isChecked⟩ := valid
    obtain ⟨dst, flag, lhs, rhs, atInst, disjoint⟩ := evidence
    exact ⟨by simp [SourceEntry.priority], sameFn, _, _, Or.inr
      ⟨md, mf, ml, mr, dst, flag, lhs, rhs, isChecked ▸ atOp, atInst, disjoint⟩⟩
  · obtain ⟨sameFn, rfl, rfl, hasGuard⟩ := ok
    obtain ⟨⟨guarded⟩, _⟩ := Option.isSome_iff_exists.mp hasGuard
    have pair : CheckedAddPair m s fn occ :=
      ⟨sameFn, _, _, Or.inl ⟨op.instruction, atOp, valid, guarded⟩⟩
    exact ⟨fun _ => pair, pair⟩

/-- Select and remove the first eligible row in stored order. -/
private def takeMatch (eligible : B → Bool) : List B → Option (B × List B)
  | [] => none
  | b :: bs =>
    if eligible b then some (b, bs)
    else (takeMatch eligible bs).map fun (found, rest) => (found, b :: rest)

private theorem takeMatch_spec {eligible : B → Bool} {rows rest : List B} {chosen : B}
    (picked : takeMatch eligible rows = some (chosen, rest)) :
    eligible chosen = true ∧ rows.Perm (chosen :: rest) := by
  induction rows generalizing rest with
  | nil => simp [takeMatch] at picked
  | cons b rows ih =>
    by_cases accepts : eligible b = true
    · simp [takeMatch, accepts] at picked
      obtain ⟨rfl, rfl⟩ := picked
      exact ⟨accepts, .refl _⟩
    · cases next : takeMatch eligible rows with
      | none => simp [takeMatch, accepts, next] at picked
      | some hit =>
        obtain ⟨found, remaining⟩ := hit
        simp [takeMatch, accepts, next] at picked
        obtain ⟨rfl, rfl⟩ := picked
        obtain ⟨ok, perm⟩ := ih next
        exact ⟨ok, (perm.cons b).trans (.swap _ _ _)⟩

private def matchAll (eligible : A → B → Bool) :
    List A → List B → Option (List (A × B))
  | [], [] => some []
  | [], _ :: _ => none
  | a :: as, bs => do
    let (b, rest) ← takeMatch (eligible a) bs
    return (a, b) :: (← matchAll eligible as rest)

private def takeMatchMetered {B : Type} (site : Occurrence) (eligible : B → Bool) :
    (rows : List B) → CheckM { hit : Option (B × List B) // hit = takeMatch eligible rows }
  | [] => pure ⟨none, rfl⟩
  | row :: rest => do
    tick site
    if h : eligible row = true then
      return ⟨some (row, rest), by simp [takeMatch, h]⟩
    else
      let tail ← takeMatchMetered site eligible rest
      return ⟨tail.val.map (fun (found, remaining) => (found, row :: remaining)), by
        simp [takeMatch, h, tail.property]⟩

private def matchAllMetered {A B : Type} (site : Occurrence) (eligible : A → B → Bool) :
    (sources : List A) → (targets : List B) →
    CheckM { pairs : Option (List (A × B)) // pairs = matchAll eligible sources targets }
  | [], [] => pure ⟨some [], rfl⟩
  | [], _ :: _ => pure ⟨none, rfl⟩
  | src :: sources, targets => do
    tick site
    let selected ← takeMatchMetered site (eligible src) targets
    match hit : selected.val with
    | none => return ⟨none, by simp [matchAll, ← selected.property, hit]⟩
    | some (dst, remaining) =>
      let tail ← matchAllMetered site eligible sources remaining
      return ⟨tail.val.bind (fun rest => some ((src, dst) :: rest)), by
        simp [matchAll, ← selected.property, hit, ← tail.property]⟩

private theorem matchAll_spec {eligible : A → B → Bool} {sources : List A} {targets : List B}
    {pairs : List (A × B)} (matched : matchAll eligible sources targets = some pairs) :
    pairs.map Prod.fst = sources ∧ targets.Perm (pairs.map Prod.snd) ∧
      ∀ pair ∈ pairs, eligible pair.1 pair.2 = true := by
  induction sources generalizing targets pairs with
  | nil =>
    cases targets <;> simp [matchAll] at matched
    subst pairs
    simp
  | cons a as ih =>
    cases hit : takeMatch (eligible a) targets with
    | none => simp [matchAll, hit] at matched
    | some hitPair =>
      obtain ⟨b, rest⟩ := hitPair
      cases tail : matchAll eligible as rest with
      | none => simp [matchAll, hit, tail] at matched
      | some remaining =>
        simp [matchAll, hit, tail] at matched
        subst pairs
        obtain ⟨accepted, perm⟩ := takeMatch_spec hit
        obtain ⟨sourcesEq, targetsPerm, all⟩ := ih tail
        refine ⟨by simp [sourcesEq], perm.trans (targetsPerm.cons b), ?_⟩
        intro pair member
        rcases List.mem_cons.mp member with rfl | member
        · exact accepted
        · exact all _ member

private def reserveResidualFirst {m : Mem slice profile} (sources : List (SourceEntry m)) :
    List (SourceEntry m) :=
  sources.filter (·.priority == 0) ++ sources.filter (·.priority == 1) ++
    sources.filter (·.priority == 2)

private theorem mem_reserveResidualFirst {m : Mem slice profile} {sources : List (SourceEntry m)}
    {entry : SourceEntry m} (member : entry ∈ sources) : entry ∈ reserveResidualFirst sources := by
  have priority : entry.priority = 0 ∨ entry.priority = 1 ∨ entry.priority = 2 := by
    cases entry with
    | mk _ _ _ add => cases add <;> simp [SourceEntry.priority]
  simp [reserveResidualFirst, member, priority]

private def locatePairs {m : Mem slice profile} {s : Reg slice profile}
    (pairs : List (SourceEntry m × TargetEntry s)) : List (Occurrence × Occurrence) :=
  pairs.map fun (src, dst) => (src.occ, dst.occ)

/-- Reserve guards for residual adds before matching existing checked and plain adds.
Each match is local to the function and uses the exact origin and type. -/
def addPairs (m : Mem slice profile) (s : Reg slice profile) :
    Option (List (Occurrence × Occurrence)) := do
  let sources ← (instructionRows m.functions).attach.filterMapM sourceEntry
  let targets ← (instructionRows s.functions).attach.filterMapM targetEntry
  let paired ← matchAll eligible (reserveResidualFirst sources) targets
  let pairs := locatePairs paired
  if (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup then some pairs else none

def checkAdds (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  (addPairs m s).isSome

private def chargeTargetEntry (row : TargetRow slice) : CheckM Unit := do
  match row.op with
  | .located _ (.addWithOverflow _ (.reg _) (.reg _) _ _) =>
    chargeRows row.occ row.block.body
    if row.index + 1 = row.block.body.length then
      if let .branch _ _ no := row.block.ending then
        for _ in row.graph.blocks do tick row.occ
        chargeRows row.occ no.arguments
        if let some cont := row.graph.blocks.find? (fun block => block.id == no.target) then
          chargeRows row.occ cont.params
  | _ => pure ()

private def chargeSourceEntry (row : SourceRow slice) : CheckM Unit := do
  if let .op _ _ _ checks addresses := row.op.instruction then
    chargeRows row.occ checks
    chargeRows row.occ addresses

/-- Check add pairing with the same stored-order matching rule as addPairs.
Every candidate examined by the matcher spends a unit. -/
def checkAddsMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence) :
    CheckM (PLift (checkAdds m s = true)) := do
  let rule : RuleId := ⟨``ResidualAddsMatch, 1⟩
  let sourceRows := instructionRows m.functions
  let targetRows := instructionRows s.functions
  for row in sourceRows do
    tick row.occ
    chargeSourceEntry row
  for row in targetRows do
    tick row.occ
    chargeTargetEntry row
  match hs : sourceRows.attach.filterMapM sourceEntry with
  | none => reject rule site
  | some sources =>
    match ht : targetRows.attach.filterMapM targetEntry with
    | none => reject rule site
    | some targets =>
      chargeRows site sources
      let paired ← matchAllMetered site eligible (reserveResidualFirst sources) targets
      match hp : paired.val with
      | none => reject rule site
      | some rows =>
        let pairs := locatePairs rows
        chargeRows site pairs
        let left ← checkDistinct rule site (pairs.map Prod.fst)
        let right ← checkDistinct rule site (pairs.map Prod.snd)
        return ⟨by
          have matched := paired.property.symm.trans hp
          unfold checkAdds addPairs
          change (do
            let src ← sourceRows.attach.filterMapM sourceEntry
            let dst ← targetRows.attach.filterMapM targetEntry
            let matched ← matchAll eligible (reserveResidualFirst src) dst
            let located := locatePairs matched
            if (located.map Prod.fst).Nodup ∧ (located.map Prod.snd).Nodup
              then some located else none).isSome = true
          simp [hs, ht, matched, show (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup
            from ⟨left.down, right.down⟩, ← show pairs = locatePairs rows from rfl]⟩

private theorem row_of_instructionAt {functions : AList FnId (LocalTypes EarlyTy × CFG P I T)}
    {occ : Occurrence} {op : I}
    (atOp : ∃ locals graph block idx,
      (occ.fn, locals, graph) ∈ functions ∧ block ∈ graph.blocks.toList ∧
      block.id = occ.block ∧ occ.slot = .instruction idx ∧ block.body[idx]? = some op) :
    ∃ row : {r : InstructionRow P I T // r ∈ instructionRows functions},
      row.val.occ = occ ∧ row.val.op = op := by
  obtain ⟨locals, graph, block, idx, fn, inGraph, id, slot, fetched⟩ := atOp
  refine ⟨⟨⟨occ.fn, locals, graph, block, idx, op⟩, mem_instructionRows.mpr ⟨fn, inGraph, fetched⟩⟩,
    ?_, rfl⟩
  cases occ
  simp_all [InstructionRow.occ]

private theorem sourceEntry_covers {m : Mem slice profile}
    {row : {r : SourceRow slice // r ∈ instructionRows m.functions}} {result}
    (accepted : sourceEntry row = some result) (residual : row.val.op.instruction.HasResidualAdd) :
    ∃ entry, result = some entry ∧ entry.occ = row.val.occ ∧ entry.priority = 0 := by
  cases classified : sourceAdd row.val.op.instruction with
  | none => simp [sourceEntry, classified] at accepted
  | some add =>
    obtain ⟨_, _, rfl⟩ := sourceAdd_residual residual classified
    simp [sourceEntry, classified] at accepted
    subst result
    exact ⟨_, rfl, rfl, rfl⟩

private theorem targetEntry_checked {s : Reg slice profile} (row : TargetRow slice)
    (fn : (row.fn, row.locals, row.graph) ∈ s.functions) (block : row.block ∈ row.graph.blocks.toList)
    {origin t dst flag lhs rhs}
    (fetched : row.block.body[row.index]? = some (.located origin (.addWithOverflow t dst flag lhs rhs)))
    {result} (accepted : targetEntryAt row fn block _ fetched = some result) :
    ∃ entry, result = some entry ∧ entry.occ = row.occ ∧ entry.kind = .checked t := by
  simp only [targetEntryAt] at accepted
  split at accepted
  next => cases accepted; exact ⟨_, rfl, rfl, rfl⟩
  next => contradiction

private theorem targetEntry_plain {s : Reg slice profile} (row : TargetRow slice)
    (fn : (row.fn, row.locals, row.graph) ∈ s.functions) (block : row.block ∈ row.graph.blocks.toList)
    {origin inst ty} (plain : inst.IsPlainAddAt ty)
    (fetched : row.block.body[row.index]? = some (.located origin inst))
    {result} (accepted : targetEntryAt row fn block _ fetched = some result) :
    ∃ entry, result = some entry ∧ entry.occ = row.occ ∧ entry.kind = .plain ty := by
  cases inst <;> try exact plain.elim
  case op opcode _ resultTy =>
    simp only [SSAInst.IsPlainAddAt] at plain
    obtain ⟨sameOpcode, sameType⟩ := plain
    simp [targetEntryAt, sameOpcode] at accepted
    subst result
    subst_vars
    exact ⟨_, rfl, rfl, rfl⟩

/-- Every returned certificate is injective and valid, and covers all residual
source adds and all located target adds. This is soundness of acceptance. -/
theorem addPairs_sound {m : Mem slice profile} {s : Reg slice profile}
    {pairs : List (Occurrence × Occurrence)} (accepted : addPairs m s = some pairs) :
    ResidualAddsMatch (language := sliceLanguage slice) m s := by
  unfold addPairs at accepted
  cases hs : (instructionRows m.functions).attach.filterMapM sourceEntry with
  | none => simp [hs] at accepted
  | some sources =>
    cases ht : (instructionRows s.functions).attach.filterMapM targetEntry with
    | none => simp [hs, ht] at accepted
    | some targets =>
      cases hm : matchAll eligible (reserveResidualFirst sources) targets with
      | none => simp [hs, ht, hm] at accepted
      | some paired =>
        simp only [hs, ht, Option.bind_some, bind] at accepted
        rw [hm] at accepted
        simp only [Option.bind_some] at accepted
        split at accepted
        next unique =>
          cases accepted
          obtain ⟨sourceValid, sourceMembers⟩ := filterMapM_spec hs
          obtain ⟨targetValid, targetMembers⟩ := filterMapM_spec ht
          obtain ⟨sourceProjection, targetProjection, valid⟩ := matchAll_spec hm
          have targetHit (entry : TargetEntry s) (member : entry ∈ targets) :
              ∃ src, (src, entry) ∈ paired ∧ Paired src entry := by
            have projected := targetProjection.mem_iff.mp member
            obtain ⟨⟨src, dst⟩, inside, rfl⟩ := List.mem_map.mp projected
            exact ⟨src, inside, eligible_sound (valid _ inside)⟩
          have locate (src : SourceEntry m) (dst : TargetEntry s) (inside : (src, dst) ∈ paired) :
              (src.occ, dst.occ) ∈ locatePairs paired := List.mem_map_of_mem inside
          refine ⟨_, unique.1, unique.2, ?_, ?_, ?_, ?_⟩
          · intro pair member
            obtain ⟨⟨src, dst⟩, inside, rfl⟩ := List.mem_map.mp member
            have related := (eligible_sound (valid _ inside)).2
            cases dst with
            | mk occ origin kind evidence guard =>
              cases kind
              · exact .inr related
              · exact .inl related
          · intro occ op atOp residual
            obtain ⟨row, same, opEq⟩ := row_of_instructionAt atOp
            obtain ⟨result, acceptedRow⟩ := sourceValid row (List.mem_attach _ _)
            obtain ⟨entry, rfl, entryOcc, priority⟩ :=
              sourceEntry_covers acceptedRow (opEq ▸ residual)
            have member := (sourceMembers entry).mpr ⟨row, List.mem_attach _ _, acceptedRow⟩
            have projected : entry ∈ paired.map Prod.fst := sourceProjection ▸ mem_reserveResidualFirst member
            obtain ⟨⟨src, dst⟩, inside, rfl⟩ := List.mem_map.mp projected
            have related := (eligible_sound (valid _ inside)).1 priority
            have eq : src.occ = occ := entryOcc.trans same
            exact ⟨dst.occ, eq ▸ locate src dst inside, eq ▸ related⟩
          · intro occ origin t dst flag lhs rhs atOp
            obtain ⟨row, same, opEq⟩ := row_of_instructionAt atOp
            obtain ⟨result, acceptedRow⟩ := targetValid row (List.mem_attach _ _)
            have facts := mem_instructionRows.mp row.property
            have fetched := facts.2.2.trans (congrArg some opEq)
            have atEntry : targetEntryAt row.val facts.1 facts.2.1 _ fetched = some result := by
              simpa only [targetEntry, ← opEq] using acceptedRow
            obtain ⟨entry, rfl, entryOcc, kind⟩ := targetEntry_checked _ _ _ fetched atEntry
            obtain ⟨src, inside, related⟩ := targetHit entry
              ((targetMembers entry).mpr ⟨row, List.mem_attach _ _, acceptedRow⟩)
            have proof := related.2
            rw [kind] at proof
            exact ⟨_, entryOcc.trans same ▸ locate src entry inside, entryOcc.trans same ▸ proof⟩
          · intro occ origin inst ty atOp plain
            obtain ⟨row, same, opEq⟩ := row_of_instructionAt atOp
            obtain ⟨result, acceptedRow⟩ := targetValid row (List.mem_attach _ _)
            have facts := mem_instructionRows.mp row.property
            have fetched := facts.2.2.trans (congrArg some opEq)
            have atEntry : targetEntryAt row.val facts.1 facts.2.1 _ fetched = some result := by
              simpa only [targetEntry, ← opEq] using acceptedRow
            obtain ⟨entry, rfl, entryOcc, kind⟩ := targetEntry_plain _ _ _ plain fetched atEntry
            obtain ⟨src, inside, related⟩ := targetHit entry
              ((targetMembers entry).mpr ⟨row, List.mem_attach _ _, acceptedRow⟩)
            have proof := related.2
            rw [kind] at proof
            exact ⟨_, entryOcc.trans same ▸ locate src entry inside, entryOcc.trans same ▸ proof⟩
        next => contradiction

theorem checkAdds_sound {m : Mem slice profile} {s : Reg slice profile}
    (checked : checkAdds m s = true) : ResidualAddsMatch (language := sliceLanguage slice) m s := by
  obtain ⟨_, certificate⟩ := Option.isSome_iff_exists.mp checked
  exact addPairs_sound certificate

def checkOrigins (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  s.origins.all (fun origin => decide (origin ∈ m.origins)) &&
    m.origins.all (fun origin => decide (origin ∈ s.origins))

theorem checkOrigins_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkOrigins m s = true ↔ PreservesOrigins m.origins s.origins := by
  simp [checkOrigins, PreservesOrigins]

private theorem project_entries_injective {a b : Project} (h : a.entries = b.entries) : a = b := by
  cases a
  cases b
  cases h
  simp_all

private def projectEq (a b : Project) : Decidable (a = b) :=
  decidable_of_iff (a.entries = b.entries) ⟨project_entries_injective, congrArg Project.entries⟩

private def signatureEq (a b : FunctionSignature EarlyTy) : Decidable (a = b) :=
  decidable_of_iff (a.parameters = b.parameters ∧ a.result = b.result) (by
    cases a
    cases b
    simp)

def checkHeader (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  letI : DecidableEq Project := projectEq
  letI := (sliceLanguage slice).typeDecidableEq
  letI : DecidableEq (FunctionSignature (sliceLanguage slice).operands.Ty) := signatureEq
  decide (s.project = m.project) && decide (s.entry = m.entry) &&
    decide (s.layouts = m.layouts) && decide (s.signatures = m.signatures) &&
    decide (s.declarations = m.declarations)

theorem checkHeader_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkHeader m s = true ↔
      s.project = m.project ∧ s.entry = m.entry ∧ s.layouts = m.layouts ∧
        s.signatures = m.signatures ∧ s.declarations = m.declarations := by
  simp [checkHeader, and_assoc]

private def equalValue {A : Type} [DecidableEq A] (site : Occurrence) (a b : A) :
    CheckM (PLift (a = b)) :=
  require ⟨``checkHeader, 1⟩ site (a = b)

private def equalTable {A : Type} (site : Occurrence) (value : (a b : A) → CheckM (PLift (a = b))) :
    (a b : List A) → CheckM (PLift (a = b)) :=
  requireListEqual ⟨``checkHeader, 1⟩ site value

private def equalFile (site : Occurrence) (a b : File) : CheckM (PLift (a = b)) := do
  let path ← equalTable site (equalValue site) a.path.raw.bytes b.path.raw.bytes
  let source ← equalTable site (equalValue site) a.source.bytes b.source.bytes
  return ⟨by
    have samePath := path.down
    have sameSource := source.down
    obtain ⟨⟨⟨aPath, _⟩, _⟩, ⟨aSource, _⟩, _, rfl⟩ := a
    obtain ⟨⟨⟨bPath, _⟩, _⟩, ⟨bSource, _⟩, _, rfl⟩ := b
    change aPath = bPath at samePath
    change aSource = bSource at sameSource
    cases samePath
    cases sameSource
    rfl⟩

mutual
private def equalLayout (site : Occurrence) : (a b : Layout) → CheckM (PLift (a = b))
  | ⟨size, align, fields⟩, ⟨size', align', fields'⟩ => do
    let sizes ← equalValue site size size'
    let aligns ← equalValue site align align'
    let children ← equalFields site fields fields'
    return ⟨by rw [sizes.down, aligns.down, children.down]⟩
termination_by structural a => a

private def equalFields (site : Occurrence) :
    (a b : LayoutFields) → CheckM (PLift (a = b))
  | .nil, .nil => pure ⟨rfl⟩
  | .cons name offset child rest, .cons name' offset' child' rest' => do
    let names ← equalValue site name name'
    let offsets ← equalValue site offset offset'
    let children ← equalLayout site child child'
    let tails ← equalFields site rest rest'
    return ⟨by rw [names.down, offsets.down, children.down, tails.down]⟩
  | _, _ => reject ⟨``checkHeader, 1⟩ site
termination_by structural a => a
end

def checkHeaderMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence) :
    CheckM (PLift (checkHeader m s = true)) := do
  for _ in s.project.entries do tick site
  for _ in m.project.entries do tick site
  let files ← equalTable site (equalFile site) s.project.entries.toList m.project.entries.toList
  let entry ← equalValue site s.entry m.entry
  let layouts ← equalTable site
    (requireRowEqual (equalValue site) (equalTable site (requireRowEqual (equalValue site) (equalLayout site))))
    s.layouts m.layouts
  let signatures ← equalTable site (requireRowEqual (equalValue site) (fun a b => do
    let params ← equalTable site (equalValue (A := EarlyTy) site) a.parameters b.parameters
    let result ← equalValue (A := Option EarlyTy) site a.result b.result
    return ⟨by cases a; cases b; exact FunctionSignature.mk.injEq .. |>.mpr ⟨params.down, result.down⟩⟩)) s.signatures m.signatures
  let declarations ← equalTable site (requireRowEqual (equalValue site) (fun a b => do
    let name ← equalValue site a.name b.name
    let copy ← equalValue site a.copy b.copy
    let fields ← equalTable site (requireRowEqual (equalValue site) (equalValue site)) a.fields b.fields
    return ⟨by cases a; cases b; exact ConcreteSpec.StructDecl.mk.injEq .. |>.mpr ⟨name.down, copy.down, fields.down⟩⟩)) s.declarations m.declarations
  return ⟨(checkHeader_iff m s).mpr ⟨project_entries_injective (Array.toList_inj.mp files.down),
    entry.down, layouts.down, signatures.down, declarations.down⟩⟩

def checkDefined (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  let keys := List.map Prod.fst m.functions ++ List.map Prod.fst s.functions
  keys.all fun fn => (m.graphAt fn).isSome == (AList.lookup s.functions fn).isSome

theorem checkDefined_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkDefined m s = true ↔
      ∀ fn, (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome := by
  simp only [checkDefined, List.all_eq_true, beq_iff_eq]
  refine ⟨fun h fn => ?_, fun h fn _ => h fn⟩
  by_cases member : fn ∈ List.map Prod.fst m.functions ++ List.map Prod.fst s.functions
  · exact h fn member
  · have absentM : AList.lookup m.functions fn = none := by
      cases found : AList.lookup m.functions fn with
      | none => rfl
      | some row =>
        exact (member (List.mem_append_left _ (List.mem_map_of_mem (AList.lookup_mem found)))).elim
    have absentS : AList.lookup s.functions fn = none := by
      cases found : AList.lookup s.functions fn with
      | none => rfl
      | some row =>
        exact (member (List.mem_append_right _ (List.mem_map_of_mem (AList.lookup_mem found)))).elim
    simp [Memory.graphAt, absentM, absentS]

def checkFrameCompat (m : Mem slice profile) (s : Reg slice profile) (fn : FnId) : Bool :=
  letI := (sliceLanguage slice).typeDecidableEq
  let view := (s.regView (language := sliceLanguage slice)).metaView
  ((AList.lookup m.functions fn).map Prod.fst).getD [] |>.all fun (root, ty) =>
    if m.classAt fn root = some .materialized ∧ m.rootType fn root = some ty then
      decide (view.rootType fn root = some ty) &&
        decide (view.classAt fn root = some .materialized) &&
        (((AList.lookup view.mutableLocals fn).getD []).contains root ==
          ((AList.lookup m.mutableLocals fn).getD []).contains root)
    else true

theorem checkFrameCompat_sound {m : Mem slice profile} {s : Reg slice profile} {fn : FnId}
    (header : checkHeader m s = true) (checked : checkFrameCompat m s fn = true) :
    FrameCompat (language := sliceLanguage slice) m s fn := by
  have facts root ty (declared : m.rootType fn root = some ty)
      (materialized : m.classAt fn root = some .materialized) :
      let view := (s.regView (language := sliceLanguage slice)).metaView
      view.rootType fn root = some ty ∧ view.classAt fn root = some .materialized ∧
        ((AList.lookup view.mutableLocals fn).getD []).contains root =
          ((AList.lookup m.mutableLocals fn).getD []).contains root := by
    have member : (root, ty) ∈ ((AList.lookup m.functions fn).map Prod.fst).getD [] := by
      unfold Memory.rootType at declared
      cases h : AList.lookup m.functions fn with
      | none => simp [h] at declared
      | some row =>
        simp only [h] at declared
        exact AList.lookup_mem declared
    have row := List.all_eq_true.mp checked (root, ty) member
    simpa [materialized, declared, and_assoc] using row
  refine ⟨fun p ty d c => (facts p ty d c).1, fun p ty d c => (facts p ty d c).2.1, ?_,
    fun p ty d c => (facts p ty d c).2.2⟩
  intro p
  unfold Memory.layoutAt
  change (AList.lookup s.layouts fn >>= fun table => AList.lookup table p) = _
  rw [(checkHeader_iff m s).mp header |>.2.2.1]

def checkStaticBody (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  checkOrigins m s && checkDefined m s &&
    m.functions.all (fun row => checkFrameCompat m s row.1) &&
    decide (s.mutableLocals = m.materializedMutableLocals)

def checkStatic (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  checkHeader m s && checkStaticBody m s

structure StaticFacts (m : Mem slice profile) (s : Reg slice profile) : Prop where
  header : s.project = m.project ∧ s.entry = m.entry ∧ s.layouts = m.layouts ∧
    s.signatures = m.signatures ∧ s.declarations = m.declarations
  origins : PreservesOrigins m.origins s.origins
  defined : ∀ fn, (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome
  compat : ∀ fn, (m.graphAt fn).isSome → FrameCompat (language := sliceLanguage slice) m s fn
  mutable : s.mutableLocals = m.materializedMutableLocals
  adds : ResidualAddsMatch (language := sliceLanguage slice) m s

theorem StaticFacts.buildsSSAWith {m : Mem slice profile} {s : Reg slice profile}
    (facts : StaticFacts m s) {post : Prop} (proved : post) :
    BuildsSSAWith (language := sliceLanguage slice) m s post :=
  ⟨facts.header.1, facts.header.2.1, facts.header.2.2.1, facts.header.2.2.2,
    facts.origins, facts.adds, proved⟩

theorem checkStatic_sound {m : Mem slice profile} {s : Reg slice profile}
    (checked : checkStatic m s = true) (adds : checkAdds m s = true) : StaticFacts m s := by
  simp only [checkStatic, checkStaticBody, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at checked
  obtain ⟨header, ⟨⟨⟨origins, defined⟩, compat⟩, mutable⟩⟩ := checked
  refine ⟨(checkHeader_iff m s).mp header, (checkOrigins_iff m s).mp origins,
    (checkDefined_iff m s).mp defined, ?_, mutable, checkAdds_sound adds⟩
  intro fn present
  cases found : AList.lookup m.functions fn with
  | none => simp [Memory.graphAt, found] at present
  | some row => exact checkFrameCompat_sound header (compat (fn, row) (AList.lookup_mem found))

#guard_msgs (drop info) in #print axioms addPairs.eq_1
#guard_msgs (drop info) in #print axioms checkAdds.eq_1
#guard_msgs (drop info) in #print axioms checkOrigins.eq_1
#guard_msgs (drop info) in #print axioms projectEq.eq_1
#guard_msgs (drop info) in #print axioms signatureEq.eq_1
#guard_msgs (drop info) in #print axioms checkHeader.eq_1
#guard_msgs (drop info) in #print axioms checkDefined.eq_1
#guard_msgs (drop info) in #print axioms checkFrameCompat.eq_1
#guard_msgs (drop info) in #print axioms checkStatic.eq_1

end Concrete.Memory.SSAStaticCheck
