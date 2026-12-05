import Concrete.Memory.SSARenamingCheck.KeyIndex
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

theorem registerClass_at {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph)) (root : PlaceId) :
    (ssa.regView (language := language)).metaView.classAt fn root =
      AList.lookup (AList.map (fun _ => StorageClass.materialized) locals ++
        AList.map (fun _ => StorageClass.virtual) (registerDecls (graphBase locals graph) graph)) root := by
  unfold Memory.classAt SSA.regView registerView
  dsimp only
  rw [List.map_map]
  change ((AList.lookup (AList.map (fun (locals, graph) =>
    AList.map (fun _ => StorageClass.materialized) locals ++
      AList.map (fun _ => StorageClass.virtual) (registerDecls (graphBase locals graph) graph))
    ssa.functions) fn).bind fun table => AList.lookup table root) = _
  rw [AList.lookup_map, found]
  rfl

theorem registerClass_of_local {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {root ty} (localType : AList.lookup locals root = some ty) :
    (ssa.regView (language := language)).metaView.classAt fn root = some .materialized := by
  rw [registerClass_at found, AList.lookup_append, AList.lookup_map, localType]
  rfl

theorem registerType_of_local {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {root ty} (localType : AList.lookup locals root = some ty) :
    (ssa.regView (language := language)).metaView.rootType fn root = some ty := by
  unfold Memory.rootType SSA.regView registerView
  dsimp only
  rw [List.map_map]
  change ((AList.lookup (AList.map (fun (entry : LocalTypes _ × SSAGraph lang) =>
    let (locals, graph) := entry
    let base := graphBase locals graph
    (locals ++ registerDecls base graph,
      (⟨graph.entry, graph.blocks.map fun (block : SSABlock lang) =>
        ⟨block.id, block.params.map (fun (p : Sigma (SSAValue language.operands.Ty)) => ⟨p.1, BIR.register (language := language) base p.2⟩),
          [], lowerSSATerm base block.ending, block.boundaryOrigins⟩⟩ : MemoryGraph lang)))
    ssa.functions) fn).bind fun (locals, _) => AList.lookup locals root) = _
  rw [AList.lookup_map, found]
  exact AList.lookup_append_some localType

end Concrete.Memory.SSARenaming

namespace Concrete.Memory.SSAStaticCheck

section SSAChecker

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

private instance : EqualityWork AddKind where
  charge site
    | .plain ty => EqualityWork.charge site ty
    | .checked _ => pure ()

private inductive SourceAdd (inst : MemoryInst (EarlyLowering slice)) : Type where
  | plain (ty : EarlyTy) (valid : inst.IsNonResidualPlainAddAt ty)
  | checked (t : IntTy)
      (valid : ∃ dst flag lhs rhs, inst = .addWithOverflow t dst flag lhs rhs)
  | residual (t : IntTy) (valid : inst.IsResidualPlainAdd t)

def classifyResidualAddPlan (site : Occurrence) (inst : MemoryInst (EarlyLowering slice)) :
    WorkPlan (ReferenceSSA.ResidualPlainAddView slice inst) :=
  match inst with
  | .op (opcode := .arithmetic (.plain .add)) dst op args checks addresses => do
    let residual ← WorkPlan.any site (fun c : OperationCheck =>
      c.disposition == .residual && c.trap == .overflow) checks
    return ReferenceSSA.classifyPlainAdd dst op args checks addresses residual
  | .bind .. => pure (.other (by intro h; exact h))
  | .assign .. => pure (.other (by intro h; exact h))
  | .op (opcode := .read) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .named _) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .sub)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .mul)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .div)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .rem)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .shl)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.plain .shr)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.wrapping _)) .. => pure (.other (by intro h; exact h))
  | .op (opcode := .arithmetic (.saturating _)) .. => pure (.other (by intro h; exact h))
  | .addWithOverflow .. => pure (.other (by intro h; exact h))
  | .beginLifetime .. => pure (.other (by intro h; exact h))
  | .endLifetime .. => pure (.other (by intro h; exact h))
  | .destructure .. => pure (.other (by intro h; exact h))
  | .call .. => pure (.other (by intro h; exact h))

private def sourceOrdinaryPlan (site : Occurrence) :
    (inst : MemoryInst (EarlyLowering slice)) → WorkPlan (Option (Option (SourceAdd inst)))
  | .op (opcode := .arithmetic (.plain .add)) (ty := ty) _ _ _ checks _ => do
    let clean ← WorkPlan.all site (fun c : OperationCheck => c.disposition != .residual) checks
    if h : clean.val = true then
      return some (some (.plain ty ⟨rfl, rfl, clean.property.symm.trans h⟩))
    else return none
  | .addWithOverflow t dst flag lhs rhs => pure (some (some (.checked t ⟨dst, flag, lhs, rhs, rfl⟩)))
  | _ => pure (some none)

private def sourceAddViewPlan (site : Occurrence) :
    (inst : MemoryInst (EarlyLowering slice)) → ReferenceSSA.ResidualPlainAddView slice inst →
      WorkPlan (Option (Option (SourceAdd inst)))
  | _, .residual t dst lhs rhs _ _ _ active =>
    pure (some (some (.residual t ⟨dst, lhs, rhs, .mk active⟩)))
  | _, .malformed _ => pure none
  | inst, .other _ => sourceOrdinaryPlan site inst

private def sourceAddPlan (site : Occurrence) (inst : MemoryInst (EarlyLowering slice)) :
    WorkPlan (Option (Option (SourceAdd inst))) := do
  let view ← classifyResidualAddPlan site inst
  sourceAddViewPlan site inst view

private def sourceAdd (site : Occurrence) (inst : MemoryInst (EarlyLowering slice)) :
    Option (Option (SourceAdd inst)) := (sourceAddPlan site inst).spec ()

private theorem sourceAdd_residual {inst : MemoryInst (EarlyLowering slice)}
    {result : Option (SourceAdd inst)} {site : Occurrence}
    (residual : inst.HasResidualAdd) (accepted : sourceAdd site inst = some result) :
    ∃ t valid, result = some (SourceAdd.residual t valid) := by
  change (sourceAddViewPlan site inst ((classifyResidualAddPlan site inst).spec ())).spec () =
    some result at accepted
  generalize (classifyResidualAddPlan site inst).spec () = view at accepted
  cases view with
  | residual => cases accepted; exact ⟨_, _, rfl⟩
  | malformed => contradiction
  | other absent => exact False.elim (absent residual)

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

private def argReadsValueMetered (site : Occurrence) {ty : EarlyTy} (val : SSAValue EarlyTy ty) :
    (arg : Sigma (SSARead EarlyTy (EarlyLowering slice).literal)) →
    CheckM { result : Bool // result = (argReadsValue val arg).decide }
  | ⟨actual, read⟩ => do
    match ← meteredEq site actual ty with
    | .isFalse different =>
      return ⟨false, by
        exact (@decide_eq_false _ (argReadsValue val ⟨actual, read⟩)
          (fun equal => different (congrArg Sigma.fst equal))).symm⟩
    | .isTrue same =>
      EqualityWork.charge site val
      EqualityWork.charge site read
      return ⟨(readsValue (slice := slice) val (same ▸ read)).decide, by
        cases same
        simp⟩

private def guardShapePlan (site : Occurrence) (graph : SSAGraph (EarlyLowering slice))
    (block : SSABlock (EarlyLowering slice)) (idx : Nat) (origin : Origin) (t : IntTy)
    (dst : SSAValue EarlyTy ((EarlyLowering slice).intTy t))
    (flag : SSAValue EarlyTy (EarlyLowering slice).bool) (lhs rhs)
    (fetched : block.body[idx]? = some (.located origin (.addWithOverflow t (.reg dst) (.reg flag) lhs rhs))) :
    OptionT WorkPlan (PLift (idx + 1 = block.body.length ∧ ∃ no cont param,
      graph.BlockGuardsAddWithOverflow block t origin dst flag lhs rhs no cont param)) := do
  let length ← OptionT.lift (WorkPlan.length site block.body)
  let _ ← OptionT.lift (WorkPlan.reserve (EqualityWork.charge site (dst.id, flag.id)))
  if bound : idx + 1 = length.val ∧ dst.id ≠ flag.id then
    have h : idx + 1 = block.body.length ∧ dst.id ≠ flag.id :=
      ⟨bound.1.trans length.property, bound.2⟩
    match ending : block.ending with
    | .branch test yes no => do
      let _ : Decidable (test = .value flag) := readsValue (slice := slice) flag test
      let trap ← WorkPlan.observe (WorkPlan.arrayFind site (fun b => b.id == yes.target)
        (fun b => do
          EqualityWork.charge site (b.id, yes.target)
          return ⟨_, rfl⟩) graph.blocks)
      have trapFound := (Array.find?_toList (p := fun b => b.id == yes.target) (xs := graph.blocks)).trans trap.property
      let cont ← WorkPlan.observe (WorkPlan.arrayFind site (fun b => b.id == no.target)
        (fun b => do
          EqualityWork.charge site (b.id, no.target)
          return ⟨_, rfl⟩) graph.blocks)
      have contFound := (Array.find?_toList (p := fun b => b.id == no.target) (xs := graph.blocks)).trans cont.property
      have trapSpec := List.find?_some trapFound
      have contSpec := List.find?_some contFound
      match trapEnd : trap.val.ending with
      | .trap .overflow trapOrigin => do
        let argTypes ← OptionT.lift (WorkPlan.map site Sigma.fst no.arguments)
        let paramTypes ← OptionT.lift (WorkPlan.map site Sigma.fst cont.val.params)
        let typeMatch ← OptionT.lift (WorkPlan.listEq site argTypes.val paramTypes.val)
        let origins ← OptionT.lift (WorkPlan.equal site trapOrigin origin)
        let _ : Decidable (trapOrigin = origin) := origins
        let _ ← OptionT.lift (WorkPlan.reserve
          (EqualityWork.charge site (test, flag, cont.val.id, trap.val.id)))
        if shape : test = .value flag ∧ yes.arguments.isEmpty = true ∧
            trap.val.params.isEmpty = true ∧ trap.val.body.isEmpty = true ∧ trapOrigin = origin ∧
            cont.val.id ≠ trap.val.id ∧ typeMatch.val = true then do
          have typesMatch : no.arguments.map Sigma.fst = cont.val.params.map Sigma.fst :=
            argTypes.property ▸ paramTypes.property ▸ of_decide_eq_true (typeMatch.property.symm.trans shape.2.2.2.2.2.2)
          let indexed ← OptionT.lift (WorkPlan.zipIdx site no.arguments)
          let accepts := fun (arg, _) =>
            letI := argReadsValue (slice := slice) dst arg
            decide (arg = ⟨_, .value dst⟩)
          let arg ← WorkPlan.observe (WorkPlan.findWith site accepts
            (fun (arg, _) => argReadsValueMetered site dst arg) indexed.val)
          have argFound := (congrArg (List.find? accepts) indexed.property).symm.trans arg.property
          let param ← WorkPlan.observe (WorkPlan.get site cont.val.params arg.val.2)
          have argEq : arg.val.1 = ⟨_, .value dst⟩ := by
            have found := List.find?_some argFound
            let _ := argReadsValue (slice := slice) dst arg.val.1
            exact of_decide_eq_true found
          have argAt : no.arguments[arg.val.2]? = some ⟨_, .value dst⟩ := by
            have member := List.mem_zipIdx_iff_getElem?.mp (List.mem_of_find?_eq_some argFound)
            simpa [argEq] using member
          return ⟨by
            have types := congrArg (fun types : List EarlyTy => types[arg.val.2]?) typesMatch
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
              List.mem_of_find?_eq_some trapFound, eq_of_beq trapSpec,
              List.isEmpty_iff.mp shape.2.2.1, List.isEmpty_iff.mp shape.2.2.2.1,
              shape.2.2.2.2.1 ▸ trapEnd, List.mem_of_find?_eq_some contFound,
              eq_of_beq contSpec, shape.2.2.2.2.2.1, typesMatch,
              arg.val.2, argAt, param.property.trans (congrArg some paramEq)⟩⟩
        else failure
      | _ => failure
    | _ => failure
  else failure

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
  let classification ← sourceAdd row.val.occ row.val.op.instruction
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

private def targetGuardPlan {s : Reg slice profile} (site : Occurrence) (row : TargetRow slice)
    (inFunction : (row.fn, row.locals, row.graph) ∈ s.functions)
    (inGraph : row.block ∈ row.graph.blocks.toList) (origin : Origin) (t : IntTy)
    (lhs rhs : SSARead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)) :
    (dst : SSADest EarlyTy ((EarlyLowering slice).intTy t)) →
    (flag : SSADest EarlyTy (EarlyLowering slice).bool) →
    row.block.body[row.index]? = some (.located origin (.addWithOverflow t dst flag lhs rhs)) →
    WorkPlan (Option (PLift (s.GuardAt row.occ t origin)))
  | .reg sum, .reg overflow, fetched =>
    Functor.map (Option.map fun proof => ⟨by
      obtain ⟨last, no, cont, param, guarded⟩ := proof.down
      exact ⟨_, _, _, _, _, _, _, _, no, cont, param, inFunction, inGraph, rfl, rfl, last, fetched, guarded⟩⟩)
      (guardShapePlan site row.graph row.block row.index origin t sum overflow lhs rhs fetched).run
  | _, _, _ => pure none

private def targetEntryPlan {s : Reg slice profile} (site : Occurrence) (row : TargetRow slice)
    (inFunction : (row.fn, row.locals, row.graph) ∈ s.functions)
    (inGraph : row.block ∈ row.graph.blocks.toList) (op : SSAOp (EarlyLowering slice))
    (fetched : row.block.body[row.index]? = some op) :
    WorkPlan (Option (Option (TargetEntry s))) :=
  match op with
  | .located origin (.op (opcode := .arithmetic (.plain .add)) (ty := ty) dst operation args checks addresses) =>
    pure (some (some ⟨row.occ, origin, .plain ty,
      ⟨.op dst operation args checks addresses,
        ⟨_, _, _, _, inFunction, inGraph, rfl, rfl, fetched⟩, rfl, rfl⟩, ()⟩))
  | .located origin (.addWithOverflow t dst flag lhs rhs) => do
    let decision ← WorkPlan.disjoint site dst flag
    match decision with
    | .isTrue valid =>
      let guard ← targetGuardPlan site row inFunction inGraph origin t lhs rhs dst flag fetched
      return some (some ⟨row.occ, origin, .checked t,
        ⟨dst, flag, lhs, rhs, ⟨_, _, _, _, inFunction, inGraph, rfl, rfl, fetched⟩, valid⟩, guard⟩)
    | .isFalse _ => pure none
  | _ => pure (some none)

private def targetEntryAt {s : Reg slice profile} (row : TargetRow slice)
    (inFunction : (row.fn, row.locals, row.graph) ∈ s.functions)
    (inGraph : row.block ∈ row.graph.blocks.toList) (op : SSAOp (EarlyLowering slice))
    (fetched : row.block.body[row.index]? = some op) :
    Option (Option (TargetEntry s)) :=
  (targetEntryPlan row.occ row inFunction inGraph op fetched).spec ()

private def targetEntry {s : Reg slice profile}
    (row : {r : TargetRow slice // r ∈ instructionRows s.functions}) :
    Option (Option (TargetEntry s)) :=
  let facts := mem_instructionRows.mp row.property
  targetEntryAt row.val facts.1 facts.2.1 row.val.op facts.2.2

private def eligible (src : SourceEntry m) (dst : TargetEntry s) : Bool :=
  decide (src.occ.fn = dst.occ.fn ∧ src.op.origin = dst.origin ∧ src.kind = dst.kind) &&
    (src.priority != 0 || dst.isGuard)

private def eligibleMetered (site : Occurrence) (src : SourceEntry m) (dst : TargetEntry s) :
    CheckM { result : Bool // result = eligible src dst } := do
  let compared ← meteredEq site (src.occ.fn, src.op.origin, src.kind) (dst.occ.fn, dst.origin, dst.kind)
  match compared with
  | .isTrue same =>
    have fields := Prod.mk.inj same
    have rest := Prod.mk.inj fields.2
    let needsGuard := match src.priority with
      | 0 => true
      | _ + 1 => false
    return ⟨!needsGuard || dst.isGuard, by
      simp only [eligible, fields.1, rest.1, rest.2, bne, true_and]
      dsimp only [needsGuard]
      cases src.priority <;> simp⟩
  | .isFalse different =>
    return ⟨false, by
      have h : ¬(src.occ.fn = dst.occ.fn ∧ src.op.origin = dst.origin ∧ src.kind = dst.kind) := fun h =>
        different (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
      simp [eligible, h]⟩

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
  let paired ← Id.run (matchAllWith (pure ()) eligible (fun a b => pure ⟨eligible a b, rfl⟩) (reserveResidualFirst sources) targets)
  let pairs := locatePairs paired.val
  if (pairs.map Prod.fst).Nodup ∧ (pairs.map Prod.snd).Nodup then some pairs else none

def checkAdds (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  (addPairs m s).isSome

private def instructionRowsMetered (site : Occurrence)
    (functions : AList FnId (LocalTypes EarlyTy × CFG P I T)) :
    CheckM { rows : List (InstructionRow P I T) // rows = instructionRows functions } :=
  meteredFlatMap site _ (fun (fn, locals, graph) => do
    let blocks ← meteredArrayRows site graph.blocks
    let rows ← meteredFlatMap site
      (fun block => block.body.zipIdx.map fun (op, idx) => ⟨fn, locals, graph, block, idx, op⟩)
      (fun block => do
        let indexed ← meteredZipIdx site block.body 0
        let rows ← meteredMap site _ (fun (op, idx) =>
          pure ⟨⟨fn, locals, graph, block, idx, op⟩, rfl⟩) indexed.val
        return ⟨rows.val, by rw [rows.property, indexed.property]⟩) blocks.val
    return ⟨rows.val, by rw [rows.property, blocks.property]⟩) functions

private def sourceEntryMetered {m : Mem slice profile}
    (row : {r : SourceRow slice // r ∈ instructionRows m.functions}) :
    CheckM { result // result = sourceEntry row } := do
  let classification ← (sourceAddPlan row.val.occ row.val.op.instruction).run
  let ⟨fn, block, fetched⟩ := mem_instructionRows.mp row.property
  return ⟨classification.val.map (Option.map fun add =>
    ⟨row.val.occ, row.val.op, ⟨_, _, _, _, fn, block, rfl, rfl, fetched⟩, add⟩), by
      unfold sourceEntry
      cases eq : classification.val <;> simp [sourceAdd, ← classification.property, eq]⟩

private def targetEntryMetered {s : Reg slice profile}
    (row : {r : TargetRow slice // r ∈ instructionRows s.functions}) :
    CheckM { result // result = targetEntry row } :=
  let facts := mem_instructionRows.mp row.property
  (targetEntryPlan row.val.occ row.val facts.1 facts.2.1 row.val.op facts.2.2).run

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
  cases classified : sourceAdd row.val.occ row.val.op.instruction with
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
  simp only [targetEntryAt, targetEntryPlan, WorkPlan.spec_bind, WorkPlan.spec_disjoint] at accepted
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
    cases sameOpcode
    simp only [targetEntryAt, targetEntryPlan] at accepted
    change some (some _) = some result at accepted
    have sameResult := Option.some.inj accepted
    subst result
    subst_vars
    exact ⟨_, rfl, rfl, rfl⟩

private theorem matching_sound {m : Mem slice profile} {s : Reg slice profile}
    {sources : List (SourceEntry m)} {targets : List (TargetEntry s)}
    (hs : (instructionRows m.functions).attach.filterMapM sourceEntry = some sources)
    (ht : (instructionRows s.functions).attach.filterMapM targetEntry = some targets)
    {paired : List (SourceEntry m × TargetEntry s)}
    (fitting : sources ⊆ paired.map Prod.fst ∧ targets ⊆ paired.map Prod.snd ∧
      ∀ pair ∈ paired, eligible pair.1 pair.2 = true)
    (unique : ((locatePairs paired).map Prod.fst).Nodup ∧ ((locatePairs paired).map Prod.snd).Nodup) :
    ResidualAddsMatch (language := sliceLanguage slice) m s := by
  obtain ⟨sourceValid, sourceMembers⟩ := filterMapM_spec hs
  obtain ⟨targetValid, targetMembers⟩ := filterMapM_spec ht
  obtain ⟨sourceProjection, targetProjection, valid⟩ := fitting
  have targetHit (entry : TargetEntry s) (member : entry ∈ targets) :
      ∃ src, (src, entry) ∈ paired ∧ Paired src entry := by
    have projected := targetProjection member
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
    have projected : entry ∈ paired.map Prod.fst := sourceProjection member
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

/-- Every returned certificate is injective, valid, and covers the required adds. -/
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
      cases hm : Id.run (matchAllWith (pure ()) eligible (fun a b => pure ⟨eligible a b, rfl⟩) (reserveResidualFirst sources) targets) with
      | none => simp [hs, ht, hm] at accepted
      | some paired =>
        simp only [hs, ht, Option.bind_some, bind] at accepted
        rw [hm] at accepted
        simp only [Option.bind_some] at accepted
        split at accepted
        next unique =>
          exact matching_sound hs ht
            ⟨fun _ member => by rw [paired.property.1]; exact mem_reserveResidualFirst member,
              fun _ member => paired.property.2.1.mem_iff.mp member, paired.property.2.2⟩ unique
        next => contradiction

theorem checkAdds_sound {m : Mem slice profile} {s : Reg slice profile}
    (checked : checkAdds m s = true) : ResidualAddsMatch (language := sliceLanguage slice) m s := by
  obtain ⟨_, certificate⟩ := Option.isSome_iff_exists.mp checked
  exact addPairs_sound certificate

private def orderSources (site : Occurrence) (src : List (SourceEntry m)) :
    CheckM { ordered // ordered = reserveResidualFirst src } := do
  let first ← meteredFilter site (·.priority == 0) (fun _ => pure ⟨_, rfl⟩) src
  let second ← meteredFilter site (·.priority == 1) (fun _ => pure ⟨_, rfl⟩) src
  let third ← meteredFilter site (·.priority == 2) (fun _ => pure ⟨_, rfl⟩) src
  let tail ← meteredAppend site third.val second.val
  let ordered ← meteredAppend site tail.val first.val
  return ⟨ordered.val, by
    rw [ordered.property, tail.property, first.property, second.property, third.property]
    simp [reserveResidualFirst, List.append_assoc]⟩

private def matchFunctionAdds (site : Occurrence)
    {sources : List (FnId × SourceEntry m)} {targets : List (FnId × TargetEntry s)}
    (sourceIndex : KeyBuckets sources) (targetIndex : KeyBuckets targets) :
    (keys : List FnId) → CheckM { pairs : List (SourceEntry m × TargetEntry s) //
      (∀ fn ∈ keys, ∀ src ∈ bucketValues sources fn, src ∈ pairs.map Prod.fst) ∧
      (∀ fn ∈ keys, ∀ dst ∈ bucketValues targets fn, dst ∈ pairs.map Prod.snd) ∧
      ∀ p ∈ pairs, eligible p.1 p.2 = true }
  | [] => pure ⟨[], by simp⟩
  | fn :: keys => do
    tick site
    let source ← sourceIndex.find site fn
    let target ← targetIndex.find site fn
    let ordered ← orderSources site source.val
    let some here ← matchAllWith (tick site) eligible (eligibleMetered site) ordered.val target.val
      | reject ⟨``ResidualAddsMatch, 1⟩ site
    let tail ← matchFunctionAdds site sourceIndex targetIndex keys
    let pairs ← meteredAppend site tail.val here.val
    return ⟨pairs.val, by
      rw [pairs.property]
      refine ⟨?_, ?_, ?_⟩
      · intro key member src inside
        rw [List.map_append, List.mem_append]
        rcases List.mem_cons.mp member with rfl | later
        · left
          rw [here.property.1, ordered.property]
          exact mem_reserveResidualFirst (source.property.symm ▸ inside)
        · exact .inr (tail.property.1 _ later _ inside)
      · intro key member dst inside
        rw [List.map_append, List.mem_append]
        rcases List.mem_cons.mp member with rfl | later
        · exact .inl (here.property.2.1.mem_iff.mp (target.property.symm ▸ inside))
        · exact .inr (tail.property.2.1 _ later _ inside)
      · intro pair inside
        exact (List.mem_append.mp inside).elim
          (here.property.2.2 pair) (tail.property.2.2 pair)⟩

private theorem mem_keyedBucket {α : Type} (key : α → FnId) {rows : List α}
    {row : α} (member : row ∈ rows) :
    row ∈ bucketValues (rows.map fun a => (key a, a)) (key row) := by
  apply List.mem_map_of_mem (f := Prod.snd) (a := (key row, row))
  simp [List.mem_filter, List.mem_map_of_mem (f := fun a => (key a, a)) member]

/-- Match within each function in stored order, reserving guarded targets first. -/
def checkAddsMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence) :
    CheckM (PLift (ResidualAddsMatch (language := sliceLanguage slice) m s)) := do
  let rule : RuleId := ⟨``ResidualAddsMatch, 1⟩
  let sourceRows ← instructionRowsMetered site m.functions
  let targetRows ← instructionRowsMetered site s.functions
  let sourceAttached ← attachRows site sourceRows.val
  let targetAttached ← attachRows site targetRows.val
  let sources ← meteredFilterMapOption site sourceEntry sourceEntryMetered
    (sourceRows.property ▸ sourceAttached.val : List { row // row ∈ instructionRows m.functions })
  let targets ← meteredFilterMapOption site targetEntry targetEntryMetered
    (targetRows.property ▸ targetAttached.val : List { row // row ∈ instructionRows s.functions })
  match hs : sources.val, ht : targets.val with
  | some src, some dst =>
    let sourceKeyed ← mapRows site (fun (a : SourceEntry m) => (a.occ.fn, a)) src
    let targetKeyed ← mapRows site (fun (b : TargetEntry s) => (b.occ.fn, b)) dst
    let sourceIndex ← KeyBuckets.build site sourceKeyed.val
    let targetIndex ← KeyBuckets.build site targetKeyed.val
    let sourceFns ← mapRows site (fun (a : SourceEntry m) => a.occ.fn) src
    let targetFns ← mapRows site (fun (b : TargetEntry s) => b.occ.fn) dst
    let keys ← meteredAppend site targetFns.val sourceFns.val
    let unique ← KeySet.build site keys.val
    let rows ← matchFunctionAdds site sourceIndex targetIndex unique.keys
    let pairs ← meteredMap site (fun (a, b) => (a.occ, b.occ))
      (fun _ => pure ⟨_, rfl⟩) rows.val
    let sourceKeys ← mapRows site Prod.fst pairs.val
    let targetKeys ← mapRows site Prod.snd pairs.val
    let left ← checkDistinctIndexed rule site sourceKeys.val
    let right ← checkDistinctIndexed rule site targetKeys.val
    have sourceCovered : src ⊆ rows.val.map Prod.fst := by
      intro a member
      apply rows.property.1 a.occ.fn
      · apply (unique.mem_keys _).mpr
        rw [keys.property, sourceFns.property]
        exact List.mem_append_left _ (List.mem_map_of_mem member)
      · rw [sourceKeyed.property]
        exact mem_keyedBucket _ member
    have targetCovered : dst ⊆ rows.val.map Prod.snd := by
      intro b member
      apply rows.property.2.1 b.occ.fn
      · apply (unique.mem_keys _).mpr
        rw [keys.property, targetFns.property]
        exact List.mem_append_right _ (List.mem_map_of_mem member)
      · rw [targetKeyed.property]
        exact mem_keyedBucket _ member
    return ⟨matching_sound (by simpa only [sources.property, sourceAttached.property, transportAttach sourceRows.property] using hs)
      (by simpa only [targets.property, targetAttached.property, transportAttach targetRows.property] using ht)
      ⟨sourceCovered, targetCovered, rows.property.2.2⟩
      ⟨by simpa [sourceKeys.property, pairs.property, locatePairs] using left.down,
       by simpa [targetKeys.property, pairs.property, locatePairs] using right.down⟩⟩
  | _, _ => reject rule site

def checkOrigins (m : Mem slice profile) (s : Reg slice profile) : Bool :=
  s.origins.all (fun origin => decide (origin ∈ m.origins)) &&
    m.origins.all (fun origin => decide (origin ∈ s.origins))

theorem checkOrigins_iff (m : Mem slice profile) (s : Reg slice profile) :
    checkOrigins m s = true ↔ PreservesOrigins m.origins s.origins := by
  simp [checkOrigins, PreservesOrigins]

private def originRows {I P T : Type} (site : Occurrence)
    (functions : AList FnId (LocalTypes EarlyTy × CFG P I T))
    (origin : I → Option Origin) (ending : T → List Origin) :
    CheckM { result : List Origin // result = functions.flatMap fun row =>
      row.2.2.blocks.toList.flatMap fun block =>
        block.body.filterMap origin ++ block.boundaryOrigins ++ ending block.ending } :=
  meteredFlatMap site _ (fun row => do
    let blocks ← meteredArrayRows site row.2.2.blocks
    let origins ← meteredFlatMap site (fun block =>
      block.body.filterMap origin ++ block.boundaryOrigins ++ ending block.ending) (fun block => do
      let body ← meteredFilterMap site origin block.body
      let boundaries ← meteredAppend site (ending block.ending) block.boundaryOrigins
      let all ← meteredAppend site boundaries.val body.val
      return ⟨all.val, by rw [all.property, boundaries.property, body.property, List.append_assoc]⟩)
      blocks.val
    return ⟨origins.val, by rw [origins.property, blocks.property]⟩) functions

private theorem filterMap_some_eq_map {I : Type} (f : I → Origin) (rows : List I) :
    rows.filterMap (some ∘ f) = rows.map f := by
  induction rows <;> simp_all

def checkOriginsMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence) :
    CheckM (PLift (PreservesOrigins m.origins s.origins)) := do
  let source ← originRows site m.functions (some ∘ LocatedOp.origin) Terminator.origins
  let target ← originRows site s.functions (fun
    | .located origin _ => some origin
    | .synthetic .. => none) Terminator.origins
  let sourceIndex ← KeySet.build site source.val
  let targetIndex ← KeySet.build site target.val
  let rule : RuleId := ⟨``checkOrigins, 1⟩
  let fromTarget ← requireEach site (sourceIndex.requireMember site rule) targetIndex.keys
  let fromSource ← requireEach site (targetIndex.requireMember site rule) sourceIndex.keys
  return ⟨by
    have sourceEq : source.val = m.origins := by
      rw [source.property]
      simp only [Memory.origins, CFG.origins, filterMap_some_eq_map]
      rfl
    have targetEq : target.val = s.origins := by
      rw [target.property]
      unfold SSA.origins CFG.registerOrigins
      congr 1
      funext row
      congr 1
      funext block
      congr 2
      apply congrArg (fun f => List.filterMap f block.body)
      funext op
      cases op <;> rfl
    exact sourceEq ▸ targetEq ▸
      ⟨fun origin h => fromTarget.down origin ((targetIndex.mem_keys origin).mpr h),
        fun origin h => fromSource.down origin ((sourceIndex.mem_keys origin).mpr h)⟩⟩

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

private def equalTable {A : Type} (site : Occurrence) (value : (a b : A) → CheckM (PLift (a = b))) :
    (a b : List A) → CheckM (PLift (a = b)) :=
  requireListEqual ⟨``checkHeader, 1⟩ site value

private def equalFile (site : Occurrence) (a b : File) : CheckM (PLift (a = b)) := do
  let path ← equalTable site (requireEq ⟨``checkHeader, 1⟩ site) a.path.raw.bytes b.path.raw.bytes
  let source ← equalTable site (requireEq ⟨``checkHeader, 1⟩ site) a.source.bytes b.source.bytes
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
    let sizes ← requireEq ⟨``checkHeader, 1⟩ site size size'
    let aligns ← requireEq ⟨``checkHeader, 1⟩ site align align'
    let children ← equalFields site fields fields'
    return ⟨by rw [sizes.down, aligns.down, children.down]⟩
termination_by structural a => a

private def equalFields (site : Occurrence) :
    (a b : LayoutFields) → CheckM (PLift (a = b))
  | .nil, .nil => pure ⟨rfl⟩
  | .cons name offset child rest, .cons name' offset' child' rest' => do
    let names ← requireEq ⟨``checkHeader, 1⟩ site name name'
    let offsets ← requireEq ⟨``checkHeader, 1⟩ site offset offset'
    let children ← equalLayout site child child'
    let tails ← equalFields site rest rest'
    return ⟨by rw [names.down, offsets.down, children.down, tails.down]⟩
  | _, _ => reject ⟨``checkHeader, 1⟩ site
termination_by structural a => a
end

def checkHeaderMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence) :
    CheckM (PLift (checkHeader m s = true)) := do
  let incoming ← meteredArrayRows site m.project.entries
  let outgoing ← meteredArrayRows site s.project.entries
  let files ← equalTable site (equalFile site) outgoing.val incoming.val
  let entry ← requireEq ⟨``checkHeader, 1⟩ site s.entry m.entry
  let layouts ← equalTable site
    (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (equalTable site (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (equalLayout site))))
    s.layouts m.layouts
  let signatures ← equalTable site (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (fun a b => do
    let params ← equalTable site (requireEq (α := EarlyTy) ⟨``checkHeader, 1⟩ site) a.parameters b.parameters
    let result ← requireEq (α := Option EarlyTy) ⟨``checkHeader, 1⟩ site a.result b.result
    return ⟨by cases a; cases b; exact FunctionSignature.mk.injEq .. |>.mpr ⟨params.down, result.down⟩⟩)) s.signatures m.signatures
  let declarations ← equalTable site (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (fun a b => do
    let name ← requireEq ⟨``checkHeader, 1⟩ site a.name b.name
    let copy ← requireEq ⟨``checkHeader, 1⟩ site a.copy b.copy
    let fields ← equalTable site (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (requireEq ⟨``checkHeader, 1⟩ site)) a.fields b.fields
    return ⟨by cases a; cases b; exact ConcreteSpec.StructDecl.mk.injEq .. |>.mpr ⟨name.down, copy.down, fields.down⟩⟩)) s.declarations m.declarations
  return ⟨(checkHeader_iff m s).mpr ⟨project_entries_injective (Array.toList_inj.mp
    (outgoing.property.symm.trans (files.down.trans incoming.property))),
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

def checkDefinedMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence)
    (sourceIndex : KeyIndex m.functions) (targetIndex : KeyIndex s.functions) :
    CheckM (PLift (∀ fn, (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome)) := do
  let sourceKeys ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) m.functions
  let targetKeys ← meteredMap site Prod.fst (fun _ => pure ⟨_, rfl⟩) s.functions
  let keys ← meteredAppend site targetKeys.val sourceKeys.val
  let checked ← requireEach (p := fun fn => (m.graphAt fn).isSome = (AList.lookup s.functions fn).isSome)
    site (fun fn => do
      let source ← sourceIndex.find site fn
      let target ← targetIndex.find site fn
      let same ← require ⟨``checkDefined, 1⟩ site (source.val.isSome = target.val.isSome)
      return ⟨by simp [Memory.graphAt, ← source.property, ← target.property, same.down]⟩)
    keys.val
  return ⟨(checkDefined_iff m s).mp (by
    unfold checkDefined
    rw [← sourceKeys.property, ← targetKeys.property, ← keys.property]
    exact List.all_eq_true.mpr (fun fn member => beq_iff_eq.mpr (checked.down fn member)))⟩

def checkMutableMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence)
    (storageIndex : KeyIndex m.storage) :
    CheckM (PLift (s.mutableLocals = m.materializedMutableLocals)) := do
  let filtered ← meteredMap (α := FnId × List PlaceId) (β := FnId × List PlaceId) site (fun (fn, roots) =>
    (fn, roots.filter fun root => AList.lookup ((AList.lookup m.storage fn).getD []) root == some .materialized))
    (fun (fn, roots) => do
      let classes ← storageIndex.find site fn
      let classIndex ← KeyIndex.build site (classes.val.getD [])
      let kept ← meteredFilter site (fun root => AList.lookup (classes.val.getD []) root == some .materialized)
        (fun root => do
          let classAt ← classIndex.find site root
          return ⟨classAt.val == some .materialized, by rw [classAt.property]⟩) roots
      return ⟨(fn, kept.val), by rw [kept.property, classes.property]⟩) m.mutableLocals
  let matched ← equalTable site (requireRowEqual (requireEq ⟨``checkHeader, 1⟩ site) (equalTable site (requireEq ⟨``checkHeader, 1⟩ site)))
    s.mutableLocals filtered.val
  return ⟨by
    rw [matched.down, filtered.property]
    rfl⟩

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

private theorem lookup_fold_registers (fn : FnId) (root : PlaceId) :
    ∀ (rows : AList FnId (List PlaceId)) (table : AList FnId (List PlaceId)),
      (∀ regs, (fn, regs) ∈ rows → root ∉ regs) →
      ((AList.lookup (rows.foldl (fun acc (key, regs) =>
        if regs.isEmpty then acc
        else (key, regs ++ (AList.lookup acc key).getD []) :: AList.erase acc key) table) fn).getD []).contains root =
      ((AList.lookup table fn).getD []).contains root
  | [], _, _ => rfl
  | (key, regs) :: rows, table, disjoint => by
    simp only [List.foldl_cons]
    rw [lookup_fold_registers fn root rows _ (fun rs h => disjoint rs (List.mem_cons_of_mem _ h))]
    cases regs with
    | nil => rfl
    | cons reg regs =>
      simp only [List.isEmpty_cons, Bool.false_eq_true, ↓reduceIte, AList.lookup]
      by_cases same : key = fn
      · subst key
        rw [ite_eq_left rfl]
        exact Bool.eq_iff_iff.mpr (by
          simp only [List.contains_iff_mem, Option.getD_some, List.mem_append]
          exact or_iff_right (disjoint _ List.mem_cons_self))
      · simp [same, Ne.symm same, AList.lookup_erase]

private theorem mutable_of_local {s : Reg slice profile} {fn locals graph root ty}
    (unique : (List.map Prod.fst s.functions).Nodup)
    (found : AList.lookup s.functions fn = some (locals, graph))
    (localType : AList.lookup locals root = some ty) :
    ((AList.lookup (s.regView (language := sliceLanguage slice)).metaView.mutableLocals fn).getD []).contains root =
      ((AList.lookup s.mutableLocals fn).getD []).contains root := by
  let rows : AList FnId (List PlaceId) := List.map (fun (key, ls, g) =>
    (key, List.map Prod.fst (registerDecls (graphBase ls g) g))) s.functions
  have disjoint : ∀ regs, (fn, regs) ∈ rows → root ∉ regs := by
    intro regs member
    obtain ⟨⟨key, ls, g⟩, row, eq⟩ := List.mem_map.mp member
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj ((AList.lookup_of_mem unique row).symm.trans found))
    intro hit
    obtain ⟨_, register, rootEq⟩ := List.mem_map.mp hit
    obtain ⟨⟨_, value⟩, _, rfl⟩ := List.mem_map.mp register
    have below := local_lt_graphBase (g := g) (AList.lookup_mem localType)
    change root.id < graphBase ls g at below
    have ids := congrArg PlaceId.id rootEq
    change graphBase ls g + value.id = root.id at ids
    omega
  have membership := lookup_fold_registers fn root rows s.mutableLocals disjoint
  simpa only [rows, List.foldl_map, SSA.regView, registerView, List.isEmpty_map] using membership

private def checkFrameRows (site : Occurrence)
    {locals physical : LocalTypes EarlyTy} {classes : AList PlaceId StorageClass}
    {sourceMutable targetMutable : List PlaceId}
    (localIndex : KeyIndex locals) (physicalIndex : KeyIndex physical)
    (classIndex : KeyIndex classes) (sourceSet : KeySet sourceMutable) (targetSet : KeySet targetMutable) :
    (rows : LocalTypes EarlyTy) → CheckM (PLift (∀ root ty, (root, ty) ∈ rows →
      AList.lookup locals root = some ty → AList.lookup classes root = some .materialized →
      AList.lookup physical root = some ty ∧ targetMutable.contains root = sourceMutable.contains root))
  | [] => pure ⟨fun _ _ h => nomatch h⟩
  | (root, ty) :: rest => do
    let rule : RuleId := ⟨``checkFrameCompat, 1⟩
    let declared ← localIndex.find site root
    let classified ← classIndex.find site root
    let declaredType ← meteredEq site declared.val (some ty)
    let _ : Decidable (declared.val = some ty) := declaredType
    let head : PLift (AList.lookup locals root = some ty →
        AList.lookup classes root = some .materialized →
        AList.lookup physical root = some ty ∧ targetMutable.contains root = sourceMutable.contains root) ←
      if h : declared.val = some ty ∧ classified.val = some .materialized then do
        let stored ← physicalIndex.find site root
        let typed ← requireEq rule site stored.val (some ty)
        let source ← sourceSet.contains site root
        let target ← targetSet.contains site root
        let writable ← require rule site (target.val = source.val)
        pure (⟨fun _ _ => ⟨stored.property.symm.trans typed.down,
          target.property.symm.trans (writable.down.trans source.property)⟩⟩ :
          PLift (_ → _ → _))
      else pure ⟨fun d c => (h ⟨declared.property.trans d, classified.property.trans c⟩).elim⟩
    let tail ← checkFrameRows site localIndex physicalIndex classIndex sourceSet targetSet rest
    return ⟨fun key t member d c => by
      rcases List.mem_cons.mp member with same | later
      · obtain ⟨rfl, rfl⟩ := Prod.mk.inj same
        exact head.down d c
      · exact tail.down key t later d c⟩

def checkFrameMetered (m : Mem slice profile) (s : Reg slice profile) (site : Occurrence)
    {locals graph} (found : AList.lookup m.functions site.fn = some (locals, graph))
    (header : checkHeader m s = true) (unique : (List.map Prod.fst s.functions).Nodup)
    (targetIndex : KeyIndex s.functions) (storageIndex : KeyIndex m.storage)
    (sourceMutability : KeyIndex m.mutableLocals) (targetMutability : KeyIndex s.mutableLocals) :
    CheckM (PLift (FrameCompat (language := sliceLanguage slice) m s site.fn)) := do
  let target ← requireSome ⟨``checkFrameCompat, 1⟩ site (← targetIndex.find site site.fn)
  let classes ← storageIndex.find site site.fn
  let sourceMutable ← sourceMutability.find site site.fn
  let targetMutable ← targetMutability.find site site.fn
  let localIndex ← KeyIndex.build site locals
  let physicalIndex ← KeyIndex.build site target.val.1
  let classIndex ← KeyIndex.build site (classes.val.getD [])
  let sourceSet ← KeySet.build site (sourceMutable.val.getD [])
  let targetSet ← KeySet.build site (targetMutable.val.getD [])
  let checked ← checkFrameRows site localIndex physicalIndex classIndex sourceSet targetSet locals
  have facts root ty (declared : m.rootType site.fn root = some ty)
      (classified : m.classAt site.fn root = some .materialized) :
      AList.lookup target.val.1 root = some ty ∧
        (targetMutable.val.getD []).contains root = (sourceMutable.val.getD []).contains root := by
    have localType : AList.lookup locals root = some ty := by simpa [Memory.rootType, found] using declared
    apply checked.down root ty (AList.lookup_mem localType) localType
    rw [classes.property]
    unfold Memory.classAt at classified
    cases h : AList.lookup m.storage site.fn with
    | none => simp [h] at classified
    | some table => simpa [h] using classified
  return ⟨⟨fun root ty d c => SSARenaming.registerType_of_local target.property (facts root ty d c).1,
    fun root ty d c => SSARenaming.registerClass_of_local target.property (facts root ty d c).1,
    fun _ => by
      unfold Memory.layoutAt
      change (AList.lookup s.layouts site.fn >>= _) = _
      rw [(checkHeader_iff m s).mp header |>.2.2.1],
    fun root ty d c => by
      rw [mutable_of_local unique target.property (facts root ty d c).1]
      rw [← targetMutable.property, ← sourceMutable.property]
      exact (facts root ty d c).2⟩⟩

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

end SSAChecker

end Concrete.Memory.SSAStaticCheck
