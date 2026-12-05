import Concrete.Interfaces.Pipeline
import Concrete.Memory.ReferenceSSALowering
import Concrete.Memory.SSAStaticCheck

/-! The instruction cases and witness fields used by the seal-fit fixtures,
adapted from the IR1 spike at `6580b6917`. -/

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

abbrev Rho (Ty : Type) (Literal : Ty → Type) := PlaceId → Option (Sigma (SSARead Ty Literal))

def updateRho {Ty : Type} {Literal : Ty → Type} (rho : Rho Ty Literal) (x : PlaceId)
    (value : Option (Sigma (SSARead Ty Literal))) : Rho Ty Literal :=
  fun y => if y = x then value else rho y

#guard_msgs (drop info) in #print axioms updateRho.eq_1

inductive DestRenames : Rho language.operands.Ty lang.literal →
    {ty : language.operands.Ty} → MemoryPlace _ ty → SSADest _ ty →
    Rho language.operands.Ty lang.literal → Prop where
  | materialized {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {p : Place _ ty} :
      DestRenames rho ⟨p, .materialized⟩ (.place p) rho
  | virtual {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {x : PlaceId} {r : SSAValue _ ty} :
      DestRenames rho ⟨⟨x, []⟩, .virtual⟩ (.reg r) (updateRho rho x (some ⟨ty, .value r⟩))

inductive BindingsRename : Rho language.operands.Ty lang.literal →
    List (FieldId × Sigma (MemoryPlace language.operands.Ty)) →
    List (FieldId × Sigma (SSADest language.operands.Ty)) →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {rho : Rho language.operands.Ty lang.literal} : BindingsRename rho [] [] rho
  | cons {rho : Rho language.operands.Ty lang.literal} {rho' rho'' : Rho language.operands.Ty lang.literal} {f : FieldId} {ty}
      {p : MemoryPlace _ ty} {d : SSADest _ ty} {ps ds} :
      DestRenames rho p d rho' → BindingsRename rho' ps ds rho'' →
      BindingsRename rho ((f, ⟨ty, p⟩) :: ps) ((f, ⟨ty, d⟩) :: ds) rho''

inductive AggregateRenames : Rho language.operands.Ty lang.literal →
    {ty : language.operands.Ty} → MemoryPlace _ ty → SSAAggregate _ ty →
    Rho language.operands.Ty lang.literal → Prop where
  | materialized {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {p : Place _ ty} :
      AggregateRenames rho ⟨p, .materialized⟩ (.materialized p) rho
  | virtual {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {x : PlaceId} {r : SSAValue _ ty} :
      rho x = some ⟨ty, .value r⟩ →
      AggregateRenames rho ⟨⟨x, []⟩, .virtual⟩ (.register r)
        (if language.operands.isCopy ty then rho else updateRho rho x none)

inductive ReadRenames (site : CFGSite) : Rho language.operands.Ty lang.literal →
    {ty : language.operands.Ty} → MemoryRead _ lang.literal ty → List (SSAOp lang) →
    SSARead _ lang.literal ty → Rho language.operands.Ty lang.literal → Prop where
  | literal {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {v : lang.literal ty} :
      ReadRenames site rho (.literal v) [] (.literal v) rho
  | virtualCopy {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {x : PlaceId} {r : SSARead _ lang.literal ty} :
      rho x = some ⟨ty, r⟩ → ReadRenames site rho (.copy ⟨⟨x, []⟩, .virtual⟩) [] r rho
  | virtualMove {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {x : PlaceId} {r : SSARead _ lang.literal ty} :
      rho x = some ⟨ty, r⟩ →
      ReadRenames site rho (.move ⟨⟨x, []⟩, .virtual⟩) [] r (updateRho rho x none)
  | materializedCopy {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty}
      {p : Place _ ty} {r : SSAValue _ ty} :
      ReadRenames site rho (.copy ⟨p, .materialized⟩)
        [.synthetic site (.load .copy r p)] (.value r) rho
  | materializedMove {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty}
      {p : Place _ ty} {r : SSAValue _ ty} :
      ReadRenames site rho (.move ⟨p, .materialized⟩)
        [.synthetic site (.load .move r p)] (.value r) rho

theorem ReadRenames.literalOperand {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {lit : lang.literal ty} {ops operand}
    (renames : ReadRenames (language := language) site rho (.literal lit) ops operand after) :
    operand = .literal lit := by
  cases renames
  rfl

theorem ReadRenames.literalLoads {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {lit : lang.literal ty} {ops operand}
    (rename : ReadRenames (language := language) site rho (.literal lit) ops operand after) :
    ops = [] := by
  cases rename
  rfl

theorem ReadRenames.literalEnvironment {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {lit : lang.literal ty} {ops operand}
    (rename : ReadRenames (language := language) site rho (.literal lit) ops operand after) :
    after = rho := by
  cases rename
  rfl

theorem ReadRenames.materializedLoad {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {mode : ReadMode} {place : Place _ ty} {ops operand}
    (rename : ReadRenames (language := language) site rho (mode.toMemoryRead ⟨place, .materialized⟩) ops operand after) :
    ∃ reg, ops = [.synthetic site (.load mode reg place)] ∧ operand = .value reg ∧ after = rho := by
  cases mode <;> cases rename <;> exact ⟨_, rfl, rfl, rfl⟩

theorem ReadRenames.virtualCopyOperand {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {root : PlaceId} {ops operand}
    (rename : ReadRenames (language := language) site rho (.copy ⟨⟨root, []⟩, .virtual⟩) ops operand after) :
    rho root = some ⟨ty, operand⟩ := by
  cases rename with
  | virtualCopy bound => exact bound

theorem ReadRenames.virtualCopyEnvironment {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {root : PlaceId} {ops operand}
    (rename : ReadRenames (language := language) site rho (.copy (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace _ ty))
      ops operand after) : after = rho := by
  cases rename
  rfl

theorem ReadRenames.loads_eq_nil {site : CFGSite} {ty : language.operands.Ty}
    {before after : Rho _ lang.literal} {read : MemoryRead _ lang.literal ty} {ops operand}
    (rename : ReadRenames (language := language) site before read ops operand after)
    (virtual : ∀ (place : Place _ ty), read ≠ .copy ⟨place, .materialized⟩ ∧
      read ≠ .move ⟨place, .materialized⟩) : ops = [] := by
  cases rename with
  | literal | virtualCopy _ | virtualMove _ => rfl
  | materializedCopy => exact ((virtual _).1 rfl).elim
  | materializedMove => exact ((virtual _).2 rfl).elim

/-- Reading a source operand can remove an environment entry. It cannot
introduce a new entry. -/
theorem ReadRenames.lookupBefore {site : CFGSite} {ty : language.operands.Ty}
    {before after : Rho _ lang.literal} {read : MemoryRead _ lang.literal ty} {ops operand}
    (rename : ReadRenames (language := language) site before read ops operand after)
    {root binding} (found : after root = some binding) :
    before root = some binding := by
  cases rename with
  | literal | virtualCopy _ | materializedCopy | materializedMove => exact found
  | virtualMove _ =>
    unfold updateRho at found
    split at found
    · cases found
    · exact found

inductive ArgsRename (site : Nat → CFGSite) :
    Nat → Rho language.operands.Ty lang.literal →
    {types : List language.operands.Ty} → Args (MemoryRead _ lang.literal) types →
    List (SSAOp lang) → Args (SSARead _ lang.literal) types →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {i rho} : ArgsRename site i rho .nil [] .nil rho
  | cons {i before middle after loads tail} {ty types}
      {read : MemoryRead _ lang.literal ty} {reads : Args (MemoryRead _ lang.literal) types}
      {operand : SSARead _ lang.literal ty} {operands : Args (SSARead _ lang.literal) types} :
      ReadRenames (site i) before read loads operand middle →
      ArgsRename site (i + 1) middle reads tail operands after →
      ArgsRename site i before (.cons read reads) (loads ++ tail) (.cons operand operands) after

inductive OperandsRename (site : Nat → CFGSite) :
    Nat → Rho language.operands.Ty lang.literal → List (Sigma (MemoryRead _ lang.literal)) →
    List (SSAOp lang) → List (Sigma (SSARead _ lang.literal)) →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {i rho} : OperandsRename site i rho [] [] [] rho
  | cons {i before middle after loads tail reads operands} {ty : language.operands.Ty}
      {read : MemoryRead _ lang.literal ty} {operand : SSARead _ lang.literal ty} :
      ReadRenames (site i) before read loads operand middle →
      OperandsRename site (i + 1) middle reads tail operands after →
      OperandsRename site i before (⟨ty, read⟩ :: reads) (loads ++ tail) (⟨ty, operand⟩ :: operands) after

/-- The list view of the dependent argument sequence retains its types. -/
def typedArgs {Ty : Type} {Read : Ty → Type} {types : List Ty} :
    Args Read types → List (Sigma Read)
  | .nil => []
  | .cons head tail => ⟨_, head⟩ :: typedArgs tail

#guard_msgs (drop info) in #print axioms typedArgs.eq_1
#guard_msgs (drop info) in #print axioms typedArgs.eq_2
#guard_msgs (drop info) in #print axioms typedArgs.eq_def

theorem ArgsRename.operands {site : Nat → CFGSite} {types : List language.operands.Ty}
    {src : Args (MemoryRead _ lang.literal) types} {dst : Args (SSARead _ lang.literal) types}
    {index before after loads}
    (rename : ArgsRename (language := language) site index before src loads dst after) :
    OperandsRename (language := language) site index before (typedArgs src) loads (typedArgs dst) after := by
  induction rename with
  | nil => exact .nil
  | cons first _ ih => exact .cons first ih

inductive CallDestRenames : Rho language.operands.Ty lang.literal →
    Option (Sigma (MemoryPlace language.operands.Ty)) → Option (Sigma (SSADest language.operands.Ty)) →
    Rho language.operands.Ty lang.literal → Prop where
  | none {rho} : CallDestRenames rho none none rho
  | some {before after} {ty : language.operands.Ty} {dst : MemoryPlace _ ty} {dest : SSADest _ ty} :
      DestRenames before dst dest after →
      CallDestRenames before (some ⟨ty, dst⟩) (some ⟨ty, dest⟩) after

inductive TransferDestRenames : Rho language.operands.Ty lang.literal → Origin →
    {ty : language.operands.Ty} → MemoryPlace _ ty → SSARead _ lang.literal ty →
    List (SSAOp lang) → List Origin → Rho language.operands.Ty lang.literal → Prop where
  | materialized {rho origin ty} {place : Place _ ty} {value : SSARead _ lang.literal ty} :
      TransferDestRenames rho origin ⟨place, .materialized⟩ value
        [.located origin (.assign place value)] [] rho
  | virtual {rho origin root ty} {value : SSARead _ lang.literal ty} :
      TransferDestRenames rho origin ⟨⟨root, []⟩, .virtual⟩ value [] [origin]
        (updateRho rho root (some ⟨_, value⟩))

theorem TransferDestRenames.materializedParts {rho after : Rho _ lang.literal}
    {origin ty} {place : Place _ ty} {value : SSARead _ lang.literal ty} {ops origins}
    (renamed : TransferDestRenames (language := language) rho origin ⟨place, .materialized⟩ value ops origins after) :
    ops = [.located origin (.assign place value)] ∧ origins = [] ∧ after = rho := by
  cases renamed
  exact ⟨rfl, rfl, rfl⟩

theorem TransferDestRenames.virtualParts {rho after : Rho _ lang.literal}
    {origin ty root} {value : SSARead _ lang.literal ty} {ops origins}
    (renamed : TransferDestRenames (language := language) rho origin ⟨⟨root, []⟩, .virtual⟩ value ops origins after) :
    ops = [] ∧ origins = [origin] ∧ after = updateRho rho root (some ⟨ty, value⟩) := by
  cases renamed
  exact ⟨rfl, rfl, rfl⟩

theorem DestRenames.virtualParts {rho after : Rho _ lang.literal} {ty} {root : PlaceId} {dest : SSADest _ ty}
    (renamed : DestRenames (language := language) rho ⟨⟨root, []⟩, .virtual⟩ dest after) :
    ∃ reg, dest = .reg reg ∧ after = updateRho rho root (some ⟨ty, .value reg⟩) := by
  cases renamed
  exact ⟨_, rfl, rfl⟩

/-- The operands being renamed belong to the very instruction fetched at the
guard, and the false edge carries that instruction's sum to its continuation. -/
structure ResidualGuard (ssa : SSA lang profile) (fn : FnId) (origin : Origin) (t : IntTy)
    (sum : SSAValue _ (lang.intTy t)) (flag : SSAValue _ lang.bool)
    (lhs rhs : SSARead _ lang.literal (lang.intTy t))
    (occ : Occurrence) (edge : CFGEdge (Sigma (SSARead _ lang.literal)))
    (next : SSABlock lang) (param : SSAValue _ (lang.intTy t)) : Prop where
  function : occ.fn = fn
  stored : ∃ locals graph block idx,
    AList.lookup ssa.functions fn = some (locals, graph) ∧
    (fn, locals, graph) ∈ ssa.functions ∧
    graph.blocks.find? (·.id == occ.block) = some block ∧
    block ∈ graph.blocks.toList ∧ block.id = occ.block ∧
    occ.slot = .instruction idx ∧ idx + 1 = block.body.length ∧
    block.body[idx]? = some (.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) ∧
    graph.blocks.find? (·.id == edge.target) = some next ∧
    (graph.blocks.toList.map Block.id).Nodup ∧
    graph.BlockGuardsAddWithOverflow block t origin sum flag lhs rhs edge next param

theorem ResidualGuard.instructionAt {ssa : SSA lang profile} {fn origin t sum flag lhs rhs occ edge next param}
    (guard : ResidualGuard ssa fn origin t sum flag lhs rhs occ edge next param) :
    ssa.InstructionAt occ (.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) := by
  obtain ⟨locals, graph, block, idx, _, member, _, inGraph, id, slot, _, fetched, _, _, _⟩ := guard.stored
  exact ⟨locals, graph, block, idx, guard.function.symm ▸ member, inGraph, id, slot, fetched⟩

theorem ResidualGuard.guardAt {ssa : SSA lang profile} {fn origin t sum flag lhs rhs occ edge next param}
    (guard : ResidualGuard ssa fn origin t sum flag lhs rhs occ edge next param) :
    ssa.GuardAt occ t origin := by
  obtain ⟨locals, graph, block, idx, _, member, _, inGraph, id, slot, last, found, _, _, paired⟩ :=
    guard.stored
  exact ⟨locals, graph, block, idx, sum, flag, lhs, rhs, edge, next, param,
    guard.function.symm ▸ member, inGraph, id, slot, last, found, paired⟩

inductive InstRenames (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat) :
    Rho language.operands.Ty lang.literal → LocatedOp (MemoryInst lang) → List (SSAOp lang) →
    List Origin → Rho language.operands.Ty lang.literal → Prop where
  | bind {before middle after origin loads ops origins ty} {dst : MemoryPlace _ ty}
      {read : MemoryRead _ lang.literal ty} {operand : SSARead _ lang.literal ty} :
      ReadRenames (.instOperand fn block idx 0) before read loads operand middle →
      TransferDestRenames middle origin dst operand ops origins after →
      InstRenames memory fn block idx before ⟨origin, .bind dst read⟩ (loads ++ ops) origins after
  | assign {before middle after origin loads ops origins ty} {dst : MemoryPlace _ ty}
      {read : MemoryRead _ lang.literal ty} {operand : SSARead _ lang.literal ty} :
      ReadRenames (.instOperand fn block idx 0) before read loads operand middle →
      TransferDestRenames middle origin dst operand ops origins after →
      InstRenames memory fn block idx before ⟨origin, .assign dst read⟩ (loads ++ ops) origins after
  | operation {before middle after origin loads checks addresses opcode types ty}
      {args : Args (MemoryRead _ lang.literal) types} {operands : Args (SSARead _ lang.literal) types}
      {dst : MemoryPlace _ ty} {dest : SSADest _ ty} {op : lang.operation opcode types ty} :
      ¬ (MemoryInst.op dst op args checks addresses).HasResidualAdd →
      ArgsRename (CFGSite.instOperand fn block idx) 0 before args loads operands middle →
      DestRenames middle dst dest after →
      InstRenames memory fn block idx before ⟨origin, .op dst op args checks addresses⟩
        (loads ++ [.located origin (.op dest op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))]) [] after
  | call {before middle after origin args loads operands dst dest checks callee} :
      OperandsRename (CFGSite.instOperand fn block idx) 0 before args loads operands middle →
      CallDestRenames middle dst dest after →
      InstRenames memory fn block idx before ⟨origin, .call callee dst args checks⟩
        (loads ++ [.located origin (.call callee dest operands checks)]) [] after
  | destructure {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {origin : Origin}
      {src : MemoryPlace _ ty} {aggregate : SSAAggregate _ ty} {fields bindings}
      {rho₁ rho₂ : Rho _ lang.literal} :
      AggregateRenames rho src aggregate rho₁ → BindingsRename rho₁ fields bindings rho₂ →
      InstRenames memory fn block idx rho ⟨origin, .destructure src fields⟩
        [.located origin (.destructure aggregate bindings)] [] rho₂
  | addWithOverflow {rho : Rho language.operands.Ty lang.literal} {t : IntTy} {origin : Origin} {dst flag lhs rhs dst' flag' lhs' rhs'}
      {rho₁ rho₂ rho₃ rho₄ : Rho _ lang.literal} {leftLoads rightLoads : List (SSAOp lang)} :
      ReadRenames (.instOperand fn block idx 0) rho lhs leftLoads lhs' rho₁ →
      ReadRenames (.instOperand fn block idx 1) rho₁ rhs rightLoads rhs' rho₂ →
      DestRenames rho₂ dst dst' rho₃ → DestRenames rho₃ flag flag' rho₄ → dst'.Disjoint flag' →
      InstRenames memory fn block idx rho ⟨origin, .addWithOverflow t dst flag lhs rhs⟩
        (leftLoads ++ rightLoads ++ [.located origin (.addWithOverflow t dst' flag' lhs' rhs')]) [] rho₄

  | beginMaterialized {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .materialized →
      InstRenames memory fn block idx rho ⟨origin, .beginLifetime root⟩
        [.located origin (.beginLifetime root)] [] rho
  | beginVirtual {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .virtual →
      InstRenames memory fn block idx rho ⟨origin, .beginLifetime root⟩ [] [origin] rho
  | endVirtual {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .virtual →
      InstRenames memory fn block idx rho ⟨origin, .endLifetime root⟩ [] [origin] (updateRho rho root none)
  | endMaterialized {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .materialized →
      InstRenames memory fn block idx rho ⟨origin, .endLifetime root⟩
        [.located origin (.endLifetime root)] [] (updateRho rho root none)

/-- Empty materialized destructuring leaves every entry environment intact. -/
theorem InstRenames.emptyMaterializedDestructure
    {memory : Memory lang profile} {fn block idx origin ty} {place : Place _ ty}
    {before after entry : Rho language.operands.Ty lang.literal} {ops origins}
    (rename : InstRenames memory fn block idx before
      ⟨origin, .destructure ⟨place, .materialized⟩ []⟩ ops origins after) :
    InstRenames memory fn block idx entry ⟨origin, .destructure ⟨place, .materialized⟩ []⟩
      [.located origin (.destructure (.materialized place) [])] [] entry := by
  cases rename with
  | destructure read fields =>
    cases read
    cases fields
    exact .destructure .materialized .nil


def ResidualDestination (origin : Origin) {t : IntTy}
    (dst : MemoryPlace _ (lang.intTy t)) (next : SSABlock lang)
    (param : SSAValue _ (lang.intTy t)) (resume : Rho _ lang.literal) : Prop :=
  match dst.storage with
  | .virtual => dst.logical.path = [] ∧ resume dst.logical.root = some ⟨lang.intTy t, .value param⟩
  | .materialized =>
    next.body.head? = some (.located origin (.assign dst.logical (.value param)))

#guard_msgs (drop info) in #print axioms ResidualDestination.eq_1

/-- The source reads determine their SSA operands and ordered synthetic loads. -/
def ResidualAddOperands {slice : Slice} (fn : FnId) (block : BlockId) (idx : Nat)
    (before afterReads : Rho EarlyTy (sliceLoweringLanguage slice).literal)
    (inst : MemoryInst (sliceLoweringLanguage slice)) (loads : List (SSAOp (sliceLoweringLanguage slice)))
    (t : IntTy) (dst : MemoryPlace _ ((sliceLoweringLanguage slice).intTy t))
    (lhs rhs : SSARead _ (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t)) : Prop :=
  ∃ l r middle leftLoads rightLoads,
    inst.ResidualPlainAdd t dst l r ∧
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle ∧
    ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads ∧
    loads = leftLoads ++ rightLoads

def ResidualAddContinuation {slice : Slice} (memory : Memory (sliceLoweringLanguage slice) profile)
    (fn : FnId) (afterReads : Rho EarlyTy (sliceLoweringLanguage slice).literal) {t : IntTy}
    (dst : MemoryPlace _ ((sliceLoweringLanguage slice).intTy t))
    (sum param : SSAValue _ ((sliceLoweringLanguage slice).intTy t))
    (edge : CFGEdge (Sigma (SSARead _ (sliceLoweringLanguage slice).literal)))
    (next : SSABlock (sliceLoweringLanguage slice))
    (resume : Rho EarlyTy (sliceLoweringLanguage slice).literal) : Prop :=
  let plan := ReferenceSSA.Register.continuationPlan
    ((AList.lookup memory.storage fn).getD []) afterReads dst sum param.id
  edge.arguments = plan.arguments ∧ next.params = plan.params ∧ resume = plan.env ∧
    (next.params.map fun p => p.2.id).Nodup

/-- The loads occupy the interval immediately before the checked add. The
index counts all operations in the stored block, including synthetic ones. -/
def ResidualLoadInterval {slice : Slice} (body loads : List (SSAOp (sliceLoweringLanguage slice)))
    (addIdx : Nat) : Prop :=
  loads.length ≤ addIdx ∧ ((body.take addIdx).drop (addIdx - loads.length)) = loads

theorem residualLoadInterval_split {slice : Slice}
    (prelude loads tail : List (SSAOp (sliceLoweringLanguage slice))) :
    ResidualLoadInterval (prelude ++ loads ++ tail) loads (prelude.length + loads.length) := by
  unfold ResidualLoadInterval
  rw [← List.length_append, List.take_left]
  simp

theorem residualLoadInterval_append {slice : Slice}
    (prelude loads : List (SSAOp (sliceLoweringLanguage slice))) (add : SSAOp (sliceLoweringLanguage slice)) :
    ResidualLoadInterval (prelude ++ loads ++ [add]) loads (prelude.length + loads.length) := by
  unfold ResidualLoadInterval
  rw [← List.length_append, List.take_left]
  simp

theorem ResidualLoadInterval.fetch {slice : Slice} {body loads : List (SSAOp (sliceLoweringLanguage slice))}
    {addIdx i : Nat} (interval : ResidualLoadInterval body loads addIdx) (inside : i < loads.length) :
    body[addIdx - loads.length + i]? = loads[i]? := by
  have eq := congrArg (fun ops : List (SSAOp (sliceLoweringLanguage slice)) => ops[i]?) interval.2
  rw [List.getElem?_drop, List.getElem?_take_of_lt (by have := interval.1; omega)] at eq
  exact eq

/-- A residual add ends a segment. Its success continuation is a separate
segment, with its own entry renaming for the explicit carried arguments. -/
structure InstRenames.ResidualAdd {slice : Slice} (memory : Memory (sliceLoweringLanguage slice) profile)
    (ssa : SSA (sliceLoweringLanguage slice) profile)
    (fn : FnId) (block : BlockId) (idx : Nat)
    (before afterReads : Rho EarlyTy (sliceLoweringLanguage slice).literal)
    (source : LocatedOp (MemoryInst (sliceLoweringLanguage slice))) (loads : List (SSAOp (sliceLoweringLanguage slice))) (t : IntTy)
    (dst : MemoryPlace _ ((sliceLoweringLanguage slice).intTy t)) (sum : SSAValue _ ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue _ (sliceLoweringLanguage slice).bool) (lhs rhs : SSARead _ (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (target : Occurrence) (edge : CFGEdge (Sigma (SSARead _ (sliceLoweringLanguage slice).literal)))
    (next : SSABlock (sliceLoweringLanguage slice)) (param : SSAValue _ ((sliceLoweringLanguage slice).intTy t))
    (resume : Rho EarlyTy (sliceLoweringLanguage slice).literal) : Prop where
  sourceAt : memory.InstructionAt ⟨fn, block, .instruction idx⟩ source
  operands : ResidualAddOperands (slice := slice) fn block idx before afterReads source.instruction loads t dst lhs rhs
  checks : memory.SSAResidualChecksSupported = true
  guard : ResidualGuard (language := sliceLanguage slice) ssa fn source.origin t sum flag lhs rhs target edge next param
  loadInterval : ∀ locals graph stored addIdx,
    AList.lookup ssa.functions target.fn = some (locals, graph) →
    graph.blocks.find? (·.id == target.block) = some stored →
    target.slot = .instruction addIdx →
    ResidualLoadInterval stored.body loads addIdx
  destination : ResidualDestination (language := sliceLanguage slice) source.origin dst next param resume
  continuation : ResidualAddContinuation memory fn afterReads dst sum param edge next resume
  fresh : ReferenceSSA.Register.Env.AvoidsDefs before
    (loads ++ [.located source.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)])

theorem InstRenames.ResidualAdd.checkedAddPair {slice : Slice} {memory : Memory (sliceLoweringLanguage slice) profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads source loads t dst sum flag lhs rhs target edge next param resume}
    (add : InstRenames.ResidualAdd memory ssa fn block idx before afterReads source loads
      t dst sum flag lhs rhs target edge next param resume) :
    CheckedAddPair memory ssa ⟨fn, block, .instruction idx⟩ target := by
  obtain ⟨_, _, _, _, _, inst, _, _, _⟩ := add.operands
  cases source with
  | mk origin instruction =>
    exact ⟨add.guard.function.symm, origin, t,
      .inl ⟨instruction, add.sourceAt, inst.isResidualPlainAdd, add.guard.guardAt⟩⟩

open ReferenceSSA ReferenceSSA.Register in
def StoredInstFresh {slice : Slice} (inst : MemoryInst (EarlyLowering slice))
    (env : Env slice) (ops : Body slice) : Prop :=
  match inst with
  | .bind .. | .assign .. | .op .. | .call .. | .addWithOverflow .. => env.AvoidsDefs ops
  | _ => True

open ReferenceSSA ReferenceSSA.Register in
/-- An ordinary instruction renames to the interval after a stored prelude.
The image includes the instruction's synthetic loads, when present. -/
def StoredInstRenaming {slice : Slice} (memory : EarlyMem slice profile) (ssa : EarlySSA slice profile)
    (fn : FnId) (block : BlockId) (idx : Nat) (instruction : LocatedOp (MemoryInst (EarlyLowering slice))) : Prop :=
  ∃ (locals : LocalTypes EarlyTy) (graph : EarlySSAGraph slice) (stored : EarlySSABlock slice)
    (prelude ops tail : Body slice) (origins : List Origin) (before after : Env slice),
    AList.lookup ssa.functions fn = some (locals, graph) ∧
    graph.blocks.find? (·.id == stored.id) = some stored ∧
    stored.body = prelude ++ ops ++ tail ∧
    InstRenames (language := sliceLanguage slice) memory fn block idx before instruction ops origins after ∧
    StoredInstFresh instruction.instruction before ops

/-- The ordered synthetic loads immediately preceding a fetched instruction.
This is shared by ordinary and residual lowering. -/
structure StoredLoadPrefix {slice : Slice}
    (ssa : SSA (sliceLoweringLanguage slice) profile)
    (fn : FnId) (block : BlockId) (addIdx : Nat)
    (loads : List (SSAOp (sliceLoweringLanguage slice))) (op : SSAOp (sliceLoweringLanguage slice)) : Prop where
  stored : ∃ locals graph image,
    AList.lookup ssa.functions fn = some (locals, graph) ∧
    graph.blocks.find? (·.id == block) = some image ∧
    ResidualLoadInterval image.body loads addIdx ∧ image.body[addIdx]? = some op

theorem InstRenames.ResidualAdd.storedLoadPrefix {slice : Slice}
    {source : Memory (sliceLoweringLanguage slice) profile} {ssa : SSA (sliceLoweringLanguage slice) profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs targetBlock addIdx edge next param resume}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, targetBlock, .instruction addIdx⟩ edge next param resume) :
    StoredLoadPrefix ssa fn targetBlock addIdx loads
      (.located inst.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) := by
  obtain ⟨locals, graph, stored, actual, lookup, _, found, _, _, slot, _, fetched, _, _, _⟩ := rename.guard.stored
  cases OccurrenceSlot.instruction.inj slot
  exact ⟨⟨locals, graph, stored, lookup, found,
    rename.loadInterval locals graph stored _ (rename.guard.function.symm ▸ lookup) found slot, fetched⟩⟩

inductive InstsRename (memory : Memory lang profile) (fn : FnId) (block : BlockId) :
    Nat → Rho language.operands.Ty lang.literal →
    List (LocatedOp (MemoryInst lang)) → List (SSAOp lang) → List Origin →
    Rho language.operands.Ty lang.literal → Prop where
  | nil {idx : Nat} {rho : Rho language.operands.Ty lang.literal} :
      InstsRename memory fn block idx rho [] [] [] rho
  | cons {idx : Nat} {rho₀ rho₁ rho₂ : Rho language.operands.Ty lang.literal}
      {inst rest ops tailOps origins tailOrigins} :
      InstRenames memory fn block idx rho₀ inst ops origins rho₁ →
      InstsRename memory fn block (idx + 1) rho₁ rest tailOps tailOrigins rho₂ →
      InstsRename memory fn block idx rho₀ (inst :: rest) (ops ++ tailOps) (origins ++ tailOrigins) rho₂

structure RenamingWitness (Ty : Type) (Literal : Ty → Type) where
  blockMap : BlockId → Option BlockId
  entryRho : BlockId → Rho Ty Literal

def SSA.baseOf (ssa : SSA lang profile) (fn : FnId) : Nat :=
  ((AList.lookup ssa.functions fn).map fun (locals, graph) => graphBase locals graph).getD 0

theorem SSA.baseOf_of_lookup {ssa : SSA lang profile} {fn locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph)) :
    SSA.baseOf (language := language) ssa fn = graphBase locals graph := by
  simp [SSA.baseOf, found]

-- The checker witness carries the local derivation at each source point.
-- The block relation is a parameter here so the port can exercise the final
-- carrier without assuming the spike's old entry and two-block edge layout.
structure ProgramRenaming (memory : Memory lang profile) (ssa : SSA lang profile)
    (BlockRenames : FnId → MemoryBlock lang → RenamingWitness _ lang.literal → Prop) where
  witnessOf : FnId → RenamingWitness _ lang.literal
  header : ssa.project = memory.project ∧ ssa.entry = memory.entry ∧
    ssa.layouts = memory.layouts ∧ ssa.signatures = memory.signatures ∧
    ssa.declarations = memory.declarations
  compat : ∀ fn, (memory.graphAt fn).isSome → FrameCompat (language := language) memory ssa fn
  defined : ∀ fn, (memory.graphAt fn).isSome = (AList.lookup ssa.functions fn).isSome
  renamingOf : ∀ fn graph, memory.graphAt fn = some graph →
    ∀ block ∈ graph.blocks.toList, BlockRenames fn block (witnessOf fn)

end Concrete.Memory.SSARenaming
