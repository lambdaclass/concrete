import Concrete.Interfaces.Pipeline
import Concrete.Memory.ReferenceSSAValidation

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

theorem ReadRenames.literalEnvironment {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {lit : lang.literal ty} {ops operand}
    (rename : ReadRenames (language := language) site rho (.literal lit) ops operand after) :
    after = rho := by
  cases rename
  rfl

theorem ReadRenames.materializedCopyLoad {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {place : Place _ ty} {ops operand}
    (rename : ReadRenames (language := language) site rho (.copy ⟨place, .materialized⟩) ops operand after) :
    ∃ reg, ops = [.synthetic site (.load .copy reg place)] ∧ operand = .value reg ∧ after = rho := by
  cases rename
  exact ⟨_, rfl, rfl, rfl⟩

theorem ReadRenames.virtualCopyOperand {site : CFGSite} {ty : language.operands.Ty}
    {rho after : Rho _ lang.literal} {root : PlaceId} {ops operand}
    (rename : ReadRenames (language := language) site rho (.copy ⟨⟨root, []⟩, .virtual⟩) ops operand after) :
    rho root = some ⟨ty, operand⟩ := by
  cases rename with
  | virtualCopy bound => exact bound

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

section ReferenceOperands

open ReferenceSSA.Register

private theorem lookupTyped_sound {slice : Slice} {env : Env slice} {root ty value}
    (found : lookupTyped env root ty = some value) : env root = some ⟨ty, value⟩ := by
  unfold lookupTyped at found
  cases h : env root with
  | none => simp [h] at found
  | some binding =>
    obtain ⟨actual, read⟩ := binding
    simp only [h] at found
    split at found
    · rename_i same
      subst actual
      cases Option.some.inj found
      rfl
    · cases found

theorem lowerRead_renames {slice : Slice} {site} {env : Env slice} {ty : EarlyTy}
    {read : MemoryRead _ (sliceLoweringLanguage slice).literal ty} {fresh loads value next}
    (lowered : lowerRead site env read fresh = .ok (loads, value, next)) :
    ReadRenames (language := sliceLanguage slice) site env read loads value (env.afterRead read) := by
  cases read with
  | literal lit =>
    cases lowered
    exact .literal
  | copy place =>
    obtain ⟨⟨root, path⟩, storage⟩ := place
    cases storage
    · cases path with
      | nil =>
        cases h : lookupTyped env root ty with
        | none => simp [lowerRead, h] at lowered
        | some operand =>
          simp [lowerRead, h] at lowered
          obtain ⟨rfl, rfl, rfl⟩ := lowered
          exact .virtualCopy (lookupTyped_sound h)
      | cons _ _ => simp [lowerRead] at lowered
    · cases lowered
      exact .materializedCopy
  | move place =>
    obtain ⟨⟨root, path⟩, storage⟩ := place
    cases storage
    · cases path with
      | nil =>
        cases h : lookupTyped env root ty with
        | none => simp [lowerRead, h] at lowered
        | some operand =>
          simp [lowerRead, h] at lowered
          obtain ⟨rfl, rfl, rfl⟩ := lowered
          exact .virtualMove (lookupTyped_sound h)
      | cons _ _ => simp [lowerRead] at lowered
    · cases lowered
      exact .materializedMove

theorem lowerDest_renames {slice : Slice} {env : Env slice} {ty : EarlyTy}
    {dst : MemoryPlace _ ty} {fresh value after next}
    (lowered : lowerDest env dst fresh = .ok (value, after, next)) :
    DestRenames (language := sliceLanguage slice) env dst value after := by
  obtain ⟨⟨root, path⟩, storage⟩ := dst
  cases storage with
  | materialized =>
    cases lowered
    exact .materialized
  | virtual =>
    cases path with
    | nil =>
      cases lowered
      exact .virtual
    | cons _ _ => simp [lowerDest] at lowered

private theorem lowerDest_fresh {slice : Slice} {env : Env slice} {ty : EarlyTy}
    {dst : MemoryPlace _ ty} {fresh value after next}
    (lowered : lowerDest env dst fresh = .ok (value, after, next)) :
    fresh ≤ next ∧ ∀ reg, value = .reg reg → reg.id = fresh ∧ fresh < next := by
  obtain ⟨⟨root, path⟩, storage⟩ := dst
  cases storage with
  | materialized =>
    cases lowered
    exact ⟨Nat.le_refl _, fun _ => nofun⟩
  | virtual =>
    cases path with
    | nil =>
      cases lowered
      exact ⟨Nat.le_succ _, fun _ eq => ⟨congrArg SSAValue.id (SSADest.reg.inj eq).symm, Nat.lt_succ_self _⟩⟩
    | cons _ _ => simp [lowerDest] at lowered

def SharedDestinationsDisjoint {Ty : Type} {ty flagTy : Ty}
    (sum : SSADest Ty ty) (flag : SSADest Ty flagTy) : Prop :=
  match sum, flag with
  | .place sum, .place flag => placesDisjoint sum flag
  | _, _ => True

private theorem lowerDest_avoids {slice : Slice} {env reference : Env slice} {ty : EarlyTy}
    {dst : MemoryPlace _ ty} {fresh value after next}
    (lowered : lowerDest env dst fresh = .ok (value, after, next))
    (bounded : reference.Below fresh)
    {root argTy} {reg : SSAValue EarlyTy argTy}
    (binding : reference root = some ⟨argTy, .value reg⟩)
    {defined} (member : defined ∈ destDefs value) : reg.id ≠ defined.2.id := by
  cases value with
  | place => cases member
  | reg value =>
    cases List.mem_singleton.mp member
    change reg.id ≠ value.id
    rw [((lowerDest_fresh lowered).2 value rfl).1]
    exact Nat.ne_of_lt (bounded root argTy reg binding)

private theorem lowerDest_disjoint {slice : Slice} {before : Env slice} {ty flagTy : EarlyTy}
    {dst : MemoryPlace _ ty} {flag : MemoryPlace _ flagTy}
    {sum' : SSADest _ ty} {flag' : SSADest _ flagTy} {middle after fresh middleReg next}
    (places : SharedDestinationsDisjoint sum' flag')
    (sum : lowerDest before dst fresh = .ok (sum', middle, middleReg))
    (overflow : lowerDest middle flag middleReg = .ok (flag', after, next)) :
    sum'.Disjoint flag' := by
  have sumFresh := lowerDest_fresh sum
  have flagFresh := lowerDest_fresh overflow
  cases sum' with
  | place sumPlace =>
    cases flag' with
    | place flagPlace => exact places
    | reg _ => trivial
  | reg sumReg =>
    cases flag' with
    | place _ => trivial
    | reg flagReg =>
      intro id
      have left := sumFresh.2 sumReg rfl
      have right := flagFresh.2 flagReg rfl
      omega

theorem lowerDestructureBindings_renames {slice : Slice} {env : Env slice}
    {fields fresh bindings after next}
    (lowered : lowerDestructureBindings env fields fresh = .ok (bindings, after, next)) :
    BindingsRename (language := sliceLanguage slice) env fields bindings after := by
  induction fields generalizing env fresh bindings after next with
  | nil =>
    cases lowered
    exact .nil
  | cons field fields ih =>
    obtain ⟨name, ty, dst⟩ := field
    cases head : lowerDest env dst fresh with
    | error rule => simp [lowerDestructureBindings, head, bind, Except.bind] at lowered
    | ok dest =>
      obtain ⟨value, middle, headNext⟩ := dest
      cases tail : lowerDestructureBindings middle fields headNext with
      | error rule => simp [lowerDestructureBindings, head, tail, bind, Except.bind] at lowered
      | ok result =>
        obtain ⟨renamed, final, tailNext⟩ := result
        simp [lowerDestructureBindings, head, tail, bind, Except.bind, pure, Except.pure] at lowered
        obtain ⟨rfl, rfl, rfl⟩ := lowered
        exact .cons (lowerDest_renames head) (ih tail)

end ReferenceOperands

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


example (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat)
    (rho : Rho language.operands.Ty lang.literal) (origin : Origin) (t : IntTy)
    (sumRoot flagRoot : PlaceId) (sumReg : SSAValue _ (lang.intTy t)) (flagReg : SSAValue _ lang.bool)
    (lhs rhs : lang.literal (lang.intTy t)) (distinct : sumReg.id ≠ flagReg.id) :
    InstRenames memory fn block idx rho
      ⟨origin, .addWithOverflow t ⟨⟨sumRoot, []⟩, .virtual⟩ ⟨⟨flagRoot, []⟩, .virtual⟩
        (.literal lhs) (.literal rhs)⟩
      [.located origin (.addWithOverflow t (.reg sumReg) (.reg flagReg) (.literal lhs) (.literal rhs))] []
      (updateRho (updateRho rho sumRoot (some ⟨_, .value sumReg⟩)) flagRoot (some ⟨_, .value flagReg⟩)) :=
  .addWithOverflow .literal .literal .virtual .virtual distinct

example (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat)
    (rho : Rho language.operands.Ty lang.literal) (origin : Origin)
    {aggTy fieldTy : language.operands.Ty} (src : Place _ aggTy) (field : FieldId)
    (root : PlaceId) (dest : SSAValue _ fieldTy) :
    InstRenames memory fn block idx rho
      ⟨origin, .destructure ⟨src, .materialized⟩ [(field, ⟨fieldTy, ⟨⟨root, []⟩, .virtual⟩⟩)]⟩
      [.located origin (.destructure (.materialized src) [(field, ⟨fieldTy, .reg dest⟩)])] []
      (updateRho rho root (some ⟨fieldTy, .value dest⟩)) :=
  .destructure .materialized (.cons .virtual .nil)

open ReferenceSSA ReferenceSSA.Register in
private theorem lowerOperands_renames {slice : Slice} {site index} {env : Env slice}
    {reads : List (Sigma (MemoryRead EarlyTy (EarlyLowering slice).literal))}
    {fresh loads operands after final}
    (lowered : lowerOperands site env reads fresh index = .ok (loads, operands, after, final)) :
    OperandsRename (language := sliceLanguage slice) site index env reads loads operands after := by
  induction reads generalizing index env fresh loads operands after final with
  | nil =>
    cases lowered
    exact .nil
  | cons arg reads ih =>
    obtain ⟨ty, read⟩ := arg
    simp only [lowerOperands, bind, Except.bind, pure, Except.pure] at lowered
    split at lowered
    · cases lowered
    · rename_i firstResult first
      obtain ⟨prefixLoads, operand, next⟩ := firstResult
      dsimp only at lowered
      split at lowered
      · cases lowered
      · rename_i restResult rest
        obtain ⟨tail, renamed, finish, counter⟩ := restResult
        cases lowered
        exact .cons (lowerRead_renames first) (ih rest)

open ReferenceSSA ReferenceSSA.Register in
private theorem lowerArgs_renames {slice : Slice} {site index} {env : Env slice}
    {types : List EarlyTy} {reads : Args (MemoryRead EarlyTy (EarlyLowering slice).literal) types}
    {fresh loads operands after final}
    (lowered : lowerArgs site env reads fresh index = .ok (loads, operands, after, final)) :
    ArgsRename (language := sliceLanguage slice) site index env reads loads operands after := by
  induction reads generalizing index env fresh loads after final with
  | nil =>
    cases lowered
    exact .nil
  | cons read reads ih =>
    simp only [lowerArgs, bind, Except.bind, pure, Except.pure] at lowered
    split at lowered
    · cases lowered
    · rename_i firstResult first
      obtain ⟨prefixLoads, operand, next⟩ := firstResult
      dsimp only at lowered
      split at lowered
      · cases lowered
      · rename_i restResult rest
        obtain ⟨tail, renamed, finish, counter⟩ := restResult
        cases lowered
        exact .cons (lowerRead_renames first) (ih rest)

open ReferenceSSA ReferenceSSA.Register in
theorem lowerOperation_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {opcode types ty} {dst : MemoryPlace EarlyTy ty} {op : (EarlyLowering slice).operation opcode types ty}
    {args checks addresses} {inactive}
    (classified : classifyResidualAdd (.op dst op args checks addresses) = .other inactive)
    (bounded : env.Below fresh)
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .op dst op args checks addresses⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .op dst op args checks addresses⟩ ops origins after ∧ segment.body = ops ++ tail ∧ env.AvoidsDefs ops := by
  rw [lowerInsts.eq_6 classes graph plans fn block idx env ending fresh blockFresh origin rest
    opcode types ty dst op args checks addresses inactive classified] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  split at lowered
  · cases lowered
  · rename_i loweredArgs read
    obtain ⟨loads, operands, middle, next⟩ := loweredArgs
    dsimp only at lowered
    split at lowered
    · cases lowered
    · rename_i loweredDest dest
      obtain ⟨dest', after, counter⟩ := loweredDest
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        refine ⟨_, _, [], _, .operation inactive (lowerArgs_renames read) (lowerDest_renames dest),
          (List.append_assoc loads [_] _).symm, ?_⟩
        let operation : SSAOp (EarlyLowering slice) := .located origin
          (.op dest' op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))
        refine (lowerArgs_avoidsDefs read bounded).append (right := [operation]) ?_
        intro root ty reg binding emitted member defined definition
        cases List.mem_singleton.mp member
        exact lowerDest_avoids dest (bounded.mono (lowerArgs_mono read)) binding definition

open ReferenceSSA ReferenceSSA.Register in
theorem lowerCall_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {callee dst args checks}
    (bounded : env.Below fresh)
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .call callee dst args checks⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .call callee dst args checks⟩ ops origins after ∧ segment.body = ops ++ tail ∧ env.AvoidsDefs ops := by
  rw [lowerInsts.eq_11] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  split at lowered
  · cases lowered
  · rename_i loweredArgs read
    obtain ⟨loads, operands, middle, next⟩ := loweredArgs
    dsimp only at lowered
    cases dst with
    | none =>
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        refine ⟨_, _, [], _, .call (lowerOperands_renames read) .none,
          (List.append_assoc loads [_] _).symm, ?_⟩
        refine (lowerOperands_avoidsDefs read bounded).append
          (right := [.located origin (.call callee none operands checks)]) ?_
        intro root ty reg binding emitted member defined definition
        cases List.mem_singleton.mp member
        cases definition
    | some dst =>
      obtain ⟨ty, place⟩ := dst
      dsimp only at lowered
      split at lowered
      · cases lowered
      · rename_i loweredDest dest
        obtain ⟨dest', after, counter⟩ := loweredDest
        dsimp only at lowered
        split at lowered
        · cases lowered
        · cases lowered
          refine ⟨_, _, [], _, .call (lowerOperands_renames read) (.some (lowerDest_renames dest)),
            (List.append_assoc loads [_] _).symm, ?_⟩
          refine (lowerOperands_avoidsDefs read bounded).append
            (right := [.located origin (.call callee (some ⟨ty, dest'⟩) operands checks)]) ?_
          intro root ty reg binding emitted member defined definition
          cases List.mem_singleton.mp member
          exact lowerDest_avoids dest (bounded.mono (lowerOperands_mono read)) binding definition

open ReferenceSSA ReferenceSSA.Register in
theorem lowerBind_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {ty} {dst : MemoryPlace EarlyTy ty} {read}
    (bounded : env.Below fresh)
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .bind dst read⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .bind dst read⟩ ops origins after ∧ segment.body = ops ++ tail ∧ env.AvoidsDefs ops := by
  rw [lowerInsts.eq_4] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  split at lowered
  · cases lowered
  · rename_i loweredRead readOk
    obtain ⟨loads, operand, next⟩ := loweredRead
    obtain ⟨⟨root, path⟩, storage⟩ := dst
    cases storage with
    | materialized =>
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        refine ⟨_, _, [], _, .bind (lowerRead_renames readOk) .materialized, rfl, ?_⟩
        refine (lowerRead_avoidsDefs readOk bounded).append
          (right := [.located origin (.assign ⟨root, path⟩ operand)]) ?_
        intro _ _ _ _ emitted member _ defined
        cases List.mem_singleton.mp member
        cases defined
    | virtual =>
      cases path with
      | cons _ _ => cases lowered
      | nil =>
        simp only [List.isEmpty, ite_true] at lowered
        split at lowered
        · cases lowered
        · cases lowered
          exact ⟨_, _, [origin], _, .bind (lowerRead_renames readOk) .virtual, rfl,
            (lowerRead_avoidsDefs readOk bounded).append (right := []) (by intro _ _ _ _ _ absent; cases absent)⟩

open ReferenceSSA ReferenceSSA.Register in
theorem lowerAssign_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {ty} {dst : MemoryPlace EarlyTy ty} {read}
    (bounded : env.Below fresh)
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .assign dst read⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .assign dst read⟩ ops origins after ∧ segment.body = ops ++ tail ∧ env.AvoidsDefs ops := by
  rw [lowerInsts.eq_5] at lowered
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  split at lowered
  · cases lowered
  · rename_i loweredRead readOk
    obtain ⟨loads, operand, next⟩ := loweredRead
    obtain ⟨⟨root, path⟩, storage⟩ := dst
    cases storage with
    | materialized =>
      dsimp only at lowered
      split at lowered
      · cases lowered
      · cases lowered
        refine ⟨_, _, [], _, .assign (lowerRead_renames readOk) .materialized, rfl, ?_⟩
        refine (lowerRead_avoidsDefs readOk bounded).append
          (right := [.located origin (.assign ⟨root, path⟩ operand)]) ?_
        intro _ _ _ _ emitted member _ defined
        cases List.mem_singleton.mp member
        cases defined
    | virtual =>
      cases path with
      | cons _ _ => cases lowered
      | nil =>
        simp only [List.isEmpty, ite_true] at lowered
        split at lowered
        · cases lowered
        · cases lowered
          exact ⟨_, _, [origin], _, .assign (lowerRead_renames readOk) .virtual, rfl,
            (lowerRead_avoidsDefs readOk bounded).append (right := []) (by intro _ _ _ _ _ absent; cases absent)⟩

open ReferenceSSA ReferenceSSA.Register in
/-- Invert successful lifetime lowering using the function's storage classification. -/
theorem lowerBeginLifetime_renames {slice : Slice} {memory : EarlyMem slice profile}
    {graph plans fn block idx} {env : Env slice} {origin} {root : PlaceId}
    {rest ending fresh blockFresh segment}
    (lowered : lowerInsts ((AList.lookup memory.storage fn).getD []) graph plans fn block idx env
      (⟨origin, .beginLifetime root⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .beginLifetime root⟩ ops origins after ∧ segment.body = ops ++ tail := by
  rw [lowerInsts.eq_8] at lowered
  cases row : AList.lookup memory.storage fn with
  | none => simp [row, AList.lookup] at lowered
  | some classes =>
    simp only [row, Option.getD_some] at lowered
    cases cls : AList.lookup classes root with
    | none => simp [cls] at lowered
    | some clsValue =>
      have classified : memory.classAt fn root = some clsValue := by
        simp [Memory.classAt, row, cls, bind, Option.bind]
      rw [cls] at lowered
      simp only [bind, Except.bind, pure, Except.pure] at lowered
      split at lowered
      · cases lowered
      · cases clsValue with
        | virtual =>
          cases lowered
          exact ⟨[], _, [origin], _, .beginVirtual classified, rfl⟩
        | materialized =>
          cases lowered
          exact ⟨_, _, [], _, .beginMaterialized classified, rfl⟩

open ReferenceSSA ReferenceSSA.Register in
/-- Invert successful lifetime lowering using the function's storage classification. -/
theorem lowerEndLifetime_renames {slice : Slice} {memory : EarlyMem slice profile}
    {graph plans fn block idx} {env : Env slice} {origin} {root : PlaceId}
    {rest ending fresh blockFresh segment}
    (lowered : lowerInsts ((AList.lookup memory.storage fn).getD []) graph plans fn block idx env
      (⟨origin, .endLifetime root⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (origins : List Origin) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .endLifetime root⟩ ops origins after ∧ segment.body = ops ++ tail := by
  rw [lowerInsts.eq_9] at lowered
  cases row : AList.lookup memory.storage fn with
  | none => simp [row, AList.lookup] at lowered
  | some classes =>
    simp only [row, Option.getD_some] at lowered
    cases cls : AList.lookup classes root with
    | none => simp [cls] at lowered
    | some clsValue =>
      have classified : memory.classAt fn root = some clsValue := by
        simp [Memory.classAt, row, cls, bind, Option.bind]
      rw [cls] at lowered
      simp only [bind, Except.bind, pure, Except.pure] at lowered
      split at lowered
      · cases lowered
      · cases clsValue with
        | virtual =>
          cases lowered
          exact ⟨[], _, [origin], _, .endVirtual classified, rfl⟩
        | materialized =>
          cases lowered
          exact ⟨_, _, [], _, .endMaterialized classified, rfl⟩

open ReferenceSSA ReferenceSSA.Register in
/-- The stored prefix for an existing checked add includes its loads in
operand order and keeps the assignment order of its two results. -/
theorem lowerChecked_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)}
    {flag : MemoryPlace EarlyTy (EarlyLowering slice).bool}
    {l r : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)}
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .addWithOverflow t dst flag l r⟩ :: rest) ending fresh blockFresh = .ok segment)
    (bounded : env.Below fresh)
    (formed : ∀ sum flag lhs rhs,
      (RegOp.located origin (.addWithOverflow t sum flag lhs rhs) : SSAOp (EarlyLowering slice)) ∈ segment.body →
      SharedDestinationsDisjoint sum flag) :
    ∃ (ops tail : Body slice) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .addWithOverflow t dst flag l r⟩ ops [] after ∧ segment.body = ops ++ tail ∧ env.AvoidsDefs ops := by
  rw [lowerInsts.eq_7] at lowered
  cases left : lowerRead (.instOperand fn block idx 0) env l fresh with
  | error rule => simp [left, bind, Except.bind] at lowered
  | ok leftResult =>
    obtain ⟨leftLoads, lhs, next⟩ := leftResult
    cases right : lowerRead (.instOperand fn block idx 1) (env.afterRead l) r next with
    | error rule => simp [left, right, bind, Except.bind] at lowered
    | ok rightResult =>
      obtain ⟨rightLoads, rhs, addReg⟩ := rightResult
      simp only [left, right, bind, Except.bind] at lowered
      cases sum : lowerDest ((env.afterRead l).afterRead r) dst addReg with
      | error rule => rw [sum] at lowered; cases lowered
      | ok result =>
        obtain ⟨sum', middle, nextReg⟩ := result
        rw [sum] at lowered
        dsimp only at lowered
        cases overflow : lowerDest middle flag nextReg with
        | error rule => rw [overflow] at lowered; cases lowered
        | ok result =>
          obtain ⟨flag', after, finalReg⟩ := result
          rw [overflow] at lowered
          dsimp only at lowered
          split at lowered
          · cases lowered
          · rename_i suffix found
            cases lowered
            let op : SSAOp (EarlyLowering slice) := .located origin (.addWithOverflow t sum' flag' lhs rhs)
            have present : op ∈ leftLoads ++ rightLoads ++ op :: suffix.body :=
              List.mem_append_right _ (.head _)
            refine ⟨_, suffix.body, after, .addWithOverflow (lowerRead_renames left) (lowerRead_renames right)
              (lowerDest_renames sum) (lowerDest_renames overflow)
              (lowerDest_disjoint (formed _ _ _ _ present) sum overflow),
              (List.append_assoc (leftLoads ++ rightLoads) [op] suffix.body).symm, ?_⟩
            refine ((lowerRead_avoidsDefs left bounded).append
              (lowerRead_avoidsDefs right (bounded.mono (lowerRead_mono left)))).append (right := [op]) ?_
            intro root ty reg binding emitted member dest defined
            cases List.mem_singleton.mp member
            have old := bounded root ty reg binding
            have leftNext := lowerRead_mono left
            have rightNext := lowerRead_mono right
            simp only [op, opDefs, List.mem_append] at defined
            rcases defined with sumDef | flagDef
            · cases sum' with
              | place => cases sumDef
              | reg sumReg =>
                cases List.mem_singleton.mp sumDef
                have allocated := ((lowerDest_fresh sum).2 sumReg rfl).1
                change reg.id ≠ sumReg.id
                omega
            · cases flag' with
              | place => cases flagDef
              | reg flagReg =>
                cases List.mem_singleton.mp flagDef
                have ordered := (lowerDest_fresh sum).1
                have allocated := ((lowerDest_fresh overflow).2 flagReg rfl).1
                change reg.id ≠ flagReg.id
                omega

open ReferenceSSA ReferenceSSA.Register in
/-- Inversion for the materialized aggregate case preserves the place and
the ordered field bindings in the emitted destructure. -/
theorem lowerMaterializedDestructure_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {ty : EarlyTy} {place : Place EarlyTy ty} {fields}
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .destructure ⟨place, .materialized⟩ fields⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .destructure ⟨place, .materialized⟩ fields⟩ ops [] after ∧ segment.body = ops ++ tail := by
  rw [lowerInsts.eq_10] at lowered
  have keep : (if (sliceLanguage slice).operands.isCopy ty then env
      else env.afterRead (.move ⟨place, .materialized⟩)) = env := by
    split <;> rfl
  simp only [bind, Except.bind, pure, Except.pure] at lowered
  rw [keep] at lowered
  cases bindings : lowerDestructureBindings env fields fresh with
  | error rule => rw [bindings] at lowered; cases lowered
  | ok result =>
    obtain ⟨values, after, next⟩ := result
    rw [bindings] at lowered
    dsimp only at lowered
    split at lowered
    · cases lowered
    · rename_i suffix _
      cases lowered
      exact ⟨_, suffix.body, after, .destructure .materialized (lowerDestructureBindings_renames bindings), rfl⟩

open ReferenceSSA ReferenceSSA.Register in
theorem lowerDestructure_renames {slice : Slice} {memory : EarlyMem slice profile}
    {classes graph plans fn block idx} {env : Env slice} {origin rest ending fresh blockFresh segment}
    {ty : EarlyTy} {place : MemoryPlace EarlyTy ty} {fields}
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .destructure place fields⟩ :: rest) ending fresh blockFresh = .ok segment) :
    ∃ (ops tail : Body slice) (after : Env slice),
      InstRenames (language := sliceLanguage slice) memory fn block idx env
        ⟨origin, .destructure place fields⟩ ops [] after ∧ segment.body = ops ++ tail := by
  obtain ⟨⟨root, path⟩, storage⟩ := place
  cases storage with
  | materialized => exact lowerMaterializedDestructure_renames lowered
  | virtual =>
    rw [lowerInsts.eq_10] at lowered
    have exception : (throw invalidMemoryRule : Except RuleId (SSAAggregate EarlyTy ty)) = .error invalidMemoryRule := rfl
    cases path with
    | cons _ _ =>
      simp only [List.isEmpty_cons, Bool.not_false, ite_true, exception, bind, Except.bind] at lowered
      cases lowered
    | nil =>
      simp only [List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ite_false] at lowered
      cases typed : lookupTyped env root ty with
      | none =>
        simp only [typed, exception, bind, Except.bind] at lowered
        cases lowered
      | some read =>
        cases read with
        | literal lit =>
          simp only [typed, exception, bind, Except.bind] at lowered
          cases lowered
        | value reg =>
          simp only [typed, bind, Except.bind, pure, Except.pure] at lowered
          split at lowered
          · cases lowered
          · rename_i bindingsResult bindings
            obtain ⟨renamed, after, nr⟩ := bindingsResult
            dsimp only at lowered
            split at lowered
            · cases lowered
            · rename_i suffix _
              cases lowered
              exact ⟨_, suffix.body, after, .destructure (.virtual (lookupTyped_sound typed))
                (lowerDestructureBindings_renames bindings), rfl⟩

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

open ReferenceSSA ReferenceSSA.Register in
def ResidualSegmentShape {slice : Slice}
    (classes : AList PlaceId StorageClass) (origin : Origin) (afterReads : Env slice)
    {t : IntTy} (dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t))
    (sum : SSAValue _ ((EarlyLowering slice).intTy t)) (flag : SSAValue _ (EarlyLowering slice).bool)
    (blockFresh : Nat) (segment : LoweredSegment slice) : Prop :=
  let first := sum.id + 2
  let plan := continuationPlan classes afterReads dst sum first
  flag.id = sum.id + 1 ∧
  segment.ending = .branch (.value flag) ⟨⟨blockFresh⟩, []⟩ ⟨⟨blockFresh + 1⟩, plan.arguments⟩ ∧
  (⟨⟨blockFresh⟩, [], [], .trap .overflow origin, []⟩ : EarlySSABlock slice) ∈ segment.extraBlocks ∧
  ∃ next ∈ segment.extraBlocks, next.id = ⟨blockFresh + 1⟩ ∧ next.params = plan.params ∧
    ResidualDestination (language := sliceLanguage slice) origin dst next ⟨first⟩ plan.env

open ReferenceSSA ReferenceSSA.Register in
/-- Inverting a residual segment recovers the load derivations in emission
order and the checked add that immediately follows them. -/
theorem lowerResidual_renames {slice : Slice} {classes graph plans fn block idx}
    {env : Env slice} {origin rest ending fresh blockFresh}
    {t : IntTy} {dst : MemoryPlace EarlyTy ((EarlyLowering slice).intTy t)}
    {l r : MemoryRead EarlyTy (EarlyLowering slice).literal ((EarlyLowering slice).intTy t)}
    {op checks addresses hasResidual segment}
    (classified : classifyResidualAdd (.op dst op (.cons l (.cons r .nil)) checks addresses) =
      .residual t dst l r op checks addresses hasResidual)
    (bounded : env.Below fresh)
    (lowered : lowerInsts classes graph plans fn block idx env
      (⟨origin, .op dst op (.cons l (.cons r .nil)) checks addresses⟩ :: rest)
      ending fresh blockFresh = .ok segment) :
    ∃ (loads : Body slice)
        (lhs rhs : SSARead _ (EarlyLowering slice).literal ((EarlyLowering slice).intTy t))
        (sum : SSAValue _ ((EarlyLowering slice).intTy t))
        (flag : SSAValue _ (EarlyLowering slice).bool),
      ResidualAddOperands (slice := slice) fn block idx env ((env.afterRead l).afterRead r)
        (.op dst op (.cons l (.cons r .nil)) checks addresses) loads t dst lhs rhs ∧
      segment.body = loads ++ [.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)] ∧
      ResidualSegmentShape classes origin ((env.afterRead l).afterRead r) dst sum flag blockFresh segment ∧
      env.AvoidsDefs (loads ++ [.located origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)]) := by
  rw [lowerInsts.eq_3 classes graph plans fn block idx env ending fresh blockFresh origin rest t dst l r op checks addresses hasResidual classified] at lowered
  cases left : lowerRead (.instOperand fn block idx 0) env l fresh with
  | error rule => simp [left, bind, Except.bind] at lowered
  | ok leftResult =>
    obtain ⟨leftLoads, lhs, next⟩ := leftResult
    cases right : lowerRead (.instOperand fn block idx 1) (env.afterRead l) r next with
    | error rule => simp [left, right, bind, Except.bind] at lowered
    | ok rightResult =>
      obtain ⟨rightLoads, rhs, addReg⟩ := rightResult
      simp only [left, right, bind, Except.bind] at lowered
      let sum : SSAValue _ ((EarlyLowering slice).intTy t) := ⟨addReg⟩
      have operands : ResidualAddOperands (slice := slice) fn block idx env ((env.afterRead l).afterRead r)
          (.op dst op (.cons l (.cons r .nil)) checks addresses)
          (leftLoads ++ rightLoads) t dst lhs rhs :=
        ⟨l, r, env.afterRead l, leftLoads, rightLoads, .mk hasResidual,
          lowerRead_renames left, lowerRead_renames right, rfl⟩
      have avoids : env.AvoidsDefs (leftLoads ++ rightLoads ++
          [.located origin (.addWithOverflow t (.reg sum) (.reg ⟨addReg + 1⟩) lhs rhs)]) := by
        refine ((lowerRead_avoidsDefs left bounded).append
          (lowerRead_avoidsDefs right (bounded.mono (lowerRead_mono left)))).append ?_
        intro root ty reg binding emitted member dest defined
        cases List.mem_singleton.mp member
        have old := bounded root ty reg binding
        have leftNext := lowerRead_mono left
        have rightNext := lowerRead_mono right
        simp only [opDefs, destDefs, List.singleton_append, List.mem_cons, List.not_mem_nil, or_false] at defined
        rcases defined with rfl | rfl <;> dsimp [sum] <;> omega
      refine ⟨leftLoads ++ rightLoads, lhs, rhs, sum, ⟨addReg + 1⟩, operands, ?_, ?_, avoids⟩
      all_goals
        cases storage : dst.storage <;> simp only [storage, pure, Except.pure] at lowered
        · split at lowered
          · have exception : (throw invalidMemoryRule : Except RuleId (Body slice)) = .error invalidMemoryRule := rfl
            rw [exception] at lowered
            cases lowered
          · rename_i valid
            have whole : dst.logical.path = [] := by simpa using valid
            split at lowered
            · cases lowered
            · cases lowered
              first
              | rfl
              | exact ⟨rfl, rfl, .head _, _, .tail _ (.head _), rfl, rfl, by
                  simp [ResidualDestination, storage, whole, continuationPlan, Env.set] <;> rfl⟩
        · split at lowered
          · cases lowered
          · cases lowered
            first
            | rfl
            | exact ⟨rfl, rfl, .head _, _, .tail _ (.head _), rfl, rfl, by
                simp [ResidualDestination, storage] <;> rfl⟩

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
