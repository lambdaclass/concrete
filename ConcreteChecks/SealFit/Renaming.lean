import ConcreteChecks.SealFit.Access
import ConcreteChecks.SealFit.CheckpointRefinement
import Concrete.Memory.ReferenceSSAValidation

/-! The instruction cases and witness fields used by the seal-fit fixtures,
adapted from the IR1 spike at `6580b6917`. -/

namespace ConcreteChecks.SealFit

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

abbrev Rho (Ty : Type) (Literal : Ty → Type) := PlaceId → Option (Sigma (SSARead Ty Literal))

def updateRho {Ty : Type} {Literal : Ty → Type} (rho : Rho Ty Literal) (x : PlaceId)
    (value : Option (Sigma (SSARead Ty Literal))) : Rho Ty Literal :=
  fun y => if y = x then value else rho y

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
  | materializedLoad {rho : Rho language.operands.Ty lang.literal} {ty : language.operands.Ty} {mode : ReadMode}
      {p : Place _ ty} {r : SSAValue _ ty} :
      ReadRenames site rho (mode.toMemoryRead ⟨p, .materialized⟩)
        [.synthetic site (.load mode r p)] (.value r) rho

inductive InstRenames (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat) :
    Rho language.operands.Ty lang.literal → LocatedOp (MemoryInst lang) → List (SSAOp lang) →
    List Origin → Rho language.operands.Ty lang.literal → Prop where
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
      DestRenames rho₂ dst dst' rho₃ → DestRenames rho₃ flag flag' rho₄ →
      InstRenames memory fn block idx rho ⟨origin, .addWithOverflow t dst flag lhs rhs⟩
        (leftLoads ++ rightLoads ++ [.located origin (.addWithOverflow t dst' flag' lhs' rhs')]) [] rho₄

  | beginMaterialized {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .materialized →
      InstRenames memory fn block idx rho ⟨origin, .beginLifetime root⟩
        [.located origin (.beginLifetime root)] [] rho
  | endMaterialized {rho : Rho language.operands.Ty lang.literal} {origin : Origin} {root : PlaceId} :
      memory.classAt fn root = some .materialized →
      InstRenames memory fn block idx rho ⟨origin, .endLifetime root⟩
        [.located origin (.endLifetime root)] [] rho
  | closedOp {rho : Rho language.operands.Ty lang.literal} {origin : Origin}
      {opcode : Operator} {ty : language.operands.Ty} {op : lang.operation opcode [] ty}
      {place : Place _ ty} :
      InstRenames memory fn block idx rho ⟨origin, .op ⟨place, .materialized⟩ op .nil [] []⟩
        [.located origin (.op (.place place) op .nil [] [])] [] rho

example (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat)
    (rho : Rho language.operands.Ty lang.literal) (origin : Origin) (t : IntTy)
    (sumRoot flagRoot : PlaceId) (sumReg : SSAValue _ (lang.intTy t)) (flagReg : SSAValue _ lang.bool)
    (lhs rhs : lang.literal (lang.intTy t)) :
    InstRenames memory fn block idx rho
      ⟨origin, .addWithOverflow t ⟨⟨sumRoot, []⟩, .virtual⟩ ⟨⟨flagRoot, []⟩, .virtual⟩
        (.literal lhs) (.literal rhs)⟩
      [.located origin (.addWithOverflow t (.reg sumReg) (.reg flagReg) (.literal lhs) (.literal rhs))] []
      (updateRho (updateRho rho sumRoot (some ⟨_, .value sumReg⟩)) flagRoot (some ⟨_, .value flagReg⟩)) :=
  .addWithOverflow .literal .literal .virtual .virtual

example (memory : Memory lang profile) (fn : FnId) (block : BlockId) (idx : Nat)
    (rho : Rho language.operands.Ty lang.literal) (origin : Origin)
    {aggTy fieldTy : language.operands.Ty} (src : Place _ aggTy) (field : FieldId)
    (root : PlaceId) (dest : SSAValue _ fieldTy) :
    InstRenames memory fn block idx rho
      ⟨origin, .destructure ⟨src, .materialized⟩ [(field, ⟨fieldTy, ⟨⟨root, []⟩, .virtual⟩⟩)]⟩
      [.located origin (.destructure (.materialized src) [(field, ⟨fieldTy, .reg dest⟩)])] []
      (updateRho rho root (some ⟨fieldTy, .value dest⟩)) :=
  .destructure .materialized (.cons .virtual .nil)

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

structure FrameCompat (memory : Memory lang profile) (ssa : SSA lang profile) (fn : FnId) : Prop where
  types : ∀ p, memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.rootType fn p = memory.rootType fn p
  classes : ∀ p, memory.classAt fn p = some .materialized →
    (ssa.regView (language := language)).metaView.classAt fn p = some .materialized
  layouts : ∀ p, (ssa.regView (language := language)).metaView.layoutAt fn p = memory.layoutAt fn p
  mutable : ∀ p, memory.classAt fn p = some .materialized →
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

-- Step 5 has three outcomes. The type pins the accepted result without
-- supplying an implementation of the future fuel-counted checker.
inductive CheckResult where
  | ok
  | reject (rule : RuleId) (site : ValidationSite)
  | outOfBudget (used : Nat)

def CheckMemoryToSSASound
    (check : Memory lang profile → SSA lang profile → Nat → CheckResult)
    (BlockRenames : FnId → MemoryBlock lang → RenamingWitness _ lang.literal → Prop) : Prop :=
  ∀ memory ssa, memory.HandoffWF (language := language) →
    check memory ssa profile.maxSSAWork = .ok →
    Nonempty (ProgramRenaming memory ssa BlockRenames) ∧ ResidualAddsMatch memory ssa ∧
      PreservesOrigins memory.origins ssa.origins

theorem checkMemoryToSSA_sound
    (checker : Memory lang profile → SSA lang profile → Nat → CheckResult)
    (BlockRenames : FnId → MemoryBlock lang → RenamingWitness _ lang.literal → Prop)
    (sound : CheckMemoryToSSASound (language := language) checker BlockRenames)
    {memory : Memory lang profile} {ssa : SSA lang profile}
    (admitted : memory.HandoffWF (language := language))
    (accepted : checker memory ssa profile.maxSSAWork = .ok) :
    Nonempty (ProgramRenaming memory ssa BlockRenames) ∧ ResidualAddsMatch memory ssa ∧
      PreservesOrigins memory.origins ssa.origins :=
  sound memory ssa admitted accepted

local notation "source" => Memory.Execution (language := language)
local notation "target" => SSA.Execution (language := language)

local notation "State" => MemoryRegisters language profile

structure SimulationLifts (memory : Memory lang profile) (ssa : SSA lang profile) where
  related : State → State → Prop
  rank : State → State → Nat
  effects : ∀ p q, related p q → q.effects = p.effects
  initial : related memory.entryState (ssa.regView (language := language)).entryState
  advance : ∀ p q q', (source).finite memory p → related p q →
    (ssa.regView (language := language)).Step q q' →
    (∃ before after, Concrete.Contracts.Steps (fun x y => memory.Step x y ∧ related y q) p before ∧
      memory.Step before after ∧ related after q') ∨ (related p q' ∧ rank p q' < rank p q)
  finish : ∀ p q o, (source).finite memory p → related p q →
    (ssa.regView (language := language)).hostedResult q = some o →
    ∃ p', Concrete.Contracts.Steps (fun x y => memory.Step x y ∧ related y q) p p' ∧
      Memory.hostedResult memory p' = some o ∧ related p' q
  progress : ∀ p q, (source).finite memory p → related p q →
    (∃ o, (ssa.regView (language := language)).hostedResult q = some o) ∨
      ∃ q', (ssa.regView (language := language)).Step q q'

private def ssaRenamingSimulation {memory : Memory lang profile} {ssa : SSA lang profile}
    (lifts : SimulationLifts (language := language) memory ssa) :
    CheckpointSimulation (source) (target) (source).result (target).result memory ssa where
  related := lifts.related
  rank := lifts.rank
  targetInitial := by
    intro q hq
    obtain rfl := SSA.execution_initial_iff.mp hq
    exact ⟨_, Memory.execution_initial_iff.mpr rfl, lifts.initial⟩
  targetAdvance := by
    intro p q q' hp _ hr hs
    rcases lifts.advance p q q' hp hr (SSA.execution_step_iff.mp hs) with h | h
    · obtain ⟨before, after, path, tick, related⟩ := h
      exact .inl ⟨before, after, Concrete.Interfaces.steps_weaken
        (fun _ _ h => ⟨Memory.execution_step_iff.mpr h.1, h.2⟩) path,
        Memory.execution_step_iff.mpr tick, related⟩
    · exact .inr h
  targetFinish := by
    intro p q o hp _ hr result
    have observed := SSA.execution_result_iff.mp result
    obtain ⟨p', path, same, related⟩ := lifts.finish p q o hp hr observed
    exact ⟨p', Concrete.Interfaces.steps_weaken (fun _ _ h => ⟨Memory.execution_step_iff.mpr h.1, h.2⟩) path,
      Memory.execution_result_iff.mpr same, trace_agree (lifts.effects p' q related) (observed.trans same.symm)⟩

-- The port of the spike's final argument takes its local state relation
-- and lift proofs through the register-view boundary.
theorem ssaRenaming_refines (memory : Memory lang profile) (ssa : SSA lang profile)
    (_static : SimStatic (language := language) memory ssa)
    {BlockRenames : FnId → MemoryBlock lang → RenamingWitness _ lang.literal → Prop}
    (_rename : ProgramRenaming memory ssa BlockRenames)
    (localLifts : ProgramSafe (source) memory →
      Nonempty (SimulationLifts (language := language) memory ssa)) :
    BehaviorRefinement (source) (target) (source).result (target).result memory ssa := by
  intro safe
  obtain ⟨lifts⟩ := localLifts safe
  refine (ssaRenamingSimulation lifts).toBehaviorRefinement
    (fun p q _ _ _ _ hr hm hs => traceOfSteps (lifts.effects p q hr) hm hs) ?_ safe
  intro p q hp _ related
  rcases lifts.progress p q hp related with ⟨o, ho⟩ | ⟨q', hstep⟩
  · exact .inl ⟨o, SSA.execution_result_iff.mpr ho⟩
  · exact .inr ⟨q', SSA.execution_step_iff.mpr hstep⟩

end ConcreteChecks.SealFit
