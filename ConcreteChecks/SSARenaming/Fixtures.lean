import Concrete.Memory.SSARenamingResidual
import Concrete.Memory.SSARenamingPlacement
import ConcreteChecks.SSARenaming.FiniteRun
import Concrete.Memory.ReferenceSSAValidation
import ConcreteChecks.StageInterfaces.Memory.EntryReentry

namespace ConcreteChecks.SSARenaming

open Concrete Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.ReferenceSSA Concrete.Memory.SSARenaming
open StageInterfaceControls.EntryReentry (referencePasses profile low L base origin u8)

set_option maxRecDepth 8000
set_option maxHeartbeats 4000000

abbrev edge := (registry referencePasses).buildSSA
abbrev Mem := EarlyMem slice0 profile
abbrev Output := Register.EarlySSA slice0 profile

private abbrev mainFn := base.entry
private def emptyId : DeclId := ⟨mainFn.module, ⟨"Empty"⟩⟩
private abbrev emptyTy : EarlyTy := .nominal emptyId
private abbrev emptyPlace : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .materialized⟩
private abbrev ret42 : MemoryTerm low := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)

def destructureInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩,
     ⟨origin, .op (opcode := .named ⟨"constructEmpty"⟩) (types := []) emptyPlace () .nil [] []⟩,
     ⟨origin, .destructure emptyPlace []⟩,
     ⟨origin, .endLifetime ⟨0⟩⟩]
  { project := base.project, entry := mainFn, signatures := base.signatures
    declarations := [(emptyId, ⟨emptyId.name, false, []⟩)]
    functions := [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨0⟩, #[⟨⟨0⟩, [], body, ret42, []⟩]⟩)]
    layouts := [(mainFn, [(⟨0⟩, .scalar 0 1)])]
    storage := [(mainFn, [(⟨0⟩, .materialized)])] }

private abbrev virtualByte (id : Nat) : MemoryPlace EarlyTy u8 := ⟨⟨⟨id⟩, []⟩, .virtual⟩
private abbrev literalByte (n : UInt8) : MemoryRead EarlyTy low.literal u8 := .literal ⟨[n]⟩

private def checked (dst : MemoryPlace EarlyTy u8) (lhs rhs : MemoryRead EarlyTy low.literal u8) :
    MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
    dst () (.cons lhs (.cons rhs .nil)) [⟨0, .overflow, .residual⟩] []

def residualInput : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩, ⟨origin, checked (virtualByte 0) (literalByte 1) (literalByte 2)⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checked (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩]
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, .ret (some ⟨u8, .copy (virtualByte 1)⟩), []⟩]⟩)]
    layouts := [(mainFn, [])], storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] }

private abbrev bytePlace (id : Nat) : MemoryPlace EarlyTy u8 :=
  ⟨⟨⟨id⟩, []⟩, .materialized⟩

-- Root 0 is dead at the jump, while root 1 has already begun.
def edgeInput : Mem :=
  let args : List (Sigma (MemoryRead EarlyTy low.literal)) :=
    [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]
  let head : MemoryBlock low := ⟨⟨0⟩, [], [⟨origin, .beginLifetime ⟨1⟩⟩],
    .jump ⟨⟨1⟩, args⟩, []⟩
  let tail : MemoryBlock low := ⟨⟨1⟩, [⟨u8, bytePlace 0⟩, ⟨u8, bytePlace 1⟩], [], ret42, []⟩
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨0⟩, #[head, tail]⟩)]
    layouts := [(mainFn, [(⟨0⟩, .scalar 1 1), (⟨1⟩, .scalar 1 1)])]
    storage := [(mainFn, [(⟨0⟩, .materialized), (⟨1⟩, .materialized)])]
    mutableLocals := [(mainFn, [⟨0⟩, ⟨1⟩])] }

private abbrev jump (id : Nat) : Register.EarlySSATerm slice0 := .jump ⟨⟨id⟩, []⟩

private abbrev return42 : Register.EarlySSATerm slice0 := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)

def destructureOutput : Output :=
  let body : List (SSAOp low) :=
    [.located origin (.beginLifetime ⟨0⟩),
     .located origin (.op (opcode := .named ⟨"constructEmpty"⟩) (types := [])
       (.place emptyPlace.logical) () .nil [] []),
     .located origin (.destructure (.materialized emptyPlace.logical) []),
     .located origin (.endLifetime ⟨0⟩)]
  Register.candidate destructureInput [(mainFn, [(⟨0⟩, emptyTy)], ⟨⟨1⟩,
    #[⟨⟨1⟩, [], [], jump 0, []⟩, ⟨⟨0⟩, [], body, return42, []⟩]⟩)]

private abbrev regRead (id : Nat) : Sigma (SSARead EarlyTy low.literal) := ⟨u8, .value ⟨id⟩⟩
private abbrev regParam (id : Nat) : Sigma (SSAValue EarlyTy) := ⟨u8, ⟨id⟩⟩

private def residualGraph : SSAGraph low := ⟨⟨5⟩, #[
  ⟨⟨5⟩, [], [], jump 0, []⟩,
  ⟨⟨0⟩, [], [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
      (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [regRead 0]⟩, [origin]⟩,
  ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨2⟩, [regParam 2], [.located origin (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩)
      (.value ⟨2⟩) (.literal ⟨[3]⟩))],
    .branch (.value ⟨4⟩) ⟨⟨3⟩, []⟩ ⟨⟨4⟩, [regRead 3, regRead 2]⟩, [origin]⟩,
  ⟨⟨3⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨4⟩, [regParam 5, regParam 6], [], .ret (some (regRead 5)), []⟩]⟩

def residualOutput : Output := Register.candidate residualInput [(mainFn, [], residualGraph)]

def edgeOutput : Output :=
  let transfer : SSAOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, .literal ⟨[7]⟩⟩, ⟨u8, .literal ⟨[9]⟩⟩])
  Register.candidate edgeInput [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)], ⟨⟨3⟩, #[
    ⟨⟨3⟩, [], [], jump 0, []⟩,
    ⟨⟨0⟩, [], [.located origin (.beginLifetime ⟨1⟩)], jump 2, []⟩,
    ⟨⟨2⟩, [], [transfer], jump 1, []⟩,
    ⟨⟨1⟩, [], [], return42, []⟩]⟩)]

private theorem registered {m : Mem} {s : Output} (run : edge.run m = .ok s) :
    s.WF (language := L) := buildSSA_wf run

theorem destructureBuilt :
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput := by
  refine ⟨?_, registered (m := destructureInput) ?_⟩ <;> with_unfolding_all rfl

theorem residualBuilt :
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput := by
  refine ⟨?_, registered (m := residualInput) ?_⟩ <;> with_unfolding_all rfl

theorem edgeBuilt :
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput := by
  refine ⟨?_, registered (m := edgeInput) ?_⟩ <;> with_unfolding_all rfl

private theorem sameOrigins {xs ys : List Origin} (origin : Origin)
    (hx : xs.eraseDups = [origin]) (hy : ys.eraseDups = [origin]) : PreservesOrigins xs ys := by
  unfold PreservesOrigins
  constructor
  · intro o hm
    have h : o ∈ ys.eraseDups := List.mem_eraseDups.mpr hm
    rw [hy, ← hx] at h
    exact List.mem_eraseDups.mp h
  · intro o hm
    have h : o ∈ xs.eraseDups := List.mem_eraseDups.mpr hm
    rw [hx, ← hy] at h
    exact List.mem_eraseDups.mp h

theorem destructureOrigins : PreservesOrigins destructureInput.origins destructureOutput.origins :=
  sameOrigins origin (by decide +kernel) (by decide +kernel)

theorem residualOrigins : PreservesOrigins residualInput.origins residualOutput.origins :=
  sameOrigins origin (by decide +kernel) (by decide +kernel)

theorem edgeOrigins : PreservesOrigins edgeInput.origins edgeOutput.origins :=
  sameOrigins origin (by decide +kernel) (by decide +kernel)


private abbrev atInst (block idx : Nat) : Occurrence := ⟨mainFn, ⟨block⟩, .instruction idx⟩

private def residualPairs : List (Occurrence × Occurrence) :=
  [(atInst 0 1, atInst 0 0), (atInst 0 3, atInst 2 0)]

private abbrev emptyRho : Rho EarlyTy low.literal := fun _ => none

private abbrev continuationRho : Rho EarlyTy low.literal :=
  updateRho emptyRho ⟨0⟩ (some (regRead 2))

private abbrev firstNext : SSABlock low := residualGraph.blocks[3]
private abbrev secondNext : SSABlock low := residualGraph.blocks[5]
private abbrev firstEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨2⟩, [regRead 0]⟩
private abbrev secondEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨4⟩, [regRead 3, regRead 2]⟩

private theorem firstRenames :
    ResidualAddRenames (language := L) residualInput residualOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
      ⟨origin, checked (virtualByte 0) (literalByte 1) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ := by
  refine ⟨⟨_, _, _, 1, .head _, .head _, rfl, rfl, rfl⟩,
    ⟨_, _, _, [], [], .mk ⟨_, .head _, rfl, rfl⟩, .literal, .literal, rfl⟩, rfl, ?_⟩
  refine ⟨[], residualGraph, residualGraph.blocks[1], 0, rfl, .head _, rfl,
    .tail _ (.head _), rfl, rfl, rfl, rfl, ?_⟩
  exact ⟨by decide, rfl, ⟨⟨1⟩, []⟩, residualGraph.blocks[2], rfl, rfl,
    .tail _ (.tail _ (.head _)), rfl, rfl, rfl, rfl,
    .tail _ (.tail _ (.tail _ (.head _))), rfl, by decide, rfl, 0, rfl, rfl⟩

private theorem secondRenames :
    ResidualAddRenames (language := L) residualInput residualOutput mainFn ⟨0⟩ 3
      continuationRho continuationRho
      ⟨origin, checked (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩ [] .u8 (virtualByte 1)
      ⟨3⟩ ⟨4⟩ (.value ⟨2⟩) (.literal ⟨[3]⟩) (atInst 2 0) secondEdge secondNext ⟨5⟩ := by
  refine ⟨⟨_, _, _, 3, .head _, .head _, rfl, rfl, rfl⟩,
    ⟨_, _, _, [], [], .mk ⟨_, .head _, rfl, rfl⟩, .virtualCopy rfl, .literal, rfl⟩, rfl, ?_⟩
  refine ⟨[], residualGraph, residualGraph.blocks[3], 0, rfl, .head _, rfl,
    .tail _ (.tail _ (.tail _ (.head _))), rfl, rfl, rfl, rfl, ?_⟩
  exact ⟨by decide, rfl, ⟨⟨3⟩, []⟩, residualGraph.blocks[4], rfl, rfl,
    .tail _ (.tail _ (.tail _ (.tail _ (.head _)))), rfl, rfl, rfl, rfl,
    .tail _ (.tail _ (.tail _ (.tail _ (.tail _ (.head _))))), rfl, by decide, rfl, 0, rfl, rfl⟩

private theorem firstGuard : CheckedAddPair residualInput residualOutput (atInst 0 1) (atInst 0 0) :=
  firstRenames.checkedAddPair

private theorem secondGuard : CheckedAddPair residualInput residualOutput (atInst 0 3) (atInst 2 0) :=
  secondRenames.checkedAddPair

-- Index the exact stored positions before computing the closed fixture inventories.
private def instructionTable {I P T : Type}
    (functions : AList FnId (LocalTypes EarlyTy × CFG P I T)) : List (Occurrence × I) :=
  functions.flatMap fun (fn, _, graph) =>
    graph.blocks.toList.flatMap fun block =>
      block.body.zipIdx.map fun (op, idx) => (⟨fn, block.id, .instruction idx⟩, op)

private theorem instructionTable_mem {I P T : Type}
    {functions : AList FnId (LocalTypes EarlyTy × CFG P I T)} {occ : Occurrence} {op : I}
    (found : ∃ locals graph block idx,
      (occ.fn, locals, graph) ∈ functions ∧ block ∈ graph.blocks.toList ∧
      block.id = occ.block ∧ occ.slot = .instruction idx ∧ block.body[idx]? = some op) :
    (occ, op) ∈ instructionTable functions := by
  obtain ⟨locals, graph, block, idx, hf, hb, hid, hs, hi⟩ := found
  apply List.mem_flatMap.mpr
  refine ⟨(occ.fn, locals, graph), hf, List.mem_flatMap.mpr ⟨block, hb, List.mem_map.mpr ?_⟩⟩
  refine ⟨(op, idx), ?_, ?_⟩
  · exact List.mem_zipIdx_iff_getElem?.mpr hi
  · cases occ
    simp_all

private theorem residualSourceInventory (occ : Occurrence) (op : LocatedOp (MemoryInst low))
    (found : residualInput.InstructionAt occ op) (residual : op.instruction.HasResidualAdd) :
    occ = atInst 0 1 ∨ occ = atInst 0 3 := by
  have h := instructionTable_mem found
  change (occ, op) ∈
    [(atInst 0 0, ⟨origin, .beginLifetime ⟨0⟩⟩),
     (atInst 0 1, ⟨origin, checked (virtualByte 0) (literalByte 1) (literalByte 2)⟩),
     (atInst 0 2, ⟨origin, .beginLifetime ⟨1⟩⟩),
     (atInst 0 3, ⟨origin, checked (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩)] at h
  simp only [List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] at h
  rcases h with ⟨_, rfl⟩ | ⟨eq, _⟩ | ⟨_, rfl⟩ | ⟨eq, _⟩
  · exact residual.elim
  · exact .inl eq
  · exact residual.elim
  · exact .inr eq

private abbrev firstOp : SSAOp low :=
  .located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩) (.literal ⟨[1]⟩) (.literal ⟨[2]⟩))
private abbrev secondOp : SSAOp low :=
  .located origin (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩) (.value ⟨2⟩) (.literal ⟨[3]⟩))

private theorem residualTargetInventory {occ : Occurrence} {op : SSAOp low}
    (found : residualOutput.InstructionAt occ op) :
    (occ = atInst 0 0 ∧ op = firstOp) ∨ (occ = atInst 2 0 ∧ op = secondOp) := by
  have h := instructionTable_mem found
  change (occ, op) ∈ [(atInst 0 0, firstOp), (atInst 2 0, secondOp)] at h
  simpa only [List.mem_cons, List.not_mem_nil, or_false, Prod.mk.injEq] using h

theorem residualAdds : ResidualAddsMatch residualInput residualOutput := by
  refine ⟨residualPairs, by decide, by decide, ?_, ?_, ?_, ?_⟩
  · intro pair member
    rcases List.mem_cons.mp member with rfl | member
    · exact .inl firstGuard
    · cases List.mem_singleton.mp member
      exact .inl secondGuard
  · intro occ op found res
    rcases residualSourceInventory occ op found res with rfl | rfl
    · exact ⟨_, .head _, firstGuard⟩
    · exact ⟨_, .tail _ (.head _), secondGuard⟩
  · intro occ orig t dst flag lhs rhs found
    rcases residualTargetInventory found with ⟨rfl, _⟩ | ⟨rfl, _⟩
    · exact ⟨_, .head _, firstGuard⟩
    · exact ⟨_, .tail _ (.head _), secondGuard⟩
  · intro occ orig inst ty found plain
    rcases residualTargetInventory found with ⟨_, op⟩ | ⟨_, op⟩ <;>
      have eq := (RegOp.located.inj op).2 <;> subst inst <;> exact plain.elim


private def NoTargetAdd : SSAOp low → Prop
  | .located _ (.addWithOverflow ..) => False
  | .located _ inst => ∀ ty, ¬ inst.IsPlainAddAt ty
  | .synthetic .. => True

private theorem emptyAdds {m : Mem} {s : Output}
    (noSource : ∀ entry ∈ instructionTable m.functions, ¬ entry.2.instruction.HasResidualAdd)
    (noTarget : ∀ entry ∈ instructionTable s.functions, NoTargetAdd entry.2) :
    ResidualAddsMatch m s := by
  refine ⟨[], .nil, .nil, ?_, ?_, ?_, ?_⟩
  · intro _ h
    cases h
  · intro occ op h hr
    exact (noSource (occ, op) (instructionTable_mem h) hr).elim
  · intro occ o t dst flag lhs rhs h
    exact (noTarget (occ, .located o (.addWithOverflow t dst flag lhs rhs)) (instructionTable_mem h)).elim
  · intro occ o inst ty h plain
    have hn := noTarget (occ, .located o inst) (instructionTable_mem h)
    cases inst <;> first | exact hn.elim | exact (hn ty plain).elim

theorem destructureAdds : ResidualAddsMatch destructureInput destructureOutput := by
  apply emptyAdds
  · intro entry member
    change entry ∈ [_, _, _, _] at member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl | rfl | rfl <;> exact id
  · intro entry member
    change entry ∈ [_, _, _, _] at member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl | rfl | rfl
    · exact fun _ h => h
    · exact fun _ h => Operator.noConfusion h.1
    · exact fun _ h => h
    · exact fun _ h => h

theorem edgeAdds : ResidualAddsMatch edgeInput edgeOutput := by
  apply emptyAdds
  · intro entry member
    change entry ∈ [_] at member
    cases List.mem_singleton.mp member
    exact id
  · intro entry member
    change entry ∈ [_, _] at member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact fun _ h => h
    · trivial


private def identityWitness : RenamingWitness EarlyTy low.literal :=
  ⟨some, fun _ => emptyRho⟩

private abbrev targetBlock (s : Output) (fn : FnId) (id : BlockId) : Option (SSABlock low) := do
  let (_, cfg) ← AList.lookup s.functions fn
  cfg.blocks.find? (·.id == id)

-- The reference prologue is distinct from the image of the source entry.
-- The block derivations use both the stored graph and the decoded view.
private structure BlockImage (ssa : Output) (fn : FnId) (m : MemoryBlock low)
    (w : RenamingWitness EarlyTy low.literal) (s : SSABlock low) : Prop where
  mapped : w.blockMap m.id = some s.id
  stored : targetBlock ssa fn s.id = some s
  decoded : (ssa.regView (language := L)).bodyAt fn s.id =
    some (s.body.map (decodeRegOp (SSA.baseOf (language := L) ssa fn)))

private structure EntryImage (ssa : Output) (fn : FnId) (body : BlockId) : Prop where
  prologue : ∃ graph locals entry,
    AList.lookup ssa.functions fn = some (locals, graph) ∧
    targetBlock ssa fn graph.entry = some entry ∧
    entry.id = graph.entry ∧ entry.id ≠ body ∧
    entry.ending = jump body.id

private def oneFunctionWitness {m : Mem} {s : Output}
    {body : FnId → MemoryBlock low → RenamingWitness EarlyTy low.literal → Prop}
    {ml sl : LocalTypes EarlyTy} {mg : MemoryGraph low} {sg : SSAGraph low}
    (sourceTable : m.functions = [(mainFn, ml, mg)])
    (targetTable : s.functions = [(mainFn, sl, sg)])
    (header : s.project = m.project ∧ s.entry = m.entry ∧ s.layouts = m.layouts ∧
      s.signatures = m.signatures ∧ s.declarations = m.declarations)
    (compat : FrameCompat (language := L) m s mainFn)
    (blocks : ∀ b ∈ mg.blocks.toList, body mainFn b identityWitness) :
    ProgramRenaming (language := L) m s body := by
  refine ⟨fun _ => identityWitness, header, ?_, ?_, ?_⟩
  · intro fn found
    by_cases h : mainFn = fn
    · exact h ▸ compat
    · have noneFound : m.graphAt (language := L) fn = none := by
        unfold Interfaces.Memory.graphAt
        rw [sourceTable]
        simp [AList.lookup, h]
      have impossible : false = true := (congrArg Option.isSome noneFound).symm.trans found
      cases impossible
  · intro fn
    unfold Interfaces.Memory.graphAt
    rw [sourceTable, targetTable]
    by_cases h : mainFn = fn <;> simp [AList.lookup, h, Option.map, Option.isSome]
  · intro fn g found b member
    unfold Interfaces.Memory.graphAt at found
    rw [sourceTable] at found
    by_cases h : mainFn = fn
    · subst fn
      simp only [AList.lookup, ↓reduceIte] at found
      change some mg = some g at found
      cases Option.some.inj found
      exact blocks b member
    · simp [AList.lookup, h] at found

private theorem destructureFrame : FrameCompat (language := L) destructureInput destructureOutput mainFn :=
  ⟨fun _ _ => rfl, fun _ h => h, fun _ => rfl, fun _ _ => rfl⟩

private theorem edgeFrame : FrameCompat (language := L) edgeInput edgeOutput mainFn :=
  ⟨fun _ _ => rfl, fun _ h => h, fun _ => rfl, fun _ _ => rfl⟩

private theorem residualFrame : FrameCompat (language := L) residualInput residualOutput mainFn := by
  have noMaterialized : ∀ p, residualInput.classAt mainFn p ≠ some .materialized := by
    intro p hc
    change (if (⟨0⟩ : PlaceId) = p then some StorageClass.virtual else
      if (⟨1⟩ : PlaceId) = p then some StorageClass.virtual else none) = some StorageClass.materialized at hc
    split at hc
    · cases hc
    · split at hc <;> cases hc
  exact ⟨fun p h => (noMaterialized p h).elim, fun p h => (noMaterialized p h).elim,
    fun _ => rfl, fun p h => (noMaterialized p h).elim⟩

private def DestructureBody (fn : FnId) (m : MemoryBlock low)
    (w : RenamingWitness EarlyTy low.literal) : Prop :=
  ∃ s, BlockImage destructureOutput fn m w s ∧ EntryImage destructureOutput fn m.id ∧
    InstsRename (language := L) destructureInput fn m.id 0
      (w.entryRho m.id) m.body s.body s.boundaryOrigins (w.entryRho m.id) ∧
    lowerSSATerm (SSA.baseOf (language := L) destructureOutput fn) s.ending = m.ending

def destructureWitness : ProgramRenaming (language := L) destructureInput destructureOutput DestructureBody := by
  apply oneFunctionWitness rfl rfl ⟨rfl, rfl, rfl, rfl, rfl⟩ destructureFrame
  intro b member
  change b ∈ [_] at member
  cases List.mem_singleton.mp member
  let g := (destructureOutput.functions[0]'(by decide +kernel)).2.2
  with_unfolding_all
    exact ⟨g.blocks[1], ⟨rfl, rfl, rfl⟩, ⟨_, _, g.blocks[0], rfl, rfl, rfl, by decide, rfl⟩,
      .cons (.beginMaterialized rfl) (.cons .closedOp
        (.cons (.destructure .materialized .nil) (.cons (.endMaterialized rfl) .nil))), rfl⟩

private def ResidualBody (fn : FnId) (m : MemoryBlock low)
    (w : RenamingWitness EarlyTy low.literal) : Prop :=
  ∃ first,
    BlockImage residualOutput fn m w first ∧ EntryImage residualOutput fn m.id ∧
    first.body = [firstOp] ∧
    ResidualAddRenames (language := L) residualInput residualOutput fn m.id 1
      (w.entryRho m.id) (w.entryRho m.id)
      ⟨origin, checked (virtualByte 0) (literalByte 1) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ ∧
    ResidualAddRenames (language := L) residualInput residualOutput fn m.id 3
      continuationRho continuationRho
      ⟨origin, checked (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩ [] .u8 (virtualByte 1)
      ⟨3⟩ ⟨4⟩ (.value ⟨2⟩) (.literal ⟨[3]⟩) (atInst 2 0) secondEdge secondNext ⟨5⟩

def residualWitness : ProgramRenaming (language := L) residualInput residualOutput ResidualBody := by
  apply oneFunctionWitness rfl rfl ⟨rfl, rfl, rfl, rfl, rfl⟩ residualFrame
  intro b member
  change b ∈ [_] at member
  cases List.mem_singleton.mp member
  with_unfolding_all
    exact ⟨residualGraph.blocks[1], ⟨rfl, rfl, rfl⟩,
      ⟨_, _, _, rfl, rfl, rfl, by decide, rfl⟩, rfl, firstRenames, secondRenames⟩

/-- Same origin and width do not let the first addition use the second guard. -/
theorem wrongGuardRefused :
    ¬ ResidualAddRenames (language := L) residualInput residualOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
      ⟨origin, checked (virtualByte 0) (literalByte 1) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) (atInst 2 0) secondEdge secondNext ⟨5⟩ := by
  intro rename
  obtain ⟨locals, graph, block, idx, found, _, lookup, _, _, slot, _, inst, _⟩ := rename.guard.stored
  have pair : ([], residualGraph) = (locals, graph) := Option.some.inj found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj pair
  have selected : firstNext = block := Option.some.inj lookup
  subst block
  have index : 0 = idx := OccurrenceSlot.instruction.inj slot
  subst idx
  cases inst

/-- Changing only the field identifier invalidates the destructure witness. -/
theorem wrongFieldRefused (before after : Rho EarlyTy low.literal)
    (field wrong : FieldId) (different : field ≠ wrong) :
    ¬ InstRenames (language := L) destructureInput mainFn ⟨0⟩ 2 before
      ⟨origin, .destructure emptyPlace [(field, ⟨u8, bytePlace 1⟩)]⟩
      [.located origin (.destructure (.materialized emptyPlace.logical)
        [(wrong, ⟨u8, .place (bytePlace 1).logical⟩)])] [] after := by
  intro renames
  cases renames with
  | destructure _ bindings =>
    exact different (congrArg (fun xs => (xs.map Prod.fst).head?) bindings.fields |> Option.some.inj)

private def EdgeBody (fn : FnId) (m : MemoryBlock low) (w : RenamingWitness EarlyTy low.literal) : Prop :=
  ∃ s, BlockImage edgeOutput fn m w s ∧
  match m.ending with
  | .jump e =>
    EntryImage edgeOutput fn m.id ∧
    ∃ middle dests args,
      s.ending = jump middle.id.id ∧
      targetBlock edgeOutput fn middle.id = some middle ∧
      middle.params = [] ∧ middle.ending = jump e.target.id ∧
      middle.body = [.synthetic (.jumpEdge fn m.id e.target) (.transfer dests args)] ∧
      (edgeOutput.regView (language := L)).bodyAt fn middle.id =
        some [.synthetic (.jumpEdge fn m.id e.target) (.transfer dests e.arguments)] ∧
      ∃ dest, targetBlock edgeOutput fn e.target = some dest ∧ dest.params = []
  | .ret _ => lowerSSATerm (SSA.baseOf (language := L) edgeOutput fn) s.ending = m.ending
  | _ => False

def edgeWitness : ProgramRenaming (language := L) edgeInput edgeOutput EdgeBody := by
  apply oneFunctionWitness rfl rfl ⟨rfl, rfl, rfl, rfl, rfl⟩ edgeFrame
  intro b member
  change b ∈ [_, _] at member
  rcases List.mem_cons.mp member with rfl | member
  · let g := (edgeOutput.functions[0]'(by decide +kernel)).2.2
    with_unfolding_all
      exact ⟨g.blocks[1], ⟨rfl, rfl, rfl⟩, ⟨_, _, g.blocks[0], rfl, rfl, rfl, by decide, rfl⟩,
        g.blocks[2], [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩],
        [⟨u8, .literal ⟨[7]⟩⟩, ⟨u8, .literal ⟨[9]⟩⟩],
        rfl, rfl, rfl, rfl, rfl, rfl, g.blocks[3], rfl, rfl⟩
  · cases List.mem_singleton.mp member
    let g := (edgeOutput.functions[0]'(by decide +kernel)).2.2
    with_unfolding_all exact ⟨g.blocks[3], ⟨rfl, rfl, rfl⟩, rfl⟩


private theorem structuralSuccess {m : Mem} {s : Output}
    {body : FnId → MemoryBlock low → RenamingWitness EarlyTy low.literal → Prop}
    (w : ProgramRenaming m s body) (origins : PreservesOrigins m.origins s.origins)
    (adds : ResidualAddsMatch m s) (post : Prop) (h : post) : BuildsSSAWith m s post :=
  ⟨w.header.1, w.header.2.1, w.header.2.2.1, w.header.2.2.2, origins, adds, h⟩

abbrev Refinement (m : Mem) (s : Output) :=
  BehaviorRefinement (Interfaces.Memory.Execution (language := L)) (SSA.Execution (language := L))
    (Interfaces.Memory.Execution (language := L)).result (SSA.Execution (language := L)).result m s

private theorem destructureAdmitted : edge.inputInvariant destructureInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

private theorem residualAdmitted : edge.inputInvariant residualInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

private theorem edgeAdmitted : edge.inputInvariant edgeInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem destructureStructure : BuildsSSAWith destructureInput destructureOutput True :=
  structuralSuccess destructureWitness destructureOrigins destructureAdds True trivial

theorem residualStructure : BuildsSSAWith residualInput residualOutput True :=
  structuralSuccess residualWitness residualOrigins residualAdds True trivial

theorem edgeStructure : BuildsSSAWith edgeInput edgeOutput True :=
  structuralSuccess edgeWitness edgeOrigins edgeAdds True trivial

private abbrev EdgeState := MemoryRegisters L profile
private abbrev edgeView := edgeOutput.regView (language := L)

private def reserveByte (s : EdgeState) (root : PlaceId) (base : Nat) : EdgeState :=
  let ptr : ConcreteSpec.Core.Mem.Ptr := ⟨⟨0⟩, base, some ⟨s.bytes.next⟩⟩
  {s with live := root :: s.live, materialized := (root, ⟨ptr, 1, 1⟩) :: s.materialized
          bytes := ⟨(⟨s.bytes.next⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ base 1 1) :: s.bytes.blocks,
            s.bytes.next + 1⟩}

private def headState : EdgeState := {edgeView.entryState with block := ⟨0⟩}
private def liveByte : EdgeState := reserveByte headState ⟨1⟩ 1
private def transferState : EdgeState := {liveByte with block := ⟨2⟩}
private def bothLive : EdgeState := reserveByte transferState ⟨0⟩ 2
private def seven : EarlyValue := .scalar (.int .u8 7)
private def nine : EarlyValue := .scalar (.int .u8 9)
private def firstWrite : EdgeState := (edgeView.metaView.writeValue bothLive (bytePlace 0) seven).getD bothLive
private def secondWrite : EdgeState := (edgeView.metaView.writeValue firstWrite (bytePlace 1) nine).getD firstWrite

theorem edgeDeadThenLive :
    Concrete.Contracts.Steps (edgeView.Step (language := L)) edgeView.entryState transferState ∧
    (⟨0⟩ : PlaceId) ∉ transferState.live ∧ (⟨1⟩ : PlaceId) ∈ transferState.live ∧
    edgeView.Step (language := L) transferState secondWrite.advance ∧
    secondWrite.initialized = [⟨1⟩, ⟨0⟩] := by
  have startsFirst : edgeView.metaView.Begins headState ⟨1⟩ liveByte := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 1, ⟨0⟩, _, rfl, rfl⟩⟩⟩
  have startsSecond : edgeView.metaView.Begins transferState ⟨0⟩ bothLive := by
    with_unfolding_all exact
      ⟨by decide, .inr ⟨rfl, _, rfl, .inr ⟨by decide, ⟨0⟩, 2, ⟨1⟩, _, rfl, rfl⟩⟩⟩
  have writesFirst : edgeView.metaView.Writes bothLive (bytePlace 0) seven firstWrite := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 7 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes member
      cases List.mem_singleton.mp member
      exact ⟨by decide, by decide, rfl⟩
  have writesSecond : edgeView.metaView.Writes firstWrite (bytePlace 1) nine secondWrite := by
    with_unfolding_all
      refine ⟨⟨rfl, nofun⟩, fun _ => ⟨_, rfl, nofun, nofun⟩, rfl, rfl,
        fun _ => .inr ⟨_, [(0, [.init 9 none])], rfl, rfl, fun _ => ⟨0, _, .head _, by decide⟩, ?_⟩⟩
      intro off bytes member
      cases List.mem_singleton.mp member
      exact ⟨by decide, by decide, rfl⟩
  refine ⟨.cons (b := headState) ?_ (.cons (b := liveByte.advance) ?_ (.cons ?_ (.nil _))),
    by decide +kernel, by decide +kernel, ?_, by with_unfolding_all rfl⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, _, startsFirst, rfl⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, rfl, _, _, _, rfl, rfl, rfl, .nil _⟩
  · with_unfolding_all exact ⟨_, _, rfl, rfl, _, _, _, rfl, rfl,
      .cons startsSecond writesFirst (.cons rfl writesSecond (.nil _)), rfl⟩

section Execution

open Concrete.Contracts (Steps)

private abbrev State := MemoryRegisters L profile
private abbrev memSem := Memory.Execution (language := L) (lang := low) (profile := profile)
private abbrev ssaSem := SSA.Execution (language := L) (lang := low) (profile := profile)

private def fixturePoint (q : State) (block index : Nat) : State :=
  {q with block := ⟨block⟩, instruction := index}

private theorem closedTick {s : Output} {q next : State}
    (running : q.resourceExhausted = false) (nextRunning : next.resourceExhausted = false)
    (outcome : ∀ n mode, (s.regView (language := L)).StepOutcome q n mode ↔
      mode = false ∧ n = next) :
    ssaSem.step s q next ∧ (∀ n, ssaSem.step s q n → n = next) := by
  constructor
  · apply SSA.execution_step_iff.mpr
    simp only [RegView.Step, running, nextRunning, Bool.false_eq_true, ite_false]
    exact (outcome next false).mpr ⟨rfl, rfl⟩
  · intro n hn
    have step := SSA.execution_step_iff.mp hn
    unfold RegView.Step at step
    rw [running] at step
    simp only [Bool.false_eq_true, ite_false] at step
    split at step
    · obtain ⟨_, intermediate, mode⟩ := step
      cases ((outcome intermediate true).mp mode).1
    · exact ((outcome n false).mp step).2

private theorem emptyJump {m : Mem} {q n : State} {b : BlockId}
    {target : MemoryBlock low} {mode : Bool}
    (found : m.blockAt (language := L) {q with block := b} = some target)
    (params : target.params = []) :
    m.ControlStep q n (.jump ⟨b, []⟩) mode ↔
      mode = false ∧ n = {q with block := b, instruction := 0} := by
  constructor
  · rintro ⟨values, read, block, hread, hblock, _, writes⟩
    change some ([], q) = some (values, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    cases Option.some.inj (hblock.symm.trans found)
    rw [params] at writes
    have h := Memory.ParamOutcome.empty writes
    exact ⟨h.2, h.1⟩
  · rintro ⟨rfl, rfl⟩
    refine ⟨[], q, target, rfl, found, ?_, ?_⟩
    · rw [params]
      rfl
    · rw [params]
      exact .nil _

private theorem sourcePath {m : Mem} {last : State} {o : Concrete.Contracts.Observation}
    (path : Steps (memSem.step m) (m.entryState (language := L)) last)
    (result : m.hostedResult last = some o) :
    memSem.finite m last ∧ memSem.result m last o :=
  ⟨⟨_, Memory.execution_initial_iff.mpr rfl, path⟩, Memory.execution_result_iff.mpr result⟩

private theorem closedFixture {m : Mem} {s : Output} {p q : State}
    {o : Concrete.Contracts.Observation}
    (source : Steps (memSem.step m) (m.entryState (language := L)) p)
    (sourceResult : m.hostedResult p = some o)
    (target : ClosedRun ssaSem s (s.regView (language := L)).entryState q o)
    (targetResult : (s.regView (language := L)).hostedResult q = some o)
    (effects : q.effects = p.effects) : Refinement m s :=
  target.refines (fun _ => SSA.execution_initial_iff.mp) (sourcePath source sourceResult)
    (fun _ _ a b => Option.some.inj
      ((SSA.execution_result_iff.mp a).symm.trans (SSA.execution_result_iff.mp b)))
    (trace_agree effects (targetResult.trans sourceResult.symm))

private abbrev returned (n : UInt8) : Concrete.Contracts.Observation := .returned n ByteArray.empty

private abbrev dView := destructureOutput.regView (language := L)
private def dHead : State := fixturePoint dView.entryState 0 0
private def dOpen : State := {dHead with live := [⟨0⟩], instruction := 1}
private def dValue : EarlyValue := .other emptyId
private def dStored : State := {dOpen with zeroValues := [(⟨0⟩, dValue)], initialized := [⟨0⟩]}
private def dBuilt : State := dStored.advance
private def dMoved : State := {dBuilt with zeroValues := [], initialized := []}
private def dSplit : State := dMoved.advance
private def dEnd : State := {dSplit with live := [], instruction := 4}

private theorem dPrologue : ∀ n mode, dView.StepOutcome dView.entryState n mode ↔ mode = false ∧ n = dHead := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
  have pc : dView.entryState.instruction = ([] : List (MemoryViewOp low)).length := by with_unfolding_all rfl
  with_unfolding_all
    exact (and_iff_right pc).trans (emptyJump (m := dView.metaView) (q := dView.entryState) rfl rfl)

private theorem dBegins {n : State} :
    dView.metaView.Begins dHead ⟨0⟩ n ↔ n = {dHead with live := [⟨0⟩]} := by
  constructor
  · rintro ⟨_, ⟨bad, _⟩ | ⟨_, layout, found, alloc⟩⟩
    · cases bad
    have known : (.scalar 0 1 : Layout) = layout := Option.some.inj found
    subst layout
    rcases alloc with ⟨_, eq⟩ | ⟨positive, _⟩
    · exact eq
    · exact (Nat.not_lt_zero _ positive).elim
  · rintro rfl
    exact ⟨by decide, .inr ⟨rfl, .scalar 0 1, rfl, .inl ⟨rfl, rfl⟩⟩⟩

private theorem dStart : ∀ n mode, dView.StepOutcome dHead n mode ↔ mode = false ∧ n = dOpen := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dHead) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dHead n false true (.beginLifetime ⟨0⟩) mode ↔ _
  cases mode
  · change (∃ s, dView.metaView.Begins dHead ⟨0⟩ s ∧ n = s.advance) ↔ _
    simp only [dBegins, exists_eq_left, true_and]
    rfl
  · constructor
    · intro h
      exact (h.unavailable ⟨_, dBegins.mpr rfl⟩).elim
    · intro h
      cases h.1

private theorem dWrite : dView.metaView.Writes dOpen emptyPlace dValue dStored := by
  refine ⟨⟨rfl, nofun⟩, ?_, rfl, rfl, fun _ => .inl rfl⟩
  exact fun _ => ⟨.scalar 0 1, rfl, fun _ => rfl, fun _ => rfl⟩

private theorem dWriteOutcome (n : State) (mode : Bool) :
    dView.metaView.ParamOutcome [⟨emptyTy, emptyPlace⟩] [dValue] dOpen n mode ↔
      mode = false ∧ n = dStored := by
  cases mode
  · constructor
    · intro h
      change dView.metaView.WriteParams [_] [_] _ _ false at h
      cases h with
      | cons start write rest =>
        change _ = dOpen at start
        subst_vars
        have eq := Option.some.inj (write.2.2.1.symm.trans dWrite.2.2.1)
        cases eq
        cases rest
        exact ⟨rfl, rfl⟩
    · rintro ⟨_, rfl⟩
      exact .cons rfl dWrite (.nil _)
  · constructor
    · intro h
      exact (h.2.2 trivial).elim
    · intro h
      cases h.1

private theorem dConstruct : ∀ n mode, dView.StepOutcome dOpen n mode ↔ mode = false ∧ n = dBuilt := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dOpen) (n := n) (mode := mode) rfl rfl).trans ?_
  let inst : MemoryInst low := .op (opcode := .named ⟨"constructEmpty"⟩)
    (types := []) emptyPlace () .nil [] []
  change dView.metaView.InstructionStepWith dOpen n false true inst mode ↔ _
  constructor
  · rintro ⟨values, read, addresses, result, effects, changed, stored,
      hread, _, haddr, hop, _, hwrite, rfl⟩
    change some ([], dOpen) = some (values, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    change some [] = some addresses at haddr
    cases Option.some.inj haddr
    obtain ⟨_, evaluated, rfl, rfl⟩ := hop
    have eq : dValue = result := by
      change Res.ok dValue = Res.ok result at evaluated
      injection evaluated
    subst result
    have ⟨hm, hs⟩ := (dWriteOutcome stored mode).mp hwrite
    subst stored
    exact ⟨hm, rfl⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨[], dOpen, [], dValue, [], Memory.operationStore dOpen false, dStored,
      rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, (dWriteOutcome _ _).mpr ⟨rfl, rfl⟩, rfl⟩

private theorem dDestructure : ∀ n mode, dView.StepOutcome dBuilt n mode ↔ mode = false ∧ n = dSplit := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dBuilt) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dBuilt n false true (.destructure emptyPlace []) mode ↔ _
  constructor
  · rintro ⟨value, read, fields, stored, hread, _, hfields, hwrite, rfl⟩
    change some (dValue, dMoved) = some (value, read) at hread
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj hread)
    change some [] = some fields at hfields
    cases Option.some.inj hfields
    have h := Memory.ParamOutcome.empty hwrite
    exact ⟨h.2, congrArg MemoryRegisters.advance h.1⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨dValue, dMoved, [], dMoved, rfl, ⟨.nil, [], rfl, nofun, nofun⟩, rfl, .nil _, rfl⟩

private theorem dFinishLifetime : ∀ n mode, dView.StepOutcome dSplit n mode ↔ mode = false ∧ n = dEnd := by
  intro n mode
  with_unfolding_all refine (viewOutcome (rv := dView) (q := dSplit) (n := n) (mode := mode) rfl rfl).trans ?_
  change dView.metaView.InstructionStepWith dSplit n false true (.endLifetime ⟨0⟩) mode ↔ _
  cases mode
  · constructor
    · rintro ⟨ended, stop, rfl⟩
      rcases stop.2 with ⟨bad, _⟩ | ⟨_, ⟨layout, found, _, eq⟩ | ⟨_, _, _, bad, _⟩⟩
      · cases bad
      · cases eq
        exact ⟨rfl, rfl⟩
      · cases bad
    · rintro ⟨_, rfl⟩
      exact ⟨{dSplit with live := []}, ⟨⟨.head _, rfl⟩,
        .inr ⟨rfl, .inl ⟨.scalar 0 1, rfl, rfl, rfl⟩⟩⟩, rfl⟩
  · exact ⟨False.elim, fun h => nomatch h.1⟩

private theorem destructureRun : ClosedRun ssaSem destructureOutput dView.entryState dEnd (returned 42) := by
  have step₀ := closedTick (s := destructureOutput) rfl rfl dPrologue
  have step₁ := closedTick (s := destructureOutput) rfl rfl dStart
  have step₂ := closedTick (s := destructureOutput) rfl rfl dConstruct
  have step₃ := closedTick (s := destructureOutput) rfl rfl dDestructure
  have step₄ := closedTick (s := destructureOutput) rfl rfl dFinishLifetime
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr (by with_unfolding_all rfl)))))))

private theorem destructureSource : Steps (memSem.step destructureInput)
    (destructureInput.entryState (language := L)) dEnd := by
  have start : memSem.step destructureInput dHead dOpen := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, _, dBegins.mpr rfl, rfl⟩
  have construct : memSem.step destructureInput dOpen dBuilt := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, [], dOpen, [], dValue, [], Memory.operationStore dOpen false,
      dStored, rfl, rfl, rfl, ⟨rfl, rfl, rfl, rfl⟩, rfl, dWrite, rfl⟩
  have splitAggregate : memSem.step destructureInput dBuilt dSplit := by
    let related : State → State → Prop := Eq
    have tick : (RegView.mk dView.metaView []).opStep dBuilt dSplit
        (decodeRegOp 1 (.located origin (.destructure (.materialized emptyPlace.logical) []))) false :=
      ⟨dValue, dMoved, [], dMoved, rfl, ⟨.nil, [], rfl, nofun, nofun⟩, rfl, .nil _, rfl⟩
    obtain ⟨p, simulated, same⟩ := destructure_step (source := destructureInput) (target := dView.metaView)
      (p := dBuilt) (q := dBuilt) (q' := dSplit) (src := emptyPlace)
      (base := 1) (origin := origin) (exhausting := false) (related := related)
      (before := emptyRho) (fields := []) (.materialized) .nil rfl
      (fun v after read => by
        have eq : (dValue, dMoved) = (v, after) := Option.some.inj read
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj eq
        exact ⟨_, rfl, rfl⟩)
      (fun values read after stored same writes => by
        change read = after at same
        subst after
        have empty : values = [] := by
          change dView.metaView.WriteParams [] values read stored false at writes
          cases writes
          rfl
        subst values
        have eq := (Memory.ParamOutcome.empty writes).1
        subst stored
        exact ⟨read, .nil _, rfl⟩) tick
    change p = dSplit at same
    subst p
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, simulated⟩
  have finishLifetime : memSem.step destructureInput dSplit dEnd := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, {dSplit with live := []},
      ⟨⟨.head _, rfl⟩, .inr ⟨rfl, .inl ⟨.scalar 0 1, rfl, rfl, rfl⟩⟩⟩, rfl⟩
  exact .cons start (.cons construct (.cons splitAggregate (.cons finishLifetime (.nil _))))

private theorem destructureRefines : Refinement destructureInput destructureOutput :=
  closedFixture destructureSource (by with_unfolding_all rfl) destructureRun (by with_unfolding_all rfl) rfl

private def openVirtual (q : State) (r : Nat) : State :=
  {q with live := ⟨r⟩ :: q.live}

private def setVirtual (q : State) (r : Nat) (v : EarlyValue) : State :=
  {q with initialized := if q.initialized.contains ⟨r⟩ then q.initialized else ⟨r⟩ :: q.initialized
          virtualValues := (⟨r⟩, v) :: AList.erase q.virtualValues ⟨r⟩}

private def defineVirtual (q : State) (r : Nat) (v : EarlyValue) : State :=
  setVirtual (openVirtual q r) r v

private abbrev byte (n : Int) : EarlyValue := .scalar (.int .u8 n)
private abbrev bool (b : Bool) : EarlyValue := .scalar (.bool b)
private abbrev overflowSlot (r : Nat) : MemoryPlace EarlyTy (.scalar .bool) :=
  ⟨⟨⟨r⟩, []⟩, .virtual⟩

private theorem virtualWrite {m : Mem} {q : State} {r : Nat} {ty : EarlyTy} {v : EarlyValue}
    (write : m.writeValue (language := L) q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) v =
      some (setVirtual q r v))
    (valid : m.validPlace q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) = true)
    (copy : L.operands.isCopy ty = true)
    (load : m.loadValue (setVirtual q r v) (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) = some v) :
    m.Writes q (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) v (setVirtual q r v) :=
  ⟨⟨valid, fun _ => copy⟩, nofun, write, load, nofun⟩

private theorem definingVirtual {m : Mem} {q last : State} {tail vs} {r : Nat} {ty : EarlyTy} {v}
    (fresh : ⟨r⟩ ∉ q.live)
    (cls : m.classAt (language := L) q.frame ⟨r⟩ = some .virtual)
    (write : m.Writes (openVirtual q r) (⟨⟨⟨r⟩, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty)
      v (defineVirtual q r v))
    (rest : VirtualWrites (language := L) m tail vs (defineVirtual q r v) last) :
    VirtualWrites (language := L) m (⟨ty, ⟨⟨⟨r⟩, []⟩, .virtual⟩⟩ :: tail) (v :: vs) q last := by
  refine .cons cls ?_ write rest
  have noLive : q.live.contains ⟨r⟩ = false := by
    simpa using fresh
  simp only [noLive, Bool.false_eq_true, ite_false]
  exact ⟨fresh, .inl ⟨cls, rfl⟩⟩

private theorem virtualAddTick {m : Mem} {q n stored : State} {mode : Bool} {r flag : Nat}
    {lhs rhs : MemoryRead EarlyTy low.literal u8} {x y : Int}
    (disjoint : placesDisjoint (virtualByte r).logical (overflowSlot flag).logical)
    (left : m.readValue (language := L) q lhs = some (byte x, q))
    (right : m.readValue (language := L) q rhs = some (byte y, q))
    (write : VirtualWrites (language := L) m [⟨u8, virtualByte r⟩, ⟨_, overflowSlot flag⟩]
      [byte (wrapping .u8 .add x y), bool (decide (ConcreteSpec.Core.checked .u8 .add x y = .error .overflow))] q stored)
    (fits : m.ParamSpaceFits [⟨u8, virtualByte r⟩, ⟨_, overflowSlot flag⟩] q) :
    m.InstructionStepWith q n false true (.addWithOverflow .u8 (virtualByte r) (overflowSlot flag) lhs rhs) mode ↔
      mode = false ∧ n = stored.advance := by
  constructor
  · rintro ⟨_, _, _, lv, afterLhs, rv, afterReads, a, b, save, hl, hr, ha, hb, hw, rfl⟩
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (left.symm.trans hl))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (right.symm.trans hr))
    change byte x = byte a at ha
    change byte y = byte b at hb
    cases (CVal.int.inj (CoreValue.scalar.inj ha)).2
    cases (CVal.int.inj (CoreValue.scalar.inj hb)).2
    obtain ⟨hm, eq⟩ := (write.outcome fits).mp hw
    exact ⟨hm, congrArg MemoryRegisters.advance eq⟩
  · rintro ⟨rfl, rfl⟩
    exact ⟨rfl, rfl, disjoint, byte x, q, byte y, q, x, y, stored, left, right, rfl, rfl,
      write.fixed.mpr rfl, rfl⟩

private theorem falseBranchTick {m : Mem} {q n stored : State} {mode : Bool}
    {test : MemoryRead EarlyTy low.literal (.scalar .bool)} {yes no} {values} {block : MemoryBlock low}
    (evaluated : m.readValue (language := L) q test = some (bool false, q))
    (args : m.readOperands no.arguments q = some (values, q))
    (found : m.blockAt {q with block := no.target} = some block)
    (tys : no.arguments.map Sigma.fst = block.params.map Sigma.fst)
    (plan : VirtualWrites (language := L) m block.params values
      {q with block := no.target, instruction := 0} stored)
    (fits : m.ParamSpaceFits block.params {q with block := no.target, instruction := 0}) :
    m.ControlStep q n (.branch test yes no) mode ↔ mode = false ∧ n = stored := by
  constructor
  · rintro ⟨value, afterTest, flag, htest, hflag, vals, read, dest, hread, hdest, _, transfer⟩
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans htest))
    have noOverflow : false = flag := Option.some.inj hflag
    subst flag
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (args.symm.trans hread))
    cases Option.some.inj (found.symm.trans hdest)
    exact (plan.outcome fits).mp transfer
  · rintro ⟨rfl, rfl⟩
    exact ⟨bool false, q, false, evaluated, rfl, values, q, block, args, found, tys, plan.fixed.mpr rfl⟩

private abbrev rView := residualOutput.regView (language := L)
private def rHead : State := fixturePoint rView.entryState 0 0
private def rSum₁ : State := defineVirtual rHead 0 (byte 3)
private def rFlag₁ : State := defineVirtual rSum₁ 1 (bool false)
private def rGuard₁ : State := rFlag₁.advance
private def rCont₁ : State := defineVirtual (fixturePoint rGuard₁ 2 0) 2 (byte 3)
private def rSum₂ : State := defineVirtual rCont₁ 3 (byte 6)
private def rFlag₂ : State := defineVirtual rSum₂ 4 (bool false)
private def rGuard₂ : State := rFlag₂.advance
private def rCont₂ : State := defineVirtual (fixturePoint rGuard₂ 4 0) 5 (byte 6)
private def rEnd : State := defineVirtual rCont₂ 6 (byte 3)

private theorem rPrologue : ∀ n mode, rView.StepOutcome rView.entryState n mode ↔ mode = false ∧ n = rHead := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
    exact (and_iff_right (by rfl : rView.entryState.instruction = ([] : List (MemoryViewOp low)).length)).trans
      (emptyJump (m := rView.metaView) (q := rView.entryState) rfl rfl)

private theorem rAdd₁ : ∀ n mode, rView.StepOutcome rHead n mode ↔ mode = false ∧ n = rGuard₁ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rHead) (n := n) (mode := mode) rfl rfl).trans ?_
    refine virtualAddTick (q := rHead) (r := 0) (flag := 1) (x := 1) (y := 2) (stored := rFlag₁)
      (.inl (by decide)) rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem rBranch₁ : ∀ n mode, rView.StepOutcome rGuard₁ n mode ↔ mode = false ∧ n = rCont₁ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rGuard₁) (n := n) (mode := mode) rfl rfl).trans ?_
    refine (and_iff_right (by rfl : rGuard₁.instruction = 1)).trans ?_
    refine falseBranchTick (q := rGuard₁) (stored := rCont₁) (values := [byte 3]) rfl rfl rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _)

private theorem rAdd₂ : ∀ n mode, rView.StepOutcome rCont₁ n mode ↔ mode = false ∧ n = rGuard₂ := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rCont₁) (n := n) (mode := mode) rfl rfl).trans ?_
    refine virtualAddTick (q := rCont₁) (r := 3) (flag := 4) (x := 3) (y := 3) (stored := rFlag₂)
      (.inl (by decide)) rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem rBranch₂ : ∀ n mode, rView.StepOutcome rGuard₂ n mode ↔ mode = false ∧ n = rEnd := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := rView) (q := rGuard₂) (n := n) (mode := mode) rfl rfl).trans ?_
    refine (and_iff_right (by rfl : rGuard₂.instruction = 1)).trans ?_
    refine falseBranchTick (q := rGuard₂) (stored := rEnd) (values := [byte 6, byte 3]) rfl rfl rfl rfl ?_ trivial
    exact definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl)
      (definingVirtual (by decide) rfl (virtualWrite rfl rfl rfl rfl) (.nil _))

private theorem residualRun : ClosedRun ssaSem residualOutput rView.entryState rEnd (returned 6) := by
  have step₀ := closedTick (s := residualOutput) rfl rfl rPrologue
  have step₁ := closedTick (s := residualOutput) rfl rfl rAdd₁
  have step₂ := closedTick (s := residualOutput) rfl rfl rBranch₁
  have step₃ := closedTick (s := residualOutput) rfl rfl rAdd₂
  have step₄ := closedTick (s := residualOutput) rfl rfl rBranch₂
  exact .next step₀.1 step₀.2 (.next step₁.1 step₁.2 (.next step₂.1 step₂.2
    (.next step₃.1 step₃.2 (.next step₄.1 step₄.2 (.finish (SSA.execution_result_iff.mpr
      (by with_unfolding_all rfl)))))))

private def rSource₀ : State := residualInput.entryState (language := L)
private def rSource₁ : State := (openVirtual rSource₀ 0).advance
private def rSource₂ : State := (setVirtual rSource₁ 0 (byte 3)).advance
private def rSource₃ : State := (openVirtual rSource₂ 1).advance
private def rSourceEnd : State := (setVirtual rSource₃ 1 (byte 6)).advance

private theorem residualSource : Steps (memSem.step residualInput)
    (residualInput.entryState (language := L)) rSourceEnd := by
  have firstLifetime : memSem.step residualInput rSource₀ rSource₁ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, openVirtual rSource₀ 0, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have firstAdd : memSem.step residualInput rSource₁ rSource₂ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, rfl, residual_step (memory := residualInput) (p := rSource₁)
        (afterReads := rSource₁) (stored := setVirtual rSource₁ 0 (byte 3))
        (x := 1) (y := 2) rfl ?_ ⟨_, .head _, rfl⟩ (by decide) rfl
        (virtualWrite rfl rfl rfl rfl)⟩
      exact fun check member _ => List.mem_singleton.mp member ▸ ⟨rfl, rfl⟩
  have secondLifetime : memSem.step residualInput rSource₂ rSource₃ := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all exact ⟨_, rfl, openVirtual rSource₂ 1, ⟨by decide, .inl ⟨rfl, rfl⟩⟩, rfl⟩
  have secondAdd : memSem.step residualInput rSource₃ rSourceEnd := by
    apply Memory.execution_step_iff.mpr
    with_unfolding_all
      refine ⟨_, rfl, residual_step (memory := residualInput) (p := rSource₃)
        (afterReads := rSource₃) (stored := setVirtual rSource₃ 1 (byte 6))
        (x := 3) (y := 3) rfl ?_ ⟨_, .head _, rfl⟩ (by decide) rfl
        (virtualWrite rfl rfl rfl rfl)⟩
      exact fun check member _ => List.mem_singleton.mp member ▸ ⟨rfl, rfl⟩
  exact .cons firstLifetime (.cons firstAdd (.cons secondLifetime (.cons secondAdd (.nil _))))

private theorem residualRefines : Refinement residualInput residualOutput :=
  closedFixture residualSource (by with_unfolding_all rfl) residualRun (by with_unfolding_all rfl) rfl

private abbrev edgeMemory := edgeInput
private abbrev edgeMeta := edgeView.metaView

private theorem edgeMetadata : PlacementMetadata (language := L) edgeMemory edgeMeta := by
  refine ⟨?_, rfl, rfl, rfl, rfl⟩
  intro fn root
  unfold Memory.rootType
  let locals : LocalTypes EarlyTy := [(⟨0⟩, u8), (⟨1⟩, u8)]
  have a : ∃ graph, edgeMemory.functions = [(mainFn, locals, graph)] := by with_unfolding_all exact ⟨_, rfl⟩
  have b : ∃ graph, edgeMeta.functions = [(mainFn, locals, graph)] := by with_unfolding_all exact ⟨_, rfl⟩
  obtain ⟨_, hm⟩ := a
  obtain ⟨_, hs⟩ := b
  with_unfolding_all rw [hm, hs]
  by_cases hf : mainFn = fn <;> simp [AList.lookup, hf, Option.bind]

private structure EdgePoint (q : State) (block pc : Nat) : Prop where
  frame : q.frame = mainFn
  id : q.block = ⟨block⟩
  index : q.instruction = pc
  running : q.resourceExhausted = false
  callers : q.callers = []

private theorem EdgePoint.relocate {q : State} {b i : Nat} (h : EdgePoint q b i) (block pc : Nat) :
    EdgePoint (atPoint q ⟨block⟩ pc) block pc :=
  ⟨h.frame, rfl, rfl, h.running, h.callers⟩

private theorem EdgePoint.same {q : State} {b i : Nat} (h : EdgePoint q b i) :
    atPoint q ⟨b⟩ i = q := by
  rw [← h.id, ← h.index, atPoint_self]

private abbrev eParams : List (Sigma (MemoryPlace EarlyTy)) :=
  [⟨u8, bytePlace 0⟩, ⟨u8, bytePlace 1⟩]
private abbrev eValues : List EarlyValue := [byte 7, byte 9]

private theorem edgeFetched {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeView.bodyAt q.frame q.block = edgeView.bodyAt mainFn ⟨b⟩ := by rw [h.frame, h.id]

private theorem edgeTargetBlock {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeMeta.blockAt q = edgeMeta.blockAt (atPoint headState ⟨b⟩ 0) :=
  Memory.blockAt_congr h.frame h.id

private theorem edgeSourceBlock {q : State} {b i : Nat} (h : EdgePoint q b i) :
    edgeMemory.blockAt q = edgeMemory.blockAt (atPoint headState ⟨b⟩ 0) :=
  Memory.blockAt_congr h.frame h.id

private theorem edgeStartRaw {n : State} {mode : Bool} :
    edgeView.StepOutcome headState n mode ↔ edgeMemory.StepOutcome headState n mode := by
  have hs : edgeMemory.blockAt headState = some (edgeMemory.functions[0].2.2.blocks[0]) := rfl
  constructor
  · intro target
    have body := (viewOutcome (rv := edgeView) (q := headState) (n := n) (mode := mode) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mp target
    with_unfolding_all change edgeMeta.InstructionStepWith headState n false true (.beginLifetime ⟨1⟩) mode at body
    refine ⟨_, hs, ?_⟩
    with_unfolding_all change edgeMemory.InstructionStepWith headState n false false (.beginLifetime ⟨1⟩) mode
    cases mode
    · obtain ⟨opened, began, eq⟩ := body
      exact ⟨opened, edgeMetadata.symm.begins_same began, eq⟩
    · exact edgeMetadata.symm.beginExhausted_same body
  · intro source
    have body := source.instructionAt (op := ⟨origin, .beginLifetime ⟨1⟩⟩) hs (by with_unfolding_all rfl)
    apply (viewOutcome (rv := edgeView) (q := headState) (n := n) (mode := mode) (by with_unfolding_all rfl) (by with_unfolding_all rfl)).mpr
    with_unfolding_all change edgeMeta.InstructionStepWith headState n false true (.beginLifetime ⟨1⟩) mode
    cases mode
    · obtain ⟨opened, began, eq⟩ := body
      exact ⟨opened, edgeMetadata.begins_same began, eq⟩
    · exact edgeMetadata.beginExhausted_same body

private theorem edgeStart {n : State} :
    ssaSem.step edgeOutput headState n ↔ memSem.step edgeInput headState n := by
  refine SSA.execution_step_iff.trans (Iff.trans ?_ Memory.execution_step_iff.symm)
  cases hn : n.resourceExhausted <;>
    simp only [RegView.Step, Memory.Step, show headState.resourceExhausted = false from rfl, hn,
      Bool.false_eq_true, ite_false, ite_true]
  · exact edgeStartRaw
  · exact and_congr_right (fun _ => exists_congr (fun _ => edgeStartRaw))

private theorem edgePrologue : ∀ n mode, edgeView.StepOutcome edgeView.entryState n mode ↔
    mode = false ∧ n = headState := by
  intro n mode
  with_unfolding_all
    refine (viewOutcome (rv := edgeView) (q := edgeView.entryState) (n := n) (mode := mode) rfl rfl).trans ?_
    exact (and_iff_right (by rfl : edgeView.entryState.instruction = ([] : List (MemoryViewOp low)).length)).trans
      (emptyJump (m := edgeMeta) (q := edgeView.entryState) rfl rfl)

private theorem edgeCapture {q : State} (point : EdgePoint q 0 1) :
    ∀ n mode, edgeView.StepOutcome q n mode ↔ mode = false ∧ n = atPoint q ⟨2⟩ 0 := by
  intro n mode
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨0⟩ = some
    [.located origin (.beginLifetime ⟨1⟩)] from rfl)
  have block := edgeTargetBlock point
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched (block.trans rfl)).trans ?_
  rw [point.index]
  have found : edgeMeta.blockAt {q with block := ⟨2⟩} =
      edgeMeta.blockAt (atPoint headState ⟨2⟩ 0) :=
    Memory.blockAt_congr point.frame rfl
  with_unfolding_all
    exact (and_iff_right (rfl : (1 : Nat) = 1)).trans (emptyJump (found.trans rfl) rfl)

private theorem edgeStoreRaw {q n : State} (point : EdgePoint q 2 0) {mode : Bool} :
    edgeView.StepOutcome q n mode ↔
      ∃ stored, edgeMeta.ParamOutcome eParams eValues q stored mode ∧ n = stored.advance := by
  let op : MemoryViewOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])
  have fetched : edgeView.bodyAt q.frame q.block = some [op] := (edgeFetched point).trans rfl
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched
    ((edgeTargetBlock point).trans rfl)).trans ?_
  rw [point.index]
  change edgeView.opStep q n op mode ↔ _
  constructor
  · rintro ⟨values, afterRead, stored, read, _, outcome, eq⟩
    change some (eValues, q) = some (values, afterRead) at read
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
    exact ⟨stored, outcome, eq⟩
  · rintro ⟨stored, outcome, eq⟩
    exact ⟨eValues, q, stored, rfl, rfl, outcome, eq⟩

private theorem edgeJumpRaw {p n : State} (point : EdgePoint p 0 1) {mode : Bool} :
    edgeMemory.StepOutcome p n mode ↔
      edgeMemory.ParamOutcome eParams eValues (atPoint p ⟨1⟩ 0) n mode := by
  have head := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨0⟩ 0) = some edgeMemory.functions[0].2.2.blocks[0] from rfl)
  have tail := (edgeSourceBlock (point.relocate 1 0)).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have pc : edgeMemory.functions[0].2.2.blocks[0].body[p.instruction]? = none := by
    rw [point.index]
    rfl
  constructor
  · intro step
    obtain ⟨values, afterRead, dest, read, found, _, outcome⟩ := step.terminatorAt head pc
    change some (eValues, p) = some (values, afterRead) at read
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj read)
    change edgeMemory.blockAt (atPoint p ⟨1⟩ 0) = some dest at found
    cases Option.some.inj (tail.symm.trans found)
    exact outcome
  · intro outcome
    refine (memoryEndOutcome (n := n) (mode := mode) head pc).mpr ?_
    exact ⟨point.index, eValues, p, _, rfl, tail, rfl, outcome⟩

private theorem edgeFinishJump {q : State} (point : EdgePoint q 2 1) :
    ∀ n mode, edgeView.StepOutcome q n mode ↔ mode = false ∧ n = atPoint q ⟨1⟩ 0 := by
  intro n mode
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨2⟩ = some
    [.synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
      (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
        [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])] from rfl)
  with_unfolding_all refine (viewOutcome (n := n) (mode := mode) fetched
    ((edgeTargetBlock point).trans rfl)).trans ?_
  rw [point.index]
  have found : edgeMeta.blockAt {q with block := ⟨1⟩} =
      edgeMeta.blockAt (atPoint headState ⟨1⟩ 0) :=
    Memory.blockAt_congr point.frame rfl
  with_unfolding_all
    exact (and_iff_right (rfl : (1 : Nat) = 1)).trans (emptyJump (found.trans rfl) rfl)

private theorem edgeStoreAdvance {q n : State} (point : EdgePoint q 2 0)
    (step : ssaSem.step edgeOutput q n) :
    ∃ p, memSem.step edgeInput (atPoint q ⟨0⟩ 1) p ∧
      ((EdgePoint n 2 1 ∧ p = atPoint n ⟨1⟩ 0) ∨
        (p.resourceExhausted = true ∧ n.resourceExhausted = true ∧ n.effects = p.effects)) := by
  let source := atPoint q ⟨0⟩ 1
  let arrive := atPoint q ⟨1⟩ 0
  have sourcePoint : EdgePoint source 0 1 := point.relocate 0 1
  have running := point.running
  have raw := SSA.execution_step_iff.mp step
  unfold RegView.Step at raw
  cases exhaust : n.resourceExhausted
  · simp only [running, exhaust, Bool.false_eq_true, ite_false] at raw
    obtain ⟨stored, batch, rfl⟩ := (edgeStoreRaw point).mp raw
    obtain ⟨blk, pc, frame, calls, _, flag⟩ := paramOutcomePoint batch
    have next : EdgePoint stored.advance 2 1 :=
      ⟨frame.trans point.frame, blk.trans point.id, congrArg (· + 1) (pc.trans point.index),
        flag.trans point.running, calls.trans point.callers⟩
    refine ⟨atPoint stored ⟨1⟩ 0, Memory.execution_step_iff.mpr ?_,
      .inl ⟨next, rfl⟩⟩
    have outcome : edgeMemory.ParamOutcome eParams eValues arrive
        (atPoint stored ⟨1⟩ 0) false :=
      edgeMetadata.symm.paramOutcome batch ⟨1⟩ 0
    simp only [Memory.Step, show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, show
      (atPoint stored ⟨1⟩ 0).resourceExhausted = false from next.running,
      Bool.false_eq_true, ite_false]
    exact (edgeJumpRaw sourcePoint).mpr outcome
  · simp only [running, exhaust, Bool.false_eq_true, ite_false, ite_true] at raw
    obtain ⟨rfl, next, raw⟩ := raw
    obtain ⟨stored, batch, _⟩ := (edgeStoreRaw point).mp raw
    refine ⟨{source with resourceExhausted := true}, Memory.execution_step_iff.mpr ?_,
      .inr ⟨rfl, rfl, rfl⟩⟩
    simp only [Memory.Step, show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, Bool.false_eq_true, ite_false, ite_true]
    exact ⟨rfl, _, (edgeJumpRaw sourcePoint).mpr (edgeMetadata.symm.paramOutcome batch ⟨1⟩ 0)⟩

private theorem edgeStoreProgress {q p : State} (point : EdgePoint q 2 0)
    (step : memSem.step edgeInput (atPoint q ⟨0⟩ 1) p) :
    ∃ n, ssaSem.step edgeOutput q n := by
  let source := atPoint q ⟨0⟩ 1
  have sourcePoint : EdgePoint source 0 1 := point.relocate 0 1
  have sourceStep := Memory.execution_step_iff.mp step
  unfold Memory.Step at sourceStep
  cases exhaust : p.resourceExhausted
  · simp only [show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, exhaust, Bool.false_eq_true, ite_false] at sourceStep
    have batch := (edgeJumpRaw sourcePoint).mp sourceStep
    let stored := atPoint p ⟨2⟩ 0
    have writes : edgeMeta.ParamOutcome eParams eValues q stored false := by
      have path := edgeMetadata.paramOutcome batch ⟨2⟩ 0
      change edgeMeta.ParamOutcome eParams eValues
        (atPoint q ⟨2⟩ 0) stored false at path
      exact point.same ▸ path
    refine ⟨stored.advance, SSA.execution_step_iff.mpr ?_⟩
    simp only [RegView.Step, point.running, show stored.advance.resourceExhausted = false from exhaust,
      Bool.false_eq_true, ite_false]
    exact (edgeStoreRaw point).mpr ⟨stored, writes, rfl⟩
  · simp only [show (atPoint q ⟨0⟩ 1).resourceExhausted = false from point.running, exhaust, Bool.false_eq_true, ite_false, ite_true] at sourceStep
    obtain ⟨_, stepAt, raw⟩ := sourceStep
    have batch := (edgeJumpRaw sourcePoint).mp raw
    have path := edgeMetadata.paramOutcome batch ⟨2⟩ 0
    change edgeMeta.ParamOutcome eParams eValues
      (atPoint q ⟨2⟩ 0)
      (atPoint stepAt ⟨2⟩ 0) true at path
    rw [point.same] at path
    refine ⟨{q with resourceExhausted := true}, SSA.execution_step_iff.mpr ?_⟩
    simp only [RegView.Step, point.running, Bool.false_eq_true, ite_false, ite_true]
    exact ⟨trivial, _, (edgeStoreRaw point).mpr ⟨_, path, rfl⟩⟩

private theorem sourceProgress {m : Mem} {q : State} (safe : ProgramSafe memSem m)
    (reached : memSem.finite m q) :
    (∃ o, memSem.result m q o) ∨ ∃ n, memSem.step m q n := by
  classical
  by_cases progress : (∃ o, memSem.result m q o) ∨ ∃ n, memSem.step m q n
  · exact progress
  · exact (safe q ⟨reached, fun n step => progress (.inr ⟨n, step⟩),
      fun o result => progress (.inl ⟨o, result⟩)⟩).elim

private theorem edgeHeadObservesNone : edgeInput.hostedResult (language := L) headState = none := by
  with_unfolding_all rfl

private theorem edgeJumpObservesNone {p : State} (point : EdgePoint p 0 1) :
    edgeInput.hostedResult p = none := by
  have head := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨0⟩ 0) = some edgeMemory.functions[0].2.2.blocks[0] from rfl)
  have noObservation := Memory.terminalObservation_of_jump point.running head point.index
    (show edgeMemory.functions[0].2.2.blocks[0].ending = .jump ⟨⟨1⟩, [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩]⟩ from rfl)
  change edgeMemory.hostedResult p = none
  unfold Memory.hostedResult
  rw [noObservation]
  rfl

private theorem edgeReturnNoStep {q n : State} (point : EdgePoint q 1 0) :
    ¬ memSem.step edgeInput q n := by
  intro step
  obtain ⟨next, mode, raw⟩ := (Memory.execution_step_iff.mp step).exists_outcome
  have found := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have pc : edgeMemory.functions[0].2.2.blocks[1].body[q.instruction]? = none := by rw [point.index]; rfl
  have atReturn := raw.terminatorAt found pc
  obtain ⟨caller, rest, _, _, _, stack, _⟩ := atReturn
  rw [point.callers] at stack
  cases stack

private theorem edgeReturnResult {q : State} (point : EdgePoint q 1 0) :
    edgeView.hostedResult q = edgeInput.hostedResult q := by
  have found := (edgeSourceBlock point).trans (show edgeMemory.blockAt
    (atPoint headState ⟨1⟩ 0) = some edgeMemory.functions[0].2.2.blocks[1] from rfl)
  have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨1⟩ = some [] from rfl)
  have metadata := (edgeTargetBlock point).trans (show edgeMeta.blockAt
    (atPoint headState ⟨1⟩ 0) =
      some ⟨⟨1⟩, [], [], ret42, []⟩ from by with_unfolding_all rfl)
  have canEnd : q.live.all (edgeMeta.canEnd q) = q.live.all (edgeMemory.canEnd q) :=
    congrArg (fun f => q.live.all f) (funext fun root => (edgeMetadata.canEnd_same q root).symm)
  have target : edgeView.terminalObservation q =
      if q.live.all (edgeMeta.canEnd q) then some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty) else none := by
    unfold RegView.terminalObservation
    with_unfolding_all rw [fetched, metadata, point.index, point.running]
    have activation : (!q.callers.isEmpty || q.frame != edgeMeta.entry) = false := by
      rw [point.callers, point.frame]
      rfl
    with_unfolding_all
      change (if (!q.callers.isEmpty || q.frame != edgeMeta.entry) then none else
        (if !(q.live.all (edgeMeta.canEnd q)) then none else some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty))) = _
    rw [activation]
    cases q.live.all (edgeMeta.canEnd q) <;> rfl
  have source : edgeMemory.terminalObservation q =
      if q.live.all (edgeMemory.canEnd q) then some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty) else none := by
    unfold Memory.terminalObservation
    with_unfolding_all rw [found, point.index, point.running]
    have activation : (!q.callers.isEmpty || q.frame != edgeMemory.entry) = false := by
      rw [point.callers, point.frame]
      rfl
    with_unfolding_all
      change (if (!q.callers.isEmpty || q.frame != edgeMemory.entry) then none else
        (if !(q.live.all (edgeMemory.canEnd q)) then none else some (Concrete.Interfaces.Observation.returned 42 ByteArray.empty))) = _
    rw [activation]
    cases q.live.all (edgeMemory.canEnd q) <;> rfl
  unfold RegView.hostedResult Memory.hostedResult
  rw [target, source, canEnd]
  cases q.live.all (edgeMemory.canEnd q) <;> rfl


private theorem edgeReturnTargetNoStep {q n : State} (point : EdgePoint q 1 0) :
    ¬ ssaSem.step edgeOutput q n := by
  intro step
  have raw := SSA.execution_step_iff.mp step
  have impossible : ∀ q' mode, ¬ edgeView.StepOutcome q q' mode := by
    intro q' mode tick
    have fetched := (edgeFetched point).trans (show edgeView.bodyAt mainFn ⟨1⟩ = some [] from rfl)
    have metadata := (edgeTargetBlock point).trans (show edgeMeta.blockAt
      (atPoint headState ⟨1⟩ 0) =
        some ⟨⟨1⟩, [], [], ret42, []⟩ from by with_unfolding_all rfl)
    have body := (viewOutcome (n := q') (mode := mode) fetched metadata).mp tick
    with_unfolding_all
      change q.instruction = 0 ∧ edgeMeta.Return (some ⟨u8, literalByte 42⟩) q q' mode at body
    obtain ⟨caller, rest, _, _, _, stack, _⟩ := body.2
    rw [point.callers] at stack
    cases stack
  unfold RegView.Step at raw
  rw [point.running] at raw
  simp only [Bool.false_eq_true, ite_false] at raw
  split at raw
  · exact impossible _ true raw.2.choose_spec
  · exact impossible n false raw

private theorem edgeStoreObservesNone {q : State} (point : EdgePoint q 2 0) :
    edgeView.hostedResult q = none := by
  let op : MemoryViewOp low := .synthetic (.jumpEdge mainFn ⟨0⟩ ⟨1⟩)
    (.transfer [⟨u8, (bytePlace 0).logical⟩, ⟨u8, (bytePlace 1).logical⟩]
      [⟨u8, literalByte 7⟩, ⟨u8, literalByte 9⟩])
  have fetched : edgeView.bodyAt q.frame q.block = some [op] := (edgeFetched point).trans rfl
  have block := (edgeTargetBlock point).trans (show edgeMeta.blockAt
    (atPoint headState ⟨2⟩ 0) =
      some ⟨⟨2⟩, [], [], .jump ⟨⟨1⟩, []⟩, []⟩ from by with_unfolding_all rfl)
  unfold RegView.hostedResult RegView.terminalObservation
  with_unfolding_all rw [point.running, fetched, block, point.index]
  rfl

private theorem edgeHeadNext {q : State} (step : memSem.step edgeInput headState q)
    (running : q.resourceExhausted = false) : EdgePoint q 0 1 := by
  have raw := Memory.execution_step_iff.mp step
  simp only [Memory.Step, show headState.resourceExhausted = false from rfl, running,
    Bool.false_eq_true, ite_false] at raw
  have fetched : edgeMemory.blockAt headState = some edgeMemory.functions[0].2.2.blocks[0] := rfl
  have atPC : edgeMemory.functions[0].2.2.blocks[0].body[headState.instruction]? =
      some ⟨origin, .beginLifetime ⟨1⟩⟩ := by with_unfolding_all rfl
  obtain ⟨started, begins, rfl⟩ := raw.instructionAt fetched atPC
  obtain ⟨b, i, f, c, _, _⟩ := beginsPoint begins
  exact ⟨f, b, congrArg (· + 1) (i.trans (by with_unfolding_all rfl)), running, c⟩

private theorem closedPointTick {q : State} {fromBlock fromIndex toBlock toIndex : Nat}
    (point : EdgePoint q fromBlock fromIndex)
    (raw : ∀ n mode, edgeView.StepOutcome q n mode ↔
      mode = false ∧ n = atPoint q ⟨toBlock⟩ toIndex) :
    ssaSem.step edgeOutput q (atPoint q ⟨toBlock⟩ toIndex) ∧
      ∀ n, ssaSem.step edgeOutput q n → n = atPoint q ⟨toBlock⟩ toIndex :=
  closedTick (s := edgeOutput) (q := q) (next := atPoint q ⟨toBlock⟩ toIndex)
    point.running point.running raw

private inductive EdgeRelation : Nat → State → State → Prop where
  | entry : EdgeRelation 5 (edgeInput.entryState (language := L)) edgeView.entryState
  | head : EdgeRelation 4 headState headState
  | beforeTransfer {q} : EdgePoint q 0 1 → EdgeRelation 3 q q
  | transfer {q} : EdgePoint q 2 0 →
      EdgeRelation 2 (atPoint q ⟨0⟩ 1) q
  | afterTransfer {q} : EdgePoint q 2 1 →
      EdgeRelation 1 (atPoint q ⟨1⟩ 0) q
  | finished {q} : EdgePoint q 1 0 → EdgeRelation 0 q q
  | exhausted {p q} : p.resourceExhausted = true → q.resourceExhausted = true →
      q.effects = p.effects → EdgeRelation 0 p q

private theorem edgeAdvance {depth : Nat} {p q q' : State} (related : EdgeRelation depth p q)
    (step : ssaSem.step edgeOutput q q') :
    ∃ depth' p', depth' < depth ∧ (p = p' ∨ memSem.step edgeInput p p') ∧ EdgeRelation depth' p' q' := by
  cases related with
  | entry =>
    have tick := closedTick (s := edgeOutput) rfl rfl edgePrologue
    cases tick.2 _ step
    exact ⟨4, headState, by decide, .inl (by with_unfolding_all rfl), .head⟩
  | head =>
    have sourceStep := edgeStart.mp step
    cases h : q'.resourceExhausted
    · exact ⟨3, q', by decide, .inr sourceStep, .beforeTransfer (edgeHeadNext sourceStep h)⟩
    · exact ⟨0, q', by decide, .inr sourceStep, .exhausted h h rfl⟩
  | beforeTransfer point =>
    have tick := closedPointTick point (edgeCapture point)
    cases tick.2 _ step
    refine ⟨2, _, by decide, .inl rfl, ?_⟩
    simpa only [atPoint_twice, point.same] using EdgeRelation.transfer (point.relocate 2 0)
  | transfer point =>
    obtain ⟨p', sourceStep, ⟨next, rfl⟩ | ⟨hp, hq, effects⟩⟩ := edgeStoreAdvance point step
    · exact ⟨1, _, by decide, .inr sourceStep, .afterTransfer next⟩
    · exact ⟨0, p', by decide, .inr sourceStep, .exhausted hp hq effects⟩
  | afterTransfer point =>
    have tick := closedPointTick point (edgeFinishJump point)
    cases tick.2 _ step
    exact ⟨0, _, by decide, .inl rfl, .finished (point.relocate 1 0)⟩
  | finished point => exact (edgeReturnTargetNoStep point step).elim
  | exhausted _ stopped _ =>
    have raw := SSA.execution_step_iff.mp step
    unfold RegView.Step at raw
    simp only [stopped, ite_true] at raw

private theorem edgeResult {depth : Nat} {p q : State} {o : Concrete.Contracts.Observation}
    (related : EdgeRelation depth p q) (observed : ssaSem.result edgeOutput q o) :
    memSem.result edgeInput p o ∧ memSem.trace edgeInput p = ssaSem.trace edgeOutput q := by
  have result := SSA.execution_result_iff.mp observed
  cases related with
  | entry => exact (ssaSem.terminal _ _ _ observed _ (closedTick (s := edgeOutput) rfl rfl edgePrologue).1).elim
  | head =>
    have noneFound : edgeView.hostedResult headState = none := by with_unfolding_all rfl
    have impossible := noneFound.symm.trans result
    cases impossible
  | beforeTransfer point =>
    exact (ssaSem.terminal _ _ _ observed _ (closedPointTick point (edgeCapture point)).1).elim
  | transfer point =>
    have impossible := (edgeStoreObservesNone point).symm.trans result
    cases impossible
  | afterTransfer point =>
    exact (ssaSem.terminal _ _ _ observed _ (closedPointTick point (edgeFinishJump point)).1).elim
  | finished point =>
    have same := edgeReturnResult point
    exact ⟨Memory.execution_result_iff.mpr (same.symm.trans result), trace_agree rfl same⟩
  | exhausted source target effects =>
    have hs := Memory.execution_result_iff.mp (edgeInput.exhausted_result source)
    have ht : edgeView.hostedResult q = some .resourceExhausted := by
      unfold RegView.hostedResult RegView.terminalObservation
      rw [target]
      rfl
    exact ⟨Memory.execution_result_iff.mpr (hs.trans (ht.symm.trans result)), trace_agree effects (ht.trans hs.symm)⟩

private theorem edgeProgress (safe : ProgramSafe memSem edgeInput) {depth : Nat} {p q : State}
    (reach : memSem.finite edgeInput p) (related : EdgeRelation depth p q) :
    (∃ o, ssaSem.result edgeOutput q o) ∨ ∃ next, ssaSem.step edgeOutput q next := by
  cases related with
  | entry => exact .inr ⟨_, (closedTick (s := edgeOutput) rfl rfl edgePrologue).1⟩
  | head =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · have impossible := edgeHeadObservesNone.symm.trans (Memory.execution_result_iff.mp result)
      cases impossible
    · exact .inr ⟨_, edgeStart.mpr step⟩
  | beforeTransfer point =>
    exact .inr ⟨_, (closedPointTick point (edgeCapture point)).1⟩
  | transfer point =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · have impossible := (edgeJumpObservesNone (point.relocate 0 1)).symm.trans
        (Memory.execution_result_iff.mp result)
      cases impossible
    · exact .inr (edgeStoreProgress point step)
  | afterTransfer point =>
    exact .inr ⟨_, (closedPointTick point (edgeFinishJump point)).1⟩
  | finished point =>
    rcases sourceProgress safe reach with ⟨_, result⟩ | ⟨_, step⟩
    · exact .inl ⟨_, SSA.execution_result_iff.mpr ((edgeReturnResult point).trans (Memory.execution_result_iff.mp result))⟩
    · exact (edgeReturnNoStep point step).elim
  | exhausted _ target _ =>
    refine .inl ⟨.resourceExhausted, SSA.execution_result_iff.mpr ?_⟩
    unfold RegView.hostedResult RegView.terminalObservation
    rw [target]
    rfl

private theorem edgeRefines : Refinement edgeInput edgeOutput :=
  FiniteSimulation.refines fun safe =>
    { related := EdgeRelation
      initial := fun q start => by
        cases SSA.execution_initial_iff.mp start
        exact ⟨5, _, Memory.execution_initial_iff.mpr rfl, .entry⟩
      advance := edgeAdvance
      result := edgeResult
      progress := edgeProgress safe }

private inductive Fixture : Mem → Output → Prop where
  | destructure : Fixture destructureInput destructureOutput
  | residual : Fixture residualInput residualOutput
  | reconciledEdge : Fixture edgeInput edgeOutput

private theorem fixtureRenaming_refines {m : Mem} {s : Output} (fixture : Fixture m s) :
    Refinement m s := by
  cases fixture
  · exact destructureRefines
  · exact residualRefines
  · exact edgeRefines

private theorem fixtureSuccess {m : Mem} {s : Output}
    {body : FnId → MemoryBlock low → RenamingWitness EarlyTy low.literal → Prop}
    (fixture : Fixture m s) (witness : ProgramRenaming m s body)
    (origins : PreservesOrigins m.origins s.origins) (adds : ResidualAddsMatch m s)
    (mutability : s.mutableLocals = m.materializedMutableLocals) :
    edge.success m s :=
  ⟨structuralSuccess witness origins adds _ (fixtureRenaming_refines fixture), mutability⟩

theorem destructureSuccess : edge.inputInvariant destructureInput ∧
    edge.run destructureInput = .ok destructureOutput ∧ edge.outputInvariant destructureOutput ∧
    edge.success destructureInput destructureOutput :=
  ⟨destructureAdmitted, destructureBuilt.1, destructureBuilt.2,
    fixtureSuccess .destructure destructureWitness destructureOrigins destructureAdds rfl⟩

theorem residualSuccess : edge.inputInvariant residualInput ∧
    edge.run residualInput = .ok residualOutput ∧ edge.outputInvariant residualOutput ∧
    edge.success residualInput residualOutput :=
  ⟨residualAdmitted, residualBuilt.1, residualBuilt.2,
    fixtureSuccess .residual residualWitness residualOrigins residualAdds rfl⟩

theorem edgeSuccess : edge.inputInvariant edgeInput ∧
    edge.run edgeInput = .ok edgeOutput ∧ edge.outputInvariant edgeOutput ∧ edge.success edgeInput edgeOutput :=
  ⟨edgeAdmitted, edgeBuilt.1, edgeBuilt.2,
    fixtureSuccess .reconciledEdge edgeWitness edgeOrigins edgeAdds rfl⟩

end Execution

end ConcreteChecks.SSARenaming
