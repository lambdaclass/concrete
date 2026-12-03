import Concrete.Memory.SSARenamingSteps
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

abbrev mainFn := base.entry
def emptyId : DeclId := ⟨mainFn.module, ⟨"Empty"⟩⟩
abbrev emptyTy : EarlyTy := .nominal emptyId
abbrev emptyPlace : MemoryPlace EarlyTy emptyTy := ⟨⟨⟨0⟩, []⟩, .materialized⟩
abbrev ret42 : MemoryTerm low := .ret (some ⟨u8, .literal ⟨[42]⟩⟩)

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

abbrev virtualByte (id : Nat) : MemoryPlace EarlyTy u8 := ⟨⟨⟨id⟩, []⟩, .virtual⟩
abbrev literalByte (n : UInt8) : MemoryRead EarlyTy low.literal u8 := .literal ⟨[n]⟩

def checkedAdd (dst : MemoryPlace EarlyTy u8) (lhs rhs : MemoryRead EarlyTy low.literal u8) :
    MemoryInst low :=
  .op (opcode := .arithmetic (.plain .add)) (types := [u8, u8])
    dst () (.cons lhs (.cons rhs .nil)) [⟨0, .overflow, .residual⟩] []

def residualInputWith (x y : UInt8) (withInit : Bool := false) : Mem :=
  let body : List (LocatedOp (MemoryInst low)) :=
    [⟨origin, .beginLifetime ⟨0⟩⟩] ++
    (if withInit then [⟨origin, .bind (virtualByte 0) (literalByte 7)⟩] else []) ++
    [⟨origin, checkedAdd (virtualByte 0) (literalByte x) (literalByte y)⟩,
     ⟨origin, .beginLifetime ⟨1⟩⟩, ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩]
  { project := base.project, entry := mainFn, signatures := base.signatures
    functions := [(mainFn, [(⟨0⟩, u8), (⟨1⟩, u8)],
      ⟨⟨0⟩, #[⟨⟨0⟩, [], body, .ret (some ⟨u8, .copy (virtualByte 1)⟩), []⟩]⟩)]
    layouts := [(mainFn, [])], storage := [(mainFn, [(⟨0⟩, .virtual), (⟨1⟩, .virtual)])] }

abbrev residualInput : Mem := residualInputWith 1 2

abbrev bytePlace (id : Nat) : MemoryPlace EarlyTy u8 :=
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

private def residualGraphWith (x y : UInt8) (withInit : Bool := false) : SSAGraph low := ⟨⟨5⟩, #[
  ⟨⟨5⟩, [], [], jump 0, []⟩,
  ⟨⟨0⟩, [], [.located origin (.addWithOverflow .u8 (.reg ⟨0⟩) (.reg ⟨1⟩)
      (.literal ⟨[x]⟩) (.literal ⟨[y]⟩))],
    .branch (.value ⟨1⟩) ⟨⟨1⟩, []⟩ ⟨⟨2⟩, [regRead 0]⟩, (if withInit then [origin, origin] else [origin])⟩,
  ⟨⟨1⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨2⟩, [regParam 2], [.located origin (.addWithOverflow .u8 (.reg ⟨3⟩) (.reg ⟨4⟩)
      (.value ⟨2⟩) (.literal ⟨[3]⟩))],
    .branch (.value ⟨4⟩) ⟨⟨3⟩, []⟩ ⟨⟨4⟩, [regRead 3, regRead 2]⟩, [origin]⟩,
  ⟨⟨3⟩, [], [], .trap .overflow origin, []⟩,
  ⟨⟨4⟩, [regParam 5, regParam 6], [], .ret (some (regRead 5)), []⟩]⟩

private abbrev residualGraph := residualGraphWith 1 2

def residualOutputWith (x y : UInt8) (withInit : Bool := false) : Output :=
  Register.candidate (residualInputWith x y withInit) [(mainFn, [], residualGraphWith x y withInit)]

abbrev residualOutput : Output := residualOutputWith 1 2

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

abbrev emptyRho : Rho EarlyTy low.literal := fun _ => none

abbrev continuationRho : Rho EarlyTy low.literal :=
  updateRho emptyRho ⟨0⟩ (some (regRead 2))

private abbrev finalRho : Rho EarlyTy low.literal :=
  updateRho (updateRho emptyRho ⟨0⟩ (some (regRead 6))) ⟨1⟩ (some (regRead 5))

private abbrev firstNext : SSABlock low := residualGraph.blocks[3]
private abbrev secondNext : SSABlock low := residualGraph.blocks[5]
private abbrev firstEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨2⟩, [regRead 0]⟩
private abbrev secondEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨4⟩, [regRead 3, regRead 2]⟩

theorem residualSupported : residualInput.SSAResidualChecksSupported = true := rfl

abbrev firstAddRho (withInit : Bool) : Rho EarlyTy low.literal :=
  if withInit then updateRho emptyRho ⟨0⟩ (some ⟨u8, .literal ⟨[7]⟩⟩) else emptyRho

theorem firstRenamesWith (x y : UInt8) (withInit : Bool := false) :
    InstRenames.ResidualAdd (residualInputWith x y withInit) (residualOutputWith x y withInit)
      mainFn ⟨0⟩ (if withInit then 2 else 1) (firstAddRho withInit) (firstAddRho withInit)
      ⟨origin, checkedAdd (virtualByte 0) (literalByte x) (literalByte y)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[x]⟩) (.literal ⟨[y]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ continuationRho := by
  refine ⟨?_,
    ⟨_, _, _, [], [], .mk ⟨_, .head _, rfl, rfl⟩, .literal, .literal, rfl⟩, (by cases withInit <;> with_unfolding_all rfl), ⟨rfl, ?_⟩, (by intro _ _ _ _ _ _ slot; cases slot; exact ⟨Nat.le_refl _, rfl⟩),
    ⟨rfl, rfl⟩, (by cases withInit <;> with_unfolding_all exact ⟨rfl, rfl, rfl, by decide⟩)⟩
  · cases withInit <;> exact ⟨_, _, _, _, .head _, .head _, rfl, rfl, rfl⟩
  refine ⟨[], residualGraphWith x y withInit, (residualGraphWith x y withInit).blocks[1]'(by simp [residualGraphWith]), 0, rfl, .head _, rfl,
    .tail _ (.head _), rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩
  · change ([⟨5⟩, ⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩, ⟨4⟩] : List BlockId).Nodup
    decide
  exact ⟨by decide, rfl, ⟨⟨1⟩, []⟩, (residualGraphWith x y withInit).blocks[2]'(by simp [residualGraphWith]), rfl, rfl,
    .tail _ (.tail _ (.head _)), rfl, rfl, rfl, rfl,
    .tail _ (.tail _ (.tail _ (.head _))), rfl, by change (⟨2⟩ : BlockId) ≠ ⟨1⟩; decide, rfl, 0, rfl, rfl⟩

abbrev firstRenames := firstRenamesWith 1 2

theorem secondRenames :
    InstRenames.ResidualAdd residualInput residualOutput mainFn ⟨0⟩ 3
      continuationRho continuationRho
      ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩ [] .u8 (virtualByte 1)
      ⟨3⟩ ⟨4⟩ (.value ⟨2⟩) (.literal ⟨[3]⟩) (atInst 2 0) secondEdge secondNext ⟨5⟩ finalRho := by
  refine ⟨⟨_, _, _, 3, .head _, .head _, rfl, rfl, rfl⟩,
    ⟨_, _, _, [], [], .mk ⟨_, .head _, rfl, rfl⟩, .virtualCopy rfl, .literal, rfl⟩, residualSupported, ⟨rfl, ?_⟩,
    (by intro _ _ _ _ _ _ slot; cases slot; exact ⟨Nat.le_refl _, rfl⟩), ⟨rfl, rfl⟩, (by with_unfolding_all exact ⟨rfl, rfl, rfl, by decide⟩)⟩
  refine ⟨[], residualGraph, residualGraph.blocks[3], 0, rfl, .head _, rfl,
    .tail _ (.tail _ (.tail _ (.head _))), rfl, rfl, rfl, rfl, rfl, buildSSA_blockIdsNodup residualBuilt.1 (.head _), ?_⟩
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
     (atInst 0 1, ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩),
     (atInst 0 2, ⟨origin, .beginLifetime ⟨1⟩⟩),
     (atInst 0 3, ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩)] at h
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
    InstRenames.ResidualAdd residualInput residualOutput fn m.id 1
      (w.entryRho m.id) (w.entryRho m.id)
      ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ continuationRho ∧
    InstRenames.ResidualAdd residualInput residualOutput fn m.id 3
      continuationRho continuationRho
      ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩ [] .u8 (virtualByte 1)
      ⟨3⟩ ⟨4⟩ (.value ⟨2⟩) (.literal ⟨[3]⟩) (atInst 2 0) secondEdge secondNext ⟨5⟩ finalRho

def residualWitness : ProgramRenaming (language := L) residualInput residualOutput ResidualBody := by
  apply oneFunctionWitness rfl rfl ⟨rfl, rfl, rfl, rfl, rfl⟩ residualFrame
  intro b member
  change b ∈ [_] at member
  cases List.mem_singleton.mp member
  with_unfolding_all
    exact ⟨residualGraph.blocks[1], ⟨rfl, rfl, rfl⟩,
      ⟨_, _, _, rfl, rfl, rfl, by decide, rfl⟩, rfl, firstRenames, secondRenames⟩

-- The cross-pair uses the first guard from another producer run. Both
-- continuations bind the same sum register and carry no other values.
private abbrev wrongOutput := residualOutputWith 4 2
private abbrev wrongNext : SSABlock low := (residualGraphWith 4 2).blocks[3]
private abbrev wrongSource : LocatedOp (MemoryInst low) :=
  ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩

theorem wrongGuardBuilt : edge.run (residualInputWith 4 2) = .ok wrongOutput := by
  with_unfolding_all rfl

theorem wrongGuardStillHasPairShape :
    CheckedAddPair residualInput wrongOutput (atInst 0 1) (atInst 0 0) := by
  obtain ⟨_, _, _, _, _, source, _, _, _⟩ := firstRenames.operands
  exact ⟨rfl, origin, .u8, .inl ⟨_, firstRenames.sourceAt, source.isResidualPlainAdd,
    (firstRenamesWith 4 2).guard.guardAt⟩⟩

theorem wrongGuardDestination :
    ResidualDestination (language := L) (lang := low) origin (t := .u8) (virtualByte 0) wrongNext ⟨2⟩ continuationRho :=
  (firstRenamesWith 4 2).destination

theorem wrongGuardContinuation :
    ResidualAddContinuation residualInput mainFn emptyRho (t := .u8) (virtualByte 0)
      ⟨0⟩ ⟨2⟩ firstEdge wrongNext continuationRho :=
  (firstRenamesWith 4 2).continuation

/-- Keep every field of the full relation, allowing independent operands
in the source read derivation and the fetched target guard. -/
def UnlinkedResidualAdd (lhs rhs : SSARead EarlyTy low.literal u8) : Prop :=
  residualInput.InstructionAt (atInst 0 1) wrongSource ∧
  ResidualAddOperands (slice := slice0) mainFn ⟨0⟩ 1 emptyRho emptyRho
    wrongSource.instruction [] .u8 (virtualByte 0) lhs rhs ∧
  residualInput.SSAResidualChecksSupported = true ∧
  (∃ fetchedLhs fetchedRhs, ResidualGuard (language := L) wrongOutput mainFn origin .u8
    ⟨0⟩ ⟨1⟩ fetchedLhs fetchedRhs (atInst 0 0) firstEdge wrongNext ⟨2⟩) ∧
  ResidualDestination (language := L) (lang := low) origin (t := .u8) (virtualByte 0) wrongNext ⟨2⟩ continuationRho ∧
  ResidualAddContinuation residualInput mainFn emptyRho (t := .u8) (virtualByte 0)
    ⟨0⟩ ⟨2⟩ firstEdge wrongNext continuationRho

theorem wrongGuardAdmittedWithoutLink :
    UnlinkedResidualAdd (.literal ⟨[1]⟩) (.literal ⟨[2]⟩) :=
  ⟨firstRenames.sourceAt, firstRenames.operands, firstRenames.checks,
    ⟨_, _, (firstRenamesWith 4 2).guard⟩, wrongGuardDestination, wrongGuardContinuation⟩

theorem wrongGuardRefused (lhs rhs : SSARead EarlyTy low.literal u8) :
    ¬ InstRenames.ResidualAdd residualInput wrongOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
      wrongSource [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ lhs rhs (atInst 0 0) firstEdge wrongNext ⟨2⟩ continuationRho := by
  intro rename
  obtain ⟨l, r, _, _, _, source, left, right, _⟩ := rename.operands
  cases source with
  | mk _ =>
    change ReadRenames _ _ (.literal _) _ _ _ at left
    change ReadRenames _ _ (.literal _) _ _ _ at right
    cases left
    cases right
    obtain ⟨locals, graph, block, idx, found, _, lookup, _, _, slot, _, inst, _, _, _⟩ := rename.guard.stored
    have pair : ([], residualGraphWith 4 2) = (locals, graph) := Option.some.inj found
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj pair
    have selected : (residualGraphWith 4 2).blocks[1] = block := Option.some.inj lookup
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


theorem structuralSuccess {m : Mem} {s : Output}
    {body : FnId → MemoryBlock low → RenamingWitness EarlyTy low.literal → Prop}
    (w : ProgramRenaming m s body) (origins : PreservesOrigins m.origins s.origins)
    (adds : ResidualAddsMatch m s) (post : Prop) (h : post) : BuildsSSAWith m s post :=
  ⟨w.header.1, w.header.2.1, w.header.2.2.1, w.header.2.2.2, origins, adds, h⟩

abbrev Refinement (m : Mem) (s : Output) :=
  BehaviorRefinement (Interfaces.Memory.Execution (language := L)) (SSA.Execution (language := L))
    (Interfaces.Memory.Execution (language := L)).result (SSA.Execution (language := L)).result m s

theorem destructureAdmitted : edge.inputInvariant destructureInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem residualAdmitted : edge.inputInvariant residualInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem edgeAdmitted : edge.inputInvariant edgeInput := by
  letI := L.typeDecidableEq
  exact (Concrete.Memory.checkHandoff_iff (language := L) _).mp (by decide +kernel)

theorem destructureStructure : BuildsSSAWith destructureInput destructureOutput True :=
  structuralSuccess destructureWitness destructureOrigins destructureAdds True trivial

theorem residualStructure : BuildsSSAWith residualInput residualOutput True :=
  structuralSuccess residualWitness residualOrigins residualAdds True trivial

theorem edgeStructure : BuildsSSAWith edgeInput edgeOutput True :=
  structuralSuccess edgeWitness edgeOrigins edgeAdds True trivial

private abbrev EdgeState := MemoryRegisters L profile
abbrev edgeView := edgeOutput.regView (language := L)

private def reserveByte (s : EdgeState) (root : PlaceId) (base : Nat) : EdgeState :=
  let ptr : ConcreteSpec.Core.Mem.Ptr := ⟨⟨0⟩, base, some ⟨s.bytes.next⟩⟩
  {s with live := root :: s.live, materialized := (root, ⟨ptr, 1, 1⟩) :: s.materialized
          bytes := ⟨(⟨s.bytes.next⟩, ConcreteSpec.Core.Mem.candidate ⟨0⟩ base 1 1) :: s.bytes.blocks,
            s.bytes.next + 1⟩}

def headState : EdgeState := {edgeView.entryState with block := ⟨0⟩}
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


end ConcreteChecks.SSARenaming
