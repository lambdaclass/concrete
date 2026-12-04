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

private def checkedEdgeOutput : Output :=
  (edge.run edgeInput).toOption.get (by rw [edgeBuilt.1]; rfl)

private def withoutOrigin (output : Output) : Output :=
  let functions := AList.map (fun (locals, graph) =>
    let blocks := graph.blocks.map fun block =>
      if block.id = ⟨0⟩ then {block with body := []} else block
    (locals, {graph with blocks})) output.functions
  {output with functions}

private def withRetypedLocal (output : Output) : Output :=
  let functions := AList.map (fun (locals, graph) =>
    let retyped := List.map (fun (root, ty) =>
      (root, if root = ⟨0⟩ then EarlyTy.scalar .bool else ty)) locals
    (retyped, graph)) output.functions
  {output with functions}

open Concrete.Memory.SSAStaticCheck in
theorem registeredStaticControls :
    checkStatic edgeInput checkedEdgeOutput = true ∧
    checkStatic edgeInput (withoutOrigin checkedEdgeOutput) = false ∧
    checkStatic edgeInput {checkedEdgeOutput with entry := ⟨mainFn.module, ⟨"other"⟩⟩} = false ∧
    checkStatic edgeInput (withRetypedLocal checkedEdgeOutput) = false ∧
    checkStatic edgeInput {checkedEdgeOutput with mutableLocals := []} = false ∧
    edge.refusal edgeInput staticRefusal := by
  refine ⟨by decide +kernel, by decide +kernel, by decide +kernel, by decide +kernel,
    by decide +kernel, Or.inr (Or.inl ⟨_, _, rfl⟩)⟩

#guard_msgs (drop info) in #print axioms checkedEdgeOutput.eq_1
#guard_msgs (drop info) in #print axioms withoutOrigin.eq_1
#guard_msgs (drop info) in #print axioms withRetypedLocal.eq_1

theorem destructureOrigins : PreservesOrigins destructureInput.origins destructureOutput.origins :=
  (buildSSA_static destructureBuilt.1).origins

theorem residualOrigins : PreservesOrigins residualInput.origins residualOutput.origins :=
  (buildSSA_static residualBuilt.1).origins

theorem edgeOrigins : PreservesOrigins edgeInput.origins edgeOutput.origins :=
  (buildSSA_static edgeBuilt.1).origins

private abbrev atInst (block idx : Nat) : Occurrence := ⟨mainFn, ⟨block⟩, .instruction idx⟩

private def residualPairs : List (Occurrence × Occurrence) :=
  [(atInst 0 1, atInst 0 0), (atInst 0 3, atInst 2 0)]

abbrev emptyRho : Rho EarlyTy low.literal := fun _ => none

abbrev continuationRho : Rho EarlyTy low.literal :=
  updateRho emptyRho ⟨0⟩ (some (regRead 2))


private abbrev firstNext : SSABlock low := residualGraph.blocks[3]
private abbrev firstEdge : CFGEdge (Sigma (SSARead EarlyTy low.literal)) := ⟨⟨2⟩, [regRead 0]⟩

theorem residualSupported : residualInput.SSAResidualChecksSupported = true := rfl

abbrev firstAddRho (withInit : Bool) : Rho EarlyTy low.literal :=
  if withInit then updateRho emptyRho ⟨0⟩ (some ⟨u8, .literal ⟨[7]⟩⟩) else emptyRho

-- The concrete transition controls pin the exact entry environment and
-- continuation states. The cross-pair control also reuses this guard with a
-- different source literal to exercise the operand check independently.
theorem firstRenamesWith (x y : UInt8) (withInit : Bool := false) :
    InstRenames.ResidualAdd (residualInputWith x y withInit) (residualOutputWith x y withInit)
      mainFn ⟨0⟩ (if withInit then 2 else 1) (firstAddRho withInit) (firstAddRho withInit)
      ⟨origin, checkedAdd (virtualByte 0) (literalByte x) (literalByte y)⟩ [] .u8 (virtualByte 0)
      ⟨0⟩ ⟨1⟩ (.literal ⟨[x]⟩) (.literal ⟨[y]⟩) (atInst 0 0) firstEdge firstNext ⟨2⟩ continuationRho := by
  refine ⟨?_,
    ⟨_, _, _, [], [], .mk ⟨_, .head _, rfl, rfl⟩, .literal, .literal, rfl⟩, (by cases withInit <;> with_unfolding_all rfl), ⟨rfl, ?_⟩, (by intro _ _ _ _ _ _ slot; cases slot; exact ⟨Nat.le_refl _, rfl⟩),
    ⟨rfl, rfl⟩, (by cases withInit <;> with_unfolding_all exact ⟨rfl, rfl, rfl, by decide⟩), by
      intro root ty reg binding
      cases withInit
      · cases binding
      · change (if root = ⟨0⟩ then some (⟨u8, .literal ⟨[7]⟩⟩ : Sigma (SSARead EarlyTy low.literal)) else none) = _ at binding
        split at binding <;> cases binding⟩
  · cases withInit <;> exact ⟨_, _, _, _, .head _, .head _, rfl, rfl, rfl⟩
  refine ⟨[], residualGraphWith x y withInit, (residualGraphWith x y withInit).blocks[1]'(by simp [residualGraphWith]), 0, rfl, .head _, rfl,
    .tail _ (.head _), rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩
  · change ([⟨5⟩, ⟨0⟩, ⟨1⟩, ⟨2⟩, ⟨3⟩, ⟨4⟩] : List BlockId).Nodup
    decide
  exact ⟨by decide, rfl, ⟨⟨1⟩, []⟩, (residualGraphWith x y withInit).blocks[2]'(by simp [residualGraphWith]), rfl, rfl,
    .tail _ (.tail _ (.head _)), rfl, rfl, rfl, rfl,
    .tail _ (.tail _ (.tail _ (.head _))), rfl, by change (⟨2⟩ : BlockId) ≠ ⟨1⟩; decide, rfl, 0, rfl, rfl⟩

abbrev firstRenames := firstRenamesWith 1 2

private abbrev residualMemoryGraph : MemoryGraph low := (residualInput.functions[0]'(by decide)).2.2
private abbrev residualMemoryBlock : MemoryBlock low := residualMemoryGraph.blocks[0]
private abbrev residualClasses := (AList.lookup residualInput.storage mainFn).getD []
private abbrev residualPlans := (Register.computeBlockPlans residualMemoryGraph).1

private def residualSuffix (guardIndex : Fin residualGraph.blocks.size)
    (extras : List (SSABlock low)) : Register.LoweredSegment slice0 :=
  let guard := residualGraph.blocks[guardIndex]
  ⟨guard.body, guard.ending, guard.boundaryOrigins, extras, 7, 5⟩

theorem firstProducedRenaming :
    ∃ loads lhs rhs sum flag occurrence edge next param resume,
      InstRenames.ResidualAdd residualInput residualOutput mainFn ⟨0⟩ 1 emptyRho emptyRho
        ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩
        loads .u8 (virtualByte 0) sum flag lhs rhs occurrence edge next param resume ∧
      occurrence = atInst 0 loads.length := by
  let extras := [residualGraph.blocks[2], residualGraph.blocks[3],
    residualGraph.blocks[4], residualGraph.blocks[5]]
  have lowered : Register.lowerInsts residualClasses residualMemoryGraph residualPlans mainFn ⟨0⟩ 1
      emptyRho (residualMemoryBlock.body.drop 1) residualMemoryBlock.ending 0 1 =
        .ok {residualSuffix ⟨1, by decide⟩ extras with boundaryOrigins := []} := by with_unfolding_all rfl
  have bounded : Register.Env.Below (slice := slice0) emptyRho 0 := by
    intro _ _ _ binding
    cases binding
  with_unfolding_all
    obtain ⟨loads, lhs, rhs, sum, flag, occurrence, edge, next, param, resume, rename, location⟩ :=
      buildSSA_residualRenamingAt residualBuilt.1
          (graph := residualMemoryGraph) (block := residualMemoryBlock) (offset := 1)
          (guard := residualGraph.blocks[1]) (prelude := []) (t := .u8)
          rfl (.head _) rfl ⟨_, .head _, rfl, rfl⟩ lowered bounded rfl rfl rfl rfl
          (by intro b member; exact List.mem_append_right [residualGraph.blocks[0], residualGraph.blocks[1]] member)
    exact ⟨loads, lhs, rhs, sum, flag, occurrence, edge, next, param, resume, rename,
      location.trans (by rw [List.length_nil, Nat.zero_add]; rfl)⟩

theorem secondProducedRenaming :
    ∃ loads lhs rhs sum flag occurrence edge next param resume,
      InstRenames.ResidualAdd residualInput residualOutput mainFn ⟨0⟩ 3 continuationRho continuationRho
        ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩
        loads .u8 (virtualByte 1) sum flag lhs rhs occurrence edge next param resume ∧
      occurrence = atInst 2 loads.length := by
  let extras := [residualGraph.blocks[4], residualGraph.blocks[5]]
  have lowered : Register.lowerInsts residualClasses residualMemoryGraph residualPlans mainFn ⟨0⟩ 3
      continuationRho (residualMemoryBlock.body.drop 3) residualMemoryBlock.ending 3 3 =
        .ok {residualSuffix ⟨3, by decide⟩ extras with boundaryOrigins := []} := by with_unfolding_all rfl
  have bounded : Register.Env.Below (slice := slice0) continuationRho 3 := by
    intro root ty reg binding
    change (if root = ⟨0⟩ then some (regRead 2) else none) = _ at binding
    split at binding <;> cases binding
    decide
  with_unfolding_all
    obtain ⟨loads, lhs, rhs, sum, flag, occurrence, edge, next, param, resume, rename, location⟩ :=
      buildSSA_residualRenamingAt residualBuilt.1
          (graph := residualMemoryGraph) (block := residualMemoryBlock) (offset := 3)
          (guard := residualGraph.blocks[3]) (prelude := []) (t := .u8)
          rfl (.head _) rfl ⟨_, .head _, rfl, rfl⟩ lowered bounded rfl rfl rfl rfl
          (by
            intro b member
            exact List.mem_append_right [residualGraph.blocks[0], residualGraph.blocks[1],
              residualGraph.blocks[2], residualGraph.blocks[3]] member)
    exact ⟨loads, lhs, rhs, sum, flag, occurrence, edge, next, param, resume, rename,
      location.trans (by rw [List.length_nil, Nat.zero_add]; rfl)⟩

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

private abbrev residualSource : MemoryBlock low :=
  (residualInput.functions[0]'(by decide)).2.2.blocks[0]'(by change 0 < 1; decide)

private theorem residualFixtureInstruction {idx inst}
    (fetched : residualSource.body[idx]? = some inst) :
    ReferenceInstructionRenames residualInput residualOutput mainFn ⟨0⟩ idx inst := by
  obtain ⟨program⟩ := buildSSA_programRenaming residualBuilt.1
  exact (program.renamingOf mainFn _ rfl residualSource (.head _)).2 idx inst fetched

private theorem firstGuard : CheckedAddPair residualInput residualOutput (atInst 0 1) (atInst 0 0) := by
  have structural := residualFixtureInstruction (idx := 1)
    (inst := ⟨origin, checkedAdd (virtualByte 0) (literalByte 1) (literalByte 2)⟩) rfl
  obtain ⟨_, _, _, _, _, _, _, _, _, _, occ, _, _, _, residual⟩ :=
    structural.residualAt ⟨_, .head _, rfl, rfl⟩
  have pair := residual.checkedAddPair
  have image := residualTargetInventory residual.guard.instructionAt
  rcases image with ⟨rfl, _⟩ | ⟨_, fetched⟩
  · exact pair
  · obtain ⟨l, r, _, _, _, shape, left, _, _⟩ := residual.operands
    cases shape
    rw [left.literalOperand] at fetched
    cases fetched

private theorem secondGuard : CheckedAddPair residualInput residualOutput (atInst 0 3) (atInst 2 0) := by
  have structural := residualFixtureInstruction (idx := 3)
    (inst := ⟨origin, checkedAdd (virtualByte 1) (.copy (virtualByte 0)) (literalByte 3)⟩) rfl
  obtain ⟨_, _, _, _, _, _, _, _, _, _, occ, _, _, _, residual⟩ :=
    structural.residualAt ⟨_, .head _, rfl, rfl⟩
  have pair := residual.checkedAddPair
  have image := residualTargetInventory residual.guard.instructionAt
  rcases image with ⟨_, fetched⟩ | ⟨rfl, _⟩
  · obtain ⟨l, r, _, _, _, shape, _, right, _⟩ := residual.operands
    cases shape
    rw [right.literalOperand] at fetched
    cases fetched
  · exact pair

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


-- The cross-pair uses the first guard from another producer run. Both
-- continuations bind the same sum register and carry no other values. Static
-- accounting cannot establish that the guard operands are the renamed source operands.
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

theorem destructureStructure : BuildsSSAWith destructureInput destructureOutput True := by
  obtain ⟨witness⟩ := buildSSA_programRenaming destructureBuilt.1
  exact structuralSuccess witness destructureOrigins destructureAdds True trivial

theorem residualStructure : BuildsSSAWith residualInput residualOutput True := by
  obtain ⟨witness⟩ := buildSSA_programRenaming residualBuilt.1
  exact structuralSuccess witness residualOrigins residualAdds True trivial

theorem edgeStructure : BuildsSSAWith edgeInput edgeOutput True := by
  obtain ⟨witness⟩ := buildSSA_programRenaming edgeBuilt.1
  exact structuralSuccess witness edgeOrigins edgeAdds True trivial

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
