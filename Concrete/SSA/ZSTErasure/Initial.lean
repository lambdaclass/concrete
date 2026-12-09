import Concrete.SSA.ZSTErasure.Retained

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem entry_lookup {ssa : SSA lang profile} (formed : ssa.RegisterFormation (language := language)) :
    ∃ locals graph block, AList.lookup ssa.functions ssa.entry = some (locals, graph) ∧
      graph.blocks.toList.find? (·.id == graph.entry) = some block := by
  let normalized := (RegisterIR.ssa ssa).normalize
  have checked : normalized.Formed language := formed
  have someFunction := checked.2.2.2.2.2.1
  rcases found : AList.lookup ssa.functions ssa.entry with _ | ⟨locals, graph⟩
  · simp [normalized, RegisterIR.normalize, AList.lookup_map, found] at someFunction
  · have present := AList.lookup_mem found
    have row := checked.2.2.2.2.2.2.2.2.2.2 (ssa.entry, locals, normalizeSSAGraph graph)
      (List.mem_map_of_mem present)
    obtain ⟨_, _, _, _, _, ⟨entry, member, id, _⟩, _⟩ := row
    have normalizedBlocks : (normalizeSSAGraph graph).blocks = _ := rfl
    rw [normalizedBlocks] at member
    obtain ⟨original, inGraph, rfl⟩ := List.mem_map.mp member
    have entrySome : (graph.blocks.toList.find? (·.id == graph.entry)).isSome = true :=
      List.find?_isSome.mpr ⟨original, inGraph, by exact beq_iff_eq.mpr id⟩
    cases fetched : graph.blocks.toList.find? (·.id == graph.entry) with
    | none => simp [fetched] at entrySome
    | some block => exact ⟨locals, graph, block, rfl, fetched⟩

private theorem entryState_at_function {ssa : SSA lang profile} {locals graph}
    (functionFound : AList.lookup ssa.functions ssa.entry = some (locals, graph)) :
    ssa.regView.entryState.frame = ssa.entry ∧ ssa.regView.entryState.block = graph.entry := by
  have decodedGraph := Concrete.Memory.SSARenaming.registerGraph functionFound
  constructor
  · rfl
  · change ((ssa.regView.metaView.graphAt ssa.entry).map CFG.entry).getD ⟨0⟩ = graph.entry
    rw [decodedGraph]
    rfl

private theorem entryState_pc {ssa : SSA lang profile} {locals graph}
    (functionFound : AList.lookup ssa.functions ssa.entry = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == graph.entry) = some block) :
    ssa.regView.entryState.instruction = if block.params.isEmpty then 0 else block.body.length + 1 := by
  obtain ⟨entryFn, entryBlock⟩ := entryState_at_function functionFound
  have decodedGraph := Concrete.Memory.SSARenaming.registerGraph functionFound
  obtain ⟨decodedBody, _⟩ := registerView_block_lookup (q := ssa.regView.entryState)
    (entryFn.symm ▸ functionFound) (entryBlock.symm ▸ blockFound)
  rw [entryFn, entryBlock] at decodedBody
  have decodedFound :
      (graph.blocks.map (Concrete.Memory.SSARenaming.decodedHeader (graphBase locals graph))).find?
        (·.id == graph.entry) =
        some (Concrete.Memory.SSARenaming.decodedHeader (graphBase locals graph) block) := by
    rw [← Array.find?_toList, Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == graph.entry)).map _ = _
    rw [blockFound]
    rfl
  change (((ssa.regView.metaView.graphAt ssa.entry).bind (fun g => g.blocks.find?
      (·.id == ((ssa.regView.metaView.graphAt ssa.entry).map CFG.entry).getD ⟨0⟩))).map _ |>.getD 0) = _
  rw [decodedGraph]
  simp only [Option.map_some, Option.bind_some, Option.getD_some]
  rw [decodedFound]
  have metadataEntry : ssa.regView.metaView.entry = ssa.entry := rfl
  simp [Concrete.Memory.SSARenaming.decodedHeader, metadataEntry, decodedGraph, decodedBody]

/-- Source formation selects an actual entry block; source safety rules out an
entry requiring arguments. Erasure therefore starts at the projected empty frame
of that same function and block. -/
theorem erase_initial_image {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa) :
    ∃ locals graph block, AList.lookup ssa.functions ssa.entry = some (locals, graph) ∧
      graph.blocks.toList.find? (·.id == graph.entry) = some block ∧
      (erase certificate ssa).regView.entryState.toMemoryFrame =
        frameImage certificate locals graph block ssa.regView.entryState.toMemoryFrame := by
  obtain ⟨locals, graph, block, functionFound, blockFound⟩ := entry_lookup formed
  have sourcePC := entryState_pc functionFound blockFound
  obtain ⟨sourceFn, sourceBlock⟩ := entryState_at_function functionFound
  have noParams : block.params.isEmpty = true := by
    cases params : block.params.isEmpty
    · let entry := ssa.regView.entryState
      have initial : (SSA.Execution (language := language)).initial ssa entry := SSA.execution_initial_iff.mpr rfl
      have reached : (SSA.Execution (language := language)).finite ssa entry :=
        ⟨entry, initial, .nil _⟩
      have past : entry.instruction = block.body.length + 1 := by simpa [params] using sourcePC
      have noFetch : block.body[entry.instruction]? = none := List.getElem?_eq_none (by omega)
      have endPC := atEnd_of_safe_no_fetch reached safe rfl (sourceFn.symm ▸ functionFound)
        (sourceBlock.symm ▸ blockFound) noFetch
      omega

    · rfl
  let target := erase certificate ssa
  have transformed := erase_function_lookup (certificate := certificate) functionFound
  have targetFound :
      (graph.blocks.map (eraseBlock certificate ssa.entry)).toList.find? (·.id == graph.entry) =
        some (eraseBlock certificate ssa.entry block) := by
    rw [Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == graph.entry)).map _ = _
    rw [blockFound]
    rfl
  have targetPC := entryState_pc (ssa := target) transformed targetFound
  have sourceZero : ssa.regView.entryState.instruction = 0 := by simpa only [noParams, ↓reduceIte] using sourcePC
  have targetZero : target.regView.entryState.instruction = 0 := by simpa only [eraseBlock, noParams, ↓reduceIte] using targetPC
  obtain ⟨targetFn, targetBlock⟩ := entryState_at_function (ssa := target) transformed
  refine ⟨locals, graph, block, functionFound, blockFound, ?_⟩
  change (⟨target.regView.entryState.frame, target.regView.entryState.block,
    target.regView.entryState.instruction, [], [], [], [], [], [], []⟩ : MemoryFrame _) =
    ⟨ssa.regView.entryState.frame, ssa.regView.entryState.block,
      projectedPC (fun op => (owner certificate ssa.regView.entryState.frame op).isNone)
        block.body ssa.regView.entryState.instruction, [], [], [], [], [], [], []⟩
  rw [sourceFn, sourceBlock, sourceZero, targetFn, targetBlock, targetZero]
  rfl

/-- The execution's real entry states satisfy the same relation used for active
and suspended activations. No continuations or addresses exist at entry. -/
theorem erase_initial_renaming {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    (safe : ProgramSafe (SSA.Execution (language := language)) ssa) :
    RegisterRenaming certificate ssa ssa.regView.entryState (erase certificate ssa).regView.entryState := by
  obtain ⟨locals, graph, block, found, blockFound, image⟩ :=
    erase_initial_image (certificate := certificate) formed safe
  obtain ⟨fn, blockId⟩ := entryState_at_function found
  refine ⟨⟨⟨locals, graph, block, fn.symm ▸ found, blockId.symm ▸ blockFound, image⟩, ?_, ?_⟩,
    .nil, rfl, rfl, rfl, rfl, rfl⟩ <;>
  · intro row member
    exact (List.not_mem_nil member).elim

end Concrete.SSA.ZSTErasure
