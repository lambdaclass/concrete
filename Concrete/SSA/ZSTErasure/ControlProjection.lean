import Concrete.SSA.ZSTErasure.WriteProjection

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Memory.SSARenaming (paramSpace_of_live_or_virtual paramOutcomePoint decodedHeader)

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private def registerParamsAt (base : Nat) (registers : List (Sigma (SSAValue language.operands.Ty))) :
    List (Sigma (MemoryPlace language.operands.Ty)) :=
  registers.map fun dst => ⟨dst.1, BIR.register base dst.2⟩

/-- A sequence of retained register parameters preserves the same activation
and relates every successive saved value. No virtual parameter uses byte space. -/
theorem RegisterRenaming.registerParams {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (registers : List (Sigma (SSAValue language.operands.Ty)))
    (kept : ∀ r ∈ registers, r ∈ graphDefs graph ∧ r.2.id ∉ erasedRegisters certificate source.frame)
    (values : List language.operands.Val) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := registerParamsAt (graphBase locals graph) registers
    let dst := registerParamsAt (graphBase projectedLocals projected) registers
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.ParamOutcome src values source saved exhausting →
      ∃ saved', new.ParamOutcome dst values target saved' exhausting ∧
        RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.ParamOutcome dst values target saved' exhausting →
      ∃ saved, old.ParamOutcome src values source saved exhausting ∧
        RegisterRenaming certificate ssa saved saved') := by
  cases exhausting with
  | true =>
    have frame : target.frame = source.frame := by
      obtain ⟨_, _, _, _, _, image⟩ := related.frame.image
      simpa only [frameImage] using congrArg MemoryFrame.frame image
    dsimp only
    have left : ssa.regView.metaView.ParamSpaceFits (registerParamsAt (graphBase locals graph) registers) source := by
      apply paramSpace_of_live_or_virtual
      intro param member
      obtain ⟨r, listed, rfl⟩ := List.mem_map.mp member
      exact .inr (Concrete.Memory.SSARenaming.registerClass_of_def found (kept r listed).1)
    have right : (erase certificate ssa).regView.metaView.ParamSpaceFits
        (registerParamsAt (graphBase
          (locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1))
          {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}) registers) target := by
      apply paramSpace_of_live_or_virtual
      intro param member
      obtain ⟨r, listed, rfl⟩ := List.mem_map.mp member
      obtain ⟨defined, retained⟩ := kept r listed
      exact .inr (frame.symm ▸ (erase_keptRegister_metadata valid formed found defined retained).2.1)
    exact ⟨fun _ wrote => (left.not_exhausted wrote).elim, fun _ wrote => (right.not_exhausted wrote).elim⟩
  | false =>
    induction registers generalizing source target values with
    | nil =>
      constructor
      · intro _ ran
        cases ran
        exact ⟨target, .nil _, related⟩
      · intro _ ran
        cases ran
        exact ⟨source, .nil _, related⟩
    | cons register rest ih =>
      obtain ⟨ty, token⟩ := register
      have declaration := kept ⟨ty, token⟩ List.mem_cons_self
      constructor
      · intro _ ran
        cases ran with
        | @cons _ _ _ value tailValues _ _ _ _ _ _ opened wrote tail =>
          have first := Memory.WriteParams.cons opened wrote (.nil _)
          have matched := related.registerParam valid formed found declaration.1 declaration.2 value false
          obtain ⟨saved, replay, same⟩ := matched.1 _ first
          have frame := (paramOutcomePoint (mode := false) first).2.2.1
          have restProof := ih same (frame.symm ▸ found)
            (fun other mem => frame.symm ▸ kept other (List.mem_cons_of_mem _ mem)) tailValues
          simp only [frame] at restProof
          obtain ⟨next, finished, endpoint⟩ := restProof.1 _ tail
          cases replay with
          | cons opened' wrote' done =>
            cases done
            exact ⟨next, .cons opened' wrote' finished, endpoint⟩
      · intro _ ran
        cases ran with
        | @cons _ _ _ value tailValues _ _ _ _ _ _ opened wrote tail =>
          have first := Memory.WriteParams.cons opened wrote (.nil _)
          have matched := related.registerParam valid formed found declaration.1 declaration.2 value false
          obtain ⟨saved, replay, same⟩ := matched.2 _ first
          have frame := (paramOutcomePoint (mode := false) replay).2.2.1
          have restProof := ih same (frame.symm ▸ found)
            (fun other mem => frame.symm ▸ kept other (List.mem_cons_of_mem _ mem)) tailValues
          simp only [frame] at restProof
          obtain ⟨next, finished, endpoint⟩ := restProof.2 _ tail
          cases replay with
          | cons opened' wrote' done =>
            cases done
            exact ⟨next, .cons opened' wrote' finished, endpoint⟩


private theorem blockParameter_kept {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) {fn : FnId} {locals graph}
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (member : block ∈ graph.blocks.toList)
    {param : Sigma (SSAValue language.operands.Ty)} (parameter : param ∈ block.params) :
    param.2.id ∉ erasedRegisters certificate fn := by
  intro erased
  obtain ⟨component, filtered, erased⟩ := List.mem_flatMap.mp erased
  obtain ⟨included, frame⟩ := List.mem_filter.mp filtered
  obtain ⟨ls, cfg, _, source, _, checked⟩ := valid.1 component included
  rw [← eq_of_beq frame, source] at found
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found)
  exact ((checked.2.2.2.2.1 block member).1 param parameter) erased

/-- Changing blocks resets the related cursors and retains the active
activation's register namespace. -/
private theorem RegisterRenaming.relocate {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dst : BlockId) {block : SSABlock lang}
    (blockFound : graph.blocks.toList.find? (·.id == dst) = some block) :
    RegisterRenaming certificate ssa {source with block := dst, instruction := 0}
      {target with block := dst, instruction := 0} := by
  obtain ⟨ls, cfg, oldBlock, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  refine ⟨⟨⟨locals, graph, block, found, blockFound, ?_⟩, related.frame.addresses⟩, related.callers,
    related.bytes, related.ownership, related.nextAddressId, related.effects, related.exhausted⟩
  change ({target.toMemoryFrame with block := dst, instruction := 0} : MemoryFrame _) =
    frameImage certificate locals graph block {source.toMemoryFrame with block := dst, instruction := 0}
  simp only [image, frameImage]
  rfl

/-- Transfer along a retained edge reads the same ordered values and places
them in the same destination block's renamed parameters. -/
theorem RegisterRenaming.transfer {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (edge : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal)))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == edge.target) = some block)
    (declared : ∀ arg ∈ edge.arguments, ∀ reg, arg.2 = .value reg →
      ⟨arg.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let left := lowerEdge (graphBase locals graph) edge
    let right := lowerEdge (graphBase projectedLocals projected) edge
    (∀ after, ssa.regView.metaView.Transfer left source after exhausting →
      ∃ after', (erase certificate ssa).regView.metaView.Transfer right target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.metaView.Transfer right target after' exhausting →
      ∃ after, ssa.regView.metaView.Transfer left source after exhausting ∧
        RegisterRenaming certificate ssa after after') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  let left := lowerEdge base edge
  let right := lowerEdge base' edge
  change (∀ after, old.Transfer left source after exhausting →
      ∃ after', new.Transfer right target after' exhausting ∧ RegisterRenaming certificate ssa after after') ∧
    (∀ after', new.Transfer right target after' exhausting →
      ∃ after, old.Transfer left source after exhausting ∧ RegisterRenaming certificate ssa after after')
  have fr : target.frame = source.frame := by
    obtain ⟨_, _, _, _, _, image⟩ := related.frame.image
    simpa only [frameImage] using congrArg MemoryFrame.frame image
  have found' : AList.lookup (erase certificate ssa).functions target.frame = some (projectedLocals, projected) :=
    fr.symm ▸ erase_function_lookup found
  have blockFound' : projected.blocks.toList.find? (·.id == edge.target) =
      some (eraseBlock certificate source.frame block) := by
    change (graph.blocks.map (eraseBlock certificate source.frame)).toList.find? (·.id == edge.target) = _
    rw [Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == edge.target)).map _ = _
    rw [blockFound]
    rfl
  have oldBlock : old.blockAt {source with block := left.target} = some (decodedHeader base block) :=
    (registerView_block_lookup (q := {source with block := edge.target}) found blockFound).2
  have newBlock : new.blockAt {target with block := right.target} =
      some (decodedHeader base' (eraseBlock certificate source.frame block)) :=
    (registerView_block_lookup (q := {target with block := edge.target}) found' blockFound').2
  have read := related.readSSAOperands valid formed found edge.arguments declared
  have argsTypes : left.arguments.map Sigma.fst = right.arguments.map Sigma.fst := by
    simp [left, right, lowerEdge, List.map_map, BIR.operand, Function.comp_def]
  have params₁ : (decodedHeader base block).params = registerParamsAt base block.params := rfl
  have params₂ : (decodedHeader base' (eraseBlock certificate source.frame block)).params =
      registerParamsAt base' block.params := rfl
  have paramTypes : (registerParamsAt base block.params).map Sigma.fst =
      (registerParamsAt base' block.params).map Sigma.fst := by
    simp [registerParamsAt, List.map_map, Function.comp_def]
  have inGraph := List.mem_of_find?_eq_some blockFound
  have kept : ∀ r ∈ block.params, r ∈ graphDefs graph ∧ r.2.id ∉ erasedRegisters certificate source.frame :=
    fun r mem => ⟨List.mem_flatMap.mpr ⟨block, inGraph, List.mem_append_left _ mem⟩,
      blockParameter_kept valid found inGraph mem⟩
  have transfer {values : List language.operands.Val} {p q : MemoryRegisters language profile}
      (readRun : old.readOperands left.arguments source = some (values, p))
      (image : RegisterRenaming certificate ssa p q) :=
    let frame := (Memory.readOperands_frame readRun).frame
    let relocated := image.relocate (frame.symm ▸ found) edge.target blockFound
    relocated.registerParams valid formed (frame.symm ▸ found) block.params
      (fun r member => frame.symm ▸ kept r member) values exhausting
  constructor
  · intro after ran
    obtain ⟨vals, p, chosen, readRun, chosenBlock, types, placed⟩ := ran
    rw [oldBlock] at chosenBlock
    cases Option.some.inj chosenBlock
    obtain ⟨q, rr, image⟩ := read.forward readRun
    have outcomes := transfer readRun image
    dsimp only at outcomes
    simp only [(Memory.readOperands_frame readRun).frame] at outcomes placed
    obtain ⟨after', ran', endImage⟩ := outcomes.1 _ placed
    exact ⟨after', ⟨vals, q, _, rr, newBlock, argsTypes.symm.trans
      (types.trans ((congrArg (List.map Sigma.fst) params₁).trans
        (paramTypes.trans (congrArg (List.map Sigma.fst) params₂).symm))), ran'⟩, endImage⟩
  · intro after ran
    obtain ⟨vals, q, chosen, readRun, chosenBlock, types, placed⟩ := ran
    rw [newBlock] at chosenBlock
    cases Option.some.inj chosenBlock
    obtain ⟨p, rr, image⟩ := read.backward readRun
    have outcomes := transfer rr image
    dsimp only at outcomes
    simp only [(Memory.readOperands_frame rr).frame] at outcomes
    obtain ⟨after', ran', endImage⟩ := outcomes.2 _ placed
    exact ⟨after', ⟨vals, p, _, rr, oldBlock, argsTypes.trans
      (types.trans ((congrArg (List.map Sigma.fst) params₂).trans
        (paramTypes.symm.trans (congrArg (List.map Sigma.fst) params₁).symm))),
      by simpa only [(Memory.readOperands_frame rr).frame, params₁, left, lowerEdge] using ran'⟩, endImage⟩


private theorem edge_block_of_formed {ssa : SSA lang profile} {fn : FnId} {locals graph}
    (formed : ssa.RegisterFormation (language := language))
    (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {edge : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal))}
    (successor : edge ∈ (RegTerminator.ofSSA block.ending).successors) :
    ∃ destination, graph.blocks.toList.find? (·.id == edge.target) = some destination := by
  have checked : (RegisterIR.ssa ssa).normalize.Formed language := formed
  have graphCheck := checked.2.2.2.2.2.2.2.2.2.2
    (fn, locals, normalizeSSAGraph graph) (List.mem_map_of_mem (AList.lookup_mem found))
  obtain ⟨_, _, _, _, _, _, _, _, blocks⟩ := graphCheck
  have blockCheck := blocks _ (List.mem_map_of_mem inGraph)
  obtain ⟨destination, member, id, _⟩ := blockCheck.1 edge successor
  simp only [normalizeSSAGraph] at member
  obtain ⟨original, originalMember, eq⟩ := List.mem_map.mp member
  subst destination
  have someBlock : (graph.blocks.toList.find? (·.id == edge.target)).isSome = true :=
    List.find?_isSome.mpr ⟨original, originalMember, beq_iff_eq.mpr id⟩
  exact Option.isSome_iff_exists.mp someBlock

private theorem edge_declarations {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {edge : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal))}
    (successor : edge ∈ (RegTerminator.ofSSA block.ending).successors) :
    ∀ arg ∈ edge.arguments, ∀ reg, arg.2 = .value reg →
      ⟨arg.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate fn := by
  intro arg member token defined
  obtain ⟨ty, read⟩ := arg
  change read = .value token at defined
  rw [defined] at member
  apply retained_terminator_use valid formed found inGraph
  apply List.mem_filterMap.mpr
  refine ⟨⟨ty, .value token⟩, ?_, rfl⟩
  generalize RegTerminator.ofSSA block.ending = terminator at successor ⊢
  cases terminator with
  | jump dest =>
    simp only [RegTerminator.successors, List.mem_singleton] at successor
    subst edge
    exact member
  | branch test yes no =>
    rcases List.mem_cons.mp successor with eq | inNo
    · subst edge
      exact List.mem_cons_of_mem _ (List.mem_append_left _ member)
    · have eq := List.mem_singleton.mp inNo
      subst edge
      exact List.mem_cons_of_mem _ (List.mem_append_right _ member)
  | ret | trapOk | invalid => cases successor

/-- Both unconditional and conditional transfers use the same edge proof.
The selected edge's declaration and parameter block come from formation. -/
theorem RegisterRenaming.controlEdge {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    (edge : CFGEdge (Sigma (SSARead language.operands.Ty lang.literal)))
    (successor : edge ∈ (RegTerminator.ofSSA block.ending).successors) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let left := lowerEdge (graphBase locals graph) edge
    let right := lowerEdge (graphBase projectedLocals projected) edge
    (∀ after, ssa.regView.metaView.Transfer left source after exhausting →
      ∃ after', (erase certificate ssa).regView.metaView.Transfer right target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.metaView.Transfer right target after' exhausting →
      ∃ after, ssa.regView.metaView.Transfer left source after exhausting ∧
        RegisterRenaming certificate ssa after after') := by
  obtain ⟨_, destination⟩ := edge_block_of_formed formed found inGraph successor
  exact related.transfer valid formed found edge destination
    (edge_declarations valid formed found inGraph successor) exhausting

/-- The decoded conditional test has the same value on each side and selects
the same edge, which transports the entire parameter placement. -/
theorem RegisterRenaming.controlBranch {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {test : SSARead _ lang.literal lang.bool} {yes no}
    (ending : block.ending = .branch test yes no) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let left := lowerSSATerm (graphBase locals graph) block.ending
    let right := lowerSSATerm (graphBase projectedLocals projected) block.ending
    (∀ after, ssa.regView.metaView.ControlStep source after left exhausting →
      ∃ after', (erase certificate ssa).regView.metaView.ControlStep target after' right exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.metaView.ControlStep target after' right exhausting →
      ∃ after, ssa.regView.metaView.ControlStep source after left exhausting ∧
        RegisterRenaming certificate ssa after after') := by
  have declaration : ∀ reg, test = .value reg →
      ⟨lang.bool, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame := by
    intro reg eq
    apply retained_terminator_use valid formed found inGraph
    rw [ending, eq]
    exact List.mem_filterMap.mpr ⟨⟨lang.bool, .value reg⟩, List.mem_cons_self, rfl⟩
  have read := related.readSSA valid formed found test declaration
  have goes (flag : Bool) : (if flag then yes else no) ∈ (RegTerminator.ofSSA block.ending).successors := by
    rw [ending]
    cases flag <;> simp [RegTerminator.ofSSA, RegTerminator.successors]
  have transfer {value : language.operands.Val} {p q : MemoryRegisters language profile}
      (readRun : ssa.regView.metaView.readValue source (BIR.registerRead (graphBase locals graph) test) =
        some (value, p)) (image : RegisterRenaming certificate ssa p q) (flag : Bool) :=
    let atFunction := (Memory.readValue_frame readRun).frame
    image.controlEdge valid formed (atFunction.symm ▸ found) inGraph _ (goes flag) exhausting
  simp only [ending, lowerSSATerm, Memory.ControlStep]
  constructor
  · intro after ran
    obtain ⟨value, readState, flag, tested, decision, took⟩ := ran
    obtain ⟨other, replay, image⟩ := read.forward tested
    have moves := transfer tested image flag
    simp only [(Memory.readValue_frame tested).frame] at moves
    cases flag <;> simp only [Bool.false_eq_true, ↓reduceIte] at took moves ⊢
    · obtain ⟨next, takes, endpoint⟩ := moves.1 _ took
      exact ⟨next, ⟨value, other, false, replay, decision, takes⟩, endpoint⟩
    · obtain ⟨next, takes, endpoint⟩ := moves.1 _ took
      exact ⟨next, ⟨value, other, true, replay, decision, takes⟩, endpoint⟩
  · intro after ran
    obtain ⟨value, readState, flag, tested, decision, took⟩ := ran
    obtain ⟨other, replay, image⟩ := read.backward tested
    have moves := transfer replay image flag
    simp only [(Memory.readValue_frame replay).frame] at moves
    cases flag <;> simp only [Bool.false_eq_true, ↓reduceIte] at took moves ⊢
    · obtain ⟨next, takes, endpoint⟩ := moves.2 _ took
      exact ⟨next, ⟨value, other, false, replay, decision, takes⟩, endpoint⟩
    · obtain ⟨next, takes, endpoint⟩ := moves.2 _ took
      exact ⟨next, ⟨value, other, true, replay, decision, takes⟩, endpoint⟩


/-- After the retained body, the real register views execute the same jump
or branch and relate the resulting activation at the destination block. -/
theorem RegisterRenaming.controlFlowOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    (atEnd : source.instruction = block.body.length)
    (flow : (∃ edge, block.ending = .jump edge) ∨ (∃ test yes no, block.ending = .branch test yes no))
    (exhausting : Bool) :
    (∀ after, ssa.regView.StepOutcome source after exhausting →
      ∃ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting →
      ∃ after, ssa.regView.StepOutcome source after exhausting ∧ RegisterRenaming certificate ssa after after') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  let targetBlock := eraseBlock certificate source.frame block
  obtain ⟨ls, cfg, blk, found', blockFound', image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  change graph.blocks.toList.find? (·.id == source.block) = some blk at blockFound'
  rw [blockFound] at blockFound'
  cases Option.some.inj blockFound'
  have frame : target.frame = source.frame := by simpa only [frameImage] using congrArg MemoryFrame.frame image
  have blockId : target.block = source.block := by simpa only [frameImage] using congrArg MemoryFrame.block image
  have pc := congrArg MemoryFrame.instruction image
  have atEnd' : target.instruction = targetBlock.body.length := by
    change target.instruction = projectedPC (fun op => (owner certificate source.frame op).isNone)
      block.body source.instruction at pc
    rw [pc, atEnd]
    exact projectedPC_end _ _
  have foundTarget : AList.lookup (erase certificate ssa).functions target.frame = some (projectedLocals, projected) :=
    frame.symm ▸ erase_function_lookup found
  have blockTarget : projected.blocks.toList.find? (·.id == target.block) = some targetBlock := by
    rw [blockId]
    change (graph.blocks.map (eraseBlock certificate source.frame)).toList.find? (·.id == source.block) = _
    rw [Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == source.block)).map _ = _
    rw [blockFound]
    rfl
  obtain ⟨body, header⟩ := registerView_block_lookup found blockFound
  obtain ⟨body', header'⟩ := registerView_block_lookup foundTarget blockTarget
  have old (after) : ssa.regView.StepOutcome source after exhausting ↔
      ssa.regView.metaView.ControlStep source after (lowerSSATerm base block.ending) exhausting := by
    simp [RegView.StepOutcome, body, header, atEnd, base]
    rfl
  have new (after) : (erase certificate ssa).regView.StepOutcome target after exhausting ↔
      (erase certificate ssa).regView.metaView.ControlStep target after (lowerSSATerm base' block.ending) exhausting := by
    simp [RegView.StepOutcome, body', header', atEnd', base', targetBlock, eraseBlock]
    rfl
  have inGraph := List.mem_of_find?_eq_some blockFound
  have localStep :
      (∀ after, ssa.regView.metaView.ControlStep source after (lowerSSATerm base block.ending) exhausting →
        ∃ after', (erase certificate ssa).regView.metaView.ControlStep target after'
          (lowerSSATerm base' block.ending) exhausting ∧ RegisterRenaming certificate ssa after after') ∧
      (∀ after', (erase certificate ssa).regView.metaView.ControlStep target after'
          (lowerSSATerm base' block.ending) exhausting →
        ∃ after, ssa.regView.metaView.ControlStep source after (lowerSSATerm base block.ending) exhausting ∧
          RegisterRenaming certificate ssa after after') := by
    rcases flow with ⟨edge, jump⟩ | ⟨test, yes, no, branch⟩
    · have runs := related.controlEdge valid formed found inGraph edge
        (by simp [jump, RegTerminator.ofSSA, RegTerminator.successors]) exhausting
      simpa only [jump, lowerSSATerm, Memory.ControlStep, base, base'] using runs
    · exact related.controlBranch valid formed found inGraph branch exhausting
  constructor
  · intro after step
    obtain ⟨after', ran, same⟩ := localStep.1 _ ((old after).mp step)
    exact ⟨after', (new after').mpr ran, same⟩
  · intro after step
    obtain ⟨after', ran, same⟩ := localStep.2 _ ((new after).mp step)
    exact ⟨after', (old after').mpr ran, same⟩

end Concrete.SSA.ZSTErasure
