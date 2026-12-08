import Concrete.SSA.ZSTErasure.AddressProjection
import Concrete.SSA.ZSTErasure.WriteProjection

namespace Concrete.SSA.ZSTErasure

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}

private theorem typedArgs_ssaReads {types : List language.operands.Ty}
    (args : Args (SSARead _ lang.literal) types) :
    Concrete.Memory.SSARenaming.typedArgs args = args.ssaReads := by
  induction args with
  | nil => rfl
  | cons arg rest ih => simp only [Concrete.Memory.SSARenaming.typedArgs, Args.ssaReads, ih]

private theorem pairedRead {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {a b : Option (List language.operands.Val × MemoryRegisters language profile)}
    (related : ReadRenaming certificate ssa a b)
    {vs state} (ran : a = some (vs, state)) :
    ∃ state', b = some (vs, state') ∧ RegisterRenaming certificate ssa state state' := by
  rw [ran] at related
  cases b with
  | none => exact (show False from related).elim
  | some other =>
    obtain ⟨vs', state'⟩ := other
    obtain ⟨rfl, after⟩ := (show vs = vs' ∧ RegisterRenaming certificate ssa state state' from related)
    exact ⟨state', rfl, after⟩

private theorem preparePosition (q : MemoryRegisters language profile)
    (operands : List (Sigma (MemoryPlace language.operands.Ty))) :
    let ready := Memory.prepareAddresses q operands
    ready.frame = q.frame ∧ ready.block = q.block ∧ ready.instruction = q.instruction := by
  induction operands generalizing q with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | cons address rest ih =>
    unfold Memory.prepareAddresses
    rw [List.foldl_cons]
    by_cases found : (q.addressIds.lookup address.2.logical.root).isSome = true <;>
      simp only [found] <;> exact ih _

/-- A retained operation with a register destination transports both the
operand reads and the resolved addresses, runs the same evaluator, installs
the resulting store, writes the destination, and advances with its effects. -/
theorem RegisterRenaming.registerOpStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {reg : SSAValue _ ty}
    {opcode types} {impl : lang.operation opcode types ty}
    {args : Args (SSARead _ lang.literal) types} {checks : List OperationCheck}
    {addresses : List (Sigma (Place language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.op (.reg reg) impl args checks addresses)))
    (retained : owner certificate source.frame (.located origin (.op (.reg reg) impl args checks addresses) : SSAOp lang) = none)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let inst := SSAInst.op (.reg reg) impl args checks addresses
    let sourceStep (after : MemoryRegisters language profile) :=
      ssa.regView.metaView.InstructionStepWith source after false true
        (decodeInst (graphBase locals graph) inst) exhausting
    let targetStep (after : MemoryRegisters language profile) :=
      (erase certificate ssa).regView.metaView.InstructionStepWith target after false true
        (decodeInst (graphBase projectedLocals projected) inst) exhausting
    (∀ after, sourceStep after → ∃ after', targetStep after' ∧ RegisterRenaming certificate ssa after after') ∧
    (∀ after', targetStep after' → ∃ after, sourceStep after ∧ RegisterRenaming certificate ssa after after') := by
  let op : SSAOp lang := .located origin (.op (.reg reg) impl args checks addresses)
  have inGraph := List.mem_of_find?_eq_some blockFound
  have declared : ∀ arg ∈ args.ssaReads, ∀ r, arg.2 = .value r →
      ⟨arg.1, r⟩ ∈ graphDefs graph ∧ r.id ∉ erasedRegisters certificate source.frame := by
    rintro ⟨argTy, read⟩ member r eq
    change read = .value r at eq
    rw [eq] at member
    exact retained_instruction_use formed found inGraph fetch retained
      (List.mem_filterMap.mpr ⟨⟨argTy, .value r⟩, member, rfl⟩)
  have defined : ⟨ty, reg⟩ ∈ graphDefs graph := by
    apply List.mem_flatMap.mpr
    exact ⟨block, inGraph, List.mem_append_right _ (List.mem_flatMap.mpr
      ⟨op, List.mem_of_getElem? fetch, by simp [op, opDefs, destDefs]⟩)⟩
  have kept : reg.id ∉ erasedRegisters certificate source.frame := by
    intro erased
    obtain ⟨component, member, used⟩ := List.mem_flatMap.mp erased
    obtain ⟨included, fnEq⟩ := List.mem_filter.mp member
    have mentions : SSAOp.mentionsZST component op = true := by
      unfold SSAOp.mentionsZST
      exact Bool.or_eq_true_iff.mpr (.inr (List.any_eq_true.mpr
        ⟨(reg.id, ty), List.mem_append_left _ (by simp [op, SSAOp.defs, opDefs, destDefs]),
          List.contains_iff_mem.mpr used⟩))
    exact List.find?_eq_none.mp retained component included (Bool.and_eq_true_iff.mpr ⟨fnEq, mentions⟩)
  have addressDeclarations : ∀ operand ∈ addresses, ∃ rootTy, AList.lookup locals operand.2.root = some rootTy ∧
      operand.2.root ∉ erasedRoots certificate source.frame := by
    have checked : (RegisterIR.ssa ssa).normalize.Formed language := formed
    have graphCheck := checked.2.2.2.2.2.2.2.2.2.2
      (source.frame, locals, normalizeSSAGraph graph) (List.mem_map_of_mem (AList.lookup_mem found))
    obtain ⟨_, _, _, _, _, _, _, _, blocks⟩ := graphCheck
    have blockCheck := blocks _ (List.mem_map_of_mem inGraph)
    have opCheck := (blockCheck.2.2.2.2 (op, source.instruction)
      (List.mk_mem_zipIdx_iff_getElem?.mpr fetch)).1
    have places : addresses.all (fun p => placeValid language locals p.2) = true := by
      simp only [op, ssaOpLocalOk, SSAInst.formationFacts, InstructionFacts.check, InstructionAction.check,
        Bool.and_true, Bool.and_eq_true] at opCheck
      exact opCheck.2.2.2
    intro operand member
    have place := List.all_eq_true.mp places operand member
    have surviving := keptOperation_root_kept retained (by
      change operand.2.root ∈ op.placeRoots
      simp [op, SSAOp.placeRoots, SSADest.roots]
      exact ⟨operand, member, rfl⟩)
    cases atRoot : AList.lookup locals operand.2.root with
    | none => simp [placeValid, atRoot] at place
    | some rootTy => exact ⟨rootTy, rfl, surviving⟩
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  let addressPlaces := addresses.map fun p => (⟨p.1, ⟨p.2, .materialized⟩⟩ : Sigma (MemoryPlace _))
  have reads : ReadRenaming certificate ssa (old.readArgs (decodeArgs base args) source)
      (new.readArgs (decodeArgs base' args) target) := by
    simp only [Concrete.Memory.SSARenaming.readArgs_eq_readOperands, Concrete.Memory.SSARenaming.typedArgs_decode,
      typedArgs_ssaReads]
    exact related.readSSAOperands valid formed found args.ssaReads declared
  have prepare {values : List language.operands.Val} {left right : MemoryRegisters language profile}
      (read : old.readArgs (decodeArgs base args) source = some (values, left))
      (image : RegisterRenaming certificate ssa left right) :
      let ready := Memory.prepareAddresses left addressPlaces
      let ready' := Memory.prepareAddresses right addressPlaces
      RegisterRenaming certificate ssa ready ready' ∧
        addressPlaces.mapM (new.resolveAddress ready' false) = addressPlaces.mapM (old.resolveAddress ready false) ∧
        ready.frame = source.frame ∧ ready.block = source.block ∧ ready.instruction = source.instruction := by
    have readRun := (Concrete.Memory.SSARenaming.readArgs_eq_readOperands (decodeArgs base args) source).symm.trans read
    have cursor := Memory.readOperands_frame readRun
    have position := preparePosition left addressPlaces
    obtain ⟨ready, resolve⟩ := image.prepareAndResolve (cursor.frame.symm ▸ found) addresses (by
      simpa only [cursor.frame] using addressDeclarations)
    exact ⟨ready, resolve, position.1.trans cursor.frame, position.2.1.trans cursor.block,
      position.2.2.trans cursor.instruction⟩
  have finish {before saved saved' : MemoryRegisters language profile}
      {value : language.operands.Val} {effects : List language.operands.Event}
      (frame : before.frame = source.frame) (blockId : before.block = source.block)
      (pc : before.instruction = source.instruction)
      (stored : old.ParamOutcome [⟨ty, BIR.register base reg⟩] [value] before saved exhausting)
      (image : RegisterRenaming certificate ssa saved saved') :
      RegisterRenaming certificate ssa {saved.advance with effects := saved.effects ++ effects}
        {saved'.advance with effects := saved'.effects ++ effects} := by
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have advanced := image.advance ((point.2.2.1.trans frame).symm ▸ found)
      ((point.1.trans blockId).symm ▸ blockFound) ((point.2.1.trans pc).symm ▸ fetch)
      ((point.2.2.1.trans frame).symm ▸ retained)
    exact ⟨advanced.frame, advanced.callers, advanced.bytes, advanced.ownership,
      advanced.nextAddressId, congrArg (· ++ effects) image.effects, advanced.exhausted⟩
  dsimp only
  constructor
  · intro after ran
    simp only [Memory.InstructionStepWith, decodeInst, decodeDest, Bool.false_or, ite_true] at ran
    obtain ⟨values, afterReads, resolved, result, effects, changed, saved, read, trap, addr,
      evaluated, stores, wrote, rfl⟩ := ran
    obtain ⟨read', readRun', readImage⟩ := pairedRead reads read
    obtain ⟨prep, resolve, frame, blockId, pc⟩ := prepare read readImage
    have eval := prep.operation (operands := resolved) (opcode := opcode) (types := types)
      (ty := ty) (values := values) (result := result) (effects := effects) (changed := changed)
    have frameNew : (Memory.applyOperation (Memory.prepareAddresses afterReads addressPlaces) false changed).frame =
        source.frame := frame
    have writes := eval.2.registerParam valid formed (frameNew.symm ▸ found) defined
      (frameNew.symm ▸ kept) result exhausting
    dsimp only at writes
    simp only [frameNew] at writes
    obtain ⟨saved', wrote', savedImage⟩ := writes.1 _ wrote
    refine ⟨_, ⟨values, read', resolved, result, effects, changed, saved', readRun', trap,
      resolve.trans addr, eval.1.mpr evaluated, ?_, wrote', rfl⟩, finish frameNew blockId pc wrote savedImage⟩
    change List.map Prod.fst changed.addressedValues =
      List.map Prod.fst (Memory.operationStore (Memory.prepareAddresses read' addressPlaces) false).addressedValues
    rw [prep.operationStore false]
    exact stores
  · intro after ran
    simp only [Memory.InstructionStepWith, decodeInst, decodeDest, Bool.false_or, ite_true] at ran
    obtain ⟨values, afterReads, resolved, result, effects, changed, saved, read, trap, addr,
      evaluated, stores, wrote, rfl⟩ := ran
    rw [read] at reads
    rcases readRun : old.readArgs (decodeArgs base args) source with _ | ⟨actual, left⟩
    · rw [readRun] at reads
      exact (show False from reads).elim
    · rw [readRun] at reads
      obtain ⟨rfl, readImage⟩ := (show actual = values ∧ RegisterRenaming certificate ssa left afterReads from reads)
      obtain ⟨prep, resolve, frame, blockId, pc⟩ := prepare readRun readImage
      have eval := prep.operation (operands := resolved) (opcode := opcode) (types := types)
        (ty := ty) (values := actual) (result := result) (effects := effects) (changed := changed)
      have frameNew : (Memory.applyOperation (Memory.prepareAddresses left addressPlaces) false changed).frame =
          source.frame := frame
      have writes := eval.2.registerParam valid formed (frameNew.symm ▸ found) defined
        (frameNew.symm ▸ kept) result exhausting
      dsimp only at writes
      simp only [frameNew] at writes
      obtain ⟨saved', wrote', savedImage⟩ := writes.2 _ wrote
      refine ⟨_, ⟨actual, left, resolved, result, effects, changed, saved', readRun, trap,
        resolve.symm.trans addr, eval.1.mp evaluated, ?_, wrote', rfl⟩,
        finish frameNew blockId pc wrote' savedImage⟩
      change List.map Prod.fst changed.addressedValues =
        List.map Prod.fst (Memory.operationStore (Memory.prepareAddresses left addressPlaces) false).addressedValues
      rw [← prep.operationStore false]
      exact stores


/-- The real view fetches the same retained register-result operation at its
projected cursor, and both executions satisfy the same step outcome. -/
theorem RegisterRenaming.registerOpOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {reg : SSAValue _ ty}
    {opcode types} {impl : lang.operation opcode types ty}
    {args : Args (SSARead _ lang.literal) types} {checks : List OperationCheck}
    {addresses : List (Sigma (Place language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.op (.reg reg) impl args checks addresses)))
    (retained : owner certificate source.frame (.located origin (.op (.reg reg) impl args checks addresses) : SSAOp lang) = none)
    (exhausting : Bool) :
    (∀ after, ssa.regView.StepOutcome source after exhausting →
      ∃ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting →
      ∃ after, ssa.regView.StepOutcome source after exhausting ∧ RegisterRenaming certificate ssa after after') := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let inst := SSAInst.op (.reg reg) impl args checks addresses
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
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
  have fetched := eraseBlock_fetch (certificate := certificate) fetch retained
  have targetFetch : (eraseBlock certificate source.frame block).body[target.instruction]? =
      some (.located origin inst) := by
    change target.instruction = projectedPC (fun op => (owner certificate source.frame op).isNone)
      block.body source.instruction at pc
    exact pc.symm ▸ fetched
  have foundTarget : AList.lookup (erase certificate ssa).functions target.frame = some (projectedLocals, projected) :=
    frame.symm ▸ erase_function_lookup found
  have blockTarget : projected.blocks.toList.find? (·.id == target.block) =
      some (eraseBlock certificate source.frame block) := by
    rw [blockId]
    change (graph.blocks.map (eraseBlock certificate source.frame)).toList.find? (·.id == source.block) = _
    rw [Array.toList_map, List.find?_map]
    change (graph.blocks.toList.find? (·.id == source.block)).map _ = _
    rw [blockFound]
    rfl
  obtain ⟨body, header⟩ := registerView_block_lookup found blockFound
  obtain ⟨body', header'⟩ := registerView_block_lookup foundTarget blockTarget
  have old (after) : ssa.regView.StepOutcome source after exhausting ↔
      ssa.regView.metaView.InstructionStepWith source after false true (decodeInst base inst) exhausting := by
    simp [RegView.StepOutcome, body, header, List.getElem?_map, fetch, decodeRegOp,
      RegView.opStep, base, inst]
  have new (after) : (erase certificate ssa).regView.StepOutcome target after exhausting ↔
      (erase certificate ssa).regView.metaView.InstructionStepWith target after false true
        (decodeInst base' inst) exhausting := by
    simp [RegView.StepOutcome, body', header', List.getElem?_map, targetFetch, decodeRegOp,
      RegView.opStep, base']
  obtain ⟨forward, backward⟩ := related.registerOpStep valid formed found blockFound fetch retained exhausting
  refine ⟨?_, ?_⟩
  · intro after step
    obtain ⟨after', ran, same⟩ := forward after ((old after).mp step)
    exact ⟨after', (new after').mpr ran, same⟩
  · intro after step
    obtain ⟨after', ran, same⟩ := backward after ((new after).mp step)
    exact ⟨after', (old after').mpr ran, same⟩

end Concrete.SSA.ZSTErasure
