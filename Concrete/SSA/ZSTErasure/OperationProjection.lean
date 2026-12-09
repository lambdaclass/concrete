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

private theorem ReadRenaming.trap_eq {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {left right : Option (List language.operands.Val × MemoryRegisters language profile)}
    (reads : ReadRenaming certificate ssa left right) (opcode : Opcode)
    (checks : List OperationCheck) :
    (right.bind fun result => Memory.firstTrap opcode result.1 checks) =
      (left.bind fun result => Memory.firstTrap opcode result.1 checks) := by
  rcases left with _ | ⟨values, after⟩ <;> rcases right with _ | ⟨values', after'⟩
  · rfl
  · exact False.elim reads
  · exact False.elim reads
  · obtain ⟨rfl, _⟩ := reads
    rfl

/-- The decoded retained fetch emits the same trap and source origin. Both
operators and calls use the actual ordered reads; other instructions have no
instruction trap in the register view. -/
theorem RegisterRenaming.retainedOpTrap {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target)
    {locals graph} (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    (erase certificate ssa).regView.opTrap target
      (decodeRegOp (graphBase projectedLocals projected) op) =
        ssa.regView.opTrap source (decodeRegOp (graphBase locals graph) op) := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  change (erase certificate ssa).regView.opTrap target (decodeRegOp base' op) =
    ssa.regView.opTrap source (decodeRegOp base op)
  cases op with
  | synthetic site synthetic => cases synthetic <;> rfl
  | located origin inst =>
    have reads := related.readSSAOperands valid formed found inst.reads (by
      rintro ⟨ty, operand⟩ member reg eq
      change operand = .value reg at eq
      rw [eq] at member
      apply retained_instruction_use formed found (List.mem_of_find?_eq_some blockFound) fetch retained
      cases inst with
      | destructure => simp [SSAInst.reads] at member
      | beginLifetime | endLifetime => simp [SSAInst.reads] at member
      | op | call | addWithOverflow | assign =>
        exact List.mem_filterMap.mpr ⟨⟨ty, .value reg⟩, member, rfl⟩)
    cases inst with
    | op dst impl args checks addresses =>
      simp only [SSAInst.reads] at reads
      simp only [decodeRegOp, decodeInst, RegView.opTrap, Memory.instructionTrap,
        Concrete.Memory.SSARenaming.readArgs_eq_readOperands, Concrete.Memory.SSARenaming.typedArgs_decode,
        typedArgs_ssaReads]
      exact congrArg (Option.map (·, origin)) (ReadRenaming.trap_eq reads _ checks)
    | call callee dst args checks =>
      simp only [SSAInst.reads] at reads
      simp only [decodeRegOp, decodeInst, RegView.opTrap, Memory.instructionTrap]
      exact congrArg (Option.map (·, origin)) (ReadRenaming.trap_eq reads _ checks)
    | addWithOverflow | assign | destructure | beginLifetime | endLifetime => rfl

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

/-- Each related cursor fetches the retained instruction decoded at its own
frame base. This applies to both normal and exhausted outcomes. -/
theorem RegisterRenaming.retainedFetch {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    (∀ after, ssa.regView.StepOutcome source after exhausting ↔
      ssa.regView.opStep source after (decodeRegOp (graphBase locals graph) op) exhausting) ∧
    (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ↔
      (erase certificate ssa).regView.opStep target after'
        (decodeRegOp (graphBase projectedLocals projected) op) exhausting) := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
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
      some op := by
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
      ssa.regView.opStep source after (decodeRegOp base op) exhausting := by
    simp [RegView.StepOutcome, body, header, List.getElem?_map, fetch, base]
  have new (after) : (erase certificate ssa).regView.StepOutcome target after exhausting ↔
      (erase certificate ssa).regView.opStep target after (decodeRegOp base' op) exhausting := by
    simp [RegView.StepOutcome, body', header', List.getElem?_map, targetFetch, base']
  exact ⟨old, new⟩

/-- Relating the two decoded instruction outcomes relates the outcomes of the
register-view fetch. -/
theorem RegisterRenaming.retainedOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none) (exhausting : Bool)
    (transport :
      let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
      let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
      let left := decodeRegOp (graphBase locals graph) op
      let right := decodeRegOp (graphBase projectedLocals projected) op
      (∀ after, ssa.regView.opStep source after left exhausting →
        ∃ after', (erase certificate ssa).regView.opStep target after' right exhausting ∧
          RegisterRenaming certificate ssa after after') ∧
      (∀ after', (erase certificate ssa).regView.opStep target after' right exhausting →
        ∃ after, ssa.regView.opStep source after left exhausting ∧
          RegisterRenaming certificate ssa after after')) :
    (∀ after, ssa.regView.StepOutcome source after exhausting →
      ∃ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting →
      ∃ after, ssa.regView.StepOutcome source after exhausting ∧ RegisterRenaming certificate ssa after after') := by
  obtain ⟨old, new⟩ := related.retainedFetch found blockFound fetch retained exhausting
  obtain ⟨forward, backward⟩ := transport
  refine ⟨?_, ?_⟩
  · intro after step
    obtain ⟨after', ran, same⟩ := forward after ((old after).mp step)
    exact ⟨after', (new after').mpr ran, same⟩
  · intro after step
    obtain ⟨after', ran, same⟩ := backward after ((new after).mp step)
    exact ⟨after', (old after').mpr ran, same⟩

/-- A fetched synthetic load transports its materialized read, virtual
parameter placement and cursor advancement in both directions. -/
theorem RegisterRenaming.retainedLoadOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {site : CFGSite} {mode : ReadMode} {ty : language.operands.Ty}
    {reg : SSAValue _ ty} {place : Place _ ty}
    (fetch : block.body[source.instruction]? = some (.synthetic site (.load mode reg place)))
    (retained : owner certificate source.frame (.synthetic site (.load mode reg place) : SSAOp lang) = none)
    (exhausting : Bool) :
    (∀ after, ssa.regView.StepOutcome source after exhausting →
      ∃ after', (erase certificate ssa).regView.StepOutcome target after' exhausting ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.StepOutcome target after' exhausting →
      ∃ after, ssa.regView.StepOutcome source after exhausting ∧ RegisterRenaming certificate ssa after after') := by
  apply related.retainedOutcome found blockFound fetch retained exhausting
  let op : SSAOp lang := .synthetic site (.load mode reg place)
  have inGraph := List.mem_of_find?_eq_some blockFound
  have destination : ⟨ty, reg⟩ ∈ opDefs op := by simp [op, opDefs]
  obtain ⟨defined, kept⟩ := retained_instruction_definition inGraph fetch retained destination
  have placeChecked : placeValid language locals place = true :=
    retained_instruction_localOk formed found inGraph fetch
  have rootKept : place.root ∉ erasedRoots certificate source.frame :=
    keptOperation_root_kept retained (by simp [SSAOp.placeRoots])
  have declared : ∃ nominal, AList.lookup locals place.root = some nominal := by
    cases lookup : AList.lookup locals place.root with
    | none => simp [placeValid, lookup] at placeChecked
    | some nominal => exact ⟨nominal, rfl⟩
  obtain ⟨nominal, declared⟩ := declared
  have reads := related.readMaterialized formed found declared rootKept mode
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let old := ssa.regView.metaView
  let new := (erase certificate ssa).regView.metaView
  let read : MemoryRead _ lang.literal ty := mode.toMemoryRead ⟨place, .materialized⟩
  have write {value : language.operands.Val} {left right : MemoryRegisters language profile}
      (ran : old.readValue source read = some (value, left))
      (image : RegisterRenaming certificate ssa left right) :=
    image.registerParam valid formed ((Memory.readValue_frame ran).frame.symm ▸ found)
      defined ((Memory.readValue_frame ran).frame.symm ▸ kept) value exhausting
  have finish {value : language.operands.Val} {left saved saved' : MemoryRegisters language profile}
      (ran : old.readValue source read = some (value, left))
      (stored : old.ParamOutcome [⟨ty, BIR.register (graphBase locals graph) reg⟩]
        [value] left saved exhausting)
      (image : RegisterRenaming certificate ssa saved saved') :
      RegisterRenaming certificate ssa saved.advance saved'.advance := by
    have readPoint := Memory.readValue_frame ran
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have frame := point.2.2.1.trans readPoint.frame
    exact image.advance (frame.symm ▸ found) ((point.1.trans readPoint.block).symm ▸ blockFound)
      ((point.2.1.trans readPoint.instruction).symm ▸ fetch) (frame.symm ▸ retained)
  simp only [decodeRegOp, RegView.opStep]
  constructor
  · rintro after ⟨value, left, saved, ran, stored, rfl⟩
    obtain ⟨right, ran', image⟩ := reads.forward ran
    have placeValue := write ran image
    dsimp only at placeValue
    simp only [(Memory.readValue_frame ran).frame] at placeValue
    obtain ⟨saved', stored', savedImage⟩ := placeValue.1 _ stored
    exact ⟨_, ⟨value, right, saved', ran', stored', rfl⟩, finish ran stored savedImage⟩
  · rintro after ⟨value, right, saved', ran', stored', rfl⟩
    obtain ⟨left, ran, image⟩ := reads.backward ran'
    have placeValue := write ran image
    dsimp only at placeValue
    simp only [(Memory.readValue_frame ran).frame] at placeValue
    obtain ⟨saved, stored, savedImage⟩ := placeValue.2 _ stored'
    exact ⟨_, ⟨value, left, saved, ran, stored, rfl⟩, finish ran stored savedImage⟩

/-- Transport the fetched lifetime start through the allocation and PC
advance, or through the actual step that marks resource exhaustion. -/
theorem RegisterRenaming.retainedBeginStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {root : PlaceId}
    (fetch : block.body[source.instruction]? = some (.located origin (.beginLifetime root)))
    (retained : owner certificate source.frame (.located origin (.beginLifetime root) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  have checked := retained_instruction_localOk formed found (List.mem_of_find?_eq_some blockFound) fetch
  have rootKept : root ∉ erasedRoots certificate source.frame :=
    keptOperation_root_kept retained (by simp [SSAOp.placeRoots])
  have declared : ∃ nominal, AList.lookup locals root = some nominal := by
    cases lookup : AList.lookup locals root with
    | none =>
      simp [ssaOpLocalOk, SSAInst.checks, SSAInst.formationFacts, InstructionFacts.check,
        InstructionAction.check, lookup] at checked
    | some nominal => exact ⟨nominal, rfl⟩
  obtain ⟨nominal, declared⟩ := declared
  apply related.step_of_outcomes
  · apply related.retainedOutcome found blockFound fetch retained false
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith,
      Bool.false_eq_true, ↓reduceIte]
    obtain ⟨forward, backward⟩ := related.beginMaterialized found declared rootKept
      profile.memoryTarget.addressCeiling
    have finish {left right : MemoryRegisters language profile}
        (ran : ssa.regView.metaView.Begins source root left)
        (image : RegisterRenaming certificate ssa left right) :
        RegisterRenaming certificate ssa left.advance right.advance := by
      have point := Concrete.Memory.SSARenaming.beginsPoint ran
      exact image.advance (point.2.2.1.symm ▸ found) (point.1.symm ▸ blockFound)
        (point.2.1.symm ▸ fetch) (point.2.2.1.symm ▸ retained)
    constructor
    · rintro after ⟨left, ran, rfl⟩
      obtain ⟨right, ran', image⟩ := forward left ran
      exact ⟨_, ⟨right, ran', rfl⟩, finish ran image⟩
    · rintro after' ⟨right, ran', rfl⟩
      obtain ⟨left, ran, image⟩ := backward right ran'
      exact ⟨_, ⟨left, ran, rfl⟩, finish ran image⟩
  · obtain ⟨old, new⟩ := related.retainedFetch found blockFound fetch retained true
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith, ↓reduceIte] at old new
    have exhausts := related.beginMaterializedExhausted found declared rootKept
    exact ⟨fun ⟨after', ran'⟩ => ⟨source, (old source).mpr (exhausts.mp ((new after').mp ran'))⟩,
      fun ⟨after, ran⟩ => ⟨target, (new target).mpr (exhausts.mpr ((old after).mp ran))⟩⟩

/-- A fetched assignment reads its decoded operand, performs the materialized
write at the read checkpoint, and advances. Assignment has no exhaustion mode. -/
theorem RegisterRenaming.retainedAssignStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {place : Place _ ty} {operand : SSARead _ lang.literal ty}
    (fetch : block.body[source.instruction]? = some (.located origin (.assign place operand)))
    (retained : owner certificate source.frame (.located origin (.assign place operand) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  have inGraph := List.mem_of_find?_eq_some blockFound
  have rootKept : place.root ∉ erasedRoots certificate source.frame :=
    keptOperation_root_kept retained (by simp [SSAOp.placeRoots])
  have checked := retained_instruction_localOk formed found inGraph fetch
  have placeChecked : placeValid language locals place = true := by
    simp only [ssaOpLocalOk, SSAInst.checks, List.all_nil, SSAInst.formationFacts,
      InstructionFacts.check, InstructionAction.check, List.all_cons, OperandFact.check,
      Bool.and_true, Bool.true_and, Bool.and_eq_true] at checked
    exact checked.2
  have declared : ∃ nominal, AList.lookup locals place.root = some nominal := by
    cases lookup : AList.lookup locals place.root with
    | none => simp [placeValid, lookup] at placeChecked
    | some nominal => exact ⟨nominal, rfl⟩
  obtain ⟨nominal, declared⟩ := declared
  have operandDeclared : ∀ reg, operand = .value reg →
      ⟨ty, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame := by
    intro reg eq
    exact retained_instruction_use formed found inGraph fetch retained
      (by simp [SSAOp.regUses, SSAInst.regUses, SSAInst.reads, eq])
  have reads := related.readSSA valid formed found operand operandDeclared
  let old := ssa.regView.metaView
  let slot : MemoryPlace _ ty := ⟨place, .materialized⟩
  have writes {value : language.operands.Val} {left right : MemoryRegisters language profile}
      (ran : old.readValue source (BIR.registerRead (graphBase locals graph) operand) = some (value, left))
      (image : RegisterRenaming certificate ssa left right) :=
    let fn := (Memory.readValue_frame ran).frame
    image.writeMaterialized formed (fn.symm ▸ found) (place := place) declared (fn.symm ▸ rootKept)
      value profile.memoryTarget.addressCeiling
  have finish {value : language.operands.Val} {left saved saved' : MemoryRegisters language profile}
      (ran : old.readValue source (BIR.registerRead (graphBase locals graph) operand) = some (value, left))
      (stored : old.Writes left slot value saved)
      (image : RegisterRenaming certificate ssa saved saved') :
      RegisterRenaming certificate ssa saved.advance saved'.advance := by
    have readPoint := Memory.readValue_frame ran
    have point := Concrete.Memory.SSARenaming.writesPoint stored
    have frame := point.2.2.1.trans readPoint.frame
    exact image.advance (frame.symm ▸ found) ((point.1.trans readPoint.block).symm ▸ blockFound)
      ((point.2.1.trans readPoint.instruction).symm ▸ fetch) (frame.symm ▸ retained)
  apply related.step_of_outcomes
  · apply related.retainedOutcome found blockFound fetch retained false
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith,
      Bool.false_eq_true, ↓reduceIte]
    constructor
    · rintro _ ⟨value, left, saved, ran, stored, rfl⟩
      obtain ⟨right, ran', image⟩ := reads.forward ran
      obtain ⟨saved', stored', savedImage⟩ := (writes ran image).1 _ stored
      exact ⟨_, ⟨value, right, saved', ran', stored', rfl⟩, finish ran stored savedImage⟩
    · rintro _ ⟨value, right, saved', ran', stored', rfl⟩
      obtain ⟨left, ran, image⟩ := reads.backward ran'
      obtain ⟨saved, stored, savedImage⟩ := (writes ran image).2 _ stored'
      exact ⟨_, ⟨value, left, saved, ran, stored, rfl⟩, finish ran stored savedImage⟩
  · obtain ⟨oldFetch, newFetch⟩ := related.retainedFetch found blockFound fetch retained true
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith, ↓reduceIte] at oldFetch newFetch
    exact ⟨fun ⟨state, ran⟩ => ((newFetch state).mp ran).elim,
      fun ⟨state, ran⟩ => ((oldFetch state).mp ran).elim⟩

/-- Transport the fetched lifetime end through discharge, release of any
backing storage, and the advance at the resulting checkpoint. -/
theorem RegisterRenaming.retainedEndStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {root : PlaceId}
    (fetch : block.body[source.instruction]? = some (.located origin (.endLifetime root)))
    (retained : owner certificate source.frame (.located origin (.endLifetime root) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  have checked := retained_instruction_localOk formed found (List.mem_of_find?_eq_some blockFound) fetch
  have rootKept : root ∉ erasedRoots certificate source.frame :=
    keptOperation_root_kept retained (by simp [SSAOp.placeRoots])
  have declared : ∃ nominal, AList.lookup locals root = some nominal := by
    cases lookup : AList.lookup locals root with
    | none =>
      simp [ssaOpLocalOk, SSAInst.checks, SSAInst.formationFacts, InstructionFacts.check,
        InstructionAction.check, lookup] at checked
    | some nominal => exact ⟨nominal, rfl⟩
  obtain ⟨nominal, declared⟩ := declared
  apply related.step_of_outcomes
  · apply related.retainedOutcome found blockFound fetch retained false
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith,
      Bool.false_eq_true, ↓reduceIte]
    obtain ⟨forward, backward⟩ := related.endMaterialized formed found declared rootKept
    have finish {left right : MemoryRegisters language profile}
        (ran : ssa.regView.metaView.Ends source root left)
        (image : RegisterRenaming certificate ssa left right) :
        RegisterRenaming certificate ssa left.advance right.advance := by
      have point := ran.frame
      exact image.advance (point.1.symm ▸ found) (point.2.1.symm ▸ blockFound)
        (point.2.2.1.symm ▸ fetch) (point.1.symm ▸ retained)
    constructor
    · rintro after ⟨left, ran, rfl⟩
      obtain ⟨right, ran', image⟩ := forward left ran
      exact ⟨_, ⟨right, ran', rfl⟩, finish ran image⟩
    · rintro after' ⟨right, ran', rfl⟩
      obtain ⟨left, ran, image⟩ := backward right ran'
      exact ⟨_, ⟨left, ran, rfl⟩, finish ran image⟩
  · obtain ⟨oldFetch, newFetch⟩ := related.retainedFetch found blockFound fetch retained true
    simp only [decodeRegOp, decodeInst, RegView.opStep, Memory.InstructionStepWith, ↓reduceIte] at oldFetch newFetch
    exact ⟨fun ⟨state, ran⟩ => ((newFetch state).mp ran).elim,
      fun ⟨state, ran⟩ => ((oldFetch state).mp ran).elim⟩

/-- A destination survives the erasure: a register keeps its definition and
a place has a declared retained root. -/
def DestRetained (certificate : List ZSTComponent) (fn : FnId) (locals : LocalTypes language.operands.Ty)
    (graph : SSAGraph lang) : Sigma (SSADest language.operands.Ty) → Prop
  | ⟨ty, .reg v⟩ => ⟨ty, v⟩ ∈ graphDefs graph ∧ v.id ∉ erasedRegisters certificate fn
  | ⟨_, .place p⟩ => (∃ nominal, AList.lookup locals p.root = some nominal) ∧ p.root ∉ erasedRoots certificate fn

/-- The decoded destinations at one frame base. -/
def destParamsAt (base : Nat) (dests : List (Sigma (SSADest language.operands.Ty))) :
    List (Sigma (MemoryPlace language.operands.Ty)) :=
  dests.map fun d => ⟨d.1, decodeDest base d.2⟩

/-- One retained destination, opened and written at any ceiling. -/
private theorem RegisterRenaming.destParam {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dest : Sigma (SSADest language.operands.Ty)) (kept : DestRetained certificate source.frame locals graph dest)
    (value : language.operands.Val) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) [dest]
    let dst := destParamsAt (graphBase projectedLocals projected) [dest]
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.WriteParams src [value] source saved false ceiling →
      ∃ saved', new.WriteParams dst [value] target saved' false ceiling ∧ RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.WriteParams dst [value] target saved' false ceiling →
      ∃ saved, old.WriteParams src [value] source saved false ceiling ∧ RegisterRenaming certificate ssa saved saved') := by
  obtain ⟨ty, dest⟩ := dest
  cases dest with
  | reg v =>
    exact related.registerWriteParams valid formed found kept.1 kept.2 value ceiling
  | place pl =>
    obtain ⟨⟨nominal, declared⟩, rootKept⟩ := kept
    obtain ⟨forward, backward⟩ := related.materializedParam formed found declared rootKept value ceiling
    constructor
    · intro saved ran
      cases ran with
      | cons opened wrote rest =>
        cases rest
        obtain ⟨_, saved', opened', wrote', image⟩ := forward _ _ opened wrote
        exact ⟨saved', .cons opened' wrote' (.nil _), image⟩
    · intro saved' ran
      cases ran with
      | cons opened' wrote' rest =>
        cases rest
        obtain ⟨_, saved, opened, wrote, image⟩ := backward _ _ opened' wrote'
        exact ⟨saved, .cons opened wrote (.nil _), image⟩

/-- A batch of retained register or materialized destinations places the same
values in order at any ceiling, relating every successive checkpoint. -/
theorem RegisterRenaming.destWriteParams {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d)
    (values : List language.operands.Val) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.WriteParams src values source saved false ceiling →
      ∃ saved', new.WriteParams dst values target saved' false ceiling ∧ RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.WriteParams dst values target saved' false ceiling →
      ∃ saved, old.WriteParams src values source saved false ceiling ∧ RegisterRenaming certificate ssa saved saved') := by
  induction dests generalizing source target values with
  | nil =>
    constructor
    · intro _ ran
      cases ran
      exact ⟨target, .nil _, related⟩
    · intro _ ran
      cases ran
      exact ⟨source, .nil _, related⟩
  | cons dest rest ih =>
    have first := related.destParam valid formed found dest (kept dest List.mem_cons_self)
    constructor
    · intro _ ran
      cases ran with
      | @cons _ _ _ value tailValues _ _ _ _ _ _ opened wrote tail =>
        have single := Memory.WriteParams.cons opened wrote (.nil _)
        obtain ⟨saved, replay, same⟩ := (first value ceiling).1 _ single
        have frame := (Concrete.Memory.SSARenaming.writeParamsPoint single).2.2.1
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
        have single := Memory.WriteParams.cons opened wrote (.nil _)
        obtain ⟨saved, replay, same⟩ := (first value ceiling).2 _ single
        have frame := (Concrete.Memory.SSARenaming.writeParamsPoint replay).2.2.1
        have restProof := ih same (frame.symm ▸ found)
          (fun other mem => frame.symm ▸ kept other (List.mem_cons_of_mem _ mem)) tailValues
        simp only [frame] at restProof
        obtain ⟨next, finished, endpoint⟩ := restProof.2 _ tail
        cases replay with
        | cons opened' wrote' done =>
          cases done
          exact ⟨next, .cons opened' wrote' finished, endpoint⟩

/-- A batch of retained register or materialized destinations places the same
values in order, relating every successive checkpoint. This is the
non-exhausting `Memory.ParamOutcome` mode at the default ceiling. -/
theorem RegisterRenaming.destParams {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d)
    (values : List language.operands.Val) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.ParamOutcome src values source saved false →
      ∃ saved', new.ParamOutcome dst values target saved' false ∧ RegisterRenaming certificate ssa saved saved') ∧
    (∀ saved', new.ParamOutcome dst values target saved' false →
      ∃ saved, old.ParamOutcome src values source saved false ∧ RegisterRenaming certificate ssa saved saved') :=
  related.destWriteParams valid formed found dests kept values _

private theorem freshLayoutsFrom_rename {X : Type} {old new : Memory lang profile} {fn : FnId}
    (renumber : PlaceId → Option PlaceId)
    (injective : ∀ {left right image}, renumber left = some image → renumber right = some image → left = right)
    (src dst : X → PlaceId) (items : List X)
    (pairs : ∀ x ∈ items, renumber (src x) = some (dst x) ∧
      (new.classAt fn (dst x) = some .materialized ↔ old.classAt fn (src x) = some .materialized) ∧
      (old.classAt fn (src x) = some .materialized → new.layoutAt fn (dst x) = old.layoutAt fn (src x)))
    (live : List PlaceId) :
    new.freshLayoutsFrom fn (live.filterMap renumber) (items.map dst) =
      old.freshLayoutsFrom fn live (items.map src) := by
  induction items generalizing live with
  | nil => rfl
  | cons item rest ih =>
    obtain ⟨maps, classes, layouts⟩ := pairs item List.mem_cons_self
    have tail := ih (fun x member => pairs x (List.mem_cons_of_mem _ member))
    have member : (dst item ∈ live.filterMap renumber) ↔ (src item ∈ live) := by
      simpa only [List.contains_iff_mem] using
        (Bool.eq_iff_iff.mp (projectNames_contains renumber live maps (fun _ hit => injective hit maps)))
    have extended : (dst item :: live.filterMap renumber) = (src item :: live).filterMap renumber := by
      simp only [List.filterMap_cons, maps]
    simp only [List.map_cons, Memory.freshLayoutsFrom]
    by_cases present : src item ∈ live
    · simp only [present, member.mpr present, ↓reduceIte]
      exact tail live
    · simp only [present, (not_congr member).mpr present, ↓reduceIte]
      rw [extended, tail (src item :: live)]
      by_cases physical : old.classAt fn (src item) = some .materialized
      · simp only [physical, classes.mpr physical, ↓reduceIte, layouts physical]
      · simp only [physical, (not_congr classes).mpr physical, ↓reduceIte]

/-- Both sides reserve the same fresh layouts, in the same order, for a batch
of retained destinations. Registers are virtual on both sides and retained
roots keep their layout. -/
theorem RegisterRenaming.destFreshLayouts {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    (erase certificate ssa).regView.metaView.freshLayouts target (dst.map fun p => p.2.logical.root) =
      ssa.regView.metaView.freshLayouts source (src.map fun p => p.2.logical.root) := by
  obtain ⟨ls, cfg, block, found', _, image⟩ := related.frame.image
  change AList.lookup ssa.functions source.frame = some (ls, cfg) at found'
  rw [found] at found'
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
  have fr : target.frame = source.frame := by
    simpa only [frameImage] using congrArg MemoryFrame.frame image
  have live : target.live = source.live.filterMap (framePlaceImage certificate source.frame locals graph) :=
    congrArg MemoryFrame.live image
  unfold Memory.freshLayouts destParamsAt
  simp only [List.map_map, fr, live]
  apply freshLayoutsFrom_rename _ (fun left right => framePlaceImage_kept_injective left right)
  intro dest member
  obtain ⟨ty, dest⟩ := dest
  have retained := kept _ member
  cases dest with
  | reg v =>
    obtain ⟨defined, regKept⟩ := retained
    have oldClass := Concrete.Memory.SSARenaming.registerClass_of_def found defined
    have newClass := (erase_keptRegister_metadata valid formed found defined regKept).2.1
    refine ⟨placeImage_of_register certificate source.frame _ _ v regKept, ?_, ?_⟩
    · simp only [Function.comp, decodeDest] at oldClass newClass ⊢
      rw [oldClass, newClass]
    · intro physical
      simp only [Function.comp, decodeDest] at oldClass physical
      rw [oldClass] at physical
      cases physical
  | place pl =>
    obtain ⟨⟨nominal, declared⟩, rootKept⟩ := retained
    refine ⟨framePlaceImage_of_local declared rootKept, ?_, fun _ => erase_layoutAt_kept certificate ssa _ _ rootKept⟩
    simp only [Function.comp, decodeDest]
    rw [Concrete.Memory.SSARenaming.registerClass_of_local found declared,
      (erase_keptLocal_metadata found declared rootKept).2]

/-- The joint reservation test agrees on both sides for retained destinations. -/
theorem RegisterRenaming.destSpaceFits {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d) (ceiling : Nat) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    (erase certificate ssa).regView.metaView.ParamSpaceFits dst target ceiling ↔
      ssa.regView.metaView.ParamSpaceFits src source ceiling := by
  have fresh := related.destFreshLayouts valid formed found dests kept
  dsimp only at fresh ⊢
  unfold Memory.ParamSpaceFits
  rw [fresh, related.bytes]

/-- The transfer checkpoint agrees on both sides at every ceiling. Each
target handle is the image of a source handle, and the relation's handle
invariant gives every source handle a retained declared root. -/
theorem RegisterRenaming.transferCheckpoint {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) (ceiling : Nat) :
    (erase certificate ssa).regView.metaView.TransferCheckpoint target ceiling ↔
      ssa.regView.metaView.TransferCheckpoint source ceiling := by
  obtain ⟨locals, graph, block, found, _, image⟩ := related.frame.image
  have fr : target.frame = source.frame := by
    simpa only [frameImage] using congrArg MemoryFrame.frame image
  have handles : target.materialized =
      projectRows (framePlaceImage certificate source.frame locals graph) source.materialized :=
    congrArg MemoryFrame.materialized image
  have resident (key : PlaceId) (range : Hybrid.Range) (kept : key ∉ erasedRoots certificate source.frame) :
      (erase certificate ssa).regView.metaView.resident target key range =
        ssa.regView.metaView.resident source key range := by
    unfold Memory.resident
    rw [fr, erase_layoutAt_kept certificate ssa _ _ kept, related.bytes]
  have identity : ∀ row ∈ source.materialized,
      framePlaceImage certificate source.frame locals graph row.1 = some row.1 ∧
        row.1 ∉ erasedRoots certificate source.frame := by
    intro row member
    obtain ⟨ls, cfg, ty, found', declared, kept⟩ := related.frame.materialized row member
    rw [found] at found'
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj found')
    exact ⟨framePlaceImage_of_local declared kept, kept⟩
  unfold Memory.TransferCheckpoint
  rw [related.bytes]
  refine and_congr_left fun _ => ⟨fun holds row member => ?_, fun holds row member => ?_⟩
  · obtain ⟨maps, kept⟩ := identity row member
    rw [← resident _ _ kept]
    apply holds
    rw [handles]
    exact List.mem_filterMap.mpr ⟨row, member, by simp [maps]⟩
  · rw [handles] at member
    obtain ⟨⟨key, range⟩, inSource, renamed⟩ := List.mem_filterMap.mp member
    obtain ⟨maps, kept⟩ := identity _ inSource
    simp only [maps, Option.map_some, Option.some.injEq] at renamed
    subst renamed
    rw [resident _ _ kept]
    exact holds _ inSource

/-- The exhausting mode of `Memory.ParamOutcome`: a valid transfer without a
joint placement at its checkpoint. Its partial endpoint is irrelevant. -/
private theorem exhausted_iff {memory : Memory lang profile}
    {params : List (Sigma (MemoryPlace language.operands.Ty))} {values}
    {state : MemoryRegisters language profile} :
    (∃ partialState, memory.ParamOutcome params values state partialState true) ↔
      memory.ParamsValid params values state ∧ ¬ memory.ParamSpaceFits params state :=
  ⟨fun ⟨_, failed⟩ => ⟨failed.2.1, failed.2.2⟩,
    fun ⟨valid, absent⟩ => ⟨state, valid.exhausted_of_no_space absent⟩⟩

/-- A batch of retained destinations exhausts on one side exactly when it
exhausts on the other: both sides have the same checkpoint, the same budget
for the complete transfer, the same placements and the same joint test. -/
theorem RegisterRenaming.destParamsExhausted {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d)
    (values : List language.operands.Val) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    (∃ saved', (erase certificate ssa).regView.metaView.ParamOutcome dst values target saved' true) ↔
      (∃ saved, ssa.regView.metaView.ParamOutcome src values source saved true) := by
  have fresh := related.destFreshLayouts valid formed found dests kept
  have fits := related.destSpaceFits valid formed found dests kept profile.memoryTarget.addressCeiling
  have writes := related.destWriteParams valid formed found dests kept values
  dsimp only at fresh fits writes ⊢
  rw [exhausted_iff, exhausted_iff]
  unfold Memory.ParamsValid Memory.transferCeiling
  rw [fresh, related.transferCheckpoint, fits]
  refine and_congr_left fun _ => and_congr_right fun _ => ⟨fun ⟨saved', ran⟩ => ?_, fun ⟨saved, ran⟩ => ?_⟩
  · obtain ⟨saved, ran', _⟩ := (writes _).2 saved' ran
    exact ⟨saved, ran'⟩
  · obtain ⟨saved', ran', _⟩ := (writes _).1 saved ran
    exact ⟨saved', ran'⟩

/-- Each destination of a retained fetched instruction survives the erasure.
A register destination is a retained definition; a place destination names a
root that formation declares and the certificate keeps. -/
theorem retained_destination {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (formed : ssa.RegisterFormation (language := language))
    {fn : FnId} {locals graph} (found : AList.lookup ssa.functions fn = some (locals, graph))
    {block : SSABlock lang} (inGraph : block ∈ graph.blocks.toList)
    {pc : Nat} {origin : Origin} {inst : SSAInst lang}
    (fetch : block.body[pc]? = some (.located origin inst))
    (retained : owner certificate fn (.located origin inst : SSAOp lang) = none)
    {dest : Sigma (SSADest language.operands.Ty)}
    (defines : ∀ v ∈ destDefs dest.2, v ∈ opDefs (.located origin inst : SSAOp lang))
    (names : ∀ root ∈ dest.2.roots, root ∈ SSAOp.placeRoots (.located origin inst : SSAOp lang))
    (checked : ∀ fact ∈ dest.2.formationOperands, fact ∈ inst.formationFacts.operands) :
    DestRetained certificate fn locals graph dest := by
  obtain ⟨ty, dest⟩ := dest
  cases dest with
  | reg v => exact retained_instruction_definition inGraph fetch retained (defines _ (by simp [destDefs]))
  | place place =>
    have kept := keptOperation_root_kept retained (names place.root (by simp [SSADest.roots]))
    have localOk := retained_instruction_localOk formed found inGraph fetch
    simp only [ssaOpLocalOk, Bool.and_eq_true, InstructionFacts.check, List.all_eq_true] at localOk
    have placeOk := localOk.1.2.1 _ (checked (.place place) (by simp [SSADest.formationOperands]))
    cases declared : AList.lookup locals place.root with
    | none => simp [OperandFact.check, placeValid, declared] at placeOk
    | some nominal => exact ⟨⟨nominal, declared⟩, kept⟩

/-- Placement of retained destinations in either outcome mode. A normal
placement relates its endpoints; an exhausting one only needs to exist. -/
theorem RegisterRenaming.destOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    (dests : List (Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ dests, DestRetained certificate source.frame locals graph d)
    (values : List language.operands.Val) (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let src := destParamsAt (graphBase locals graph) dests
    let dst := destParamsAt (graphBase projectedLocals projected) dests
    let old := ssa.regView.metaView
    let new := (erase certificate ssa).regView.metaView
    (∀ saved, old.ParamOutcome src values source saved exhausting →
      ∃ saved', new.ParamOutcome dst values target saved' exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa saved saved')) ∧
    (∀ saved', new.ParamOutcome dst values target saved' exhausting →
      ∃ saved, old.ParamOutcome src values source saved exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa saved saved')) := by
  cases exhausting with
  | false =>
    obtain ⟨forward, backward⟩ := related.destParams valid formed found dests kept values
    exact ⟨fun saved ran => let ⟨saved', ran', image⟩ := forward saved ran; ⟨saved', ran', fun _ => image⟩,
      fun saved' ran => let ⟨saved, ran', image⟩ := backward saved' ran; ⟨saved, ran', fun _ => image⟩⟩
  | true =>
    have exhausts := related.destParamsExhausted valid formed found dests kept values
    exact ⟨fun saved ran => let ⟨saved', ran'⟩ := exhausts.mpr ⟨saved, ran⟩; ⟨saved', ran', nofun⟩,
      fun saved' ran => let ⟨saved, ran'⟩ := exhausts.mp ⟨saved', ran⟩; ⟨saved, ran', nofun⟩⟩

/-- A retained operation transports the operand reads and the resolved
addresses, runs the same evaluator, installs the resulting store, places its
destination in either outcome mode, and advances with its effects. -/
theorem RegisterRenaming.opOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {dst : SSADest _ ty}
    {opcode types} {impl : lang.operation opcode types ty}
    {args : Args (SSARead _ lang.literal) types} {checks : List OperationCheck}
    {addresses : List (Sigma (Place language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.op dst impl args checks addresses)))
    (retained : owner certificate source.frame (.located origin (.op dst impl args checks addresses) : SSAOp lang) = none)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let inst := SSAInst.op dst impl args checks addresses
    let sourceStep (after : MemoryRegisters language profile) :=
      ssa.regView.metaView.InstructionStepWith source after false true
        (decodeInst (graphBase locals graph) inst) exhausting
    let targetStep (after : MemoryRegisters language profile) :=
      (erase certificate ssa).regView.metaView.InstructionStepWith target after false true
        (decodeInst (graphBase projectedLocals projected) inst) exhausting
    (∀ after, sourceStep after → ∃ after', targetStep after' ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', targetStep after' → ∃ after, sourceStep after ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  let op : SSAOp lang := .located origin (.op dst impl args checks addresses)
  have inGraph := List.mem_of_find?_eq_some blockFound
  have declared : ∀ arg ∈ args.ssaReads, ∀ r, arg.2 = .value r →
      ⟨arg.1, r⟩ ∈ graphDefs graph ∧ r.id ∉ erasedRegisters certificate source.frame := by
    rintro ⟨argTy, read⟩ member r eq
    change read = .value r at eq
    rw [eq] at member
    exact retained_instruction_use formed found inGraph fetch retained
      (List.mem_filterMap.mpr ⟨⟨argTy, .value r⟩, member, rfl⟩)
  have kept : ∀ d ∈ [(⟨ty, dst⟩ : Sigma (SSADest language.operands.Ty))],
      DestRetained certificate source.frame locals graph d := by
    intro d member
    obtain rfl := List.mem_singleton.mp member
    apply retained_destination formed found inGraph fetch retained
    · intro v defined
      simpa [opDefs] using defined
    · intro root named
      simp only [SSAOp.placeRoots]
      exact List.mem_append_left _ named
    · intro fact listed
      simp only [SSAInst.formationFacts]
      exact List.mem_append_left _ listed
  have addressDeclarations := retained_operation_addresses formed found inGraph fetch retained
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
      (stored : old.ParamOutcome [⟨ty, decodeDest base dst⟩] [value] before saved exhausting)
      (image : exhausting = false → RegisterRenaming certificate ssa saved saved') :
      exhausting = false → RegisterRenaming certificate ssa {saved.advance with effects := saved.effects ++ effects}
        {saved'.advance with effects := saved'.effects ++ effects} := by
    intro normal
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have saved_image := image normal
    have advanced := saved_image.advance ((point.2.2.1.trans frame).symm ▸ found)
      ((point.1.trans blockId).symm ▸ blockFound) ((point.2.1.trans pc).symm ▸ fetch)
      ((point.2.2.1.trans frame).symm ▸ retained)
    exact ⟨advanced.frame, advanced.callers, advanced.bytes, advanced.ownership,
      advanced.nextAddressId, congrArg (· ++ effects) saved_image.effects, advanced.exhausted⟩
  dsimp only
  constructor
  · intro after ran
    simp only [Memory.InstructionStepWith, decodeInst, Bool.false_or, ite_true] at ran
    obtain ⟨values, afterReads, resolved, result, effects, changed, saved, read, trap, addr,
      evaluated, stores, wrote, rfl⟩ := ran
    obtain ⟨read', readRun', readImage⟩ := reads.forward read
    obtain ⟨prep, resolve, frame, blockId, pc⟩ := prepare read readImage
    have eval := prep.operation (operands := resolved) (opcode := opcode) (types := types)
      (ty := ty) (values := values) (result := result) (effects := effects) (changed := changed)
    have frameNew : (Memory.applyOperation (Memory.prepareAddresses afterReads addressPlaces) false changed).frame =
        source.frame := frame
    have writes := eval.2.destOutcome valid formed (frameNew.symm ▸ found) [⟨ty, dst⟩]
      (frameNew.symm ▸ kept) [result] exhausting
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
    simp only [Memory.InstructionStepWith, decodeInst, Bool.false_or, ite_true] at ran
    obtain ⟨values, afterReads, resolved, result, effects, changed, saved, read, trap, addr,
      evaluated, stores, wrote, rfl⟩ := ran
    obtain ⟨left, readRun, readImage⟩ := reads.backward read
    obtain ⟨prep, resolve, frame, blockId, pc⟩ := prepare readRun readImage
    have eval := prep.operation (operands := resolved) (opcode := opcode) (types := types)
      (ty := ty) (values := values) (result := result) (effects := effects) (changed := changed)
    have frameNew : (Memory.applyOperation (Memory.prepareAddresses left addressPlaces) false changed).frame =
        source.frame := frame
    have writes := eval.2.destOutcome valid formed (frameNew.symm ▸ found) [⟨ty, dst⟩]
      (frameNew.symm ▸ kept) [result] exhausting
    dsimp only at writes
    simp only [frameNew] at writes
    obtain ⟨saved', wrote', savedImage⟩ := writes.2 _ wrote
    refine ⟨_, ⟨values, left, resolved, result, effects, changed, saved', readRun, trap,
      resolve.symm.trans addr, eval.1.mp evaluated, ?_, wrote', rfl⟩,
      finish frameNew blockId pc wrote' savedImage⟩
    change List.map Prod.fst changed.addressedValues =
      List.map Prod.fst (Memory.operationStore (Memory.prepareAddresses left addressPlaces) false).addressedValues
    rw [← prep.operationStore false]
    exact stores

/-- Lift an instruction transport in both outcome modes to the actual
register-view step at a retained fetch. -/
theorem RegisterRenaming.retainedStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none)
    (transport : ∀ exhausting : Bool,
      let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
      let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
      let left := decodeRegOp (graphBase locals graph) op
      let right := decodeRegOp (graphBase projectedLocals projected) op
      (∀ after, ssa.regView.opStep source after left exhausting →
        ∃ after', (erase certificate ssa).regView.opStep target after' right exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
      (∀ after', (erase certificate ssa).regView.opStep target after' right exhausting →
        ∃ after, ssa.regView.opStep source after left exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa after after'))) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') := by
  apply related.step_of_outcomes
  · apply related.retainedOutcome found blockFound fetch retained false
    obtain ⟨forward, backward⟩ := transport false
    exact ⟨fun after ran => let ⟨after', ran', image⟩ := forward after ran; ⟨after', ran', image rfl⟩,
      fun after' ran => let ⟨after, ran', image⟩ := backward after' ran; ⟨after, ran', image rfl⟩⟩
  · obtain ⟨old, new⟩ := related.retainedFetch found blockFound fetch retained true
    obtain ⟨forward, backward⟩ := transport true
    exact ⟨fun ⟨after', ran'⟩ => let ⟨after, ran, _⟩ := backward after' ((new after').mp ran');
        ⟨after, (old after).mpr ran⟩,
      fun ⟨after, ran⟩ => let ⟨after', ran', _⟩ := forward after ((old after).mp ran);
        ⟨after', (new after').mpr ran'⟩⟩

/-- A fetched retained operation, with a register or place destination,
transports through the actual register-view step, including exhaustion. -/
theorem RegisterRenaming.retainedOpStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {dst : SSADest _ ty}
    {opcode types} {impl : lang.operation opcode types ty}
    {args : Args (SSARead _ lang.literal) types} {checks : List OperationCheck}
    {addresses : List (Sigma (Place language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.op dst impl args checks addresses)))
    (retained : owner certificate source.frame (.located origin (.op dst impl args checks addresses) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') :=
  related.retainedStep found blockFound fetch retained fun exhausting =>
    related.opOutcome valid formed found blockFound fetch retained exhausting

/-- A retained destination is decoded at the two frame bases with related
roots and the same field path. -/
theorem DestRetained.decoded {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {dest : Sigma (SSADest language.operands.Ty)} (kept : DestRetained certificate fn locals graph dest) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
    framePlaceImage certificate fn locals graph (decodeDest (graphBase locals graph) dest.2).logical.root =
        some (decodeDest (graphBase projectedLocals projected) dest.2).logical.root ∧
      (decodeDest (graphBase projectedLocals projected) dest.2).logical.path =
        (decodeDest (graphBase locals graph) dest.2).logical.path := by
  obtain ⟨ty, dest⟩ := dest
  cases dest with
  | reg v => exact ⟨placeImage_of_register certificate fn _ _ v kept.2, rfl⟩
  | place place =>
    obtain ⟨⟨nominal, declared⟩, rootKept⟩ := kept
    exact ⟨framePlaceImage_of_local declared rootKept, rfl⟩

/-- Two retained destinations overlap on one side exactly when they overlap on
the other: the frame image is injective on surviving keys and keeps paths. -/
theorem DestRetained.disjoint {certificate : List ZSTComponent} {fn : FnId}
    {locals : LocalTypes language.operands.Ty} {graph : SSAGraph lang}
    {left right : Sigma (SSADest language.operands.Ty)}
    (leftKept : DestRetained certificate fn locals graph left)
    (rightKept : DestRetained certificate fn locals graph right) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate fn)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate fn).contains row.1)
    let base := graphBase locals graph
    let base' := graphBase projectedLocals projected
    placesDisjoint (decodeDest base' left.2).logical (decodeDest base' right.2).logical ↔
      placesDisjoint (decodeDest base left.2).logical (decodeDest base right.2).logical := by
  obtain ⟨leftMaps, leftPath⟩ := leftKept.decoded
  obtain ⟨rightMaps, rightPath⟩ := rightKept.decoded
  dsimp only at leftMaps leftPath rightMaps rightPath ⊢
  unfold placesDisjoint
  rw [leftPath, rightPath]
  refine or_congr_left (not_congr ⟨fun same => ?_, fun same => ?_⟩)
  · exact framePlaceImage_kept_injective leftMaps (same ▸ rightMaps)
  · rw [same] at leftMaps
    exact Option.some.inj (leftMaps.symm.trans rightMaps)

/-- A retained add-with-overflow transports its two ordered reads, the
disjointness test, both destination placements in either outcome mode, and the
cursor advance. -/
theorem RegisterRenaming.overflowOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {t : IntTy} {dst : SSADest _ (lang.intTy t)} {flag : SSADest _ lang.bool}
    {lhs rhs : SSARead _ lang.literal (lang.intTy t)}
    (fetch : block.body[source.instruction]? = some (.located origin (.addWithOverflow t dst flag lhs rhs)))
    (retained : owner certificate source.frame (.located origin (.addWithOverflow t dst flag lhs rhs) : SSAOp lang) = none)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let inst := SSAInst.addWithOverflow t dst flag lhs rhs
    let sourceStep (after : MemoryRegisters language profile) :=
      ssa.regView.metaView.InstructionStepWith source after false true
        (decodeInst (graphBase locals graph) inst) exhausting
    let targetStep (after : MemoryRegisters language profile) :=
      (erase certificate ssa).regView.metaView.InstructionStepWith target after false true
        (decodeInst (graphBase projectedLocals projected) inst) exhausting
    (∀ after, sourceStep after → ∃ after', targetStep after' ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', targetStep after' → ∃ after, sourceStep after ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  have inGraph := List.mem_of_find?_eq_some blockFound
  let base := graphBase locals graph
  let old := ssa.regView.metaView
  let dests : List (Sigma (SSADest language.operands.Ty)) := [⟨_, dst⟩, ⟨_, flag⟩]
  have retainedDest (d : Sigma (SSADest language.operands.Ty)) (member : d ∈ dests) :
      DestRetained certificate source.frame locals graph d := by
    apply retained_destination formed found inGraph fetch retained
    · intro v defined
      simp only [dests, List.mem_cons, List.not_mem_nil, or_false] at member
      rcases member with rfl | rfl <;> simp [opDefs, defined]
    · intro root named
      simp only [dests, List.mem_cons, List.not_mem_nil, or_false] at member
      rcases member with rfl | rfl <;> simp [SSAOp.placeRoots, named]
    · intro fact listed
      simp only [dests, List.mem_cons, List.not_mem_nil, or_false] at member
      rcases member with rfl | rfl <;> simp [SSAInst.formationFacts, listed]
  have disjoint := DestRetained.disjoint (retainedDest _ List.mem_cons_self)
    (retainedDest _ (List.mem_cons_of_mem _ List.mem_cons_self))
  have declaredRead (operand : SSARead _ lang.literal (lang.intTy t))
      (used : ∀ reg, operand = .value reg → (reg.id, lang.intTy t) ∈
        SSAOp.regUses (.located origin (.addWithOverflow t dst flag lhs rhs) : SSAOp lang)) :
      ∀ reg, operand = .value reg → ⟨lang.intTy t, reg⟩ ∈ graphDefs graph ∧
        reg.id ∉ erasedRegisters certificate source.frame :=
    fun reg eq => retained_instruction_use formed found inGraph fetch retained (used reg eq)
  have lhsDeclared := declaredRead lhs (fun reg eq => by
    subst eq
    simp [SSAOp.regUses, SSAInst.regUses, SSAInst.reads])
  have rhsDeclared := declaredRead rhs (fun reg eq => by
    subst eq
    simp [SSAOp.regUses, SSAInst.regUses, SSAInst.reads])
  have firstRead := related.readSSA valid formed found lhs lhsDeclared
  have secondRead {value : language.operands.Val} {left right : MemoryRegisters language profile}
      (ran : old.readValue source (BIR.registerRead base lhs) = some (value, left))
      (image : RegisterRenaming certificate ssa left right) :
      let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
      let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
      ReadRenaming certificate ssa (old.readValue left (BIR.registerRead base rhs))
        ((erase certificate ssa).regView.metaView.readValue right
          (BIR.registerRead (graphBase projectedLocals projected) rhs)) := by
    have fn := (Memory.readValue_frame ran).frame
    have read := image.readSSA valid formed (fn.symm ▸ found) rhs (fn.symm ▸ rhsDeclared)
    simp only [fn] at read
    exact read
  have placement {value value' : language.operands.Val} {left left' right' : MemoryRegisters language profile}
      (ran : old.readValue source (BIR.registerRead base lhs) = some (value, left))
      (ran' : old.readValue left (BIR.registerRead base rhs) = some (value', left'))
      (image : RegisterRenaming certificate ssa left' right') (values : List language.operands.Val) :
      let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
      let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
      let src := destParamsAt base dests
      let dst := destParamsAt (graphBase projectedLocals projected) dests
      let new := (erase certificate ssa).regView.metaView
      (∀ saved, old.ParamOutcome src values left' saved exhausting →
        ∃ saved', new.ParamOutcome dst values right' saved' exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) ∧
      (∀ saved', new.ParamOutcome dst values right' saved' exhausting →
        ∃ saved, old.ParamOutcome src values left' saved exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) := by
    have fn := (Memory.readValue_frame ran').frame.trans (Memory.readValue_frame ran).frame
    have placed := image.destOutcome valid formed (fn.symm ▸ found) dests (fn.symm ▸ retainedDest) values exhausting
    simp only [fn] at placed
    exact placed
  have finish {value value' : language.operands.Val} {left left' saved saved' : MemoryRegisters language profile}
      {values : List language.operands.Val}
      (ran : old.readValue source (BIR.registerRead base lhs) = some (value, left))
      (ran' : old.readValue left (BIR.registerRead base rhs) = some (value', left'))
      (stored : old.ParamOutcome (destParamsAt base dests) values left' saved exhausting)
      (image : exhausting = false → RegisterRenaming certificate ssa saved saved') :
      exhausting = false → RegisterRenaming certificate ssa saved.advance saved'.advance := by
    intro normal
    have first := Memory.readValue_frame ran
    have second := Memory.readValue_frame ran'
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have frame := point.2.2.1.trans (second.frame.trans first.frame)
    exact (image normal).advance (frame.symm ▸ found)
      ((point.1.trans (second.block.trans first.block)).symm ▸ blockFound)
      ((point.2.1.trans (second.instruction.trans first.instruction)).symm ▸ fetch) (frame.symm ▸ retained)
  dsimp only
  simp only [Memory.InstructionStepWith, decodeInst, Bool.false_or, ite_true]
  constructor
  · rintro _ ⟨scalar, bool, separate, lv, left, rv, left', x, y, saved, ran, ran', lshape, rshape, stored, rfl⟩
    obtain ⟨right, run, image⟩ := firstRead.forward ran
    obtain ⟨right', run', image'⟩ := (secondRead ran image).forward ran'
    obtain ⟨saved', stored', savedImage⟩ := (placement ran ran' image' _).1 _ stored
    exact ⟨_, ⟨scalar, bool, disjoint.mpr separate, lv, right, rv, right', x, y, saved', run, run',
      lshape, rshape, stored', rfl⟩, finish ran ran' stored savedImage⟩
  · rintro _ ⟨scalar, bool, separate, lv, right, rv, right', x, y, saved', run, run', lshape, rshape, stored', rfl⟩
    obtain ⟨left, ran, image⟩ := firstRead.backward run
    obtain ⟨left', ran', image'⟩ := (secondRead ran image).backward run'
    obtain ⟨saved, stored, savedImage⟩ := (placement ran ran' image' _).2 _ stored'
    exact ⟨_, ⟨scalar, bool, disjoint.mp separate, lv, left, rv, left', x, y, saved, ran, ran',
      lshape, rshape, stored, rfl⟩, finish ran ran' stored savedImage⟩

/-- A fetched retained add-with-overflow transports through the actual
register-view step, including exhaustion of materialized destinations. -/
theorem RegisterRenaming.retainedOverflowStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {t : IntTy} {dst : SSADest _ (lang.intTy t)} {flag : SSADest _ lang.bool}
    {lhs rhs : SSARead _ lang.literal (lang.intTy t)}
    (fetch : block.body[source.instruction]? = some (.located origin (.addWithOverflow t dst flag lhs rhs)))
    (retained : owner certificate source.frame (.located origin (.addWithOverflow t dst flag lhs rhs) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') :=
  related.retainedStep found blockFound fetch retained fun exhausting =>
    related.overflowOutcome valid formed found blockFound fetch retained exhausting

private theorem destructureCore {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile} {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {op : SSAOp lang} (fetch : block.body[source.instruction]? = some op)
    (retained : owner certificate source.frame op = none)
    {ty : language.operands.Ty} (bindings : List (FieldId × Sigma (SSADest language.operands.Ty)))
    (kept : ∀ d ∈ bindings.map Prod.snd, DestRetained certificate source.frame locals graph d)
    (srcOld srcNew : MemoryPlace language.operands.Ty ty) (exhausting : Bool)
    (read : ReadRenaming certificate ssa
      (ssa.regView.metaView.readValue source
        (if language.operands.isCopy ty then .copy srcOld else .move srcOld))
      ((erase certificate ssa).regView.metaView.readValue target
        (if language.operands.isCopy ty then .copy srcNew else .move srcNew))) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let bindOld := bindings.map fun b =>
      (b.1, (⟨b.2.1, decodeDest (graphBase locals graph) b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))
    let bindNew := bindings.map fun b =>
      (b.1, (⟨b.2.1, decodeDest (graphBase projectedLocals projected) b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))
    (∀ after, ssa.regView.metaView.InstructionStepWith source after false true
        (.destructure srcOld bindOld) exhausting →
      ∃ after', (erase certificate ssa).regView.metaView.InstructionStepWith target after' false true
        (.destructure srcNew bindNew) exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', (erase certificate ssa).regView.metaView.InstructionStepWith target after' false true
        (.destructure srcNew bindNew) exhausting →
      ∃ after, ssa.regView.metaView.InstructionStepWith source after false true
        (.destructure srcOld bindOld) exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  let old := ssa.regView.metaView
  let srcRead : MemoryRead _ lang.literal ty :=
    if language.operands.isCopy ty then .copy srcOld else .move srcOld
  have fields : (bindings.map fun b =>
      (b.1, (⟨b.2.1, decodeDest base' b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))).map
        (fun (field, dst) => (field, dst.1)) =
      (bindings.map fun b =>
        (b.1, (⟨b.2.1, decodeDest base b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))).map
        (fun (field, dst) => (field, dst.1)) := by
    simp only [List.map_map]
    rfl
  have selected (value : language.operands.Val) :
      (bindings.map fun b =>
        (b.1, (⟨b.2.1, decodeDest base' b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))).mapM
          (fun binding => language.field value [binding.1]) =
      (bindings.map fun b =>
        (b.1, (⟨b.2.1, decodeDest base b.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))).mapM
          (fun binding => language.field value [binding.1]) := by
    simp only [List.mapM_map]
    rfl
  have params (b : Nat) : (bindings.map fun binding =>
      (binding.1, (⟨binding.2.1, decodeDest b binding.2.2⟩ : Sigma (MemoryPlace language.operands.Ty)))).map
        Prod.snd = destParamsAt b (bindings.map Prod.snd) := by
    simp only [destParamsAt, List.map_map]
    rfl
  have placement {value : language.operands.Val} {left right : MemoryRegisters language profile}
      (ran : old.readValue source srcRead = some (value, left))
      (image : RegisterRenaming certificate ssa left right) (values : List language.operands.Val) :
      let new := (erase certificate ssa).regView.metaView
      (∀ saved, old.ParamOutcome (destParamsAt base (bindings.map Prod.snd)) values left saved exhausting →
        ∃ saved', new.ParamOutcome (destParamsAt base' (bindings.map Prod.snd)) values right saved' exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) ∧
      (∀ saved', new.ParamOutcome (destParamsAt base' (bindings.map Prod.snd)) values right saved' exhausting →
        ∃ saved, old.ParamOutcome (destParamsAt base (bindings.map Prod.snd)) values left saved exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) := by
    have fn := (Memory.readValue_frame ran).frame
    have placed := image.destOutcome valid formed (fn.symm ▸ found) _ (fn.symm ▸ kept) values exhausting
    simp only [fn] at placed
    exact placed
  have finish {value : language.operands.Val} {left saved saved' : MemoryRegisters language profile}
      {values : List language.operands.Val}
      (ran : old.readValue source srcRead = some (value, left))
      (stored : old.ParamOutcome (destParamsAt base (bindings.map Prod.snd)) values left saved exhausting)
      (image : exhausting = false → RegisterRenaming certificate ssa saved saved') :
      exhausting = false → RegisterRenaming certificate ssa saved.advance saved'.advance := by
    intro normal
    have first := Memory.readValue_frame ran
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have frame := point.2.2.1.trans first.frame
    exact (image normal).advance (frame.symm ▸ found) ((point.1.trans first.block).symm ▸ blockFound)
      ((point.2.1.trans first.instruction).symm ▸ fetch) (frame.symm ▸ retained)
  dsimp only
  simp only [Memory.InstructionStepWith]
  constructor
  · rintro _ ⟨value, left, values, saved, ran, split, chosen, stored, rfl⟩
    obtain ⟨right, run, image⟩ := read.forward ran
    rw [params] at stored
    obtain ⟨saved', stored', savedImage⟩ := (placement ran image _).1 _ stored
    refine ⟨_, ⟨value, right, values, saved', run, ?_, (selected value).trans chosen, ?_, rfl⟩,
      finish ran stored savedImage⟩
    · rw [fields]
      exact split
    · rw [params]
      exact stored'
  · rintro _ ⟨value, right, values, saved', run, split, chosen, stored', rfl⟩
    obtain ⟨left, ran, image⟩ := read.backward run
    rw [params] at stored'
    obtain ⟨saved, stored, savedImage⟩ := (placement ran image _).2 _ stored'
    refine ⟨_, ⟨value, left, values, saved, ran, ?_, (selected value).symm.trans chosen, ?_, rfl⟩,
      finish ran stored savedImage⟩
    · rw [← fields]
      exact split
    · rw [params]
      exact stored

/-- A retained destructure reads its register or materialized aggregate,
checks the same fields, places every retained binding in either outcome mode,
and advances. -/
theorem RegisterRenaming.destructureOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {src : SSAAggregate _ ty}
    {bindings : List (FieldId × Sigma (SSADest language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.destructure src bindings)))
    (retained : owner certificate source.frame (.located origin (.destructure src bindings) : SSAOp lang) = none)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let inst := SSAInst.destructure src bindings
    let sourceStep (after : MemoryRegisters language profile) :=
      ssa.regView.metaView.InstructionStepWith source after false true
        (decodeInst (graphBase locals graph) inst) exhausting
    let targetStep (after : MemoryRegisters language profile) :=
      (erase certificate ssa).regView.metaView.InstructionStepWith target after false true
        (decodeInst (graphBase projectedLocals projected) inst) exhausting
    (∀ after, sourceStep after → ∃ after', targetStep after' ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', targetStep after' → ∃ after, sourceStep after ∧
      (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  have inGraph := List.mem_of_find?_eq_some blockFound
  have kept : ∀ d ∈ bindings.map Prod.snd, DestRetained certificate source.frame locals graph d := by
    intro d member
    obtain ⟨binding, inBindings, rfl⟩ := List.mem_map.mp member
    apply retained_destination formed found inGraph fetch retained
    · intro v defined
      exact List.mem_flatMap.mpr ⟨binding, inBindings, defined⟩
    · intro root named
      simp only [SSAOp.placeRoots]
      exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨binding, inBindings, named⟩)
    · intro fact listed
      simp only [SSAInst.formationFacts]
      exact List.mem_append_right _ (List.mem_flatMap.mpr ⟨binding, inBindings, listed⟩)
  have core := destructureCore (target := target) (ty := ty) valid formed found blockFound fetch retained bindings kept
  cases src with
  | register v =>
    obtain ⟨defined, regKept⟩ := retained_instruction_use formed found inGraph fetch retained
      (ty := ty) (reg := v) (by simp [SSAOp.regUses, SSAInst.regUses])
    refine core _ _ exhausting ?_
    by_cases copied : language.operands.isCopy ty = true
    · simp only [copied, ↓reduceIte]
      exact related.readRegisterCopy valid formed found defined regKept
    · simp only [copied, Bool.false_eq_true, ↓reduceIte]
      exact related.readRegisterMove valid formed found defined regKept
  | materialized place =>
    have rootKept := keptOperation_root_kept retained (root := place.root)
      (by simp [SSAOp.placeRoots, SSAAggregate.roots])
    have localOk := retained_instruction_localOk formed found inGraph fetch
    simp only [ssaOpLocalOk, Bool.and_eq_true, InstructionFacts.check, List.all_eq_true] at localOk
    have placeOk := localOk.1.2.1 (.place place) (by simp [SSAInst.formationFacts])
    cases declared : AList.lookup locals place.root with
    | none => simp [OperandFact.check, placeValid, declared] at placeOk
    | some nominal =>
      refine core _ _ exhausting ?_
      by_cases copied : language.operands.isCopy ty = true
      · simp only [copied, ↓reduceIte]
        exact related.readMaterialized formed found declared rootKept .copy
      · simp only [copied, Bool.false_eq_true, ↓reduceIte]
        exact related.readMaterialized formed found declared rootKept .move

/-- A fetched retained destructure transports through the actual
register-view step, including exhaustion of materialized bindings. -/
theorem RegisterRenaming.retainedDestructureStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {origin : Origin} {ty : language.operands.Ty} {src : SSAAggregate _ ty}
    {bindings : List (FieldId × Sigma (SSADest language.operands.Ty))}
    (fetch : block.body[source.instruction]? = some (.located origin (.destructure src bindings)))
    (retained : owner certificate source.frame (.located origin (.destructure src bindings) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') :=
  related.retainedStep found blockFound fetch retained fun exhausting =>
    related.destructureOutcome valid formed found blockFound fetch retained exhausting

/-- A retained synthetic transfer reads its operands in order, places them in
its retained materialized destinations in either outcome mode, and advances. -/
theorem RegisterRenaming.transferOutcome {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {site : CFGSite} {dests : List (Sigma (Place language.operands.Ty))}
    {args : List (Sigma (SSARead language.operands.Ty lang.literal))}
    (fetch : block.body[source.instruction]? = some (.synthetic site (.transfer dests args)))
    (retained : owner certificate source.frame (.synthetic site (.transfer dests args) : SSAOp lang) = none)
    (exhausting : Bool) :
    let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
    let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
    let op : SSAOp lang := .synthetic site (.transfer dests args)
    let left := decodeRegOp (graphBase locals graph) op
    let right := decodeRegOp (graphBase projectedLocals projected) op
    (∀ after, ssa.regView.opStep source after left exhausting →
      ∃ after', (erase certificate ssa).regView.opStep target after' right exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) ∧
    (∀ after', (erase certificate ssa).regView.opStep target after' right exhausting →
      ∃ after, ssa.regView.opStep source after left exhausting ∧
        (exhausting = false → RegisterRenaming certificate ssa after after')) := by
  have inGraph := List.mem_of_find?_eq_some blockFound
  let projected := {graph with blocks := graph.blocks.map (eraseBlock certificate source.frame)}
  let projectedLocals := locals.filter (fun row => !(erasedRoots certificate source.frame).contains row.1)
  let base := graphBase locals graph
  let base' := graphBase projectedLocals projected
  let old := ssa.regView.metaView
  let slots : List (Sigma (SSADest language.operands.Ty)) := dests.map fun d => ⟨d.1, .place d.2⟩
  have localOk := retained_instruction_localOk formed found inGraph fetch
  simp only [ssaOpLocalOk, Bool.and_eq_true, List.all_eq_true] at localOk
  have kept : ∀ d ∈ slots, DestRetained certificate source.frame locals graph d := by
    intro d member
    obtain ⟨dest, listed, rfl⟩ := List.mem_map.mp member
    have rootKept := keptOperation_root_kept retained (root := dest.2.root)
      (List.mem_map_of_mem (f := fun d : Sigma (Place language.operands.Ty) => d.2.root) listed)
    have placeOk := localOk.1.2 dest listed
    cases declared : AList.lookup locals dest.2.root with
    | none => simp [placeValid, declared] at placeOk
    | some nominal => exact ⟨⟨nominal, declared⟩, rootKept⟩
  have declaredArgs : ∀ arg ∈ args, ∀ reg, arg.2 = .value reg →
      ⟨arg.1, reg⟩ ∈ graphDefs graph ∧ reg.id ∉ erasedRegisters certificate source.frame := by
    rintro ⟨argTy, read⟩ member reg eq
    change read = .value reg at eq
    rw [eq] at member
    exact retained_instruction_use formed found inGraph fetch retained
      (List.mem_filterMap.mpr ⟨⟨argTy, .value reg⟩, member, rfl⟩)
  have reads := related.readSSAOperands valid formed found args declaredArgs
  have params (b : Nat) : (dests.map fun d =>
      (⟨d.1, ⟨d.2, .materialized⟩⟩ : Sigma (MemoryPlace language.operands.Ty))) = destParamsAt b slots := by
    simp only [slots, destParamsAt, List.map_map]
    rfl
  have types (b : Nat) : (args.map (BIR.operand (lang := lang) b)).map Sigma.fst = args.map Sigma.fst := by
    simp only [List.map_map]
    rfl
  have placement {values : List language.operands.Val} {left right : MemoryRegisters language profile}
      (ran : old.readOperands (args.map (BIR.operand base)) source = some (values, left))
      (image : RegisterRenaming certificate ssa left right) :
      let new := (erase certificate ssa).regView.metaView
      (∀ saved, old.ParamOutcome (destParamsAt base slots) values left saved exhausting →
        ∃ saved', new.ParamOutcome (destParamsAt base' slots) values right saved' exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) ∧
      (∀ saved', new.ParamOutcome (destParamsAt base' slots) values right saved' exhausting →
        ∃ saved, old.ParamOutcome (destParamsAt base slots) values left saved exhausting ∧
          (exhausting = false → RegisterRenaming certificate ssa saved saved')) := by
    have fn := (Memory.readOperands_frame ran).frame
    have placed := image.destOutcome valid formed (fn.symm ▸ found) _ (fn.symm ▸ kept) values exhausting
    simp only [fn] at placed
    exact placed
  have finish {values : List language.operands.Val} {left saved saved' : MemoryRegisters language profile}
      (ran : old.readOperands (args.map (BIR.operand base)) source = some (values, left))
      (stored : old.ParamOutcome (destParamsAt base slots) values left saved exhausting)
      (image : exhausting = false → RegisterRenaming certificate ssa saved saved') :
      exhausting = false → RegisterRenaming certificate ssa saved.advance saved'.advance := by
    intro normal
    have first := Memory.readOperands_frame ran
    have point := Concrete.Memory.SSARenaming.paramOutcomePoint stored
    have frame := point.2.2.1.trans first.frame
    exact (image normal).advance (frame.symm ▸ found) ((point.1.trans first.block).symm ▸ blockFound)
      ((point.2.1.trans first.instruction).symm ▸ fetch) (frame.symm ▸ retained)
  dsimp only
  simp only [decodeRegOp, RegView.opStep]
  constructor
  · rintro _ ⟨values, left, saved, ran, typed, stored, rfl⟩
    obtain ⟨right, run, image⟩ := reads.forward ran
    rw [params] at stored
    obtain ⟨saved', stored', savedImage⟩ := (placement ran image).1 _ stored
    refine ⟨_, ⟨values, right, saved', run, (types _).trans ((types _).symm.trans typed), ?_, rfl⟩,
      finish ran stored savedImage⟩
    rw [params]
    exact stored'
  · rintro _ ⟨values, right, saved', run, typed, stored', rfl⟩
    obtain ⟨left, ran, image⟩ := reads.backward run
    rw [params] at stored'
    obtain ⟨saved, stored, savedImage⟩ := (placement ran image).2 _ stored'
    refine ⟨_, ⟨values, left, saved, ran, (types _).trans ((types _).symm.trans typed), ?_, rfl⟩,
      finish ran stored savedImage⟩
    rw [params]
    exact stored

/-- A fetched retained synthetic transfer transports through the actual
register-view step, including exhaustion of its destinations. -/
theorem RegisterRenaming.retainedTransferStep {certificate : List ZSTComponent} {ssa : SSA lang profile}
    (valid : ZSTValid language ssa certificate) (formed : ssa.RegisterFormation (language := language))
    {source target : MemoryRegisters language profile}
    (related : RegisterRenaming certificate ssa source target) {locals graph}
    (found : AList.lookup ssa.functions source.frame = some (locals, graph))
    {block : SSABlock lang} (blockFound : graph.blocks.toList.find? (·.id == source.block) = some block)
    {site : CFGSite} {dests : List (Sigma (Place language.operands.Ty))}
    {args : List (Sigma (SSARead language.operands.Ty lang.literal))}
    (fetch : block.body[source.instruction]? = some (.synthetic site (.transfer dests args)))
    (retained : owner certificate source.frame (.synthetic site (.transfer dests args) : SSAOp lang) = none) :
    (∀ after, ssa.regView.Step source after →
      ∃ after', (erase certificate ssa).regView.Step target after' ∧
        RegisterRenaming certificate ssa after after') ∧
    (∀ after', (erase certificate ssa).regView.Step target after' →
      ∃ after, ssa.regView.Step source after ∧ RegisterRenaming certificate ssa after after') :=
  related.retainedStep found blockFound fetch retained fun exhausting =>
    related.transferOutcome valid formed found blockFound fetch retained exhausting

end Concrete.SSA.ZSTErasure
