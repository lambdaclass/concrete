import Concrete.Memory.SSARenamingSim.ScalarPayload
import Concrete.Memory.SSARenamingSim.Residual
import Concrete.Memory.SSARenamingSim.ControlCursor
import Concrete.Memory.SSARenamingSim.OperandSchedule

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA
open SSARenamingCheck

variable {slice : Slice} {profile : Profile}
variable {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}

/-- The checker fixes both the guard interval and the continuation of a
residual add. The continuation consumes its own leading assignment. -/
structure ResidualCursor
    (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) (p q : MemoryRegisters (sliceLanguage slice) profile)
    (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (before afterReads : Register.Env slice) (loads : Register.Body slice)
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy ((sliceLoweringLanguage slice).bool))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (label : BlockId) (pc : Nat) (edge : CFGEdge (Register.TypedRead slice))
    (next : Register.EarlySSABlock slice) (param : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (resume : Register.Env slice)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice) := fun _ _ _ _ _ _ => True) : Prop where
  rename : InstRenames.ResidualAdd source ssa p.frame p.block p.instruction before afterReads inst loads
    t dst sum flag lhs rhs ⟨p.frame, label, .instruction pc⟩ edge next param resume
  fetched : ∃ block, source.blockAt p = some block ∧ block.body[p.instruction]? = some inst
  checked : InstructionChecked source p.frame inst.instruction
  bindings : ∀ block, source.blockAt p = some block → BindingRoute source p block before
  stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q
  block : q.block = label
  pc : q.instruction = pc - loads.length
  continueAt : ∀ successor targetNext, SplitPosition p successor targetNext next dst.storage →
    StackedInstructionPoint source ssa (continuation := continuation) resume successor targetNext →
    SegmentPoint source ssa program (continuation := continuation) successor targetNext

/-- The residual constructor of the checked segment supplies the actual
stored add and the suffix at its unique checked continuation. -/
theorem SegmentPoint.residual
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    {block : EarlyMemBlock slice} {inst}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block) (fetch : block.body[p.instruction]? = some inst)
    (residual : inst.instruction.HasResidualAdd) :
    ∃ before afterReads loads t dst sum flag lhs rhs label pc edge next param resume,
      ResidualCursor source ssa program (continuation := continuation) p q inst before afterReads loads t dst sum flag lhs rhs
        label pc edge next param resume := by
  obtain ⟨sourceBlock, locals, graph, stored, before, prelude, suffix, origins, finalRho, finalBlock,
    consumed, last, foundSource, blockId, graphAt, storedAt, pieces, cursor, segment, ending, evidence,
    binding, stacked⟩ := point.route
  cases Option.some.inj (found.symm.trans foundSource)
  have head := (List.getElem?_eq_some_iff.mp fetch).1
  have prefixEq : block.body.drop p.instruction = inst :: block.body.drop (p.instruction + 1) := by
    exact (List.drop_eq_getElem_cons head).trans
      (congrArg (· :: block.body.drop (p.instruction + 1)) (List.getElem?_eq_some_iff.mp fetch).2)
  have expose := Eq.mp (congrArg (fun body => SegmentRenames source ssa p.frame block.id p.instruction before body
    stored prelude suffix origins finalRho finalBlock consumed last) prefixEq) segment
  cases expose with
  | ordinary rename _ _ =>
    cases rename
    case operation => exact False.elim ((by assumption : ¬ _) residual)
    all_goals cases residual
  | residual rename leading body rest =>
    rename_i loads afterReads t dst sum flag lhs rhs edge next param resume leadingOps suffix
    have storedId := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == q.block) storedAt)
    have lifted := Eq.mp (congrArg (fun blockId => InstRenames.ResidualAdd source ssa p.frame blockId
      p.instruction before afterReads inst loads t dst sum flag lhs rhs
        ⟨p.frame, stored.id, .instruction (prelude.length + loads.length)⟩ edge next param resume) blockId) rename
    refine ⟨before, afterReads, loads, t, dst, sum, flag, lhs, rhs, stored.id, prelude.length + loads.length,
      edge, next, param, resume, ⟨lifted, ⟨block, found, fetch⟩, (evidence _ _ fetch).1, ?_, stacked,
        storedId.symm, cursor.trans (Nat.add_sub_cancel _ _).symm, ?_⟩⟩
    · intro other matched
      cases Option.some.inj (found.symm.trans matched)
      exact binding
    intro successor targetNext position aligned
    obtain ⟨_, _, _, _, lookup, _, _, _, _, _, _, _, nextAt, _, _⟩ := rename.guard.stored
    cases Option.some.inj (graphAt.symm.trans lookup)
    have nextId := eq_of_beq (Array.find?_some
      (p := fun b : Register.EarlySSABlock slice => b.id == edge.target) nextAt)
    have fetchNext : source.blockAt successor = some block := by
      unfold Memory.blockAt at found ⊢
      rw [position.sourceFrame, position.sourceBlock]
      exact found
    have leadingLength : leadingOps.length = if dst.storage = .materialized then 1 else 0 := by
      cases storage : dst.storage <;>
        exact (congrArg List.length leading).trans (by simp [storage])
    exact ⟨block, locals, graph, next, resume, leadingOps, suffix, next.boundaryOrigins,
      finalRho, finalBlock, consumed, last, fetchNext, blockId.trans position.sourceBlock.symm,
      position.sourceFrame.symm ▸ graphAt, (nextId.symm.trans position.targetBlock.symm) ▸ nextAt,
      body, position.targetPC.trans leadingLength.symm,
      position.sourceFrame.symm ▸ position.sourcePC.symm ▸ rest, position.sourceFrame.symm ▸ ending,
      position.sourceFrame.symm ▸ evidence,
      binding.residualAdvance fetch position.sourceFrame position.sourcePC lifted, aligned⟩

private theorem residualArguments_unique {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {inst : MemoryInst lang} {t dst l r l' r'}
    (first : inst.ResidualPlainAdd t dst l r) (second : inst.ResidualPlainAdd t dst l' r') :
    l = l' ∧ r = r' := by
  cases first
  cases second
  exact ⟨rfl, rfl⟩

private theorem residualOperandIndices {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {siteLeft siteRight before after start middle ty l r
      leftLoads rightLoads lhs rhs}
    (left : ReadRenames (language := language) (lang := lang) siteLeft before (ty := ty) l leftLoads lhs middle)
    (right : ReadRenames (language := language) (lang := lang) siteRight middle (ty := ty) r rightLoads rhs after) :
    operandLoadIndex start leftLoads = operandReadIndex start ⟨ty, l⟩ ∧
    operandLoadIndex (start + leftLoads.length) rightLoads =
      operandReadIndex (if (operandReadIndex start ⟨ty, l⟩).isSome then start + 1 else start) ⟨ty, r⟩ := by
  have leftIndex := left.loadIndex (start := start)
  have rightIndex := right.loadIndex (start := start + leftLoads.length)
  exact ⟨leftIndex.1.symm, rightIndex.1.symm.trans
    (congrArg (fun n => operandReadIndex n ⟨ty, r⟩) leftIndex.2.symm)⟩

/-- The guard cursor retains the operand run that led to the actual
checked add position. Its source state is still before the instruction. -/
structure ResidualLoaded
    (source : EarlyMem slice profile) (ssa : Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa) (p start loaded : MemoryRegisters (sliceLanguage slice) profile)
    (inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice)))
    (before afterReads : Register.Env slice) (loads : Register.Body slice)
    (t : IntTy) (dst : MemoryPlace EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (sum : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (flag : SSAValue EarlyTy ((sliceLoweringLanguage slice).bool))
    (lhs rhs : SSARead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (label : BlockId) (pc : Nat) (edge : CFGEdge (Register.TypedRead slice))
    (next : Register.EarlySSABlock slice) (param : SSAValue EarlyTy ((sliceLoweringLanguage slice).intTy t))
    (resume : Register.Env slice)
    (continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice) := fun _ _ _ _ _ _ => True) : Prop where
  startPoint : ResidualCursor source ssa program (continuation := continuation) p start inst before afterReads loads t dst sum flag lhs rhs
    label pc edge next param resume
  frame : loaded.frame = p.frame
  block : loaded.block = label
  atGuard : loaded.instruction = pc
  run : ∀ l r middle leftLoads rightLoads,
    inst.instruction.ResidualPlainAdd t dst l r →
    ReadRenames (language := sliceLanguage slice) (.instOperand p.frame p.block p.instruction 0)
      before l leftLoads lhs middle →
    ReadRenames (language := sliceLanguage slice) (.instOperand p.frame p.block p.instruction 1)
      middle r rightLoads rhs afterReads →
    loads = leftLoads ++ rightLoads →
    OperandLoadRun source ssa p.frame label loads pc
      0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p start loaded

/-- Establish the loaded residual cursor and its ranked interval from the
whole source run. Every actual target load tick follows the schedule. -/
theorem ResidualCursor.load
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (point : ResidualCursor source ssa program (continuation := continuation) p q inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ loaded, ResidualLoaded source ssa program (continuation := continuation) p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume ∧
      Nonempty (OperandSchedule (ssa.regView (language := sliceLanguage slice)) q loaded loads.length) := by
  obtain ⟨block, found, fetched⟩ := point.fetched
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, pieces⟩ := point.rename.operands
  let stored := point.rename.storedLoadPrefix.interval
  obtain ⟨loaded, _, run⟩ := point.rename.prepareLoads point.checked formed point.stacked found fetched running
    safe reached point.stacked.active.frame.symm point.block point.pc shape left right pieces
  have backing := point.stacked.active.toInstructionBacking
  obtain ⟨_, _, _, frame, block, atPC, _⟩ := (stored.simulateLoadPrefix formed backing run).2
  refine ⟨loaded, ⟨point, frame, block, atPC, ?_⟩, ?_⟩
  · intro l' r' middle' first second shape' left' right' pieces'
    obtain ⟨hLeft, hRight⟩ := residualArguments_unique shape shape'
    subst l' r'
    obtain ⟨firstIndex, secondIndex⟩ := residualOperandIndices (start := 0) left right
    obtain ⟨firstAgain, secondAgain⟩ := residualOperandIndices (start := 0) left' right'
    have same : ([(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] :
        List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) × Option Nat)) =
        [(⟨_, l⟩, operandLoadIndex 0 first), (⟨_, r⟩, operandLoadIndex first.length second)] := by
      have rightEq : operandLoadIndex leftLoads.length rightLoads = operandLoadIndex first.length second :=
        (congrArg (fun n => operandLoadIndex n rightLoads) (Nat.zero_add _).symm).trans
          ((secondIndex.trans secondAgain.symm).trans (congrArg (fun n => operandLoadIndex n second) (Nat.zero_add _)))
      let leftArg : Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) := ⟨_, l⟩
      let rightArg : Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) := ⟨_, r⟩
      exact (congrArg (fun i => [(leftArg, i), (rightArg, operandLoadIndex leftLoads.length rightLoads)])
        (firstIndex.trans firstAgain.symm)).trans
        (congrArg (fun i => [(leftArg, operandLoadIndex 0 first), (rightArg, i)]) rightEq)
    exact Eq.mp (congrArg (fun indexed =>
      OperandLoadRun source ssa p.frame label loads pc 0 indexed p q loaded) same) run
  · exact Eq.mp (congrArg (fun count => Nonempty (OperandSchedule
      (ssa.regView (language := sliceLanguage slice)) q loaded count)) (Nat.sub_zero _))
      (OperandLoadRun.schedule stored formed run backing)

/-- The checker-certified source bindings survive the two operand reads
exactly when the residual continuation retains their renamings. -/
theorem ResidualCursor.capturesReady
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (cursor : ResidualCursor source ssa program (continuation := continuation) p q inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (l r : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ((sliceLoweringLanguage slice).intTy t))
    (ps : MemoryRegisters (sliceLanguage slice) profile) (values : List EarlyValue)
    (shape : inst.instruction.ResidualPlainAdd t dst l r)
    (read : source.readArgs (.cons l (.cons r .nil)) p = some (values, ps)) :
    ∀ root ty arg, afterReads root = some ⟨ty, arg⟩ →
      ∃ value, source.loadValue (language := sliceLanguage slice) ps (ty := ty) ⟨⟨root, []⟩, .virtual⟩ = some value := by
  letI := (sliceLanguage slice).typeDecidableEq
  obtain ⟨block, found, fetch⟩ := cursor.fetched
  have within := Nat.le_of_lt (List.getElem?_eq_some_iff.mp fetch).1
  have backed := (cursor.bindings block found).backed found within cursor.stacked.handoff cursor.stacked.declared reached
  obtain ⟨left, right, middle, leftLoads, rightLoads, operands, first, second, _⟩ := cursor.rename.operands
  obtain ⟨sameLeft, sameRight⟩ := residualArguments_unique operands shape
  subst left right
  have reads := (readArgs_eq_readOperands (.cons l (.cons r .nil)) p).symm.trans read
  have afterRead := backed.readOperands reads
  have fromEnv : RhoWithin (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice)
      before (fun root ty => ∃ arg, before root = some ⟨ty, arg⟩) := fun _ _ arg bound => ⟨arg, bound⟩
  have preserved := second.within (first.within fromEnv)
  simp only [typedArgs, List.flatMap_cons, List.flatMap_nil, List.append_nil, BindingEvent.after_append] at afterRead
  intro root ty arg bound
  obtain ⟨declared, virtual, backing⟩ := afterRead root ty (preserved root ty arg bound)
  exact backing.load declared virtual

/-- The checked definitions provide the two destination registers. Both
operands are read through the actual loaded checkpoint before the writes. -/
theorem ResidualLoaded.addProgress
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (point : ResidualLoaded source ssa program (continuation := continuation) p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ guard, view.StepOutcome loaded guard false ∧
      ∀ actual mode, view.StepOutcome loaded actual mode → mode = false ∧ actual = guard := by
  let rename := point.startPoint.rename
  let stacked := point.startPoint.stacked
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
  let atOp := rename.storedLoadPrefix
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, split⟩ := rename.operands
  have run := point.run l r middle leftLoads rightLoads shape left right split
  obtain ⟨lv, pm, rv, ps, leftRead, rightRead, leftValue, rightValue, prepared, _⟩ :=
    atOp.twoOperands formed left right split stacked.active rename.fresh run
  have sourceRead : source.readOperands [⟨_, l⟩, ⟨_, r⟩] p = some ([lv, rv], ps) :=
    Option.bind_eq_some_iff.mpr ⟨_, leftRead, Option.bind_eq_some_iff.mpr
      ⟨([rv], ps), Option.bind_eq_some_iff.mpr ⟨_, rightRead, rfl⟩, rfl⟩⟩
  obtain ⟨x, y, evaluated⟩ := (IntegerState.reached reached).residualOperands sourceRead
  obtain ⟨sameLeft, tail⟩ := List.cons.inj evaluated
  have sameRight := List.cons.inj tail |>.1
  subst lv rv
  obtain ⟨ql, readLeft⟩ := registerRead_of_value prepared.targetUnaddressed.1 prepared.targetOwnershipBounded leftValue
  have same := scalarRegisterRead_state readLeft
  subst ql
  obtain ⟨qr, readRight⟩ := registerRead_of_value prepared.targetUnaddressed.1 prepared.targetOwnershipBounded rightValue
  have same := scalarRegisterRead_state readRight
  subst qr
  obtain ⟨sumType, sumClass, sumMutable⟩ := atOp.definitionReady formed (reg := sum) (by simp [opDefs, destDefs])
  obtain ⟨flagType, flagClass, flagMutable⟩ := atOp.definitionReady formed (reg := flag) (by simp [opDefs, destDefs])
  obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, apart, _⟩ := rename.guard.stored
  let defs : List (Sigma (SSAValue EarlyTy)) := [⟨_, sum⟩, ⟨_, flag⟩]
  let values : List EarlyValue := [.scalar (.int t (wrapping t .add x y)),
    .scalar (.bool (decide (checked t .add x y = .error .overflow)))]
  have distinct : (defs.map (·.2.id)).Nodup := by simpa [defs] using apart
  have isCopy : ∀ row ∈ defs, (sliceLanguage slice).operands.isCopy row.1 = true := by
    intro row member
    rcases List.mem_cons.mp member with rfl | later
    · cases t <;> rfl
    · cases List.mem_singleton.mp later
      rfl
  have ready : ∀ row ∈ defs,
      let root := (BIR.register (language := sliceLanguage slice) base row.2).logical.root
      view.metaView.rootType loaded.frame root = some row.1 ∧
      view.metaView.classAt loaded.frame root = some .virtual ∧
      ((AList.lookup view.metaView.mutableLocals loaded.frame).getD []).contains root = true := by
    intro row member
    rcases List.mem_cons.mp member with rfl | later
    · exact point.frame.symm ▸ ⟨sumType, sumClass, sumMutable⟩
    · cases List.mem_singleton.mp later
      exact point.frame.symm ▸ ⟨flagType, flagClass, flagMutable⟩
  obtain ⟨stored, writes, _⟩ := prepared.toInstructionBacking.writeRegisterParams (values := values)
    (show defs.length = values.length from rfl) distinct ready (fun row member _ => isCopy row member)
  have intTy : (sliceLanguage slice).scalarType ((sliceLoweringLanguage slice).intTy t) = some (.int t) := rfl
  have boolTy : (sliceLanguage slice).scalarType (sliceLoweringLanguage slice).bool = some .bool := rfl
  have disjoint : (BIR.register (language := sliceLanguage slice) base sum).logical.root ≠
      (BIR.register (language := sliceLanguage slice) base flag).logical.root :=
    fun same => apart (Nat.add_left_cancel (congrArg PlaceId.id same))
  have planned : view.StepOutcome loaded stored.advance false :=
    (atOp.atOperation point.frame point.block point.atGuard).mpr
      ⟨intTy, boolTy, .inl disjoint, _, loaded, _, loaded, x, y, stored, readLeft, readRight, rfl, rfl, writes, rfl⟩
  refine ⟨stored.advance, planned, ?_⟩
  intro actual mode actualTick
  obtain ⟨_, _, _, _, _, _, _, _, _, _, first, second, leftEq, rightEq, batch, rfl⟩ :=
    (atOp.atOperation point.frame point.block point.atGuard).mp actualTick
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (readLeft.symm.trans first))
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (readRight.symm.trans second))
  cases leftEq
  cases rightEq
  obtain ⟨normal, same⟩ := virtualParamOutcome_unique (fun row member => by
    change row ∈ defs.map (fun reg => ⟨reg.1, BIR.register (language := sliceLanguage slice) base reg.2⟩) at member
    obtain ⟨reg, found, rfl⟩ := List.mem_map.mp member
    exact (ready reg found).2.1) writes batch
  exact ⟨normal, congrArg MemoryRegisters.advance same.symm⟩

/-- The branch reads the freshly written overflow flag. The success edge
reads the checked sum and captures in the continuation's parameter order. -/
theorem ResidualLoaded.branchProgress
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded guard : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume}
    (point : ResidualLoaded source ssa program (continuation := continuation) p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ finish, view.StepOutcome guard finish false ∧
      ∀ actual mode, view.StepOutcome guard actual mode → mode = false ∧ actual = finish := by
  let rename := point.startPoint.rename
  let stacked := point.startPoint.stacked
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
  obtain ⟨_, positioned, _, l, r, ps, x, y, shape, reads, atGuard, coverage, wrapped, overflow⟩ :=
    rename.guardPoint formed stacked.active stacked.coverage point.run point.frame point.block point.atGuard add
  have guardFrame := positioned.guardFrame.trans point.frame
  obtain ⟨locals, graph, block, idx, lookup, _, found, _, _, slot, last, _, _, _, split⟩ := rename.guard.stored
  obtain ⟨_, _, yes, _, ending, yesArgs, _⟩ := split
  have counter := OccurrenceSlot.instruction.inj slot
  have guardPC := positioned.guardPC.trans ((congrArg (· + 1) (point.atGuard.trans counter)).trans last)
  have guardBlock := positioned.guardBlock.trans point.block
  have foundGuard := guardBlock.symm ▸ found
  have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
  let fail := decide (checked t .add x y = .error .overflow)
  have flagValue : operandValue view.metaView base guard (.value flag) = some (.scalar (.bool fail)) := overflow
  obtain ⟨tested, testRead⟩ := registerRead_of_value atGuard.targetUnaddressed.1 atGuard.targetOwnershipBounded flagValue
  have flagUnchanged : tested = guard := (Memory.copyRead_iff ..).mp testRead |>.2.2.2
  subst tested
  have condition := Eq.mp (congrArg (fun offset => view.metaView.readValue guard
    (BIR.registerRead offset (.value flag)) = some (.scalar (.bool fail), guard)) baseEq) testRead
  have choice : (sliceLanguage slice).operands.test (.scalar (.bool fail)) = some fail := rfl
  have selected : ∃ values, view.metaView.readOperands
      ((if fail then yes else edge).arguments.map (BIR.operand (graphBase locals graph))) guard =
      some (values, guard) := by
    cases h : fail with
    | true =>
      refine ⟨[], ?_⟩
      change view.metaView.readOperands (yes.arguments.map (BIR.operand (graphBase locals graph))) guard = _
      exact Eq.mp (congrArg (fun args => view.metaView.readOperands
        (args.map (BIR.operand (graphBase locals graph))) guard = some ([], guard)) yesArgs.symm) rfl
    | false =>
      let carried := residualCarries (memory := source) p.frame afterReads dst
      have names := carrySlotReads (entries := carried)
        (fun entry member => by obtain ⟨root, ty, arg⟩ := entry; exact Register.carryBindings_lookup member)
      obtain ⟨_, _, middle, leftLoads, rightLoads, _, left, right, _⟩ := rename.operands
      have declared : RhoDeclared source p.frame afterReads := fun root ty arg bound =>
        stacked.declared root ty arg (left.lookupBefore (right.lookupBefore bound))
      obtain ⟨rest, ready, _⟩ := SlotsRead.runCopies names atGuard (fun _ _ _ bound => declared.copy stacked.handoff bound)
        (fun slot member => by
          obtain ⟨⟨root, ty, arg⟩, carriedMember, rfl⟩ := List.mem_map.mp member
          exact point.startPoint.capturesReady reached l r ps _ shape reads root ty arg (Register.carryBindings_lookup carriedMember))
      have sumValue : operandValue view.metaView base guard (.value sum) =
          some (.scalar (.int t (wrapping t .add x y))) := wrapped
      obtain ⟨after, sumRead⟩ := registerRead_of_value atGuard.targetUnaddressed.1 atGuard.targetOwnershipBounded sumValue
      have same := scalarRegisterRead_state sumRead
      subst after
      obtain ⟨edgeArgs, _, _, _⟩ := rename.continuation
      have argsEq : edge.arguments = ⟨_, .value sum⟩ :: carried.map Prod.snd := edgeArgs
      refine ⟨.scalar (.int t (wrapping t .add x y)) :: rest, ?_⟩
      change view.metaView.readOperands (edge.arguments.map (BIR.operand (graphBase locals graph))) guard = _
      with_unfolding_all rw [← baseEq, argsEq]
      exact Option.bind_eq_some_iff.mpr ⟨_, sumRead, Option.bind_eq_some_iff.mpr ⟨_, ready, rfl⟩⟩
  obtain ⟨values, args⟩ := selected
  have coverageAt : LinearRegisterCoverage view.metaView (graphBase locals graph) guard := baseEq ▸ coverage
  obtain ⟨finish, tick, _, _, _⟩ := registerBranch_of_reads formed lookup guardFrame foundGuard guardPC ending
    condition choice args atGuard.toInstructionBacking coverageAt
  exact ⟨finish, tick, fun _ _ actual => registerControl_unique (guardFrame.symm ▸ lookup) foundGuard guardPC
    (.inr ⟨_, _, _, ending⟩) tick actual⟩

/-- The two actual residual guard ticks either expose the checked trap
or resume the stored source continuation after its optional assignment. -/
theorem ResidualLoaded.commit
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume addMode branchMode}
    (point : ResidualLoaded source ssa program (continuation := continuation) p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    addMode = false ∧ branchMode = false ∧
    ((source.instructionTrap p inst.instruction = some .overflow ∧
        ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) finish inst.origin) ∨
      ∃ successor targetNext, (Memory.Execution (language := sliceLanguage slice)).step source p successor ∧
        successor.resourceExhausted = false ∧
        (match dst.storage with
          | .virtual => targetNext = finish
          | .materialized => (ssa.regView (language := sliceLanguage slice)).StepOutcome finish targetNext false ∧
              ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome finish actual mode →
                mode = false ∧ actual = targetNext) ∧
        SegmentPoint source ssa program (continuation := continuation) successor targetNext) := by
  obtain ⟨block, found, fetched⟩ := point.startPoint.fetched
  have progress (noTrap : source.instructionTrap p inst.instruction = none) :
      ∃ next, source.InstructionStep p next false inst.instruction false := by
    obtain ⟨_, _, _, _, _, shape, _⟩ := point.startPoint.rename.operands
    obtain ⟨origin, instruction⟩ := inst
    cases shape
    exact operation_steppable_of_safe safe reached running found fetched noTrap
  obtain ⟨normalAdd, normalBranch, outcome⟩ := point.startPoint.rename.commitSplit formed point.startPoint.stacked
    progress point.run point.frame point.block point.atGuard add branch
  refine ⟨normalAdd, normalBranch, ?_⟩
  rcases outcome with trap | ⟨successor, targetNext, step, assignment, aligned, position⟩
  · exact .inl trap
  · exact .inr ⟨successor, targetNext,
      instructionStep_hosted running (position.sourceRunning.trans running) found fetched step,
      position.sourceRunning.trans running, assignment, point.startPoint.continueAt successor targetNext position aligned⟩

/-- At the actual residual branch, the overflow arm agrees on the hosted
result. The non-overflow arm returns to the checked segment cursor. -/
theorem ResidualLoaded.commitHosted
    {source : EarlyMem slice profile} {ssa : Register.EarlySSA slice profile} {program}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile}
    {inst before afterReads loads t dst sum flag lhs rhs label pc edge next param resume addMode branchMode}
    (point : ResidualLoaded source ssa program (continuation := continuation) p q loaded inst before afterReads loads t dst sum flag lhs rhs
      label pc edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (running : p.resourceExhausted = false)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (loadedRunning : loaded.resourceExhausted = false)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    addMode = false ∧ branchMode = false ∧
    ((ResidualTrapAt (ssa.regView (language := sliceLanguage slice)) finish inst.origin ∧
        source.hostedResult p = (ssa.regView (language := sliceLanguage slice)).hostedResult finish) ∨
      ∃ successor targetNext, (Memory.Execution (language := sliceLanguage slice)).step source p successor ∧
        successor.resourceExhausted = false ∧
        (match dst.storage with
          | .virtual => targetNext = finish
          | .materialized => (ssa.regView (language := sliceLanguage slice)).StepOutcome finish targetNext false ∧
              ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome finish actual mode →
                mode = false ∧ actual = targetNext) ∧
        SegmentPoint source ssa program (continuation := continuation) successor targetNext) := by
  obtain ⟨normalAdd, normalBranch, outcome⟩ := point.commit formed safe running reached add branch
  refine ⟨normalAdd, normalBranch, ?_⟩
  rcases outcome with ⟨traps, atTrap⟩ | continues
  · have guardRunning := normalOutcome_running loadedRunning (normalAdd ▸ add)
    have finishRunning := normalOutcome_running guardRunning (normalBranch ▸ branch)
    obtain ⟨_, found, fetched⟩ := point.startPoint.fetched
    exact .inl ⟨atTrap, atTrap.reflectHosted static found fetched traps running finishRunning⟩
  · exact .inr continues

end Concrete.Memory.SSARenaming
