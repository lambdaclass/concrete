import Concrete.Memory.SSARenamingSim.Operands

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open Concrete.Contracts (Steps)

private theorem DestRenames.resultShape {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {ty} {dst : MemoryPlace _ ty} {dest}
    (rename : DestRenames before dst dest after) :
    (∃ place, dst = ⟨place, .materialized⟩ ∧ dest = .place place ∧ after = before) ∨
    (∃ root reg, dst = ⟨⟨root, []⟩, .virtual⟩ ∧ dest = .reg reg ∧
      after = updateRho before root (some ⟨ty, .value reg⟩)) := by
  cases rename with
  | materialized => exact .inl ⟨_, rfl, rfl, rfl⟩
  | virtual => exact .inr ⟨_, _, rfl, rfl, rfl⟩

private theorem StoredLoadPrefix.writeDestination {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx loads op before after ty value} {dst : MemoryPlace EarlyTy ty} {dest}
    {p q saved : MemoryRegisters (sliceLanguage slice) profile}
    (atOp : StoredLoadPrefix ssa fn block idx loads op)
    (formed : ssa.WF (language := sliceLanguage slice))
    (handoff : source.HandoffWF (language := sliceLanguage slice))
    (destination : DestRenames (language := sliceLanguage slice) before dst dest after)
    (point : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (frame : q.frame = fn)
    (checked : SSARenamingCheck.PlaceChecked source fn dst)
    (defined : ∀ reg, dest = .reg reg → ⟨ty, reg⟩ ∈ opDefs op)
    (fresh : ∀ reg, dest = .reg reg → ∀ root argTy (other : SSAValue _ argTy),
      before root = some ⟨argTy, .value other⟩ → other.id ≠ reg.id)
    (write : source.Writes p dst value saved) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ targetSaved, target.WriteParams [⟨ty, decodeDest base dest⟩] [value] q targetSaved false ∧
      InstructionPoint source target base after saved targetSaved ∧
      LinearRegisterCoverage target base targetSaved ∧
      (∀ place, dest = .place place → place.root.id < base) := by
  dsimp only
  rcases destination.resultShape with ⟨place, dstEq, destEq, envEq⟩ | ⟨root, reg, dstEq, destEq, envEq⟩
  · subst dst dest after
    have tracked := write_tracked write
    have live := (point.backing place.root tracked).live.symm.trans (write_live write)
    obtain ⟨targetSaved, wrote, related⟩ := point.afterMaterializedWrite write
    obtain ⟨_, _, _, lookup, _, _, _⟩ := atOp.stored
    have below := materialized_lt_graphBase lookup
      (frame ▸ (point.frame ▸ (point.metadata.classes _ _ tracked).trans tracked.choose_spec.2))
    have belowBase := (SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below
    have writes := Memory.WriteParams.cons (by rw [ite_eq_left live]) wrote (.nil _)
    refine ⟨targetSaved, writes, related, coverage.afterWrites writes ?_, fun other eq => ?_⟩
    · intro row member
      cases List.mem_singleton.mp member
      exact .inl belowBase
    · cases eq
      exact belowBase
  · subst dst dest after
    obtain ⟨typed, virtual, mutable⟩ := atOp.definitionReady formed (defined reg rfl)
    let root := (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root
    have targetClass : ssa.regView.metaView.classAt q.frame root = some .virtual := frame.symm ▸ virtual
    have targetType : ssa.regView.metaView.rootType q.frame root = some ty := frame.symm ▸ typed
    obtain ⟨targetSaved, writes⟩ := registerParam_of_available targetType targetClass
      (frame.symm ▸ mutable) (point.targetDetached _ targetClass) point.targetOwnershipBounded
      (coverage.available targetType)
    obtain ⟨rootTy, sourceDeclared, sourceClass, projected, _⟩ := checked
    have copy := projected rfl ▸ Concrete.Memory.virtualRootType_copy handoff sourceClass sourceDeclared
    refine ⟨targetSaved, writes, point.afterVirtualResult write targetClass writes (fresh reg rfl _ _ _),
      coverage.afterWrites writes ?_, nofun⟩
    intro row member
    cases List.mem_singleton.mp member
    exact .inr ⟨targetType, copy⟩

private theorem decodedDestinationsDisjoint {language : CoreLanguage}
    {a b : language.operands.Ty} {left : SSADest _ a} {right : SSADest _ b} {base}
    (disjoint : left.Disjoint right)
    (belowLeft : ∀ place, left = .place place → place.root.id < base)
    (belowRight : ∀ place, right = .place place → place.root.id < base) :
    placesDisjoint (decodeDest (language := language) base left).logical
      (decodeDest (language := language) base right).logical := by
  cases left <;> cases right
  · exact .inl fun equal => disjoint (Nat.add_left_cancel (congrArg PlaceId.id equal))
  · rename_i reg place
    exact .inl fun equal => by
      have same := congrArg PlaceId.id equal
      change base + reg.id = place.root.id at same
      have below := belowRight place rfl
      omega
  · rename_i place reg
    exact .inl fun equal => by
      have same := congrArg PlaceId.id equal
      change place.root.id = base + reg.id at same
      have below := belowLeft place rfl
      omega
  · exact disjoint

private theorem updatedRegisterOrigin {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {env : Rho language.operands.Ty lang.literal} {name root ty argTy}
    {reg : SSAValue _ ty} {other : SSAValue _ argTy}
    (found : updateRho env root (some ⟨ty, .value reg⟩) name = some ⟨argTy, .value other⟩) :
    other.id = reg.id ∨ env name = some ⟨argTy, .value other⟩ := by
  unfold updateRho at found
  split at found
  · cases found
    exact .inl rfl
  · exact .inr found

/-- Execute the two stored operands and both checked-add destination writes. -/
theorem StoredInstRenaming.checkedAdd {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin t dst flag lhs rhs}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .addWithOverflow t dst flag lhs rhs⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.addWithOverflow t dst flag lhs rhs))
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage view.metaView base targetNext := by
  dsimp only
  obtain ⟨before, middle, afterReads, afterSum, after, leftLoads, rightLoads, leftArg, rightArg,
    sumDest, flagDest, targetBlock, atIndex, left, right, sumRename, flagRename, apart, atOp, fresh⟩ :=
    stored.checkedParts
  refine ⟨before, after, targetBlock, atIndex - (leftLoads ++ rightLoads).length, ?_⟩
  intro p q next frame label pc stacked step
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have srcFrame := stacked.active.frame.trans frame
  let point := srcFrame ▸ stacked.active
  let coverage := srcFrame ▸ stacked.coverage
  obtain ⟨intType, boolType, _, lv, pt, rv, ps, x, y, saved, first, second, intLeft, intRight,
    ⟨mid, sumWrite, flagWrite⟩, rfl⟩ := step
  let renamed : OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before
      [⟨_, lhs⟩, ⟨_, rhs⟩] (leftLoads ++ rightLoads) [⟨_, leftArg⟩, ⟨_, rightArg⟩] afterReads :=
    .cons left ((List.append_nil rightLoads) ▸ OperandsRename.cons right .nil)
  have eval : source.readOperands [⟨_, lhs⟩, ⟨_, rhs⟩] p = some ([lv, rv], ps) := by
    have tail : source.readOperands [⟨_, rhs⟩] pt = some ([rv], ps) :=
      Option.bind_eq_some_iff.mpr ⟨(rv, ps), second, rfl⟩
    exact Option.bind_eq_some_iff.mpr ⟨(lv, pt), first,
      Option.bind_eq_some_iff.mpr ⟨([rv], ps), tail, rfl⟩⟩
  have checkReads : ∀ (arg : Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)),
      arg ∈ [⟨_, lhs⟩, ⟨_, rhs⟩] → SSARenamingCheck.ReadChecked source fn arg.2 := by
    intro arg member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact checked.2.2.1
    · exact checked.2.2.2
  obtain ⟨final, ticks, _, run, initializes⟩ := atOp.interval.runOperands formed renamed frame label pc point
    fresh checkReads coverage eval
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, backing, _⟩ :=
    atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨_, _, qs, evaluated, replayed, consumed⟩ := atOp.interval.consumeOperands formed renamed point
    stacked.handoff (srcFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (eval.symm.trans evaluated))
  have vacant := atOp.interval.coverageAfterOperands formed renamed frame finalFrame
    backing.targetUnique coverage initializes replayed
  have postFrame := (Memory.readOperands_frame replayed).frame.trans finalFrame
  have sumDefined : ∀ reg, sumDest = .reg reg → ⟨_, reg⟩ ∈
      opDefs (.located origin (.addWithOverflow t sumDest flagDest leftArg rightArg)) := by
    intro reg eq
    rw [eq]
    simp [opDefs, destDefs]
  have flagDefined : ∀ reg, flagDest = .reg reg → ⟨_, reg⟩ ∈
      opDefs (.located origin (.addWithOverflow t sumDest flagDest leftArg rightArg)) := by
    intro reg eq
    rw [eq]
    simp [opDefs, destDefs]
  obtain ⟨sumSaved, sumWrites, sumPoint, sumVacant, sumBelow⟩ :=
    atOp.writeDestination formed stacked.handoff sumRename consumed vacant postFrame checked.1
      sumDefined (fun reg eq name argTy other bound =>
        fresh name argTy other (renamed.lookupBefore bound) _ (List.mem_append_right _ (.head _))
          ⟨_, reg⟩ (sumDefined reg eq)) sumWrite
  have sumFrame := (writeParamsPoint sumWrites).2.2.1.trans postFrame
  have flagFresh : ∀ reg, flagDest = .reg reg → ∀ name argTy (other : SSAValue _ argTy),
      afterSum name = some ⟨argTy, .value other⟩ → other.id ≠ reg.id := by
    intro reg eq name argTy other slot
    have defined := flagDefined reg eq
    have incoming (old : afterReads name = some ⟨argTy, .value other⟩) :=
      fresh name argTy other (renamed.lookupBefore old) _ (List.mem_append_right _ (.head _))
        ⟨_, reg⟩ defined
    rcases sumRename.resultShape with ⟨_, _, _, rfl⟩ | ⟨root, sumReg, _, sumEq, rfl⟩
    · exact incoming slot
    · rcases updatedRegisterOrigin (language := sliceLanguage slice)
        (lang := sliceLoweringLanguage slice) slot with same | old
      · rw [sumEq, eq] at apart
        exact fun equal => apart (same.symm.trans equal)
      · exact incoming old
  obtain ⟨targetSaved, flagWrites, result, covered, flagBelow⟩ :=
    atOp.writeDestination formed stacked.handoff flagRename sumPoint sumVacant sumFrame checked.2.1
      flagDefined flagFresh flagWrite
  have writes : view.metaView.WriteParams [⟨_, decodeDest base sumDest⟩, ⟨_, decodeDest base flagDest⟩]
      [.scalar (.int t (wrapping t .add x y)), .scalar (.bool (decide (ConcreteSpec.Core.checked t .add x y = .error .overflow)))]
      qs targetSaved false := by
    cases sumWrites with
    | cons began write tail =>
      cases tail
      exact Memory.WriteParams.cons began write flagWrites
  change (view.metaView.readValue final (BIR.registerRead base leftArg) >>= _) = _ at replayed
  obtain ⟨⟨firstVal, qt⟩, firstRead, tail⟩ := Option.bind_eq_some_iff.mp replayed
  obtain ⟨⟨later, qu⟩, tailRead, last⟩ := Option.bind_eq_some_iff.mp tail
  obtain ⟨⟨secondVal, state⟩, secondRead, tailEq⟩ := Option.bind_eq_some_iff.mp tailRead
  have eqTail : ([secondVal], state) = (later, qu) := Option.some.inj tailEq
  obtain ⟨tailValues, tailState⟩ := Prod.mk.inj eqTail
  subst later
  subst state
  have eq : ([firstVal, secondVal], qu) = ([lv, rv], qs) := Option.some.inj last
  simp only [Prod.mk.injEq, List.cons.injEq, and_true] at eq
  obtain ⟨⟨sameFirst, sameSecond⟩, sameState⟩ := eq
  subst firstVal
  subst secondVal
  subst qu
  refine ⟨final, targetSaved.advance, ticks, (atOp.atOperation finalFrame finalBlock finalPC).mpr ?_,
    result.advanceSource.advanceTarget, covered⟩
  exact ⟨intType, boolType, decodedDestinationsDisjoint apart sumBelow flagBelow, lv, qt, rv, qs,
    x, y, targetSaved, firstRead, secondRead, intLeft, intRight, writes, rfl⟩

private theorem StoredLoadPrefix.throughOperation {slice : Slice} {profile : Profile}
    {ssa : SSA (sliceLoweringLanguage slice) profile} {fn block idx loads op}
    (stored : StoredLoadPrefix ssa fn block idx loads op) :
    StoredLoadInterval ssa fn block (idx + 1) (loads ++ [op]) := by
  obtain ⟨locals, graph, image, lookup, found, interval, fetched⟩ := stored.stored
  obtain ⟨inside, foundOp⟩ := List.getElem?_eq_some_iff.mp fetched
  refine ⟨locals, graph, image, lookup, found, ?_⟩
  obtain ⟨bounded, layout⟩ := interval
  refine ⟨by simp only [List.length_append, List.length_cons, List.length_nil, Nat.zero_add]; omega, ?_⟩
  rw [List.take_succ_eq_append_getElem inside, foundOp]
  have offset : idx + 1 - (loads ++ [op]).length = idx - loads.length := by
    simp
  rw [offset, List.drop_append_of_le_length, layout]
  rw [List.length_take, Nat.min_eq_left (by omega)]
  exact Nat.sub_le ..

/-- A checked operation consumes its decoded operands and writes the result
through its materialized destination or a definition of the renamed register. -/
theorem StoredInstRenaming.operation {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .op dst op args checks addresses⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa before p q →
        source.InstructionStep p next false (.op dst op args checks addresses) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  obtain ⟨before, afterReads, after, loads, operands, dest, targetBlock, atIndex, rename, destination, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, after, targetBlock, atIndex - loads.length, ?_⟩
  intro p q next frame atBlock pc stacked step
  have callerFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [callerFrame] at point coverage
  obtain ⟨values, ps, resolved, result, effects, changed, pSaved, evaluated,
    normal, resolution, ran, _, sourceWrite, rfl⟩ := step
  obtain ⟨rfl, computed, rfl, rfl⟩ := ran
  have nilAddresses := mapM_nil_of_result_nil resolution
  subst addresses
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  let view := ssa.regView (language := sliceLanguage slice)
  let target := view.metaView
  have reads : source.readOperands (typedArgs args) p = some (values, ps) :=
    (readArgs_eq_readOperands args p).symm.trans evaluated
  obtain ⟨final, steps, _, run, initializes⟩ := atOp.interval.runOperands formed rename.operands frame atBlock pc point fresh
    checked.2.1 coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, finalBacking, _⟩ :=
    atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, targetRead, evaluatedSource, replayed, prepared⟩ :=
    atOp.interval.consumeOperands formed rename.operands point stacked.handoff (callerFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans evaluatedSource))
  have argsRead : target.readArgs (decodeArgs base operands) final = some (values, targetRead) :=
    (readArgs_eq_readOperands (decodeArgs base operands) final).trans
      ((typedArgs_decode base operands).symm ▸ replayed)
  have sourceStore := point.toInstructionBacking.noAddressesAfterArgs evaluated
  change source.Writes (Memory.applyOperation ps false (Memory.operationStore ps false)) _ result pSaved at sourceWrite
  rw [Memory.applyOperation_id sourceStore] at sourceWrite
  have targetStore := Memory.operationStore_addressed_nil
    (logical := false) prepared.targetUnaddressed.1 prepared.targetUnaddressed.2
  have readFrame : targetRead.frame = fn := (Memory.readOperands_frame replayed).frame.trans finalFrame
  have afterReadsCoverage := atOp.interval.coverageAfterOperands formed rename.operands
    frame finalFrame finalBacking.targetUnique coverage initializes replayed
  have defined : ∀ reg, dest = .reg reg → ⟨ty, reg⟩ ∈
      opDefs (.located origin (.op dest op operands checks [])) := by
    intro reg eq
    rw [eq]
    simp [opDefs, destDefs]
  obtain ⟨targetSaved, writes, resultPoint, vacant, _⟩ :=
    atOp.writeDestination formed stacked.handoff destination prepared afterReadsCoverage readFrame checked.1
      defined (fun reg eq name argTy other slot =>
        fresh name argTy other (rename.operands.lookupBefore slot) _
          (List.mem_append_right _ (.head _)) ⟨ty, reg⟩ (defined reg eq)) sourceWrite
  have targetCompute : (sliceLanguage slice).operation target.declarations opcode types ty values profile.memoryTarget []
      (Memory.operationStore targetRead false) result [] (Memory.operationStore targetRead false) :=
    ⟨rfl, prepared.metadata.declarations ▸ computed, rfl, rfl⟩
  have advanceEffects (state : MemoryRegisters (sliceLanguage slice) profile) :
      {state.advance with effects := state.effects ++ []} = state.advance := by
    cases state
    simp [MemoryRegisters.advance]
  refine ⟨final, targetSaved.advance, steps, (atOp.atOperation finalFrame finalBlock finalIndex).mpr ?_,
    (advanceEffects pSaved).symm ▸ resultPoint.advanceSource.advanceTarget, vacant⟩
  refine ⟨values, targetRead, [], result, [], Memory.operationStore targetRead false, targetSaved,
    argsRead, normal, rfl, targetCompute, rfl, ?_, (advanceEffects targetSaved).symm⟩
  change target.WriteParams [⟨ty, decodeDest base dest⟩] [result]
    (Memory.applyOperation targetRead false (Memory.operationStore targetRead false)) targetSaved false
  rw [Memory.applyOperation_id targetStore]
  exact writes

private theorem registerOriginAtLocated {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile} {view : RegView lang profile}
    {q : MemoryRegisters language profile} {body header origin inst}
    (bodyAt : view.bodyAt q.frame q.block = some body)
    (headerAt : view.metaView.blockAt q = some header)
    (location : body[q.instruction]? = some (.located origin inst)) :
    view.trapOrigin q = some origin := by
  unfold RegView.trapOrigin
  rw [bodyAt, headerAt]
  dsimp only [bind, Option.bind]
  rw [location]

private theorem StoredLoadPrefix.locatedOrigin {slice : Slice} {profile : Profile}
    {ssa : ReferenceSSA.Register.EarlySSA slice profile} {fn block idx loads origin instruction}
    (stored : StoredLoadPrefix ssa fn block idx loads (.located origin instruction))
    {q : MemoryRegisters (sliceLanguage slice) profile}
    (frame : q.frame = fn) (atBlock : q.block = block) (pc : q.instruction = idx) :
    (ssa.regView (language := sliceLanguage slice)).trapOrigin q = some origin := by
  obtain ⟨locals, graph, image, lookup, found, _, located⟩ := stored.stored
  obtain ⟨body, header⟩ := registerBlock (ssa := ssa) (q := q)
    (frame.symm ▸ lookup) (atBlock.symm ▸ found)
  have atPC := (congrArg (fun n => image.body[n]?) pc).trans located
  let decode := decodeRegOp (language := sliceLanguage slice) (lang := sliceLoweringLanguage slice) (graphBase locals graph)
  have fetched := (List.getElem?_map (f := decode) (l := image.body) (i := q.instruction)).trans (congrArg (Option.map decode) atPC)
  exact registerOriginAtLocated body header fetched


/-- A trapping operation executes the checked load prefix and
observes the source trap at the corresponding located operation. -/
theorem StoredInstRenaming.operationTrap {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .op dst op args checks addresses⟩)
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ before targetBlock start,
      ∀ (p q : MemoryRegisters (sliceLanguage slice) profile) sourceBlock kind,
        source.blockAt p = some sourceBlock →
        sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩ →
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        p.resourceExhausted = false → q.resourceExhausted = false →
        StackedInstructionPoint source ssa before p q →
        source.instructionTrap p (.op dst op args checks addresses) = some kind →
        ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
          source.terminalObservation p = view.terminalObservation final ∧
          view.trapOrigin final = some origin := by
  obtain ⟨before, _, _, loads, operands, dest, targetBlock, atIndex, rename, _, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, targetBlock, atIndex - loads.length, ?_⟩
  intro p q sourceBlock kind sourceFound sourceOp frame atBlock pc sourceRunning targetRunning stacked trap
  have callerFrame := stacked.active.frame.trans frame
  have point := stacked.active
  have coverage := stacked.coverage
  rw [callerFrame] at point coverage
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have trapped :
      (source.readArgs args p).bind (fun out => Memory.firstTrap (.operator opcode) out.1 checks) =
        some kind := trap
  obtain ⟨⟨values, ps⟩, sourceRead, first⟩ := Option.bind_eq_some_iff.mp trapped
  have evaluation : source.readOperands (typedArgs args) p = some (values, ps) :=
    (readArgs_eq_readOperands args p).symm.trans sourceRead
  obtain ⟨final, steps, running, run, _⟩ := atOp.interval.runOperands formed rename.operands frame atBlock pc
    point fresh checked.2.1 coverage evaluation
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ := atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, targetState, evaluated, replayed, _⟩ :=
    atOp.interval.consumeOperands formed rename.operands point stacked.handoff (callerFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluation.symm.trans evaluated))
  have targetRead : view.metaView.readArgs (decodeArgs base operands) final = some (values, targetState) :=
    (readArgs_eq_readOperands (decodeArgs base operands) final).trans
      ((typedArgs_decode base operands).symm ▸ replayed)
  let located : SSAOp (sliceLoweringLanguage slice) := .located origin
    (.op dest op operands checks (addresses.map fun p => ⟨p.1, p.2.logical⟩))
  have targetTrap : view.opTrap final (decodeRegOp base located) = some (kind, origin) := by
    have evaluated : (view.metaView.readArgs (decodeArgs base operands) final).bind
        (fun out => Memory.firstTrap (.operator opcode) out.1 checks) = some kind :=
      targetRead.symm ▸ first
    exact congrArg (Option.map (·, origin)) evaluated
  refine ⟨final, steps, ?_, atOp.locatedOrigin finalFrame finalBlock finalIndex⟩
  have targetObs := atOp.observationAtOperation finalFrame finalBlock finalIndex (running.trans targetRunning)
  refine Eq.trans ?_ targetObs.symm
  let render (selected : Option (TrapKind × Origin)) (project : _) : Option Observation := do
    let (kind, site) ← selected
    let .trapped status kind _ ← (sliceLanguage slice).hostedResult (.trapped kind site.operation) | none
    return .trapped status kind site.lexical (trapDiagnostic project kind site.operation site.lexical)
  refine Eq.trans ?_ (Eq.trans (congrArg (render · source.project) targetTrap.symm)
    (congrArg (render _) static.header.1.symm))
  unfold Memory.terminalObservation
  rw [sourceRunning, sourceFound]
  simp only [Bool.false_eq_true, ↓reduceIte, bind, Option.bind]
  rw [sourceOp]
  exact congrArg (fun selected => selected.bind fun t => render (some (t, origin)) source.project) trap

end Concrete.Memory.SSARenaming
