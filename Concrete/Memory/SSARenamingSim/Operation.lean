import Concrete.Memory.SSARenamingSim.Operands
import Concrete.Memory.SSARenamingSim.OperandSchedule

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
      (∀ place, dest = .place place → place.root.id < base) ∧
      (q.live.contains (decodeDest (language := sliceLanguage slice) base dest).logical.root = true ∨
        target.classAt q.frame (decodeDest (language := sliceLanguage slice) base dest).logical.root = some .virtual) := by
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
    refine ⟨targetSaved, writes, related, coverage.afterWrites writes ?_, (fun other eq => ?_), .inl live⟩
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
      coverage.afterWrites writes ?_, nofun, .inr targetClass⟩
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

private theorem DestRenames.resultDeclared {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {fn before after ty} {dst : MemoryPlace EarlyTy ty} {dest}
    (rename : DestRenames (language := sliceLanguage slice) before dst dest after)
    (checked : SSARenamingCheck.PlaceChecked source fn dst)
    (declared : RhoDeclared source fn before) : RhoDeclared source fn after := by
  rcases rename.resultShape with ⟨_, rfl, rfl, rfl⟩ | ⟨_, _, rfl, rfl, rfl⟩
  · exact declared
  · obtain ⟨_, typed, virtual, whole, _⟩ := checked
    exact declared.insert ⟨whole rfl ▸ typed, virtual⟩

private theorem availableBeforeWrite {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {target : Memory lang profile}
    {q saved : MemoryRegisters language profile} {row : Sigma (MemoryPlace language.operands.Ty)}
    {value root}
    (writes : target.WriteParams [row] [value] q saved false)
    (first : q.live.contains row.2.logical.root = true ∨
      target.classAt q.frame row.2.logical.root = some .virtual)
    (next : saved.live.contains root = true ∨ target.classAt saved.frame root = some .virtual) :
    q.live.contains root = true ∨ target.classAt q.frame root = some .virtual := by
  have written := writeParamsPoint writes
  rcases next with live | classified
  · obtain ⟨opened, stored, opens, wrote, tail⟩ := normalParameterCons writes
    cases tail
    have active := writes_preserve_live wrote ▸ List.contains_iff_mem.mp live
    split at opens
    · exact .inl (List.contains_iff_mem.mpr (opens ▸ active))
    · rename_i absent
      have virtual := first.resolve_left absent
      rcases opens.2 with ⟨_, rfl⟩ | ⟨classified, _⟩
      · rcases List.mem_cons.mp active with rfl | later
        · exact .inr virtual
        · exact .inl (List.contains_iff_mem.mpr later)
      · cases virtual.symm.trans classified
  · exact .inr (written.2.2.1 ▸ classified)

/-- A checked-add instruction advances the corresponding source and
target program counters within their current blocks. -/
structure CheckedAddPosition {slice : Slice} {profile : Profile}
    (p q next targetNext : MemoryRegisters (sliceLanguage slice) profile) (count : Nat) : Prop where
  sourceFrame : next.frame = p.frame
  sourceBlock : next.block = p.block
  sourcePC : next.instruction = p.instruction + 1
  sourceRunning : next.resourceExhausted = p.resourceExhausted
  targetBlock : targetNext.block = q.block
  targetPC : targetNext.instruction = q.instruction + count + 1

/-- Execute the two stored operands and both checked-add destination writes. -/
theorem StoredLoadPrefix.checkedAdd {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin t dst flag lhs rhs}
    {before middle afterReads afterSum after leftLoads rightLoads leftArg rightArg sumDest flagDest targetBlock atIndex}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    (atOp : StoredLoadPrefix ssa fn targetBlock atIndex (leftLoads ++ rightLoads)
      (.located origin (.addWithOverflow t sumDest flagDest leftArg rightArg)))
    (left : ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0)
      before lhs leftLoads leftArg middle)
    (right : ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1)
      middle rhs rightLoads rightArg afterReads)
    (sumRename : DestRenames (language := sliceLanguage slice) afterReads dst sumDest afterSum)
    (flagRename : DestRenames (language := sliceLanguage slice) afterSum flag flagDest after)
    (apart : sumDest.Disjoint flagDest)
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before ((leftLoads ++ rightLoads) ++
      [.located origin (.addWithOverflow t sumDest flagDest leftArg rightArg)]))
    (checked : SSARenamingCheck.InstructionChecked source fn (.addWithOverflow t dst flag lhs rhs))
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (label : q.block = targetBlock)
    (pc : q.instruction = atIndex - (leftLoads ++ rightLoads).length)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (step : source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) false) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
      Nonempty (OperandSchedule view q final (leftLoads ++ rightLoads).length) ∧
      view.StepOutcome final targetNext false ∧
      StackedInstructionPoint source ssa (continuation := continuation) after next targetNext ∧
      CheckedAddPosition p q next targetNext (leftLoads ++ rightLoads).length ∧
      ∀ actual mode, view.StepOutcome final actual mode → mode = false ∧ actual = targetNext := by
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
  obtain ⟨sumSaved, sumWrites, sumPoint, sumVacant, sumBelow, sumAvailable⟩ :=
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
  obtain ⟨targetSaved, flagWrites, result, covered, flagBelow, flagAvailable⟩ :=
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
  have evaluation : view.opStep final targetSaved.advance
      (decodeRegOp base (.located origin (.addWithOverflow t sumDest flagDest leftArg rightArg))) false :=
    ⟨intType, boolType, decodedDestinationsDisjoint apart sumBelow flagBelow, lv, qt, rv, qs,
      x, y, targetSaved, firstRead, secondRead, intLeft, intRight, writes, rfl⟩
  have ready : ∀ row ∈ ([⟨_, decodeDest base sumDest⟩, ⟨_, decodeDest base flagDest⟩] : List (Sigma (MemoryPlace EarlyTy))),
      qs.live.contains row.2.logical.root = true ∨ view.metaView.classAt qs.frame row.2.logical.root = some .virtual := by
    intro row member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact sumAvailable
    · exact availableBeforeWrite sumWrites sumAvailable flagAvailable
  have unique (actual : MemoryRegisters (sliceLanguage slice) profile) (mode : Bool)
      (tick : view.StepOutcome final actual mode) : mode = false ∧ actual = targetSaved.advance := by
    have raw := (atOp.atOperation finalFrame finalBlock finalPC).mp tick
    obtain ⟨_, _, _, l, readL, r, readR, x', y', stored, leftEval, rightEval, leftEq, rightEq, batch, rfl⟩ := raw
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (firstRead.symm.trans leftEval))
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (secondRead.symm.trans rightEval))
    cases intLeft.symm.trans leftEq
    cases intRight.symm.trans rightEq
    obtain ⟨normal, same⟩ := liveOrVirtualParamOutcome_unique ready writes batch
    exact ⟨normal, congrArg MemoryRegisters.advance same.symm⟩
  have targetWrite := writeParamsPoint writes
  have ql := Memory.readValue_frame firstRead
  have qr := Memory.readValue_frame secondRead
  have pLeft := Memory.readValue_frame first
  have pRight := Memory.readValue_frame second
  have pSum := writesPoint sumWrite
  have pFlag := writesPoint flagWrite
  have sFrame := pFlag.2.2.1.trans (pSum.2.2.1.trans (pRight.frame.trans pLeft.frame))
  have sBlock := pFlag.1.trans (pSum.1.trans (pRight.block.trans pLeft.block))
  have sPC := congrArg (· + 1) (pFlag.2.1.trans (pSum.2.1.trans (pRight.instruction.trans pLeft.instruction)))
  have sRunning := pFlag.2.2.2.2.2.trans (pSum.2.2.2.2.2.trans (pRight.resourceExhausted.trans pLeft.resourceExhausted))
  have sCallers := pFlag.2.2.2.1.trans (pSum.2.2.2.1.trans (pRight.callers.trans pLeft.callers))
  let sourceArgs : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)) := [⟨_, lhs⟩, ⟨_, rhs⟩]
  have indexed := Eq.mp (congrArg (fun args => source.readOperands (language := sliceLanguage slice)
    args p = some ([lv, rv], ps)) (indexedOperandReads_source (slice := slice) 0 sourceArgs).symm) eval
  have loadedCallers := OperandLoadRun.callers atOp.interval run indexed
  have tCallers := targetWrite.2.2.2.1.trans (qr.callers.trans (ql.callers.trans loadedCallers))
  have declaredRead : RhoDeclared source fn afterReads := fun root ty arg bound =>
    (srcFrame ▸ stacked.declared : RhoDeclared source fn before) _ _ _ (renamed.lookupBefore bound)
  have declared := flagRename.resultDeclared checked.2.1 (sumRename.resultDeclared checked.1 declaredRead)
  have position : CheckedAddPosition p q saved.advance targetSaved.advance (leftLoads ++ rightLoads).length := by
    have tBlock := targetWrite.1.trans (qr.block.trans (ql.block.trans (finalBlock.trans label.symm)))
    have tPC := congrArg (· + 1) (targetWrite.2.1.trans (qr.instruction.trans (ql.instruction.trans finalPC)))
    obtain ⟨_, _, _, _, _, runs, _⟩ := atOp.interval
    have start := (congrArg (· + (leftLoads ++ rightLoads).length) pc).trans (Nat.sub_add_cancel runs)
    exact ⟨sFrame, sBlock, sPC, sRunning, tBlock, tPC.trans (congrArg (· + 1) start.symm)⟩
  have finalSourceFrame := sFrame.trans srcFrame
  have aligned : StackedInstructionPoint source ssa (continuation := continuation) after saved.advance targetSaved.advance :=
    ⟨finalSourceFrame.symm ▸ result.advanceSource.advanceTarget, finalSourceFrame.symm ▸ covered,
      finalSourceFrame.symm ▸ declared, stacked.handoff,
      sCallers.symm ▸ tCallers.symm ▸ stacked.callers⟩
  refine ⟨final, targetSaved.advance, ticks, ?_, (atOp.atOperation finalFrame finalBlock finalPC).mpr evaluation,
    aligned, position, unique⟩
  exact Eq.mp (congrArg (fun count => Nonempty (OperandSchedule view q final count)) (Nat.sub_zero _))
    (OperandLoadRun.schedule atOp.interval formed run point.toInstructionBacking)

theorem StoredInstRenaming.checkedAdd {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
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
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (.addWithOverflow t dst flag lhs rhs) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage view.metaView base targetNext := by
  obtain ⟨before, _, _, _, after, leftLoads, rightLoads, _, _, _, _, targetBlock, atIndex,
    left, right, sumRename, flagRename, apart, atOp, fresh⟩ := stored.checkedParts
  refine ⟨before, after, targetBlock, atIndex - (leftLoads ++ rightLoads).length, ?_⟩
  intro p q next frame label pc stacked step
  obtain ⟨final, targetNext, loads, _, operation, aligned, position, _⟩ :=
    atOp.checkedAdd left right sumRename flagRename apart fresh checked formed frame label pc stacked step
  have frameEq := position.sourceFrame.trans (stacked.active.frame.trans frame)
  exact ⟨final, targetNext, loads, operation, frameEq ▸ aligned.active, frameEq ▸ aligned.coverage⟩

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
theorem StoredLoadPrefix.operation {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses before afterReads after loads operands dest targetBlock atIndex} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    {p q next : MemoryRegisters (sliceLanguage slice) profile}
    (rename : ArgsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before args loads operands afterReads)
    (destination : DestRenames (language := sliceLanguage slice) afterReads dst dest after)
    (atOp : StoredLoadPrefix ssa fn targetBlock atIndex loads
      (.located origin (.op dest op operands checks (addresses.map fun arg => ⟨arg.1, arg.2.logical⟩))))
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before
      (loads ++ [.located origin (.op dest op operands checks (addresses.map fun arg => ⟨arg.1, arg.2.logical⟩))]))
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (frame : q.frame = fn) (atBlock : q.block = targetBlock) (pc : q.instruction = atIndex - loads.length)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (step : source.InstructionStep p next false (.op dst op args checks addresses) false) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
      Nonempty (OperandSchedule view q final loads.length) ∧ view.StepOutcome final targetNext false ∧
      StackedInstructionPoint source ssa (continuation := continuation) after next targetNext ∧
      CheckedAddPosition p q next targetNext loads.length ∧
      ∀ actual mode, view.StepOutcome final actual mode → mode = false ∧ actual = targetNext := by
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
  obtain ⟨targetSaved, writes, resultPoint, vacant, _, available⟩ :=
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
  have writesFromOp : target.WriteParams [⟨ty, decodeDest base dest⟩] [result]
      (Memory.applyOperation targetRead false (Memory.operationStore targetRead false)) targetSaved false := by
    rw [Memory.applyOperation_id targetStore]
    exact writes
  have executed := (atOp.atOperation (next := targetSaved.advance) (exhausting := false)
    finalFrame finalBlock finalIndex).mpr
    ⟨values, targetRead, [], result, [], Memory.operationStore targetRead false, targetSaved,
      argsRead, normal, rfl, targetCompute, rfl, writesFromOp, (advanceEffects targetSaved).symm⟩
  have unique : ∀ actual mode, view.StepOutcome final actual mode →
      mode = false ∧ actual = targetSaved.advance := by
    intro actual mode tick
    obtain ⟨_, _, _, actualResult, _, _, actualSaved, read, _, resolved, operation, _, batch, rfl⟩ :=
      (atOp.atOperation finalFrame finalBlock finalIndex).mp tick
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (argsRead.symm.trans read))
    obtain ⟨rfl, computed', rfl, rfl⟩ := operation
    have equal : result = actualResult := Res.ok.inj ((prepared.metadata.declarations ▸ computed).symm.trans computed')
    subst actualResult
    change target.ParamOutcome [⟨ty, decodeDest base dest⟩] [result]
      (Memory.applyOperation targetRead false (Memory.operationStore targetRead false)) actualSaved mode at batch
    rw [Memory.applyOperation_id targetStore] at batch
    have ready : ∀ row ∈ ([⟨ty, decodeDest base dest⟩] : List (Sigma (MemoryPlace EarlyTy))),
        targetRead.live.contains row.2.logical.root = true ∨
          target.classAt targetRead.frame row.2.logical.root = some .virtual := by
      intro row member
      cases List.mem_singleton.mp member
      exact available
    obtain ⟨ordinary, same⟩ := liveOrVirtualParamOutcome_unique ready writes batch
    exact ⟨ordinary, (advanceEffects actualSaved).trans (congrArg MemoryRegisters.advance same.symm)⟩
  have pRead := Memory.readOperands_frame reads
  have qRead := Memory.readOperands_frame replayed
  have ps := writesPoint sourceWrite
  have qs := writeParamsPoint writes
  have pFrame := ps.2.2.1.trans pRead.frame
  have indexed := Eq.mp (congrArg (fun args => source.readOperands (language := sliceLanguage slice)
    args p = some (values, _)) (indexedOperandReads_source (slice := slice) 0 (typedArgs args)).symm) reads
  have loadCallers := OperandLoadRun.callers atOp.interval run indexed
  have declaredRead : RhoDeclared source fn afterReads := fun root typ arg bound =>
    (callerFrame ▸ stacked.declared : RhoDeclared source fn before) _ _ _ (rename.operands.lookupBefore bound)
  have declared := destination.resultDeclared checked.1 declaredRead
  have qPC := congrArg (· + 1) (qs.2.1.trans (qRead.instruction.trans finalIndex))
  obtain ⟨_, _, _, _, _, fits, _⟩ := atOp.interval
  have position : CheckedAddPosition p q pSaved.advance targetSaved.advance loads.length :=
    ⟨pFrame, ps.1.trans pRead.block, congrArg (· + 1) (ps.2.1.trans pRead.instruction),
      ps.2.2.2.2.2.trans pRead.resourceExhausted, qs.1.trans (qRead.block.trans (finalBlock.trans atBlock.symm)),
      qPC.trans (congrArg (· + 1) ((congrArg (· + loads.length) pc).trans (Nat.sub_add_cancel fits)).symm)⟩
  have align : StackedInstructionPoint source ssa (continuation := continuation) after pSaved.advance targetSaved.advance :=
    ⟨(pFrame.trans callerFrame).symm ▸ resultPoint.advanceSource.advanceTarget,
      (pFrame.trans callerFrame).symm ▸ vacant, (pFrame.trans callerFrame).symm ▸ declared, stacked.handoff,
      (ps.2.2.2.1.trans pRead.callers).symm ▸ (qs.2.2.2.1.trans (qRead.callers.trans loadCallers)).symm ▸ stacked.callers⟩
  exact ⟨final, targetSaved.advance, steps, (by simpa using run.schedule atOp.interval formed point.toInstructionBacking),
    executed, (advanceEffects pSaved).symm ▸ align, (advanceEffects pSaved).symm ▸ position, unique⟩

theorem StoredInstRenaming.operation {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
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
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (.op dst op args checks addresses) false →
        ∃ final targetNext, Steps (fun a b => view.StepOutcome a b false) q final ∧
          view.StepOutcome final targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  obtain ⟨before, afterReads, after, loads, operands, dest, targetBlock, atIndex, rename, destination, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, after, targetBlock, atIndex - loads.length, ?_⟩
  intro p q next frame atBlock pc stacked step
  obtain ⟨final, targetNext, steps, _, executes, aligned, position, _⟩ :=
    atOp.operation rename destination fresh checked formed frame atBlock pc stacked step
  have same := position.sourceFrame.trans (stacked.active.frame.trans frame)
  exact ⟨final, targetNext, steps, executes, same ▸ aligned.active, same ▸ aligned.coverage⟩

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
theorem StoredLoadPrefix.operationTrap {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin opcode types ty checks addresses before afterReads loads operands dest targetBlock atIndex} {dst : MemoryPlace EarlyTy ty}
    {args : Args (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal) types}
    {op : (sliceLoweringLanguage slice).operation opcode types ty}
    {p q : MemoryRegisters (sliceLanguage slice) profile} {sourceBlock kind}
    (rename : ArgsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before args loads operands afterReads)
    (atOp : StoredLoadPrefix ssa fn targetBlock atIndex loads
      (.located origin (.op dest op operands checks (addresses.map fun arg => ⟨arg.1, arg.2.logical⟩))))
    (fresh : ReferenceSSA.Register.Env.AvoidsDefs before
      (loads ++ [.located origin (.op dest op operands checks (addresses.map fun arg => ⟨arg.1, arg.2.logical⟩))]))
    (checked : SSARenamingCheck.InstructionChecked source fn (.op dst op args checks addresses))
    (formed : ssa.WF (language := sliceLanguage slice))
    (static : SSAStaticCheck.StaticFacts source ssa)
    (sourceFound : source.blockAt p = some sourceBlock)
    (sourceOp : sourceBlock.body[p.instruction]? = some ⟨origin, .op dst op args checks addresses⟩)
    (frame : q.frame = fn) (atBlock : q.block = targetBlock) (pc : q.instruction = atIndex - loads.length)
    (sourceRunning : p.resourceExhausted = false) (targetRunning : q.resourceExhausted = false)
    (stacked : StackedInstructionPoint source ssa (continuation := continuation) before p q)
    (trap : source.instructionTrap p (.op dst op args checks addresses) = some kind) :
    let view := ssa.regView (language := sliceLanguage slice)
    ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
      Nonempty (OperandSchedule view q final loads.length) ∧
      source.terminalObservation p = view.terminalObservation final ∧
      view.trapOrigin final = some origin := by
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
  refine ⟨final, steps, (by simpa using run.schedule atOp.interval formed point.toInstructionBacking),
    ?_, atOp.locatedOrigin finalFrame finalBlock finalIndex⟩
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

theorem StoredInstRenaming.operationTrap {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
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
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.instructionTrap p (.op dst op args checks addresses) = some kind →
        ∃ final, Steps (fun a b => view.StepOutcome a b false) q final ∧
          source.terminalObservation p = view.terminalObservation final ∧
          view.trapOrigin final = some origin := by
  obtain ⟨before, _, _, loads, operands, dest, targetBlock, atIndex, rename, _, atOp, fresh⟩ :=
    stored.operationParts
  refine ⟨before, targetBlock, atIndex - loads.length, ?_⟩
  intro p q sourceBlock kind sourceFound sourceOp frame atBlock pc sourceRunning targetRunning stacked trap
  obtain ⟨final, steps, _, result, origin⟩ := atOp.operationTrap rename fresh checked formed static sourceFound
    sourceOp frame atBlock pc sourceRunning targetRunning stacked trap
  exact ⟨final, steps, result, origin⟩

end Concrete.Memory.SSARenaming
