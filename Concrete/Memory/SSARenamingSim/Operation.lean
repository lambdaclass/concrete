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

theorem readOperands_initialized_subset {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {p next : MemoryRegisters language profile}
    {reads : List (Sigma (MemoryRead _ lang.literal))} {values}
    (evaluated : memory.readOperands reads p = some (values, next)) :
    ∀ root ∈ next.initialized, root ∈ p.initialized := by
  induction reads generalizing p values with
  | nil =>
    cases evaluated
    exact fun _ h => h
  | cons head tail ih =>
    obtain ⟨⟨_, mid⟩, first, pending⟩ := Option.bind_eq_some_iff.mp evaluated
    obtain ⟨⟨_, done⟩, rest, finish⟩ := Option.bind_eq_some_iff.mp pending
    cases (Prod.mk.inj (Option.some.inj finish)).2
    exact fun root mem => readValue_initialized_subset first root (ih rest root mem)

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
          InstructionPoint source view.metaView base after next targetNext := by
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
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalIndex, _⟩ :=
    atOp.interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨preparedValues, preparedSource, targetRead, evaluatedSource, replayed, prepared⟩ :=
    atOp.interval.consumeOperands formed rename.operands point stacked.names fresh run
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
  obtain ⟨targetSaved, writes, resultPoint⟩ : ∃ targetSaved,
      target.WriteParams [⟨ty, decodeDest base dest⟩] [result] targetRead targetSaved false ∧
      InstructionPoint source target base after pSaved targetSaved := by
    rcases destination.resultShape with ⟨place, dstEq, destEq, envEq⟩ | ⟨root, reg, dstEq, destEq, envEq⟩
    · subst dst dest after
      have tracked := write_tracked sourceWrite
      have live := (prepared.backing place.root tracked).live.symm.trans (write_live sourceWrite)
      obtain ⟨saved, write, related⟩ := prepared.afterMaterializedWrite sourceWrite
      refine ⟨saved, .cons ?_ write (.nil _), related⟩
      change (if targetRead.live.contains place.root then targetRead = targetRead
        else target.Begins targetRead place.root targetRead)
      rw [ite_eq_left live]
    · subst dst dest after
      let place := BIR.register (language := sliceLanguage slice) base reg
      have defined : ⟨ty, reg⟩ ∈ opDefs (.located origin (.op (.reg reg) op operands checks [])) := by
        simp [opDefs, destDefs]
      obtain ⟨declared, virtual, mutable⟩ := atOp.definitionReady formed defined
      have targetClass : target.classAt targetRead.frame place.logical.root = some .virtual :=
        readFrame.symm ▸ virtual
      have available : targetRead.initialized.contains place.logical.root = true →
          (sliceLanguage slice).operands.isCopy ty = true := by
        intro present
        have inFinal := readOperands_initialized_subset replayed _ (List.contains_iff_mem.mp present)
        rcases initializes _ inFinal with old | ⟨defOp, member, other, otherDef, same⟩
        · exact coverage.available fresh (List.mem_append_right _ (.head _)) defined
            (frame.symm ▸ declared) (List.contains_iff_mem.mpr old)
        · have distinct := atOp.throughOperation.loadDefinitionsNodup formed
          rw [List.flatMap_append, List.nodup_append] at distinct
          have oldId : other.2.id ∈ loads.flatMap (fun op => (opDefs op).map fun reg => reg.2.id) :=
            List.mem_flatMap.mpr ⟨defOp, member, List.mem_map_of_mem otherDef⟩
          have newId : reg.id ∈ ([.located origin (.op (.reg reg) op operands checks [])] :
              List (SSAOp (sliceLoweringLanguage slice))).flatMap (fun op => (opDefs op).map fun reg => reg.2.id) :=
            List.mem_flatMap.mpr ⟨_, .head _, List.mem_map_of_mem defined⟩
          have eq : reg.id = other.2.id := Nat.add_left_cancel same
          exact (distinct.2.2 _ oldId _ newId eq.symm).elim
      obtain ⟨saved, write⟩ := registerParam_of_available (readFrame.symm ▸ declared) targetClass
        (readFrame.symm ▸ mutable) (prepared.targetDetached _ targetClass) prepared.targetOwnershipBounded available
      refine ⟨saved, write, prepared.afterVirtualResult sourceWrite targetClass write ?_⟩
      intro name argTy other slot
      exact fresh name argTy other (rename.operands.lookupBefore slot) _
        (List.mem_append_right _ (.head _)) ⟨_, reg⟩ defined
  have targetCompute : (sliceLanguage slice).operation target.declarations opcode types ty values profile.memoryTarget []
      (Memory.operationStore targetRead false) result [] (Memory.operationStore targetRead false) :=
    ⟨rfl, prepared.metadata.declarations ▸ computed, rfl, rfl⟩
  have advanceEffects (state : MemoryRegisters (sliceLanguage slice) profile) :
      {state.advance with effects := state.effects ++ []} = state.advance := by
    cases state
    simp [MemoryRegisters.advance]
  refine ⟨final, targetSaved.advance, steps, (atOp.atOperation finalFrame finalBlock finalIndex).mpr ?_,
    (advanceEffects pSaved).symm ▸ resultPoint.advanceSource.advanceTarget⟩
  refine ⟨values, targetRead, [], result, [], Memory.operationStore targetRead false, targetSaved,
    argsRead, normal, rfl, targetCompute, rfl, ?_, (advanceEffects targetSaved).symm⟩
  change target.WriteParams [⟨ty, decodeDest base dest⟩] [result]
    (Memory.applyOperation targetRead false (Memory.operationStore targetRead false)) targetSaved false
  rw [Memory.applyOperation_id targetStore]
  exact writes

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
          source.terminalObservation p = view.terminalObservation final := by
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
    atOp.interval.consumeOperands formed rename.operands point stacked.names fresh run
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
  refine ⟨final, steps, ?_⟩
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
