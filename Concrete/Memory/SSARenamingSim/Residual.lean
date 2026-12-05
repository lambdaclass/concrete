import Concrete.Memory.SSARenamingSim.Edge

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface ReferenceSSA

private theorem InstructionBacking.afterRegisterWrites {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source target : Memory lang profile} {base p q saved}
    {rows : List (Sigma (SSAValue language.operands.Ty))} {values}
    (point : InstructionBacking source target p q)
    (classified : ∀ row ∈ rows, target.classAt q.frame
      (BIR.register (language := language) base row.2).logical.root = some .virtual)
    (writes : target.WriteParams (rows.map (fun row => ⟨row.1, BIR.register base row.2⟩))
      values q saved false) :
    InstructionBacking source target p saved := by
  induction rows generalizing q saved values with
  | nil =>
    cases writes
    exact point
  | cons row rest ih =>
    obtain ⟨ty, reg⟩ := row
    cases values with
    | nil => cases writes
    | cons value values =>
      obtain ⟨opened, stored, began, wrote, tail⟩ := normalParameterCons writes
      have first : target.WriteParams [⟨ty, BIR.register base reg⟩] [value] q stored false :=
        .cons began wrote (.nil _)
      have related := point.afterTargetDefinition (classified _ (.head _)) first
      have frame := related.frame.symm.trans point.frame
      exact ih related (fun item member => frame.symm ▸ classified item (.tail _ member)) tail

private theorem InstructionBacking.afterRegisterTransfer {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source : Memory lang profile} {ssa : SSA lang profile} {fn locals graph edge header}
    {p q done : MemoryRegisters language profile}
    (point : InstructionBacking source ssa.regView.metaView p q)
    (frame : q.frame = fn)
    (lookup : AList.lookup ssa.functions fn = some (locals, graph))
    (found : graph.blocks.find? (·.id == edge.target) = some header)
    (transfer : ssa.regView.metaView.Transfer (lowerEdge (graphBase locals graph) edge) q done false) :
    InstructionBacking source ssa.regView.metaView p done := by
  obtain ⟨values, read, incoming, evaluated, fetched, _, writes⟩ := transfer
  have known := (registerBlock (ssa := ssa) (q := atPoint q edge.target 0)
    (frame.symm ▸ lookup) found).2
  cases Option.some.inj (fetched.symm.trans known)
  have readAt : ssa.regView.metaView.readOperands
      (edge.arguments.map (BIR.operand (graphBase locals graph))) q = some (values, read) := evaluated
  let empty : InstructionPoint source ssa.regView.metaView (graphBase locals graph) (fun _ => none) p read :=
    ⟨point.afterTargetOperands readAt, nofun⟩
  have relocated := (empty.relocate p.block edge.target p.instruction 0).toInstructionBacking
  rw [atPoint_self] at relocated
  have readFrame := (Memory.readOperands_frame readAt).frame.trans frame
  have headerMember : header ∈ graph.blocks.toList := by simpa using Array.mem_of_find?_eq_some found
  exact relocated.afterRegisterWrites (fun row member =>
    readFrame.symm ▸ registerClass_of_def lookup (List.mem_flatMap.mpr
      ⟨header, headerMember, List.mem_append_left _ member⟩)) writes

private theorem LinearRegisterCoverage.afterRead {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {target : Memory lang profile} {base q read ty value} {operand : MemoryRead _ lang.literal ty}
    (coverage : LinearRegisterCoverage target base q)
    (evaluated : target.readValue q operand = some (value, read)) :
    LinearRegisterCoverage target base read := by
  intro argTy reg declared linear
  apply Bool.eq_false_iff.mpr
  intro occupied
  have previous := coverage argTy reg ((Memory.readValue_frame evaluated).frame ▸ declared) linear
  have member := readValue_initialized_subset evaluated _ (List.contains_iff_mem.mp occupied)
  exact Bool.noConfusion (previous.symm.trans (List.contains_iff_mem.mpr member))

private theorem OperandLoadRun.coverageCopies {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx loads index reads p q final}
    (stored : StoredLoadInterval ssa fn block idx loads)
    (formed : ssa.WF (language := sliceLanguage slice))
    (run : OperandLoadRun source ssa fn block loads idx index reads p q final)
    (point : InstructionBacking source ssa.regView.metaView p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (copies : ∀ row ∈ reads, (sliceLanguage slice).operands.isCopy row.1.1 = true) :
    LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) final := by
  induction run with
  | nil => exact coverage
  | skip rename evaluated _ ih =>
    exact ih (point.afterVirtualRead rename evaluated) coverage (fun row member => copies row (.tail _ member))
  | @cons i p q intermediate endState reads mode site kind ty place reg frame label pc load tracked tick _ ih =>
    have fetched := stored.atLoad load
    have exec := (fetched.atOperation frame label pc).mp tick
    have defn : ⟨ty, reg⟩ ∈ opDefs (.synthetic site (.load kind reg place) : SSAOp (sliceLoweringLanguage slice)) := .head _
    obtain ⟨typed, classified, _⟩ := fetched.definitionReady formed defn
    have qClass : ssa.regView.metaView.classAt q.frame
        (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root = some .virtual :=
      frame.symm ▸ classified
    obtain ⟨normal, _, srcRead, evaluated, backing⟩ :=
      point.afterSyntheticLoad tracked qClass exec
    subst mode
    obtain ⟨value, afterRead, saved, targetRead, writes, rfl⟩ := exec
    have readFrame := (Memory.readValue_frame targetRead).frame.trans frame
    have qTyped : ssa.regView.metaView.rootType afterRead.frame
        (BIR.register (language := sliceLanguage slice) (SSA.baseOf ssa fn) reg).logical.root = some ty :=
      readFrame.symm ▸ typed
    have copy : (sliceLanguage slice).operands.isCopy ty = true := copies _ (.head _)
    have vacant := (coverage.afterRead targetRead).afterWrites writes (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inr ⟨qTyped, copy⟩)
    exact ih _ srcRead evaluated backing vacant (fun row member => copies row (.tail _ member))

/-- The target guard holds the operation's two actual register writes and
retains the physical and virtual correspondence after the source reads. -/
theorem InstRenames.ResidualAdd.guardPoint {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs label pc edge next param resume}
    {p q loaded guard : MemoryRegisters (sliceLanguage slice) profile} {mode}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, label, .instruction pc⟩ edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (initial : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (run : ∀ l r middle leftLoads rightLoads,
      inst.instruction.ResidualPlainAdd t dst l r →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
      loads = leftLoads ++ rightLoads →
      OperandLoadRun source ssa fn label loads pc
        0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p q loaded)
    (frame : loaded.frame = fn) (atBlock : loaded.block = label) (atPC : loaded.instruction = pc)
    (tick : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard mode) :
    let target := (ssa.regView (language := sliceLanguage slice)).metaView
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    mode = false ∧ GuardPoints loaded guard ⟨fn, label, .instruction pc⟩ ∧
    ∃ l r ps, ∃ x y : Int,
      inst.instruction.ResidualPlainAdd t dst l r ∧
      source.readArgs (.cons l (.cons r .nil)) p = some ([.scalar (.int t x), .scalar (.int t y)], ps) ∧
      InstructionPoint source target base afterReads ps guard ∧
      LinearRegisterCoverage target base guard ∧
      target.loadValue guard (BIR.register base sum) = some (.scalar (.int t (wrapping t .add x y))) ∧
      target.loadValue guard (BIR.register base flag) = some (.scalar (.bool (decide (checked t .add x y = .error .overflow)))) := by
  dsimp only
  let atOp := rename.storedLoadPrefix
  let target := (ssa.regView (language := sliceLanguage slice)).metaView
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  have raw := (atOp.atOperation frame atBlock atPC).mp tick
  have sumClass : target.classAt loaded.frame (BIR.register (language := sliceLanguage slice) base sum).logical.root = some .virtual :=
    frame.symm ▸ atOp.registerClass (by simp [opDefs, destDefs])
  have flagClass : target.classAt loaded.frame (BIR.register (language := sliceLanguage slice) base flag).logical.root = some .virtual :=
    frame.symm ▸ atOp.registerClass (by simp [opDefs, destDefs])
  have normal : mode = false := by
    cases mode with
    | false => rfl
    | true => exact (Memory.addWithOverflow_virtual_cannot_exhaust sumClass flagClass raw).elim
  subst mode
  change target.InstructionStepWith loaded guard false true
    (decodeInst base (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) false at raw
  obtain ⟨_, _, _, lv, pt, rv, pu, x, y, stored, first, second, leftVal, rightVal, writes, rfl⟩ := raw
  have ptEq := scalarRegisterRead_state first
  subst pt
  have puEq := scalarRegisterRead_state second
  subst pu
  change lv = .scalar (.int t x) at leftVal
  change rv = .scalar (.int t y) at rightVal
  subst lv rv
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, split⟩ := rename.operands
  obtain ⟨lv, pMid, rv, ps, readL, readR, expectedL, expectedR, related, _⟩ :=
    atOp.twoOperands formed left right split initial rename.fresh
      (run l r middle leftLoads rightLoads shape left right split)
  have sameL := Option.some.inj (expectedL.symm.trans (operandValue_read first))
  have sameR := Option.some.inj (expectedR.symm.trans (operandValue_read second))
  subst lv rv
  have classes : ∀ row ∈ ([⟨_, sum⟩, ⟨_, flag⟩] : List (Sigma (SSAValue EarlyTy))),
      target.classAt loaded.frame (BIR.register (language := sliceLanguage slice) base row.2).logical.root = some .virtual := by
    intro row member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact sumClass
    · exact flagClass
  have loadedCoverage := (run l r middle leftLoads rightLoads shape left right split).coverageCopies
    atOp.interval formed initial.toInstructionBacking coverage (by
      intro row member
      simp only [List.mem_cons, List.not_mem_nil, or_false] at member
      rcases member with rfl | rfl <;> cases t <;> rfl)
  obtain ⟨sumType, _, _⟩ := atOp.definitionReady formed (reg := sum) (by simp [opDefs, destDefs])
  obtain ⟨flagType, _, _⟩ := atOp.definitionReady formed (reg := flag) (by simp [opDefs, destDefs])
  have guardCoverage := loadedCoverage.afterWrites writes (by
    intro row member
    simp only [List.mem_cons, List.not_mem_nil, or_false] at member
    rcases member with rfl | rfl
    · exact .inr ⟨frame.symm ▸ sumType, by cases t <;> rfl⟩
    · exact .inr ⟨frame.symm ▸ flagType, rfl⟩)
  have after := related.toInstructionBacking.afterRegisterWrites classes writes
  have position := writeParamsPoint writes
  refine ⟨rfl, ⟨frame, atBlock, congrArg OccurrenceSlot.instruction atPC.symm,
    position.2.2.1, position.1, congrArg (· + 1) position.2.1⟩, l, r, ps, x, y, shape, ?_,
    ⟨after.advanceTarget, ?_⟩, guardCoverage, ?_⟩
  · apply (readArgs_eq_readOperands (.cons l (.cons r .nil)) p).trans
    have tail := show source.readOperands [⟨_, r⟩] pMid = some ([.scalar (.int t y)], ps) from
      Option.bind_eq_some_iff.mpr ⟨_, readR, rfl⟩
    exact Option.bind_eq_some_iff.mpr ⟨_, readL, Option.bind_eq_some_iff.mpr ⟨_, tail, rfl⟩⟩
  · intro root ty operand slot
    refine (related.virtual _ _ _ slot).trans ?_
    cases operand with
    | literal => rfl
    | value reg =>
      have old := left.lookupBefore (right.lookupBefore slot)
      apply Eq.symm
      apply (loadValue_advance (m := target) stored _).trans
      exact virtualLoad_afterVirtualParams (ty := ty) writes (fun row member => by
        change row ∈ ([⟨_, sum⟩, ⟨_, flag⟩] : List (Sigma (SSAValue EarlyTy))).map
          (fun r => ⟨r.1, BIR.register (language := sliceLanguage slice) base r.2⟩) at member
        obtain ⟨r, found, rfl⟩ := List.mem_map.mp member
        exact ⟨rfl, classes r found⟩) (fun row member equal => by
          change row ∈ ([⟨_, sum⟩, ⟨_, flag⟩] : List (Sigma (SSAValue EarlyTy))).map
            (fun r => ⟨r.1, BIR.register (language := sliceLanguage slice) base r.2⟩) at member
          obtain ⟨r, found, rfl⟩ := List.mem_map.mp member
          have defined : r ∈ opDefs (.located inst.origin (.addWithOverflow t (.reg sum) (.reg flag) lhs rhs)) := by
            rcases List.mem_cons.mp found with rfl | later
            · exact .head _
            · cases List.mem_singleton.mp later
              exact .tail _ (.head _)
          exact rename.fresh root ty reg old _ (List.mem_append_right _ (.head _)) r defined
            (Nat.add_left_cancel (congrArg PlaceId.id equal)))
  · obtain ⟨_, _, beginSum, sumWrite, tail⟩ := normalParameterCons writes
    obtain ⟨_, _, _, flagWrite, finished⟩ := normalParameterCons tail
    cases finished
    have flagApart : (BIR.register (language := sliceLanguage slice) base sum).logical.root ≠
        (BIR.register (language := sliceLanguage slice) base flag).logical.root := by
      obtain ⟨_, _, _, _, _, _, _, _, _, _, _, _, _, _, distinct, _⟩ := rename.guard.stored
      exact fun eq => distinct (Nat.add_left_cancel (congrArg PlaceId.id eq))
    have sumParams : target.WriteParams [⟨_, BIR.register base sum⟩] [_] loaded _ false :=
      .cons beginSum sumWrite (.nil _)
    have flagFrame := (writeParamsPoint sumParams).2.2.1
    refine ⟨(loadValue_advance (m := target) _ _).trans
      ((virtualLoad_afterVirtualParams (ty := (sliceLoweringLanguage slice).intTy t) tail
        (fun row member => by cases List.mem_singleton.mp member; exact ⟨rfl, flagFrame.symm ▸ flagClass⟩)
        (fun row member equal => by cases List.mem_singleton.mp member; exact flagApart equal)).trans sumWrite.2.2.2.1),
      (loadValue_advance (m := target) _ _).trans flagWrite.2.2.2.1⟩


private theorem residualSourceCommit {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {p ps successor : MemoryRegisters (sliceLanguage slice) profile}
    {inst : LocatedOp (MemoryInst (sliceLoweringLanguage slice))}
    {occ t dst l r x y}
    (shape : inst.instruction.ResidualPlainAdd t dst l r)
    (supported : source.SSAResidualChecksSupported = true)
    (fetched : source.InstructionAt occ inst)
    (reads : source.readArgs (.cons l (.cons r .nil)) p = some ([.scalar (.int t x), .scalar (.int t y)], ps))
    (plainSpace : (Memory.operationStore ps false).addressedValues = [])
    (step : source.InstructionStep p successor false inst.instruction) :
    ∃ saved, source.Writes ps dst (.scalar (.int t (wrapping t .add x y))) saved ∧ successor = saved.advance := by
  cases inst with
  | mk origin instruction =>
    cases shape with
    | @mk operation checks addresses residual =>
      have active : ∃ c ∈ checks, c.disposition = .residual :=
        let ⟨c, member, status, _⟩ := residual
        ⟨c, member, status⟩
      have noAddresses := (residualSupportAt supported fetched active).1
      subst addresses
      obtain ⟨values, actualRead, operands, result, effects, changed, saved, evaluated, _, resolved, compute, _, write, done⟩ := step
      obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans evaluated))
      obtain ⟨rfl, computed, rfl, rfl⟩ := compute
      change (if t = t ∧ t = t ∧ t = t ∧ t = t then
        (plain t .add x y).map (CoreValue.scalar ∘ CVal.int t) else .stuck) = .ok result at computed
      simp only [true_and, ite_true] at computed
      cases arithmetic : plain t .add x y with
      | trap kind => simp [arithmetic, Res.map, Res.bind] at computed
      | stuck => simp [arithmetic, Res.map, Res.bind] at computed
      | ok value =>
        have exactResult := wrapping_of_checked t .add x y value ((plain_ok_iff t .add x y value).mp arithmetic)
        simp [arithmetic, Res.map, Res.bind] at computed
        cases Res.ok.inj computed
        change source.Writes (Memory.applyOperation ps false (Memory.operationStore ps false)) dst _ saved at write
        rw [Memory.applyOperation_id plainSpace] at write
        refine ⟨saved, exactResult.symm ▸ write, ?_⟩
        have noEffects : {saved.advance with effects := saved.effects ++ []} = saved.advance := by
          cases saved
          simp [MemoryRegisters.advance]
        exact done.trans noEffects

/-- At a residual split the taken overflow arm exposes the matched trap.
The success arm preserves the shared backing through the actual edge
arguments and continuation parameter writes. -/
theorem InstRenames.ResidualAdd.transferSplit {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs label pc edge next param resume}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile} {addMode branchMode}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, label, .instruction pc⟩ edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (initial : InstructionPoint source ssa.regView.metaView (SSA.baseOf ssa fn) before p q)
    (coverage : LinearRegisterCoverage ssa.regView.metaView (SSA.baseOf ssa fn) q)
    (progress : source.instructionTrap p inst.instruction = none →
      ∃ next, source.InstructionStep p next false inst.instruction false)
    (run : ∀ l r middle leftLoads rightLoads,
      inst.instruction.ResidualPlainAdd t dst l r →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
      loads = leftLoads ++ rightLoads →
      OperandLoadRun source ssa fn label loads pc
        0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p q loaded)
    (frame : loaded.frame = fn) (atBlock : loaded.block = label) (atPC : loaded.instruction = pc)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    addMode = false ∧ branchMode = false ∧ guard.frame = fn ∧
    ((source.instructionTrap p inst.instruction = some .overflow ∧
      ∃ yes, view.metaView.Transfer (lowerEdge base yes) guard finish ∧ ResidualTrapAt view finish inst.origin) ∨
    (∃ successor l r ps x y,
      source.InstructionStep p successor false inst.instruction ∧
      inst.instruction.ResidualPlainAdd t dst l r ∧
      source.readArgs (.cons l (.cons r .nil)) p = some ([.scalar (.int t x), .scalar (.int t y)], ps) ∧
      ResidualDestination (language := sliceLanguage slice) inst.origin dst next param resume ∧
      view.metaView.Transfer (lowerEdge base edge) guard finish ∧
      ResidualContinuationValues source dst base
        ((residualCarries (memory := source) fn afterReads dst).map Prod.fst) next successor finish ∧
      InstructionBacking source view.metaView ps finish ∧
      InstructionPoint source view.metaView base afterReads ps guard ∧
      LinearRegisterCoverage view.metaView base guard ∧
      view.metaView.loadValue guard (BIR.register base sum) = some (.scalar (.int t (wrapping t .add x y))))) := by
  dsimp only
  have state := ResidualAddEntry.ofOperandAgreement (guard := guard) rename progress formed initial run
  obtain ⟨_, points, l, r, ps, x, y, shape, read, atGuard, guardCoverage, wrapped, _⟩ :=
    rename.guardPoint formed initial coverage run frame atBlock atPC add
  obtain ⟨normalAdd, normalBranch, actual⟩ := rename.step state points add branch
  refine ⟨normalAdd, normalBranch, points.guardFrame.trans frame, ?_⟩
  rcases actual with trap | ⟨successor, step, dest, transfer, values⟩
  · exact .inl trap
  · obtain ⟨locals, graph, _, _, lookup, _, _, _, _, _, _, _, found, _, _⟩ := rename.guard.stored
    have guardFrame := points.guardFrame.trans frame
    have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
    have backing := atGuard.toInstructionBacking.afterRegisterTransfer guardFrame lookup found
      (baseEq ▸ transfer)
    exact .inr ⟨successor, l, r, ps, x, y, step, shape, read, dest, transfer, values, backing, atGuard, guardCoverage, wrapped⟩


private theorem mapReads_eq {α β : Type} {entries : List α} {left right : α → Option β}
    (same : ∀ entry ∈ entries, left entry = right entry) : entries.mapM left = entries.mapM right := by
  induction entries with
  | nil => rfl
  | cons entry tail ih => simp only [List.mapM_cons, same entry (.head _), ih (fun e member => same e (.tail _ member))]

private theorem OperandLoadRun.firstFrame {slice : Slice} {profile : Profile}
    {source : EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn label loads pc index reads p q final}
    (run : OperandLoadRun source ssa fn label loads pc index reads p q final) : q.frame = fn := by
  induction run with
  | nil frame _ _ => exact frame
  | skip _ _ _ ih => exact ih
  | cons frame _ _ _ _ _ _ _ => exact frame

private theorem LinearRegisterCoverage.afterOperands {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {target : Memory lang profile} {base q read operands values}
    (coverage : LinearRegisterCoverage target base q)
    (evaluated : target.readOperands operands q = some (values, read)) :
    LinearRegisterCoverage target base read := by
  intro ty reg declared linear
  apply Bool.eq_false_iff.mpr
  intro occupied
  have previous := coverage ty reg ((Memory.readOperands_frame evaluated).frame ▸ declared) linear
  have member := readOperands_initialized_subset evaluated _ (List.contains_iff_mem.mp occupied)
  exact Bool.noConfusion (previous.symm.trans (List.contains_iff_mem.mpr member))

/-- Commit a residual addition at the continuation cursor. A physical
destination takes the continuation's stored assignment, and a virtual
destination is already carried by its receiving register. -/
theorem InstRenames.ResidualAdd.commitSplit {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx before afterReads inst loads t dst sum flag lhs rhs label pc edge next param resume}
    {p q loaded guard finish : MemoryRegisters (sliceLanguage slice) profile} {addMode branchMode}
    (rename : InstRenames.ResidualAdd source ssa fn block idx before afterReads inst loads
      t dst sum flag lhs rhs ⟨fn, label, .instruction pc⟩ edge next param resume)
    (formed : ssa.WF (language := sliceLanguage slice))
    (stacked : StackedInstructionPoint source ssa before p q)
    (progress : source.instructionTrap p inst.instruction = none →
      ∃ next, source.InstructionStep p next false inst.instruction false)
    (run : ∀ l r middle leftLoads rightLoads,
      inst.instruction.ResidualPlainAdd t dst l r →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before l leftLoads lhs middle →
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 1) middle r rightLoads rhs afterReads →
      loads = leftLoads ++ rightLoads →
      OperandLoadRun source ssa fn label loads pc
        0 [(⟨_, l⟩, operandLoadIndex 0 leftLoads), (⟨_, r⟩, operandLoadIndex leftLoads.length rightLoads)] p q loaded)
    (frame : loaded.frame = fn) (atBlock : loaded.block = label) (atPC : loaded.instruction = pc)
    (add : (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded guard addMode)
    (branch : (ssa.regView (language := sliceLanguage slice)).StepOutcome guard finish branchMode) :
    let view := ssa.regView (language := sliceLanguage slice)
    addMode = false ∧ branchMode = false ∧
    ((source.instructionTrap p inst.instruction = some .overflow ∧ ResidualTrapAt view finish inst.origin) ∨
    ∃ successor targetNext, source.InstructionStep p successor false inst.instruction ∧
      (match dst.storage with
       | .virtual => targetNext = finish
       | .materialized => view.StepOutcome finish targetNext false) ∧
      InstructionPoint source view.metaView (SSA.baseOf ssa fn) resume successor targetNext ∧
      LinearRegisterCoverage view.metaView (SSA.baseOf ssa fn) targetNext) := by
  dsimp only
  let view := ssa.regView (language := sliceLanguage slice)
  let target := view.metaView
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  obtain ⟨l, r, middle, leftLoads, rightLoads, shape, left, right, split⟩ := rename.operands
  have qFrame := (run l r middle leftLoads rightLoads shape left right split).firstFrame
  have pFrame := stacked.active.frame.trans qFrame
  have initial : InstructionPoint source target (SSA.baseOf (language := sliceLanguage slice) ssa fn) before p q := pFrame ▸ stacked.active
  have coverage : LinearRegisterCoverage target (SSA.baseOf (language := sliceLanguage slice) ssa fn) q := pFrame ▸ stacked.coverage
  have declared : RhoDeclared source fn afterReads :=
    fun root ty arg binding => (pFrame ▸ stacked.declared : RhoDeclared source fn before)
      root ty arg (left.lookupBefore (right.lookupBefore binding))
  obtain ⟨addNormal, branchNormal, guardFrame, result⟩ := rename.transferSplit formed initial coverage progress run frame atBlock atPC add branch
  refine ⟨addNormal, branchNormal, ?_⟩
  rcases result with ⟨trap, _, _, endpoint⟩ | ⟨successor, l, r, ps, x, y, step, shape, read, dest, transfer, values, backing, atGuard, guardCoverage, guardSum⟩
  · exact .inl ⟨trap, endpoint⟩
  · obtain ⟨saved, sourceWrite, advance⟩ :=
      residualSourceCommit shape rename.checks rename.sourceAt read (initial.noAddressesAfterArgs read) step
    let wrapped : EarlyValue := .scalar (.int t (wrapping t .add x y))
    obtain ⟨locals, graph, _, _, lookup, _, _, _, _, _, _, _, found, _, _⟩ := rename.guard.stored
    have nextId : next.id = edge.target :=
      eq_of_beq (Array.find?_some (p := fun b : SSABlock (sliceLoweringLanguage slice) => b.id == edge.target) found)
    have foundNext : graph.blocks.find? (·.id == next.id) = some next := nextId.symm ▸ found
    have baseEq := SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup
    have normalTransfer : target.Transfer (lowerEdge (graphBase (language := sliceLanguage slice) locals graph) edge)
        guard finish false := baseEq ▸ transfer
    obtain ⟨args, afterEdgeRead, header, evaluated, headerAt, _, wroteParams⟩ := normalTransfer
    have headerEq := (registerBlock (ssa := ssa) (q := atPoint guard edge.target 0)
      (guardFrame.symm ▸ lookup) found).2
    cases Option.some.inj (headerAt.symm.trans headerEq)
    have readFrame := (Memory.readOperands_frame evaluated).frame.trans guardFrame
    have finishFrame := (writeParamsPoint wroteParams).2.2.1.trans readFrame
    have finishBlock : finish.block = next.id := (writeParamsPoint wroteParams).1.trans nextId.symm
    have finishPC : finish.instruction = 0 := (writeParamsPoint wroteParams).2.1
    obtain ⟨argEq, paramsEq, resumeEq, distinct⟩ := rename.continuation
    let carries := residualCarries (memory := source) fn afterReads dst
    let slots := carries.map fun entry => (entry.1, entry.2.1)
    let rest := (ReferenceSSA.Register.allocFreshParams (slots.map Prod.snd) (param.id + 1)).1
    have params : next.params = ⟨_, param⟩ :: rest := paramsEq
    have operands : edge.arguments = ⟨_, .value sum⟩ :: carries.map Prod.snd := argEq
    have decoded : target.readOperands (edge.arguments.map (BIR.operand base)) guard = some (args, afterEdgeRead) :=
      (congrArg (fun offset => target.readOperands
        (edge.arguments.map (BIR.operand (language := sliceLanguage slice) offset)) guard) baseEq).trans evaluated
    have arguments := registerOperandValues_of_readOperands decoded
    let valueOf := fun row : Sigma (SSARead EarlyTy (sliceLoweringLanguage slice).literal) =>
      operandValue target base guard row.2
    have headValue : valueOf ⟨_, .value sum⟩ = some wrapped := guardSum
    have uncons : (⟨_, .value sum⟩ :: carries.map Prod.snd).mapM valueOf =
        (do let first ← valueOf ⟨_, .value sum⟩
            let tail ← (carries.map Prod.snd).mapM valueOf
            some (first :: tail)) := List.mapM_cons
    have argsEq : (⟨_, .value sum⟩ :: carries.map Prod.snd).mapM valueOf = some args :=
      operands ▸ arguments
    obtain ⟨first, got, pending⟩ := Option.bind_eq_some_iff.mp (uncons.symm.trans argsEq)
    have same := Option.some.inj (headValue.symm.trans got)
    subst first
    obtain ⟨restValues, carried, assembled⟩ := Option.bind_eq_some_iff.mp pending
    have allArgs : args = wrapped :: restValues := (Option.some.inj assembled).symm
    subst args
    let load := fun (state : MemoryRegisters (sliceLanguage slice) profile) (slot : PlaceId × EarlyTy) =>
      source.loadValue (language := sliceLanguage slice) state (ty := slot.2) ⟨⟨slot.1, []⟩, .virtual⟩
    have carriedValues : carries.mapM (valueOf ∘ Prod.snd) = some restValues :=
      List.mapM_map.symm.trans carried
    have carriedLoads : slots.mapM (load ps) = some restValues :=
      List.mapM_map.trans ((mapReads_eq (fun entry member => by
        obtain ⟨root, ty, arg⟩ := entry
        exact atGuard.virtual root ty arg (ReferenceSSA.Register.carryBindings_lookup member))).trans carriedValues)
    change target.WriteParams (next.params.map (fun row => ⟨row.1,
      BIR.register (graphBase locals graph) row.2⟩)) (wrapped :: restValues) _ finish false at wroteParams
    rw [← baseEq, params] at wroteParams
    obtain ⟨opened, stored, began, wrote, tail⟩ := normalParameterCons wroteParams
    have vacantRead := guardCoverage.afterOperands decoded
    have nextMember : next ∈ graph.blocks.toList := by simpa using Array.mem_of_find?_eq_some found
    have unique := formed.1.formed.defsNodup _ (AList.lookup_mem lookup)
    have slotTypes : slots.map Prod.snd = rest.map Sigma.fst :=
      (ReferenceSSA.Register.allocFreshParams_types _ _).symm
    have copies : ∀ row ∈ next.params, (sliceLanguage slice).operands.isCopy row.1 = true := by
      intro row member
      rcases List.mem_cons.mp (params ▸ member) with rfl | later
      · cases t <;> rfl
      · have typeMember : row.1 ∈ slots.map Prod.snd := slotTypes.symm ▸ List.mem_map_of_mem later
        obtain ⟨slot, captured, typeEq⟩ := List.mem_map.mp typeMember
        obtain ⟨entry, fromCarry, rfl⟩ := List.mem_map.mp captured
        obtain ⟨root, ty, operand⟩ := entry
        have bound := ReferenceSSA.Register.carryBindings_lookup fromCarry
        exact typeEq ▸ declared.copy stacked.handoff bound
    have arrivedCoverage : LinearRegisterCoverage target base (atPoint afterEdgeRead edge.target 0) := vacantRead
    have finishCoverage := arrivedCoverage.afterWrites wroteParams (by
      intro row member
      change row ∈ (⟨_, param⟩ :: rest).map (fun reg : Sigma (SSAValue EarlyTy) =>
        (⟨reg.1, BIR.register (language := sliceLanguage slice) base reg.2⟩ : Sigma (MemoryPlace EarlyTy))) at member
      obtain ⟨reg, inParams, rfl⟩ := List.mem_map.mp member
      have srcMem : reg ∈ next.params := params.symm ▸ inParams
      have defined : reg ∈ graphDefs graph := List.mem_flatMap.mpr
        ⟨next, nextMember, List.mem_append_left _ srcMem⟩
      have typed := registerType_of_def lookup unique defined
      have atBase := (congrArg (fun offset =>
        target.rootType fn (BIR.register (language := sliceLanguage slice) offset reg.2).logical.root) baseEq).trans typed
      have actual : target.rootType afterEdgeRead.frame
          (BIR.register (language := sliceLanguage slice) base reg.2).logical.root = some reg.1 :=
        readFrame.symm ▸ atBase
      exact .inr ⟨actual, copies reg srcMem⟩)
    have storedFrame := (writeParamsPoint tail).2.2.1.symm.trans finishFrame
    have tailClasses : ∀ row ∈ rest, target.classAt stored.frame
        (BIR.register (language := sliceLanguage slice) base row.2).logical.root = some .virtual := by
      intro row member
      have defined : row ∈ graphDefs graph := List.mem_flatMap.mpr
        ⟨next, nextMember, List.mem_append_left _ (params.symm ▸ List.Mem.tail _ member)⟩
      have classAtBase := (congrArg (fun offset =>
        target.classAt fn (BIR.register (language := sliceLanguage slice) offset row.2).logical.root) baseEq).trans
          (registerClass_of_def lookup defined)
      exact storedFrame.symm ▸ classAtBase
    have paramIds := params ▸ distinct
    obtain ⟨apart, tailDistinct⟩ := List.nodup_cons.mp paramIds
    have preserved := virtualLoad_afterVirtualParams (language := sliceLanguage slice) tail
      (ty := (sliceLoweringLanguage slice).intTy t)
      (root := (BIR.register (language := sliceLanguage slice) base param).logical.root)
      (fun row member => by
        obtain ⟨reg, h, rfl⟩ := List.mem_map.mp member
        exact ⟨rfl, tailClasses reg h⟩)
      (fun row member eq => by
        obtain ⟨reg, h, rfl⟩ := List.mem_map.mp member
        exact apart (List.mem_map.mpr ⟨reg, h, (Nat.add_left_cancel (congrArg PlaceId.id eq)).symm⟩))
    have resultLoad : target.loadValue finish (BIR.register base param) = some wrapped :=
      preserved.trans wrote.2.2.2.1
    cases storage : dst.storage with
    | virtual =>
      have rootPath : dst.logical.path = [] := by
        simp only [ResidualDestination, storage] at dest
        exact dest.1
      have dstEq : dst = ⟨⟨dst.logical.root, []⟩, .virtual⟩ := by
        cases dst with
        | mk place cls =>
          cases place with
          | mk root path =>
            cases storage
            cases rootPath
            rfl
      have write : source.Writes ps ⟨⟨dst.logical.root, []⟩, .virtual⟩ wrapped saved := dstEq ▸ sourceWrite
      have envAfter := atGuard.virtual.afterTransfer (operand := .value sum) guardSum write
      have afterLoads : slots.mapM (load saved) = some restValues := by
        apply List.mapM_map.trans
        refine (mapReads_eq (fun entry member => ?_)).trans (List.mapM_map.symm.trans carriedLoads)
        obtain ⟨root, ty, arg⟩ := entry
        have original := ReferenceSSA.Register.carryBindings_lookup member
        have different : root ≠ dst.logical.root := by
          have carriedMember : (root, ⟨ty, arg⟩) ∈ ReferenceSSA.Register.carryBindings
              ((AList.lookup source.storage fn).getD []) afterReads (some dst.logical.root) := by
            change (root, ⟨ty, arg⟩) ∈ ReferenceSSA.Register.carryBindings
              ((AList.lookup source.storage fn).getD []) afterReads (if dst.storage = .virtual then some dst.logical.root else none) at member
            have skip : (if dst.storage = .virtual then some dst.logical.root else none) =
                some dst.logical.root := ite_eq_left storage
            exact (congrArg (fun key => (root, ⟨ty, arg⟩) ∈ ReferenceSSA.Register.carryBindings
              ((AList.lookup source.storage fn).getD []) afterReads key) skip).mp member
          exact skippedCarry carriedMember
        have remains : updateRho afterReads dst.logical.root
            (some ⟨_, .value sum⟩) root = some ⟨ty, arg⟩ :=
          (ite_eq_right different).trans original
        exact (envAfter _ _ _ remains).trans (atGuard.virtual _ _ _ original).symm
      have transferred := receivedSlots slotTypes tailDistinct tailClasses tail afterLoads
      have resumed : VirtualEnvironment source target base resume saved finish := by
        have plan : resume = updateRho (ReferenceSSA.Register.envFromSlots slots rest) dst.logical.root
            (some ⟨_, .value param⟩) := by
          exact resumeEq.trans (by simp [ReferenceSSA.Register.continuationPlan, storage, slots, rest,
            carries, residualCarries] <;> rfl)
        intro root ty operand bound
        have bound := congrFun plan root ▸ bound
        by_cases same : root = dst.logical.root
        · subst root
          have eq : (some ⟨_, SSARead.value param⟩ : Option (Sigma (SSARead EarlyTy (sliceLoweringLanguage slice).literal))) =
              some ⟨ty, operand⟩ := (ite_eq_left rfl).symm.trans bound
          cases Option.some.inj eq
          exact write.2.2.2.1.trans resultLoad.symm
        · exact transferred root ty operand ((ite_eq_right same).symm.trans bound)
      let point : InstructionPoint source target base resume saved finish :=
        ⟨backing.afterVirtualWrite write, resumed⟩
      exact .inr ⟨successor, finish, step, rfl, advance.symm ▸ point.advanceSource, finishCoverage⟩
    | materialized =>
      have write : source.Writes ps ⟨dst.logical, .materialized⟩ wrapped saved := by
        cases dst with
        | mk place cls =>
          cases storage
          exact sourceWrite
      have plan : resume = ReferenceSSA.Register.envFromSlots slots rest := by
        exact resumeEq.trans (by simp [ReferenceSSA.Register.continuationPlan, storage, slots, rest, carries, residualCarries] <;> rfl)
      let point : InstructionPoint source target base resume ps finish :=
        ⟨backing, plan.symm ▸ receivedSlots slotTypes tailDistinct tailClasses tail carriedLoads⟩
      obtain ⟨targetSaved, targetWrite, related⟩ := point.afterMaterializedWrite write
      have foundAssign : next.body.head? = some (.located inst.origin (.assign dst.logical (.value param))) := by
        simp only [ResidualDestination, storage] at dest
        exact dest
      obtain ⟨actualRead, readParam⟩ := registerRead_of_value backing.targetUnaddressed.1
        backing.targetOwnershipBounded (base := base) (operand := .value param) resultLoad
      have stays : actualRead = finish := scalarRegisterRead_state readParam
      subst actualRead
      cases body : next.body with
      | nil => rw [body] at foundAssign; cases foundAssign
      | cons first tail =>
        have firstEq : first = .located inst.origin (.assign dst.logical (.value param)) :=
          Option.some.inj ((congrArg List.head? body).symm.trans foundAssign)
        have assign : StoredLoadPrefix ssa fn next.id 0 [] (.located inst.origin (.assign dst.logical (.value param))) :=
          StoredLoadPrefix.ofBody (prelude := []) (loads := []) (tail := tail) lookup foundNext (body.trans (congrArg (· :: tail) firstEq))
        have wrote : view.StepOutcome finish targetSaved.advance false :=
          (assign.atOperation finishFrame finishBlock finishPC).mpr ⟨wrapped, finish, targetSaved, readParam, targetWrite, rfl⟩
        have live := write_live targetWrite
        have assigns : target.WriteParams [⟨_, ⟨dst.logical, .materialized⟩⟩] [wrapped]
            finish targetSaved false := .cons (by rw [ite_eq_left live]) targetWrite (.nil _)
        have targetClass := (write_tracked targetWrite).choose_spec.2
        have below := (SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸
          materialized_lt_graphBase lookup (finishFrame ▸ targetClass)
        have covered := finishCoverage.afterWrites assigns (by
          intro row member
          cases List.mem_singleton.mp member
          exact .inl below)
        exact .inr ⟨successor, targetSaved.advance, step, wrote, advance.symm ▸ related.advanceSource.advanceTarget,
          covered⟩

end Concrete.Memory.SSARenaming
