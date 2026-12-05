import Concrete.Memory.SSARenamingSim.Cursor
import Concrete.Memory.SSARenamingSim.OperandSchedule

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface
open SSARenamingCheck ReferenceSSA
open Concrete.Contracts (Steps)

variable {slice : Slice} {profile : Profile}
variable {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}

private theorem ReadRenames.noPhysicalLoad {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {site before after ops ty}
    {operand : SSARead language.operands.Ty lang.literal ty}
    {read : MemoryRead language.operands.Ty lang.literal ty}
    (renamed : ReadRenames (language := language) site before read ops operand after)
    (virtual : ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual) :
    ops = [] := by
  cases renamed with
  | literal | virtualMove _ | virtualCopy _ => rfl
  | materializedCopy => cases virtual _ (.inl rfl)
  | materializedMove => cases virtual _ (.inr rfl)

private theorem emptyTransferParts
    {source : ReferenceSSA.EarlyMem slice profile} {fn block idx before after ops origins origin bind ty root}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (renamed : InstRenames (language := sliceLanguage slice) source fn block idx before
      ⟨origin, transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ read⟩ ops origins after)
    (virtual : ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual) :
    ∃ middle operand, ops = [] ∧
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before read [] operand middle ∧
      after = updateRho middle root (some ⟨ty, operand⟩) := by
  cases bind <;> cases renamed
  all_goals
    rename_i middle loads writes operand readRename dest
    obtain ⟨rfl, _, rfl⟩ := dest.virtualParts
    have loadless := ReadRenames.noPhysicalLoad readRename virtual
    subst loads
    exact ⟨middle, operand, rfl, readRename, rfl⟩

/-- A bind or assignment with no target operation takes a single source
step. Its binding comes from the checked operand and the actual write. -/
theorem SegmentPoint.skipErasedTransfer
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile} {origin root ty bind}
    {block : ReferenceSSA.EarlyMemBlock slice}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? =
      some ⟨origin, transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ read⟩)
    (virtual : ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p) :
    ∃ after, (Memory.Execution (language := sliceLanguage slice)).step source p after ∧
      SegmentPoint source ssa program (continuation := continuation) after q ∧ after.resourceExhausted = false ∧ sourceSegmentRank source after < sourceSegmentRank source p := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, _, _, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · obtain ⟨middle, operand, rfl, readRename, rfl⟩ := emptyTransferParts rename virtual
    have destChecked : PlaceChecked source p.frame (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) := by
      cases bind <;> exact checked.1
    obtain ⟨_, wroteType, wroteClass, whole, _⟩ := destChecked
    have typed : source.rootType (language := sliceLanguage slice) p.frame root = some ty :=
      whole rfl ▸ wroteType
    obtain ⟨sourceNext, ran⟩ := transfer_steppable_of_safe safe reached running found fetched
    obtain ⟨value, readState, written, evaluated, wrote, rfl⟩ := transfer_read_write ran
    have readFrame := Memory.readValue_frame evaluated
    have writeFrame := writesPoint wrote
    have frame := writeFrame.2.2.1.trans readFrame.frame
    have sameBlock := writeFrame.1.trans readFrame.block
    have advance := congrArg (· + 1) (writeFrame.2.1.trans readFrame.instruction)
    have afterFetch : source.blockAt written.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, sameBlock, frame]
      exact found
    have sourceMove := instructionStep_hosted (next := written.advance) running
      (writeFrame.2.2.2.2.2.trans (readFrame.resourceExhausted.trans running)) found fetched ran
    have agreement := stacked.active.virtualOperand readRename rfl evaluated
    have readPoint := stacked.active.afterVirtualRead readRename evaluated
    have writtenPoint := InstructionPoint.mk (readPoint.toInstructionBacking.afterVirtualWrite wrote)
      (readPoint.virtual.afterTransfer agreement wrote)
    have ready := frame.symm ▸ writtenPoint.advanceSource
    have afterDeclared : RhoDeclared (language := sliceLanguage slice) source p.frame
        (updateRho middle root (some ⟨ty, operand⟩)) :=
      (show RhoDeclared (language := sliceLanguage slice) source p.frame middle from
        fun place argTy arg member => stacked.declared _ _ _ (readRename.lookupBefore member)).insert
        ⟨typed, wroteClass⟩
    have callers := (writeFrame.2.2.2.1.trans readFrame.callers).symm ▸ stacked.callers
    have afterStacked : StackedInstructionPoint source ssa (continuation := continuation) (updateRho middle root (some ⟨ty, operand⟩))
        written.advance q :=
      ⟨ready, frame.symm ▸ stacked.coverage, frame.symm ▸ afterDeclared, stacked.handoff, callers⟩
    have afterCursor := resume written.advance q frame afterFetch sameBlock advance rfl rfl afterStacked
    exact ⟨written.advance, sourceMove, afterCursor,
      writeFrame.2.2.2.2.2.trans (readFrame.resourceExhausted.trans running), sourceSegmentRank_decreases found fetched afterFetch advance⟩
  · cases bind <;> cases plain

private theorem unladenAssignment
    {source : ReferenceSSA.EarlyMem slice profile} {fn block idx before after ops origins origin bind ty place}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (renamed : InstRenames (language := sliceLanguage slice) source fn block idx before
      ⟨origin, transferInstruction bind ⟨place, .materialized⟩ read⟩ ops origins after)
    (virtual : ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual) :
    ∃ operand, ops = [.located origin (.assign place operand)] ∧
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0) before read [] operand after := by
  cases bind <;> cases renamed
  all_goals
    rename_i middle loads writes operand readRename dest
    obtain ⟨rfl, _, rfl⟩ := dest.materializedParts
    have noLoads := ReadRenames.noPhysicalLoad readRename virtual
    subst loads
    exact ⟨operand, rfl, readRename⟩

private theorem ReadRenames.registerRead_keepsFrame
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source target : Memory lang profile} {fn site before after ty} {base}
    {read : MemoryRead _ lang.literal ty} {operand : SSARead _ lang.literal ty}
    {q readState : MemoryRegisters language profile} {value}
    (rename : ReadRenames (language := language) site before read [] operand after)
    (declared : RhoDeclared (language := language) source fn before)
    (handoff : source.HandoffWF (language := language))
    (evaluated : target.readValue q (BIR.registerRead base operand) = some (value, readState)) :
    readState = q := by
  cases rename with
  | literal =>
    rw [BIR.registerRead, Memory.readLiteral_eq] at evaluated
    obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
    exact (Prod.mk.inj eq).2.symm
  | virtualCopy bound | virtualMove bound =>
    cases operand with
    | literal lit =>
      rw [BIR.registerRead, Memory.readLiteral_eq] at evaluated
      obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp evaluated
      exact (Prod.mk.inj eq).2.symm
    | value reg =>
      have copy := declared.copy handoff bound
      simp only [BIR.registerRead, copy, ↓reduceIte] at evaluated
      exact (Memory.copyRead_iff ..).mp evaluated |>.2.2.2

/-- Reflect an assignment with a materialized destination when the operand
needs no synthetic load. The target write is the one selected by the tick. -/
theorem SegmentPoint.reflectDirectAssignment
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind place}
    {block : ReferenceSSA.EarlyMemBlock slice}
    {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? =
      some ⟨origin, transferInstruction bind ⟨place, .materialized⟩ read⟩)
    (virtual : ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (targetTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false) :
    ∃ p', (Memory.Execution (language := sliceLanguage slice)).step source p p' ∧
      SegmentPoint source ssa program (continuation := continuation) p' next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, _, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · obtain ⟨operand, rfl, readRename⟩ := unladenAssignment rename virtual
    obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, allOps⟩ := image
    have storedId := eq_of_beq (Array.find?_some
      (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
        (.located origin (.assign place operand)) :=
      StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
    have tick := (atOp.atOperation stacked.active.frame.symm storedId.symm pc).mp targetTick
    obtain ⟨targetValue, targetRead, targetSaved, readTarget, writeTarget, rfl⟩ := tick
    have noChange := ReadRenames.registerRead_keepsFrame readRename stacked.declared stacked.handoff readTarget
    subst targetRead
    obtain ⟨_, ran⟩ := transfer_steppable_of_safe safe reached running found fetched
    obtain ⟨value, readState, written, evaluated, wrote, rfl⟩ := transfer_read_write ran
    have sameValue := (stacked.active.virtualOperand readRename rfl evaluated).symm.trans
      (operandValue_read readTarget)
    cases Option.some.inj sameValue
    have readPoint := stacked.active.afterVirtualRead readRename evaluated
    obtain ⟨replayed, writes, aligned⟩ := readPoint.afterMaterializedWrite wrote
    have sameWrite : replayed = targetSaved := Option.some.inj (writes.2.2.1.symm.trans writeTarget.2.2.1)
    subst replayed
    have sourceRead := Memory.readValue_frame evaluated
    have sourceWrite := writesPoint wrote
    have targetWrite := writesPoint writeTarget
    have frame := sourceWrite.2.2.1.trans sourceRead.frame
    have sourceBlock := sourceWrite.1.trans sourceRead.block
    have sourcePC := congrArg (· + 1) (sourceWrite.2.1.trans sourceRead.instruction)
    have nextFetch : source.blockAt written.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, sourceBlock, frame]
      exact found
    have sourceMove := instructionStep_hosted (next := written.advance) running
      (sourceWrite.2.2.2.2.2.trans (sourceRead.resourceExhausted.trans running)) found fetched ran
    have declared : RhoDeclared (language := sliceLanguage slice) source p.frame after :=
      fun place argTy arg member => stacked.declared _ _ _ (readRename.lookupBefore member)
    have live := write_live writeTarget
    have params : (ssa.regView (language := sliceLanguage slice)).metaView.WriteParams
        [⟨ty, ⟨place, .materialized⟩⟩] [targetValue] q targetSaved false :=
      .cons (by rw [ite_eq_left live]) writeTarget (.nil _)
    have below := materialized_lt_graphBase lookup
      (stacked.active.frame.symm ▸ (write_tracked writeTarget).choose_spec.2)
    have vacant := stacked.coverage.afterWrites params (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below))
    refine ⟨written.advance, sourceMove, resume written.advance targetSaved.advance frame nextFetch
      sourceBlock sourcePC targetWrite.1 (congrArg (· + 1) targetWrite.2.1) ?_⟩
    exact ⟨frame.symm ▸ aligned.advanceSource.advanceTarget, frame.symm ▸ vacant,
      frame.symm ▸ declared, stacked.handoff,
      (sourceWrite.2.2.2.1.trans sourceRead.callers).symm ▸ targetWrite.2.2.2.1.symm ▸ stacked.callers⟩
  · cases bind <;> cases plain

private theorem toVirtualLoad
    {source : ReferenceSSA.EarlyMem slice profile} {fn block idx before after ops origins origin bind ty root mode}
    {place : Place EarlyTy ty}
    (renamed : InstRenames (language := sliceLanguage slice) source fn block idx before
      ⟨origin, transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ (mode.toMemoryRead ⟨place, .materialized⟩)⟩
      ops origins after) :
    ∃ reg, ops = [.synthetic (.instOperand fn block idx 0) (.load mode reg place)] ∧
      after = updateRho before root (some ⟨ty, .value reg⟩) := by
  cases bind <;> cases renamed
  all_goals
    rename_i middle loads writes operand readRename dest
    obtain ⟨rfl, _, rfl⟩ := dest.virtualParts
    obtain ⟨reg, rfl, rfl, rfl⟩ := readRename.materializedLoad
    exact ⟨reg, rfl, rfl⟩

/-- A physical read into a virtual binding pairs with the actual synthetic
load. The virtual destination's checked Copy type makes the new register
available at the next instruction boundary. -/
theorem SegmentPoint.reflectLoadToVirtual
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind place root} {mode : ReadMode}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind
      (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) (mode.toMemoryRead ⟨place, .materialized⟩)⟩)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (formed : ssa.WF (language := sliceLanguage slice))
    (targetTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false) :
    ∃ p', (Memory.Execution (language := sliceLanguage slice)).step source p p' ∧
      SegmentPoint source ssa program (continuation := continuation) p' next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, fresh, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · obtain ⟨reg, rfl, rfl⟩ := toVirtualLoad rename
    let op : SSAOp (sliceLoweringLanguage slice) :=
      .synthetic (.instOperand p.frame block.id p.instruction 0) (.load mode reg place)
    obtain ⟨_, _, stored, prelude, _, lookup, targetAt, pc, allOps⟩ := image
    have storedId := eq_of_beq (Array.find?_some
      (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) [] op :=
      StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
    have raw := (atOp.atOperation stacked.active.frame.symm storedId.symm pc).mp targetTick
    have checkedPlaces : PlaceChecked source p.frame (⟨⟨root, []⟩, .virtual⟩ : MemoryPlace EarlyTy ty) ∧
        PlaceChecked source p.frame (⟨place, .materialized⟩ : MemoryPlace EarlyTy ty) := by
      cases bind <;> cases mode <;> exact checked
    obtain ⟨_, type, destClass, whole, _⟩ := checkedPlaces.1
    obtain ⟨_, srcType, srcClass, _, _⟩ := checkedPlaces.2
    have typed := whole rfl ▸ type
    have copy := Concrete.Memory.virtualRootType_copy stacked.handoff destClass typed
    have defined : ⟨ty, reg⟩ ∈ opDefs op := .head _
    obtain ⟨targetType, targetClass, _⟩ := atOp.definitionReady formed defined
    have distinct : ∀ name argTy (arg : SSAValue _ argTy), before name = some ⟨argTy, .value arg⟩ →
        arg.id ≠ reg.id := by
      have avoids : ReferenceSSA.Register.Env.AvoidsDefs before [op] := by
        cases bind <;> exact fresh
      exact fun name argTy arg binding => avoids name argTy arg binding op (.head _) _ defined
    obtain ⟨_, ran⟩ := transfer_steppable_of_safe safe reached running found fetched
    obtain ⟨value, readState, written, evaluated, wrote, rfl⟩ := transfer_read_write ran
    let view := ssa.regView (language := sliceLanguage slice)
    let targetRoot := (BIR.register (language := sliceLanguage slice)
      (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) reg).logical.root
    have atRegister : view.metaView.classAt q.frame targetRoot = some .virtual :=
      (congrArg (fun fn => view.metaView.classAt fn targetRoot) stacked.active.frame).symm.trans targetClass
    obtain ⟨_, _, _, reflected, available⟩ := stacked.active.physicalLoad
      ⟨_, srcType⟩ srcClass atRegister raw
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluated.symm.trans reflected))
    have readPoint := stacked.active.afterSyntheticLoad ⟨_, srcType, srcClass⟩ atRegister raw evaluated distinct
    have related := InstructionPoint.mk (readPoint.toInstructionBacking.afterVirtualWrite wrote)
      (readPoint.virtual.afterTransfer (operand := .value reg) available wrote)
    obtain ⟨_, targetRead, saved, evaluatedTarget, wroteTarget, rfl⟩ := raw
    have sourceRead := Memory.readValue_frame evaluated
    have sourceWrite := writesPoint wrote
    have targetFields := Memory.readValue_frame evaluatedTarget
    have savedFields := paramOutcomePoint wroteTarget
    have frame := sourceWrite.2.2.1.trans sourceRead.frame
    have sourceBlock := sourceWrite.1.trans sourceRead.block
    have sourcePC := congrArg (· + 1) (sourceWrite.2.1.trans sourceRead.instruction)
    have nextFetch : source.blockAt written.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, sourceBlock, frame]
      exact found
    have sourceMove := instructionStep_hosted (next := written.advance) running
      (sourceWrite.2.2.2.2.2.trans (sourceRead.resourceExhausted.trans running)) found fetched ran
    have declared := stacked.declared.insert (ty := ty) (operand := .value reg) ⟨typed, destClass⟩
    have readCoverage : LinearRegisterCoverage (ssa.regView (language := sliceLanguage slice)).metaView
        (SSA.baseOf (language := sliceLanguage slice) ssa p.frame) targetRead := by
      intro ty reg typ linear
      refine Bool.eq_false_iff.mpr fun occupied => ?_
      have prior := readValue_initialized_subset evaluatedTarget _ (List.contains_iff_mem.mp occupied)
      exact Bool.noConfusion ((stacked.coverage ty reg (targetFields.frame ▸ typ) linear).symm.trans
        (List.contains_iff_mem.mpr prior))
    have vacant := readCoverage.afterWrites wroteTarget (by
      intro row member
      cases List.mem_singleton.mp member
      refine .inr ⟨?_, copy⟩
      exact (congrArg (fun fn => view.metaView.rootType fn targetRoot)
        (targetFields.frame.trans stacked.active.frame.symm)).trans targetType)
    refine ⟨written.advance, sourceMove, resume written.advance saved.advance frame nextFetch sourceBlock
      sourcePC (savedFields.1.trans targetFields.block)
      (congrArg (· + 1) (savedFields.2.1.trans targetFields.instruction)) ?_⟩
    exact ⟨frame.symm ▸ related.advanceSource, frame.symm ▸ vacant, frame.symm ▸ declared,
      stacked.handoff, (sourceWrite.2.2.2.1.trans sourceRead.callers).symm ▸
      (savedFields.2.2.2.1.trans targetFields.callers).symm ▸ stacked.callers⟩
  · cases bind <;> cases plain

private theorem readSingleton {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {memory : Memory lang profile} {state next : MemoryRegisters language profile}
    {ty} {operand : MemoryRead language.operands.Ty lang.literal ty} {value}
    (read : memory.readValue state operand = some (value, next)) :
    memory.readOperands [⟨ty, operand⟩] state = some ([value], next) := by
  simp only [Memory.readOperands, read]
  rfl

private theorem toMaterializedLoad
    {source : ReferenceSSA.EarlyMem slice profile} {fn block idx before after ops origins origin bind ty mode}
    {inputPlace into : Place EarlyTy ty}
    (renamed : InstRenames (language := sliceLanguage slice) source fn block idx before
      ⟨origin, transferInstruction bind ⟨into, .materialized⟩ (mode.toMemoryRead ⟨inputPlace, .materialized⟩)⟩
      ops origins after) :
    ∃ reg, ops = [.synthetic (.instOperand fn block idx 0) (.load mode reg inputPlace),
      .located origin (.assign into (.value reg))] ∧ after = before := by
  cases bind <;> cases renamed
  all_goals
    rename_i middle loads writes operand readRename dest
    obtain ⟨rfl, _, rfl⟩ := dest.materializedParts
    obtain ⟨reg, rfl, rfl, rfl⟩ := readRename.materializedLoad
    exact ⟨reg, rfl, rfl⟩

/-- The number of operations still available in the current stored body. -/
def targetBlockRank (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (q : MemoryRegisters (sliceLanguage slice) profile) : Nat :=
  (((ssa.regView (language := sliceLanguage slice)).bodyAt q.frame q.block).map
    (fun body => body.length - q.instruction)).getD 0

/-- The load and assignment of a physical transfer both come from the
checked interval. The source steps once, using the read, write and program
counter from its whole instruction outcome. -/
theorem SegmentPoint.loadedAssignmentReady
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q loaded : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind}
    {mode : ReadMode} {inputPlace into : Place EarlyTy ty} {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind ⟨into, .materialized⟩
      (mode.toMemoryRead ⟨inputPlace, .materialized⟩)⟩)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (formed : ssa.WF (language := sliceLanguage slice))
    (loadTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q loaded false) :
    ∃ p' next, (Memory.Execution (language := sliceLanguage slice)).step source p p' ∧
      (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded next false ∧
      SegmentPoint source ssa program (continuation := continuation) p' next ∧
      targetBlockRank ssa loaded < targetBlockRank ssa q ∧
      ∀ actual exhausting, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded actual exhausting →
        exhausting = false ∧ actual = next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, fresh, image, resume⟩ |
    ⟨_, _, _, _, plain⟩
  · obtain ⟨reg, rfl, environment⟩ := toMaterializedLoad rename
    subst after
    let site := CFGSite.instOperand p.frame block.id p.instruction 0
    let load : SSAOp (sliceLoweringLanguage slice) := .synthetic site (.load mode reg inputPlace)
    let store : SSAOp (sliceLoweringLanguage slice) := .located origin (.assign into (.value reg))
    obtain ⟨locals, graph, stored, prelude, tail, lookup, targetAt, pc, allOps⟩ := image
    have storedId := eq_of_beq (Array.find?_some
      (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have atOp : StoredLoadPrefix ssa p.frame q.block (prelude.length + [load].length) [load] store :=
      storedId ▸ StoredLoadPrefix.ofBody lookup (storedId ▸ targetAt) allOps
    have loadAt : [load][0]? = some load := rfl
    have beginPC : q.instruction = prelude.length + [load].length - [load].length + 0 := by
      simpa only [Nat.add_sub_cancel, Nat.add_zero] using pc
    have checkedPlace : PlaceChecked source p.frame (⟨inputPlace, .materialized⟩ : MemoryPlace EarlyTy ty) := by
      cases bind <;> cases mode <;> exact checked.2
    have classified : ∃ t, source.rootType p.frame inputPlace.root = some t ∧
        source.classAt p.frame inputPlace.root = some .materialized :=
      ⟨checkedPlace.choose, checkedPlace.choose_spec.1, checkedPlace.choose_spec.2.1⟩
    have targetFrame := stacked.active.frame.symm
    have normal := atOp.interval.reflectOperandLoad formed targetFrame rfl beginPC loadAt
      stacked.active.toInstructionBacking checkedPlace loadTick
    obtain ⟨_, _, _, _, backing, loadedFrame, loadedBlock, loadedPC, _⟩ := normal
    have atAssign : loaded.instruction = prelude.length + [load].length := by
      rw [loadedPC]
      simp
    have body : OperandLoadRun source ssa p.frame q.block [load] (prelude.length + [load].length)
        0 (indexedOperandReads 0 [⟨ty, mode.toMemoryRead ⟨inputPlace, .materialized⟩⟩]) p q loaded := by
      have run := OperandLoadRun.cons targetFrame rfl beginPC loadAt classified loadTick
        (fun _ _ _ => OperandLoadRun.nil loadedFrame loadedBlock atAssign)
      cases mode <;> exact run
    have operands : OperandsRename (language := sliceLanguage slice)
        (CFGSite.instOperand p.frame block.id p.instruction) 0 before
        [⟨ty, mode.toMemoryRead ⟨inputPlace, .materialized⟩⟩] [load] [⟨ty, .value reg⟩] before := by
      cases mode
      · exact .cons .materializedCopy .nil
      · exact .cons .materializedMove .nil
    have avoids : ReferenceSSA.Register.Env.AvoidsDefs before ([load] ++ [store]) := by
      cases bind <;> exact fresh
    obtain ⟨values, sourceRead, targetRead, readSource, readTarget, aligned⟩ :=
      atOp.interval.consumeOperands formed operands stacked.active stacked.handoff stacked.declared avoids body
    obtain ⟨_, ran⟩ := transfer_steppable_of_safe safe reached running found fetched
    obtain ⟨value, readState, written, evaluated, wrote, rfl⟩ := transfer_read_write ran
    have readOne : source.readOperands [⟨ty, mode.toMemoryRead ⟨inputPlace, .materialized⟩⟩] p =
        some ([value], readState) :=
      readSingleton evaluated
    obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (readOne.symm.trans readSource))
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
    have single : (view.metaView.readValue loaded (BIR.registerRead base (.value reg)) >>= fun (v, state) =>
        some ([v], state)) = some ([value], targetRead) := readTarget
    obtain ⟨⟨v, afterRead⟩, evaluatedTarget, result⟩ := Option.bind_eq_some_iff.mp single
    have targetPair := Prod.mk.inj (Option.some.inj result)
    have both := List.cons.inj targetPair.1
    cases both.1
    cases targetPair.2
    obtain ⟨targetSaved, wroteTarget, storedPoint⟩ := aligned.afterMaterializedWrite wrote
    have afterOperations : view.StepOutcome loaded targetSaved.advance false :=
      (atOp.atOperation loadedFrame loadedBlock atAssign).mpr
        ⟨value, targetRead, targetSaved, evaluatedTarget, wroteTarget, rfl⟩
    have onlyOutcome (actual : MemoryRegisters (sliceLanguage slice) profile) (exhausting : Bool)
        (tick : view.StepOutcome loaded actual exhausting) :
        exhausting = false ∧ actual = targetSaved.advance := by
      have storedTick := (atOp.atOperation loadedFrame loadedBlock atAssign).mp tick
      cases exhausting with
      | true => exact False.elim storedTick
      | false =>
        obtain ⟨observed, read, saved, evaluated', wrote', rfl⟩ := storedTick
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (evaluatedTarget.symm.trans evaluated'))
        exact ⟨rfl, congrArg MemoryRegisters.advance (Option.some.inj (wrote'.2.2.1.symm.trans wroteTarget.2.2.1))⟩
    have targetBody := (registerBlock (ssa := ssa) (q := q) (targetFrame.symm ▸ lookup) targetAt).1
    have loadedBody := (registerBlock (ssa := ssa) (q := loaded)
      (loadedFrame.symm ▸ lookup) (loadedBlock.symm ▸ targetAt)).1
    have storedSize : stored.body.length = prelude.length + 2 + tail.length := by
      have sizeEq := congrArg List.length allOps
      exact sizeEq.trans (List.length_append.trans (congrArg (· + tail.length) List.length_append))
    have qRank : targetBlockRank ssa q = stored.body.length - q.instruction := by
      refine (congrArg (fun result => (result.map (fun body => body.length - q.instruction)).getD 0) targetBody).trans ?_
      exact congrArg (· - q.instruction) (List.length_map (as := stored.body) _)
    have loadedRank : targetBlockRank ssa loaded = stored.body.length - loaded.instruction := by
      refine (congrArg (fun result => (result.map (fun body => body.length - loaded.instruction)).getD 0)
        loadedBody).trans ?_
      exact congrArg (· - loaded.instruction) (List.length_map (as := stored.body) _)
    have lower : targetBlockRank ssa loaded < targetBlockRank ssa q := by
      rw [qRank, loadedRank]
      change loaded.instruction = prelude.length + 1 at atAssign
      omega
    have sourceFields := Memory.readValue_frame evaluated
    have sourceWrite := writesPoint wrote
    have targetFields := Memory.readValue_frame evaluatedTarget
    have targetWrite := writesPoint wroteTarget
    have frame := sourceWrite.2.2.1.trans sourceFields.frame
    have sourceBlock := sourceWrite.1.trans sourceFields.block
    have sourcePC := congrArg (· + 1) (sourceWrite.2.1.trans sourceFields.instruction)
    have nextFetch : source.blockAt written.advance = some block := by
      unfold Memory.blockAt at found ⊢
      rw [MemoryRegisters.advance_toMemoryFrame, sourceBlock, frame]
      exact found
    have sourceMove := instructionStep_hosted (next := written.advance) running
      (sourceWrite.2.2.2.2.2.trans (sourceFields.resourceExhausted.trans running)) found fetched ran
    have atLoad := atOp.interval.atLoad loadAt
    have rawLoad := (atLoad.atOperation targetFrame rfl beginPC).mp loadTick
    have origins : ∀ root ∈ loaded.initialized,
        root ∈ q.initialized ∨ OperandLoadInitializes (SSA.baseOf (language := sliceLanguage slice) ssa p.frame)
          [load] root := by
      obtain ⟨_, read, saved, evaluatedLoad, wroteLoad, rfl⟩ := rawLoad
      intro root member
      rcases writeParams_initialized_origins wroteLoad root member with original | ⟨row, definition, eq⟩
      · exact .inl (readValue_initialized_subset evaluatedLoad _ original)
      · cases List.mem_singleton.mp definition
        exact .inr ⟨load, .head _, ⟨ty, reg⟩, .head _, congrArg PlaceId.id eq⟩
    have coverage := atOp.interval.coverageAfterOperands formed operands targetFrame loadedFrame
      backing.targetUnique stacked.coverage origins readTarget
    have params : (ssa.regView (language := sliceLanguage slice)).metaView.WriteParams
        [⟨ty, ⟨into, .materialized⟩⟩] [value] targetRead targetSaved false :=
      .cons (by rw [ite_eq_left (write_live wroteTarget)]) wroteTarget (.nil _)
    have below := materialized_lt_graphBase lookup
      ((targetFields.frame.trans loadedFrame) ▸ (write_tracked wroteTarget).choose_spec.2)
    have vacant := coverage.afterWrites params (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below))
    let sourceArgs : List (Sigma (MemoryRead EarlyTy (sliceLoweringLanguage slice).literal)) :=
      [⟨ty, mode.toMemoryRead ⟨inputPlace, .materialized⟩⟩]
    have atIndexed := Eq.mp (congrArg (fun args => source.readOperands (language := sliceLanguage slice)
      args p = some ([value], readState)) (indexedOperandReads_source (slice := slice) 0 sourceArgs).symm) readOne
    have loadedCallers := OperandLoadRun.callers atOp.interval body atIndexed
    have finalTargetPC : targetSaved.advance.instruction = q.instruction + [load, store].length := by
      change targetSaved.instruction + 1 = _
      rw [targetWrite.2.1, targetFields.instruction, atAssign, pc]
      rfl
    refine ⟨written.advance, targetSaved.advance, sourceMove, afterOperations, ?_, lower, onlyOutcome⟩
    refine resume written.advance targetSaved.advance frame nextFetch sourceBlock sourcePC
      (targetWrite.1.trans (targetFields.block.trans loadedBlock)) finalTargetPC ?_
    exact ⟨frame.symm ▸ storedPoint.advanceSource.advanceTarget, frame.symm ▸ vacant,
      frame.symm ▸ stacked.declared, stacked.handoff,
      (sourceWrite.2.2.2.1.trans sourceFields.callers).symm ▸
      (targetWrite.2.2.2.1.trans (targetFields.callers.trans loadedCallers)).symm ▸ stacked.callers⟩
  · cases bind <;> cases plain

/-- The source remains at the instruction while the target consumes a load
for an assignment. The checked boundary and the actual tick determine
the one pending assignment. -/
inductive TransferCursor
    (source : ReferenceSSA.EarlyMem slice profile) (ssa : ReferenceSSA.Register.EarlySSA slice profile)
    (program : CheckedProgramRenaming source ssa)
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    (p : MemoryRegisters (sliceLanguage slice) profile) :
    MemoryRegisters (sliceLanguage slice) profile → Prop where
  | boundary {q} : SegmentPoint source ssa program (continuation := continuation) p q → TransferCursor source ssa program (continuation := continuation) p q
  | pending {q loaded origin ty bind} {mode : ReadMode} {inputPlace into : Place EarlyTy ty}
      {block : ReferenceSSA.EarlyMemBlock slice} :
      SegmentPoint source ssa program (continuation := continuation) p q →
      source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, transferInstruction bind ⟨into, .materialized⟩
        (mode.toMemoryRead ⟨inputPlace, .materialized⟩)⟩ →
      (ssa.regView (language := sliceLanguage slice)).StepOutcome q loaded false →
      TransferCursor source ssa program (continuation := continuation) p loaded

private theorem splitRead {ty} (read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty) :
    (∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual) ∨
    ∃ (mode : ReadMode) (place : Place EarlyTy ty), read = mode.toMemoryRead ⟨place, .materialized⟩ := by
  cases read with
  | literal _ =>
    exact .inl (fun _ equal => by rcases equal with h | h <;> cases h)
  | copy place =>
    cases place with
    | mk logical storage =>
      cases storage
      case materialized => exact .inr ⟨.copy, logical, rfl⟩
      case virtual => exact .inl (fun _ equal => by rcases equal with h | h <;> cases h; rfl)
  | move place =>
    cases place with
    | mk logical storage =>
      cases storage
      case materialized => exact .inr ⟨.move, logical, rfl⟩
      case virtual => exact .inl (fun _ equal => by rcases equal with h | h <;> cases h; rfl)

/-- The pending assignment is enabled and its actual successor pairs with
the complete source transfer. -/
theorem TransferCursor.finishPending
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q loaded : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind}
    {mode : ReadMode} {inputPlace into : Place EarlyTy ty} {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind ⟨into, .materialized⟩
      (mode.toMemoryRead ⟨inputPlace, .materialized⟩)⟩)
    (loadTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q loaded false)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (formed : ssa.WF (language := sliceLanguage slice)) :
    (∃ next, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded next false) ∧
    ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome loaded actual mode →
      mode = false ∧
      SimStep ((Memory.Execution (language := sliceLanguage slice)).step source)
        (TransferCursor source ssa program (continuation := continuation)) (fun p _ => sourceSegmentRank source p)
        (fun _ q => targetBlockRank ssa q) p loaded actual := by
  obtain ⟨sourceNext, next, sourceStep, targetStep, after, _, only⟩ :=
    point.loadedAssignmentReady found fetched running safe reached formed loadTick
  refine ⟨⟨next, targetStep⟩, ?_⟩
  intro actual mode tick
  obtain ⟨ordinary, rfl⟩ := only actual mode tick
  exact ⟨ordinary, .paired sourceNext sourceStep (.boundary after)⟩

/-- The producer omits virtual lifetimes and transfers that stay in the
virtual environment. Class and fetch are checked at the source cursor. -/
inductive ErasedInstruction (source : ReferenceSSA.EarlyMem slice profile)
    (p : MemoryRegisters (sliceLanguage slice) profile) : Prop where
  | begin {block origin root} :
      source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, .beginLifetime root⟩ →
      source.classAt p.frame root = some .virtual → ErasedInstruction source p
  | release {block origin root} :
      source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, .endLifetime root⟩ →
      source.classAt p.frame root = some .virtual → ErasedInstruction source p
  | transfer {block origin root ty bind} {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty} :
      source.blockAt p = some block →
      block.body[p.instruction]? = some ⟨origin, transferInstruction bind ⟨⟨root, []⟩, .virtual⟩ read⟩ →
      (∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual) →
      ErasedInstruction source p

/-- A running bind or assignment is either erased, paired with a target
operation, or awaiting the assignment after its actual operand load. -/
theorem SegmentPoint.decideTransfer
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q next : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind}
    {dst : MemoryPlace EarlyTy ty} {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind dst read⟩)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (formed : ssa.WF (language := sliceLanguage slice))
    (nonerased : ¬ ErasedInstruction source p)
    (targetTick : (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false) :
    (∃ done, (Memory.Execution (language := sliceLanguage slice)).step source p done ∧
      SegmentPoint source ssa program (continuation := continuation) done next) ∨
    (∃ (ty : EarlyTy) (readMode : ReadMode) (inputPlace into : Place EarlyTy ty)
        (block : ReferenceSSA.EarlyMemBlock slice) (origin : Origin) (bind : Bool),
      source.blockAt p = some block ∧
      block.body[p.instruction]? = some ⟨origin, transferInstruction bind ⟨into, .materialized⟩
        (readMode.toMemoryRead ⟨inputPlace, .materialized⟩)⟩) := by
  cases dst with
  | mk location storage =>
    cases storage with
    | materialized =>
      rcases splitRead read with direct | ⟨mode, input, rfl⟩
      · obtain ⟨done, tick, cursor⟩ := point.reflectDirectAssignment found fetched direct running safe reached targetTick
        exact .inl ⟨done, tick, cursor⟩
      · exact .inr ⟨_, mode, input, location, block, origin, bind, found, fetched⟩
    | virtual =>
      have full : location.path = [] := by
        rcases point.ordinaryOrResidual found fetched with
          ⟨_, _, _, _, checked, _, _, _, _, _⟩ | ⟨_, _, _, _, plain⟩
        · have checked : PlaceChecked source p.frame (⟨location, .virtual⟩ : MemoryPlace EarlyTy ty) := by
            cases bind <;> exact checked.1
          exact checked.choose_spec.2.2.2 rfl
        · cases bind <;> cases plain
      obtain ⟨root, path⟩ := location
      change path = [] at full
      subst path
      rcases splitRead read with direct | ⟨mode, input, rfl⟩
      · exact (nonerased (.transfer found fetched direct)).elim
      · obtain ⟨done, tick, cursor⟩ :=
          point.reflectLoadToVirtual found fetched running safe reached formed targetTick
        exact .inl ⟨done, tick, cursor⟩

private theorem ReadRenames.virtualOnly {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {site before after ty} {operand : SSARead language.operands.Ty lang.literal ty}
    {read : MemoryRead language.operands.Ty lang.literal ty}
    (rename : ReadRenames (language := language) site before read [] operand after) :
    ∀ place, read = .copy place ∨ read = .move place → place.storage = .virtual := by
  cases rename <;> intro place eq <;> rcases eq with h | h <;> cases h <;> rfl

private theorem TransferDestRenames.transferShape
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal}
    {origin ty} {dst : MemoryPlace _ ty} {operand writes origins}
    (rename : TransferDestRenames (language := language) before origin dst operand writes origins after) :
    (∃ place, dst = ⟨place, .materialized⟩ ∧ writes = [.located origin (.assign place operand)]) ∨
      ∃ root, dst = ⟨⟨root, []⟩, .virtual⟩ := by
  cases rename with
  | materialized => exact .inl ⟨_, rfl, rfl⟩
  | virtual => exact .inr ⟨_, rfl⟩

/-- A non-erased transfer has a first target tick, uniquely determined by
its checked operand load or by its already-live assignment destination. -/
theorem SegmentPoint.transferProgress
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile} {origin ty bind}
    {dst : MemoryPlace EarlyTy ty} {read : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    {block : ReferenceSSA.EarlyMemBlock slice}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (found : source.blockAt p = some block)
    (fetched : block.body[p.instruction]? = some ⟨origin, transferInstruction bind dst read⟩)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (formed : ssa.WF (language := sliceLanguage slice))
    (nonerased : ¬ ErasedInstruction source p) :
    ∃ next, (ssa.regView (language := sliceLanguage slice)).StepOutcome q next false ∧
      ∀ actual mode, (ssa.regView (language := sliceLanguage slice)).StepOutcome q actual mode →
        mode = false ∧ actual = next := by
  rcases point.ordinaryOrResidual found fetched with
    ⟨before, after, ops, origins, checked, stacked, rename, fresh, image, _⟩ |
    ⟨_, _, _, _, impossible⟩
  · obtain ⟨next, sourceStep⟩ := transfer_steppable_of_safe safe reached running found fetched
    obtain ⟨value, ps, saved, evaluated, wrote, _⟩ := transfer_read_write sourceStep
    have parts : ∃ (middle : ReferenceSSA.Register.Env slice) (loads writes : ReferenceSSA.Register.Body slice) (operand : SSARead EarlyTy (sliceLoweringLanguage slice).literal ty),
        ReadRenames (language := sliceLanguage slice) (.instOperand p.frame block.id p.instruction 0)
          before read loads operand middle ∧
        TransferDestRenames (language := sliceLanguage slice) middle origin dst operand writes origins after ∧
        ops = loads ++ writes := by
      cases bind <;> cases rename <;> exact ⟨_, _, _, _, ‹_›, ‹_›, rfl⟩
    obtain ⟨middle, loads, writes, operand, readRename, dstRename, rfl⟩ := parts
    obtain ⟨locals, graph, stored, prelude, tail, lookup, targetAt, pc, allOps⟩ := image
    have id := eq_of_beq (Array.find?_some
      (p := fun b : ReferenceSSA.Register.EarlySSABlock slice => b.id == q.block) targetAt)
    have body : stored.body = prelude ++ loads ++ (writes ++ tail) := by
      refine allOps.trans ?_
      change List.append (List.append prelude (List.append loads writes)) tail =
        List.append (List.append prelude loads) (List.append writes tail)
      exact (List.append_assoc prelude (loads ++ writes) tail).trans
        ((congrArg (List.append prelude) (List.append_assoc loads writes tail)).trans
          (List.append_assoc prelude loads (writes ++ tail)).symm)
    have interval : StoredLoadInterval ssa p.frame stored.id (prelude.length + loads.length) loads :=
      ⟨locals, graph, stored, lookup, id ▸ targetAt,
        body.symm ▸ residualLoadInterval_split prelude loads (writes ++ tail)⟩
    have frame := stacked.active.frame.symm
    have start : q.instruction = prelude.length + loads.length - loads.length := by omega
    have readChecked : ReadChecked source p.frame read := by cases bind <;> exact checked.2
    have avoids : ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ writes) := by cases bind <;> exact fresh
    let operands : OperandsRename (language := sliceLanguage slice)
        (.instOperand p.frame block.id p.instruction) 0 before [⟨ty, read⟩] loads [⟨ty, operand⟩] middle :=
      List.append_nil loads ▸ OperandsRename.cons readRename .nil
    obtain ⟨final, _, _, run, _⟩ := interval.runOperands formed operands frame id.symm start
      stacked.active avoids (by intro arg mem; cases List.mem_singleton.mp mem; exact readChecked)
      stacked.coverage (readSingleton evaluated)
    let view := ssa.regView (language := sliceLanguage slice)
    have scheduled : Nonempty (OperandSchedule view q final loads.length) :=
      Eq.mp (congrArg (fun count => Nonempty (OperandSchedule view q final count)) (Nat.sub_zero _))
        (run.schedule interval formed stacked.active.toInstructionBacking)
    obtain ⟨schedule⟩ := scheduled
    by_cases empty : loads = []
    · subst loads
      rcases dstRename.transferShape with ⟨place, rfl, rfl⟩ | ⟨root, rfl⟩
      · have same : final = q := schedule.last.symm.trans schedule.first
        subst final
        obtain ⟨vals, readSource, readTarget, sourceRead, replay, consumed⟩ :=
          interval.consumeOperands formed operands stacked.active stacked.handoff stacked.declared avoids run
        obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj ((readSingleton evaluated).symm.trans sourceRead))
        let base := SSA.baseOf (language := sliceLanguage slice) ssa p.frame
        change (view.metaView.readValue q (BIR.registerRead base operand) >>= fun (v, state) =>
          some ([v], state)) = some ([value], readTarget) at replay
        obtain ⟨⟨v, state⟩, ran, eq⟩ := Option.bind_eq_some_iff.mp replay
        simp only [Option.some.injEq, Prod.mk.injEq, List.cons.injEq, and_true] at eq
        obtain ⟨rfl, rfl⟩ := eq
        obtain ⟨targetSaved, write, _⟩ := consumed.afterMaterializedWrite wrote
        have atOp : StoredLoadPrefix ssa p.frame stored.id (prelude.length + [].length) []
            (.located origin (.assign place operand)) :=
          StoredLoadPrefix.ofBody lookup (id ▸ targetAt) allOps
        have tick : view.StepOutcome q targetSaved.advance false :=
          (atOp.atOperation frame id.symm pc).mpr ⟨v, state, targetSaved, ran, write, rfl⟩
        refine ⟨targetSaved.advance, tick, ?_⟩
        intro actual mode actualTick
        cases mode with
        | true => exact ((atOp.atOperation frame id.symm pc).mp actualTick).elim
        | false =>
          obtain ⟨_, _, saved', read', write', rfl⟩ := (atOp.atOperation frame id.symm pc).mp actualTick
          obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (ran.symm.trans read'))
          have same := Option.some.inj (write'.2.2.1.symm.trans write.2.2.1)
          exact ⟨rfl, congrArg MemoryRegisters.advance same⟩
      · exact (nonerased (.transfer found fetched readRename.virtualOnly)).elim
    · have inside : 0 < loads.length := List.length_pos_iff.mpr empty
      have tick := schedule.tick 0 inside
      refine ⟨schedule.checkpoint 1, Eq.mp (congrArg
        (fun start => view.StepOutcome start (schedule.checkpoint 1) false) schedule.first) tick, ?_⟩
      intro actual mode actualTick
      exact schedule.unique 0 inside actual mode (Eq.mp (congrArg (fun start => view.StepOutcome start actual mode) schedule.first.symm) actualTick)
  · cases bind <;> cases impossible

/-- The checked erasure advances the source segment without a target tick. -/
theorem SegmentPoint.eraseOnce
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {program} {p q : MemoryRegisters (sliceLanguage slice) profile}
    (point : SegmentPoint source ssa program (continuation := continuation) p q)
    (running : p.resourceExhausted = false)
    (safe : ProgramSafe (Memory.Execution (language := sliceLanguage slice)) source)
    (reached : (Memory.Execution (language := sliceLanguage slice)).finite source p)
    (erased : ErasedInstruction source p) :
    ∃ next, (Memory.Execution (language := sliceLanguage slice)).step source p next ∧
      SegmentPoint source ssa program (continuation := continuation) next q ∧ next.resourceExhausted = false ∧
      sourceSegmentRank source next < sourceSegmentRank source p := by
  cases erased with
  | begin found fetched virtual =>
    exact point.skipVirtualBegin (fun _ actual => Option.some.inj (found.symm.trans actual) ▸ fetched)
      virtual running safe reached
  | release found fetched virtual =>
    exact point.skipVirtualEnd (fun _ actual => Option.some.inj (found.symm.trans actual) ▸ fetched)
      virtual running safe reached
  | transfer found fetched virtual =>
    exact point.skipErasedTransfer found fetched virtual running safe reached

private theorem transferLoadInterval {slice : Slice}
    (prelude loads ops tail : List (SSAOp (sliceLoweringLanguage slice))) :
    ResidualLoadInterval (prelude ++ (loads ++ ops) ++ tail) loads (prelude.length + loads.length) := by
  rw [List.append_assoc prelude, List.append_assoc loads, ← List.append_assoc prelude]
  exact residualLoadInterval_split prelude loads (ops ++ tail)

private theorem StoredInstRenaming.transferInterval {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty} {read}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst read⟩) :
    ∃ before afterRead after loads operand ops origins targetBlock start,
      ReadRenames (language := sliceLanguage slice) (.instOperand fn block idx 0)
        before read loads operand afterRead ∧
      TransferDestRenames (language := sliceLanguage slice) afterRead origin dst operand ops origins after ∧
      StoredLoadInterval ssa fn targetBlock (start + loads.length) loads ∧
      (∀ op, ops = [op] → StoredLoadPrefix ssa fn targetBlock (start + loads.length) loads op) ∧
      ReferenceSSA.Register.Env.AvoidsDefs before (loads ++ ops) := by
  obtain ⟨locals, graph, image, prelude, _, tail, origins, before, after, lookup, found, body, rename, fresh⟩ := stored
  cases bind <;> cases rename
  all_goals
    rename_i middle loads ops operand readRename destRename
    refine ⟨before, middle, after, loads, operand, ops, origins, image.id, prelude.length,
      readRename, destRename, ?_, ?_, fresh⟩
    · exact ⟨locals, graph, image, lookup, found,
        body.symm ▸ transferLoadInterval (slice := slice) prelude loads ops tail⟩
    · intro op singleton
      subst ops
      exact StoredLoadPrefix.ofBody lookup found body

private theorem TransferDestRenames.shape
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal}
    {origin ty} {dst : MemoryPlace _ ty} {operand ops origins}
    (rename : TransferDestRenames (language := language) before origin dst operand ops origins after) :
    (∃ place, dst = ⟨place, .materialized⟩ ∧ ops = [.located origin (.assign place operand)] ∧ after = before) ∨
    (∃ root, dst = ⟨⟨root, []⟩, .virtual⟩ ∧ after = updateRho before root (some ⟨ty, operand⟩)) := by
  cases rename with
  | materialized => exact .inl ⟨_, rfl, rfl, rfl⟩
  | virtual => exact .inr ⟨_, rfl, rfl⟩

/-- A checked bind or assignment reads its operand once on each side.
Virtual destinations bind the prepared SSA name. Materialized destinations
consume the prepared operand and perform the checked store. -/
theorem StoredInstRenaming.transfer {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin bind ty} {dst : MemoryPlace EarlyTy ty}
    {src : MemoryRead EarlyTy (sliceLoweringLanguage slice).literal ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, transferInstruction bind dst src⟩)
    (formed : ssa.WF (language := sliceLanguage slice))
    (checked : SSARenamingCheck.InstructionChecked source fn (transferInstruction bind dst src)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (transferInstruction bind dst src) false →
        ∃ targetNext, Steps (fun a b => view.StepOutcome a b false) q targetNext ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage (language := sliceLanguage slice) view.metaView base targetNext := by
  have checkedPlaces : SSARenamingCheck.PlaceChecked source fn dst ∧
      SSARenamingCheck.ReadChecked source fn src := by
    cases bind <;> exact checked
  obtain ⟨before, middle, after, loads, operand, ops, _, targetBlock, start, rename, dest, interval,
    atAssign, fresh⟩ := stored.transferInterval
  let view := ssa.regView (language := sliceLanguage slice)
  let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
  refine ⟨before, after, targetBlock, start, ?_⟩
  intro p q next frame atBlock pc stacked step
  have point := stacked.active
  have coverage := stacked.coverage
  have callerFrame := stacked.active.frame.trans frame
  rw [callerFrame] at point coverage
  obtain ⟨value, ps, saved, evaluated, written, rfl⟩ := transfer_read_write step
  let renamed : OperandsRename (language := sliceLanguage slice) (.instOperand fn block idx) 0 before
      [⟨ty, src⟩] loads [⟨ty, operand⟩] middle :=
    (List.append_nil loads) ▸ OperandsRename.cons rename .nil
  have reads : source.readOperands [⟨ty, src⟩] p = some ([value], ps) := by
    change (source.readValue p src >>= _) = _
    rw [evaluated]
    rfl
  have startPC : q.instruction = start + loads.length - loads.length := by omega
  obtain ⟨final, steps, _, run, initializes⟩ := interval.runOperands formed renamed frame atBlock
    startPC point fresh
    (by intro arg member; cases List.mem_singleton.mp member; exact checkedPlaces.2) coverage reads
  obtain ⟨_, _, _, _, finalFrame, finalBlock, finalPC, finalBacking, _⟩ :=
    interval.simulateLoadPrefix formed point.toInstructionBacking run
  obtain ⟨_, _, targetRead, sourceRead, replay, consumed⟩ :=
    interval.consumeOperands formed renamed point stacked.handoff (callerFrame ▸ stacked.declared) fresh run
  obtain ⟨rfl, rfl⟩ := Prod.mk.inj (Option.some.inj (reads.symm.trans sourceRead))
  have afterReadCoverage := interval.coverageAfterOperands formed renamed frame finalFrame
    finalBacking.targetUnique coverage initializes replay
  change (view.metaView.readValue final (BIR.registerRead base operand) >>= fun (v, state) =>
    some ([v], state)) = some ([value], targetRead) at replay
  obtain ⟨⟨loaded, state⟩, ran, outcome⟩ := Option.bind_eq_some_iff.mp replay
  simp only [Option.some.injEq, Prod.mk.injEq, List.cons.injEq, and_true] at outcome
  obtain ⟨loadedEq, stateEq⟩ := outcome
  subst loaded state
  rcases dest.shape with ⟨place, dstEq, opsEq, afterEq⟩ | ⟨root, dstEq, afterEq⟩
  · subst dst ops after
    obtain ⟨targetSaved, targetWrite, related⟩ := consumed.afterMaterializedWrite written
    have inserted := atAssign _ rfl
    have tick : view.StepOutcome final targetSaved.advance false :=
      (inserted.atOperation finalFrame finalBlock finalPC).mpr
      ⟨value, targetRead, targetSaved, ran, targetWrite, rfl⟩
    have live := write_live targetWrite
    have params : view.metaView.WriteParams [⟨ty, ⟨place, .materialized⟩⟩] [value]
        targetRead targetSaved false := .cons (by rw [ite_eq_left live]) targetWrite (.nil _)
    obtain ⟨locals, graph, _, lookup, _, _, _⟩ := inserted.stored
    have readFrame := (Memory.readValue_frame ran).frame.trans finalFrame
    have below := materialized_lt_graphBase lookup (readFrame ▸ (write_tracked targetWrite).choose_spec.2)
    have vacant := afterReadCoverage.afterWrites params (by
      intro row member
      cases List.mem_singleton.mp member
      exact .inl ((SSA.baseOf_of_lookup (language := sliceLanguage slice) lookup).symm ▸ below))
    exact ⟨targetSaved.advance, steps.append (.cons tick (.nil _)),
      related.advanceSource.advanceTarget, vacant⟩
  · subst dst after
    have copy : (sliceLanguage slice).operands.isCopy ty = true := by
      obtain ⟨_, declared, cls, typed, _⟩ := checkedPlaces.1
      have copied := Concrete.Memory.virtualRootType_copy stacked.handoff cls declared
      exact typed rfl ▸ copied
    have unchanged : targetRead = final := by
      cases operand with
      | literal literal =>
        change view.metaView.readValue final (.literal literal) = some (value, targetRead) at ran
        have eval := (Memory.readLiteral_eq (language := sliceLanguage slice)
          (lang := sliceLoweringLanguage slice) view.metaView final literal).symm.trans ran
        obtain ⟨_, _, eq⟩ := Option.map_eq_some_iff.mp eval
        exact (Prod.mk.inj eq).2.symm
      | value reg =>
        simp only [BIR.registerRead, copy, ↓reduceIte] at ran
        exact (Memory.copyRead_iff ..).mp ran |>.2.2.2
    have available := operandValue_read ran
    subst targetRead
    have savedPoint : InstructionPoint source view.metaView base _ saved final :=
      ⟨consumed.toInstructionBacking.afterVirtualWrite written, consumed.virtual.afterTransfer available written⟩
    exact ⟨final, steps, savedPoint.advanceSource, afterReadCoverage⟩

end Concrete.Memory.SSARenaming
