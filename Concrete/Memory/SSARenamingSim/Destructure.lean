import Concrete.Memory.SSARenamingSim.Operands

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

theorem AggregateRenames.environment {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {ty} {src : MemoryPlace _ ty} {aggregate : SSAAggregate _ ty}
    {before after : Rho language.operands.Ty lang.literal}
    (rename : AggregateRenames (language := language) before src aggregate after)
    (copyBindings : ∀ {root tp read}, before root = some ⟨tp, read⟩ →
      language.operands.isCopy tp = true) :
    after = before := by
  cases rename with
  | materialized => rfl
  | virtual binding => simp [copyBindings binding]

theorem InstructionPoint.replayAggregate
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source target : Memory lang profile} {base p q pRead ty value}
    {src : MemoryPlace _ ty} {aggregate : SSAAggregate _ ty}
    {before after : Rho language.operands.Ty lang.literal}
    (point : InstructionPoint source target base before p q)
    (rename : AggregateRenames (language := language) before src aggregate after)
    (copyBindings : ∀ {root tp read}, before root = some ⟨tp, read⟩ →
      language.operands.isCopy tp = true)
    (site : CFGSite)
    (sourceRead : source.readValue p (aggregateRead src) = some (value, pRead)) :
    ∃ qRead, target.readValue q (aggregateRead (aggregatePlace base aggregate)) = some (value, qRead) ∧
      InstructionPoint source target base after pRead qRead := by
  cases rename with
  | materialized =>
    by_cases copy : language.operands.isCopy ty = true
    · simp only [aggregateRead, copy, ite_true, aggregatePlace] at sourceRead ⊢
      exact point.afterMaterializedRead (mode := .copy) sourceRead
    · simp only [aggregateRead, copy, aggregatePlace] at sourceRead ⊢
      exact point.afterMaterializedRead (mode := .move) sourceRead
  | @virtual root reg binding =>
    have copy := copyBindings binding
    simp only [aggregateRead, copy, ite_true, aggregatePlace] at sourceRead ⊢
    have rename : ReadRenames (language := language) site before
        (.copy ⟨⟨root, []⟩, .virtual⟩) [] (.value reg) before := .virtualCopy binding
    have available := point.virtualOperand rename rfl sourceRead
    have afterRead := point.afterVirtualRead rename sourceRead
    obtain ⟨next, read, related⟩ := afterRead.consumeOperand available (by
      intro _ _ _ _ _ moved
      simp [BIR.registerRead, copy] at moved)
    simp only [BIR.registerRead, copy, ite_true] at read
    exact ⟨next, read, related⟩

theorem InstRenames.destructureParts
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {source : Memory lang profile} {fn block idx origin ty}
    {src : MemoryPlace _ ty} {fields ops origins} {before after : Rho language.operands.Ty lang.literal}
    (rename : InstRenames (language := language) source fn block idx before
      ⟨origin, .destructure src fields⟩ ops origins after) :
    ∃ aggregate dests middle,
      ops = [.located origin (.destructure aggregate dests)] ∧
      AggregateRenames (language := language) before src aggregate middle ∧
      BindingsRename (language := language) middle fields dests after := by
  cases rename
  exact ⟨_, _, _, rfl, ‹_›, ‹_›⟩

theorem BindingsRename.noDestinations
    {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {dests}
    (rename : BindingsRename (language := language) before [] dests after) :
    dests = [] ∧ after = before := by
  cases rename
  exact ⟨rfl, rfl⟩

/-- Empty-field destructures can consume either a physical aggregate or a
register. A nonempty field projection cannot step in the slice semantics. -/
theorem StoredInstRenaming.destructure {slice : Slice} {profile : Profile}
    {continuation : SavedContinuation (sliceLanguage slice) (sliceLoweringLanguage slice)}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin ty fields} {src : MemoryPlace EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx ⟨origin, .destructure src fields⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ before after targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        StackedInstructionPoint source ssa (continuation := continuation) before p q →
        source.InstructionStep p next false (.destructure src fields) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base after next targetNext ∧
          LinearRegisterCoverage view.metaView base targetNext := by
  obtain ⟨_, _, image, prelude, ops, tail, _, before, after, lookup, found, body, rename, _⟩ := stored
  obtain ⟨aggregate, dests, middle, rfl, aggregateRename, destinations⟩ := rename.destructureParts
  have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
      (.located origin (.destructure aggregate dests)) := StoredLoadPrefix.ofBody lookup found body
  refine ⟨before, after, image.id, prelude.length, ?_⟩
  intro p q next frame atBlock pc stacked step
  have empty : fields = [] := Classical.byContradiction fun nonempty => slice_destructure_no_step nonempty step
  subst fields
  obtain ⟨rfl, rfl⟩ := destinations.noDestinations
  obtain ⟨value, ps, values, saved, evaluated, valid, projected, writes, rfl⟩ := step
  cases writes
  have point := stacked.active
  rw [stacked.active.frame.trans frame] at point
  obtain ⟨read, ran, related⟩ := point.replayAggregate aggregateRename
    (stacked.declared.copy stacked.handoff)
    (.instOperand fn block idx 0) evaluated
  refine ⟨read.advance, (atOp.atOperation frame atBlock pc).mpr ?_, related.advanceSource.advanceTarget, ?_⟩
  · exact ⟨value, read, [], read, ran, point.metadata.declarations ▸ valid, projected, .nil _, rfl⟩
  · have coverage := stacked.coverage
    rw [stacked.active.frame.trans frame] at coverage
    have vacant := coverage.afterRead ran
    exact vacant

end Concrete.Memory.SSARenaming
