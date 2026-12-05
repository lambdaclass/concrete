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

end Concrete.Memory.SSARenaming
