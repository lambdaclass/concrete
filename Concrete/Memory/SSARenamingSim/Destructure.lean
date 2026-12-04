import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private theorem replayEmptyDestructure {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {p q next base rho ty}
    {place : Place EarlyTy ty}
    (point : InstructionPoint source target base rho p q)
    (step : source.InstructionStep p next false (.destructure ⟨place, .materialized⟩ []) false) :
    ∃ targetNext, target.InstructionStepWith q targetNext false true
      (.destructure ⟨place, .materialized⟩ []) false ∧
      InstructionPoint source target base rho next targetNext := by
  obtain ⟨value, ps, fields, stored, read, valid, values, writes, rfl⟩ := step
  have eq : ([] : List _) = fields := Option.some.inj values
  subst fields
  change source.WriteParams [] [] ps stored false at writes
  cases writes
  let mode : ReadMode := if (sliceLanguage slice).operands.isCopy ty then .copy else .move
  have readMode : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps) := by
    by_cases copy : (sliceLanguage slice).operands.isCopy ty = true
    · simpa [mode, copy, ReadMode.toMemoryRead] using read
    · simpa [mode, copy, ReadMode.toMemoryRead] using read
  obtain ⟨qs, targetRead, related⟩ := point.afterMaterializedRead readMode
  refine ⟨qs.advance, ⟨value, qs, [], qs, ?_, ?_, rfl, .nil qs, rfl⟩,
    related.advanceSource.advanceTarget⟩
  · by_cases copy : (sliceLanguage slice).operands.isCopy ty = true
    · simpa [mode, copy, ReadMode.toMemoryRead] using targetRead
    · simpa [mode, copy, ReadMode.toMemoryRead] using targetRead
  · rw [point.metadata.declarations]
    exact valid

/-- An empty physical destructure replays the checked aggregate read and
the empty destination batch at the stored cursor. -/
private theorem emptyDestructureOps {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {fn block idx origin ty} {place : Place _ ty}
    {before after : Rho language.operands.Ty lang.literal} {ops origins}
    (rename : InstRenames memory fn block idx before
      ⟨origin, .destructure ⟨place, .materialized⟩ []⟩ ops origins after) :
    ops = [.located origin (.destructure (.materialized place) [])] := by
  cases rename with
  | destructure read fields =>
    cases read
    cases fields
    rfl

theorem StoredInstRenaming.materializedEmptyDestructure {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin ty} {place : Place EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .destructure ⟨place, .materialized⟩ []⟩) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base rho p q →
        source.InstructionStep p next false (.destructure ⟨place, .materialized⟩ []) false →
        ∃ targetNext, view.StepOutcome q targetNext false ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨_, _, image, prelude, _, tail, _, before, _, lookup, found, body, rename, _⟩ := stored
  have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
      (.located origin (.destructure (.materialized place) [])) :=
    StoredLoadPrefix.ofBody lookup found
      (body.trans (congrArg (fun ops => prelude ++ ops ++ tail) (emptyDestructureOps rename)))
  refine ⟨before, image.id, prelude.length, ?_⟩
  intro p q next frame atBlock pc point step
  obtain ⟨targetNext, targetStep, related⟩ := replayEmptyDestructure point step
  exact ⟨targetNext, (atOp.atOperation frame atBlock pc).mpr targetStep, related⟩

end Concrete.Memory.SSARenaming
