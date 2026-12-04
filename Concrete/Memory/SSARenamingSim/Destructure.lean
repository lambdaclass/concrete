import Concrete.Memory.SSARenamingSim.Parameters
import Concrete.Memory.SSARenamingResidual

namespace Concrete.Memory.SSARenaming

open Concrete.Interfaces ConcreteSpec.Core ConcreteSpec.StageInterface

private def physicalSSABindings {Ty : Type} (fields : List (FieldId × Sigma (MemoryPlace Ty))) :
    List (FieldId × Sigma (SSADest Ty)) :=
  fields.map fun (field, ⟨ty, place⟩) => (field, ⟨ty, .place place.logical⟩)

private theorem physicalBindings {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {before after : Rho language.operands.Ty lang.literal} {fields bindings}
    (rename : BindingsRename before fields bindings after)
    (physical : physicalParameters (language := language) (fields.map Prod.snd)) :
    bindings = physicalSSABindings fields := by
  induction rename with
  | nil => rfl
  | @cons _ _ _ field ty place dest tail dests head rest ih =>
    have headClass := physical ⟨ty, place⟩ (.head _)
    have tailClass : physicalParameters (language := language) (tail.map Prod.snd) :=
      fun param member => physical param (.tail _ member)
    cases head with
    | virtual => cases headClass
    | materialized =>
      simp only [physicalSSABindings, List.map_cons, ih tailClass]

private theorem physicalDestructureOps {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty} {profile : Profile}
    {memory : Memory lang profile} {fn block idx origin ty fields} {place : Place _ ty}
    {before after : Rho language.operands.Ty lang.literal} {ops origins}
    (rename : InstRenames memory fn block idx before
      ⟨origin, .destructure ⟨place, .materialized⟩ fields⟩ ops origins after)
    (physical : physicalParameters (language := language) (fields.map Prod.snd)) :
    ops = [.located origin (.destructure (.materialized place) (physicalSSABindings fields))] := by
  cases rename with
  | destructure aggregate fields =>
    cases aggregate
    rw [physicalBindings fields physical]

private theorem replayMaterializedDestructure {slice : Slice} {profile : Profile}
    {source target : ReferenceSSA.EarlyMem slice profile} {p q next base rho ty fields exhausting}
    {place : Place EarlyTy ty}
    (point : InstructionPoint source target base rho p q)
    (physical : physicalParameters (language := sliceLanguage slice) (fields.map Prod.snd))
    (step : source.InstructionStep p next false (.destructure ⟨place, .materialized⟩ fields) exhausting) :
    ∃ targetNext, target.InstructionStepWith q targetNext false true
      (.destructure ⟨place, .materialized⟩ fields) exhausting ∧
      InstructionPoint source target base rho next targetNext := by
  obtain ⟨value, ps, values, stored, read, valid, projected, writes, rfl⟩ := step
  let mode : ReadMode := if (sliceLanguage slice).operands.isCopy ty then .copy else .move
  have readMode : source.readValue p (mode.toMemoryRead ⟨place, .materialized⟩) = some (value, ps) := by
    by_cases copy : (sliceLanguage slice).operands.isCopy ty = true
    · simpa [mode, copy, ReadMode.toMemoryRead] using read
    · simpa [mode, copy, ReadMode.toMemoryRead] using read
  obtain ⟨qs, targetRead, related⟩ := point.afterMaterializedRead readMode
  obtain ⟨targetStored, targetWrites, after⟩ := related.materializedParamOutcome physical writes
  refine ⟨targetStored.advance, ⟨value, qs, values, targetStored, ?_, ?_, projected, targetWrites, rfl⟩,
    after.advanceSource.advanceTarget⟩
  · by_cases copy : (sliceLanguage slice).operands.isCopy ty = true
    · simpa [mode, copy, ReadMode.toMemoryRead] using targetRead
    · simpa [mode, copy, ReadMode.toMemoryRead] using targetRead
  · rw [point.metadata.declarations]
    exact valid

private theorem decodePhysicalDestructure {language : CoreLanguage}
    {lang : LoweringLanguage language.operands.Ty}
    {ty : language.operands.Ty} {fields : List (FieldId × Sigma (MemoryPlace language.operands.Ty))}
    {place : Place _ ty} (base : Nat)
    (physical : physicalParameters (language := language) (fields.map Prod.snd)) :
    decodeInst (language := language) (lang := lang) base
      (.destructure (.materialized place) (physicalSSABindings fields)) =
        .destructure ⟨place, .materialized⟩ fields := by
  change MemoryInst.destructure ⟨place, .materialized⟩
    ((physicalSSABindings fields).map _) = _
  congr 1
  with_unfolding_all rw [physicalSSABindings, List.map_map]
  conv => rhs; rw [← List.map_id fields]
  apply List.map_congr_left
  rintro ⟨field, ⟨fieldTy, dst⟩⟩ member
  have cls := physical ⟨fieldTy, dst⟩ (List.mem_map_of_mem member)
  obtain ⟨dst, storage⟩ := dst
  change storage = .materialized at cls
  subst storage
  rfl

/-- Replay a checked physical aggregate read and its actual destination
batch, including resource refusal. -/
theorem StoredInstRenaming.materializedDestructure {slice : Slice} {profile : Profile}
    {source : ReferenceSSA.EarlyMem slice profile} {ssa : ReferenceSSA.Register.EarlySSA slice profile}
    {fn block idx origin ty fields} {place : Place EarlyTy ty}
    (stored : StoredInstRenaming source ssa fn block idx
      ⟨origin, .destructure ⟨place, .materialized⟩ fields⟩)
    (physical : physicalParameters (language := sliceLanguage slice) (fields.map Prod.snd)) :
    let view := ssa.regView (language := sliceLanguage slice)
    let base := SSA.baseOf (language := sliceLanguage slice) ssa fn
    ∃ rho targetBlock start,
      ∀ p q next : MemoryRegisters (sliceLanguage slice) profile,
        ∀ exhausting,
        q.frame = fn → q.block = targetBlock → q.instruction = start →
        InstructionPoint source view.metaView base rho p q →
        source.InstructionStep p next false (.destructure ⟨place, .materialized⟩ fields) exhausting →
        ∃ targetNext, view.StepOutcome q targetNext exhausting ∧
          InstructionPoint source view.metaView base rho next targetNext := by
  obtain ⟨_, _, image, prelude, _, tail, _, before, _, lookup, found, body, rename, _⟩ := stored
  have atOp : StoredLoadPrefix ssa fn image.id (prelude.length + [].length) []
      (.located origin (.destructure (.materialized place) (physicalSSABindings fields))) :=
    StoredLoadPrefix.ofBody lookup found
      (body.trans (congrArg (fun ops => prelude ++ ops ++ tail) (physicalDestructureOps rename physical)))
  refine ⟨before, image.id, prelude.length, ?_⟩
  intro p q next exhausting frame atBlock pc point step
  obtain ⟨targetNext, targetStep, related⟩ := replayMaterializedDestructure point physical step
  refine ⟨targetNext, (atOp.atOperation frame atBlock pc).mpr ?_, related⟩
  change (ssa.regView (language := sliceLanguage slice)).metaView.InstructionStepWith
    q targetNext false true (decodeInst (SSA.baseOf ssa fn)
      (.destructure (.materialized place) (physicalSSABindings fields))) exhausting
  exact (decodePhysicalDestructure (lang := sliceLoweringLanguage slice)
    (place := place) (SSA.baseOf ssa fn) physical).symm ▸ targetStep

/-- The empty physical destructure is the empty instance of batch replay. -/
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
  obtain ⟨before, targetBlock, start, replay⟩ := stored.materializedDestructure (fun _ member => nomatch member)
  exact ⟨before, targetBlock, start, fun p q next => replay p q next false⟩

end Concrete.Memory.SSARenaming
