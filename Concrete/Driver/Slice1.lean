import Concrete.Driver.Registry
import Concrete.Frontend.Validate
import Concrete.IntegratedCore
import Concrete.Memory.ReferenceSSAStage
import Concrete.SSA.ZSTErasure.Simulation

/-!
# The Slice 1 pass bundle

`passes` is the Slice 1 bundle: the registered stage functions of the Slice 0 production bundle
(`Driver.production`) at `sliceOne`, and the zero-sized representation erasure
(`SSA.ZSTErasure.pass`) registered once, as the only intra-IR pass, at the SSA point
(`registered_once`). The sealed registered chain (`Registry.loweringChain`) folds the SSA passes
directly after `buildSSA` and before `buildBIR`; `ssaPasses_run` computes what they do to any carrier.

A released erasure satisfies the pass postcondition (`zst_exactAccount`, from
`SSA.ZSTErasure.pass_postLang`), and a declined one falls back to its input. Every edge of
both routes is therefore validated (`validated`), and on an LCB profile every edge has trivial
trust (`trusted`).
-/

namespace Concrete.Driver.Slice1

open Concrete.Interfaces ConcreteSpec.StageInterface

/-- The Slice 1 pass bundle. -/
def passes (profile : Profile) : Passes sliceOne profile where
  lex := Concrete.Lex.lexStream
  elaborate := Concrete.IntegratedCore.elaborate sliceOne
  checkCore := ConcreteSpec.Admission.checkInput
  lowerCore := Concrete.Core.LowerMIR.lowerCore
  lowerUnchecked := Concrete.Core.LowerMIR.lowerUnchecked
  lowerMemory := Concrete.Memory.Validate.lowerMemory
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSA
  buildBIR := Concrete.BIR.Build.build
  emit := Concrete.Backend.ValidateEmit.emit (language := sliceLanguage sliceOne)
  passesAt
    | .ssa => [Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)]
    | .mir | .memory | .bir => []

/-- The erasure is registered exactly once, at the SSA point, and no other pass is. -/
theorem registered_once (profile : Profile) :
    (passes profile).passesAt .ssa = [Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)] ∧
      (passes profile).passesAt .mir = [] ∧ (passes profile).passesAt .memory = [] ∧
      (passes profile).passesAt .bir = [] :=
  ⟨rfl, rfl, rfl, rfl⟩

/-- The registered SSA passes run the erasure on any carrier they receive, and keep the carrier when
it declines. That they receive the carrier `buildSSA` hands off, before `buildBIR`, is the shape of
the sealed registered chain (`Registry.loweringChain`), not part of this statement. -/
theorem ssaPasses_run (profile : Profile) (ssa : SSA (sliceLoweringLanguage sliceOne) profile) :
    (registry (passes profile)).ssaPasses.run ssa =
      .ok ((Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa).elim ssa Prod.fst) := by
  have registered : (registry (passes profile)).ssaPasses =
      foldPasses (language := sliceLanguage sliceOne) (k := .ssa)
        [Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)] := rfl
  rw [registered]
  refine (foldPasses_cons_run (language := sliceLanguage sliceOne) (k := .ssa) _ [] ssa).trans ?_
  cases Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa <;> rfl

/-- A released erasure's account witnesses the SSA pass postcondition. -/
theorem zst_exactAccount (profile : Profile) :
    IRPass.ExactAccount (language := sliceLanguage sliceOne)
      (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)
        (lang := sliceLoweringLanguage sliceOne) (profile := profile)) :=
  fun _ _ _ formed released => Concrete.SSA.ZSTErasure.pass_postLang released formed

private theorem ssaPasses_validated (profile : Profile) :
    ∀ p ∈ (passes profile).passesAt .ssa,
      (p.toStage (language := sliceLanguage sliceOne)).Validated := by
  intro p member
  cases List.mem_singleton.mp member
  exact IRPass.toStage_validated_of_exactAccount (zst_exactAccount profile)

/-- Every edge of both registered Slice 1 routes, including the registered erasure, is
validated. -/
theorem validated (profile : Profile) (route : Route) :
    (Registry.pipeline (passes profile) route).Validated := by
  cases route with
  | checked =>
    exact Registry.pipeline_validated_checked (passes profile)
      (Frontend.Validate.lexer_validated _ rfl)
      (Frontend.Validate.parser_validated _)
      (Frontend.Validate.elaborator_validated _ rfl)
      (IntegratedCore.admission_validated _ rfl)
      (Core.LowerMIR.lowerCore_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.Validate.lowerMemory_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.ReferenceSSA.buildSSA_validated _ rfl)
      (ssaPasses_validated profile)
      (BIR.Build.build_registered_validated _ rfl)
      (fun _ member => nomatch member)
      (Backend.ValidateEmit.emit_validated _ rfl)
  | unchecked =>
    exact Registry.pipeline_validated_unchecked (passes profile)
      (Frontend.Validate.lexer_validated _ rfl)
      (Frontend.Validate.parser_validated _)
      (Frontend.Validate.elaborator_validated _ rfl)
      (eligibilityEntry_validated (sliceLanguage sliceOne) sliceOne)
      (IntegratedCore.typingEntry_validated (sliceLanguage sliceOne) sliceOne)
      (Core.LowerMIR.lowerUnchecked_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.Validate.lowerMemory_validated _ rfl)
      (fun _ member => nomatch member)
      (Memory.ReferenceSSA.buildSSA_validated _ rfl)
      (ssaPasses_validated profile)
      (BIR.Build.build_registered_validated _ rfl)
      (fun _ member => nomatch member)
      (Backend.ValidateEmit.emit_validated _ rfl)

/-- On an LCB profile every edge of both routes has trivial trust. -/
theorem trusted {profile : Profile} (route : Route) (lcb : profile.backend = .lcb) :
    (Registry.pipeline (passes profile) route).Trusted :=
  Registry.pipeline_trusted_of_lcb _ _ lcb

end Concrete.Driver.Slice1
