import Concrete.Driver.Registry
import Concrete.Frontend.Validate
import Concrete.IntegratedCore
import Concrete.Memory.ReferenceSSAStage
import Concrete.SSA.ZSTErasure.Simulation
import Concrete.SSA.ZSTErasure.Features

/-!
# The Slice 1 pass bundle

`passes` is the Slice 1 bundle: the registered stage functions of the Slice 0 production bundle
(`Driver.production`) at `sliceOne`, and the zero-sized representation erasure
(`SSA.ZSTErasure.pass`) registered once, as the only intra-IR pass, at the SSA point
(`registered_once`). The sealed registered chain (`Registry.loweringChain`) folds the SSA passes
directly after `buildSSA` and before `buildBIR`; `ssaPasses_run` computes what they do to any carrier.

The SSA point threads the SSA work left beside the carrier: the erasure runs discovery from the
work `buildSSA` left and hands on what discovery left (`ssaStage_one_budget`). A released
erasure satisfies the pass postcondition at every budget (`zst_certified`, from
`SSA.ZSTErasure.pass_certified`), and a declined one falls back to its input. Every edge of
both routes is therefore validated (`validated`), and on an LCB profile every edge has trivial
trust (`trusted`). On the generated fragment (`SSA.ZSTErasure.UnsupportedOnlyErased`) a released
erasure's output builds BIR through the registered `buildBIR` that is well formed and passes the
backend feature scan (`release_supported`).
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
  buildSSA := Concrete.Memory.ReferenceSSA.buildSSAWithWork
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

/-- The registered SSA passes run the erasure on any carrier they receive, from the work beside it,
keep the carrier when it declines, and hand on the work it left. That they receive what
`buildSSA` hands off, before `buildBIR`, is the shape of the sealed registered chain
(`Registry.loweringChain`), not part of this statement. -/
theorem ssaPasses_run (profile : Profile) (ssa : SSA (sliceLoweringLanguage sliceOne) profile)
    (remaining : Nat) :
    (registry (passes profile)).ssaPasses.run (ssa, remaining) =
      .ok (((Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa remaining).1.elim ssa Prod.fst),
        (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa remaining).2) := by
  have registered : (registry (passes profile)).ssaPasses =
      foldMeteredPasses (language := sliceLanguage sliceOne)
        [Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)] := rfl
  rw [registered]
  refine (foldMeteredPasses_cons_run (language := sliceLanguage sliceOne) _ [] (ssa, remaining)).trans ?_
  dsimp only
  rcases Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa remaining with
    ⟨_ | ⟨_, _⟩, _⟩ <;> rfl

/-- **One SSA work budget.** On a registered Slice 1 run, at every profile, the work `buildSSA`
hands on is exactly what its program renaming check left of `profile.maxSSAWork`, the carrier the
SSA passes hand on is the release along the proposal of discovery run from that work (or the
input when the release declines), and they hand on what that run left. So the work the renaming
check spends (`profile.maxSSAWork - remaining`) and the work discovery spends
(`remaining - left`) together are at most `profile.maxSSAWork`. -/
theorem ssaStage_one_budget (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {ssa output : SSA (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
    (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
    (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left)) :
    (∃ checked, Concrete.Memory.SSARenamingCheck.checkProducerRenaming memory ssa =
        .ok (checked, remaining)) ∧
      output = (Concrete.SSA.ZSTErasure.release (sliceLanguage sliceOne) ssa
        (Concrete.SSA.ZSTErasure.discover (sliceLanguage sliceOne) ssa
          (Concrete.SSA.ZSTErasure.candidates (sliceLanguage sliceOne) ssa remaining).1)).elim
        ssa Prod.fst ∧
      left = (Concrete.SSA.ZSTErasure.candidates (sliceLanguage sliceOne) ssa remaining).2 ∧
      left ≤ remaining ∧ remaining ≤ profile.maxSSAWork ∧
      (profile.maxSSAWork - remaining) + (remaining - left) ≤ profile.maxSSAWork := by
  change Concrete.Memory.ReferenceSSA.buildSSAWithWork memory = .ok (ssa, remaining) at built
  rw [ssaPasses_run] at passed
  cases passed
  obtain ⟨handed, spends⟩ := Concrete.SSA.ZSTErasure.pass_spends
    (language := sliceLanguage sliceOne) ssa remaining
  have within := Concrete.Memory.ReferenceSSA.buildSSAWithWork_within built
  exact ⟨Concrete.Memory.ReferenceSSA.buildSSAWithWork_renaming built, rfl, handed, spends, within,
    by omega⟩

/-- **Release on the fragment through the registered bundle.** When the registered SSA passes
release the erasure of a carrier from the work beside it, and the carrier builds to BIR in the
fragment of the certificate discovery proposed from that work, the registered `buildBIR` builds
what the passes hand on to well-formed BIR in which the backend scanner finds nothing
unsupported. -/
theorem release_supported (profile : Profile) {ssa output : SSA (sliceLoweringLanguage sliceOne) profile}
    {input : BIR (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
    (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left))
    (released : (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa remaining).1.isSome)
    (built : Concrete.BIR.Build.build ssa = .ok input)
    (fragment : Concrete.SSA.ZSTErasure.UnsupportedOnlyErased (language := sliceLanguage sliceOne)
      (Concrete.SSA.ZSTErasure.discover (sliceLanguage sliceOne) ssa
        (Concrete.SSA.ZSTErasure.candidates (sliceLanguage sliceOne) ssa remaining).1) input) :
    ∃ bir, (registry (passes profile)).buildBIR.run (output, left) = .ok bir ∧
      bir.WF (language := sliceLanguage sliceOne) ∧
      firstUnsupported (language := sliceLanguage sliceOne) bir = none := by
  rw [ssaPasses_run] at passed
  obtain ⟨⟨projected, witness⟩, releasedEq⟩ := Option.isSome_iff_exists.mp released
  rw [releasedEq] at passed
  cases passed
  exact Concrete.SSA.ZSTErasure.release_supported releasedEq built fragment

/-- A released erasure's account witnesses the SSA pass postcondition, at every budget. -/
theorem zst_certified (profile : Profile) :
    MeteredPass.Certified (language := sliceLanguage sliceOne)
      (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)
        (lang := sliceLoweringLanguage sliceOne) (profile := profile)) :=
  Concrete.SSA.ZSTErasure.pass_certified

private theorem ssaPasses_certified (profile : Profile) :
    ∀ p ∈ (passes profile).passesAt .ssa, MeteredPass.Certified (language := sliceLanguage sliceOne) p := by
  intro p member
  cases List.mem_singleton.mp member
  exact zst_certified profile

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
      (ssaPasses_certified profile)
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
      (ssaPasses_certified profile)
      (BIR.Build.build_registered_validated _ rfl)
      (fun _ member => nomatch member)
      (Backend.ValidateEmit.emit_validated _ rfl)

/-- On an LCB profile every edge of both routes has trivial trust. -/
theorem trusted {profile : Profile} (route : Route) (lcb : profile.backend = .lcb) :
    (Registry.pipeline (passes profile) route).Trusted :=
  Registry.pipeline_trusted_of_lcb _ _ lcb

end Concrete.Driver.Slice1
