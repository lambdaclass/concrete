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
work `buildSSA` left and hands on what discovery left (`ssaStage_one_budget`), so the renaming
check and discovery are metered against one budget; `release` is not metered. A released
erasure's returned account witnesses the pass postcondition from a well-formed input at every
budget (`zst_exactAccount`, from `SSA.ZSTErasure.pass_exactAccount`; `zst_certified` follows),
and a declined one falls back to its input. On one run, the carrier `buildSSA` hands off and what
the SSA passes hand on from it are related by `SSAPassExact` (`ssaPasses_exact`), the returned
or identity account witnessing the postcondition between exactly these two carriers; the relation
determines what the passes hand on (`SSAPassExact.run_eq`). The producer's evidence for a run
(`ssaPassEvidence`) names both endpoints and replays at exactly that run
(`SSAPassEvidence.Replays`, `ssaPassEvidence_replays`). Every edge of both routes is therefore
validated (`validated`), and on an LCB profile every edge has trivial trust (`trusted`).

When the BIR of the carrier `buildSSA` hands off lies in the fragment of the certificate discovery
proposed (`SSA.ZSTErasure.UnsupportedOnlyErased`, a premise on that certificate, not a
characterization of generated programs), a released erasure's output builds BIR through the
registered `buildBIR` that is well formed and passes the backend feature scan
(`release_supported`). For both outcomes, release and decline, the same holds when the discovered
certificate covers the carrier's BIR (`SSA.ZSTErasure.ReleaseCovers`,
`release_complete_of_covers`), and so whenever that BIR has no unsupported feature
(`release_complete_of_supported`). That discovery covers every carrier of the erasable fragment
(`SSA.ZSTErasure.ErasableFragment`) is header obligation 2 of `SSA.ZSTErasure`.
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
input when the release declines), and they hand on what that run left, with
`left ≤ remaining ≤ profile.maxSSAWork`. The renaming check and discovery therefore draw on one
budget: what the check spends (`profile.maxSSAWork - remaining`) and what discovery spends
(`remaining - left`) sum to `profile.maxSSAWork - left`, by arithmetic on the last two conjuncts.
`release` is not metered (header obligation 1 of `SSA.ZSTErasure`). -/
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
      left ≤ remaining ∧ remaining ≤ profile.maxSSAWork := by
  change Concrete.Memory.ReferenceSSA.buildSSAWithWork memory = .ok (ssa, remaining) at built
  rw [ssaPasses_run] at passed
  cases passed
  obtain ⟨handed, spends⟩ := Concrete.SSA.ZSTErasure.pass_spends
    (language := sliceLanguage sliceOne) ssa remaining
  have within := Concrete.Memory.ReferenceSSA.buildSSAWithWork_within built
  exact ⟨Concrete.Memory.ReferenceSSA.buildSSAWithWork_renaming built, rfl, handed, spends, within⟩

/-- The carrier `buildSSA` hands off is well formed. -/
private theorem buildSSA_formed (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {ssa : SSA (sliceLoweringLanguage sliceOne) profile} {remaining : Nat}
    (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining)) :
    SSA.WF (language := sliceLanguage sliceOne) ssa :=
  Concrete.Memory.ReferenceSSA.buildSSA_wf (memory := memory) (by
    change Prod.fst <$> Concrete.Memory.ReferenceSSA.buildSSAWithWork memory = .ok ssa
    change Concrete.Memory.ReferenceSSA.buildSSAWithWork memory = .ok (ssa, remaining) at built
    rw [built]
    rfl)

/-- **Release on the fragment through the registered bundle.** When the registered SSA passes
release the erasure of the carrier `buildSSA` hands off from the work beside it, and the carrier
builds to BIR in the fragment of the certificate discovery proposed from that work, the registered `buildBIR` builds
what the passes hand on to well-formed BIR in which the backend scanner finds nothing
unsupported. -/
theorem release_supported (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {ssa output : SSA (sliceLoweringLanguage sliceOne) profile}
    {input : BIR (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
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
  exact Concrete.SSA.ZSTErasure.release_supported releasedEq (buildSSA_formed profile ssaBuilt) built
    fragment

/-- **Release completeness, reduced to coverage.** On a registered Slice 1 run, when the carrier
`buildSSA` hands off builds to BIR that the certificate discovered from the work beside it covers
(`SSA.ZSTErasure.ReleaseCovers`), the registered `buildBIR` builds what the SSA passes hand on,
whether the erasure releases or declines, to well-formed BIR in which the backend scanner finds
nothing unsupported. Coverage itself on the erasable fragment is header obligation 2. -/
theorem release_complete_of_covers (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {ssa output : SSA (sliceLoweringLanguage sliceOne) profile}
    {input : BIR (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
    (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
    (birBuilt : Concrete.BIR.Build.build ssa = .ok input)
    (covers : Concrete.SSA.ZSTErasure.ReleaseCovers (sliceLanguage sliceOne) ssa input remaining)
    (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left)) :
    ∃ bir, (registry (passes profile)).buildBIR.run (output, left) = .ok bir ∧
      bir.WF (language := sliceLanguage sliceOne) ∧
      firstUnsupported (language := sliceLanguage sliceOne) bir = none := by
  rw [ssaPasses_run] at passed
  cases passed
  exact Concrete.SSA.ZSTErasure.pass_supported (buildSSA_formed profile built) birBuilt covers

/-- **Release completeness without unsupported features.** On a registered Slice 1 run whose
carrier builds to BIR with no unsupported feature, what the SSA passes hand on, whether the
erasure releases or declines, builds through the registered `buildBIR` to well-formed BIR in which
the backend scanner finds nothing unsupported, at every budget. -/
theorem release_complete_of_supported (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {ssa output : SSA (sliceLoweringLanguage sliceOne) profile}
    {input : BIR (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
    (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
    (birBuilt : Concrete.BIR.Build.build ssa = .ok input)
    (supported : firstUnsupported (language := sliceLanguage sliceOne) input = none)
    (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left)) :
    ∃ bir, (registry (passes profile)).buildBIR.run (output, left) = .ok bir ∧
      bir.WF (language := sliceLanguage sliceOne) ∧
      firstUnsupported (language := sliceLanguage sliceOne) bir = none :=
  release_complete_of_covers profile built birBuilt
    (Concrete.SSA.ZSTErasure.releaseCovers_of_supported supported remaining) passed

/-- The account a released erasure returns witnesses the SSA pass postcondition when its input is
well formed (`SSA.WF`), and the erasure leaves at most the work it is given, at every budget. A
carrier `buildSSA` hands off is well formed, so on a registered run the premise holds
(`ssaPasses_exact`). -/
theorem zst_exactAccount (profile : Profile) :
    MeteredPass.ExactAccount (language := sliceLanguage sliceOne)
      (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)
        (lang := sliceLoweringLanguage sliceOne) (profile := profile)) :=
  Concrete.SSA.ZSTErasure.pass_exactAccount

/-- **The SSA endpoints of one run, related by the erasure.** `built` is what `buildSSA` hands
off with the work beside it, `passed` what the registered SSA passes hand on. `passed.2` is the
work the erasure leaves, at most the work it was given, and either the erasure releases `passed.1`
from `built` with an account that witnesses the SSA pass postcondition, or it declines, `passed.1`
is `built.1`, and the identity account witnesses the postcondition. So `built` determines
`passed`: it is the result of the registered SSA passes on `built` (`SSAPassExact.run_eq`). -/
def SSAPassExact (profile : Profile)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  passed.2 = (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) built.1 built.2).2 ∧
    passed.2 ≤ built.2 ∧
    ((∃ witness, (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) built.1 built.2).1 =
        some (passed.1, witness) ∧
        PassPostLang (language := sliceLanguage sliceOne) (k := .ssa) built.1 passed.1 witness) ∨
      ((Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) built.1 built.2).1 = none ∧
        passed.1 = built.1 ∧
        PassPostLang (language := sliceLanguage sliceOne) (k := .ssa) built.1 passed.1
          (Account.identityFor (point := .ssa) built.1)))

/-- **The registered SSA passes relate the run's own endpoints.** On a registered Slice 1 run,
the carrier `buildSSA` hands off and what the SSA passes hand on from it satisfy `SSAPassExact`:
the account the erasure returns (or the identity account, when it declines) witnesses the pass
postcondition between exactly these two carriers. Formation of the input comes from `buildSSA`. -/
theorem ssaPasses_exact (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed) :
    SSAPassExact profile built passed := by
  obtain ⟨ssa, remaining⟩ := built
  have formed := buildSSA_formed profile ssaBuilt
  rw [ssaPasses_run] at ran
  cases ran
  refine ⟨rfl,
    (Concrete.SSA.ZSTErasure.pass_spends (language := sliceLanguage sliceOne) ssa remaining).2, ?_⟩
  dsimp only
  cases released : (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne) ssa remaining).1 with
  | none =>
    exact .inr ⟨rfl, rfl, PassPostLang.identity (k := .ssa) formed⟩
  | some result =>
    obtain ⟨output, witness⟩ := result
    exact .inl ⟨witness, rfl,
      Concrete.SSA.ZSTErasure.pass_postLang (language := sliceLanguage sliceOne) released formed⟩

/-- **Related endpoints are the run's.** What `SSAPassExact` relates to `built` is what the
registered SSA passes hand on from `built`: the relation determines both the output and the work
left, so it holds of no other pair. -/
theorem SSAPassExact.run_eq {profile : Profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (exact : SSAPassExact profile built passed) :
    (registry (passes profile)).ssaPasses.run built = .ok passed := by
  obtain ⟨ssa, remaining⟩ := built
  obtain ⟨output, left⟩ := passed
  rw [ssaPasses_run]
  obtain ⟨work, -, outcome⟩ := exact
  dsimp only at work outcome
  subst work
  rcases outcome with ⟨_, released, -⟩ | ⟨declined, same, -⟩
  · rw [released]; rfl
  · rw [declined, same]; rfl

/-- **The SSA-pass evidence of one run**: the endpoints it is about, `built` what `buildSSA`
handed off with the work beside it and `passed` what the registered SSA passes handed on, and the
proof that they are related. -/
structure SSAPassEvidence (profile : Profile) where
  built : SSA (sliceLoweringLanguage sliceOne) profile × Nat
  passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat
  exact : SSAPassExact profile built passed

/-- The evidence the producer issues for a registered run, from the run's `buildSSA` and SSA-pass
equations (`ssaPasses_exact`). -/
def ssaPassEvidence (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed) :
    SSAPassEvidence profile :=
  ⟨built, passed, ssaPasses_exact profile ssaBuilt ran⟩

/-- **Replay of the SSA-pass obligation at one run.** `evidence` replays at the run whose
`buildSSA` handed off `built` and whose SSA passes handed on `passed` when it is about exactly
those endpoints. -/
def SSAPassEvidence.Replays {profile : Profile} (evidence : SSAPassEvidence profile)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  evidence.built = built ∧ evidence.passed = passed

/-- The evidence the producer issues for a run replays at that run. -/
theorem ssaPassEvidence_replays (profile : Profile)
    {memory : Memory (sliceLoweringLanguage sliceOne) profile}
    {built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (ssaBuilt : (registry (passes profile)).buildSSA.run memory = .ok built)
    (ran : (registry (passes profile)).ssaPasses.run built = .ok passed) :
    (ssaPassEvidence profile ssaBuilt ran).Replays built passed :=
  ⟨rfl, rfl⟩

/-- The erasure is certified at every budget, with its returned accounts as witnesses
(`zst_exactAccount`). -/
theorem zst_certified (profile : Profile) :
    MeteredPass.Certified (language := sliceLanguage sliceOne)
      (Concrete.SSA.ZSTErasure.pass (sliceLanguage sliceOne)
        (lang := sliceLoweringLanguage sliceOne) (profile := profile)) :=
  MeteredPass.certified_of_exactAccount (zst_exactAccount profile)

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
