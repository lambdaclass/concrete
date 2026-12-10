import ConcreteChecks.StageInterfaces.ZSTCertificate
import Concrete.Driver.Slice1Evidence
import Concrete.Certificate

/-! Controls for the zero-sized representation projection (brief-v2 step 8, first part).

Carriers come from bytes through the registered route (`ZSTCertificate.ssaOf`). The projected
carrier is the output of the registered SSA passes of the Slice 1 bundle
(`Driver.Slice1.passes`), where `ZSTErasure.pass` proposes its own certificate; `buildBIR`, the
backend feature scan and `emit` are the bundle's registered stages. Bypassing the registered SSA
edge leaves the zero-sized root in place (`consume_unprojected_unsupported`). -/

namespace ConcreteChecks.StageInterfaces.ZSTErasureControls

open Concrete Concrete.Interfaces ConcreteSpec.StageInterface
open ConcreteChecks.StageInterfaces.ZSTCertificate

private abbrev language := sliceLanguage sliceOne
private abbrev profile : Profile :=
  Driver.productionProfile .lcb .x86_64Linux Driver.productionSSAWork

private abbrev passes : Passes sliceOne profile := Driver.Slice1.passes profile

/-- What happens downstream of a carrier and the work beside it: whether `buildBIR` succeeds,
whether the backend feature scan finds nothing unsupported, and whether `emit` succeeds. -/
def downstream (ssa : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Bool × Bool × Bool :=
  match (registry passes).buildBIR.run ssa with
  | .error _ => (false, false, false)
  | .ok bir => (true, (firstUnsupported (language := language) bir).isNone,
      ((registry passes).emit.run bir).toBool)

/-- Downstream of the registered SSA passes, and whether the erasure released its output. -/
def afterPass (route : Route) (bytes : ByteArray) : Option (Option (Bool × Bool × Bool)) :=
  (ssaOf route bytes).map fun (ssa, remaining) =>
    match (registry passes).ssaPasses.run (ssa, remaining) with
    | .ok output =>
      if (Concrete.SSA.ZSTErasure.pass language ssa remaining).1.isSome then some (downstream output)
      else none
    | .error _ => none

/-- Downstream of the unprojected carrier. -/
def withoutPass (route : Route) (bytes : ByteArray) : Option (Bool × Bool × Bool) :=
  (ssaOf route bytes).map downstream

/-- Without the projection, the zero-sized root's lifetime start reaches the backend scan. -/
theorem consume_unprojected_unsupported :
    withoutPass .checked consume = some (true, false, false) := by
  unfold withoutPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem consume_projected_emits :
    afterPass .checked consume = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_projected_emits :
    afterPass .checked moveChain = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_unchecked_projected_emits :
    afterPass .unchecked moveChain = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

theorem twoStructs_projected_emits :
    afterPass .checked twoStructs = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- The overflow trap with a live token is kept by the projection. -/
theorem liveAtOverflow_projected_emits :
    afterPass .unchecked liveAtOverflow = some (some (true, true, true)) := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- Whether the carrier's own BIR lies in the erasure's fragment (`UnsupportedOnlyErased`) for
`certificate` of the carrier and the work beside it; `none` when the carrier does not build. -/
def inFragment (certificate : SSA (sliceLoweringLanguage sliceOne) profile → Nat →
    List ZSTComponent) (route : Route) (bytes : ByteArray) : Option Bool :=
  (ssaOf route bytes).bind fun (ssa, remaining) =>
    match Concrete.BIR.Build.build ssa with
    | .ok input => some (decide (Concrete.SSA.ZSTErasure.UnsupportedOnlyErased (language := language)
        (certificate ssa remaining) input))
    | .error _ => none

/-- The certificate the registered pass releases along: discovery from the work beside the
carrier, filtered by the component check. -/
def discovered (ssa : SSA (sliceLoweringLanguage sliceOne) profile) (remaining : Nat) :
    List ZSTComponent :=
  Concrete.SSA.ZSTErasure.discover language ssa
    (Concrete.SSA.ZSTErasure.candidates language ssa remaining).1

/-- The premise of `Driver.Slice1.release_supported` holds on the registered route: the
certificate discovered from the work `buildSSA` left covers every unsupported feature of the
carrier's own BIR. -/
theorem moveChain_inFragment : inFragment discovered .checked moveChain = some true := by
  unfold inFragment discovered; rw [ssaOf_eq_sparse]; decide +kernel

theorem consume_inFragment : inFragment discovered .checked consume = some true := by
  unfold inFragment discovered; rw [ssaOf_eq_sparse]; decide +kernel

/-- Without a certificate the zero-sized root's operations are not covered, so the premise fails:
it is not satisfied by every carrier. -/
theorem consume_uncovered : inFragment (fun _ _ => []) .checked consume = some false := by
  unfold inFragment; rw [ssaOf_eq_sparse]; decide +kernel

/-- The production profile with SSA work budget `work`. -/
private abbrev atBudget (work : Nat) : Profile := { profile with maxSSAWork := work }

/-- The registered Slice 1 route at `atBudget work` on `move-chain`: the work `buildSSA` hands
on, whether discovery from that work is refused by the checker's tick rule, whether the registered
SSA passes run, whether `buildBIR` succeeds, whether the backend scan finds nothing unsupported,
and whether `emit` succeeds; `none` when `buildSSA` refuses. -/
def budgetOutcome (work : Nat) : Option (Nat × Bool × Bool × Bool × Bool × Bool) :=
  (ssaOf .checked moveChain (atBudget work)).map fun (ssa, remaining) =>
    let exhausted := match (Concrete.SSA.ZSTErasure.proposal language ssa).run remaining with
      | .error failure => decide (failure.rule = ⟨``Validation.Checker.tick, 1⟩)
      | .ok _ => false
    let bundle := registry (Driver.Slice1.passes (atBudget work))
    match bundle.ssaPasses.run (ssa, remaining) with
    | .error _ => (remaining, exhausted, false, false, false, false)
    | .ok output =>
      match bundle.buildBIR.run output with
      | .error _ => (remaining, exhausted, true, false, false, false)
      | .ok bir => (remaining, exhausted, true, true,
          (firstUnsupported (language := language) bir).isNone, (bundle.emit.run bir).toBool)

/-- **One budget on the registered route.** `buildSSA`'s renaming check spends 13363 units of
`move-chain` and discovery 725, and discovery runs from what the check left: at 14087 the route
builds the carrier with 724 units left, discovery is refused by its tick rule, the SSA passes keep
the carrier and the zero-sized root reaches the backend scan; at 14088 the bundle releases the
projection and emits. Below 13363 `buildSSA` itself refuses. Discovery running from a fresh
`profile.maxSSAWork` would release at 14087. -/
theorem moveChain_budget_threshold :
    budgetOutcome 13362 = none ∧
      budgetOutcome 14087 = some (724, true, true, true, false, false) ∧
      budgetOutcome 14088 = some (725, false, true, true, true, true) := by
  unfold budgetOutcome
  refine ⟨?_, ?_, ?_⟩ <;> (rw [ssaOf_eq_sparse _ _ _]; decide +kernel)

/-- Whether the carrier's own BIR is covered by the certificate discovered from the work beside
it, at both outcomes of the pass (`ReleaseCovers`, the premise of
`Driver.Slice1.release_complete_of_covers`); `none` when the carrier does not build. -/
def coveredAt (route : Route) (bytes : ByteArray) (p : Profile := profile) : Option Bool :=
  (ssaOf route bytes p).bind fun (ssa, remaining) =>
    match Concrete.BIR.Build.build ssa with
    | .ok input => some (decide (Concrete.SSA.ZSTErasure.ReleaseCovers language ssa input remaining))
    | .error _ => none

/-- The discovered certificate covers `consume` and `move-chain` on the registered route. -/
theorem consume_covered : coveredAt .checked consume = some true := by
  unfold coveredAt; rw [ssaOf_eq_sparse]; decide +kernel

theorem moveChain_covered : coveredAt .checked moveChain = some true := by
  unfold coveredAt; rw [ssaOf_eq_sparse]; decide +kernel

/-- At work 14087 discovery is refused by its tick rule (`moveChain_budget_threshold`), the pass
declines with the zero-sized root still unsupported, so coverage fails; at 14088 it holds. -/
theorem moveChain_covered_threshold :
    coveredAt .checked moveChain (atBudget 14087) = some false ∧
      coveredAt .checked moveChain (atBudget 14088) = some true := by
  unfold coveredAt
  refine ⟨?_, ?_⟩ <;> (rw [ssaOf_eq_sparse _ _ _]; decide +kernel)

/-- A program without zero-sized roots: its BIR has nothing unsupported, so it is covered at both
outcomes (`releaseCovers_of_supported`, `Driver.Slice1.release_complete_of_supported`). -/
theorem addition_supported :
    withoutPass .checked "fn main() -> u8 {\n  return 20 + 22;\n}\n".toUTF8 = some (true, true, true) ∧
      coveredAt .checked "fn main() -> u8 {\n  return 20 + 22;\n}\n".toUTF8 = some true := by
  unfold withoutPass coveredAt
  refine ⟨?_, ?_⟩ <;> (rw [ssaOf_eq_sparse]; decide +kernel)

/-- A program without zero-sized roots: the pass declines, and the adapter keeps the input. -/
theorem addition_declined :
    afterPass .checked "fn main() -> u8 {\n  return 20 + 22;\n}\n".toUTF8 = some none := by
  unfold afterPass; rw [ssaOf_eq_sparse]; decide +kernel

/-- A carrier whose token escapes through the return: discovery proposes nothing it can
certify, so the pass declines. -/
theorem escape_declined :
    (ssaOf .checked moveChain).map (fun (ssa, remaining) =>
      (Concrete.SSA.ZSTErasure.pass language (escapeReturn 0 ⟨0⟩ ssa) remaining).1.isNone) =
      some true := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- The account of `move-chain` eliminates the five located component instructions with the
zero-sized reason and maps the addition from index 6 to index 0. -/
theorem moveChain_account :
    (ssaOf .checked moveChain).map (fun (ssa, remaining) =>
      (Concrete.SSA.ZSTErasure.pass language ssa remaining).1.map fun (_, account) =>
        (List.map (fun (entry : Occurrence × EliminationReason) => entry.1.slot) account.eliminated,
          account.mapped.filterMap fun (out, srcs) =>
            match out.slot with
            | .instruction _ => some (out.slot, srcs.map (·.slot))
            | _ => none)) =
      some (some ([.instruction 0, .instruction 1, .instruction 2, .instruction 4, .instruction 5],
        [(.instruction 0, [.instruction 6])])) := by
  rw [ssaOf_eq_sparse]; decide +kernel

/-- For the carrier of the registered route modified by `mutate`, and the work beside it, what the
release checks `release` no longer runs would say of a release: whether the input passes
`SSA.checkHandoff`, whether the output does, and whether `checkAccountsForLang` accepts the
returned account; `none` inside when the pass declines. -/
def releasedChecks (route : Route) (bytes : ByteArray)
    (mutate : SSA (sliceLoweringLanguage sliceOne) profile →
      SSA (sliceLoweringLanguage sliceOne) profile) :
    Option (Option (Bool × Bool × Bool)) :=
  (ssaOf route bytes).map fun (ssa, remaining) =>
    let input := mutate ssa
    (Concrete.SSA.ZSTErasure.pass language input remaining).1.map fun (output, witness) =>
      (Concrete.SSA.checkHandoff (language := language) input,
        Concrete.SSA.checkHandoff (language := language) output,
        checkAccountsForLang (language := language) (point := .ssa) input output witness)

/-- `release` no longer runs `SSA.checkHandoff` or `checkAccountsForLang`; on the release of each
registered-route fixture that releases both accept, as `ZSTErasure/WF.erase_wf` and
`ZSTErasure/Account.account_accountsFor` prove for every well-formed input. -/
theorem released_checks_agree :
    releasedChecks .checked consume id = some (some (true, true, true)) ∧
      releasedChecks .checked moveChain id = some (some (true, true, true)) ∧
      releasedChecks .unchecked moveChain id = some (some (true, true, true)) ∧
      releasedChecks .checked twoStructs id = some (some (true, true, true)) ∧
      releasedChecks .unchecked liveAtOverflow id = some (some (true, true, true)) := by
  unfold releasedChecks
  refine ⟨?_, ?_, ?_, ?_, ?_⟩ <;> (rw [ssaOf_eq_sparse]; decide +kernel)

/-- The carrier with its entry renamed to a function it does not define, so not well formed. -/
def absentEntry (ssa : SSA (sliceLoweringLanguage sliceOne) profile) :
    SSA (sliceLoweringLanguage sliceOne) profile :=
  { ssa with entry := { ssa.entry with name := ⟨"absent"⟩ } }

/-- **The output-formation guard is caught on the pass path.** With its entry renamed, `move-chain`
is ill formed but its certificate still checks, so the pass releases an ill-formed projection
whose account still checks. Restoring the former output-formation guard (`SSA.checkHandoff` on
the output) in `release` makes the pass decline here, so this control fails; restoring the
former account guard (`checkAccountsForLang`) alone leaves it passing. -/
theorem absentEntry_released_illFormed :
    releasedChecks .checked moveChain absentEntry = some (some (false, false, true)) := by
  unfold releasedChecks absentEntry; rw [ssaOf_eq_sparse]; decide +kernel

/-- The carrier with an empty copy of every block, under the same id and ending in `ret`, put
before the blocks of its function. The copies add no occurrence, so the account's keys stay
unique, but each block id now repeats, so the carrier is ill formed, and the component's actions
are looked up in the empty copies. -/
def duplicateBlocks (ssa : SSA (sliceLoweringLanguage sliceOne) profile) :
    SSA (sliceLoweringLanguage sliceOne) profile :=
  let copied (entry : ConcreteSpec.Core.FnId × LocalTypes language.operands.Ty × SSAGraph (sliceLoweringLanguage sliceOne)) :=
    (entry.1, entry.2.1, { entry.2.2 with
      blocks := entry.2.2.blocks.map (fun block =>
        { block with body := [], boundaryOrigins := [], ending := .ret none }) ++ entry.2.2.blocks })
  { ssa with functions := List.map copied ssa.functions }

/-- **The account guard is caught on the pass path.** With every block id of `move-chain`
repeated, the certificate still checks and the pass releases, but `checkAccountsForLang` rejects
the returned account (the eliminations are not justified against the empty copies the lookups
find first). Restoring the former account guard in `release` makes the pass decline here, so this
control fails. The output is ill formed too, so restoring the output-formation guard alone also
fails it: `ZSTErasure/Release.release_accounted_of_formed` proves that the account guard rejects
a release only when its output is ill formed, so no release fails the account guard alone. -/
theorem duplicateBlocks_released_unaccounted :
    releasedChecks .checked moveChain duplicateBlocks = some (some (false, false, false)) := by
  unfold releasedChecks duplicateBlocks; rw [ssaOf_eq_sparse]; decide +kernel

/-! ### The SSA endpoints of one run

`Driver.Slice1.SSAPassExact` relates the carrier `buildSSA` hands off to what the registered SSA
passes hand on from it. Its evidence is the data `Driver.Slice1.SSAPassPayload`, whose fields are
checked against the run's fields (`SSAPassPayload.Names`). The payload controls take the run from
the bytes through the driver (`Driver.carriers`, evaluated by the kernel) and each payload from
the producer (`ssaPassPayload`). The run's endpoints come from `SSAPassPayload.exact_of_names` at
the Slice 1 bundle's run (`moveChain_payload_exact`, `moveChain_field_refused`), and from
`Driver.carriers_ssa` at the other bundle's run (`otherBundle_notExact`), where
`exact_of_names` is not stated. -/

/-- The endpoints of one run of `bytes` on the checked registered route are related. -/
private theorem ssaPassExact_of_found {bytes : ByteArray}
    {built : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (found : ssaOf .checked bytes = some built) :
    ∃ passed, (registry passes).ssaPasses.run built = .ok passed ∧
      Driver.Slice1.SSAPassExact profile built passed := by
  obtain ⟨memory, ran⟩ := ssaOf_built found
  obtain ⟨ssa, remaining⟩ := built
  exact ⟨_, Driver.Slice1.ssaPasses_run profile ssa remaining,
    Driver.Slice1.ssaPasses_exact profile ran (Driver.Slice1.ssaPasses_run profile ssa remaining)⟩

/-- The endpoints of one run of `consume` on the registered route are related. -/
theorem consume_ssaPassExact :
    ∃ built, ssaOf .checked consume = some built ∧
      ∃ passed, (registry passes).ssaPasses.run built = .ok passed ∧
        Driver.Slice1.SSAPassExact profile built passed := by
  obtain ⟨built, found⟩ := Option.isSome_iff_exists.mp (show (ssaOf .checked consume).isSome by
    rw [ssaOf_eq_sparse]; decide +kernel)
  exact ⟨built, found, ssaPassExact_of_found found⟩

/-- The Slice 0 answer program (`tests/slice0/answer.con`), which has no declaration, so the
Slice 0 decoder accepts it. -/
def answer : ByteArray := "fn main() -> u8 { return 20 + 22; }".toUTF8

/-- **The Slice 1 route runs the Slice 0 answer program**, and its SSA endpoints are related.
One source therefore has both a Slice 0 and a Slice 1 run (`docs/compiler/STAGE_INTERFACES.md`,
"Obligations for 7d.4"). -/
theorem answer_ssaPassExact :
    ∃ built, ssaOf .checked answer = some built ∧
      ∃ passed, (registry passes).ssaPasses.run built = .ok passed ∧
        Driver.Slice1.SSAPassExact profile built passed := by
  obtain ⟨built, found⟩ := Option.isSome_iff_exists.mp (show (ssaOf .checked answer).isSome by
    rw [ssaOf_eq_sparse]; decide +kernel)
  exact ⟨built, found, ssaPassExact_of_found found⟩

/-- The producer issues a payload for every run whose carriers all have digests. -/
private theorem issued_of_defined {G : Type}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    (defined : ∀ ssa, (ssaDigest ssa).isSome)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    ∃ p, Driver.Slice1.ssaPassPayload ssaDigest built passed = some p := by
  obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp (defined built.1)
  obtain ⟨q, hq⟩ := Option.isSome_iff_exists.mp (defined passed.1)
  exact ⟨_, by unfold Driver.Slice1.ssaPassPayload Driver.Slice1.runFields; rw [hb, hq]; rfl⟩

/-- The driver run of `move-chain` on `route` succeeds. -/
private theorem moveChain_ran (route : Route) :
    ∃ c, Driver.carriers passes route (mkSource moveChain) = .ok c := by
  obtain ⟨c, ran, -⟩ := Driver.KernelEval.carriers_of_test (test := fun _ => true)
    (passes := passes) (route := route) (input := mkSource moveChain)
    (by cases route <;> decide +kernel)
  exact ⟨c, ran⟩

/-- **The producer's payload names the run's endpoints, which `SSAPassExact` relates.** On both
routes, the driver run of `move-chain` succeeds with carriers `c`. For every carrier digest
defined on all carriers, its endpoints `built` and `passed` (`SSAPassPayload.exact_of_names`,
read from `c`) have a producer payload `p`, `p` names them, and they are related by
`SSAPassExact`. `buildBIR` hands off the run's stored BIR carrier `c.bir` from `passed`, and the
emitter's output from what the BIR passes hand on from `c.bir` is the run's `c.output`. -/
theorem moveChain_payload_exact {G : Type}
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) (route : Route) :
    ∃ c, Driver.carriers passes route (mkSource moveChain) = .ok c ∧
      ∃ memory built passed p, (registry passes).memoryPasses.run c.memory = .ok memory ∧
        (registry passes).buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
        (registry passes).ssaPasses.run built = .ok passed ∧
        (registry passes).buildBIR.run passed = .ok c.bir ∧
        (∃ bir', (registry passes).birPasses.run c.bir = .ok bir' ∧
          (registry passes).emit.run bir' = .ok c.output) ∧
        Driver.Slice1.ssaPassPayload ssaDigest built passed = some p ∧
        p.Names ssaDigest built passed ∧ Driver.Slice1.SSAPassExact profile built passed := by
  obtain ⟨c, ran⟩ := moveChain_ran route
  obtain ⟨memory, built, passed, memoryRan, ssaBuilt, carrier, passedRan, birBuilt, emitted,
    exact⟩ := Driver.Slice1.SSAPassPayload.exact_of_names (ssaDigest := ssaDigest) ran
  obtain ⟨p, issued⟩ := issued_of_defined defined built passed
  have names := Driver.Slice1.ssaPassPayload_names issued
  exact ⟨c, ran, memory, built, passed, p, memoryRan, ssaBuilt, carrier, passedRan, birBuilt,
    emitted, issued, names, exact p names⟩

/-- **Each field of the payload is checked, by one conjunct.** At the checked driver run of
`move-chain`, for every carrier digest defined on all carriers, let `p` be the producer's payload
for the run's endpoints `built` and `passed`. `buildBIR` hands off the stored `c.bir` from `passed`,
and the BIR passes and emitter reach `c.output` from it. The producer's payload changed in one field, to any other carrier digest
or to a work one more than the run's, fails exactly the conjunct of
`SSAPassPayload.Names_iff` for that field, and the other three hold, so `Names` refuses it. -/
theorem moveChain_field_refused {G : Type}
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) :
    ∃ c, Driver.carriers passes .checked (mkSource moveChain) = .ok c ∧
      ∃ memory built passed p, (registry passes).memoryPasses.run c.memory = .ok memory ∧
        (registry passes).buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
        (registry passes).ssaPasses.run built = .ok passed ∧
        (registry passes).buildBIR.run passed = .ok c.bir ∧
        (∃ bir', (registry passes).birPasses.run c.bir = .ok bir' ∧
          (registry passes).emit.run bir' = .ok c.output) ∧
        Driver.Slice1.ssaPassPayload ssaDigest built passed = some p ∧
        (∀ b, b ≠ p.built → let q := { p with built := b };
          ssaDigest built.1 ≠ some q.built ∧ q.given = built.2 ∧
            ssaDigest passed.1 = some q.passed ∧ q.left = passed.2 ∧
            ¬ q.Names ssaDigest built passed) ∧
        (let q := { p with given := p.given + 1 };
          ssaDigest built.1 = some q.built ∧ q.given ≠ built.2 ∧
            ssaDigest passed.1 = some q.passed ∧ q.left = passed.2 ∧
            ¬ q.Names ssaDigest built passed) ∧
        (∀ b, b ≠ p.passed → let q := { p with passed := b };
          ssaDigest built.1 = some q.built ∧ q.given = built.2 ∧
            ssaDigest passed.1 ≠ some q.passed ∧ q.left = passed.2 ∧
            ¬ q.Names ssaDigest built passed) ∧
        (let q := { p with left := p.left + 1 };
          ssaDigest built.1 = some q.built ∧ q.given = built.2 ∧
            ssaDigest passed.1 = some q.passed ∧ q.left ≠ passed.2 ∧
            ¬ q.Names ssaDigest built passed) := by
  obtain ⟨c, ran⟩ := moveChain_ran .checked
  obtain ⟨memory, built, passed, memoryRan, ssaBuilt, carrier, passedRan, birBuilt, emitted, -⟩ :=
    Driver.Slice1.SSAPassPayload.exact_of_names (ssaDigest := ssaDigest) ran
  obtain ⟨p, issued⟩ := issued_of_defined defined built passed
  obtain ⟨hb, hg, hq, hl⟩ := Driver.Slice1.SSAPassPayload.Names_iff.mp
    (Driver.Slice1.ssaPassPayload_names issued)
  refine ⟨c, ran, memory, built, passed, p, memoryRan, ssaBuilt, carrier, passedRan, birBuilt,
    emitted, issued, fun b ne => ?_, ?_, fun b ne => ?_, ?_⟩
  · refine ⟨fun same => ne (Option.some.inj (same.symm.trans hb)), hg, hq, hl, fun names => ?_⟩
    exact ne (Option.some.inj ((Driver.Slice1.SSAPassPayload.Names_iff.mp names).1.symm.trans hb))
  · refine ⟨hb, fun same => ?_, hq, hl, fun names => ?_⟩
    · dsimp only at same; omega
    · have := (Driver.Slice1.SSAPassPayload.Names_iff.mp names).2.1
      dsimp only at this; omega
  · refine ⟨hb, hg, fun same => ne (Option.some.inj (same.symm.trans hq)), hl, fun names => ?_⟩
    exact ne (Option.some.inj ((Driver.Slice1.SSAPassPayload.Names_iff.mp names).2.2.1.symm.trans hq))
  · refine ⟨hb, hg, hq, fun same => ?_, fun names => ?_⟩
    · dsimp only at same; omega
    · have := (Driver.Slice1.SSAPassPayload.Names_iff.mp names).2.2.2
      dsimp only at this; omega

/-! ### A bundle other than the Slice 1 bundle

`otherPasses` differs from `Driver.Slice1.passes` only in its SSA passes: it runs the erasure and
hands on the same carrier, but leaves no work. `SSAPassPayload.exact_of_names` is stated at the
Slice 1 bundle's run only, and its conclusion fails at this bundle's. -/

/-- The Slice 1 bundle with SSA passes that hand on the erasure's carrier and leave no work. -/
private def otherPasses : Passes sliceOne profile :=
  { passes with
    passesAt := fun
      | .ssa => [fun ssa remaining => ((Concrete.SSA.ZSTErasure.pass language ssa remaining).1, 0)]
      | .mir => []
      | .memory => []
      | .bir => [] }

/-- What the other bundle's SSA passes hand on. -/
private theorem otherPasses_run (ssa : SSA (sliceLoweringLanguage sliceOne) profile)
    (remaining : Nat) :
    (registry otherPasses).ssaPasses.run (ssa, remaining) =
      .ok (((Concrete.SSA.ZSTErasure.pass language ssa remaining).1.elim ssa Prod.fst), 0) := by
  have registered : (registry otherPasses).ssaPasses =
      foldMeteredPasses (language := language)
        [fun ssa remaining => ((Concrete.SSA.ZSTErasure.pass language ssa remaining).1, 0)] := rfl
  rw [registered]
  refine (foldMeteredPasses_cons_run (language := language) _ [] (ssa, remaining)).trans ?_
  dsimp only
  rcases Concrete.SSA.ZSTErasure.pass language ssa remaining with ⟨_ | ⟨_, _⟩, _⟩ <;> rfl

/-- Whether the erasure leaves work on the SSA carrier the other bundle's run builds from the
run's Memory carrier. -/
private def otherLeavesWork (c : Driver.Carriers sliceOne profile) : Bool :=
  match (registry otherPasses).memoryPasses.run c.memory with
  | .ok memory =>
    match (registry otherPasses).buildSSA.run memory with
    | .ok built => (Concrete.SSA.ZSTErasure.pass language built.1 built.2).2 != 0
    | .error _ => false
  | .error _ => false

/-- **The conclusion fails at another bundle's run.** The driver run of `move-chain` on the
checked route under `otherPasses` succeeds with carriers `c`. Its endpoints `built` and `other`,
read from `c` by `Driver.carriers_ssa`, have a producer payload `p` for every carrier digest
defined on all carriers, and `p` names them, while `SSAPassExact` does not relate them: the
erasure leaves work there and the other bundle reports none. `buildBIR` hands off `c.bir` from
`other`, and the BIR passes and emitter reach `c.output` from it. So
`SSAPassPayload.exact_of_names` does not hold with `otherPasses` in place of the Slice 1
bundle. -/
theorem otherBundle_notExact {G : Type}
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) :
    ∃ c, Driver.carriers otherPasses .checked (mkSource moveChain) = .ok c ∧
      ∃ memory built other p, (registry otherPasses).memoryPasses.run c.memory = .ok memory ∧
        (registry otherPasses).buildSSA.run memory = .ok built ∧ built.1 = c.ssa ∧
        (registry otherPasses).ssaPasses.run built = .ok other ∧
        (registry otherPasses).buildBIR.run other = .ok c.bir ∧
        (∃ bir', (registry otherPasses).birPasses.run c.bir = .ok bir' ∧
          (registry otherPasses).emit.run bir' = .ok c.output) ∧
        Driver.Slice1.ssaPassPayload ssaDigest built other = some p ∧
        p.Names ssaDigest built other ∧ ¬ Driver.Slice1.SSAPassExact profile built other := by
  obtain ⟨c, ran, leaves⟩ := Driver.KernelEval.carriers_of_test (test := otherLeavesWork)
    (passes := otherPasses) (route := .checked) (input := mkSource moveChain) (by decide +kernel)
  obtain ⟨memory, built, other, bir', memoryRan, ssaBuilt, carrier, otherRan, birBuilt, birPassed,
    emitted⟩ := Driver.carriers_ssa otherPasses .checked (mkSource moveChain) ran
  obtain ⟨p, issued⟩ := issued_of_defined defined built other
  refine ⟨c, ran, memory, built, other, p, memoryRan, ssaBuilt, carrier, otherRan, birBuilt,
    ⟨bir', birPassed, emitted⟩, issued,
    Driver.Slice1.ssaPassPayload_names issued, fun exact => ?_⟩
  unfold otherLeavesWork at leaves
  rw [memoryRan] at leaves
  dsimp only at leaves
  rw [ssaBuilt] at leaves
  obtain ⟨ssa, remaining⟩ := built
  have work : (Concrete.SSA.ZSTErasure.pass language ssa remaining).2 ≠ 0 := by
    simpa using leaves
  have otherEq := otherRan.symm.trans (otherPasses_run ssa remaining)
  cases otherEq
  have := (Driver.Slice1.SSAPassExact.run_eq exact).symm.trans
    (Driver.Slice1.ssaPasses_run profile ssa remaining)
  exact work (congrArg Prod.snd (Except.ok.inj this)).symm

/-- **A proposition does not name its run.** `Certificate.Replays` accepts a graph node's
kernel-checked digest `d` when `Certificate.Checked` holds of `d` and the proposition, and
propositions that hold are equal (`propext`): a digest checked against the proposition
`SSAPassExact` of one run's endpoints is checked against that of any other run's, by every reader
`Certificate.Codec.evidence`. So `Replays` accepts the same node for both. The SSA-pass evidence
is therefore the data `Driver.Slice1.SSAPassPayload`, whose fields are checked against the run's
(`Driver.Slice1.SSAPassPayload.Names`). -/
theorem propReplays_accepts_otherRun (codec : Certificate.Codec)
    (d : Certificate.Digest .evidence)
    {built passed built' passed' : SSA (sliceLoweringLanguage sliceOne) profile × Nat}
    (exact : Driver.Slice1.SSAPassExact profile built passed)
    (exact' : Driver.Slice1.SSAPassExact profile built' passed')
    (accepted : Certificate.Checked codec d (Driver.Slice1.SSAPassExact profile built passed)) :
    Certificate.Checked codec d (Driver.Slice1.SSAPassExact profile built' passed') := by
  have same : Driver.Slice1.SSAPassExact profile built' passed' =
      Driver.Slice1.SSAPassExact profile built passed :=
    propext ⟨fun _ => exact, fun _ => exact'⟩
  rw [same]
  exact accepted

end ConcreteChecks.StageInterfaces.ZSTErasureControls
