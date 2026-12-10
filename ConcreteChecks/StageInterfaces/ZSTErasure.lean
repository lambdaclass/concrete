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
passes hand on from it. The receipt's evidence for it is the data `Driver.Slice1.SSAPassPayload`,
recorded in the receipt's payload list and bound to the graph node by its digest
(`Driver.Slice1.PayloadRecorded`, `Driver.Slice1.RecordedReplays`). The controls take both
endpoints from the registered route and derive every run equation they use. -/

/-- The endpoints of one run of `consume` on the registered route are related. -/
theorem consume_ssaPassExact :
    ∃ built, ssaOf .checked consume = some built ∧
      ∃ passed, (registry passes).ssaPasses.run built = .ok passed ∧
        Driver.Slice1.SSAPassExact profile built passed := by
  obtain ⟨built, found⟩ := Option.isSome_iff_exists.mp (show (ssaOf .checked consume).isSome by
    rw [ssaOf_eq_sparse]; decide +kernel)
  obtain ⟨memory, ran⟩ := ssaOf_built found
  obtain ⟨ssa, remaining⟩ := built
  exact ⟨_, found, _, Driver.Slice1.ssaPasses_run profile ssa remaining,
    Driver.Slice1.ssaPasses_exact profile ran (Driver.Slice1.ssaPasses_run profile ssa remaining)⟩

/-- The checked and unchecked runs of `move-chain` leave different work beside the carrier
`buildSSA` hands off, so their endpoints differ. -/
private theorem moveChain_routes_work :
    ((ssaOf .checked moveChain).map fun built => built.2) ≠
      ((ssaOf .unchecked moveChain).map fun built => built.2) := by
  rw [ssaOf_eq_sparse, ssaOf_eq_sparse]; decide +kernel

/-- The run of `move-chain` on `route` exists: its bytes reach `buildSSA`, and the registered
SSA passes accept what it hands off. -/
private theorem moveChain_run (route : Route) :
    ∃ built, ssaOf route moveChain = some built ∧
      (∃ memory, (registry passes).buildSSA.run memory = .ok built) ∧
      ∃ passed, (registry passes).ssaPasses.run built = .ok passed := by
  obtain ⟨built, found⟩ := Option.isSome_iff_exists.mp (show (ssaOf route moveChain).isSome by
    cases route <;> (rw [ssaOf_eq_sparse]; decide +kernel))
  obtain ⟨ssa, remaining⟩ := built
  exact ⟨_, found, ssaOf_built found, _, Driver.Slice1.ssaPasses_run profile ssa remaining⟩

/-- The round-42 form of the receipt clause: a payload is accepted for the node digest `d` when a
reader `read` accepts it for `d` and it replays at the run. -/
private def ReaderReplays {G D : Type} [DecidableEq G]
    (read : D → Driver.Slice1.SSAPassPayload G → Prop)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (d : D) (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  ∃ p, read d p ∧ p.replay ssaDigest built = true

/-- The round-43 form of the receipt clause, without the receipt: a payload whose digest is `d`
replays at the run, wherever the payload comes from. -/
private def UnscopedReplays {G D : Type} [DecidableEq G]
    (hash : Driver.Slice1.SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (d : D) (built : SSA (sliceLoweringLanguage sliceOne) profile × Nat) : Prop :=
  ∃ p, hash p = some d ∧ p.replay ssaDigest built = true

/-- The producer issues a payload for every run whose carriers all have digests. -/
private theorem issued_of_defined {G : Type}
    {ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G}
    (defined : ∀ ssa, (ssaDigest ssa).isSome)
    (built passed : SSA (sliceLoweringLanguage sliceOne) profile × Nat) :
    ∃ p, Driver.Slice1.ssaPassPayload ssaDigest built passed = some p := by
  obtain ⟨b, hb⟩ := Option.isSome_iff_exists.mp (defined built.1)
  obtain ⟨q, hq⟩ := Option.isSome_iff_exists.mp (defined passed.1)
  exact ⟨_, by unfold Driver.Slice1.ssaPassPayload; rw [hb, hq]⟩

/-- **The producer's payload, recorded, is accepted at its run.** At the unchecked run of
`move-chain`, for every payload digest and every carrier digest defined on all carriers, the
payload `p` the producer issues replays, and for every `d` with `hash p = some d`, the node digest
`d` replays from the payload list `[p]`. -/
theorem ssaPassPayload_accepted {G D : Type} [DecidableEq G]
    (hash : Driver.Slice1.SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) :
    ∃ built passed p, ssaOf .unchecked moveChain = some built ∧
      (registry passes).ssaPasses.run built = .ok passed ∧
      Driver.Slice1.ssaPassPayload ssaDigest built passed = some p ∧
      ∀ d, hash p = some d → Driver.Slice1.RecordedReplays hash ssaDigest [p] d built := by
  obtain ⟨built, found, -, passed, ran⟩ := moveChain_run .unchecked
  obtain ⟨p, issued⟩ := issued_of_defined defined built passed
  exact ⟨built, passed, p, found, ran, issued, fun d hashed =>
    ⟨p, ⟨List.mem_singleton_self p, hashed⟩, Driver.Slice1.ssaPassPayload_replays ran issued⟩⟩

/-- **An empty payload list is refused.** At the unchecked run of `move-chain`, for every payload
digest and every carrier digest defined on all carriers, the producer's payload `p` replays, so for
every `d` with `hash p = some d` the clause without the receipt (`UnscopedReplays`) accepts `d`.
The receipt-scoped clause (`Driver.Slice1.RecordedReplays`) refuses `d` from the empty payload
list, because no payload is a member of it. -/
theorem emptyPayloads_refused {G D : Type} [DecidableEq G]
    (hash : Driver.Slice1.SSAPassPayload G → Option D)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) :
    ∃ built passed p, ssaOf .unchecked moveChain = some built ∧
      (registry passes).ssaPasses.run built = .ok passed ∧
      Driver.Slice1.ssaPassPayload ssaDigest built passed = some p ∧
      ∀ d, hash p = some d →
        UnscopedReplays hash ssaDigest d built ∧
        ¬ Driver.Slice1.RecordedReplays hash ssaDigest [] d built := by
  obtain ⟨built, found, -, passed, ran⟩ := moveChain_run .unchecked
  obtain ⟨p, issued⟩ := issued_of_defined defined built passed
  exact ⟨built, passed, p, found, ran, issued, fun d hashed =>
    ⟨⟨p, hashed, Driver.Slice1.ssaPassPayload_replays ran issued⟩,
      fun ⟨_, ⟨member, _⟩, _⟩ => List.not_mem_nil member⟩⟩

/-- **A reader that ignores the digest is refused.** With the reader that returns `True`, the
round-42 clause (`ReaderReplays`) accepts every digest `d` at both the checked and the unchecked
run of `move-chain`, in the same project and at the same profile. The receipt-scoped clause
(`Driver.Slice1.RecordedReplays`) requires a recorded payload whose digest is `d`. When the payload
digest binds (`Driver.Slice1.Binding`), it accepts no digest at both runs, from any two payload
lists, because the payload a digest names records the work beside its run's `buildSSA` output,
and that work differs between the runs. -/
theorem trueReader_refused {G D : Type} [DecidableEq G]
    (hash : Driver.Slice1.SSAPassPayload G → Option D) (binding : Driver.Slice1.Binding hash)
    (ssaDigest : SSA (sliceLoweringLanguage sliceOne) profile → Option G)
    (defined : ∀ ssa, (ssaDigest ssa).isSome) (d : D) :
    ∃ checked unchecked, ssaOf .checked moveChain = some checked ∧
      ssaOf .unchecked moveChain = some unchecked ∧
      ReaderReplays (fun _ _ => True) ssaDigest d checked ∧
      ReaderReplays (fun _ _ => True) ssaDigest d unchecked ∧
      ∀ payloads payloads', ¬ (Driver.Slice1.RecordedReplays hash ssaDigest payloads d checked ∧
        Driver.Slice1.RecordedReplays hash ssaDigest payloads' d unchecked) := by
  obtain ⟨checked, found, ⟨memory, built⟩, passed, ran⟩ := moveChain_run .checked
  obtain ⟨unchecked, found', ⟨memory', built'⟩, passed', ran'⟩ := moveChain_run .unchecked
  obtain ⟨p, issued⟩ := issued_of_defined defined checked passed
  obtain ⟨p', issued'⟩ := issued_of_defined defined unchecked passed'
  refine ⟨checked, unchecked, found, found', ⟨p, trivial, Driver.Slice1.ssaPassPayload_replays ran issued⟩,
    ⟨p', trivial, Driver.Slice1.ssaPassPayload_replays ran' issued'⟩,
    fun payloads payloads' ⟨accepted, accepted'⟩ => ?_⟩
  obtain ⟨q, _, ⟨-, hashed⟩, -, -, ⟨-, given, -⟩⟩ := accepted.sound built
  obtain ⟨q', _, ⟨-, hashed'⟩, -, -, ⟨-, given', -⟩⟩ := accepted'.sound built'
  have same := binding _ _ _ hashed hashed'
  apply moveChain_routes_work
  rw [found, found']
  exact congrArg some (given.symm.trans ((congrArg (·.given) same).trans given'))

/-- **A proposition does not name its run.** `Certificate.Replays` accepts a graph node's
kernel-checked digest `d` when `Certificate.Checked` holds of `d` and the proposition, and
propositions that hold are equal (`propext`): a digest checked against the proposition
`SSAPassExact` of one run's endpoints is checked against that of any other run's, by every reader
`Certificate.Codec.evidence`. So `Replays` accepts the same node for both, and the receipt binds
its SSA-pass node to the data `Driver.Slice1.SSAPassPayload` recorded in the receipt instead
(`trueReader_refused`). -/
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
