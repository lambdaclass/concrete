import Concrete.SSA.ZSTErasure.Discovery

/-!
# Zero-sized representation erasure: discovery, projection and the pass

Discovery proposes the zero-sized components of an SSA carrier (`ZSTComponent`). The formation
checker `checkZST` (`Interfaces/Formation`) decides their validity, so nothing here is trusted:
a wrong proposal is refused by the checker. `ZSTErasure/Discovery` computes the proposal in the
SSA checker's budgeted monad, charged against the work `buildSSA` left (`candidates`): each seed's
component is closed under whole-root move links, and its claimed block typestates are
propagated from the entry block along successor edges. An exhausted budget proposes nothing.

`release` projects along the proposal and releases the projection with its account only when the
certificate checks (`checkZST`). The output's formation and the account are proved, not
re-checked: `ZSTErasure/Release.release_sound` derives them from the certificate's validity and
the input's formation. `pass` runs discovery from the work handed to it and then `release`;
`Driver/Slice1.passes` registers it.

## Proved: execution refinement (brief-v2 step 8, obligation 1)

`ZSTErasure/Simulation.refines`:
   `theorem refines {input : SSA lang profile} {certificate}
      (formed : SSA.WF (language := language) input)
      (valid : ZSTValid language input certificate) :
      BehaviorRefinement (SSA.Execution (language := language)) (SSA.Execution (language := language))
        (SSA.Execution (language := language)).result (SSA.Execution (language := language)).result
        input (erase certificate input)`
   by two-way finite stuttering. The skipped-step measure is the number of instructions
   left in the current source block (`cursorRank`). Erased-root state (`live`, `initialized`, `zeroValues`, ownership
   of the root) is projected away, the frame metadata of the erased roots is recomputed, and
   kept PCs are mapped across the removed operations. It covers traps inside instructions
   and at terminators in every typestate, and the normal return's `canEnd` check against the
   discharged typestate. `ZSTErasure/Projection` proves the PC mapping and recovers the
   typestate at a fetch from the producer's certificate.
   `ZSTErasure/Initial.erase_initial_renaming` relates the real entry states,
   `ZSTErasure/ProjectedFrame.reach_retained_cursor` supplies the ranked silent prefix,
   and `ZSTErasure/Metadata.source_return_of_safe` derives the top-level return read
   and lifetime authorization from safety. `ZSTErasure/Retained.RegisterRenaming`
   relates active and suspended frames. It transports decoded literal and register
   reads, evaluation and store installation, retained cursor advancement, and
   the call and return checkpoints before parameter placement.
   `ZSTErasure/AddressProjection.RegisterRenaming.prepareAndResolve` transports the
   actual preparation and physical resolution of retained addresses.
   `ZSTErasure/AddressProjection.retained_operation_addresses` derives its
   `kept` premise for a fetched retained operation from register formation
   and the certificate's retention test. `RegisterRenaming.opOutcome`
   uses it after read transport establishes that the frame is unchanged.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedOpStep` proves
   the two-way actual step for a retained operation with a register or place
   destination, from decoded operands through the resulting effects, including
   exhaustion. `RegisterRenaming.retainedOverflowStep` does the same for
   add-with-overflow, including its disjointness test (`DestRetained.disjoint`).
   `retained_destination` derives `DestRetained` for every destination of a
   retained fetch from formation and the certificate, and
   `RegisterRenaming.retainedStep` lifts a transport in both outcome modes to
   the actual step. `RegisterRenaming.retainedDestructureStep` transports
   register and materialized destructures through the aggregate read, the field
   checks and the placement of every binding, and
   `RegisterRenaming.retainedTransferStep` transports synthetic transfers.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedOpTrap` transports
   `RegView.opTrap` at the decoded retained instruction, including its origin.
   `ZSTErasure/ControlProjection.RegisterRenaming.controlFlowOutcome` relates
   jumps and branches through the complete register parameter batch.

   `ZSTErasure/Retained.RegisterRenaming.retainedCallEntry` transports the actual
   operand reads and saves the advanced caller with the decoded destination
   supplied by `retained_call_destination`.
   `ZSTErasure/ControlProjection.RegisterRenaming.retainedCallOutcome` transports
   the fetched call through the callee's entire entry parameter batch and rules
   out exhaustion there because the parameters are virtual.

   `ZSTErasure/Retained.RegisterRenaming.step_of_outcomes` lifts both outcome
   modes to the actual `RegView.Step`, setting only the exhaustion bit when
   placement exhausts.
   `ZSTErasure/AddressProjection.RegisterRenaming.readMaterialized` transports
   retained materialized reads by their declared place images, including field
   moves and whole-root ownership updates.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedLoadOutcome` lifts
   that read through the synthetic load's register placement and cursor advance.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedBeginStep` transports
   retained lifetime starts through allocation, advancement and exhaustion.
   `ZSTErasure/WriteProjection.RegisterRenaming.writeMaterialized` transports the
   retained materialized write and its storage postcondition by the declared place image.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedAssignStep` transports the
   fetched assignment through its read, write and cursor advance.
   `ZSTErasure/OperationProjection.RegisterRenaming.retainedEndStep` transports retained
   lifetime ends through discharge, release of backing storage and cursor advance.
   `ZSTErasure/WriteProjection.RegisterRenaming.materializedParam` transports one
   opening and write of a retained materialized parameter at any ceiling.
   `ZSTErasure/OperationProjection.RegisterRenaming.destWriteParams` transports
   `Memory.WriteParams` of any batch of retained register or materialized
   destinations (`DestRetained`) at any ceiling in both directions, and
   `RegisterRenaming.destParams` is its non-exhausting `Memory.ParamOutcome` mode.
   `RegisterRenaming.destParamsExhausted` proves the exhausting mode,
   `(∃ s', new.ParamOutcome dst values target s' true) ↔ (∃ s, old.ParamOutcome src values source s true)`,
   from the equal fresh layouts (`destFreshLayouts`), joint reservation test
   (`destSpaceFits`), `Memory.TransferCheckpoint` (`RegisterRenaming.transferCheckpoint`)
   and placements at `Memory.transferCeiling`. The checkpoint uses the relation's
   handle invariant `FrameRenaming.materialized`: every source handle names a
   declared retained root, on the active and every suspended frame.

   `ZSTErasure/WriteProjection.RegisterRenaming.writeRegister` transports
   `Memory.Writes`, including its `StoresValue` check, for virtual destinations.
   `RegisterRenaming.registerParam` transports singleton register placement
   and excludes exhaustion of a virtual destination.
   `ZSTErasure/ReturnProjection.RegisterRenaming.endLocals` transports
   `Memory.EndLocals`: a projected key ends with the same released storage
   (`RegisterRenaming.endMaterialized`, `RegisterRenaming.endRegister`) and an
   omitted key ends silently (`RegisterRenaming.endDropped`).
   `RegisterRenaming.returnOutcome` places the returned value at the saved
   `DestinationRenaming` of `CallerRenaming.returnCheckpoint`. Backward, the
   target release run is the transported source run by `Memory.EndLocals.unique`
   and `RegisterRenaming.zeroUnbacked`. `RegisterRenaming.retainedReturnStep`
   lifts it to the actual step in both outcome modes. Source safety and
   reachability supply the source return and the unbacked zero-sized locals.

   `ZSTErasure/Simulation.eraseSimulation` assembles the ranked stuttering
   simulation (`Memory.SSARenaming.ProgRel`) on `RegisterRenaming`. An erased
   fetch is a silent source step that lowers `cursorRank`
   (`RegisterRenaming.silentStep`). Every target step is paired at a retained
   cursor (`RegisterRenaming.alignedStep`, dispatching every instruction and
   terminator). A source result at a retained cursor is the target result
   (`RegisterRenaming.alignedHosted`: retained traps by `retainedHosted`,
   terminator traps and top-level returns by `endHosted`, whose `canEnd` check
   transports by `RegisterRenaming.canEndAll`). `RegisterRenaming.settle`
   gives finite result matching and target progress, related states have
   equal effects, and `ProgRel.refines` gives the infinite traces and
   target safety.

## Proved: formation and account of the projection (brief-v2 step 8, part of obligation 1)

`ZSTErasure/WF.erase_wf` and `ZSTErasure/Account.account_accountsFor`:
   `theorem erase_wf (formed : SSA.WF (language := language) ir)
      (valid : ZSTValid language ir certificate) :
      SSA.WF (language := language) (erase certificate ir)`
   `theorem account_accountsFor (formed : SSA.WF (language := language) ir)
      (valid : ZSTValid language ir certificate) :
      ∃ witness, account certificate ir = some witness ∧
        AccountsForLang (language := language) (point := .ssa) ir (erase certificate ir) witness`
So `release` no longer runs `Concrete.SSA.checkHandoff` on its output or `checkAccountsForLang`
on its account; it still runs `checkZST`, whose soundness (`checkZST_sound`) supplies `valid`.
`ZSTErasure/Release.release_sound` takes the input's formation as a premise and derives the
output's formation and the account from these theorems. `pass_postLang` and
`MeteredPass.ExactAccount` already assume a well-formed input. `Driver/Slice1.release_supported`
ranged over any carrier; it now takes the `buildSSA` run that produced the carrier and derives the
carrier's formation from it, so its statement narrows to carriers `buildSSA` hands off, which by
the shape of the sealed registered chain are the carriers the SSA passes receive. `account` is
`none` only on an input whose function names or some function's block ids repeat
(`account_isSome`); `release` keeps that case, which declines.
Controls (`ConcreteChecks/StageInterfaces/ZSTErasure`): `released_checks_agree` decides that both
dropped checks accept the release of each registered-route fixture that releases (`consume`,
`move-chain` on both routes, `two-structs`, the live-at-overflow program);
`absentEntry_released_illFormed` decides that an ill-formed input (`move-chain` with its entry
renamed) whose certificate checks is released ill formed with an account that checks, so the
formation premise of `release_sound` is needed, and restoring the output-formation guard alone,
not the account guard alone, makes that control fail. `duplicateBlocks_released_unaccounted`
decides that `move-chain` with every block id repeated is released with an account
`checkAccountsForLang` rejects, so restoring the account guard makes it fail. No control can fail
for the account guard alone: `ZSTErasure/Release.release_accounted_of_formed` proves that
`checkAccountsForLang` accepts every release whose output is well formed, from any input, because
the account uses formation only through unique function names and block ids
(`account_accountsFor_of_keys`) and the projection keeps both (`keys_unique_of_erase`).
The decomposition (32 lemmas) and its proofs were produced with automated provers
(Goedel-Prover-V3) and Claude helpers against commit 1a0dafd5e and kernel-checked. The modules
port the lemmas the two targets use, with shared helpers de-duplicated and premises the proofs
did not use removed; NEW-01, 02, 04, 05, 07, 08 and 09 are not used by them and are not ported.

## Proved: pass postcondition (brief-v2 step 8, obligation 2)

`ZSTErasure/Simulation.release_postLang` proves the postcondition of a projection released along
any certificate, and `pass_postLang` that of the pass at any budget:
   `theorem pass_postLang (released : (pass language input remaining).1 = some (output, witness))
      (formed : SSA.WF (language := language) input) :
      PassPostLang (language := language) (k := .ssa) input output witness`
from `release_sound` and `refines`. `pass_exactAccount` states `MeteredPass.ExactAccount`: at
every budget the pass leaves at most the work it was given, and the account returned with every
release from a well-formed input witnesses the postcondition. `pass_certified`
(`MeteredPass.Certified`, which asks only for some witnessing account) follows by
`MeteredPass.certified_of_exactAccount`.

## Proved: budget decline (brief-v2 step 8, part of obligation 3)

`ZSTErasure/Discovery.proposal` computes the proposal in `SSARenamingCheck.CheckM`, and
`candidates language ir remaining` runs it from the `remaining` work it is given. When it fails,
nothing is proposed, no work is left and `pass` declines (`pass_proposal_failed : pass language
input remaining = (none, 0)`); in particular when the work runs out, which the checker reports
with its tick rule (`pass_exhausted`).

## Proved: one SSA work budget (brief-v2 step 8, part of obligation 1)

The registered chain types the SSA point as `SSA lang profile × Nat` (design (a)):
`Registry.buildSSA` runs `ReferenceSSA.buildSSAWithWork`, which hands on, beside the carrier, the
work its renaming check left (`buildSSAWithWork_renaming : buildSSAWithWork memory = .ok (ssa,
remaining) → ∃ checked, checkProducerRenaming memory ssa = .ok (checked, remaining)`,
`buildSSAWithWork_within : remaining ≤ profile.maxSSAWork`); `Registry.ssaPasses` folds
`MeteredPass`es over the pair; `buildBIR` reads only the carrier. The carrier theorems
`buildSSA_renaming`, `_instruction`, `_static`, `_wf` and `_eq_candidate` keep their statements
(`buildSSA := Prod.fst <$> buildSSAWithWork`). `CheckM.run_le` makes the budget monotone.
`Driver/Slice1.ssaStage_one_budget`:
   `(built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
    (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left)) :
    (∃ checked, checkProducerRenaming memory ssa = .ok (checked, remaining)) ∧
      output = (release _ ssa (discover _ ssa (candidates _ ssa remaining).1)).elim ssa Prod.fst ∧
      left = (candidates _ ssa remaining).2 ∧ left ≤ remaining ∧ remaining ≤ profile.maxSSAWork`
So the renaming check and discovery draw on one budget and together spend
`profile.maxSSAWork - left ≤ profile.maxSSAWork` on a registered run (arithmetic on the last two
conjuncts). Projection, the account and the certificate check (`release`) are not yet metered
(obligation 1 below).

## Proved: release on the certificate's fragment (brief-v2 step 8, part of obligation 4)

`Interfaces/Formation.featureCandidates_filterBodies` and `BIR/Build.build_filterBodies` show that
filtering bodies and locals commutes with the BIR build and adds no unsupported backend feature.
`ZSTErasure/Features.UnsupportedOnlyErased certificate input` (decidable) states the fragment of
`certificate` on the input's BIR (a premise on the certificate, not a characterization of
generated programs; that is `ErasableFragment`, obligation 2): every feature the profile does not support lies at an instruction whose
operations all belong to components of `certificate` (`ErasedAt`).
`ZSTErasure/Features.release_supported`:
   `(released : release language ir certificate = some (output, witness))
    (formed : SSA.WF (language := language) ir)
    (built : Concrete.BIR.Build.build ir = .ok input)
    (fragment : UnsupportedOnlyErased certificate input) :
    ∃ bir, Concrete.BIR.Build.build output = .ok bir ∧ bir.WF ∧ firstUnsupported bir = none`
and `Driver/Slice1.release_supported` states it through the registered SSA passes and `buildBIR`
(`(registry (passes profile)).buildBIR.run (output, left) = .ok bir`), for the carrier `buildSSA`
hands off (`formed` follows from `buildSSA_wf`) and the certificate discovery proposes from the
work beside it. `ZSTErasure/Release.release_buildBIR` proves `BIR.WF` on release from a
well-formed input at the existing frame-slot boundary. The controls `moveChain_inFragment` and
`consume_inFragment` check the premise on the registered route; `consume_uncovered` checks that it
fails without a certificate.

## Checked, not proved: discovery metering

The SSA metering audit (`scripts/checks/compiler/ssa_metering.lean`) has `candidates` as a root
under the same strict term discipline as the specification roots, over a closed world: every
constant it reaches is a scanned definition, a reviewed primitive, a constructor, a type former
or a non-recursive case analysis, and anything else is reported, including `opaque` and `partial`
constants, `while` and `repeat` loops, natively implemented constants and toolchain definitions
not on the audit's reviewed lists. Every traversal, recursion and structural comparison it
reaches must be a reviewed metered operation, except the constructions listed in the audit's
header and tracked as ISS-0175, which are deliberately adversarial: the audit's threat model is
accidental unmetered work an honest writer could write, and a hole weakens the resource bound
without making a wrong theorem pass. Instance arguments are scanned like any other argument; a
metered equality pays only for a dictionary built from reviewed instances whose `EqualityWork` it
charges. A budgeted action held as data is reported, decided by the callee and the declared type
of the parameter that receives it, and so is any value whose type holds an action as data (such
as a map of an action-returning function); a strict specification action that some path of its
scope does not read is reported; the case analysis and projections of natively represented types,
and a reviewed leaf, per-site allowance or wrapper the compiler replaces (`@[csimp]`), are
reported; a specification argument goes unscanned only where the compiler drops it or it is
delayed by construction (where a reviewed operation receives it, that the operation does not run
it unpaid rests on review). The budget itself is encapsulated: the
constructor, state-passing field and budget proof of `SSARenamingCheck.CheckM` are private to
`SSARenamingCheck/Work`, so no other module can build a check from a function (refunding,
refilling or forging the budget), match on its constructor or read its field. Its eliminators
and the runner `CheckM.run` remain public; the audit reports the eliminators, constructor and
projection outside `Work`, and its structural controls require every reviewer reproducer to fail
to elaborate. Each budget wrapper has one pinned shape: a single `CheckM.run` of its check, as
the wrapper's body or the only discriminant of its `match`, not under a lambda or `let`. The
renaming checks run from `Profile.maxSSAWork profile`, where `profile` is the wrapper's own and
only `Profile` parameter (`wholeBudget`); `candidates` runs from its own and only `Nat`
parameter `remaining` (`handedBudget`), and a run from a fresh `profile.maxSSAWork` there is
reported (control `freshBudget`). That `remaining` is what `buildSSA` left is
`ssaStage_one_budget`, not the audit. Every other run of a check, a closure that runs one, and a
run from an updated profile is reported. Planted controls reach discovery only through
`candidates`.
The asymptotic work of discovery (module header of `ZSTErasure/Discovery`) is an informal
estimate, not a theorem.

## Proved: Slice 1 registration (brief-v2 step 8, part of obligation 4)

`Driver/Slice1.passes` is the Slice 1 bundle. It registers `pass` once, as the only intra-IR
pass, at the SSA point (`registered_once`). The sealed registered chain places the SSA passes
between `buildSSA` and `buildBIR`, and `ssaPasses_run` computes what they do to any carrier and
the work beside it. `zst_exactAccount` states `MeteredPass.ExactAccount` from
`pass_exactAccount` (the returned account witnesses the postcondition of every release from a
well-formed input), and `zst_certified` derives `MeteredPass.Certified` from it. On one run,
`ssaPasses_exact` relates the run's own endpoints, the carrier `buildSSA` hands off and what the
SSA passes hand on from it, by `SSAPassExact`: the returned account (or the identity account, when
the erasure declines) witnesses the postcondition between exactly these carriers, and formation of
the input comes from `buildSSA`. The relation determines the output and the work left:
`SSAPassExact.run_eq` proves that what it relates to `built` is what the registered SSA passes hand
on from `built`.
Every edge of both routes is validated (`validated`) and, on an LCB profile, trusted
(`trusted`).

## Remaining step 8 obligations (brief-v2 step 8)

1. Work bound: charge projection and validation (`erase`, `account` with its `Account.mkChecked`
   key checks, and `checkZST`, all inside `release`, and the component check `checkZSTComponent`
   that `discover` runs inside `pass` before `release`; `release` no longer runs
   `Concrete.SSA.checkHandoff` or `checkAccountsForLang`, whose verdicts `erase_wf` and
   `account_accountsFor` prove) against the
   same budget, from the work `candidates` left, with exhaustion declining (`none`) and the pass
   handing on what they left; `ssaStage_one_budget` then bounds the whole SSA stage, not only the
   renaming check and discovery, and `DiscoveryFits` (obligation 2) extends to their charge.
   Prove that every Slice 1 carrier `buildSSA` hands off on either route and profile fits the
   budget, or a proved bound at the existing `buildSSA` resource boundary. Dense claims
   (ISS-0174): the certificate holds one typestate per component and reachable block, so
   propagation is `Ω(components · blocks)` even when each component acts in one block; a sparse
   claim format (states only where a component acts or joins) is tracked, not designed.
2. Release completeness on the erasable fragment. `ZSTErasure/Features` defines, in Lean:
   `ErasableFragment language ir` (the carrier builds to some `input`, and some certificate with
   `ZSTValid language ir certificate` has `UnsupportedOnlyErased certificate input`; a predicate
   on SSA carriers, not on source programs: which Slice 1 programs lower into it is not stated),
   `DiscoveryFits language ir remaining` (the budget premise: `(proposal language ir).run
   remaining` is not refused by the rule `⟨``Validation.Checker.tick, 1⟩`) and
   `ReleaseCovers language ir input remaining` (the discovered certificate
   `discover language ir (candidates language ir remaining).1` has `UnsupportedOnlyErased` on
   `input`, and `(pass language ir remaining).1 = none → firstUnsupported input = none`).
   The statement, for both outcomes:
   `theorem release_complete (profile : Profile)
      {memory : Memory (sliceLoweringLanguage sliceOne) profile}
      {ssa output : SSA (sliceLoweringLanguage sliceOne) profile} {remaining left : Nat}
      (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
      (fragment : ErasableFragment (sliceLanguage sliceOne) ssa)
      (enough : DiscoveryFits (sliceLanguage sliceOne) ssa remaining)
      (passed : (registry (passes profile)).ssaPasses.run (ssa, remaining) = .ok (output, left)) :
      ∃ bir, (registry (passes profile)).buildBIR.run (output, left) = .ok bir ∧
        bir.WF (language := sliceLanguage sliceOne) ∧
        firstUnsupported (language := sliceLanguage sliceOne) bir = none`
   Proved: `Driver/Slice1.release_complete_of_covers`, the same conclusion from
   `(birBuilt : Concrete.BIR.Build.build ssa = .ok input)` and
   `(covers : ReleaseCovers (sliceLanguage sliceOne) ssa input remaining)` in place of
   `fragment` and `enough` (from `ZSTErasure/Features.pass_supported`), and
   `Driver/Slice1.release_complete_of_supported`, the same conclusion at every budget when
   `firstUnsupported input = none` (`releaseCovers_of_supported`; the fixture
   `addition_declined` is such a carrier). Remaining, consumed by `release_complete_of_covers`
   to give `release_complete` (`fragment` supplies `input` and `birBuilt`):
   `theorem release_covers (profile : Profile)
      {memory : Memory (sliceLoweringLanguage sliceOne) profile}
      {ssa : SSA (sliceLoweringLanguage sliceOne) profile}
      {input : BIR (sliceLoweringLanguage sliceOne) profile} {remaining : Nat}
      (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
      (birBuilt : Concrete.BIR.Build.build ssa = .ok input)
      (fragment : ErasableFragment (sliceLanguage sliceOne) ssa)
      (enough : DiscoveryFits (sliceLanguage sliceOne) ssa remaining) :
      ReleaseCovers (sliceLanguage sliceOne) ssa input remaining`
   It needs completeness of discovery (on a well-formed carrier `proposal` fails only by the
   tick rule, and for every component of a valid certificate the components discovered from its
   roots pass `checkZSTComponent` and own every operation it owns) and of the certificate check (`checkZST` accepts the
   discovered certificate; `account` is `some` on a well-formed carrier by `account_isSome`, and
   the output's formation and account are proved by `erase_wf` and `account_accountsFor`). That `release_covers` holds is not established; if it fails, the
   fragment is narrowed, not the conclusion. `enough` is not vacuous: `moveChain_budget_threshold`
   shows discovery refused by the tick rule at work 14087.
3. Receipt replay bound to the ordered endpoints, for step 9 / 7d.4 integration
   (`wip/slice0-step7d4` owns the receipt; nothing of it is built here). Stated against that
   branch's names (`Driver.Carriers`, `Driver.carriersFor`, `Driver.ExecutableInstance`,
   `Driver.selectClaim`, and `Certificate.ClaimRegistry`, `Certificate.InstanceRunAt`,
   `Certificate.RegistryReceiptChecks`, `Certificate.Replays`, `Certificate.HasDependencies` and
   `Certificate.Obligation`, all in namespace `Concrete.Certificate`) and its convention that each
   carrier is the output of its pass block, after merging this branch's metered SSA point. It
   needs:
   (a) the SSA endpoints recorded in the carriers, set in `afterAdmissionCarriers`, `carriers`
       and `carriersAfterParse`:
       `structure Carriers (slice : Slice) (profile : Profile) where
          mir : MIR (sliceLoweringLanguage slice) profile
          memory : Memory (sliceLoweringLanguage slice) profile
          ssaBuilt : SSA (sliceLoweringLanguage slice) profile × Nat
          ssa : SSA (sliceLoweringLanguage slice) profile × Nat
          bir : BIR (sliceLoweringLanguage slice) profile
          output : BackendOutput profile
        theorem carriers_ssa {slice : Slice} {profile : Profile} (passes : Passes slice profile)
            (route : Route) (input : Source) {c : Carriers slice profile}
            (ran : carriers passes route input = .ok c) :
            (registry passes).buildSSA.run c.memory = .ok c.ssaBuilt ∧
              (registry passes).ssaPasses.run c.ssaBuilt = .ok c.ssa ∧
              ∃ bir, (registry passes).buildBIR.run c.ssa = .ok bir ∧
                (registry passes).birPasses.run bir = .ok c.bir`
       (on Slice 1 `birPasses` is empty, so `c.bir` is `buildBIR`'s output);
   (b) a registered Slice 1 instance and claim, selected by the replay registration:
       `def slice1Instance (route : Route) : ExecutableInstance ⟨sliceOne, .lcb, route⟩ :=
          ⟨fun p => Driver.Slice1.passes p.val⟩
        theorem slice1_selectClaim (route : Route) (p : ProfileFor .lcb) :
            ∃ sel, Driver.selectClaim registry ⟨sliceOne, .lcb, route⟩ p (slice1Claim route) =
              .ok sel ∧ sel.inst = slice1Instance route`
       for the replay registration `registry : Certificate.ClaimRegistry` (which needs
       `registry.select ⟨sliceOne, .lcb, route⟩ = .ok (slice1Instance route)` and a
       `registry.claims` entry whose `ClaimId` `slice1Claim route` has key
       `⟨sliceOne, .lcb, route⟩` and the record format `Records.format`), so that
       `InstanceRunAt sel.inst sel.profile input bir output` unfolds to a Slice 1 `carriersFor`
       run with `c.bir = bir`;
   (c) the evidence graph ordering the endpoints of the selected run, its SSA-pass node bound
       to a payload the receipt records, in five parts.
       (c.1) **Wire form.** The payload is `Driver.Slice1.SSAPassPayload (Digest .ssa)` (data:
       the carrier digests and the work at both SSA endpoints, no proof term), written in the
       canonical tree format of `Concrete.Evidence.Tree` like every value evidence records:
       `instance : Canonical (Driver.Slice1.SSAPassPayload (Digest .ssa)) :=
          ofEquiv (β := Digest .ssa × Nat × Digest .ssa × Nat) (fun (b, g, q, l) => ⟨b, g, q, l⟩)
            (fun p => (p.built, p.given, p.passed, p.left)) (fun _ => rfl)`
       so its tree is `node 0 [bytes built, node 0 [nat given, node 0 [bytes passed, nat left]]]`,
       each digest a byte-string leaf of exactly 32 bytes and each work field a `nat` leaf. The
       receipt records the payloads as a typed field of its own tree, never as byte strings:
       `Receipt.evidencePayloads : List (Driver.Slice1.SSAPassPayload (Digest .ssa))`, written by
       the receipt's `Canonical` instance after `evidenceGraph`. A work field is therefore a number
       of the record, and `Records.within` refuses a receipt in which one has more than
       `Codecs.recordLimits.width` (ten) LEB128 bytes, as it refuses every other number. The
       producer's work fields are at most the profile's `maxSSAWork`
       (`Driver.Slice1.ssaPassPayload_work_le`), itself a number of the record. The digests are
       `payloadDigest p := Digest.sha .evidence (Canonical.payload p)` for a payload and
       `ssaCarrierDigest s := Digest.sha .ssa (Canonical.payload s)` for an SSA carrier. Under
       `P_digest_binding` (no `Sha256Collision`), `Digest.binding` and
       `Canonical.payload_injective` give `Driver.Slice1.Binding payloadDigest`.
       (c.2) **Graph rules, versioned by the claim, with the payload check inside them.** Today
       `Attested` empties the certificate graph and `GraphChecks` admits in the receipt graph only
       `.finalImage` and open-premise nodes, so no receipt with an `.ssaPass` node passes both.
       The rules below keep `Attested` unchanged (the pass nodes are receipt-graph nodes) and
       make the receipt graph's admissible pass nodes a function of the recorded claim, which
       selection makes the selected claim. A pass node is admitted only when its rule admits its
       evidence at the run the checker reran, so admission and payload replay are one check, in
       the graph checks every backend's checker calls (`Replay.Checks` and `Replay.LLVMChecks`):
       `inductive PassEvidence where
          | driverAttested
          | ssaPassPayload
        structure PassRule where
          obligation : Obligation
          dependencies : List Obligation
          evidence : PassEvidence
        def slice1Rules : List PassRule :=
          [⟨.frontend, [], .driverAttested⟩, ⟨.ssaPass, [], .ssaPassPayload⟩,
           ⟨.bir, [.frontend, .ssaPass], .driverAttested⟩]
        def graphRules (claim : Driver.ClaimId) : List PassRule :=
          if claim.key.slice = sliceOne ∧ claim.key.backend = .lcb ∧ claim.evidenceVersion = 1
          then slice1Rules else []
        def SSAPassReplays (r : Receipt) {slice : Slice} {profile : Interfaces.Profile}
            (c : Driver.Carriers slice profile) (d : Digest .evidence) : Prop :=
          if h : slice = sliceOne then
            Driver.Slice1.RecordedReplays payloadDigest ssaCarrierDigest r.evidencePayloads d
              (h ▸ c).ssaBuilt (h ▸ c).ssa
          else False
        def PassEvidence.Admits (r : Receipt) {slice : Slice} {profile : Interfaces.Profile}
            (c : Driver.Carriers slice profile) : PassEvidence → EdgeEvidence → Prop
          | .driverAttested, e => e = .driverAttested
          | .ssaPassPayload, .kernelChecked d => SSAPassReplays r c d
          | .ssaPassPayload, _ => False
        def ssaPassDigests (graph : List EvidenceNode) : List (Digest .evidence) :=
          graph.filterMap fun node => match node.obligation, node.evidence with
            | .ssaPass, .kernelChecked d => some d
            | _, _ => none
        def GraphChecks (rules : List PassRule) (admits : PassEvidence → EdgeEvidence → Prop)
            (certificateGraph graph : List EvidenceNode) (facts : List Fact)
            (openPremises : List ExternalPremise) (binding : ImageBinding)
            (path : LoweringPath) : Prop :=
          OrderedGraph (certificateGraph ++ graph) ∧
          facts = factsFromEvidence (certificateGraph ++ graph) ∧
          openPremises = binding.openPremises path ∧
          (∀ p, p ∈ openPremises ↔ HasEvidence graph (.external p) (.openPremise p.name)) ∧
          (∀ node ∈ certificateGraph, node.obligation ≠ .ssaPass) ∧
          (∀ node ∈ graph, node.obligation = .finalImage ∨
            (∃ p ∈ openPremises, node.obligation = .external p) ∨
            ∃ rule ∈ rules, node.obligation = rule.obligation ∧
              admits rule.evidence node.evidence) ∧
          (∀ rule ∈ rules, ∃ node ∈ graph, node.obligation = rule.obligation) ∧
          (∀ rule ∈ rules, HasDependencies (certificateGraph ++ graph) rule.obligation
            rule.dependencies) ∧
          (∀ p, HasDependencies (certificateGraph ++ graph) (.external p) []) ∧
          HasDependencies (certificateGraph ++ graph) .finalImage (ImageDependencies path binding) ∧
          HasEvidence graph .finalImage binding.finalEvidence
        def ReceiptGraphChecks (r : Receipt) {slice : Slice} {profile : Interfaces.Profile}
            (c : Driver.Carriers slice profile) : Prop :=
          GraphChecks (graphRules r.certificate.claim) (PassEvidence.Admits r c)
            r.certificate.evidenceGraph r.evidenceGraph r.facts r.openPremises r.binding
            r.certificate.loweringPath ∧
          Driver.Slice1.PayloadsUsed payloadDigest r.evidencePayloads
            (ssaPassDigests (r.certificate.evidenceGraph ++ r.evidenceGraph))`
       with the constructor `Obligation.ssaPass` (the left `nat` 8 of the `Obligation` instance,
       after `.refusal`, so no existing index moves), a fact judgment
       `FactJudgment.ssaPassCorrespondence` (appended to its enumeration) and the
       `factsFromEvidence` case `.ssaPass => fact .ssaPassCorrespondence .established`. The
       checks take the run's carriers `c` in place of its BIR carrier and output:
       `Replay.Checks i r c` and `Replay.LLVMChecks i r c` read `c.bir` and `c.output` where they
       read `bir` and `output` today, and each has the conjunct `ReceiptGraphChecks r c`.
       `RegistryReceiptChecks` states it as `∃ c, Driver.carriersFor sel.inst sel.profile
       (input.stageSourceFor slice) = .ok c ∧ c.bir = bir ∧ c.output = output ∧
       ReceiptGraphChecks r c`, at the run `InstanceRunAt sel.inst sel.profile input bir output`
       fixes (`InstanceRunAt.unique`).
       *Scope.* Admission is the replay, so they cannot differ in scope: every backend whose
       checks call `ReceiptGraphChecks` replays the payload of every `.ssaPass` node it admits,
       and off Slice 1 `SSAPassReplays` is `False`. The theorem, from the admission conjunct, the
       certificate-graph conjunct and `slice1Rules` (the only rule with obligation `.ssaPass` has
       evidence `.ssaPassPayload`, by cases on the three rules):
       `theorem ReceiptGraphChecks.ssaPass_replayed {r : Receipt} {slice : Slice}
            {profile : Interfaces.Profile} {c : Driver.Carriers slice profile}
            (checks : ReceiptGraphChecks r c) {node : EvidenceNode}
            (member : node ∈ r.certificate.evidenceGraph ++ r.evidenceGraph)
            (ssaPass : node.obligation = .ssaPass) :
            ∃ (h : slice = sliceOne) d, node.evidence = .kernelChecked d ∧
              Driver.Slice1.RecordedReplays payloadDigest ssaCarrierDigest r.evidencePayloads d
                (h ▸ c).ssaBuilt (h ▸ c).ssa`
       and, since `facts = factsFromEvidence (certificateGraph ++ graph)`, every established
       `ssaPassCorrespondence` fact of `r.facts` is the fact of such a node.
       *Version.* The rules name the evidence version `1` as a literal, not
       `Driver.slice1EvidenceVersion`, so a changed Slice 1 bundle, which bumps
       `slice1EvidenceVersion`, has no rules until they are restated for it, and its pass nodes
       are refused by the admission conjunct. The bump is also loud at build time: the theorem
       `graphRules_slice1Claim (route : Route) : graphRules (slice1Claim route) = slice1Rules`
       (by `decide`) stops holding, and so does `Produce.lcbReceipt_check`. Every other claim,
       Slice 0's included, has no rule, so its receipt graph is exactly what it is today.
       *Presence and dependencies.* `OrderedGraph` makes obligations unique, so each rule's node
       is the only node of its obligation, and at most one node is an `.ssaPass` node.
       `HasDependencies graph goal required` holds vacuously when no node has obligation `goal`,
       and it requires nothing of an absent required obligation, so the presence conjunct, not
       a dependency conjunct, is what requires each rule's node.
       *Decision.* `GraphChecks.decidable` takes a decidable `admits` and decides the new
       conjuncts by the list quantifiers over `rules`, `certificateGraph` and `graph`;
       `PassEvidence.Admits` is decided by cases, `SSAPassReplays` by `dite` on `slice = sliceOne`
       and the instance of `RecordedReplays` (the bounded existential over the payload list), and
       `PayloadsUsed` by `List.Sublist`'s instance. The receipt field and the new constructors
       change the record codecs, so all of this is at `Records.format := 2`.
       (c.3) **The receipt-scoped payload check, at the selected run.** For a payload list
       `payloads`, a digest `d` and a payload `p`, `Driver.Slice1.PayloadRecorded payloadDigest
       payloads d p` is `p ∈ payloads ∧ payloadDigest p = some d`. Its canonical-byte form is a
       view of the typed list: with `encode := Canonical.payload`, injective by
       `Canonical.payload_injective`, `Driver.Slice1.PayloadRecorded.bytes_iff` makes it
       `Canonical.payload p ∈ Driver.Slice1.payloadBytes Canonical.payload payloads ∧
       payloadDigest p = some d`, the receipt's recorded payload bytes being the canonical bytes
       of its typed list, not a second list. `Driver.Slice1.RecordedReplays payloadDigest
       ssaCarrierDigest payloads d built passed` is `∃ p, PayloadRecorded payloadDigest payloads d
       p ∧ p.Names ssaCarrierDigest built passed`, at `built := c.ssaBuilt` and `passed := c.ssa`,
       the endpoints of the run of the selected instance `sel.inst` the kernel reran. It runs no
       pass bundle of its own, so it checks the selected run whatever instance the registration
       selects: `ConcreteChecks/StageInterfaces/ZSTErasure.otherInstance_refused` shows the
       round-44 form, which reran the hard-coded `Driver.Slice1.passes`, accepting the Slice 1
       bundle's payload when another instance was selected, and this form refusing it.
       `SSAPassExact` holds of the endpoints only at the Slice 1 bundle, so
       `Driver.Slice1.RecordedReplays.sound` takes the bundle equation
       `bundle : passes = Driver.Slice1.passes profile`; at a selection it is
       `sel.inst.passes sel.profile = Driver.Slice1.passes sel.profile.val`, from
       `(Driver.selectClaim_ok selected).1 : registry.select key = .ok sel.inst` and the
       registration's `registry.select ⟨sliceOne, .lcb, route⟩ = .ok (slice1Instance route)` of
       (b), by `rfl` once the two instances are equal. With the `buildSSA` and `ssaPasses`
       equations of `carriers_ssa` (a) it gives a payload `p` with
       `PayloadRecorded payloadDigest r.evidencePayloads d p`, `p.Names` of both endpoints and
       `SSAPassExact` between them. Under `Driver.Slice1.Binding payloadDigest` (c.1) the digest
       names one payload. `.ssaPass` has no graph prerequisite, because the input's formation
       comes from `buildSSA_wf`.
       (c.4) **The payload-list policy.** `Driver.Slice1.PayloadsUsed payloadDigest payloads
       digests` is `(payloads.map payloadDigest).Sublist (digests.map some)`, at the SSA-pass
       node digests in graph order (c.2). Duplicates: refused when the node digests are distinct
       (`PayloadsUsed.nodup`), and there is at most one SSA-pass node, so `[p, p]` is refused.
       Unused entries: refused, every payload has the digest of a node (`PayloadsUsed.used`).
       Ordering: the payloads follow the nodes' graph order; with one node the list has at most
       one entry. A missing payload is not this check's: `RecordedReplays` refuses it, so each
       defect is refused by one check (`emptyPayloads_refused`, `extraPayloads_refused`).
       (c.5) **Withdrawn forms.** The round-42 clause gated a payload by a reader
       `sel.codec.ssaPass d evidence`: `ConcreteChecks/StageInterfaces/ZSTErasure.
       trueReader_refused` shows that, with the reader returning `True`, it accepts every digest
       at both the checked and the unchecked run of `move-chain`, while under `Binding`
       `RecordedReplays` accepts no digest at both, from any two payload lists. The round-43 flat
       payload codec and its private LEB128 copy are deleted: the payload has no encoding of its
       own beside its tree (c.1). The round-44 replay, which reran the hard-coded bundle's SSA
       passes from `c.ssaBuilt` (`SSAPassPayload.replay`, deleted), checked a run other than
       the selected one when the registration selected another instance (c.3); and its graph
       admission (`graphRules` keyed by `Driver.slice1EvidenceVersion`, any backend) and payload
       conjunct (`PassEvidenceChecks`, LCB checks only) had different scopes (c.2). Replay cannot
       instead be `Replays read graph .ssaPass P`, for the selection's evidence reader `read`
       (`Certificate.ClaimEvidence`) and a proposition `P` about the selected run: propositions
       that hold are equal, so a digest checked against one run's proposition is checked against
       every other run's that holds
       (`ConcreteChecks/StageInterfaces/ZSTErasure.propReplays_accepts_otherRun`, stated against
       this branch's `Certificate.Checked`, which has the same shape on `wip/slice0-step7d4`).
   (d) what `wip/slice0-step7d4` implements for (c), on its obligation list:
       1. `DigestDomain.ssa`, with its own `Artifact.PayloadRole` (`DigestDomain.role` stays
          injective) and its place in `DigestDomain.all`.
       2. A canonical tree instance for Slice 1 SSA carriers in `Concrete.Evidence.Carriers`,
          hashed by `Canonical.payload` like every carrier, and `ssaCarrierDigest` as in (c.1). A
          carrier outside SHA-256's domain has no digest, so the producer issues no payload and the
          check fails closed.
       3. The instance `Canonical (Driver.Slice1.SSAPassPayload (Digest .ssa))` of (c.1), with no
          other encoding of the payload, and `payloadDigest`. The theorem
          `Binding payloadDigest` from `Digest.binding` and `Canonical.payload_injective`, under the
          absence of a `Sha256Collision`.
       4. `Receipt.evidencePayloads` of (c.1) in the receipt's `Canonical` instance, at
          `Records.format := 2`.
       5. The graph rules and checks of (c.2) exactly: `PassEvidence`, `PassRule`, `slice1Rules`,
          `graphRules`, `SSAPassReplays`, `PassEvidence.Admits` and its `Decidable` instance,
          `ssaPassDigests`, the `rules` and `admits` arguments and the four new conjuncts of
          `GraphChecks` with `GraphChecks.decidable`, `ReceiptGraphChecks r c` with its
          `PayloadsUsed` conjunct, `Obligation.ssaPass` at index 8,
          `FactJudgment.ssaPassCorrespondence` and its `factsFromEvidence` case; the carriers
          argument of `Replay.Checks`, `Replay.LLVMChecks` and `RegistryReceiptChecks`; the
          theorems `ReceiptGraphChecks.ssaPass_replayed` and `graphRules_slice1Claim`; and, in
          (b), `Driver.slice1EvidenceVersion : Nat := 1` beside `slice0EvidenceVersion`,
          `slice1Claim route := ⟨⟨sliceOne, .lcb, route⟩, statement, Records.format,
          slice1EvidenceVersion⟩` for the Slice 1 root statement, and the registration theorem
          `registry.select ⟨sliceOne, .lcb, route⟩ = .ok (slice1Instance route)`.
       6. A theorem `Replay.sound_ssaPass` exposing the selected instance, the run and the
          payload witness from `check` alone, without native-build hypotheses (`Replay.sound`
          gives `RegistryReceiptChecks` only under them; this one is from `check_sound`, whose
          `Checks` contains `ReceiptGraphChecks r c`):
          `theorem sound_ssaPass {registry : ClaimRegistry} {i : Inputs}
              (slice : i.slice = sliceOne) (passed : check registry i = true) :
              ∃ r, Records.receiptFile.readBounded Records.within i.receipt = some r ∧
              ∃ sel, Driver.selectClaim registry i.key
                  ⟨Premises.RegistryLCBProfile r.certificate.profile, rfl⟩ r.certificate.claim =
                .ok sel ∧ registry.select i.key = .ok sel.inst ∧
              ∃ (c : Driver.Carriers sliceOne sel.profile.val),
                Driver.carriersFor sel.inst sel.profile (i.input.stageSourceFor i.slice) =
                  .ok (slice ▸ c) ∧
                (Interfaces.registry (slice ▸ sel.inst.passes sel.profile)).buildSSA.run
                  c.memory = .ok c.ssaBuilt ∧
                (Interfaces.registry (slice ▸ sel.inst.passes sel.profile)).ssaPasses.run
                  c.ssaBuilt = .ok c.ssa ∧
                (r.certificate.claim.evidenceVersion = 1 → ∃ d p,
                  HasEvidence r.evidenceGraph .ssaPass (.kernelChecked d) ∧
                  Driver.Slice1.PayloadRecorded payloadDigest r.evidencePayloads d p ∧
                  p.Names ssaCarrierDigest c.ssaBuilt c.ssa ∧
                  (slice ▸ sel.inst.passes sel.profile = Driver.Slice1.passes sel.profile.val →
                    Driver.Slice1.SSAPassExact sel.profile.val c.ssaBuilt c.ssa))`
          from `check_sound`, `Driver.selectClaim_ok` (the instance equation, and
          `r.certificate.claim.key = i.key`, so `graphRules r.certificate.claim` is
          `slice1Rules` under the version premise), `carriers_ssa` (a), the presence conjunct
          (the `.ssaPass` node exists), `ReceiptGraphChecks.ssaPass_replayed` and
          `Driver.Slice1.RecordedReplays.sound` (with the implication's antecedent as `bundle`).
          Under another version the receipt has no admissible `.ssaPass` node, so there is no
          payload to report.
          At the replay registration, the antecedent holds by the registration theorem of item
          5 and `selectClaim_ok`.
       7. Kernel controls of `Replay.check`, each a receipt produced by `Produce.lcbReceipt` and
          changed in the named fields. Each states, by `decide +kernel`, that `Replay.check`
          refuses it, that the named conjunct is `false` on it, and that every other conjunct of
          `Replay.Checks` and of `GraphChecks` is `true` on it, so reverting exactly the targeted
          rule makes the control pass. Fixtures: the Slice 0 answer program
          (`tests/slice0/answer.con`, which the Slice 0 decoder accepts and the Slice 1 route
          runs, `ConcreteChecks/StageInterfaces/ZSTErasure.answer_ssaPassExact`) for the Slice 0
          baseline and the graph controls, and `move-chain` (Slice 1 only: its struct
          declaration is outside Slice 0) for the controls that need two runs with different
          work.
          - **positive:** the produced Slice 1 receipts for `answer` and for `move-chain`,
            carrying `.frontend`, `.ssaPass` and `.bir` nodes and one payload, pass; the
            produced Slice 0 receipt for `answer` passes with `graphRules` of its claim `[]`;
          - **admission, Slice 0:** the Slice 0 `answer` receipt with the Slice 1 `answer`
            receipt's `.ssaPass` node added under a fresh id, its fact recomputed by
            `factsFromEvidence` and its payload as `evidencePayloads` is refused only by the
            admission conjunct (no rule for its claim; `PayloadsUsed` holds);
          - **admission, replay at another run:** the unchecked `move-chain` receipt whose
            `.ssaPass` node and payload list are the checked run's is refused only by the
            admission conjunct (`SSAPassReplays` is `false`: the payload's `given` is not the
            run's);
          - **admission, version:** the Slice 1 `answer` receipt with its claim's evidence
            version `2` and its certificate digest recomputed from the changed certificate,
            checked under a registration whose Slice 1 claim has version `2`, is refused only by
            the admission conjunct (`graphRules` of the claim is `[]`, so its `.frontend`,
            `.ssaPass` and `.bir` nodes have no rule);
          - **membership:** the Slice 1 `answer` receipt with `evidencePayloads := []` is
            refused only by the admission conjunct (`SSAPassReplays` is `false`; `PayloadsUsed`
            holds of `[]`);
          - **list policy:** the Slice 1 `answer` receipt with `evidencePayloads := [p, p]`, and
            with the unchecked `move-chain` run's payload appended, is refused only by
            `PayloadsUsed` (admission holds: `p` is a member and names the run);
          - **digest:** the Slice 1 `answer` receipt whose node digest is the digest of a
            payload with `left` changed, that payload recorded in its place, is refused only by
            the admission conjunct (the payload does not name the run);
          - **presence:** the Slice 1 `answer` receipt without its `.ssaPass` node, without
            that node's fact, and with the node's id removed from the `.bir` node's
            dependencies and its payload from `evidencePayloads`, is refused only by the
            presence conjunct (`HasDependencies` for `.bir` holds, since no node has obligation
            `.ssaPass`; `OrderedGraph`, the facts and `PayloadsUsed` hold);
          - **dependency:** the Slice 1 `answer` receipt with the `.ssaPass` node's id removed
            from the `.bir` node's dependencies is refused only by the `.bir` rule's
            `HasDependencies` conjunct;
          - **certificate graph:** the Slice 1 `answer` receipt with its `.ssaPass` node moved
            to the certificate graph (certificate digest recomputed) is refused by `Attested`
            and by the certificate-graph conjunct, so this one is not isolated within
            `Replay.Checks`; within `GraphChecks`, decided on its own, the certificate-graph
            conjunct is the only false one (it keeps `ssaPass_replayed` independent of
            `Attested`);
          - **record limits:** `Records.within` refuses the produced receipt with a work field
            of `128 ^ 10` (eleven LEB128 bytes) and accepts it at `128 ^ 10 - 1`.
       8. `Produce.lcbReceipt_check` stays a theorem for every input with the payload recorded:
          the payload's work fields are at most the recorded `maxSSAWork`
          (`ssaPassPayload_work_le`), and the producer's payload names the run's endpoints
          (`Driver.Slice1.ssaPassPayload_names`).
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- **Candidate discovery**: the components of a proposal for `ir` that pass the component
check. A root whose uses are not those of a zero-sized token is left in place. The certificate as
a whole is still decided by `checkZST`. -/
def discover (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) (proposed : List ZSTComponent) : List ZSTComponent :=
  proposed.filter (checkZSTComponent language ir)

/-! ## Projection

The projection removes every operation that names a certified component, and drops the
component's roots from the function's locals, layouts and mutable locals. Boundary origins,
terminators and every other operation are unchanged. The account maps each kept located
instruction to its input index, each boundary and trap occurrence to itself, and eliminates
each removed located instruction with the reason that carries its component. -/

/-- The certified component, if any, whose member `op` of function `fn` names. -/
def owner (certificate : List ZSTComponent) (fn : FnId) (op : SSAOp lang) : Option ZSTComponent :=
  certificate.find? fun component => component.fn == fn && op.mentionsZST component

/-- The roots the certificate erases from function `fn`. -/
def erasedRoots (certificate : List ZSTComponent) (fn : FnId) : List PlaceId :=
  (certificate.filter (·.fn == fn)).flatMap (·.roots)

/-- The projected block of function `fn`. -/
def eraseBlock (certificate : List ZSTComponent) (fn : FnId)
    (block : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool))) :
    Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool)) :=
  { block with body := block.body.filter fun op => (owner certificate fn op).isNone }

/-- **The projection** of `ir` along `certificate`. -/
def erase (certificate : List ZSTComponent) (ir : SSA lang profile) : SSA lang profile :=
  { ir with
    functions := List.map (fun (fn, locals, graph) =>
      (fn, locals.filter (fun entry => !(erasedRoots certificate fn).contains entry.1),
        { graph with blocks := graph.blocks.map (eraseBlock certificate fn) })) ir.functions
    layouts := List.map (fun (fn, layouts) =>
      (fn, layouts.filter fun entry => !(erasedRoots certificate fn).contains entry.1)) ir.layouts
    mutableLocals := List.map (fun (fn, roots) =>
      (fn, roots.filter fun root => !(erasedRoots certificate fn).contains root)) ir.mutableLocals }

/-- The account entries of one block: kept located instructions renumbered, removed ones
eliminated, boundary and trap occurrences unchanged. -/
def blockAccount (certificate : List ZSTComponent) (fn : FnId)
    (block : Block (Sigma (SSAValue language.operands.Ty)) (SSAOp lang)
      (Terminator (Sigma (SSARead language.operands.Ty lang.literal))
        (SSARead language.operands.Ty lang.literal lang.bool))) :
    AList Occurrence (List Occurrence) × AList Occurrence EliminationReason :=
  let at_ (slot : OccurrenceSlot) : Occurrence := ⟨fn, block.id, slot⟩
  let (mapped, eliminated, _) := block.body.zipIdx.foldl (fun (mapped, eliminated, next) (op, index) =>
    match owner certificate fn op with
    | some component =>
      match op with
      | .located _ _ => (mapped, eliminated ++ [(at_ (.instruction index),
          .zeroSizedRepresentation component)], next)
      | .synthetic _ _ => (mapped, eliminated, next)
    | none =>
      match op with
      | .located _ _ => (mapped ++ [(at_ (.instruction next), [at_ (.instruction index)])],
          eliminated, next + 1)
      | .synthetic _ _ => (mapped, eliminated, next + 1)) ([], [], 0)
  let boundaries := block.boundaryOrigins.zipIdx.map fun (_, index) =>
    (at_ (.boundary index), [at_ (.boundary index)])
  let trap := match block.ending with
    | .trap _ _ => [(at_ .trap, [at_ .trap])]
    | _ => []
  (mapped ++ boundaries ++ trap, eliminated)

/-- The projection's account, if its entries form an `Account`. -/
def account (certificate : List ZSTComponent) (ir : SSA lang profile) : Option Account :=
  let entries := List.flatMap (fun (fn, _, graph) =>
    graph.blocks.toList.map (blockAccount certificate fn)) ir.functions
  Account.mkChecked (entries.flatMap Prod.fst) (entries.flatMap Prod.snd)

/-- **Release along a certificate**: project along `certificate`, and release the projection with
its account only when the certificate checks (`checkZST`); otherwise decline. The output's
formation and the account are not re-checked: on a well-formed input they follow from validity
(`ZSTErasure/WF.erase_wf`, `ZSTErasure/Account.account_accountsFor`), and `account` is `none` only
on an input whose function names or block ids repeat (`ZSTErasure/Account.account_isSome`). -/
def release (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (input : SSA lang profile) (certificate : List ZSTComponent) :
    Option (SSA lang profile × Account) :=
  if certificate.isEmpty then none else
  let output := erase certificate input
  match account certificate input with
  | none => none
  | some witness =>
    if checkZST language input certificate then some (output, witness)
    else none

/-- **The zero-sized representation pass**, metered at the SSA point. It runs discovery from the
SSA work it is given, releases along the components that pass the component check, and hands on
the work discovery left, whether it releases or declines; the registered adapter keeps the input
when it declines. -/
def pass (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} : MeteredPass lang profile := fun input remaining =>
  match candidates language input remaining with
  | (proposed, left) => (release language input (discover language input proposed), left)

/-- The pass hands on what discovery left, so at most the work it was given. -/
theorem pass_spends {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (input : SSA lang profile) (remaining : Nat) :
    (pass language input remaining).2 = (candidates language input remaining).2 ∧
      (pass language input remaining).2 ≤ remaining :=
  ⟨rfl, candidates_spends language input remaining⟩

/-- When discovery fails, nothing is proposed, no work is left and the pass declines, so the
registered adapter keeps its input. -/
theorem pass_proposal_failed {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {input : SSA lang profile} {remaining : Nat}
    {failure : Memory.SSARenamingCheck.CheckFailure}
    (failed : (proposal language input).run remaining = .error failure) :
    pass language input remaining = (none, 0) := by
  have none : candidates language input remaining = ([], 0) := by
    unfold candidates
    rw [failed]
  unfold pass
  rw [none]
  rfl

/-- **Budget decline**: when discovery exhausts the work it was given (the checker's tick refusal),
the pass declines and leaves no work. -/
theorem pass_exhausted {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {input : SSA lang profile} {remaining : Nat} {site : Occurrence}
    (exhausted : (proposal language input).run remaining =
      .error ⟨⟨``Validation.Checker.tick, 1⟩, site⟩) :
    pass language input remaining = (none, 0) :=
  pass_proposal_failed exhausted

#guard_msgs (drop info) in #print axioms eraseBlock.eq_1
#guard_msgs (drop info) in #print axioms erase.eq_1
#guard_msgs (drop info) in #print axioms owner.eq_1
#guard_msgs (drop info) in #print axioms blockAccount._sparseCasesOn_17.else_eq

end Concrete.SSA.ZSTErasure
