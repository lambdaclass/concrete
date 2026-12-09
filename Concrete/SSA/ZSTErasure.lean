import Concrete.SSA.ZSTErasure.Discovery

/-!
# Zero-sized representation erasure: discovery, projection and the pass

Discovery proposes the zero-sized components of an SSA carrier (`ZSTComponent`). The formation
checker `checkZST` (`Interfaces/Formation`) decides their validity, so nothing here is trusted:
a wrong proposal is refused by the checker. `ZSTErasure/Discovery` computes the proposal in the
SSA checker's budgeted monad, charged against the work `buildSSA` left (`candidates`): each seed's
component is closed under whole-root move links, and its claimed block typestates are
propagated from the entry block along successor edges. An exhausted budget proposes nothing.

`release` projects along the proposal and releases the projection only when the certificate, the
output's formation and the account check (`release_sound`). `pass` runs discovery from the work
handed to it and then `release`; `Driver/Slice1.passes` registers it.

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

## Proved: pass postcondition (brief-v2 step 8, obligation 2)

`ZSTErasure/Simulation.release_postLang` proves the postcondition of a projection released along
any certificate, and `pass_postLang` that of the pass at any budget:
   `theorem pass_postLang (released : (pass language input remaining).1 = some (output, witness))
      (formed : SSA.WF (language := language) input) :
      PassPostLang (language := language) (k := .ssa) input output witness`
from `release_sound` and `refines`. `pass_certified` states `MeteredPass.Certified`: at every
budget the pass leaves at most the work it was given, and every release satisfies the
postcondition.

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
      left = (candidates _ ssa remaining).2 ∧ left ≤ remaining ∧ remaining ≤ profile.maxSSAWork ∧
      (profile.maxSSAWork - remaining) + (remaining - left) ≤ profile.maxSSAWork`
So the renaming check and discovery together spend at most `profile.maxSSAWork` on a registered
run. Projection and validation (`release`) are not yet metered (obligation 1 below).

## Proved: release on the fragment (brief-v2 step 8, part of obligation 4)

`Interfaces/Formation.featureCandidates_filterBodies` and `BIR/Build.build_filterBodies` show that
filtering bodies and locals commutes with the BIR build and adds no unsupported backend feature.
`ZSTErasure/Features.UnsupportedOnlyErased certificate input` (decidable) states the fragment on
the input's BIR: every feature the profile does not support lies at an instruction whose
operations all belong to components of `certificate` (`ErasedAt`).
`ZSTErasure/Features.release_supported`:
   `(released : release language ir certificate = some (output, witness))
    (built : Concrete.BIR.Build.build ir = .ok input)
    (fragment : UnsupportedOnlyErased certificate input) :
    ∃ bir, Concrete.BIR.Build.build output = .ok bir ∧ bir.WF ∧ firstUnsupported bir = none`
and `Driver/Slice1.release_supported` states it through the registered SSA passes and `buildBIR`
(`(registry (passes profile)).buildBIR.run (output, left) = .ok bir`), for the certificate
discovery proposes from the work beside the carrier. `ZSTErasure/Projection.release_buildBIR`
proves `BIR.WF` on release at the existing frame-slot boundary. The controls
`moveChain_inFragment` and `consume_inFragment` check the premise on the registered route;
`consume_uncovered` checks that it fails without a certificate.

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
the work beside it. `zst_certified` derives `MeteredPass.Certified` from `pass_certified`.
Every edge of both routes is validated (`validated`) and, on an LCB profile, trusted
(`trusted`).

## Remaining step 8 obligations (brief-v2 step 8)

1. Work bound: charge projection and validation (`erase`, `account`, `checkZSTComponent` in
   `discover`, `checkZST`, `Concrete.SSA.checkHandoff`, `checkAccountsForLang`, all inside
   `release`) against the same budget, from the work `candidates` left, with exhaustion
   declining (`none`) and the pass handing on what they left; `ssaStage_one_budget` then bounds
   the whole SSA stage, not only the renaming check and discovery. Prove that every Slice 1
   carrier `buildSSA` hands off on either route and profile fits the budget, or a proved bound
   at the existing `buildSSA` resource boundary. Dense claims (ISS-0174): the certificate holds
   one typestate per component and reachable block, so propagation is `Ω(components · blocks)`
   even when each component acts in one block; a sparse claim format (states only where a
   component acts or joins) is tracked, not designed.
2. Release completeness on the generated fragment: `Driver/Slice1.release_supported` assumes
   that the pass releases (`(pass _ ssa remaining).1.isSome`) and that the carrier's BIR is in
   the fragment of the discovered certificate (`UnsupportedOnlyErased (discover _ ssa
   (candidates _ ssa remaining).1) input`). Both are controlled on fixtures, not proved. The
   statement to prove, for a source-level predicate on Slice 1 programs still to be defined
   (`GeneratedZSTFragment`: every unsupported backend feature of the carrier's BIR is a
   lifetime, construction, move or destructure of an empty-layout root that only such
   operations use):
   `theorem release_complete (profile : Profile) (route : Route) {memory ssa remaining input}
      (built : (registry (passes profile)).buildSSA.run memory = .ok (ssa, remaining))
      (birBuilt : Concrete.BIR.Build.build ssa = .ok input)
      (generated : GeneratedZSTFragment ssa input)
      (enough : discovery and release fit in `remaining`, from obligation 1) :
      (pass _ ssa remaining).1.isSome ∧
        UnsupportedOnlyErased (discover _ ssa (candidates _ ssa remaining).1) input`
   It needs completeness of discovery (`candidates` proposes every such component) and of the
   checks (`checkZST`, `checkHandoff`, `checkAccountsForLang` accept its projection).
3. Receipt replay bound to the ordered endpoints, for step 9 / 7d.4 integration
   (`wip/slice0-step7d4` owns the receipt; nothing of it is built here). It needs:
   (a) `Registry.Carriers` to record the SSA pass endpoint: a field
       `ssaPassed : SSA (sliceLoweringLanguage slice) profile × Nat` set from
       `r.ssaPasses.run (ssa, remaining)` in `afterAdmissionCarriers`, `carriers` and
       `carriersAfterParse`, with `(registry passes).buildSSA.run c.memory = .ok (c.ssa, w)`,
       `(registry passes).ssaPasses.run (c.ssa, w) = .ok c.ssaPassed` and
       `(registry passes).buildBIR.run c.ssaPassed = .ok c.bir` for some `w` (today `Carriers.ssa`
       is the carrier before the SSA passes and the passes' output is not recorded);
   (b) a Slice 1 instance in the claim registry: `ExecutableInstance ⟨sliceOne, .lcb, route⟩`
       with `passes p = Driver.Slice1.passes p.val`, selected by `Driver.selectClaim`, so that
       `Certificate.InstanceRunAt` binds the receipt's BIR to the registered Slice 1 run;
   (c) the evidence graph to order the endpoints: an obligation for the SSA intra-IR pass,
       kernel-checked by `Driver/Slice1.zst_certified`, on which `.bir` depends
       (`HasDependencies graph .bir [.frontend, <ssa pass obligation>]`), checked by
       `ReceiptGraphChecks` under `OrderedGraph`.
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

/-- **Release along a certificate**: project along `certificate`, and release the projection
only when the certificate, the output's formation and the account all check; otherwise decline. -/
def release (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} (input : SSA lang profile) (certificate : List ZSTComponent) :
    Option (SSA lang profile × Account) :=
  if certificate.isEmpty then none else
  let output := erase certificate input
  match account certificate input with
  | none => none
  | some witness =>
    if checkZST language input certificate &&
        Concrete.SSA.checkHandoff (language := language) output &&
        checkAccountsForLang (language := language) (point := .ssa) input output witness then
      some (output, witness)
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

/-- What a released projection satisfies: it is the projection along the certificate, which is
valid, it is well formed, it keeps the project, entry and declarations, it invents no mutable
local, and the witness accounts for every occurrence. `ZSTErasure/Simulation.release_postLang`
adds the execution refinement. -/
theorem release_sound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {input output : SSA lang profile} {certificate : List ZSTComponent}
    {witness : Account}
    (released : release language input certificate = some (output, witness)) :
    ZSTValid language input certificate ∧
      output = erase certificate input ∧
      SSA.WF (language := language) output ∧
      output.project = input.project ∧ output.entry = input.entry ∧
      output.declarations = input.declarations ∧
      (∀ fn roots, (fn, roots) ∈ output.mutableLocals →
        ∀ root ∈ roots, ∃ srcRoots, (fn, srcRoots) ∈ input.mutableLocals ∧ root ∈ srcRoots) ∧
      AccountsForLang (language := language) (point := .ssa) input output witness := by
  unfold release at released
  dsimp only at released
  split at released
  · cases released
  · split at released
    · cases released
    · rename_i accounted
      split at released
      · rename_i checked
        cases released
        simp only [Bool.and_eq_true] at checked
        obtain ⟨⟨certified, formed⟩, accounts⟩ := checked
        refine ⟨checkZST_sound certified, rfl,
          (Concrete.SSA.checkHandoff_iff _).mp formed, rfl, rfl, rfl, ?_,
          (checkAccountsForLang_eq_true_iff _ _ _).mp accounts⟩
        intro fn roots member root kept
        simp only [erase, List.mem_map] at member
        obtain ⟨⟨fn', srcRoots⟩, source, same⟩ := member
        simp only [Prod.mk.injEq] at same
        obtain ⟨rfl, rfl⟩ := same
        exact ⟨srcRoots, source, (List.mem_filter.mp kept).1⟩
      · cases released

#guard_msgs (drop info) in #print axioms eraseBlock.eq_1

end Concrete.SSA.ZSTErasure
