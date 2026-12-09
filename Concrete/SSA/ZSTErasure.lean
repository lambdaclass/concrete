import Concrete.Interfaces.Pipeline
import Concrete.Validation.RegisterFormation

/-!
# Zero-sized representation erasure: candidate discovery

Discovery proposes the zero-sized components of an SSA carrier (`ZSTComponent`). The formation
checker `checkZST` (`Interfaces/Formation`) decides their validity, so nothing here is trusted:
a wrong proposal is refused by the checker.

For each function, the seeds are the materialized roots whose layout is empty. A seed's
component is closed under whole-root move links: a move load of a root into a register, and a
store of a register into a root. The component's nominal type is that of its first root. Its
claimed block typestates are propagated from the entry block along successor edges by the same
replay the checker runs. The first claim of a block wins, and the checker compares every later
edge against it.

`pass` projects along the proposal and releases the projection only when the certificate, the
output's formation and the account check (`pass_sound`). It is not registered yet.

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

`ZSTErasure/Simulation.pass_postLang`:
   `theorem pass_postLang (released : pass language input = some (output, witness))
      (formed : SSA.WF (language := language) input) :
      PassPostLang (language := language) (k := .ssa) input output witness`
   from `pass_sound` and `refines`.

## Remaining step 8 obligations (brief-v2 step 8)

1. Work bound: replace discovery's repeated `closeStep` scans and appends with metered
   linear or justified n log n work. Charge discovery, projection and validation against
   `profile.maxSSAWork`, with exhaustion declining (`none`). Prove that every Slice 1 carrier `buildSSA` hands off on
   either route and profile fits the budget, or a proved bound at the existing `buildSSA`
   resource boundary.
2. Registration once, immediately after `buildSSA`, in a Slice 1 pass bundle (the production
   bundle is Slice 0 only, `Driver.production`). Also release on the generated fragment, with
   `BIR.WF` and `firstUnsupported = none` through `buildBIR` proved rather than controlled, and
   receipt replay bound to the ordered endpoints. `ZSTErasure/Projection.pass_buildBIR` proves
   `BIR.WF` on release at the existing frame-slot boundary.
-/

namespace Concrete.SSA.ZSTErasure

open ConcreteSpec.Core ConcreteSpec.StageInterface Concrete.Interfaces

variable {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
  {profile : Profile}

/-- The whole-root move link of one operation, between a root and a register. -/
def link : SSAOp lang → Option (PlaceId × Nat)
  | .synthetic _ (.load .move token ⟨root, []⟩) => some (root, token.id)
  | .located _ (.assign ⟨root, []⟩ (.value token)) => some (root, token.id)
  | _ => none

/-- Every whole-root move link of a CFG, in block and body order. -/
def links (graph : SSAGraph lang) : List (PlaceId × Nat) :=
  graph.blocks.toList.flatMap fun block => block.body.filterMap link

/-- One round of closure: add every register linked to a member root, then every candidate root
linked to a member register. -/
def closeStep (candidates : List PlaceId) (links : List (PlaceId × Nat))
    (members : List PlaceId × List Nat) : List PlaceId × List Nat :=
  let values := links.foldl (fun values (root, token) =>
    if members.1.contains root && !values.contains token then values ++ [token] else values) members.2
  let roots := links.foldl (fun roots (root, token) =>
    if values.contains token && candidates.contains root && !roots.contains root then roots ++ [root]
    else roots) members.1
  (roots, values)

/-- Close `members` under `links`, for at most `fuel` rounds. Each round that changes the
members adds one of the finitely many linked roots or registers. -/
def close (candidates : List PlaceId) (links : List (PlaceId × Nat)) :
    Nat → List PlaceId × List Nat → List PlaceId × List Nat
  | 0, members => members
  | fuel + 1, members =>
    let next := closeStep candidates links members
    if next.1.length == members.1.length && next.2.length == members.2.length then members
    else close candidates links fuel next

/-- Propagate claimed block typestates from the worklist `work`, for at most `fuel` blocks. A
block whose replay fails stops the propagation; the checker then refuses the component. -/
def propagate (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (ty : language.operands.Ty) (component : ZSTComponent)
    (graph : SSAGraph lang) :
    Nat → List BlockId → AList BlockId ZSTTypestate → AList BlockId ZSTTypestate
  | 0, _, states => states
  | _, [], states => states
  | fuel + 1, id :: work, states =>
    match AList.lookup states id, graph.blocks.toList.find? (·.id == id) with
    | some state, some block =>
      match zstReplay language env ty component state block.body with
      | none => states
      | some final =>
        let (states, fresh) := (block.ending.successors.map CFGEdge.target).foldl
          (fun (states, fresh) target =>
            match AList.lookup states target with
            | some _ => (states, fresh)
            | none => (states ++ [(target, final)], fresh ++ [target])) (states, [])
        propagate language env ty component graph fuel (work ++ fresh) states
    | _, _ => states

/-- The candidate components of one function. -/
def functionCandidates (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (env : Declarations) (layouts : Option (AList PlaceId Layout)) (fn : FnId)
    (locals : LocalTypes language.operands.Ty) (graph : SSAGraph lang) : List ZSTComponent :=
  let candidates := (List.map Prod.fst locals).filter fun root =>
    (ZSTComponent.rootLayout layouts root).any (·.size == 0)
  let moves := links graph
  let groups := candidates.foldl (fun groups seed =>
    if groups.any (·.1.contains seed) then groups
    else groups ++ [close candidates moves (2 * moves.length + 1) ([seed], [])]) []
  groups.filterMap fun (roots, values) => do
    let shape : ZSTComponent := ⟨fn, roots, values, []⟩
    let ty ← shape.typeIn locals
    let initial := ZSTTypestate.initial shape
    some { shape with
      blockStates := propagate language env ty shape graph (graph.blocks.size + 1)
        [graph.entry] [(graph.entry, initial)] }

/-- Every proposed component of every function of `ir`, before the component check. -/
def candidates (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : List ZSTComponent :=
  ir.functions.flatMap fun (fn, locals, graph) =>
    functionCandidates language ir.declarations (AList.lookup ir.layouts fn) fn locals graph

/-- **Candidate discovery**: the proposed components of `ir` that pass the component check. A
root whose uses are not those of a zero-sized token is left in place. The certificate as a whole
is still decided by `checkZST`. -/
def discover (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    (ir : SSA lang profile) : List ZSTComponent :=
  (candidates language ir).filter (checkZSTComponent language ir)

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

/-- **The zero-sized representation pass.** It proposes a certificate, projects along it, and
releases the projection only when the certificate, the output's formation and the account all
check; otherwise it declines, and the registered adapter keeps its input. -/
def pass (language : CoreLanguage) {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} : IRPass lang profile .ssa := fun input =>
  let certificate := discover language input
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

/-- What a released projection satisfies: it is the projection along a valid certificate, it is
well formed, it keeps the project, entry and declarations, it invents no mutable local, and the
witness accounts for every occurrence. `ZSTErasure/Simulation.pass_postLang` adds the
execution refinement. -/
theorem pass_sound {language : CoreLanguage} {lang : LoweringLanguage language.operands.Ty}
    {profile : Profile} {input output : SSA lang profile} {witness : Account}
    (released : pass language (lang := lang) (profile := profile) input = some (output, witness)) :
    ZSTValid language input (discover language input) ∧
      output = erase (discover language input) input ∧
      SSA.WF (language := language) output ∧
      output.project = input.project ∧ output.entry = input.entry ∧
      output.declarations = input.declarations ∧
      (∀ fn roots, (fn, roots) ∈ output.mutableLocals →
        ∀ root ∈ roots, ∃ srcRoots, (fn, srcRoots) ∈ input.mutableLocals ∧ root ∈ srcRoots) ∧
      AccountsForLang (language := language) (point := .ssa) input output witness := by
  unfold pass at released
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
