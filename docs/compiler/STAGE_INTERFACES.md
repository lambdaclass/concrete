# Stage interfaces

The frozen inventory pins 22 files byte for byte across three layers:

- **Spec, grammar and verifier leaves (11):** [spec carriers](../../ConcreteSpec/StageInterface.lean),
  [canonical A-normal syntax](../../ConcreteSpec/Spec/Slice0Syntax.lean),
  [LL(1) definitions](../../ConcreteSpec/Spec/LL1.lean),
  [verifier word machine](../../ConcreteSpec/Spec/VerifyMachine.lean),
  [grammar vocabulary](../../ConcreteSpec/Spec/GrammarVocab.lean),
  [shared grammar data](../../ConcreteSpec/Spec/GrammarData.lean),
  [table verifier](../../ConcreteSpec/Spec/TableVerifier.lean),
  [stage grammar core](../../ConcreteSpec/StageGrammarCore.lean),
  [early proposal table](../../ConcreteSpec/Spec/EarlyProposal.lean),
  [slice grammar selector](../../ConcreteSpec/Spec/SliceGrammar.lean), and
  [stage grammar](../../ConcreteSpec/StageGrammar.lean).
- **Compiler contract and backend leaves (5):** [compiler contracts](../../Concrete/Contracts.lean),
  [backend observation adapter](../../Concrete/Backend/Observation.lean),
  [backend runtime renderer](../../Concrete/Backend/Runtime.lean),
  [LLVM IR carriers](../../Concrete/Backend/LLVMIR.lean), and
  [LCB job builder](../../Concrete/Backend/LCBJob.lean).
- **Compiler interface modules (6):** [behavior refinement](../../Concrete/Interfaces/Behavior.lean),
  [compiler carriers](../../Concrete/Interfaces/Carriers.lean),
  [edge propositions](../../Concrete/Interfaces/Contracts.lean),
  [register formation and occurrence accounting](../../Concrete/Interfaces/Formation.lean),
  [executable signatures and registry](../../Concrete/Interfaces/Pipeline.lean), and
  [reference elaboration](../../Concrete/Interfaces/SurfaceElaboration.lean).

The root check compares their exact SHA-256 digests with the [recorded manifest](../../scripts/checks/lib/stage_interfaces.sha256). Changing a frozen declaration takes a new interface round or a [reseal](#reseal-procedure). Proof modules under `ConcreteSpec/Proofs/` close proof-irrelevant obligations without altering the frozen executable surface, and the frozen interface layer carries zero provisional `Concrete/BIR.lean` imports. The data modules can be imported by both a pass and its caller without importing the pass implementation.

## Source → Tokens

Fix (f) owns the lossless scanner. `Source` carries the admitted project, entry-file ID and active slice. `TokenStream` retains typed decoded tokens, including string bytes, byte literals and label names, plus each exact spelling and the bytes and spans of leading and EOF trivia. The spec reconstructs ordered, contiguous pieces from the retained bytes and checks their file and coordinates. `Lexes` compares the result with the whole entry file and establishes the parser-view invariant. It applies the proved lossless lexical reference to the reconstructed bytes and compares each decoded token and trivia boundary. Malformed input and resource limits have separate typed refusals. Migrate `Lex.lex` and its correctness proof to the retained stream and prove agreement on its parser view.

## Tokens → AST

The registry selects the grammar, verification inputs, parser, language and elaborator from the slice through the closed selector family (`sliceGrammar`, `sliceVerifierInputs`, `sliceParser`, `sliceLanguage`, `elaborate`). `sliceVerifierInputs` bundles the verifier, the proposal and the checked engine that `sliceParser` runs. The 78-production shared early grammar (`EarlyProposal`, `SliceGrammar`, `TableVerifier`, `VerifyMachine`, `StageGrammarCore`, `StageGrammar`) replaces the bootstrap table with a fixed word-machine verifier and kernel proofs of acceptance and exact row identity. The AST is indexed by the start symbol, and first-order actions construct the shared syntax tree from retained token payloads and coordinates. The verifier runs a closed word machine over proposal memory and certifies the exact dense prediction table used by the parser, with word-operation and memory budgets bounded by a fixed multiplier of grammar positions times the exact number of lookahead columns. The boundary validates file IDs, ranges and exact starting coordinates in one pass over project bytes and tokens (`ParserView.validateCoordinates` / `invalidLocation`), refusing coordinate-invalid streams with `.invalidStream` before grammar execution.

The parser executes the frozen cursor machine with indexed lookups and first-order typed constructor actions, counting visits and action constructors on the same execution that returns the result and anchoring EOF diagnostics at `eofFileSpan`. A stage proof establishes completion within the linear token budget, including on refusal. `ParseCursor` tracks the whole-stream least admitting slice (`required`) separately from the write-once `firstUnsupportedHit` span and cause: malformed syntax, unexpected end and trailing tokens fail under `Parsed@1` ahead of slice eligibility, while a syntactically complete stream outside the active slice fails at `firstUnsupportedHit` under `AdmittedProduction@3` or `DecimalLiteral@1` (first violation in source order within the parser stage) while reporting the least slice admitting the full stream. Authoritative single-pass CST decoders (`decodeSurface0` / `Elab.surfaceProgram` and `decodeSurface1`) decode the start-symbol tree directly into located surface syntax, including `Surface0.Program.closeBrace`, retiring handwritten tables and secondary refusal parsers. The scalar driver parser `Parse.parseForDriver` parses strictly through `Lex.lexStream` → `sliceParser slice0` → `Elab.surfaceProgram` (`Concrete/Parse.lean`), with `Parse.driver_registry_parse_parity` and `Parse.parseStream_derives` proving exact driver-to-registry agreement (including rule revision alignment in `Concrete/Refusal.lean`) and `Surface0.Derives` soundness. The registered output and elaborator input share `Parsed.ElaborationDomain`, and every successful handoff satisfies `AdmissionInput.Ready` in the issuing project.

## AST → Core → admitted Core

### ISS-0118, interface revision round 5

For Slice 0, the registered elaborator decodes the grammar tree directly into the project and located surface program carried by `AdmissionInput.pending`, including `Surface0.Program.closeBrace` for empty-body and fallthrough locations. The contract requires that exact program. An unbound name and an unsupported entry name cross this boundary with their source coordinates. Refusal precedence is strictly [stage order, first violation in source order within a stage](../decisions.md#decided-2026-11-28-refusal-precedence): lexer (`Lexed@2`), then stream coordinate validation, then parser (`Parsed@1`, then earliest `AdmittedProduction@3` or `DecimalLiteral@1` on a complete parse), then left-to-right surface preparation (`prepareSurface0`, checking entry name and each reachable binding/return statement in source order without cross-phase Core lookahead), then Core static checking (`CoreInput.checkStatic`). In `return 42; let Option: u8 = 1;` surface preparation reports the unreachable statement at `let`. In `return ; @ }` lexing wins at `@` under `Lexed@2`; in `return missing }` parsing wins at `}` under `Parsed@1`; in `let Option {} = 1; return 0;` parsing classifies the complete stream under `AdmittedProduction@3`. `Concrete/Refusal.lean` transports every typed `ParseRefusal` into the driver's refusal vocabulary while preserving the exact registered rule revision (`Parsed@1`, `AdmittedProduction@3`, `DecimalLiteral@1`) and primary `FileSpan`.

`SurfacePreparation.prepareSurface0` resolves local names to fresh IDs and preserves locations during A-normalization. Both routes need a supported entry, a straight-line body with a final return, named destinations, resolvable reads and operands representable in Slice 0 Core. Both routes enforce source binder availability, uniqueness and the expected-type literal rule before elaboration erases the spelling. Preparation and the registered `Slice0Rules.UnreservedLocal` rule (revision 2) share the ballot’s `Surface0.UnreservedLocalName` predicate for the entry point, builtin types and intrinsics.

Slice 0 source execution takes small steps over the surface AST. Evaluation contexts order
the two operands, extend the environment after a successful binding RHS, and carry execution
to the first trap or return. The adequacy theorem relates this execution to `Slice0Source.run`.
`Concrete.prepareSurface0_refines` proves source safety and hosted behavioral refinement for the
exact prepared payload once it satisfies `CoreInput.UncheckedWF`. Source diagnostic slots are
defined on the AST and realized by preparation. The proof preserves the trap's exact site ID,
file, line, column and cumulative stderr bytes through the shared renderer.

`Concrete.registeredSlice0Parsed_refines` derives that guarantee from the registered
parse tree and the successful elaboration, eligibility and typing outputs.
`Concrete.registeredSlice0ParsedAdmitted_refines` gives the same guarantee on the
checked route for the Core that registered admission accepts.
`Concrete.Slice0EndToEnd.registered_refines` composes both routes with the downstream
stages ([composition](#composition-after-r-0743-steps-6-and-7)). The registered
controls cover static refusal, reversed operands, an overflow check removed from
produced Core and a miswired elaborator.
[Source-to-Core refinement](../../Concrete/SourceCoreRefinement.lean) ·
[Frontend controls](../../ConcreteChecks/StageInterfaces/Frontend/SourceCore.lean)

Every successful preparation of pending Slice 0 source produces an in-fragment Core payload in either mode. The eligibility proof uses this preparation theorem. For pending source, readiness requires well-formed prepared Core on success and project-bound diagnostic spans on refusal. Callers supplying Core directly must provide well-formed, in-fragment Core. The surface allocator proves that each binder it issues differs from every variable below its current counter.

Both modes refuse `let main: u8 = 42; return main;` under `UnreservedLocal@2` at the binder. The registered Core refusal derives its rule from its checker reason, slice and terminator. The unchecked eligibility edge must return the exact `RefusalCause` computed by preparation. The diagnostic matches a candidate rule precisely when its name and revision equal the citation carried by that cause. The driver, its handoff and the independent frontend judgment all retain the static source obligations. For Core supplied directly, the registry checks freshness of the actual Core identifiers.

Registered admission carries a proof indexed by the registry’s slice. An input from a different slice receives the expected and actual slice in a mismatch diagnostic. The registered unchecked typing entry runs the spec checker with runtime arithmetic checks. Its validation theorem proves that it returns the identical input with the full unchecked invariant or cites the static rule that failed. [Registered typing entry](../../Concrete/Interfaces/Pipeline.lean)

The Core payload stores the canonical located syntax of an early straight-line fragment or a general integrated machine program. From the first constructor, `AdmissionView.program` supplies the shared checker syntax and `AdmissionView.execution` builds the executable body, declarations and origins. This avoids a reverse translation that would lose declaration spans. Slice 0 erases locations and calls the spec’s existing `Slice0.toCore` conversion. The view retains the span of each addition operand, the operator, each binder, the returned value and the full return statement. Synthetic machine destinations lie above every source variable in destinations, RHS reads and the terminator, including reads of unbound variables in refused programs. `Represents` requires equality to the exact payload. `decode_iff` and `AdmissionView.unique` establish that decoding succeeds exactly for this relation and that one input determines every position and diagnostic span. The fragment covers Slices 0 and 1. General machine payloads in these slices receive `.outsideFragment`; Slice 2 and later receive `.unsupportedSlice` until their CFG admission judgment is supplied. A later slice can judge the integrated program directly.

Fix (d) supplies the location and provenance rules. Semantic identities are spec `Var`, `PlaceId` and declaration IDs. An `Origin` contains a run-local operation ID, file-scoped lexical span and persistent evidence key. C9 assigns source bindings their names and counts unnamed A-normal temporaries among their eligible siblings using the spec’s per-parent key traversal. A file span resolves against exact bytes in the admitted project and agrees with the spec span judgment. A backend table index is a separate type, allocated only at BIR formation. R-0709 is represented by the project admission invariant.

Fix (c)'s `Admission.checkInput` runs the shared traversal on the decoded input. The dependent batch certifies acceptance and independent typing. A Core refusal requires non-acceptance, the exact typed result of that traversal and its canonical rendering. An out-of-range Slice 0 literal uses `LiteralTyped` at the offending operand, including either side of an addition. An unused or live linear local has the terminator as primary and its declaration as a related span. Structural decoding, missing-location and evidence-encoding failures have explicit execution outcomes. Only justified language diagnostics satisfy the registered refusal contract on its domain.

The batch encoder validates an ordered subset of the issued evidence entries, including the empty subset, and maps each statement to its operation, stable key and ordered safety operands. `ConcreteSpec.Admission.DischargeTransfer` is the remaining (c)/(e) proof that the issued straight-line safety fact holds at every matching reachable integrated machine state. At cutover (c) must prove that all well-formed fragment inputs render and encode, consume each evidence entry once at Core → MIR, and remove the pre-cutover compiler token path. The straight-line execution correspondence for both current slices is proved below. Fix (e) owns the integrated instance for later fragments. Fix (a) must validate and select the actual checked and unchecked production pass bundles for each backend. The registered literal-return control already runs `Admission.checkInput` on the checked route.

## Admitted Core → MIR

Fix (c) owns evidence validation and consumption and the empty-evidence entry. Fix (b) owns the typed MIR instruction semantics. Fix (d) owns operation origin transport. `MIR` carries typed places, copy/move reads and explicit lifetime and control transfers. `LowersCore` ties removed checks to exact validated evidence entries and checks every emitted occurrence against the source condition inventory, indexed operator or exact callee, and ordered typed operand identities. Core calls and primitives take atomic typed reads that cannot trap on operand evaluation. A checked argument computation runs in its own Core operation before the call, with its own origin and result local. MIR checks its evidence at that operation and the call reads the result local. A residual condition is part of the same MIR instruction as the operation it guards and traps at its origin on failure. CFG edges enter blocks, so they cannot enter an instruction after its checks. Each supplied evidence entry matches exactly one emitted occurrence. An unconditional abort cannot supply an evidence condition.

`CoreInput.UncheckedWF` requires project and machine well-formedness, independent value typing, and the spec’s ownership judgment on the represented program, starting from an empty context. Both routes use the same statement and terminator rules. Q9.1 requires fresh binders (`Fresh`, `PatFresh`). OWN-1 checks the read mode, liveness and context update (`UseAtom`, `Uses`). OWN-2 checks at return that every linear binding has been consumed (`ConcreteSpec.Discharged`). OWN-5 requires each binding to be used and permits a wildcard only for a Copy type (`StmtOkWith.letWild`). Destructuring retains its pattern obligations, and an explicit abort uses `AbortReady`. Checked acceptance adds the arithmetic evidence obligation and validates the supplied evidence. On the unchecked route only arithmetic safety moves to runtime. `LowersUnchecked` requires the shared invariant and an empty evidence list, so every arithmetic check remains attached to its operation. [Spec judgments](../../ConcreteSpec/Spec/Slice1Ownership.lean) · [Core boundary](../../ConcreteSpec/StageInterface.lean) · [Lowering contract](../../Concrete/Interfaces/Contracts.lean)

`unchecked_programSafe` proves that every reachable configuration of an eligible input can step or has a defined hosted result. `unchecked_agreement` also proves that execution from the Core entry has exactly one observable result and that it agrees with the straight-line evaluator at fuel equal to the statement count plus one. A return supplies the same exit byte, arithmetic overflow traps at the executing operation’s source site, and explicit abort retains its site. The proof covers every eligible input in Slices 0 and 1. Its corollary `lowered_observations` gives MIR safety and preservation of every observable MIR result from `LowersUnchecked` alone. The controls reject the reviewed ownership and freshness violations for every candidate MIR, observe exit 7 from the MIR entry, and observe the residual overflow of `255 + 1` at its source operator. [Execution agreement](../../Concrete/IntegratedCore/Agreement.lean) · [Boundary controls](../../Concrete/IntegratedCore/Controls.lean)

Both lowering routes preserve origins and compare the fixed Core and MIR executions on the exact input and emitted graph. `PreservesOwnerMutability` reads the Core binders that each MIR root retains from the binding occurrences (`retainedOwners`). The `i`-th Core parameter is retained by the root of the `i`-th MIR entry-block parameter. A binder that a Core function binds at a site is retained by the root that MIR instructions of the same function located at that site bind; block and instruction order are not read. `Concrete.Interfaces.OwnersResolved` requires the occurrences to be exact: one entry parameter per Core parameter, at most one root per binding site, at most one binder per root, and a declared root for every mutable binder. Both lowering contracts match each declared root’s mutability to the one binder it retains and require a local declaration for every mutable root. A root that retains no binder is synthetic and immutable. The correspondence is fixed by the binding occurrences, so a lowering may number its roots freely. [Owner correspondence](../../Concrete/Core/OwnerCorrespondence.lean) Block control boundaries carry origins for returns and other operations that emit no instruction. The boundary metadata cannot satisfy a required MIR check or replace a trap terminator. Replace the linear `MIR.Program` and its token-bearing operators.

## MIR → Memory

Fix (b) owns the CFG substrate and direct lowering to `Memory`. Both graphs use the same
block and terminator families and check the types of block arguments. The integrated spec
determines layouts, literal and operation values, field projections and aggregate codecs.
Core literal operands have a profile-independent byte encoding. MIR/Memory operand reads call `CoreLanguage.literal`. Materialized scalar storage reads use the selected target's `Hybrid.decode`. For the Core bytes `fe ff`, an i16 literal is −2 under either byte order. The materialized load resolves the backing range and reads those two initialized bytes as −257 at the big-endian spec target.

Core execution, MIR, Memory, SSA and BIR carry the same qualified declaration environment. Independent typing establishes the spec's `DeclsOk`; each lowering contract preserves the exact declarations. Layout, active fields and operation semantics consult that environment. A declared empty linear nominal has size zero and alignment one, the identity for maximum field alignment under foundation C3. It has a logical value and ownership lifetime even without a backing block. Memory lowering queries each materialized root in the MIR declaration environment and carries those declarations into the placed graph. Under ISS-0125, `Layout.WellFormed` enforces the strict alignment ceiling (`align < target.addressCeiling`), relative alignment and containment at every field edge, and pairwise disjointness of sibling fields (`Layout.fields_disjoint`). A missing layout or one that fails `Layout.WellFormed` for the physical target produces `MissingLayout`. The controls execute construction and consuming destructure, then try to read the consumed value.

Each reachable
projection must execute the instruction fetched at its program counter. Calls push the
caller’s resume point, destination and suspended locals. Return evaluates the callee operand,
ends its frame’s lifetimes and writes the result in the restored caller. Hosted observations
use the fetched return operand or trap kind and origin. The trace records spec operation
effects and the fetched trap’s diagnostic bytes.

The logical MIR evaluator holds roots as logical values. Both IRs retain residual operation
and call checks and evaluate them before performing the instruction. For a safe MIR input, the lowering's
checkpoint simulation ([`Memory.CheckpointRefinement`](../../Concrete/Memory/Checkpoint.lean), a proof
technique of the lowering, not part of `LowersMemory`) relates reachable activations, including suspended callers, to virtual values or live
backing ranges and initialized bytes. Under ISS-0125, `CoreLanguage.preservesResidentHandles` requires every spec operation transition to preserve resident allocated handles (base address, size, alignment and liveness) across both active and suspended frames, ensuring an operation cannot silently deallocate or relocate backing storage beneath a resident handle. Target steps and terminal matches extend a related source execution, checking
representation at each intermediate source state. The source path can follow the
allocation decisions already made by the target. A target step that makes no
source progress decreases a natural-valued rank. Complete behavior refinement
independently requires a matching source execution for any target divergence.

A fresh nonempty materialized lifetime can end execution with the typed
`resourceExhausted` observation when no target space and base can hold its layout.
This rule covers explicit begins and the parameter writes inside calls, returns,
edge transfers and destructuring. A compound transfer exhausts when no joint allocation fits its distinct fresh
nonempty materialized roots and all of its writes succeed at one widened address
ceiling. Allocation, stores and readback share that ceiling, including empty
runs at a one-past address. The handoff checks each declared layout against
the physical target. An invalid write anywhere in the transfer prevents exhaustion.
Memory, SSA and BIR retain the original PC, bytes, effects and ownership on exhaustion.
`LowersMemory` states the static Memory facts and behavior refinement. It matches ordinary
terminal results and their traces, reflects divergence, and requires progress on a safe MIR
input. Representation at checkpoints is not part of the contract: the reachable-state
corollaries (`lowerMemory_reachable_represents_resident`) take it from the lowering.
The separate `Concrete.toml` memory-bound proof must exclude reachable exhaustion
to recover strict matching of every terminal result.

Address operands name typed places explicitly. Physical execution resolves a live,
initialized materialized place through its recorded range and passes that range, byte
memory and ownership state to the spec operation transition. Both executions assign the
same fresh logical provenance on first address use during a lifetime and keep it across
calls. MIR uses the logical provenance and field path. The Memory simulation matches
abstract ownership and checks stored-value correspondence using the live backing ranges
of all related activations. Operations receive escaped logical values by provenance and
apply indirect writes to the owning activation, including suspended callers. Physical
operations use byte memory for nonempty roots. A zero-byte address carries its provenance
and field path without requiring a byte block. Zero-byte roots keep a logical value for
direct and indirect reads and writes. Each activation tracks the moved subtrees
of its initialized roots. A projected move leaves disjoint fields available and
blocks reads of the moved subtree or an ancestor containing it. An exact field
write can fill a moved subtree or replace its parent once the remaining active fields can be discarded. Coverage compares only present fields of the logical variant. Ending a partially moved root checks that all
remaining active fields can be discarded and that every loan of the root has ended. A direct owner write requires the same whole-root loan exclusion. A direct Copy read permits shared loans and excludes mutable loans. MIR and Memory use the same masks,
and the representation checkpoint compares initialized subtrees across frames.
Before any slice introduces borrows, close ISS-0116. Establish each owner's
spec ownership slot at binding with its declared mutability and prove in Lean
that every shared-interpreter step preserves equality with, or refinement of,
the `Own` spec state. The required control reaches the first mutable borrow
through normal execution and checks that it succeeds for a mutable `u8` owner
and is refused for an otherwise identical immutable owner. Slice 0 has no
borrows.

Replace the erase-to-MIR `Memory.lower` and `Memory.run` proof path.

## Memory → SSA

`SSA` and `BIR` share one register instruction carrier,
`SSAOp lang = RegOp (SSAInst lang) (SyntheticInst lang)`.
Located operations carry an `Origin`. Typed destinations can define a register or
write a materialized place. Synthetic loads carry a read mode, and synthetic
transfers write materialized parameters as a group. Both graphs have typed
block parameters. Their `RegView` uses a Memory metadata view with empty
block bodies and a separate table of decoded register bodies. `SSA.Execution`
and `BIR.Execution` run the same register semantics on that view. Register
storage starts above the physical roots used by the function, and an
exhausting step rolls back partial state changes.
[Carriers](../../Concrete/Interfaces/Carriers.lean) · [Register semantics](../../Concrete/Interfaces/Contracts.lean)

The reference producer gives each function a fresh call-entry prologue with
the original Memory entry parameter types. It initializes materialized
parameters in a grouped transfer and forwards virtual parameters in
declaration order to the mapped entry head. Memory CFG edges targeting
entry reach that head through their own edge blocks. Edge blocks evaluate
their selected arguments, perform grouped materialized parameter writes
that can start dead parameters or update live ones, and forward the
resulting virtual values as block arguments.
[Reference lowering](../../Concrete/Memory/ReferenceSSA.lean) · [Entry re-entry control](../../ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean) · [Materialized jump control](../../ConcreteChecks/StageInterfaces/Memory/MaterializedJump.lean)

`BuildsSSA` preserves the project, entry, layouts, signatures and
declarations, and requires behavioral refinement on safe Memory inputs.
`PreservesOrigins` requires membership in both directions between the
source and target origin inventories. These include located operations,
terminators and boundary origins. A source instruction lowered entirely
to synthetic glue has its origin retained at a boundary. Occurrence
enumeration skips synthetic operations and retains the actual body indices
of located operations. The registry also requires the SSA mutable-root
table to equal Memory's materialized mutable-root table.
[SSA contract](../../Concrete/Interfaces/Contracts.lean) · [Occurrence enumeration](../../Concrete/Interfaces/Carriers.lean) · [Registry](../../Concrete/Interfaces/Pipeline.lean)

`ResidualAddsMatch` (K7) uses a finite list of source and target occurrence
pairs with duplicate-free projections. Each residual Memory plain add
pairs with a located SSA `addWithOverflow` of the same function, width
and origin whose result and flag destinations are disjoint. Two residual
adds at one origin still need two such instructions. Every SSA
`addWithOverflow` pairs in the same way with a residual add or a Memory
`addWithOverflow`. Each plain SSA add pairs with a non-residual Memory
add of the same function, type and origin. How the flag guards the
overflow trap is not part of the contract: the trap's behavior is part
of the refinement, and the exact guard shape (an empty overflow trap
block at that origin on the flag edge, the result passed to the
continuation as a block parameter) belongs to the Memory → SSA
validator (`ResidualAddsGuarded`). Operand identity is part of the
refinement obligation.
[Checked-add contract](../../Concrete/Interfaces/Contracts.lean) · [Validator guard shape](../../Concrete/Memory/CheckedAddGuard.lean) · [Checked-add controls](../../ConcreteChecks/StageInterfaces/CheckedAddControls.lean)

The shared declarative `RegisterFormation` checks function-wide register
definition uniqueness, typed and dominating uses, layouts and place
validity, including synthetic loads and transfers. Paired overflow
destinations must be disjoint. Formation bans residual checks on located
operations and calls (the residual-disposition conjunct of `ssaOpLocalOk`). `RegView.ViewWF` checks Memory metadata formation,
the body keys, and body formation, including bound origins, operation
and call signatures, and transfer argument types. `SSA.WF` requires both
formation and view well-formedness. The executable formation checker
and its correspondence theorem live in the unsealed validation module.
[Formation](../../Concrete/Interfaces/Formation.lean) · [Handoff invariants](../../Concrete/Interfaces/Pipeline.lean) · [Executable checker](../../Concrete/Validation/RegisterFormation.lean)

### SSA preflights and refusals

For ISS-0145, the sealed `Concrete/Interfaces/Pipeline.lean` defines
`Memory.VirtualRootsCopy` and adds it as the final conjunct of
`Memory.PromotionWF`. It reads each virtual root's class and declared type
through `classAt` and `rootType`, the lookups execution uses. Under
`TablesWF` this agrees with the membership reading
(`virtualRootsCopy_iff_mem`). This applies to the MIR promotion view and the
Memory-to-SSA input invariant. Early MIR and Memory producers establish
the conjunct from their scalar classification. The SSA entry point uses
the same executable check as `checkPromotion` and reports a program
validation failure for a non-Copy virtual root. The guard also applies to raw
registered runs. ISS-0147 tracks metering the guard under `Profile.maxSSAWork`.
Materialized destinations can still use non-Copy registers as temporary
operands and parameters.
[Promotion judgment](../../Concrete/Interfaces/Pipeline.lean#L496) · [Executable admission](../../Concrete/Memory.lean#L296)

Step 2 seals the `buildSSA` resource refusal clause. It requires
`Profile.maxSSAWork` revision 1, the profile limit and a measurement above
that limit. The outcome is `.incomplete`, exit 2.

The reference producer runs the renaming checker on its emitted SSA using
entry witnesses from its allocation plans. A successful `checkRenaming`
supplies `StaticFacts`, `ProgramRenaming` for the checked blocks, and the
checked prologue for each source function. The block evidence covers
preserved boundary origins, instruction segments, terminators and edges.
The checker checks source and target block IDs once per function and
threads a duplicate-free list of overflow trap blocks through its walk.
The overflow proof follows the branch to its fetched trap and checks the
trap kind, origin, and empty parameters and body. Those local facts suffice
for the semantics of that branch. The seen list also enforces the producer's
one-trap-per-guard allocation. The reused-trap control keeps the same origin
and fails at the second guard's freshness check.
`ssaRenaming_refines` uses the checked evidence and the Memory handoff
invariant to prove whole-program behavior refinement for a successful
`buildSSA` result. The simulation replays the source instruction and uses
the checked destination and shared backing for its writes.
[Whole-program proof](../../Concrete/Memory/SSARenamingSim/Program.lean)
[Checker and soundness](../../Concrete/Memory/SSARenamingCheck/Program.lean) · [Producer connection](../../Concrete/Memory/ReferenceSSAValidation.lean)

`buildSSA` spends `Profile.maxSSAWork` on the checker and reports the first
excess attempt as `measured = limit + 1`. The work-limit fixture uses the
registered producer and changes only the profile limit. Only the renaming
checker (`checkProducerRenaming`) is metered. The steps that run before it are
outside the budget and the metering audit: the Copy-only admission
(`checkVirtualRootsCopy`, ISS-0147), the residual-check and lifetime preflights
(`preflightResidualChecks`, `preflightLifetimes`), lowering
(`Register.lowerFunctions`, `Register.candidate`) and the `SSA.checkHandoff`
formation check (ISS-0154). This budget counts
validator checks and traversed rows, including graph reachability, candidate
comparisons in checked-add matching, and key uniqueness checks. The
checker computes the ordered read facts and their binding closures once per
function. Block projections equal the sealed `incomingBindings` definition.
Entry checks, edge slots, and edge captures all use that table. The registered
checker also uses it to reconstruct the producer's allocation witness.
Candidate construction shares its own table before register formation.
The checker meters the worklist, binding-event collection, and residual-support
preflight. Add-shape extraction meters instruction enumeration, source
classification, guard searches and type comparisons, and pair projections.
Its metered interpretation carries an equality to the specification result.
[Refusal clause](../../Concrete/Interfaces/Pipeline.lean) · [Registered budget control](../../ConcreteChecks/StageInterfaces/Memory/WorkLimit.lean) · [Metered binding analysis](../../Concrete/Memory/SSARenamingCheck/Incoming.lean)


Structural comparisons charge list rows, identifier paths, literal encodings,
origins, and the bit widths of natural-number fields. The binary key encoder
reserves work per 32-bit word before processing a wide identifier. It emits a
marker and 32 payload bits per full word, with a short encoding for the final
word. The numeric control places the same 6,001-bit layout size
in both headers of a registered producer pair and checks the exact additional
charge.

The producer's check (`checkProducerRenaming`) does not compare the two
carriers' projects. The producer copies the memory carrier's project into its
output (`Register.candidate`), and `ReferenceSSA.buildSSAImage` passes that
identity (`rfl`) to the check. The check therefore neither reads nor charges
the source text, and its work does not grow with source bytes or comments
(audit 2026-12-11, N4). The check of two independently given carriers
(`checkRenaming`) compares the projects in `SSAStaticCheck.checkProjectMetered`.
It charges one tick per file row and per path and source byte, in constant stack.

The metering audit follows project and toolchain dependencies from both
checker entry points and inspects executable callbacks supplied to the metered
primitives. Its world is closed: each constant a root reaches is a scanned
definition (project code, a match or no-confusion auxiliary, a projection
function, or a reviewed toolchain definition), a reviewed primitive, a
constructor, a type former or a non-recursive case analysis. Anything else is
reported, including `opaque` and `partial` constants, `while` and `repeat`
loops, natively implemented constants not on the reviewed list, axioms and
unlisted toolchain definitions. It also reports named collection operations,
recursive eliminators, equality dictionaries for recursive data, direct Nat
Boolean equality and String equality on those paths. Instance and typeclass
arguments are scanned like other arguments; a metered equality pays only for a
dictionary built from reviewed instances whose `EqualityWork` it charges. A
budgeted action (`WorkM` or `CheckM`) held as data is reported: passed to a
constructor (a structure field, a pair, `Sigma`, a list, also partially applied
or through a `let`), to any callee at a parameter its own type declares as a
type variable or container (`WorkM.pure`, `CheckM.pure`, the `pure` of a
`WorkPlan`, a generic project helper), to a toolchain function other than a
monad runner or conditional, to a definition other than a reviewed primitive at
a parameter typed by its own monad parameter, or among the operands of a
delayed partial application; and so is any value whose type holds an action as
data (`Option (WorkM α)`, `Except ε (WorkM α)`, a list of checks), however it
is built, such as by mapping an action-returning function. A specification
action is strict, so one bound by a `let` or a closure parameter that some path
of its scope does not read is reported too: it must be run on every path or not
created. The code the audit reads is the code that runs: the case analysis and
projections of natively represented types (`Array`, `String`, `ByteArray` and
the like, which compile to a native conversion) are reported, and so are a
reviewed leaf, a per-site allowance or a budget wrapper the compiler replaces
through `@[csimp]` (except the toolchain's tail-recursive `List.append` and
`List.flatMap`, reviewed at their bounded allowances). The
trust ban refuses every `@[csimp]`, `@[implemented_by]` and `@[extern]` in the
three libraries outside a reviewed list, read from the environment. Where a
metered operation or constructor takes a specification function, the argument
goes unscanned only when that is mechanical: the compiler drops the parameter
at a saturated call (read from the compiled declaration), or the argument is a
literal lambda, a local or a partial application (whose operands are scanned).
At a constructor, the field's projection must be denied; at a reviewed
operation's parameter, that the operation does not run a delayed argument
unpaid rests on the operation's review, not on a mechanical check. Any other
argument there is computed, and scanned. Its exceptions name the declarations implementing metered
primitives, the listed checker loops and bounded constructor matches, runtime
operations that bypass logical recursion. The two binding-requirement
evaluators (the sealed specification and its evaluation from cached binding
rows) are admitted by data flow, not by their caller's name: each application's
query must be a projection of the value one of the reservations
(`reserveBlocks`, `reserveFirst`, `reserveCached`) returned to an enclosing
`bind`, so the evaluation runs only after that reservation succeeds. The audit
does not compare graph or cache arguments; the query's type does. A query is
indexed by the graph and `isCopy` its reservation charged for
(`BindingQuery graph isCopy`), and each evaluator takes a query with the
indices of the graph or cache it reads, so a query reserved on one graph, or
under one `isCopy`, and evaluated on another (not definitionally equal to it)
fails to elaborate
([controls](../../ConcreteChecks/SSARenaming/BindingQueryIndex.lean)). The
reservations' units are proved equal to the reference's
(`bindingRequirementsMetered_eq_first`, `bindingRequirementsMetered_eq_charged`).
The plants include a wrapper calling an unmetered helper in the Work module, a
recursive declaration nested under a reviewed name, a traversal bound by a
`let` in `do` and by a `have`, a cached evaluation made before its reservation
and after it for a query it did not return (the same evaluation of the returned
query passes), and, reached only through `candidates`, a `partial def`, `while`
and `repeat` loops, an `implemented_by` definition, an `opaque` constant, an
unlisted toolchain definition, a native allocator, unpaid equality
dictionaries, an inline instance dictionary, computed specification arguments
(`WorkPlan.mk`, `ProgramRenaming.mk`, `DistinctKey.mk`, a partial application of
a metered map, a search's acceptance test), held actions (a structure field,
`Sigma`, a constructor partially applied through `id` or a `let`, a held check,
an instance operand, generic project helpers, `WorkM.pure`, `CheckM.pure`, a
`WorkPlan` `pure`, an operand of a delayed partial application), containers of
actions built by `Option.map`, `Except.map` and `mapRows`, a strict action
dropped on one branch of an `if`, of a `match` or of a callee, case analysis and
projection of arrays and strings, and replaced instances, leaves, wrappers and
per-site allowances.

The audit's threat model is accidental unmetered work: what an honest writer of
the checker, of discovery or of the specification could write without noticing
that it is not paid for. It is tooling over reviewed sources, so a hole can
weaken the compiler's resource bound but cannot make a wrong theorem pass
(owner risk rule 2026-11-20). Constructions that are deliberately adversarial
under that model pass it, and are accepted and tracked as ISS-0175: a custom
`OfNat` instance at the numeral capacity of an empty array; an inline
`EqualityWork` that charges nothing, passed beside a reviewed equality
dictionary; an under-applied `Lean.Name.mkStrN`; work in a closed expression
whose projection the audit reduces (a constant cost, independent of the input);
extra arguments of an equality transport; calls through a function-valued root
parameter such as the carrier's operand evaluator; an instance in a tree of
instances whose value is a non-constructor constant application, or a
multi-field instance with a value parameter whose unselected fields do work
(only the selected field is scanned); and a `@[csimp]` attribute added in a
project module to a theorem declared outside the three libraries (the trust
ban selects `@[csimp]` entries by the theorem's module), with `Main.lean`,
outside the three libraries, checked for `@[implemented_by]` and `@[extern]`
only lexically.
The remaining budget is encapsulated: `SSARenamingCheck.CheckM` is a structure whose
constructor and state-passing field are private to the Work module, exposing only `Monad`,
`tick`, `chargeCount`, `reject`, the runner `CheckM.run` and `measured`, which runs a check whose
units and value a `Spends` proof pins and also returns the units it spent, passing on the budget
the check left. It has no state, exception or
control instance, so metered code cannot refund, refill or fork the budget by constructing a
check; the eliminators `CheckM.casesOn`, `rec` and `recOn` stay public, and the audit reports
them outside the Work module. The audit requires each reviewer reproducer (try/catch, `orElse`,
`tryFinally`, state `set`/`modifyGet`, dictionary extraction, state-polymorphic runners and
forgers) to fail to elaborate. Each budget wrapper has one pinned shape: a single `CheckM.run`
from its own `profile.maxSSAWork`, or, for the handed wrapper `candidates`, from its `remaining`
parameter, not under a lambda or `let`; any other run of a check,
including one in a closure called twice, one from an updated profile and a runner handed to
metered code, is reported.
[Audit](../../scripts/checks/compiler/ssa_metering.lean)

The default is a fixed 64,000,000 ticks. The 160-function benchmark uses
28,505,025 ticks and must stay within 48,000,000, leaving at least 25% headroom.
A project sets its limit with `[budgets] ssa-work-ticks` in the root `Concrete.toml`, an
integer from 1 through 9,223,372,036,854,775,807
([decision](../decisions.md#decided-2026-12-06-ssa-work-ticks)), beside the required pin
`language-rules-version = "0.1"` ([decision](../decisions.md#decided-2026-12-06-language-rules-pin)).
`concrete build` resolves the manifest once, before compilation (`Driver.Project.resolve`): it
selects the language-rules version and passes the effective limit (`Driver.ssaWorkOf`) to the
profile of both backends. A program over the limit ends `BACKEND-LIMIT` with status 2, naming the
attempted tick and the key. Certificates record the manifest's identity, the SHA-256 of its exact
bytes or `absent` (`Certificate.BuildIdentity.manifest`), the effective version
(`Certificate.BuildIdentity.languageRules`) and the limit (`ImageTheorem.Profile.maxSSAWork`), and
replay binds all three to the same resolver on the replayed manifest (`Certificate.ProjectMatches`).
The registered entry re-entry fixture
accepts at 12,819 ticks and reports the first excess attempt when limited
to 12,818. [Budget regression](../../scripts/checks/compiler/ssa_work_budget.sh)

The checker groups checked adds by function. It indexes per-local frame
lookups, CFG block lookups, and adjacency. Reachability follows indexed
outgoing edges and uses an indexed set to expand each visited node once.
The disconnected-CFG fallback skips nodes reachable from the entry. It
still computes reachability separately from unreachable nodes to recognize
the start of a disconnected strongly connected component.

The registered producer benchmark uses two diamonds and four live roots
per function. Chain measurements use one function with a live root.

| Family | Size | Checker ticks |
| --- | ---: | ---: |
| Functions | 4 | 373,571 |
| Functions | 32 | 4,587,347 |
| Functions | 64 | 9,975,788 |
| Functions | 128 | 21,960,289 |
| Functions | 160 | 28,505,025 |
| CFG chain | 32 | 41,364 |
| CFG chain | 64 | 88,005 |
| CFG chain | 128 | 191,286 |
| CFG chain | 256 | 418,279 |

The tick column and the 160-function figure above are generated by
`lake lean scripts/proofs/ssa_cert_bench.lean -- --run scripts/proofs/ssa_cert_bench.lean --write
docs/compiler/STAGE_INTERFACES.md`; `--check` in place of `--write` compares them.

[Benchmark](../../scripts/proofs/ssa-cert-bench.sh)

The reference producer runs `Memory.SSAResidualChecksSupported` across
all stored blocks. A residual check is supported only on a plain add with same-width integer
operands and result, no address operands, and residual overflow checks
with discriminator zero. Checks removed under evidence are permitted. The registry
admits the dedicated `.invalidInput ⟨Memory.SSAResidualChecksSupported, 1⟩`
refusal exactly when the predicate is false. Registered MIR-to-Memory
lowering establishes the predicate.
[Refusal contract](../../Concrete/Interfaces/Pipeline.lean) · [Coverage theorem](../../Concrete/Memory/ReferenceSSAResidualCoverage.lean) · [Classification decision](../decisions.md#decided-2026-12-03-unsupported-check-refusal)

The unsealed lifetime preflight then runs `SSALifetimes.check` on the
Memory CFG before promotion erases virtual lifetime markers. It tracks
root liveness at reachable arrivals, including parameter writes, and
requires live destinations for ordinary writes, including both results
of checked addition. Failure is `.validationFailed` with rule
`SSALifetimes.check` revision 1 and site `.program`. Candidate formation
and checked-add accounting failures also use `.validationFailed`.
[Lifetime checker](../../Concrete/Memory/SSALifetimes.lean) · [Lifetime controls](../../ConcreteChecks/StageInterfaces/Memory/DeadVirtualWrite.lean) · [Reference producer](../../Concrete/Memory/ReferenceSSA.lean)

### Step 2 amendments to plan v3

The compatibility bridge was transitional and removed at cutover. The
registry and the backend proofs now use the final carriers. The lowering
correspondence belongs outside the seal, with K7 and origin preservation
remaining at the interface. The exact-API seal-fit probe passed before
the re-pin (throwaway branch `wip/slice0-step2-sealfit` at `dcf9c12c6`). Its follow-up accounted for the work-limit refusal in the
probe proof.

Cutover exposed four defects in the compatibility path.

- A materialized jump parameter could arrive dead without being opened.
  The grouped transfer now starts the lifetime and writes the parameter.
  [Materialized jump control](../../ConcreteChecks/StageInterfaces/Memory/MaterializedJump.lean)
- Residual call checks were accepted by the old producer. The residual
  preflight refuses these calls before promotion.
  [Residual call control](../../ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean)
- A plain add could turn a residual overflow check with a nonzero
  discriminator into a discriminator-zero guard. The preflight requires
  discriminator zero on every residual overflow check it expands.
  [Residual predicate controls](../../ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean)
- Promotion could turn an ordinary write to a dead root into a successful
  write. The lifetime preflight checks the source write for both virtual
  and materialized roots.
  [Lifetime checker](../../Concrete/Memory/SSALifetimes.lean) · [Dead-write control](../../ConcreteChecks/StageInterfaces/Memory/DeadVirtualWrite.lean)

The final refusal classification adds the dedicated unsupported-check arm
to the sealed contract. [Classification decision](../decisions.md#decided-2026-12-03-unsupported-check-refusal)

## SSA → BIR

`BIRGraph` uses the shared `SSAOp` body and its own `BIRTerm` terminator.
A BIR trap terminator holds a `TrapIndex` into `BIR.sites`, whose entries
supply the trap kind and origin when building `BIR.regView`. An out-of-range
trap index has neither a successor nor a terminal result. `BuildsBIR`
requires trap-slot validity, correspondence to SSA traps, origin
preservation, the same entry and declarations (`BIR.EntryMatches`), and
refinement of linked execution. The decoded entry graph is not compared:
the producer's graph equality is its internal fact (`build_entryGraph_eq`),
and a BIR program with the same behavior and a different graph satisfies
the contract. Unreachable helpers can differ subject to the handoff
conditions. In addition to register and view formation, `BIR.WF` requires
valid trap slots, project-bound origins and sites, and the profile's
frame-slot ceiling. The slot count is the largest function's number of
register definitions, including block parameters and synthetic loads.
[Carriers](../../Concrete/Interfaces/Carriers.lean) · [BIR contract](../../Concrete/Interfaces/Contracts.lean) · [Handoff](../../Concrete/Interfaces/Pipeline.lean)

The backend feature scan `firstUnsupported` excludes unsupported
materialized destinations and synthetic storage operations. Together
with `BIR.WF`, a clear scan supplies the conditions for collapsing the
register view to the Memory model used in the emission proof.
[Feature scan](../../Concrete/Interfaces/Formation.lean) · [Collapse proof](../../Concrete/Backend/Collapse.lean)

## BIR → LLVM

Fix (a) registers the exact emitter and the LLVM printer premise of the trusted-base table. `LLVMInput` is a two-module handoff: a structured `component` module, a structured `launcher` module and the exact trap table shared between them. `LLVMInput.bytesAt` renders each module's target datalayout and triple header from the selected `Profile`, so a mismatched header is unrepresentable. `LLVMMetadataMatches` checks the backend, the trap table and the launcher correspondence (`LauncherMatches`). The trusted-base table's
LLVM printer entry states that, when the final `BIR` input is `ProgramSafe`, the behaviors of the exact rendered package bytes refine its execution; the entry covers the exact rendered bytes of both modules, the component and the launcher (`LLVMInput.packageBytes`). Full-image stack, toolchain and launch requirements stay in the theorem's native artifact boundary.

## BIR → LCB

Fix (a) registers the guarded adapter and profile preparation. `LCBInput`
carries the hosted body, auxiliary jobs keyed by BIR function identity, runtime
bytes and the exact trap table. The verified handoff validates the emitted
jobs, checks symbol uniqueness, and runs the entry job in the pinned LCB
semantics. `emitBIRLCB_refines` proves refinement against the final
`BIR.Execution`. [Backend validation proofs](../../Concrete/Backend/ValidateEmit.lean)

A job-admission refusal identifies a validation error on the exact candidate produced by the emitter. The candidate must still satisfy the encoding contract. The runtime projection uses the emitted diagnostic table to
distinguish returning from trapping. The LCB return word reserves codes 0
through 255 for normal exits. The LCB adapter refuses more than
`2^32 - 256` trap entries before it invokes the emitter. This capacity
belongs to the hosted ABI at the LCB edge. BIR table validity is independent
of that limit. The guard also rejects calls in the entry
graph before invoking the emitter when their blocks are reachable by following
CFG edges from the entry block. Multi-job execution requires
a pinned linked semantics and a proof of behavior preservation. The
[issue ledger](../../ISSUES.tsv) tracks that work under ISS-0106.

## Correctness notion

An execution starts in a program's designated initial configuration and follows
small steps. A program is safe when no reachable state lacks both a successor
and a terminal result. A terminal result records return, trap, startup
refusal or physical resource exhaustion, with exact stderr and diagnostic sites
where applicable. A language trap is a defined outcome. Interpreter failure to
take a step or report a terminal result is going wrong.

`BehaviorRefinement` states safe-source backward inclusion directly. If the
source is safe, every target termination has a reachable source termination
with the same result and finite trace, every infinite target path has an
infinite source path with the same visible trace, and the target has no
going-wrong behavior. The source can have additional results or infinite paths.
A target can consequently make an early allocation choice or select the
terminating path of a source that can also diverge.

This is the conclusion of CompCert's
[`backward_simulation_same_safe_behavior`](https://compcert.org/doc/html/compcert.common.Behaviors.html).
Equality of finite trace prefixes on infinite paths accounts for both silent
divergence and infinitely many events without constraining the timing of
internal steps. Refinement is stated on the behaviors directly, so it requires
neither an evaluator fuel bound nor a forward-to-backward simulation theorem.
Evaluator fuel remains an adequacy obligation.

Correctness is whole-program observable behavior from the designated entry.
The CFG interpreters resolve calls through the full function environment.
Changing a helper that is unreachable from the entry is unobservable.
Changing a reachable helper can change the program's behavior and must be
rejected at the edge that introduced the change.

Core, MIR, Memory, SSA, BIR and the verified LCB job use repository-defined
execution on the exact carriers. Core → MIR runs the emitted graph against
the integrated Core execution. The pinned LCB semantics executes individual
jobs, including hosted traps through the runtime projection. Programs that
need calls across the job boundary receive a typed refusal before emission.

The registry binds each proposition to the function it executes. Its stage invariants and refusal rules come from repository definitions. Registry construction selects the slice-indexed grammar, verification inputs, Core semantics and lowering language. `Stage.Sound` selects a registered edge. `Pipeline.endToEnd` composes the registered chain selected by the profile and checked or unchecked mode. It takes executable pass implementations and validation evidence for that chain. The compiler gate follows the definitions in the theorem statement and rejects a planted quantified model.

The pre-BIR frame budget is measured on SSA register definitions, and emitter
refusals must match the backend profile or the LCB linking guard.

### Driver adoption (R-0743 step 7c)

`concrete build` runs one pipeline: the registered Slice 0 pipeline of the
production bundle `Concrete.Driver.production`, on the checked route, at the
profile `Concrete.Driver.productionProfile backend target`. The kernel checks
`production = Slice0EndToEnd.passes` by `rfl`, together with the wiring
hypotheses of the stage coverage gate, so a successful CLI run on an LCB profile is
the hypothesis of `Concrete.Slice0EndToEnd.registered_refines`.

Both backends use this registry. The stages before `emit` are the same functions
on either profile, and `emit` is the profile-selected `ValidateEmit.emit`. The
registry already has an LLVM route: `PassFunctions.emitEntry` on an `.llvm` profile,
validated by `emit_llvm_validated` and trusted under the LLVM printer premise. The driver uses
that route. It does not feed LLVM from an intermediate registry value, for three
reasons. BIR is not a registry output, so LLVM fed from BIR would need a second,
unregistered emitter call and a premise relating it to the run. The registered
LLVM edge already states its refusals (the trap capacity `LCBInput.trapCapacity`, as on LCB,
then `firstUnsupported`) and its trust boundary
(the LLVM printer premise on `LLVMInput.packageBytes`) at exactly the bytes the driver writes.
And one code path keeps one profile type and one refusal map. `BackendOutput` is
indexed by the profile's backend. The checked route's front end (lexer, parser,
elaborator, admission) does not depend on the profile:
`Driver.front_production` shows by `rfl` that it is the same function at every
profile. The driver selects each backend's checked instance and claim by its key
and a full profile through the selection certificate replay shares
(`Driver.selectClaim` over `Driver.cliClaims`; `Driver.cliClaims_select` shows it
selects the registered instance). It runs the front end once, as the source phase
(`Driver.ClaimSelection.sourcePhase`) of the first backend's selection at its source
profile, before it locates the installation or reads the configured native target,
then runs the rest of the chain (`Driver.ClaimSelection.finish`) once per backend at
its selection at the profile that target selects;
`Driver.ClaimSelection.phases_eq_run` relates the phases of a selection to its run, and
`Driver.ClaimSelection.shared_phases_eq_run` the source phase of one backend's selection and
the target phase of another's of the same slice whose instances share a front end;
`Driver.cliClaims_build` instantiates it at the CLI's selections, so a build of both backends from
one source phase is `Driver.build` for each. `Driver.runFor_eq_phases` proves that
the two phases are the run of any checked instance whose front end is uniform,
`Driver.sourcePhaseOf_slice0` that either backend's source phase is
`Driver.sourcePhase`, `Driver.build_eq_phases` that the two phases are exactly `Driver.build`, and
`Driver.finish_lcb_ran` carries a successful LCB result to the registered run. The
LCB run comes first, as LCB preparation preceded the LLVM inputs before the cutover. `registered_refines` covers the LCB profiles. On LLVM
profiles every edge before `emit` is validated, `emit` stays under the LLVM printer premise, and
`Slice0EndToEnd.registered_refines_llvm` composes the route to the exact module bytes under it.

`RoutePipeline.run` reports a failure as `Σ R : Type, R`, which a driver cannot
render. `Concrete.Driver.run` executes the registry's own stage values in the
chain's order and keeps each stage's failure type in `Driver.Failure`.
`Driver.run_erase` proves
`(Driver.run passes route input).mapError Driver.Failure.erase = (Registry.pipeline passes route).run input`
for every bundle and route, so the driver's output is the registry's output on
every input.

Failures map to `Refusal` totally. `StageFailure.toRefusal` and
`Driver.Failure.toRefusal` are total functions, and
`StageFailure.toRefusal_exitCode` proves
`(toRefusal f).exitCode = f.outcome.exitCode` for every `f`.

| Registry failure | CLI refusal |
| --- | --- |
| lexer `LexRefusal` | `Parse.ofLexRefusal` (the pre-cutover lexer map) |
| parser `ParseRefusal` | `Refusal.ofParseRefusal` |
| elaborator `.source cause` | `.source cause`; other `ElabRefusal` constructors are internal |
| admission `.refused cause` / `.missingLocation r` | `.source cause` / `.missingLocation r`; `.fragment` and `.unmappedEvidence` are internal |
| `.resource b` | `.backendResource` naming the bound's rule, measured value and limit |
| `.unsupportedProfile`, `.unsupportedFeature`, `.lcbLinkingUnavailable` | `.backendProfile` |
| `.invalidLCBJob e` | `Backend.LCB.jobRefusal e` (the pre-cutover job map) |
| `.invalidInput`, `.validationFailed` | `.internal` |
| intra-IR pass failure | `.internal` (the production bundle has no passes) |

The artifacts are the registered output's own bytes. `component.ll` and
`launcher.ll` are `output.bytesAt .component` and `.launcher`, the
`LLVMInput.packageBytes` that the LLVM printer premise names. `lcb_body.s` is the UTF-8 of
`EmitLCB.assemble output`, and `lcb_rt.ssa` is `output.runtimeInput`. These are the
body-assembly and runtime-input conjuncts of `Concrete.Premises.RegistryLCBHandoffs`,
so the step from the output to the image is `Concrete.Premises.Slice0LCBImage`,
proved under the named LCB-path premises (`Concrete.Slice0EndToEnd.registered_lcb_image`).
The driver writes bytes, with no conversion in between.

The native policy fixes the target for the LLVM and LCB plans: the LLVM output now carries the
profile's target header. The work limit is the manifest's `budgets.ssa-work-ticks`, by
default the decided 64,000,000 SSA ticks. No
Slice 0 stage consults the image stack budget, and the BIR slot limit had no
pre-cutover counterpart, so `productionProfile` sets them to 8 MiB and
`2 ^ 32`. The stack field refuses nothing; the project's stack limit is checked on the linked image
(`Native.admitStack`). The slot ceiling is an executable refusal condition that no slice-0 source within
the source limits reaches (`Driver.NoOverRefusal.frameSlots_unreached`, ISS-0155).

Removed with the cutover: `Stages.Output`, `Stages.compile`, `Stages.compileFile`,
`Stages.unchecked`, `Stages.prepareLCB` and their theorems (`Stages` keeps only the
input loader), `Driver.Launcher`, and the image layer stated over them in
`Concrete.ImageTheorem` (`Frontend`, `Compiled`, `LLVMCorrect`, `LCBCorrect`, the
`Unchecked` family, their builds, handoffs and premises, the non-vacuity statements,
`compile_correct` and the `SharedModels` contracts of the
scalar MIR, Memory and SSA lowering), together with the receipt propositions of
`Concrete.Certificate` indexed by that run (`PreLinkValid`, `RefusalValid`,
`ImageReplay`, `ReceiptValid` and their helpers). The certificate schema, the
evidence graph and `ImageClaim` stay. The parts of receipt validation that do not
depend on the removed run are restated at the registered evidence boundary, with
the controls that guarded them: `Certificate.PreLinkToolsMatch` (tool pins and
`Premises.RegistryLCBHandoffs`; a substituted resolver fails for every registered
output), `Certificate.NoteMatches` over the build's linked image (substituted note,
note bound to another image), `Certificate.ReceiptGraphChecks` (an omitted
final-image dependency) and `Certificate.DriverAttestedReplay` (altered image
bytes). The rest stays open in ISS-0157. The catalog has no premise for the scalar-module LLVM printer,
whose bytes no shipped path produces: its LLVM printer premise is stated at the bytes the driver
writes. The native premises are stated at the registered output, in
`Concrete.Premises.RegistryLCBPremises` for LCB and the new
`Concrete.Premises.RegistryLLVMPremises` for LLVM (the LLVM module well-formedness and semantics,
LLVM toolchain and link-input premises and the image premises at `output.bytesAt`); the
trusted-base table gives their ids and statuses. Checks that ran the old
path run the registry instead: `Driver.loadRun` and its sparse kernel evaluator
replace `Stages.KernelEval`, and the `con:` rows of the test manifest emit the
registered link inputs. Their unchecked-route trap expectations print the
registered trap table's typed site ids (`renderTrapLine`): `trap.con` reports
`(site 2)` and `legal_binder_trap.con` `(site 1)` where the scalar route numbered
residual sites from zero. The CLI's checked route emits no trap sites on any
fixture.

Observable changes:

- artifact contents: `component.ll` and `launcher.ll` carry the profile's target
  header and the registered lowering's blocks, and `lcb_body.s` is assembled from
  the registered output. Artifact names, exit codes, stderr bytes and the built
  executables' observations are unchanged on every fixture;
- an LLVM-only build reads the configured native target, as a default build
  already did, before the publication lookup probe and before any native build;
- refusal order: a lexer, parser, elaborator or admission refusal still wins over
  installation and target failures, as before the cutover (control:
  `cli_source_before_target_*` in `tests/manifest.tsv`). A refusal from a stage after
  admission (a resource bound, an unsupported feature, an LCB job refusal) is now
  reported after installation and target failures: those stages are indexed by the
  profile, which includes the target, whereas the removed scalar route ran its whole
  pipeline before locating the installation.

The planned `StateWF` is an invariant of the physical Memory step. MIR's logical view is outside its scope.

`Pipeline.endToEnd` takes the validated pipeline and its trusted obligations as separate hypotheses.
The guarded `registeredLCBEndToEnd` theorem takes only validation, readiness and a successful run.
`Stage.Sound` includes the named behavior-preservation obligations on the
exact successful invocations, separately from structural checks and refusals.
The sealed checked and unchecked registry validation theorems are parametric
in the pass bundle and take SSA validation as a premise.
`ReferenceSSA.buildSSA_validated` proves that premise for registry bundles
wired to the reference SSA producer. The checked and unchecked composition
corollaries wire in that producer and prove SSA validation directly.
`ssaRenaming_refines` and `buildSSA_validated` are indexed by `sliceLanguage slice`
and require the registered `Memory.HandoffWF` on successful runs.
Slice 0 uses Copy-only virtual roots (ISS-0145).
[Registered SSA validation](../../Concrete/Memory/ReferenceSSAStage.lean)

`ReferenceSSA.lowerMemory_buildSSA_refines` composes the registered MIR → Memory
and Memory → SSA results when the lowered Memory goes directly into SSA
construction. Its inputs are a validated MIR → Memory edge, MIR handoff
well-formedness, the two successful runs, and wiring of the SSA edge to the
reference producer. The `lowerMemory_buildSSA_refines_production` corollary
derives the edge validation from the production MIR lowerer. The runtime resource obligation is
`ReferenceSSA.NoMemoryResourceExhaustion memory`, which excludes
`Memory.Execution.observes memory .resourceExhausted` for the exact lowered
Memory program. The adapter derives the Memory handoff invariant from the
validated lowering.

| Slice 0 edge | Registered behavioral refinement | Use in the source-to-LCB theorem |
| --- | --- | --- |
| Parse tree → Core | `Concrete.registeredSlice0Parsed_refines` (unchecked), `Concrete.registeredSlice0ParsedAdmitted_refines` (checked) | Composed by `Concrete.Slice0EndToEnd.registered_refines`. |
| Core → MIR | the `LowersUnchecked` and `LowersCore` contracts | Composed by `registered_refines`. |
| MIR → Memory → SSA | `ReferenceSSA.lowerMemory_buildSSA_refines` | `registered_refines` does not assume `ReferenceSSA.NoMemoryResourceExhaustion`. `Slice0EndToEnd.LowersMemory.refines_through` matches every Memory result whose target result is not `.resourceExhausted`, and the LCB runtime convention never yields that observation. This excludes exhaustion only in the Memory execution matched to a terminating LCB execution; `ReferenceSSA.NoMemoryResourceExhaustion` is not established for the intermediate Memory program. |
| SSA → BIR → LCB | the `BuildsBIR` and `EmitsLCB` contracts | Composed by `registered_refines` for the reference registry bundle, which `concrete build` runs (`Driver.production_eq`, `Driver.run_refines`). |

### Slice 0 trusted base

`Concrete.Premises.all` supplies both this table and `concrete facts`.

The required [external re-check](../../scripts/proofs/external.sh) checks every
theorem of `Concrete`, including `Concrete.Slice0EndToEnd.registered_refines`,
`Concrete.Driver.run_refines`, `Concrete.Slice0EndToEnd.registered_lcb_image` and
the compiler theorems in the trusted-base inventory. It checks every theorem
of `ConcreteSpec` and `ConcreteSpecEvidence` in a separate export. Both exports
include all transitive declaration dependencies and are compared with Lean's
environment before checking with con-leche in verified mode and nanoda.

| Command | Active route | Registry cutover |
|---|---|---|
| `concrete build` | `Concrete.Driver.build`: the checked route of `Concrete.Driver.production` | R-0743 step 7c |

`Concrete.Frontend.Validate.elaborator_sound` covers the registered elaborator
under the `passes.elaborate = Concrete.IntegratedCore.elaborate slice` wiring.
`Concrete.registeredSlice0Parsed_refines` derives the source program from the
registered parse tree and proves its safety and hosted refinement through the
exact successful elaboration, eligibility and typing outputs, using
`ConcreteSpec.Slice0Source.Execution`; `concrete facts` prints, on a line the
trusted-base gate computes, the id of the catalog premise whose proposition it proves and
this theorem's name. This is the eligibility and typing route. `Concrete.registeredSlice0ParsedAdmitted_refines` covers the checked
route, which takes the elaborator output to admission.

`Concrete.Premises.registeredMemorySSA_refines` proves the behavioral conjunct of
`BuildsSSA` on the SSA edge wired to the reference producer from
`buildSSA_validated` (R-0743 step 6); `concrete facts` prints, on a line the
trusted-base gate computes, the id of the catalog premise whose proposition it proves and
this theorem's name. `ReferenceSSA.buildSSA_sound` covers the registered SSA edge in the stage coverage
gate. The intra-IR pipelines compose certified passes through
`foldPasses_validated_iff`, which requires validation of each supplied pass.
The MIR-to-Memory theorem admits a resource-exhausted outcome. The source-to-LCB
theorem needs no premise about it, but it does not exclude exhaustion of the
intermediate Memory program
([composition](#composition-after-r-0743-steps-6-and-7)).

| Premise | Trust class | Lean boundary | Statement | Status | Image-validated receipt |
|---|---|---|---|---|---|
| `P_print` | implementation | Concrete.Interfaces.P_print; Concrete.Premises.P_registered_print; Concrete.Premises.registered_print_iff_emit | for ProgramSafe BIR, the opaque llvmBehaviors on LLVMInput.packageBytes (both modules with profile target headers) match terminating observations and divergent traces and exclude wrong behavior | assumed | — |
| `P_llvm_module_wf` | implementation | Concrete.Premises.RegistryLLVMWellFormed | the two LLVM modules concrete build writes for a registered output (LLVMInput.bytesAt) are well formed in the native LLVM model, the antecedent under which Concrete.Premises.RegistryLLVMPremises states that compiling them preserves behavior; the printer contract Concrete.Backend.ValidateEmit.LLVMPrintContract does not state it | assumed | — |
| `P_llvm_module_semantics` | implementation | Concrete.Premises.RegistryLLVMModuleBehaviors | the native LLVM module model on the exact module pair behaves only as the opaque llvmBehaviors interprets LLVMInput.packageBytes: finite executions are safe, permitted and prefixes of interpreted behaviors, terminations and divergences are interpreted ones, and a stuck execution is the interpreted wrong behavior | assumed | — |
| `P_toolchain[llvm]` | toolchain | Concrete.Premises.RegistryLLVMPremises | given that the native LLVM model holds both modules well formed, compiling both LLVM inputs preserves behavior in their ordered object pair | assumed | — |
| `P_lcb_native` | toolchain | Concrete.Premises.RegistryLCBPremises | LCB native lowering including MIR-to-assembly preserves behavior | assumed | — |
| `P_lcb_compatibility` | toolchain | Concrete.Premises.RegistryLCBPremises | the Linux compatibility path preserves behavior | assumed | — |
| `P_lcb_runtime_lowering` | toolchain | Concrete.Premises.RegistryLCBPremises | lowering the LCB runtime input to assembly preserves behavior | assumed | — |
| `P_assembler` | toolchain | Concrete.Premises.RegistryLCBPremises | assembling the LCB body and runtime preserves behavior | assumed | — |
| `P_link_inputs` | toolchain | Concrete.Premises.RegistryLLVMPremises; Concrete.Premises.RegistryLCBPremises | the link inputs the driver selects preserve the behavior of the backend objects | assumed | — |
| `P_linker` | toolchain | Concrete.ImageTheorem.ImagePremises.linker | linking the driver-selected inputs into the exact image preserves behavior | assumed | — |
| `P_image_decode` | implementation | Concrete.ImageTheorem.ImagePremises.decoder; Concrete.ImageTheorem.ImagePremises.decodedExecution; Concrete.ImageTheorem.ImagePremises.decodedLiveness | decoding the final image succeeds and the process follows the decoded execution with liveness | assumed | — |
| `P_loader` | environment | Concrete.ImageTheorem.ImagePremises.loader | loading the exact image for an admitted launch with adequate stack preserves behavior | assumed | open on image-validated receipts |
| `P_rt` | implementation | Concrete.ImageTheorem.ImagePremises.runtimeSafety; Concrete.ImageTheorem.ImagePremises.runtime | the runtime entry preserves behavior for finite prefixes and maximal runs | assumed | — |
| `P_trap_site` | implementation | Concrete.ImageTheorem.ImagePremises.trapRenderingSafety; Concrete.ImageTheorem.ImagePremises.trapRendering | the runtime renders the specified trap and stderr observation | assumed | — |
| `P_image_stack` | environment | Concrete.ImageTheorem.ImageStackAdequate; Concrete.ImageTheorem.LaunchReady; Concrete.ImageTheorem.TargetReference.stackDemand | the exact image's stack demand, which the target's checker determines from the image bytes (Concrete.ImageTheorem.TargetReference.stackDemand; for aarch64-linux the window of the certificate the final-image checker computes from the bytes, when it accepts that certificate), is within its target profile's byte bound and every admitted launch of the image provides it; readiness (LaunchReady, RunReady) asks each launch for that demand, and the proved-stack replay establishes the premise for all admitted launches | assumed | discharged for proved-stack receipts by Concrete.Certificate.ImageClaim.checkedStackAdequate |
| `P_stack_provision` | environment | Concrete.NativeImage.LinuxEntry.StackProvision; Concrete.NativeImage.LinuxEntry.mappingLow | the stack mapping at an aarch64-linux image's first instruction (setup_arg_pages' stack_expand, clamped by RLIMIT_STACK, grown to the stack pointer's page by create_elf_tables) reaches the image's stack demand below the entry stack pointer; it depends on the stack rlimit and the sizes of the strings and the initial frame, which the image does not determine; Concrete.Certificate.ImageClaim.checkedStackAdequate concludes Concrete.ImageTheorem.ImageStackAdequate from a checked proved-stack claim, not Concrete.NativeImage.LinuxEntry.StackProvision | assumed | open on image-validated receipts |
| `P_launch` | environment | Concrete.ImageTheorem.LaunchReady | the OS admits the launch of the exact image | assumed | open on image-validated receipts |
| `P_live` | environment | Concrete.ImageTheorem.RunReady; Concrete.ImageTheorem.ImagePremises.liveness | the OS schedules the launch and a safe nondiverging execution reaches an observation | assumed | open on image-validated receipts |
| `P_stderr_exit` | environment | Concrete.ImageTheorem.RunReady; Concrete.NativeImage.Arm64Run.StderrReady | the stderrAndExitAvailable conjunct of Concrete.ImageTheorem.RunReady, the selected native models' predicate on the exact image and launch environment; separately, Concrete.NativeImage.Arm64Run.StderrReady, a page-size-indexed predicate on pairs of aarch64-linux machine states stated only in its documentation, restricts the executions that the aarch64-linux model's run controls stated with Runs, EveryReadyRun, ReadyPossible, ReadyStuck or ReadyVia in ConcreteChecks.NativeImage.RunControls quantify over or exhibit, not those of its controls stated with Possible or PossibleVia (the SIGPIPE and errno outcomes, over unrestricted steps); for the registered aarch64-linux process (Concrete.NativeImage.Arm64Process.process) the two coincide: under Concrete.ImageTheorem.aarch64LinuxPolicy, stderrAndExitAvailable holds of an environment whose stderr accepts writes, and every step of the process in such an environment satisfies Concrete.NativeImage.Arm64Run.StderrReady | assumed | open on image-validated receipts |
| `P_isa` | environment | Concrete.ImageTheorem.TargetReference.machine | the selected machine model agrees with the target ISA and hardware | assumed | open on image-validated receipts |
| `P_process_fidelity` | environment | Concrete.ImageTheorem.TargetReference.process; Concrete.NativeImage.Arm64Process.process | the registered process specification admits every behavior the operating system exhibits for the exact image and an admitted launch: for aarch64-linux (Concrete.NativeImage.Arm64Process.process), Linux loads the image's PT_LOAD rows and builds the initial stack as its loading rule and initial state say, its system calls behave as Concrete.NativeImage.Arm64Svc.SvcStep allows, and a parent reads the exit status and stderr as its observation reading says; it does not state the agreement of the machine model Concrete.ImageTheorem.TargetReference.machine with the hardware or the linked-to-loaded refinement (Concrete.ImageTheorem.ImagePremises.loader) | assumed | open on image-validated receipts |
| `P_build_orchestration` | implementation | Concrete.Native.run; Concrete.Native.buildSelection; Concrete.Native.Publication.publishNew; Concrete.NativePolicy.verifyFiles; Concrete.ImageTheorem.ToolResolver; Concrete.NativePolicy.AuthorizedJob.start; Concrete.NativePolicy.AuthorizedJob.spawnArgs_dispatch; Concrete.Native.run_spawns_authorized | the Lean runner records the actual native invocations and bytes; accepted traces establish the exact build handoffs (Concrete.Native.llvm_handoffs, Concrete.Native.lcb_handoffs); every child-process start by either pinned CLI, including at startup, dispatches an exact policy-authorized job through Concrete.NativePolicy.AuthorizedJob.start. The audit checks for accidental process creation and dynamic loading by exhaustively scanning linked project and dependency modules and their initializer records. It follows sysroot IR from references and trusts startup code in the sysroot archives. The linked binary and adversarial repository code are outside the audit evidence. Pin reads assume store paths are not replaced during the build. Replacement or a stalled filesystem can make the sweep wait. Acceptance still requires the digest of the bytes read to match the pin. | assumed | open on image-validated receipts |
| `P_digest_binding` | implementation | Concrete.Evidence.Digest.sha; Concrete.Evidence.Digest.binding; Concrete.Evidence.Sha256Collision; Concrete.Native.check; Concrete.Native.Trace.inventory | digest-based replay and published inventories rely on collision resistance over canonical, domain-specific inputs: every evidence check is the fail-closed equation Concrete.Evidence.Digest.sha d payload = some recorded, and Concrete.Evidence.Digest.binding reduces two checked payloads with equal digests to equal domains and payloads unless Concrete.Evidence.Sha256Collision holds | assumed | open on image-validated receipts |
| `P_isa_aarch64` | environment | Concrete.NativeImage.Arm64Fidelity.inSubset; Concrete.NativeImage.Arm64Fidelity.allocated; Concrete.NativeImage.Arm64Fidelity.logicalImmAllocated; Concrete.NativeImage.Arm64Fidelity.nonCanonicalRotation; Concrete.NativeImage.Arm64Fidelity.observe; Concrete.NativeImage.Arm64Svc.Step; Arm64.decode; Arm64.execInstWithSvc | an AArch64 processor running a Linux process at EL0 executes each instruction word in Concrete.NativeImage.Arm64Fidelity.inSubset of the reachable forms of the slice-0 aarch64-linux corpus census (decided by encoding fields, without the vendored decoder) as the inst rule of Concrete.NativeImage.Arm64Svc.Step does with the vendored DeepMind model (Arm64.decode gives an instruction in the checked domain, then Arm64.execInstWithSvc Arm64.noSyscalls), on X0-X30, SP, PC and NZCV (Concrete.NativeImage.Arm64Fidelity.observe) and the memory bytes the instruction reads and writes, from every state where the processor does not fault; it covers neither the exception and udf classes (the svc #0 and UDF rules of Arm64Svc.Step, the process model), nor logical immediates with a non-canonical rotation (Arm64Fidelity.nonCanonicalRotation: legal encodings the vendored decoder refuses, a recorded disagreement), nor faults, other registers, other state or encoding classes Arm64Fidelity.allocated does not vet; Concrete.ImageTheorem.nativeReference registers the aarch64-linux machine (Concrete.NativeImage.Arm64ProcessLink.machine, whose steps are Concrete.NativeImage.Arm64Process.step over Arm64Svc.Step), so for that target this statement is, on its subset, the ISA half of the agreement of the machine model Concrete.ImageTheorem.TargetReference.machine with the hardware; R-0746's hardware conformance runs qualify it only on the vectors and corpus images they execute | assumed | — |
| `P_lean_kernel` | implementation | external | the Lean kernel checks the stated theorems correctly | assumed | — |
| `P_lean_compiler` | toolchain | external | the pinned Lean compiler, its C emitter, headers, prebuilt sysroot archives, C compiler and linker faithfully build the concrete executable without introducing unmodeled process creation or dynamic loading; and the front-end fallback ban's one exception (ConcreteChecks.FrontendFallback.sealedAccesses, a finding for the next reseal): the one Array.get!InternalBorrowed call in each compiled declaration it pins by SHA-256 is the sealed table verifier's groups[a]! in factChecks or groups[n]! in Layout.cellChecks, whose indices Concrete.Driver.factChecks_bound and cellChecks_bound prove in bounds | assumed | — |
| `P_lean_runtime` | environment | external; Concrete.Native.LeanRuntimePublication; Concrete.Native.publicationIO_contract; Concrete.Driver.BuildBytes.loadCli_reads | the Lean runtime faithfully runs concrete, including executing IO.Process.output with AuthorizedJob.spawnArgs without unmodeled process creation or dynamic loading in startup or runtime libraries, the publication filesystem and stream effects in LeanRuntimePublication, complete successful readDir enumeration, and the input reads of concrete build: the SOURCE argument reaches Lean as the String whose UTF-8 encoding is the argument's bytes, and the canonical-path check, Concrete.Driver.Project.readManifest and IO.FS.readBinFile return the place and the current bytes of Concrete.toml (or its absence) and of the source file, unchanged between the reads (Concrete.Driver.BuildBytes.loadCli_reads takes only what the three reads returned as hypotheses; that those are the argument's and the files' bytes is this premise) | assumed | — |
| `P_output_directory_exclusive` | environment | Concrete.Premises.P_output_directory_exclusive; Concrete.Native.Publication.publishNew; Concrete.Native.Publication.commit; Concrete.Native.Publication.transaction; Concrete.Native.Publication.Contracts; Concrete.Native.Publication.commit_contract; Concrete.Native.Publication.transaction_contract; Concrete.Native.buildSelection; Concrete.Native.publicationIO; Concrete.Native.LeanRuntimePublication; Concrete.Native.publicationIO_contract; Concrete.Native.buildInto | other processes preserve the destination and its ancestor entries that destination resolution finds, from that resolution through rename or cleanup, and likewise the owned stage from acquisition, including edits through filesystem aliases | assumed | — |
| `P_replay_identity` | environment | Concrete.Evidence.Replay.IdentityOf; Concrete.Evidence.Replay.sound; Concrete.Evidence.Replay.soundLLVM; Concrete.Evidence.Replay.soundRefusal | the compiler and specification digests a replay hands the kernel's checked terms (Concrete.Evidence.Replay.Environment) are Concrete.Evidence.Digest.sha of the build identity bytes of the pinned Concrete library in whose environment the kernel evaluates Concrete.Evidence.Replay.check, checkLLVM and checkRefusal, and its replay commands and execution-trust list are those of that replay environment; Concrete.Evidence.Replay.sound, soundLLVM and soundRefusal take this as the hypothesis Concrete.Evidence.Replay.IdentityOf | assumed | — |

The decoder and ISA evaluator of the aarch64-linux machine model R-0754's checker will register are
vendored, unmodified, under `vendor/deepmind-arm64/`: google-deepmind/code-verification's
`Arm64/Trusted/ISA/{Syntax,Decode,Memory,State,Float,Eval}.lean` at commit
`8c8d371f1962ac73435c8eb148678991f5c3470d` (Apache-2.0; `PROVENANCE` holds each file's SHA-256,
which the trust ban checks, together with each file's git blob id against that commit's own
objects, from the commit id the owner decision names; the trust ban also scans the sources and the
axioms of every constant they declare). These definitions are trusted: they are the steps of the aarch64-linux machine
`Concrete.ImageTheorem.nativeReference` registers, so the catalog's machine-model premise assumes
that they agree with the hardware. A dedicated catalog premise, stated at
`Concrete.NativeImage.Arm64Fidelity.inSubset` (`Concrete/NativeImage/Arm64Fidelity.lean`), assumes
their fidelity to the processor on the slice-0 instruction subset; the table above gives both
premises' ids and statuses. R-0746's slice-0 increment tests that fidelity for aarch64-linux only
(tests qualify, never prove): the model against the processor of an `ubuntu-24.04-arm` runner on
seeded random vectors over the 34 census forms of the subset and on the four corpus images. One run so far, of round 1's harness (6000
vectors, 0 mismatches); the run of the current harness is the CI job on its commit
(`docs/slice0/isa-conformance.md`, which also records a decoder disagreement the subset excludes). The x86 host's run (pending an owner ruling), aarch64-macos,
LCB's own ISA model (R-0505) and comparison with Arm's machine-readable specification stay open. Concrete's own `svc #0` relation
over them (`Concrete.NativeImage.Arm64Svc`, whose `Arm64Svc.Step` composes them with Concrete's own
fetch, `svc #0` and UDF rules) is part of the process and system-call model, whose
fidelity to Linux is the separate process-model premise R-0754 names; it is not registered either.
Its machine step runs a vendored instruction only inside the checked Linux domain
(`Arm64Svc.inDomain`: no instruction of the system class, exception generation, hints, barriers,
system-register moves, `DC ZVA` and `UDF`, but the allow-list's `NOP`; `svc #0` has its own rule.
So a `brk`, which the vendored evaluator alone ends as `.Exited 101` or `.Halted`, has no step, nor has `WFI`,
`DC ZVA` or `MRS Xt, DCZID_EL0`, whose vendored semantics fix what the CPU leaves open), takes a running state whose fetched word is
a UDF word to `SIGILL`, and admits death by `SIGPIPE` at a `write` after a delivered prefix.
The stderr-and-exit launch premise is stated only in its Lean documentation, which the table above locates.
The write loop's theorem is `Arm64WriteAll.writeAllCall_sound`, stated with its premises in its documentation.
The freestanding aarch64-linux images link Concrete's entry object (`Concrete.NativeEntry`,
rendered as assembly and assembled by the pinned clang) in place of libc; it is a pinned input of
the native policy like `crt1.o`, so the linker hand-off is unchanged. Its words are not trusted:
`Concrete.NativeImage.EntryWords` checks the decodes of the fixed words of its Lean stub list, the
whole-image fixture controls (`ConcreteChecks.NativeImage.RunControls`) execute the bytes of the
parsed fixture images, and the final-image checker reads them from an arbitrary image's bytes: an
image `Arm64Check.check` accepts holds the entry object at its entry under every profile
(`Arm64Check.check_entry`), whose words the vendored decoder reads as `_start`, `write`, `_exit`
and `abort` (`Arm64Check.stubs_entryWords`).

The production platform reference registry has one entry: R-0754 registers aarch64-linux
(`ImageTheorem.nativeReference`, over the process specification
`Concrete.NativeImage.Arm64Process.process`); R-0505 owns x86_64-linux and aarch64-macos. The Lean kernel, Lean compiler, and Lean
runtime assumptions apply to checking proofs and executing the distributed tool.
Per-compilation correspondence evidence can reduce execution trust for the
artifacts it binds. A driver-attested receipt carries the image premises for
its build path. A checked final-image claim establishes successful decoding,
the existence of a run-ready environment, and end-to-end correctness for the
exact executable. That direct proof does not go through LLVM well-formedness and refinement,
object-pair refinement, or the other intermediate contracts. Which catalog entries an
image-validated receipt keeps open (`ImageClaim.openPremises`, which the trusted-base gate
checks) is printed in the table's image-validated receipt column and, as the
`[image receipt: …]` suffix of a premise's line, in `concrete facts`; the trusted-base gate
computes each of these lines. The runtime receipt (`runtime-premises.txt`,
`Premises.runtimeReceipt`) lists only the residual environment premises
(`Premises.runtimePremises`), each on such a line. The separate
decoding contract also includes decoded-to-process refinement and liveness.
The proved-stack replay (`ImageClaim.checkedStackAdequate`) additionally establishes
the catalog's image-stack proposition `ImageTheorem.ImageStackAdequate`: the exact executable's
stack demand, which the target's checker determines from its bytes
(`ImageTheorem.TargetReference.stackDemand`), is within the profile's stack
bound and every admitted launch provides it. Readiness (`LaunchReady`, which the
driver-attested premises assume per launch environment) asks for that demand
at one launch.
The trusted-base gate checks the catalog's cited theorem against the catalog's
proposition under the exact replay hypothesis. Four separate facts bear on the loader:

- `ImagePremises.loader` is the modeled refinement from the
  `linked` view to the `loaded` view, for each launch with adequate stack that
  the OS admits.
- The checked claim proves correctness over the reference's
  `platform.process` (`NativeModels.process`), not over the `loaded` view.
- Registering a `TargetReference` supplies neither the loader refinement nor a
  proof that `platform.process` corresponds to real OS execution.
- Only aarch64-linux registers a reference, so only an aarch64-linux LCB build has an
  image-validated receipt (`lcb.image-receipt`).

The fidelity of `platform.process` to real OS execution is a catalog premise of
its own, stated at `ImageTheorem.TargetReference.process`; the machine-model premise
states nothing about the process. For
aarch64-linux, `Concrete.NativeImage.Arm64ProcessLink` proves that, for every
image the reference's decoder accepts at an admitted profile, the registered
process starts in the decoded execution's initial state and has exactly its
finite executions and infinite runs (`covered`, `finite_iff`, `diverges_iff`),
so every prefix-safety and maximal-refinement contract into one is the same
contract into the other (`prefixSafety_iff`, `maximalRefinement_iff`,
`observes_iff`). The image claim is proved over the decoded machine and carried
to the process this way (`Arm64Claim.imageCorrect`), and from an image's claim
`Arm64Claim.decodedPremises` proves the conclusions of the image-premise fields
relating the two (`ImagePremises.decoder`, `decodedExecution`,
`decodedLiveness`).

The frozen printer proposition of `Concrete.Interfaces` uses `LLVMInput.packageBytes` and its fixed opaque
`llvmBehaviors` interpretation. For the registered production emitter,
`registered_print_iff_emit` identifies the catalog's printer proposition with
the hypothesis of `emit_sound_llvm_of_print`; `emit_sound_of_registered_print`, the theorem the
LLVM chains bind at the emitter, takes the catalog proposition itself. `concrete build` writes exactly those
bytes. `Concrete.Premises.RegistryLLVMPremises` states, at the module pair
`(output.bytesAt .component, output.bytesAt .launcher)`, what a native LLVM
composition owes beyond the printer proposition: `RegistryLLVMWellFormed`
(well-formedness of the pair in the native model, the antecedent of the
object-compilation conjunct) and `RegistryLLVMModuleBehaviors` (the link from the
printer proposition's opaque `llvmBehaviors` on `output.packageBytes` to
`n.llvmModule` on the pair), then the object compilation of both modules, the link
inputs and the image premises at them. `Slice0EndToEnd.registered_refines_llvm` composes the LLVM
route from source to its output under the printer proposition alone, and
`Slice0EndToEnd.registered_llvm_image` continues to the image under these premises.
LLVM remains an unproven backend: no theorem establishes the printer proposition.

### Composition after R-0743 steps 6 and 7

`Concrete.Slice0EndToEnd.registered_refines` composes the Slice 0 pipeline of the
reference registry bundle from source to the emitted LCB output
([source-to-LCB theorem](../../Concrete/Slice0EndToEnd.lean)). Its only hypothesis is
`(Registry.pipeline (Slice0EndToEnd.passes profile) route).run input = .ok output`
on either route and any LCB profile. `Slice0EndToEnd.passes` is the reference
registry bundle: it wires every registry field to the stage implementation that its
validation theorem covers, with no intra-IR passes. `concrete build` runs this
bundle: `Driver.production = Slice0EndToEnd.passes` holds by `rfl`
(`Driver.production_eq`), and `Driver.run_refines` gives the theorem's conclusion for
every successful `Driver.run` of it on an LCB profile, which is the run whose output
the CLI writes ([driver adoption](#driver-adoption-r-0743-step-7c)). The theorem states the exact lexer and parser runs, their `Lexes` and
`ParsesWith` judgments, the decoded surface program, source safety under
`ConcreteSpec.Slice0Source.Execution`, and `BehaviorRefinement` from that program to
`LCBInput.Execution` on the input's project.

The proof derives the pipeline's entry invariant from the run: the lexer succeeds
only on an existing entry file, and elaboration succeeds only for the selected
slice. `Pipeline.endToEnd` then exposes every stage's exact output and success
contract. `registeredSlice0Parsed_refines` (unchecked) or
`registeredSlice0ParsedAdmitted_refines` (checked) supplies source to Core.
`LowersUnchecked` or `LowersCore` supplies Core to MIR. `BuildsSSA`, `BuildsBIR` and
`EmitsLCB` supply Memory to LCB, composed by `behaviorTrans`. The MIR-to-Memory
contract relates MIR results to `Memory.MatchingResult` only. An LCB result is a
return or a trap. The proof goes through the BIR, which the LLVM route shares:
no supported BIR program ends in `.resourceExhausted`
(`Backend.NoExhaustion.result_ne_resourceExhausted`). For each
terminating LCB execution, the Memory execution that the refinement matches to it
therefore does not end in `.resourceExhausted`, and `Memory.result_cases` gives the
matching result (`Slice0EndToEnd.LowersMemory.refines_through`). The composition
does not need `ReferenceSSA.NoMemoryResourceExhaustion`, and it does not establish
it: other executions of the intermediate Memory program may still exhaust their
resources. `LCBInput.Execution` has no `.resourceExhausted` observation, so LCB's
observation model cannot express exhaustion. The theorem consequently says nothing
about resource exhaustion of the program as run. A run that exhausts a resource is
not described by the LCB model, and at the native image stack exhaustion is
governed by the image-stack premise of the trusted-base table and `LaunchReady`. The project equalities in the stage
contracts connect the LCB semantics on the BIR project to the input's project.

`ConcreteChecks.StageInterfaces.Slice0EndToEnd` instantiates the theorem on
`fn main() -> u8 { return 20 + 22; }` on both routes. The kernel evaluates the
lexer and the stages after the parser. The certified sparse engine supplies the
parser run. Every terminating LCB execution of the emitted output returns 42 with
empty stderr. The trusted-base gate compares the catalog proposition
`Concrete.Premises.Slice0SourceToLCB` with an independently written contract over an
independently assembled bundle. It rejects a safety-only conclusion, an added
Memory exhaustion premise and a stubbed emitter.

The theorem stops at the registered LCB output, which `concrete build` writes. The
next step, `Concrete.Premises.Slice0LCBImage`, relates it to a native image with
the conclusion of `Concrete.ImageTheorem.ImageCorrect`, and
`Concrete.Slice0EndToEnd.registered_lcb_image` proves it under the named premises. It
quantifies over successful runs of the reference registry bundle
on the LCB profile that a native profile selects. For each, it takes builds whose
handoff `Concrete.Premises.RegistryLCBHandoffs` consumes that exact output. The
handoff binds the pinned LCB revision and compiler identity. It also binds the in-process assembly of the
output's body (`EmitLCB.assemble`) and the pinned runtime lowering of the output's
own runtime input, whose sites the emit contract's `LCBInput.RuntimeMatches` fixes.
Finally it binds both pinned assembler invocations and the ordered link of the two
objects into the image. The named LCB-path premises hold at that output and build
(`Concrete.Premises.RegistryLCBPremises`: the native or compatibility LCB body premise,
the LCB runtime-lowering, assembler and link-input premises, and `ImagePremises`),
observed through `LCBInput.Execution Empty project`. The conclusion is
`PrefixSafety` under `LaunchReady`, `MaximalRefinement` under `RunReady`, and an
observation for a terminating output, from `LCBInput.Execution Empty project` on the
registered output to the native process of that image. The trusted-base gate
compares the statement's full type with an independently written contract. It
rejects a control that drops the handoff and one whose handoff consumes a different
output from the registry's. The proof (`Concrete.Chain.lcb_outputImage`) takes the
body job's validation from the handoff's own `EmitLCB.assemble` run
(`Concrete.Chain.assemble_validates`), so the selected body premise applies, and
composes the named premises to the image; observation progress follows because the
output's LCB execution is deterministic. It needs no `output.additionalJobs = []`
premise: `LCBInput.Execution` runs only the body, the body premise is stated over
that execution, and `EmitsLCB` fixes that no call is reachable from the entry
(`requiresLCBLinking = false`). `Concrete.Chain.lcb_sourceImage` composes it with
`registered_refines` into the source program's correspondence with the image, and
the chain composer concludes that correspondence with no LCB gap. The CLI builds a typed plan from the selected output.
`Concrete.Native.lcb_handoffs` supplies the handoff from an accepted trace, which
the build-orchestration premise binds to the build's actual invocations, and
`Concrete.Native.lcb_tracedImage` composes it into the source program's
correspondence with the image. The LLVM counterpart is
`Concrete.Native.llvm_tracedImage`, whose chain witness takes the LLVM printer premise. No native reference instantiates the image premises of either theorem (ISS-0159).
The image premises of the LCB paths and the Lean kernel, compiler
and runtime premises stay open beyond the theorem, as the catalog's
`composed` entries list. The LLVM profiles have their own entry, whose theorem takes the LLVM
printer premise.

## Reseal procedure

A reseal changes frozen contract propositions without a new interface round. Every change
it makes is listed before it starts, and it changes nothing else in the 22 files.

1. **One reviewed semantic diff per changed contract.** Each entry gives the old and new
   propositions, the dependent proofs (producers, consumers and controls), the equation
   ownership it restores, its negative controls and a named owner from the
   [writer-ownership table](#writer-ownership). A relaxation moves each dropped shape
   clause behind the proofs that use it: the producer proves the old shape as an internal
   fact, and every consumer takes it from there. Downstream statements
   (`registered_refines` and the stage theorems) keep their statements or get stronger.
2. **Controls.** Existing controls stay, retargeted to the property that now refuses each
   mutant. Each changed contract gets a negative control that the new proposition still
   refuses what it must. Where a shape clause was dropped, it also gets a positive control
   showing that a carrier with the same behavior and a different shape is accepted.
3. **Equation ownership.** Each resealed definer takes back the equation-owner lines that
   its `Concrete.SealedEquations.*` module held while it was sealed. The owner module is
   deleted, its importers drop the import, and `import_fidelity_reseal.tsv` loses the rows
   the reseal settles.
4. **Stale exceptions.** Audit and gate exceptions that existed only for a removed clause
   are removed in the same landing.
5. **Re-pin last.** `scripts/checks/lib/stage_interfaces.sha256` is re-pinned once, after
   every dependent check passes on the final tree: the build, the axiom inventory, the trust
   ban, import fidelity and the end-to-end audit. The re-pin covers exactly the 22-file
   manifest, and the stage seal check then runs on the re-pinned tree.

### Reseal of 2026-12-06 (post-step-7)

This reseal applies the R-0744 rulings recorded in
[decisions](../decisions.md#decided-2026-12-04-r0744-rulings). Reviewers are Claude and Codex,
and the findings of their round 1 reviews are folded in below. It is based on `ab680aada`
(the R-0743 step 7c tip, not yet merged), so it lands after 7c. Only two of the 22 manifest
files change: `Concrete/Interfaces/Contracts.lean` (§1–4 and equation-owner lines) and
`Concrete/Interfaces/Pipeline.lean` (§5 and equation-owner lines). Paths below are from the
repository root, and line numbers are at the branch tip.

| Contract | New proposition | Shape fact moved to | Owner |
| --- | --- | --- | --- |
| `LowersMemory` | static facts and behavior refinement; the checkpoint conjunct is removed | `Memory.CheckpointRefinement` (`Concrete/Memory/Checkpoint.lean:70`) | (b) |
| `ResidualAddsMatch` | each checked Memory add pairs with an SSA `addWithOverflow` of the same function, width and origin with disjoint destinations | `ResidualAddsGuarded` (`Concrete/Memory/CheckedAddGuard.lean:66`) | (b) |
| `BIR.EntryMatches` | same entry and declarations | `build_entryGraph_eq` (`Concrete/BIR/Build.lean:553`) | (a) |
| `PreservesOwnerMutability` | mutability follows the Core binders that each MIR root retains at its binding sites | none; the statement changes its numbering, not its strength | (b) |
| `Memory.VirtualRootsCopy` | read through `classAt` and `rootType` | `virtualRootsCopy_iff_mem` (`Concrete/Memory.lean:334`) | (b) |

#### 1. `LowersMemory` (`Contracts.lean:2917`)

Old:

```lean
def LowersMemory (mir : MIR lang profile) (memory : Memory lang profile) : Prop :=
  memory.project = mir.project ∧ memory.entry = mir.entry ∧
  PreservesOrigins mir.origins memory.origins ∧ LayoutsMatch language.layout memory ∧
  (memory.signatures = mir.signatures ∧ memory.declarations = mir.declarations) ∧
  PromotionSound (language := language) mir memory ∧
  RetainsTypedRoots mir memory ∧ memory.LayoutsWF ∧
  memory.TablesWF ∧ mir.logicalView.TablesWF ∧
  let source := MIR.Execution (language := language)
  let target := Memory.Execution (language := language)
  BehaviorRefinement source target source.result (Memory.MatchingResult (language := language)) mir memory ∧
  (ProgramSafe source mir →
    ∃ sim : CheckpointSimulation source target source.result (Memory.MatchingResult (language := language)) mir memory,
      ∀ p q, source.finite mir p → target.finite memory q → sim.related p q →
        memory.RepresentsCheckpoint p q ∧ p.effects = q.effects)
```

New: the same proposition without its last conjunct, so it ends at `BehaviorRefinement`. The
removed conjunct is `Memory.CheckpointRefinement mir memory`. `CheckpointSimulation`,
`Memory.RepresentsActivation`, `MemoryFrame.backingRanges`, `addressIdsMatch` and
`Memory.RepresentsCheckpoint` move unchanged to `Concrete/Memory/Checkpoint.lean`, which is
not sealed.

Dependent proofs:

- Producers prove the contract and the checkpoint refinement separately:
  `lowerGraph_lowersMemory` and `lowerGraph_checkpointRefinement`
  (`Concrete/Memory/StepSimulation.lean:8733`, `:8799`); `lowerGraph_refines` and
  `checkpointRefinement_of_correspondence` (`Concrete/Memory/Refinement.lean:424`, `:448`);
  `MIRCovering.compose_lowersMemory` and `compose_checkpointRefinement`
  (`Concrete/Memory/Validate.lean:4296`, `:4344`); `lowerMemory_lowersMemory` and
  `lowerMemory_checkpointRefinement` (`Validate.lean:4563`, `:4587`).
- Consumers take the checkpoint refinement from the lowering:
  `CheckpointRefinement.reachable_represents_resident` and
  `LowersMemory.reachable_return_exhausted_iff` (`Refinement.lean:1549`, `:1641`). The stage
  theorems `lowerMemory_reachable_represents_resident` and
  `lowerMemory_reachable_return_exhausted_iff` (`Validate.lean:4670`, `:4691`) and
  `registered_refines` keep their statements.
- Fixtures that proved the old simulation (Materialization, AddressRefinement, Traps,
  UncheckedAgreement) now prove `LowersMemory ∧ CheckpointRefinement`.

The `MemoryFrame.backingRanges.eq_1` owner line moves to `Checkpoint.lean`. The end-to-end
audit (`scripts/checks/compiler/stage_end_to_end_audit.lean`) loses its two
`CheckpointSimulation` exceptions: the positive `sim` binder and the `.proj` projection.

Controls:

- Positive: `immediate_return_lowersMemory`
  (`ConcreteChecks/StageInterfaces/D5Memory.lean:1552`). It starts from the registered
  `lowerMemory` output for `return 42` and its `LowersMemory` evidence from
  `lowerMemory_validated`, then changes only the graph: the block returns `42` without
  beginning root 0. The relaxed contract accepts the mutant, and the checkpoint refinement
  refuses it, which is the refusal the old contract gave.
- Negative, still refused through behavior: the two `¬ LowersMemory` mutants in
  `Concrete/Memory/TransferControl.lean`, the unplaced mutant (`D5Memory.lean:1124`), the
  division-by-zero mutant in `Traps.lean`, the wrong return in `AddressRefinement.lean`, and
  the invalid terminator in `Core/Lowering.lean` (through `TablesWF`).

#### 2. `ResidualAddsMatch` (`Contracts.lean:5031`)

The body of `ResidualAddsMatch` is unchanged. Its pair predicate `CheckedAddPair` changes.

Old:

```lean
def CheckedAddPair (memory) (ssa) (source target : Occurrence) : Prop :=
  source.fn = target.fn ∧ ∃ origin t,
    (∃ inst, memory.InstructionAt source ⟨origin, inst⟩ ∧ inst.IsResidualPlainAdd t ∧
      ssa.GuardAt target t origin) ∨
    (∃ md mf ml mr dst flag lhs rhs,
      memory.InstructionAt source ⟨origin, .addWithOverflow t md mf ml mr⟩ ∧
      ssa.InstructionAt target (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧
      dst.Disjoint flag)
```

`SSA.GuardAt` required the following shape (`SSAGraph.BlockGuardsAddWithOverflow`): the add is
the last instruction of its block, its result and flag registers are distinct, the block
branches on the flag to an empty, parameterless `.trap .overflow origin` block, and the result
is passed to the continuation as a block parameter.

New (`Contracts.lean:5011`):

```lean
def CheckedAddPair (memory) (ssa) (source target : Occurrence) : Prop :=
  source.fn = target.fn ∧ ∃ origin t,
    ((∃ inst, memory.InstructionAt source ⟨origin, inst⟩ ∧ inst.IsResidualPlainAdd t) ∨
      ∃ md mf ml mr, memory.InstructionAt source ⟨origin, .addWithOverflow t md mf ml mr⟩) ∧
    ∃ dst flag lhs rhs,
      ssa.InstructionAt target (.located origin (.addWithOverflow t dst flag lhs rhs)) ∧
      dst.Disjoint flag
```

Dependent proofs. `SSAGraph.BlockGuardsAddWithOverflow` and `SSA.GuardAt` move unchanged to
`Concrete/Memory/CheckedAddGuard.lean`, with `GuardedAddPair` (the old pair),
`ResidualAddsGuarded` (the old correspondence) and `ResidualAddsGuarded.residualAddsMatch`
(`:101`, the old shape implies the contract). The Memory → SSA validator
(`Concrete/Memory/SSAStaticCheck.lean`: `Paired`, `eligible_sound`, `matching_sound`,
`checkAdds`, `checkAddsMetered`, `StaticFacts.adds`) returns `ResidualAddsGuarded`, and
`buildsSSAWith` proves the contract through `.residualAddsMatch`. The rule id stays
`ResidualAddsMatch`. The `SSA.GuardAt.eq_1` and `BlockGuardsAddWithOverflow.eq_1` owner lines
move to `CheckedAddGuard.lean`.

Controls (`ConcreteChecks/StageInterfaces/CheckedAddControls.lean`):

- Positive: `checkedAdd_direct_continuation_accepted` (`:1045`). It starts from the registered
  producer: `buildSSA` accepts `memAdd` (`buildSSA_eq_candidate`), and `buildSSA_static` with
  `ssaRenaming_refines` give `BuildsSSA` and the exact guard for the emitted program. The
  mutant changes only the continuation, which reads the sum register directly instead of a
  block parameter. It still observes `42`, meets `BuildsSSA`, and is refused by
  `ResidualAddsGuarded`.
- Negative: `checkedAdd_unchecked_lowering_refused` (`:1285`). It starts from the same
  registered output and its `BuildsSSA` evidence. The edit `uncheck` (`:1110`) lowers the
  residual add as an unchecked plain add of the same operands and turns the overflow branch
  into a jump to its continuation; the trap block and boundary origins stay. The edit observes
  `42` and keeps the project, entry, layouts, header, origin set and behavior refinement, and
  `ResidualAddsMatch` alone refuses it: the residual add has no `addWithOverflow` partner.
- Retained: in `SharedOrigin.lean`, two residual adds with one guard are refused by the
  contract. Mutants 2a–2f are refused by `checkAdds`; 2d also fails formation and 2f also fails
  `BuildsBIR` through `TrapsMatch`. The `SSARenaming/Fixtures.lean` wrong-guard fixture states
  `GuardedAddPair`.

#### 3. `BIR.EntryMatches` (`Contracts.lean:5068`)

Old:

```lean
def BIR.EntryMatches (ssa) (bir) : Prop :=
  bir.entry = ssa.entry ∧ bir.declarations = ssa.declarations ∧
  (ssa.regView).metaView.graphAt ssa.entry = (bir.regView).metaView.graphAt bir.entry ∧
  AList.lookup (ssa.regView).bodies ssa.entry = AList.lookup (bir.regView).bodies bir.entry
```

New:

```lean
def BIR.EntryMatches (ssa) (bir) : Prop :=
  bir.entry = ssa.entry ∧ bir.declarations = ssa.declarations
```

`BuildsBIR` (`Contracts.lean:5082`) is unchanged in form:

```lean
bir.project = ssa.project ∧ bir.TrapSlotsWF ∧ bir.TrapsMatch ssa ∧ PreservesOrigins ssa.origins bir.origins ∧
bir.frameSlots ≤ profile.maxBIRSlots ∧ BIR.EntryMatches ssa bir ∧ BIR.PreservesProgram ssa bir
```

The entry and declaration identities stay: they identify the carrier, and the LCB stage reads
them. The graph and body equalities were shape facts that no proof outside the producer
consumed.

Dependent proofs. `build_entryGraph_eq` (`Concrete/BIR/Build.lean:553`) states the producer's
graph and body equality, and `build_buildsBIR` (`:529`) proves the contract.

Controls:

- Positive (`ConcreteChecks/StageInterfaces/SSABIR.lean:1353`). It starts from the registered
  builder's output and its `build_buildsBIR` evidence, then adds an unreachable block.
  `BuildsBIR` accepts the mutant, and the identical-entry-graph clause refuses it.
- Negative (`SSABIR.lean:1407`). It starts from the registered builder's output for
  `returnSSA` (`returnBuilt`, `:1250`) and its `BuildsBIR` evidence. The edit `returnFortyTwo`
  changes the returned literal from 0 to 42; the result meets all six static conjuncts, and
  only `BIR.PreservesProgram` refuses it (`fortyTwo_refused`, `:1368`).
- Negative (`SSABIR.lean:1199`). It starts from the registered builder's output for
  `fullSplitSSA` (`fullSplitBuilt`, `:520`) and its `BuildsBIR` evidence. The edit
  `dropSecondBindings` drops the destructure's second binding; the result meets every static
  clause, and `BIR.PreservesProgram` refuses it (`dropped_refused`, `:1166`). The SSA source
  is safe (`fullSplitSafe`, from the inversion of every normal step) and returns 42. The mutant
  reaches the destructure that omits a linear field and gets stuck there (`dropped_stuck`).
- Trap tables (`ConcreteChecks/StageInterfaces/D5BIR.lean`). The well-formed input
  `trapPairSSA` (`:209`) returns 42 and carries both trap origins in unreachable blocks; the
  registered builder gives it a two-entry table (`trapPair_built`, `:228`). Each control edits
  that output in one place, proves every other `BuildsBIR` clause, and is refused by one clause,
  also through the registered stage's `Validated`. Exchanging the table entries
  (`reverseSites`, `:251`; control `:285`) keeps the origin set and every resolving slot, and
  only `TrapsMatch` refuses it: the slot of the trap at `orig0` now names `orig1`. A block with
  a dangling slot (`addDangling`, `:326`; control `:357`) keeps every SSA trap's matching slot,
  and only `TrapSlotsWF` refuses it.
- Retargeted (`D5BIR.lean`). The 42→43 literal substitution (`:161`) is refused through
  behavior, and the trap-kind mutant (`:185`) through `TrapsMatch` (`trapsMatch_site`,
  `ConcreteChecks/StageInterfaces/TrapsMatch.lean`). The substituted origin in
  `CheckedAddControls` (2f) and the abort kind in `Traps.lean` are refused through `TrapsMatch`.

#### 4. `PreservesOwnerMutability` (`Contracts.lean:2828–2899`)

Old:

```lean
private def sourceMutable (core) (fn) (root : PlaceId) : Bool :=
  let owner : Var := ⟨root.id⟩
  ((AList.lookup core.machineProgram.ownership owner).any (·.mutable)) &&
    (AList.lookup core.machineProgram.body.fns fn).any (fun function =>
      function.params.any (·.1 == owner) || bindsOwner owner function.body)

def PreservesOwnerMutability (core) (mir) : Prop :=
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions → ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root = sourceMutable core fn root) ∧
  ∀ fn roots root, (fn, roots) ∈ mir.mutableLocals → root ∈ roots →
    sourceMutable core fn root = true ∧
    ∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals
```

The old statement identified MIR root `n` with Core binder `n`. A lowering that numbers roots
differently could not meet it.

New. The binders a MIR root retains are read from the binding occurrences, so they are fixed,
not chosen:

```lean
def MIRGraph.rootsBoundAtSite (graph : MIRGraph lang) (site : SiteId) : List PlaceId :=
  graph.blocks.toList.flatMap fun block => block.body.flatMap fun op =>
    if op.origin.operation = site then op.instruction.boundRoots else []

def MIRGraph.entryParamRoots (graph : MIRGraph lang) : List (List PlaceId) :=
  (graph.blocks.toList.filter (·.id == graph.entry)).map fun block => block.params.map (·.2.root)

def retainedOwners (core) (fn) (graph : MIRGraph lang) (root : PlaceId) : List Var :=
  match AList.lookup core.machineProgram.body.fns fn with
  | none => []
  | some function =>
    let parameters := graph.entryParamRoots.flatMap fun roots =>
      ((function.params.map Prod.fst).zip roots).filterMap fun (owner, paramRoot) =>
        if paramRoot == root then some owner else none
    let bound := (stmtBindingSites function.body).filterMap fun (owner, site) =>
      if (graph.rootsBoundAtSite site).contains root then some owner else none
    parameters ++ bound

def retainsMutableOwner (core) (fn) (graph) (root) : Bool :=
  (retainedOwners core fn graph root).any (coreOwnerMutable core)

def Concrete.Interfaces.OwnersResolved (core) (fn) (locals) (graph : MIRGraph lang) : Prop :=
  ∀ function, AList.lookup core.machineProgram.body.fns fn = some function →
    (∀ roots ∈ graph.entryParamRoots, roots.length = function.params.length) ∧
    (∀ owner site, (owner, site) ∈ stmtBindingSites function.body →
      ∀ bound ∈ graph.rootsBoundAtSite site, ∀ other ∈ graph.rootsBoundAtSite site, bound = other) ∧
    (∀ root, ∀ owner ∈ retainedOwners core fn graph root,
      ∀ other ∈ retainedOwners core fn graph root, owner = other) ∧
    ∀ owner ∈ function.params.map Prod.fst ++ (stmtBindingSites function.body).map Prod.fst,
      coreOwnerMutable core owner = true →
        ∃ root ty, (root, ty) ∈ locals ∧ owner ∈ retainedOwners core fn graph root

def PreservesOwnerMutability (core) (mir) : Prop :=
  (∀ fn locals graph, (fn, locals, graph) ∈ mir.functions →
    Concrete.Interfaces.OwnersResolved core fn locals graph ∧
    ∀ root ty, (root, ty) ∈ locals →
      ((AList.lookup mir.mutableLocals fn).getD []).contains root =
        retainsMutableOwner core fn graph root) ∧
  ∀ fn roots root, (fn, roots) ∈ mir.mutableLocals → root ∈ roots →
    ∃ locals graph ty, (fn, locals, graph) ∈ mir.functions ∧ (root, ty) ∈ locals ∧
      retainsMutableOwner core fn graph root = true
```

The `i`-th Core parameter is retained by the root of the `i`-th parameter of the MIR entry
block. A binder that the Core function binds at site `site` (`stmtBindingSites`) is retained by
the roots that MIR instructions of the same function located at that site bind
(`rootsBoundAtSite`, from `MIRInst.boundRoots`; the instruction's origin `operation` is the
Core site). Only membership is read, so block and instruction order cannot change the pairing.
`Concrete.Interfaces.OwnersResolved` makes the occurrences exact: the entry block has one parameter per Core
parameter, so the parameter `zip` truncates nothing; each Core binding site binds at most one
MIR root; each root retains at most one Core binder, so distinct binders never share a
destination and a root's mutability is that of the one binder it retains; and every mutable Core
binder is retained by a declared root, so no mutable binder is dropped. A root that retains no binder is synthetic and must be immutable. Both mutability
directions are kept, and so is the rule that each mutable root is a local declaration. Only
binders of the root's own function count, as before.

The round 1 version quantified over a producer-chosen `OwnerMap`, constrained only by
declaration, functionality and injectivity. That map accepted a same-function mutability swap,
and the empty map accepted a dropped mutable binder. Review rejected it, and round 2 replaced
it with a binding-site reading. Round 3 paired the `k`-th binder at an origin with the `k`-th
root bound at that origin. Review rejected that too: the pairing depended on block order, and
`List.zip` silently dropped unmatched binders and destinations. Round 5 ties retention to the
binding occurrence (the Core site) and adds `Concrete.Interfaces.OwnersResolved`. Review of round 5 found that two
Core binders could still share one root, which `retainsMutableOwner` then marked mutable when
either binder was: an unreachable immutable binding redirected onto a mutable binder's root
passed. Round 6 adds the one-binder-per-root clause.

Dependent proofs (`Concrete/Core/OwnerCorrespondence.lean`): `RetainsOwner` and
`mem_retainedOwners` (`:29`, `:52`) characterize the retained binders. `SameBlocks` and
`SameFunctionBlocks` (`:74`, `:131`) relate graphs with the same entry and a permutation of the
same blocks, and `preservesOwnerMutability_congr_blocks` (`:176`) proves that such graphs get
the same decision. The decision procedure is `checkOwnerMutability` with
`checkOwnerMutability_iff` (`:259`, `:268`), over `Concrete.Interfaces.checkOwnersResolved` and
`Concrete.Interfaces.checkOwnersResolved_iff` (`:209`, `:225`). The one-binder-per-root clause quantifies over every
root; the check visits `MIRGraph.retainingRoots` (`:189`), the entry parameter roots and the
roots instructions bind, which contain every root that retains a binder
(`RetainsOwner.mem_retainingRoots`, `:194`). `ownership_immutable_of_all` and
`preservesOwnerMutability_of_immutable` (`:295`, `:306`) prove the contract when no Core binder
is mutable, no MIR root is marked mutable and the occurrences are exact. The slice 0/1 lowering
proves the contract through `lowerWith_preservesOwnerMutability`
(`Concrete/Core/LowerMIR.lean:2234`). Its one root per site comes from `rootsAtSite_unique`
(`:2199`), which combines distinct instruction sites with at most one bound root per lowered
binding (`lowerBindings_boundRoots`, `:2097`). Its one binder per root comes from the
producer's naming: every root a lowered row binds is named after the Core binder that row
targets (`lowerBinding_rootTarget`, `lowerBindings_rootTarget`, `:2125`, `:2140`), and the Core
body binds the target of its `k`-th row at site `k` (`machineBody_bindingSites`, `:2174`), so a
retained binder's number is its root's number. `Concrete/IntegratedCore/Controls.lean`,
`ConcreteChecks/StageInterfaces/Core/Lowering.lean` and `UncheckedAgreement.lean` decide the
contract with `checkOwnerMutability_iff`. The new public definitions get equation-owner lines in
`Contracts.lean`.

Controls (`ConcreteChecks/StageInterfaces/Core/Ownership.lean`):

- Positive: `renumbered_lowering_lowersCore` (`:230`). The real lowering of
  `let v0 = 255 + 1; return v0;` with every root renamed `n ↦ n + 10` meets the whole
  `LowersCore`. The producer's conjuncts carry across the renaming, and behavior composes with
  `renumbered_refines`.

The mutable-binder controls use `ownerPairCore`, the admitted form of
`let v0 = 255 + 1; let v1 = v0; return v1;` (`ConcreteChecks/StageInterfaces/D5Core.lean:440`,
`:538`). It is in the registered unchecked stage's domain (`ownerPairCore_uncheckedWF`, `:540`),
and every control takes its lowering and `LowersUnchecked` evidence from `lowerUnchecked_spec`
(`producer`, `:383`). No slice 0 or slice 1 source declares a mutable binder, so `mutableCore`
is the same admission machine with `v1` declared mutable (`withMutableOwner`, `:277`). Its Core
execution traps at site 0 like the producer input's (`flagRefines`, `:338`). Each control
mutates the registered output and proves every other `LowersCore` conjunct (`ExceptOwners`,
`exceptOwners_of`, `:358`, `:393`), so that `LowersCore` is exactly the owner statement
(`lowersCore_iff_owners`, `:366`):

- Positive: `mutable_owner_lowersCore` (`:502`). The registered lowering, renumbered (`v0` to
  root 10, `v1` to root 11), with root 11 mutable meets the whole `LowersCore`. The
  identity-numbered statement refused it.
- Negative: `mutable_owner_swapped_or_dropped_refused` (`:520`). The same lowering with root 10
  mutable, or with no mutable root, is refused by the owner statement alone.
- Changed pairing: `exchanged_roots_follow_binding` (`:558`). Exchanging the two roots (`v0` to
  root 11, `v1` to root 10) changes the inferred pairing: root 10 must now be the mutable one,
  and the marking `[11]` is refused.
- Block order: `block_order_cannot_swap` (`:641`). The body split into two blocks, and the same
  blocks in reverse array order, accept root 11 and refuse root 10; the reversed decisions
  follow from `preservesOwnerMutability_congr_blocks`.
- Unmatched binder: `unmatched_binder_refused` (`:732`). With `v1`'s binding instruction moved
  to the return site, no declared root retains the mutable `v1`, and `Concrete.Interfaces.OwnersResolved` refuses
  the mutant. The round 3 positional reading (`positionalAccepts`) accepted it.
- Unmatched destination: `unmatched_destination_refused` (`:752`). A second root bound at
  `v1`'s site is refused whether both roots or only the first are marked mutable. The
  positional reading accepted `[11]`.
- Distinct binders on one root: `distinct_binders_one_root_refused` (`:835`). `v1`'s
  unreachable binding instruction redirected from root 11 to `v0`'s root 10 (`redirectBind`,
  `:781`), with only root 10 marked mutable, meets every other conjunct and is refused by the
  owner statement alone: root 10 retains both binders. The round 5 statement (`round5Accepts`,
  `:796`) accepted it. The legitimate marking, root 11 mutable, is still accepted.
- Retained (`:881`): a Core program whose binders are all immutable cannot justify a mutable
  MIR root, which refuses `LowersCore` and `LowersUnchecked`.

#### 5. `Memory.VirtualRootsCopy` (`Pipeline.lean:496`)

Old:

```lean
def Memory.VirtualRootsCopy (memory) : Prop :=
  ∀ fn classes root, (fn, classes) ∈ memory.storage → (root, .virtual) ∈ classes →
    ∃ locals graph ty, (fn, locals, graph) ∈ memory.functions ∧ (root, ty) ∈ locals ∧
      language.operands.isCopy ty = true
```

New:

```lean
def Memory.VirtualRootsCopy (memory) : Prop :=
  ∀ fn root, memory.classAt fn root = some .virtual →
    ∃ ty, memory.rootType fn root = some ty ∧ language.operands.isCopy ty = true
```

Dependent proofs (`Concrete/Memory.lean`): `virtualRootsCopy_iff_mem` (`:334`) proves the two
readings equivalent under `TablesWF`, `checkVirtualRootsCopy` iterates the storage rows through
`classAt` and `rootType`, and `checkVirtualRootsCopy_iff` holds unconditionally.
`slice_promotionView_virtual_copy` (`Concrete/Memory/Lowering.lean`) no longer needs a
well-formedness hypothesis. `lowerGraph_handoff` (`Lifetimes.lean`) and `lowerMemory_handoff`
(`Validate.lean`) convert through `virtualRootsCopy_iff_mem`. ISS-0153 is closed.

Controls (`ConcreteChecks/StageInterfaces/Memory/VirtualRootsLookup.lean`). In `shadowed`, the
first function row declares the virtual root non-Copy and a duplicate row declares it `u8`. The
membership reading accepts it (`shadowed_membership_accepts`, `:42`). The contract and its check
refuse it (`shadowed_lookup_refuses`, `:50`). The table is outside `TablesWF`
(`shadowed_not_tablesWF`, `:67`). This change drops no shape clause, so it needs no positive
control: every `TablesWF` carrier keeps its verdict.

#### 6. The shared source semantic interface (`ConcreteSpec/Spec/Transition.lean`)

Old: the observation and diagnostic vocabulary, process events, `Steps`, `Semantics` and trace
prefixes were defined in `Concrete/Contracts.lean` (`Concrete.Contracts`), and `renderTrapLine` in
`Carriers.lean`. The specification could not use them, so the Slice 0 source semantics kept its
own `Path` and rebuilt the trap site after the run by replaying the slot-reporting evaluator
(`sourceResult`).

New: `ConcreteSpec/Spec/Transition.lean` (`ConcreteSpec.Transition`), a specification leaf that
imports only identifiers and trap kinds, defines them once, adds `Steps.trans`, and adds the
source terminal and its observation:

```lean
inductive SourceOutcome (Site : Type) where
  | returned : Fin 256 → SourceOutcome Site
  | trapped : TrapKind → Site → SourceOutcome Site

def projectObservation {Site : Type} (resolve : Site → Option DiagnosticSite) :
    SourceOutcome Site → Option Observation
  | .returned code => some (.returned (UInt8.ofNat code.val) ByteArray.empty)
  | .trapped kind site => (resolve site).map fun located =>
      .trapped trapStatus kind located (renderTrapLine kind located).toUTF8
```

`projectObservation_returned_ne_trapped` proves that an ordinary return, 134 included, never
observes as a trap; the module's examples check ordinary 134 with empty stderr against an
overflow and an abort. The definitions keep their meaning; only their namespace changes, and
every reference is renamed. `Concrete/Contracts.lean` keeps the refinement notions
(`PrefixSafety`, `MaximalRefinement`, `Refines`, edge contracts, simulations).

Core observation is the same projection, by definition. `HostedResult` is
`Transition.SourceOutcome SiteId` (`StageInterface.lean`): `CoreLanguage.hostedResult` maps an
in-range `u8` return to `.returned ⟨n, _⟩` and a trap to `.trapped kind site`, and carries no
process status. `CoreInput.observeHosted core` is `projectObservation (CoreInput.siteResolver core)`
(`Contracts.lean`), so the trap status (134) and the canonical line come from the one projection,
with no premise about how the terminal was produced. `coreTrapDiagnostic` is the stderr of that
projection, read through the same resolver.

Slice 0 (`Spec/Slice0SmallStep.lean`, `Spec/Slice0Observation.lean`): the small-step states carry
the structural slot of the written syntax (`operandSlots`, `leftSlots`, `bindingSlots`), and an
addition carries its slot through its continuation. `eval_adequate` relates
`Steps Step (start p) (.done r)` to `eval p = r` (the slot-reporting evaluator);
`step_deterministic` and `done_unique` make the terminal unique; `eval_erases` recovers `run`.
`terminal` maps a terminal to `SourceOutcome Site` (slot and operator span), guarded to exit codes
`0..255`; stuck terminals have none. `observe` is `projectObservation` of it, so no observation
replays the program. `Concrete/SourceCoreRefinement.lean` proves exact terminal agreement before
projection (`prepareSurface0_terminal_agrees`: the source terminal, read with Core sites, is the
Core observation through Core's resolver, and each source site resolves as its Core site,
`resolver_agrees`) and the refinement through it. `Agreement.Observable`'s exit case now carries
the bound `n < 256` that `located_agreement` already establishes; the source guard needs it
together with `eval_nonneg`.

Dependents: every module that named a moved declaration (renamed), the audit's three `Semantics`
matches (`stage_end_to_end_audit.lean:826`, `:984`, `:1724`), `SourceExecution`,
`SourceCoreRefinement`, `LowerMIR` (`hobsEq`), `D5Core`, `IntegratedCore/Controls`,
`Slice0EndToEnd` and `Frontend/SourceCore`. Controls (`Spec/Slice0Observation.lean`): raw `-1`
and `256` have no observation, `0` and `255` do; `(200 + 100) + 1` traps at slot 0,
`1 + (200 + 100)` at slot 1 (the atomic left operand reserves slot 0), `(1 + 2) + (200 + 55)` at
the outer slot 2, and a preceding binding shifts `255 + 1` to slot 1. The registered controls
`swappedOperandsRejected` and `droppedOverflowCheckRejected` (`Frontend/SourceCore.lean`) now
observe the stamped site directly. `Transition.lean` joins the sealed inventory (22 to 23) with
the final re-pin.

#### 7. The located Slice 1 decoder (brief-v2 step 4)

Old: `Surface1.SourceProgram` held no locations past the statement keywords. `decodeSurface1`
(`Spec/SliceGrammar.lean`) discarded the CST token spans. The `structDecl` and `letDestructure`
grammar actions dropped the declaration name's, closing brace's and destructure pattern's leaves.
The proved decoder statement covered only `Surface1.Derives` of the decoded program.

New: the Slice 1 AST (`ConcreteSpec/Surface1.lean`) keeps the locations listed below, plus each
construct's extent (`extent first last = statementSpan first last`):

- declaration, binder, wildcard, type, literal, read, move keyword and name;
- constructor name and extent;
- operator, call, return operand and closing brace.

`Surface1.Derives` fixes every location to its token. `ExprDerives`/`MoreDerives`/`AtomDerives`
also yield the expression's extent, and `ExprDerives.extent_exact` and its siblings prove that the
extent spans exactly the expression's tokens. The two grammar actions now keep their leaves
(`Spec/SliceGrammar.lean:96`, `:117`), and the decoder returns the located AST (`decodeSurface1`,
`:429`).

`earlyParser_slice1_decodes` (`Proofs/SliceGrammar.lean:3288`) proves that an accepted Slice 1
parse decodes to a program that is the unique program the token stream derives:
`∀ other, Surface1.Derives toks other ↔ other = prog`, by `surface1_derives_unique` from the
checked LL(1) table. It also proves that every retained location is an exact interval of the
entry file (`SpanInFile`, `surface1_derives_spansIn`).

`Concrete/Parse.lean:182` (`lexed_slice1_decodes`) proves the two stream premises from the
lexer contract: `Lexes.tokensOrdered`, and the new `Lexes.tokensInEntry`
(`Interfaces/Pipeline.lean:318`, proved from `reconstruct`).

`SourceProgram.writtenSites` (`Surface1.lean:292`) numbers addition and call sites in statement
order with the `operandSlots` convention: a binding takes `bindingSlots` slots, and an atomic
left operand under a compound right operand reserves its slot. Source evaluation does not read
locations.

Controls (`ConcreteChecks/StageInterfaces/Frontend/Slice1Decoder.lean`) run bytes through
`Lex.lexStream`, `sliceParser sliceOne` and `decodeSurface1`, and compare the results with
independently written byte offsets:

- grouped and repeated reads, plus a negative control that swaps two read locations;
- a multibyte comment and CRLF line endings;
- an atomic left operand reserving a slot, and two compound operands;
- struct, destructure and abort locations.

#### 8. Located Slice 1 preparation and registered elaboration (brief-v2 step 5, first part)

Old: `SourceForm` had only `.zero`. `SliceElaboration` (`Interfaces/Contracts.lean:374`) refused
every slice but 0 with `.unsupportedSlice`, so a Slice 1 program accepted by `sliceParser
sliceOne` stopped at the registered elaborator (`w7`).

New:

- `SourceForm.one (program : Surface1.SourceProgram) : SourceForm sliceOne`
  (`StageInterface.lean:2422`), dispatched by `AdmissionInput.prepare` (`:2443`) to
  `SurfacePreparation.prepareSurface1` (`:1592`), which yields the canonical straight-line view
  `AdmissionView.one`.
- `prepareSurface1` checks the struct declarations (round 13: `declsChecked`, by index, a repeated
  name before a reserved one, Core's tie priority), then the entry name, then the body in one
  left-to-right pass (`body1`, `:1552`). Within a binding it checks the binder
  (`FreshLocal` over declared structs and earlier locals, then `UnreservedLocal@2`), the
  annotation (`Surface1.StructDeclared@1` at the type), then resolves the right-hand side
  (`expr1`, `:1496`; `LocalBound@1`, `ExpectedTypeLiteral@1`). A destructure checks
  `StructDeclared@1` at the pattern name before its right-hand side. A call other than `abort`
  is an unbound name. Typing, read modes, ownership, literal range and arithmetic evidence are
  left to Core. `StructDeclared` and repeated or reserved struct names are reported as `.core`
  refusals in the context of the body's first terminator (`return` or `abort()`; any other call
  terminates nothing), at the Core position of the statement being prepared. Since preparation
  makes every declaration check Core makes, Core admits the declarations of every prepared program
  (`Proofs/Surface1Execution.prepareSurface1_checkDecls`).
- Operands other than integers and local reads are materialized; a scalar left operand is
  materialized before a materialized right operand. `Surface1.operandSlots`/`leftSlots`
  (`Surface1.lean:264`, `Expr.materialized`) count the same slots, so moves and constructors used
  as addition operands (always refused by Core) keep their refusals in written order.
- `SliceElaboration` (`Contracts.lean:382`) gives Slice 1 the rule "`decodeSurface1 tree = some
  program` and the result is `.pending project (.one program)`"; slices above 1 stay unsupported.
  `IntegratedCore.fromTree` implements it (`IntegratedCore.lean:24`).

Proofs:

- `straightView_wf` (`Frontend/Validate.lean:981`) proves `CoreInput.LocationsWF` and
  `ArgumentsWF` for any straight-line view from its binding names and operation and ending
  locations; the Slice 0 lemma now derives from it.
- `prepareSurface1_inv` (`:1571`) and `surface1SpansBind_ready` (`:1607`): when every retained
  location of the Slice 1 source binds, the pending input is `Ready sliceOne` for both purposes.
- `earlyParser_slice1_spansBind` (`Proofs/SliceGrammar.lean:3319`) gives the binding from the
  parser stage's own token-order premise, so `sliceParser_elaborationDomain` (`Validate.lean:1652`)
  covers Slice 1 and `registeredElaboratorStage_validated` holds for every slice.

Controls: `D5Frontend.w7_slice1_elaborates_and_prepare_refuses` (registered elaboration succeeds;
preparation refuses `Option` with `StructDeclared@1` at `[22, 28)` on both purposes; mutant E4 still
rejected) and `Frontend/Slice1Preparation.lean` (bytes through the registered route: fallthrough,
post-terminal statement, unknown destructure after a binding with a swapped-span negative control,
aborting context, binder/annotation/RHS order, unknown call, reserved struct name,
`256 + (257 + 1)` at the written slots, `consume` admitted, use-after-move left to Core).

Step 5, second part (round 9):

- Exact successful preparation. `StraightProgram.trapSites` (`StageInterface.lean`, next to
  `StraightBinding.traps`) lists every checked addition at its Core position and operation
  location, then an abort at its position and callee token.
  `Proofs.Surface1Preparation.prepareSurface1_trapSites`
  (`ConcreteSpec/Proofs/Surface1Preparation.lean`) proves `prepareSurface1 src purpose = .ok p →
  p.trapSites = src.writtenSites`: the traversal allocates sites exactly at the `operandSlots`
  slots. The control `atomic_left_prepared` now reads `trapSites`.
- `Surface1.elaborate` is the erasure of `prepareSurface1`. The second lowering in
  `Surface1.lean` (`lowerExpr`, `lowerBodyChecked`, `ElaborationRefusal`) is deleted;
  `ConcreteSpec/Surface1Elaboration.lean` defines `elaborateChecked src :=
  (prepareSurface1 src).map Elaborated.ofPrepared` (refusals are the registered `RefusalCause`)
  and `elaborate := (elaborateChecked src).toOption`, keeping `SourcePermitted`, `Admitted`,
  `WrittenAbort` and `processResult` unchanged in statement. A site is now the Core position of
  its statement (the written slot), so the `consume-abort` abort is site 2, and Core refusal
  origins are operation locations (`use-after-move` at the moved name). `elaborate_abort` is
  re-proved from preparation (`Proofs/Surface1Preparation.lean`).
- Checked/unchecked agreement. `checkProgramWith_policy_split` (`ConcreteSpec/Proofs/Checker.lean`):
  static success is runtime success with no evidence entries; a static refusal other than
  `additionOverflowUnproven` is the runtime refusal verbatim; after a static evidence refusal at
  position `k`, any runtime refusal is at a position `> k`, because the statement at `k` passes
  every runtime check (`checkStmtWith_evidence_refusal`: the evidence test is the only source of
  `additionOverflowUnproven`). `checkProgramWith_runtime_error` is the converse reading.

Step 5, third part (round 10):

- Ordered operand slots. `LocatedStraightBinding.operandSpans` holds the written operand of each
  Core read of the operation, in the checker's read order (`StraightBinding.reads`), and
  `StraightEnd.ret` carries its result span. `CoreInput.DiagnosticLocationsWF` now requires one
  slot per read (`LocatedStraightBinding.SlotsWF`) and that every span of
  `StraightProgram.diagnosticSpans` (declarations, binders, the result and every operand slot)
  binds, on both slices. Readiness proves it from the source: `surface1SpansBind_ready`
  (`Frontend/Validate.lean`) for Slice 1, `earlyProgram_coreInput_wf` for Slice 0
  (`AdmissionView.zero_slotsWF`).
- Typed refusal selectors. A Core refusal's spans are located at a `WrittenOccurrence`
  (declaration, binder, operation, operand slot, or the binder of a local) by
  `StraightProgram.locate`; `StraightProgram.primaryOccurrence` and `relatedOccurrences` select
  them, and `AdmissionView.render` is their composition. A rejected literal is reported at the first
  operand slot that reads it, on both slices: `StraightProgram.primaryOccurrence_operand` proves
  that slot reads the literal and no earlier read does. `Concrete.IntegratedCore.DischargeTransfer.render_of_checkProgramWith_error`
  now takes the slot premise, which every well-formed
  input supplies (`AdmissionView.Represents.slotsWF`). Controls in
  `Frontend/Slice1Preparation.lean`: `1 + 256` is refused at `256`, `300 + 300` at the left
  operand, and the right operand or the operator is rejected as a swapped span.
- Selected occurrences (round 13). The literal selector above searched the operation's reads by
  atom equality, and every other body refusal fell back to the operation. Both are replaced: each
  position refusal carries an `Admission.Locus` (`Admission/Types.lean`) chosen by the obligation
  that fails (`Admission.Fault` in `Spec/Slice1Checker.lean`): the operation, the binder, an
  operand slot in read order (the returned operand is slot 0 of the ending), a constructor's
  struct name, or, for preparation's `Surface1.StructDeclared` refusal, the annotation.
  `primaryOccurrence` is the projection `occurrenceAt` of that locus; nothing searches.
  `LocatedStraightBinding.constructorSpan` keeps a constructor's written name from
  `Rhs1.construct`, and `SlotsWF` and `diagnosticSpans` now cover it.
  `render_of_checkProgramWith_error` is re-proved from the located faults
  (`checkStmtWith_straight_fault`, `checkEnd_error_spec`). Controls on the registered route:
  `t + t` with `t : S` is refused at the left `t`, not the right `t` or `+`; `return t;` at `t`,
  not the statement; an undeclared `T {}` at `T`, not the extent.
- Declarative Core refusal (round 13). `CoreRefused policy p r` (`Spec/Slice1Refusal.lean`)
  states the refusal Core owes with the judgments alone (`HasType`, `AtomTy`, `UseAtom`, `Uses`,
  `StmtOkWith`, `PatOk`, `PatFresh`, `DeclsOk`), never the checker: per construct, the applicable
  failures in tie priority, each later one assuming the earlier obligations (binder freshness,
  then typing with atoms in operand order, then reads in operand order, then evidence, then
  disposal or the pattern; a return's typing, read, then the finishing checks in context order;
  declarations by index). `checkProgramWith_error_iff_refused` (`Proofs/CoreRefusal.lean`) proves
  the checker refuses exactly with it, under either policy, layer by layer (`requireExprType`,
  `readAtoms`, `checkStmtWith`, `checkEnd`, `checkDecls`). `FirstApplicableRefusal` now names
  `CoreRefused`; `CoreFirstRefusal` remains the checker's own account, a proof step.
- All admission errors (round 14). On a ready Slice 1 source,
  `IntegratedCore.admissionEntry_one_failure_iff` and `IntegratedCore.unchecked_one_failure_iff`
  characterize every error by `FirstApplicableRefusal src r` at the corresponding arithmetic
  policy and recover the exact stage-error wrapper. Decoding cannot fail, every checker refusal
  renders and issued evidence always encodes. `AdmissionView.RefusalAt` specifies the payload
  from the selected occurrences, with `render_eq_some_iff` proving the rendering matches.
  The written-order list specifies annotation refusals through `annotationCheck`, and
  `annotationCheck_eq` relates this check to the preparation traversal.
- Registered route agreement (round 13). `IntegratedCore.routes_one_agree`: the checked route
  (`admission`) and the unchecked route (`eligibility` then `typing`) share preparation, so a
  preparation refusal is the same payload on both; checked success is unchecked success on the
  same Core input; a checked refusal owed for any reason other than missing evidence is the
  unchecked refusal with the same rendered payload; after a checked evidence refusal at `k`, the
  unchecked route succeeds or refuses with the `CoreRefused .runtime` refusal at `k' > k`.
  Controls (`Frontend/Slice1Preparation.lean`): `1 + 256` refuses identically on both routes;
  `255 + 1` then `256` is an evidence refusal at 0 on the checked route and the literal at 1 on
  the unchecked route, with a negative control changing only the literal.

Step 5, fourth part (round 11):

- Refusal equivalence. `FirstApplicableRefusal src r` (`StageInterface.lean`) is the first failing
  check of the written-order preparation specification `SurfacePreparation.preparationChecks`
  (per declaration and statement, in written order; at one binder, freshness before the reserved
  name), else, after a successful preparation, Core's first refusal (round 13: the declarative
  `CoreRefused` of `Spec/Slice1Refusal.lean`; declarations, then the first refused statement
  after an admitted prefix, then the end) rendered at its written occurrence. Preparation precedes Core.
  `IntegratedCore.admissionEntry_one_error_iff` proves the registered Slice 1 admission entry
  refuses with `r` exactly when `FirstApplicableRefusal src r`, from
  `prepareSurface1_refusalOf` (`Proofs/Surface1Preparation.lean`) and
  `checkProgramWith_error_iff_refused` (`Proofs/CoreRefusal.lean`). Controls: in `256 + y` the unbound `y`
  is refused at preparation although Core would reject the earlier literal.
- Structural work bounds. Slice 0 preparation uses a trie of written locals,
  accumulates work through `WorkM` and reverses the emitted rows once. Its tick
  bound is linear in visited syntax and written identifier bytes. Slice 1
  preparation uses the measured declaration, expression and body traversals
  in `StageInterface.lean`.
  `SurfacePreparation.State1` tracks the number of emitted bindings for
  annotation and destructure diagnostics. The registered Core admission
  and static entries project positions through the same located checker in
  `Admission/CheckerWork.lean`. The proof-facing issuer projects full
  evidence entries from that traversal. Result equalities relate these projections
  through `Spec/IndexedChecker.lean` to the reference list-context checker
  in `Spec/Slice1Checker.lean`.
  Core retains the declaration index for struct lookups. Evidence emission
  consumes only positions and reverses its output once in `WorkM`. The diagnostic
  renderer budgets candidate identity widths. Preparation is bounded by
  `18000 * preparationWorkSize`, including key allocation and attachment.
  The source producer proves that every binder and variable operand lies in
  its dense allocation prefix. It builds the key array at an aggregate cost
  of at most three ticks per emitted binding. It then attaches the canonical
  keys to the located rows and returning operand. The packed body's
  projection recovers the original located rows, including numeric
  identities and spans.

  Let `n = admissionWorkSize`, the sum of declaration and nominal-name byte
  widths, variable and integer widths, and syntax overhead, including the
  fixed scalar-width allowance. The proved static bound is
  `106256 * n + 586` and the proved checked bound is `106363 * n + 653`.
  These include the terminal operand and binding lookups, refusal rendering,
  and, for the checked entry, evidence emission. The checker uses the
  binder's key for both novelty and insertion and reuses the keys stored in
  the context during finishing.

  `CoreInput.packRawWithWork` adapts straight-line Core with arbitrary numeric
  identities. Its exact charge is the located-view conversion, one visit and one reversal tick
  per binding, and the sum of `IndexedContext.keyBudget` over variable
  occurrences, including named binders and the terminal operand. This
  adapter is separate from the registered source handoff and Core checking.

#### 9. Slice 1 execution (brief-v2 step 6)

Old: a Core run ended in `exit (code : Nat)`, `trap (k : Trap)` or `aborted site`. A returned
value was converted with `toNat` (a negative value exited 0). A trap carried no position, so every
consumer that needed the trapping statement replayed the body (`LowerMIR.firstTrapSite`) and
compared the replay with the run. `Observe.Observation` had its own constructors and status
table. The Slice 1 source evaluator returned `Except Fault Nat`.

New (round 11):

- Core terminals (`Spec/Slice1Semantics.lean`). `Outcome` is `done (Transition.SourceOutcome
  Core.SiteId) | stuck | outOfFuel`. `runBody` and `Exec` carry the body position. A statement
  that traps is stamped `.trapped k.kind ⟨position⟩` at that transition, and an explicit abort is
  `.trapped .abort site` at its written site. `retOutcome` checks `0 ≤ k ∧ k < 256` before it
  forms the `Fin 256` code; a value outside the range is stuck. `firstTrapSite`, the replay it
  needed, and `execStmt_trap_is_overflow` are removed. The overflow-site lemma and
  `mir_simulate_rows` (`Core/LowerMIR.lean`) take the stamped run directly.
  `Agreement.Observable` is `projectObservation (CoreInput.siteResolver i)` of a terminal.
  `Observe.observe` projects through a resolver (`Spec/Observation.lean`). A refused launch is
  `.startupRefused 125` with empty stderr. Consumers updated: `Theorem.coreEvaluationWith`,
  `MIR`, `Memory`, `SSA`, `SourcePreparationProof`, `SourceCoreRefinement`, `Driver/Reference`,
  `IntegratedCore/{Agreement,Controls}`, the D5 and evidence fixtures, `ConcreteSpecEvidence`,
  and the `slice0_bir` and `slice1_driver` scripts.
- Source terminals (`Spec/Slice1SourceSemantics.lean`). `Result` is `done
  (Transition.SourceOutcome Span) | stuck`, with sites the written spans: the trapping operator, or
  the `abort()` call. `evalBody` applies the same return guard. `read` and `add` are public so the
  agreement proof can name them.
- Agreement (`Proofs/Surface1Execution.lean`). `execution_agrees` covers any program that
  `Surface1.elaborate` (the erasure of `prepareSurface1`) elaborates and that Core types with any
  arithmetic evidence, so it holds on both routes. On such a program, `run out.core
  (body.length + 1)` and `Slice1Source.run src` both reach a terminal. The two terminals are equal
  once each site is mapped, Core sites through `out.sites` and source sites as themselves:
  `o.mapSite out.sites.lookup = so.mapSite some`. Both runs give the same code, or the same trap
  kind with the Core site resolving to exactly the written span. `checked_execution_agrees` is the
  static route (`Checked out.core`).
  The proof simulates the run through the preparation scope: `Inv` relates each written name in
  scope and its variable as related values or as both moved. `expr_sim` follows `expr1`: a
  materialized operand is a `u8` temporary, the first trapping binding traps at its written
  operation (`TrapIn`), and a moved slot is moved on both sides. `body_sim` follows `body1`.
  Agreement for bound locals, moved slots, single ownership transfer (a destructure consumes
  its operand on both sides), exact overflow and abort sites (`trapSites_binding`,
  `trapSites_abort`), and the normal exit (the guarded return) all follow from these two
  lemmas. Core stuck states are excluded by `runBody_safe`, and `execStmt_safe`/`runBody_safe`
  (`Proofs/Slice1.lean`) now hold for any evidence. Preparation supplies the declarations' linearity and
  their agreement with the written structs (`prepared_decls`).
  Core typing is a real premise. Core's `let` does not recheck its annotation at run time, and
  Core does not check that a constructor's struct is declared. The source checks both
  dynamically, so typing is what makes the two runs agree on such programs. Every other source
  check is matched by a Core transition.
- Controls (`ConcreteChecks/StageInterfaces/Frontend/Slice1Execution.lean`). These run bytes
  through the registered lexer, parser and elaborator, then through the source evaluator, Core,
  and a configured and an unconfigured launch. The expected values are written independently:
  ordinary 134 is a return with empty stderr; `(1 + 2) + (200 + 56)` traps at the right operand's
  `+` (byte 45, Core position 1); the other nested orders and `1 + (255 + 1)` trap at their own
  operators and positions; `consume-abort` aborts at line 2, column 55, Core site 2. An
  unconfigured launch is refused with status 125 and no trap line, even where the run would trap.
  A Core site taken from another addition resolves to a different span and is rejected.

#### Zero-sized representation certificate (brief-v2 step 7)

Slice 1 SSA keeps each empty linear nominal in a materialized root with an empty layout:
`beginLifetime`, the `constructEmpty` operation writing the whole root, whole-root move loads
into registers and stores back, and an empty `destructure`. The backend scan refuses the
lifetime starts, so `consume` and `move-chain` currently stop at emission. Step 7 adds the
certificate that licenses erasing such a component; step 8 adds the erasure.

- `CoreLanguage.zeroSizedConstructor env op inputs output` (`ConcreteSpec/StageInterface.lean`)
  recognizes a constructor of a zero-sized linear nominal type. It defaults to `false`. Its law
  `zeroSizedConstructorSound` says that a recognized constructor has no inputs, a non-Copy
  result type, empty layouts at every target, and a unique empty value `unit`
  (`activeFields env output unit = some []`). The law also says the operation is defined on every
  store: it takes no values or addresses, returns `unit`, emits no effect and leaves the store
  unchanged. `sliceLanguage` recognizes `constructEmpty` of a declared empty linear nominal and
  proves the law from `earlyOperation`, `activeFields` and `layout`.
- `ZSTComponent` (`Concrete/Interfaces/Carriers.lean`) is a data-only descriptor: a function, its
  roots, its token registers, and the typestate claimed at the entry of each block the replay
  reaches. `EliminationReason.zeroSizedRepresentation component` carries it.
- `ZSTComponentValid language ssa c` (`Concrete/Interfaces/Formation.lean`) requires:
  - the roots are nonempty and distinct, all of the first root's type, with empty layouts in the
    SSA layout table;
  - in every block, reachable or not, each operation naming the component is one of its actions
    (`zstAction`), no block parameter is a token register, and the terminator reads no token
    register;
  - the entry block is claimed in the initial typestate, and every claimed block replays to a
    typestate that meets its terminator obligation (`zstReplay`, `zstTerminatorOk`).

  Lifetimes begin only on dead roots and end only on emptied roots. A constructor or store writes
  only an emptied root, a load or destructure takes only an initialized root, and a token is
  defined once and consumed once. A normal return requires every root emptied and every token
  consumed. A successor must be claimed with exactly the outgoing typestate, and a trap may occur
  in any typestate. The synthetic loads, which are not occurrences, are handled by the same
  replay.
- `ZSTValid language ssa cert` adds pairwise disjointness. `checkZST_iff` proves the executable
  checker equivalent, and `checkZST_sound` gives the direction the pass uses.
- `EliminationJustified` and `RegisterIR.EliminationJustified` take the Core language as an
  implicit parameter, and so do `AccountsForLang`, `ComposedEliminationsJustified`, the checkers,
  the decidability instances and the composition lemmas. A new constructor justifies
  `.zeroSizedRepresentation c` for `occ` exactly when the carrier is SSA, `c` is valid there, and
  `occ` is a located instruction of `c`'s function whose operation is an action of `c`
  (`AtLang.ZSTEliminates`). The executable `checkAccountsForLang` reads the descriptor from the
  reason and checks both conditions. `checkAccountsForLang_eq_true_iff`, monotonicity,
  `compose_iff` and the pullback composition keep their statements.
- Candidate discovery (`Concrete/SSA/ZSTErasure/Discovery.lean`) seeds components at
  empty-layout roots, closes them under whole-root move links by an indexed search, and
  propagates the claimed typestates over key tries. It runs in the SSA checker's budgeted
  monad, charged against the work `buildSSA` left beside the carrier (`remaining`), not a fresh
  `profile.maxSSAWork`, and an exhausted budget proposes nothing. It is
  untrusted, because `checkZST` decides validity.
- Controls (`ConcreteChecks/StageInterfaces/ZSTCertificate.lean`) take carriers from bytes
  through the registered lexer, parser, elaborator, route lowering, `lowerMemory` and `buildSSA`,
  and take certificates from discovery.
  - Accepted: `move-chain` on both routes, `consume`, two components for two nominal types, and
    a token live when an unchecked addition overflows.
  - Refused carrier plants: a one-byte layout, a returned token, a retyped root, a residual
    check on the constructor, a missing or repeated lifetime start, a destructure of an emptied
    root, a token stored twice, an overwrite, a token defined twice, and a token never consumed.
  - Refused certificate plants: a partial component, a missing token, a repeated component, and
    a claim the incoming edge does not reach.
  - The reason is accepted for the component's actions. It is refused for the addition, for the
    synthetic load, which is not an occurrence, and for a partial descriptor. It is never
    justified outside SSA.

#### Zero-sized representation projection (brief-v2 step 8, first part)

`Concrete/SSA/ZSTErasure.lean` adds the projection and the pass. `Concrete/Driver/Slice1.lean`
registers it.

- `erase certificate ir` removes every operation that names a certified component. It drops
  the component roots from locals, layouts and mutable locals, and keeps boundary origins and
  terminators.
- `account` maps kept located instructions to their input indices, maps boundary and trap
  occurrences to themselves, and eliminates removed located instructions with
  `.zeroSizedRepresentation`.
- `release` releases the projection with its account only when `checkZST` passes. Otherwise it
  declines to the identity adapter. It does not run `SSA.checkHandoff` or `checkAccountsForLang`.
  `pass` runs discovery from the work `buildSSA` left and then `release`.
- `ZSTErasure/WF.erase_wf` proves that the projection of a well-formed carrier along a valid
  certificate is well formed. `ZSTErasure/Account.account_accountsFor` proves that, on such a
  carrier, `account` returns some witness and that it satisfies `AccountsForLang` for the
  projection. The proofs decompose into 32 lemmas, produced with automated provers
  (Goedel-Prover-V3) and Claude helpers and kernel-checked.
- `ZSTErasure/Release.release_sound` proves that a released output of a well-formed input is
  the projection along a valid certificate, is well formed, keeps the project, entry and
  declarations, invents no mutable local, and is accounted for.

Controls (`ConcreteChecks/StageInterfaces/ZSTErasure.lean`) use carriers from bytes:

- Without the projection, `consume` builds BIR but the feature scan refuses it.
- With the projection, `consume`, `move-chain` on both routes, `two-structs` and the
  live-at-overflow program build BIR, pass the scan and emit.
- The pass declines for a program without zero-sized roots and for an escaping token.
- The `move-chain` account is checked exactly.
- `released_checks_agree` decides that `SSA.checkHandoff` and `checkAccountsForLang`, which
  `release` no longer runs, accept the release of each registered-route fixture that releases.
  `absentEntry_released_illFormed` decides that `move-chain` with its entry renamed, which is ill
  formed but keeps a valid certificate, is released ill formed with an account that checks: the
  formation premise of `release_sound` is needed, and restoring the output-formation guard in
  `release` makes this control fail while restoring the account guard alone does not.
  `duplicateBlocks_released_unaccounted` decides that `move-chain` with every block id repeated is
  released with an account `checkAccountsForLang` rejects, so restoring the account guard makes it
  fail. Its output is ill formed too: `ZSTErasure/Release.release_accounted_of_formed` proves that
  the account check accepts every release with a well-formed output, from any input, so no release
  fails the account guard alone.
- `consume_ssaPassExact` relates the two SSA endpoints of the registered run of `consume` by
  `Driver/Slice1.SSAPassExact`. Its evidence is the data `Driver/Slice1Evidence.SSAPassPayload`:
  the digest of the carrier `buildSSA` hands off, the work beside it, the digest of the carrier the
  SSA passes hand on and the work they leave. `SSAPassPayload.toFields` lists its fields in
  declaration order and `ofFields` decodes them; they are inverse (`ofFields_toFields`,
  `toFields_ofFields`). This branch defines no tree or byte encoding of the payload. A run's
  fields are `runFields ssaDigest built passed`, `none` when a carrier has no digest under the
  parameter `ssaDigest`. The producer's payload `ssaPassPayload` is the run's fields decoded. The
  check `SSAPassPayload.Names` is equality of the payload's fields with the run's fields;
  `Names_iff` states it field by field. `SSAPassPayload.exact_of_names` proves, for every
  successful driver run `Driver.carriers (Driver.Slice1.passes profile) route input = .ok c` on
  either route, that the run has endpoints `built` and `passed` read from what it stores
  (`Driver.carriers_ssa`). The run's carriers are the post-pass programs (since `9c6d25c7d`):
  `buildSSA` hands off `built` from the run's Memory carrier `c.memory` (what the Memory passes
  hand on), the SSA passes hand on `passed` from `built` with `passed.1 = c.ssa`, `buildBIR` hands
  off `bir` from `passed`, the BIR passes hand on the run's BIR carrier `c.bir` from `bir`, and
  `emit` produces `c.output` from `c.bir`. Every payload naming `built` and `passed` carries
  `SSAPassExact profile built passed`. The bundle's equations come from the run, not from a
  premise. `SSAPassExact` holds of those endpoints whatever the payload. `ssaPassPayload_names` proves that the producer's
  payload names its endpoints. `ssaPassPayload_work_le` bounds its work fields by the profile's
  `maxSSAWork` for a payload the producer issues at a successful `buildSSA` run and the
  registered SSA passes' run from it (its premises `ssaBuilt` and `ran`); the producer alone
  packages whatever work its arguments carry.
  The payload controls take the run from the bytes through `Driver.carriers`, evaluated by the
  kernel (`Driver.KernelEval.carriers_of_test`), and every payload from the producer. The Slice 1
  controls read the run's endpoints through `exact_of_names`; `otherBundle_notExact` reads them
  through `Driver.carriers_ssa`, since `exact_of_names` is not stated for its bundle.
  `moveChain_payload_exact` proves on both routes of `move-chain`, for every carrier digest defined
  on all carriers, that the producer's payload names the run's endpoints and that `SSAPassExact`
  relates them. `moveChain_field_refused` proves at the checked run that the producer's payload
  changed in one field fails exactly that field's conjunct of `Names_iff`, while the other three
  hold. The changed field is either digest field, set to any other digest, or either work field,
  set to one more than the run's. `otherBundle_notExact` takes the bundle `otherPasses`, whose SSA
  passes hand on the erasure's carrier with no work left. At its checked driver run of
  `move-chain`, the producer's payload names the run's endpoints and `SSAPassExact` does not hold,
  so `exact_of_names` would be false for that bundle. `answer_ssaPassExact` proves that the Slice 1
  route runs the Slice 0 answer program and relates its endpoints.
  `propReplays_accepts_otherRun` proves that a digest `Certificate.Checked` against the
  proposition `SSAPassExact` of one run's endpoints is checked against that of any other
  endpoints `SSAPassExact` relates, by every reader, so `Certificate.Replays` accepts the same
  node for both. Its only premise beyond the check is the other endpoints' `SSAPassExact`; the
  first run's comes from `Certificate.Checked`. No receipt field,
  graph node, admission rule, record format or claim registration is built or checked here.
  Those are 7d.4's (the obligations below).
- On `move-chain` the renaming check spends 11602 units and discovery 725 of one budget. At
  11601 `buildSSA` refuses. At 12326 discovery has 724 units left, the checker refuses it by its
  tick rule and the registered bundle keeps the carrier, so the feature scan refuses the BIR; at
  12327 the bundle releases the projection and emits.
- `moveChain_inFragment` and `consume_inFragment` decide that the premise
  `UnsupportedOnlyErased` of `Driver/Slice1.release_supported` holds for the certificate
  discovered on the registered route; `consume_uncovered` decides that it fails for the empty
  certificate.
- `consume_covered` and `moveChain_covered` decide `ReleaseCovers`, the premise of
  `Driver/Slice1.release_complete_of_covers`, on the registered route;
  `moveChain_covered_threshold` decides that it fails at work 12326, where discovery is refused by
  its tick rule, and holds at 12327; `addition_supported` decides that the addition program's BIR
  has nothing unsupported and is covered.

`ZSTErasure/Simulation.refines` proves the execution refinement by two-way finite stuttering, and
`release_postLang` and `pass_postLang` the pass postcondition; `pass_exactAccount` states it for the
account the pass returns from a well-formed input (`MeteredPass.ExactAccount`), and
`Driver/Slice1.zst_exactAccount` at the registered pass. `Driver/Slice1.ssaPasses_exact` proves, on
one registered run, that the returned account (or the identity account, when the erasure declines)
witnesses the postcondition between the carrier `buildSSA` hands off and what the SSA passes hand
on from it (`SSAPassExact`), with the input's formation from `buildSSA`; the relation determines
the output and the work left (`SSAPassExact.run_eq`: what it relates to `built` is what the SSA
passes hand on from `built`). `pass_exhausted` proves that the
pass declines when discovery exhausts the budget. `buildSSA` hands the carrier with the work it
left, and discovery runs from that work: `Driver/Slice1.ssaStage_one_budget` proves that the
renaming check and discovery together spend at most `profile.maxSSAWork`; `release` is not
metered. `Driver/Slice1.release_supported` proves that when the BIR of the carrier `buildSSA` hands off is
in the fragment
of the certificate discovery proposed (`UnsupportedOnlyErased`, a premise on that certificate) a
released output builds BIR that is `BIR.WF` with `firstUnsupported = none`.
`Driver/Slice1.release_complete_of_covers` proves the same for both outcomes, release and
decline, when the discovered certificate covers the carrier's BIR (`ReleaseCovers`), and
`release_complete_of_supported` when that BIR has no unsupported feature. The metering audit checks discovery from the root
`candidates` under the strict discipline, with its budget pinned to the handed work. `Driver/Slice1.passes`
registers the pass once, as the only SSA pass, between `buildSSA` and `buildBIR`. Both Slice 1 routes are validated
(`Driver/Slice1.validated`). The controls project through that registered edge. The open
obligations are listed in the module header: metering `release` in the same budget, release
completeness on the erasable fragment (`ErasableFragment`, a predicate on SSA carriers; the
remaining lemma is `release_covers`). Receipt replay of the SSA-pass evidence is on the
obligations for 7d.4 below.

Size against the plan (rule 10, a recorded overrun). Brief-v2 estimated step 8 at 750–1,350
lines. Measured with `git diff --shortstat` from `bfbdd3e87`, the parent of the step's first
commit `06762c53b`, to `b36ef4a66`: the step's modules (`Concrete/SSA/ZSTErasure.lean` and
`Concrete/SSA/ZSTErasure/`) add 12,354 and remove 91 lines, net +12,263, and the registration and
controls (`Concrete/Driver/Slice1.lean`, `ConcreteChecks/StageInterfaces/ZSTErasure.lean`,
`ConcreteChecks/StageInterfaces/ZSTCertificate.lean`) add 722 and remove 37, net +685. The port of
the formation and account proofs in `035dcfc9a` (`ZSTErasure/WF.lean`, `ZSTErasure/Account.lean`)
alone adds 2,046 lines, above the estimate's upper end. The step's modules alone net about nine
times its upper estimate, mostly from the two-way stuttering simulation and its projection lemmas,
so the overrun is large: under rule 10 it is a non-blocking finding escalated to the coordinator and the owner. The
figures exclude goldens and documentation.

#### Obligations for 7d.4

This branch ships the payload, its fields and `SSAPassPayload.exact_of_names`. It states no Lean
for 7d.4. `wip/slice0-step7d4` states and proves its own Lean after this branch merges, and
meets these obligations:

1. **Encoding.** It encodes `SSAPassPayload` in its canonical tree format, through `toFields` and
   `ofFields`, and proves a decode/round-trip theorem: decoding the encoding of a payload gives
   that payload back, and a decoded payload re-encodes to the bytes it was decoded from.
2. **Admission only with replay, in both graphs.** An SSA-pass node is admitted only when its
   payload's fields equal the selected run's fields (`SSAPassPayload.Names`). The rule applies in
   the receipt graph and in the certificate graph alike, at every boundary that validates the
   facts projected from either graph.
3. **Correspondence through this theorem only.** An `ssaPassCorrespondence` fact is established
   only through `SSAPassPayload.exact_of_names`, at the run the receipt's selection makes. The
   selected instance must run the Slice 1 bundle, and that is derived from the registration, not
   assumed (`otherBundle_notExact` shows the conclusion fails for another bundle).
4. **Fact order.** The projected facts follow one stated order of the nodes, and every control
   that moves or adds a node recomputes the facts in that order, so a control fails only its
   target check.
5. **A fresh format number.** The record format that adds the payload uses a number no earlier
   schema used.
6. **Single-check controls.** Each control starts from a producer-built receipt and changes it
   so that exactly one check fails.

#### The obligations for 7d.4 on `wip/slice0-7d4-ssa`

`wip/slice0-7d4-ssa` states and proves the Lean for the six obligations above.

1. **Encoding.** `SSAPassPayload` and its canonical tree (`Concrete/Driver/Slice1Payload.lean`)
   are in their own module, so the evidence schema carries a payload without importing the Slice 1
   bundle. `SSAPassPayload.decode_encode` reads back the payload from its encoding and
   `SSAPassPayload.encode_of_decode` re-encodes a decoded payload to the bytes it was read
   from. The payload is the evidence `EdgeEvidence.ssaPass` of the obligation `Obligation.ssaPasses`
   (`Concrete/Evidence/Schema.lean`), in the record codec (`Concrete/Evidence/Records.lean`), and an
   SSA carrier's digest is `Digest.shaList` in the new `ssa` domain of its canonical encoding
   (`Concrete/Certificate.lean`, `ssaDigest`; codec in `Concrete/Evidence/Carriers.lean`).
2. **Admission only with replay, in both graphs.** `SSAPassAdmitted` (`Concrete/Certificate.lean`)
   admits a node with the SSA-pass obligation or SSA-pass evidence only when it has both, no
   dependency, and a payload whose fields are the selected run's (`ssaFieldsOf`). Those
   fields are `none` outside Slice 1, so no SSA-pass node is admitted at another slice's run. At a
   Slice 1 key they are `none` unless the run's SSA endpoints are those of the registered Slice 1
   bundle at the selected profile. `registeredEndpoints` decides that by running
   `Driver.Slice1.passes`'s `buildSSA` and `ssaPasses` on the run's memory and comparing canonical
   encodings and work. `registeredEndpoints_sound` gives back the bundle's runs. So a
   registration whose instance at a Slice 1 key runs another SSA bundle has an SSA-pass node
   admitted only when that run's endpoints and work values agree with the registered bundle's. The
   same rule applies to the certificate's graph and the
   receipt's (`ReceiptSSAPassAdmission`) at every boundary that validates projected facts:
   `RegistryReceiptChecks`, the LCB term (`Replay.check`, `Concrete/Evidence/Replay.lean`) and the
   LLVM term (`Replay.checkLLVM`), with `check_sound`, `sound`, `soundLLVM` and `check_unadmitted`. The
   record format admits SSA-pass nodes as the only certificate nodes (`Replay.Attested`).
3. **Correspondence through the registered passes' endpoints.** `ssaPassCorrespondence_of_admitted`
   (`Concrete/Certificate.lean`) takes an `ssaPassCorrespondence` fact to `SSAPassExact`. It
   holds for every instance at a Slice 1 key, whatever bundle that instance runs. Admission accepts
   a payload only when its fields are those `ssaFieldsOf` computes, and those are computed only when
   the run's SSA endpoints are the registered bundle's (`registeredEndpoints`). So
   `ssaFieldsOf_names` recovers those endpoints from the registered bundle's runs
   (`registeredEndpoints_sound`) and relates them by `Driver.Slice1.ssaPasses_exact` directly; it does
   not go through `SSAPassPayload.exact_of_names`, which states the same relation for every payload
   naming the registered runs' endpoints. Obligation 3's wording names `exact_of_names`; the proof
   reaches the same relation one step earlier. Another bundle's run is admitted when its endpoints
   and work values agree with the registered bundle's, and its fact then states `SSAPassExact` of
   those same endpoints. `ssaPassCorrespondence_of_fact` is the theorem at a selection of
   the Slice 1 registration (`Driver.slice1Claims`, `Concrete/Driver/Slice1Registration.lean`).
   `ssaPassCorrespondence_other` refuses the fact at another slice's run. The conclusion
   has two parts. `SSAPassFact` says some node of the two graphs carries the SSA-pass
   obligation and payload `q`, and the fact is its projection; that node is the only one with the
   obligation because `OrderedGraph` requires distinct obligations. `SSAPassEndpoints`,
   over the bundle `passes` it is given, says that bundle's `buildSSA` on the run's Memory carrier
   gives `built`, its SSA passes on `built` give `passed`, `passed` is the run's SSA carrier, `q`
   names `built` and `passed` under `ssaDigest`, and `SSAPassExact` relates them. A certificate
   records no SSA carrier; it records the payload's digests. `Replay.check_ssaPassCorrespondence`
   (`Concrete/Evidence/Replay.lean`) and `Replay.checkLLVM_ssaPassCorrespondence` carry
   it to a passing LCB or LLVM check at `Driver.Slice1.passes`. They take no premise on the slice:
   they derive `i.slice = sliceOne` from the passing check's selection (`slice1Claims_slice`,
   `Concrete/Driver/Slice1Registration.lean`). `ConcreteChecks/Evidence/SSAPass.lean`
   (`receipt_correspondence`) applies it to the producer's Slice 1 receipt.
4. **Fact order.** The facts are those of the certificate's graph followed by the receipt's, in list
   order, one per projecting node (`factsFromEvidence`, `Concrete/Certificate.lean`;
   `factsFromEvidence_append`). The controls that move or add a node recompute the facts in
   that order (`ConcreteChecks/Evidence/SSAPass/Moved.lean`, `moveIn`;
   `ConcreteChecks/Evidence/Replay/Attested.lean`, `withBinding`), and one control reorders the facts
   and fails the graph checks alone (`ConcreteChecks/Evidence/SSAPass.lean`, `reordered_outcome`).
5. **A fresh format number.** `Records.format` is `10` (`Concrete/Evidence/Records.lean`). This
   branch and main each numbered a change to format `4` as `5`, and then each numbered a change to
   format `5` as `6`; the merged library was `7`, format `8` adds
   the malformed bare manifest value (R-0759), format `9` the compiler-checked evidence of an
   image-validated receipt (R-0754), and format `10` the stack-policy refusal stage, with the refused
   image's digest and the position of the key (R-0743). The CLI's registration records format `0`
   (`Driver.cliClaims`). The refusal-certificate controls refuse formats `1` and `3` to `9`
   (`ConcreteChecks/Evidence/ReplayRefusal.lean`, the control of an earlier record format).
6. **Single-check controls.** Each control starts from the producer's receipt of `move-chain` under
   the Slice 1 registration (`ConcreteChecks/Evidence/SSAPass/Fixtures.lean`, `produced_isSome`,
   evaluated once by the kernel) and states every conjunct the checked term decides (`outcome`). The cases:
   * A payload field changed in the certificate's graph (`forgedPayload_outcome`) or in the receipt's
     (`movedPayload_outcome`) fails admission in that graph alone.
   * The node moved into the receipt's graph is accepted (`moved_outcome`).
   * Reordered facts fail the graph checks alone.
   * The node carried into the Slice 0 publication's certificate fails admission in the
     certificate's graph alone (`carried_outcome`).
   * The wrong-bundle control runs another SSA bundle (`ConcreteChecks/StageInterfaces/ZSTErasure.lean`,
     `otherBundle`, the bundle `otherBundle_notExact` refutes) under a registration that keeps the
     Slice 1 claim. The producer records its receipt with the fields of that run
     (`SSAPass/OtherBundle.lean`, `forged`, through `Produce.lcbOn_check_recorded`). The receipt
     fails admission in the certificate's graph alone (`forged_outcome`), and the checked
     term refuses it (`forged_refused`).

*Accepted and refused inputs.* At most one SSA-pass node is accepted across the two graphs.
`OrderedGraph` (`Concrete/Certificate.lean`) requires the obligations of the combined graph to be
distinct, so a second SSA-pass node is refused under any id. These are also refused:
* a node with SSA-pass evidence under another obligation;
* an SSA-pass node with a dependency or with other evidence;
* a certificate node of any other obligation;
* a node whose payload's fields are not those of the selected run, which `registeredEndpoints`
  computes only when the run's SSA endpoints and work values are those of the registered Slice 1
  bundle (another bundle's run is admitted when they agree).

*Kernel cost.* The kernel evaluates the producer's Slice 1 receipt of `move-chain` in about 14 s and
3.1 GB. Deciding the checked term on its file takes about 53 s more and peaks at 11 GB (one Lean
process, `LEAN_NUM_THREADS=2`, measured on 2026-12-11). Admission now also runs the registered
bundle's `buildSSA` and `ssaPasses` once per decision. The controls avoid evaluating the checked
term: each derives it from `Produce.lcbReceipt_check_fields` or `Produce.lcbOn_check_recorded`. The
largest control module takes 63 s and 4.7 GB. `SSAPass/OtherBundle.lean` takes 27 s.

#### The production profile in both checked terms

Both checked terms now require the certificate to record the production profile with its tool pins
(`ProductionProfile`, `Concrete/Certificate.lean`), in `Checks`
(`Concrete/Evidence/Replay.lean`, at `lcbRoles`) and `LLVMChecks` (at `llvmRoles`). It
has three parts:
* the BIR slot bound is `Driver.productionBIRSlots`;
* the profile lists exactly the pinned invocations, in order;
* the listed invocations' roles are exactly the backend plan's handoff roles, in order:
  `lcbRoles` (body assembler, runtime lowering, runtime assembler, linker)
  and `llvmRoles` (component object, launcher object, linker).

Each part is decided by the receipt alone. The terms also bind the target to the verifier's, and
the SSA work limit and the image stack bound to the project's (`ProjectMatches`: the manifest's
`[policy] max-stack-bytes`, or `Driver.productionImageStackBytes` without the key). With those three,
`ProductionProfile` fixes the whole profile
(`ProductionProfile.iff`). `Replay.sound` and `Replay.soundLLVM` conclude it.
`ToolPinsMatch.iff_pinned` reduces the pin check under it to resolving
each pin. Each plan's roles are distinct, so no two pins name one invocation and no invocation is
pinned to two digests (`ProductionProfile.pins_unique`). Without the role part, two pins of
one invocation with two digests passed both terms while `ToolPinsMatch` held at no resolver, and an
empty or partial LCB tool list passed while `Premises.RegistryLCBHandoffs` held at none. On LCB each
of the four roles `RegistryLCBHandoffs` reads is now listed exactly once
(`ProductionProfile.lcb_invocations`). The production plans pin exactly these roles
(`Native.llvmPlan_roles`, `Native.lcbPlanSelected_roles`, `Concrete/Native/Build.lean`). The term
previously checked only the stack bound.

The producer's guards and completeness lemmas carry the same premise (`Produce.lcbOn`, `lcbReceipt`,
`llvmReceipt`). `lcbRecord_check_profile` (`Concrete/Evidence/Produce.lean`) and
`llvmRecord_check_profile` state what each term decides of a receipt the unguarded producer
records (`lcbRecord`, `llvmRecord`): the record limits, `kernelBody` on LCB, and
`ProductionProfile`. `ConcreteChecks/Evidence/ReplayProfile.lean` has the controls. Each receipt is
recorded by the unguarded producer on the answer program's checked run, at a profile and pins that
differ from the production profile with the plan's fixture pins (`lcbPins`, `llvmPins`,
`ConcreteChecks/Evidence/Fixture.lean`) in at most one place, and each is within the limits. On both LCB
and LLVM the verdict is `ProductionProfile`'s, except for the stack budget, which that predicate does not
fix and the project binding (`ProjectMatches`) does:
* the production profile with the plan's pins is accepted;
* the slot bound one past production is refused;
* a stack budget of 4096 bytes is accepted for the project whose manifest sets that limit, and refused, by
  `ProjectMatches`, for the project that sets none, whose budget is the 8 MiB default;
* a pin whose invocation the profile does not list is refused;
* a listed invocation with no pin is refused;
* contradictory pins (a second pin of the first pin's invocation, with another digest, the profile
  listing both) are refused;
* no pins and a profile listing none are refused;
* on LLVM, the LCB plan's pins are refused.

Every other replay fixture records the plan's fixture pins (`Replay.profile`, `ReplayLLVM.profile`,
`SSAPass.profile`, `ReplayLimits.profile`).

Because the slot bound is now fixed, the width control of the record limits
(`ConcreteChecks/Evidence/ReplayLimits.lean`) moves from the recorded slot bound to the claim's
evidence version, which is recorded through a registration of the claim at that version. The
manifest caps the project's budgets at `2 ^ 63 - 1`, nine LEB128 bytes, so neither budget can widen
to eleven bytes.

#### What 7d.4 still requires after `wip/slice0-7d4-ssa`

The [7d.4 text](../decisions.md#step-7d-implementation-and-whole-path-gate) and the owner's
[bar decision](../decisions.md#decided-2026-12-09-top-bar), item 4, ask for `concrete verify`: a
command that replays each build in the Lean kernel, re-running the registered compiler on the exact
source and comparing the result with the exact published carrier bytes, so that a replayed output
does not depend on the Lean-compiler premise. The command and the build-side receipt exist (items 1 and
2); what it does not yet re-derive in the kernel is items 4, 7 and 9.

What exists:

* The Lean SHA-256 and canonical framing (`Concrete/Artifact/Sha256.lean`,
  `Concrete/Artifact/Encoding.lean`), domain-separated digests with a kernel route proved equal to
  the executable one (`Digest.shaList_eq`, `Concrete/Evidence/Digest.lean`), and kernel-evaluable
  carrier codecs (`Concrete/Evidence/Carriers.lean`).
* The checked replay terms and their soundness: LCB (`Replay.check`, `Concrete/Evidence/Replay.lean`;
  `sound`), LLVM (`soundLLVM`) and refusals (`checkRefusal`). Each re-runs
  the selected registered instance on the source by kernel evaluation through the certified sparse
  parse (`KernelEval.carriers_of_sparse`, `Concrete/Driver/Registry.lean`) and compares the
  recomputed digests, and on the verified LCB path the kernel's assembly, with the recorded ones. A
  refusal certificate's evidence is `compilerChecked` at every stage, since compiled code produces it. Which
  refusals the controls have the kernel replay is in `Concrete/Evidence/Replay.lean`, header.
* The producer and completeness for its receipts (`Produce.lcbPublish`,
  `Concrete/Evidence/Produce.lean`; `lcbPublish_check`; `llvmReceipt_check`).
* A planted difference between a published body and the kernel's assembly is refused by the body
  check alone (`ConcreteChecks/Evidence/Replay.lean`, `otherBody_refused`), and the carrier
  substitution controls (`ConcreteChecks/Certificate/Substitution.lean`).

What is missing, with estimates (Lean lines unless stated):

1. **`concrete verify`: built in rounds 3 to 5.** It is an audit every release needs, not a part of a
   build ([owner, 2026-12-30](../decisions.md#decided-2026-12-30-kernel-replay-release-audit)). With
   `--compiled`, compiled code evaluates the kernel's terms below on the same bytes
   (`VerifyCommand.Evaluator`), under the Lean-compiler premise, and the verdict says that no kernel did; the
   reads, the reproduction and the refusals are common to the two. The rest of this item describes the
   kernel's verdict. `concrete verify OUTPUT-DIRECTORY SOURCE.con`
   (`Concrete/Native/DevCli.lean`, `Concrete/Native/VerifyCommand.lean`) selects the source's build itself
   (`Driver.selectBuild`) and requires the published inventory to be exactly that build's files. It
   reads every file once into a snapshot, each within a bound: a receipt or certificate beyond the
   record limits is refused, a text file beyond 1 MiB or a native output beyond 1 GiB is incomplete.
   Then, per backend, in three layers, the third for an LCB image with an image-validated receipt; the command's
   verdict is the conjunction of them.
   * **The kernel's term.** The command adds the theorem `Verify.lcb p = true` (or
     `Verify.llvm p = true`) in process to an environment imported from its copy of the compiler's
     library (below), with `p` as literals in 64-byte chunks (`Concrete/Native/Verify.lean`). The
     kernel is given the source, the root manifest and the assembly or modules (`lcb_body.s`,
     `lcb_rt.ssa`, `lcb_rt.s`; `component.ll`, `launcher.ll`) as bytes it hashes. It is given the
     receipt's bytes, which it decodes within the record limits; it hashes the canonical encoding
     of the certificate inside the receipt and compares that digest with the receipt's (`Replay.EnvelopeChecks`).
     It is given the certificate file's bytes, which it compares byte for byte with the record-file
     encoding of that certificate (`Verify.LCBRead.published`); it does not hash the receipt or the
     certificate file. The objects, link inputs and executable are given as compiled digests (item 9). It
     re-derives the body only on `aarch64-macos`; it accepts `lcb_rt.s`, and the Linux `lcb_body.s`,
     by the receipt's digests (item 7). On a refusal, a compiled evaluation of the same checks names
     one that fails (`Verify.Refusal`). What the kernel's acceptance establishes is
     `Verify.lcb_check`, `lcb_reads` and `lcb_carriers` (and the LLVM three).
   * **The reproduction** (`Concrete/Native/Reproduce.lean`), in compiled code under
     the Lean-compiler premise, not in the kernel. The build's own runner reruns the plan over the snapshot
     under the loaded, digest-checked policy, without starting a process or writing a file. Every
     file it derives must be the published file:
     * the plan's roots, among them the body the verifier assembled;
     * the in-process `lcb_rt.s`;
     * the trace, which the plan's checker must accept;
     * `<backend>.link.sha256` and `<backend>.trace`;
     * `runtime-premises.txt`;
     * the receipt's tool pins, as role, invocation and the policy tool's digest;
     * the receipt and certificate bytes;
     * the image's detached certificate or the note of why it has none (`<backend>.cert`,
       `<backend>.cert-refused`, R-0754);
     * on LCB, the image-validated receipt or the note of why it has none (`lcb.image-receipt`,
       `lcb.image-receipt-refused`, R-0754);
     * the stack fact (`<backend>.stack-fact`).

     The trace, `runtime-premises.txt`, the image-validated receipt and the stack fact are compared here
     only; the kernel is not given them. The image certificate and the link inventory are compared here and, for an
     LCB image with an image-validated receipt, given to the kernel in the next layer. What passing establishes is `Reproduce.check_sound`,
     `checkImageRecords_sound`, `lcb_body` and `lcb_lowered`.

   * **The image in the kernel** (`Concrete/Native/VerifyLcbImage.lean`,
     `Concrete/Native/LcbImageCommand.lean`, R-0754), for a publication that holds
     `lcb.image-receipt`: the kernel checks `Verify.lcbImage p = true` of the published `lcb.exe`,
     `lcb.cert` and `lcb.link.sha256` for the source, project, route and target.
     `Verify.lcbImage_sound` gives the source-to-image correspondence and O-IW, and that the image's
     code shows the LCB backend. The development CLI's `concrete verify-image`
     (`VerifyCommand.imageVerdict`) has the kernel check the same theorem of an image and its
     certificate with no receipt, whichever executable published them.

   The verdict lines are printed only when every backend passes every layer.

   **Library identity.** The specification digest is `Digest.sha .spec` of a manifest of every
   file the importer can read for each module in the import closure of `Concrete.Native.VerifyLcbImage`
   (`.olean`, `.olean.server`, `.olean.private`, `.ir.sig`, `.ir`), each with its SHA-256
   (`Native.Library.walk`, `Concrete/Native/Library.lean`). `concrete build` computes it of the
   library in place (`Library.environment`). `concrete verify` reads each file once,
   hashes those bytes and writes them into a fresh directory only its user can open
   (`Library.snapshot`), and imports from that directory alone, without loading
   environment extensions (`Library.importSnapshot`); the imported modules must be the
   manifest's. A library file replaced after it was read therefore changes neither the identity nor
   the environment the kernel checks in (`verify_controls.lean`, `snapshotControl`). The search
   path is the executable's build tree, its packages and the toolchain; `LEAN_PATH` is not read,
   and no process is started. A library rebuilt without relinking, or an executable rebuilt from
   other sources, is refused. The installed package has no `.olean` files and records its
   executable's digest for both.

   **Cost.** The budget is 1,200,000,000 heartbeats per declaration (`kernelBudget`,
   `Concrete/Native/KernelCheck.lean`).
   Measured on `tests/slice0/answer.con` with its pin-only `Concrete.toml` on `x86_64-linux` in
   round 5:
   * LLVM: 219,275,229 heartbeats in 28 s; the command 37 s, 8.0 GB peak;
   * LCB: 271,677,386 heartbeats in 36 s; the command 45 s, 9.1 GB peak;
   * both backends: 1 min 16 s, 9.1 GB peak;
   * `concrete build` of both backends, with the library identity: 8.5 s, 0.46 GB peak;
   * the full controls: 10 min 3 s, 9.1 GB peak.

   The kernel's working set is most of the peak: a run whose kernel check failed early peaked at
   2.6 GB, so sharing one imported environment across the controls would not lower the peak.

   In CI run 48929053689 the round-3 controls did not finish within the 60-minute limit of the
   `aarch64-macos` gates job; the `macos-15` runner has 7 GB of memory. In run
   49480257653 the `x86-64` job of the `verify` shard passed in 23 min, and the `aarch64-macos` job
   ended incomplete after 72 min. Since round 8 CI runs the controls in full on `x86-64` and
   `aarch64-linux` (since 2026-12-30 with the kernel in the nightly and release audit, and with
   `--compiled` on every landing), and not on `aarch64-macos` (R-0505 tracks that job). A run by hand on
   `aarch64-macos` takes the subset whose outcome depends on
   the target: the LCB publication accepted and the substituted `lcb_body.s` refused by the
   kernel's assembly comparison (two kernel runs), with the inventory and library-snapshot
   controls, which do not run the kernel.

   **Controls.** The controls (`scripts/checks/compiler/verify_controls.lean`, run by `tests.sh`
   in the `audit` shard, and with `--compiled` in the `verify` shard) publish the answer program with `concrete build` and change one thing
   each. Every refusal must match one exact diagnostic, with the per-target expectation where the
   kernel's body check differs.
   * Kernel-layer controls:
     * a tampered `lcb.exe` and `llvm.exe`;
     * the same source bytes at another path, and other bytes at the same path;
     * a substituted `lcb_body.s` and `lcb_rt.s`;
     * a non-production profile;
     * contradictory pins;
     * a relocated library with one `.olean` byte changed.
   * Reproduction-layer controls:
     * an `lcb_rt.s` that a wrong lowering emitted, with its digest recorded;
     * one changed tool digest;
     * an emptied `runtime-premises.txt`;
     * a changed image certificate or note, and the same file under the other outcome's name.
   * Other controls:
     * an extra file, and a missing image certificate or note;
     * both backends with one refused, where nothing is printed;
     * the library snapshot: a library file replaced after the copy is read leaves the manifest
       and the imported environment unchanged, and imported in place it shows the change.

   **Still open:**
   * the command supports checked-route publications only;
   * the installed package has no `verify`;
   * the native objects, link inputs and executable are given by compiled digests (item 9);
   * the reproduction of `lcb_rt.s` and the compatibility-path body is compiled (item 7).
2. **Receipt writing in `concrete build`: built in rounds 3 and 4.** The publication transaction
   (`Native.publicationIO`, `Concrete/Native/Build.lean`, through `receiptRecords`)
   writes `<backend>.receipt` and `<backend>.certificate` beside the executable, from
   `Native.Receipt.files` (`Concrete/Native/Receipt.lean`). It does so under the registration
   `Receipt.registry`, in `Records.format`.
   * The producer is `Produce.lcbPublish` and `Produce.llvmReceipt`, at the production profile with
     the plan's pins. `Plan.pins` pins exactly the plan's roles (`Native.lcbPlanSelected_roles`,
     `Native.llvmPlan_roles`).
   * The native digests come from the build's trace. The replay environment is the caller's:
     `concrete build` records the library identity above, and the package records its
     executable's.
   * The receipt binds the source bytes and path, the manifest, the route, the backend, the target
     and the pins.
   * The receipt is refused, and nothing is published, unless the producer records it and the
     published `lcb_rt.ssa`, `component.ll` and `launcher.ll` have its digests. Completeness is
     `Receipt.lcbReceipt_check` and `llvmReceipt_check`.

   `Driver.cliClaims` still records format `0` for the trusted-base report. ISS-0157 and ISS-0160
   stay open for the per-edge evidence (item 5).
3. **Slice 1 in the CLI.** `Driver.slice1Claims` is a library registration only; `concrete build`
   selects Slice 0, and no Slice 1 chain is registered for the trusted-base report (`Driver.chains`,
   `Concrete/Driver/Slice0Registration.lean`). Estimate 300–800 lines, after item 2.
4. **The pinned-rebuild replay through the same Lean runner**: the verifier takes the native object
   and executable digests as inputs (`Replay.NativeDigests`) and does not rebuild them. Estimate
   600–1,200 lines over the 7d.2 runner.
5. **Per-edge kernel-checked evidence** (R-0582; ISS-0157): the record format refuses every
   certificate node but the SSA-pass node (`Replay.Attested`), so kernel-checked evidence for the
   frontend, BIR, print and LCB edges is not recorded or replayed. Estimate 1,000–2,000 lines.
6. **Premise narrowing**: the build-orchestration premise narrows to the runtime and OS contract,
   and the broad premise is dropped once the trace proof covers handoff and publication; the Lean-compiler premise stays
   only for the executable and unreplayed outputs. These follow items 1, 2, 4, 7 and 9; catalog
   and chain edits are estimated at 200–500 lines.
7. **Re-deriving the compatibility-path `lcb_body.s` and every `lcb_rt.s`.** The kernel hashes both
   published files, but it re-derives neither. On the compatibility path (`x86_64-linux` and
   `aarch64-linux`, `Concrete/Backend/EmitLCB.lean`) and for the
   runtime on every target, replay compares the files' digests with the recorded ones
   (`KernelBody`, `Concrete/Evidence/Replay.lean`, holds vacuously off the verified path). Their
   correspondence to the run rests on the native handoff (`Premises.RegistryLCBHandoffs`,
   `Native.lcb_runtimeLowered`), that is under the Lean-compiler premise at build time. The kernel does not
   reduce the pinned compatibility emitter, and `Native.lowerRuntime` ran 132 s and 24 GB without
   reducing (round 5).

   Round 4 re-checked this against the pinned backend (`lean-compiler-backend` at `add88486`). Its
   emitters, liveness, CFG, selection and validation keep their state in `Std.HashMap`. The kernel
   does not reduce even `(Std.HashMap.ofList [(1, 1)])[1]?`, so a replay of these outputs in the
   kernel is not possible with this backend. `concrete verify` therefore re-derives both files in
   compiled code and compares bytes (`Reproduce.lcb_body`, `Reproduce.lcb_lowered`, item 1). They
   are never accepted by the recorded digest alone, but they rest on the Lean-compiler premise and not on
   the kernel.

   Closing this needs one of two things:
   * a kernel-reducible restatement of both lowerings, proved equal to the pinned code;
   * a recorded witness the kernel checks.

   Estimate 1,500–4,000 lines, depending on which. Coordinator ruling (2026-12-14, 7d.4 round
   limit): slice 0 does not require it in 7d.4. The compiled reproduction stays: for these two files
   `concrete verify`'s verdict rests on the receipt replay and that reproduction, under
   the Lean-compiler premise. The verdict makes no claim from the final-image checker
   ([R-0754](../../ROADMAP.md#r-0754)): on `aarch64-linux` the reproduction runs it in compiled code
   only to compare the published image records (`<backend>.cert`, `lcb.image-receipt` or their notes)
   with the ones the build writes (`Reproduce.checkImageRecords`). That checker is, for LCB images, a separate Slice 0 closure requirement
   ([closure conditions](../decisions.md#decided-2026-12-06-before-slice1)). The kernel-reducible lowering (the `Std.HashMap` state on this path
   replaced by a kernel-reducible map proved equal) is a tracked follow-up (ISS-0189).
8. **Independent receipt-envelope versioning** ([before slice 1](../decisions.md#decided-2026-12-06-before-slice1): "version the receipt
   envelope independently and define its extension point for typed per-edge evidence"). A receipt
   records its format only as its claim's `ClaimId.format` (`Concrete/Evidence/Records.lean`).
   The codec delegates the version to the embedded claim (`Concrete/Evidence/Codecs.lean`).
   Only the refusal certificate and the executable note carry their own `schemaVersion`. The work is
   three parts:
   * an envelope version ahead of the certificate;
   * a typed extension point for item 5's evidence;
   * a new format number with refusal controls for format `10`.

   Estimate 300–700 lines.
9. **Compiled native hashing.** `ReadsBuild` (`Concrete/Evidence/Replay.lean`) and
   `ReadsLLVMBuild` state that the verifier's native digests are the build's files. Those
   digests are the object, link-input and executable digests, and the compiled `concrete verify`
   hashes them (`Verify.lcb_reads` takes them as premises). That rests on the Lean-runtime premise for the
   reads and on the Lean-compiler premise for the compiled SHA-256. Measured in round 3: the kernel hashes
   about 270 bytes a second at about 0.7 GB per kilobyte (the 8,288-byte `lcb.exe` of
   `tests/slice0/answer.con` took 30 s and 5.5 GB), so hashing executables in the kernel needs a
   cheaper kernel SHA-256 or a budget per build size. Estimate 200–500 lines over item 1, after
   that.
10. **ISS-0157 items 2 and 3.** Item 2 is the image-validated replay. `ImageClaim.proposition` is
    stated over a source project and Surface0 program (the Slice 0 source semantics); the
    image-validated receipt checks (`Certificate.ValidatedReceiptChecks`, which add
    `Certificate.ImageBindingReplays` to `RegistryReceiptChecks`) replay it, and `concrete build`
    publishes for an accepted aarch64-linux LCB image a receipt that passes them
    (`NativeImage.Receipt.issue_sound`). The kernel does not replay that receipt: `concrete verify`
    compares it with its compiled reproduction, and its final-image node records compiler-checked evidence
    (`EdgeEvidence.compilerChecked`). The kernel does check the image's acceptance itself, from the
    published image and certificate (`Verify.lcbImage`). Item 3 is composing the LLVM receipt with its native tool handoff: replay does
    not consume the 7d.2 trace (`RegistryLLVMHandoffs`). Estimate 800–1,500 lines; image validation
    is R-0505.

*Where replay still relies on digest binding.* A passing check establishes these outputs only by
their recorded digests. Their correspondence to the run is a premise:
* the compatibility-path `lcb_body.s` and every `lcb_rt.s` (item 7). `concrete verify` re-derives
  them in compiled code and compares bytes;
* the native object, link-input and executable digests (`Replay.NativeDigests`, item 9 and item 4);
* the tool binaries: replay checks that the profile lists exactly the pinned invocations, one for
  each handoff role of the backend's plan in order (`ProductionProfile`), but not the binaries'
  digests. Their resolution (`ToolPinsMatch`) is a premise of `sound` and `soundLLVM`.
  `concrete verify`'s reproduction checks each pin's role, invocation and digest against the loaded
  policy in compiled code;
* the claim's evidence digest (`Replay.claimEvidence`), which stands for the library's proof of the
  claim and not for per-build evidence (item 5).

The kernel re-derives everything else the receipt records from the source.

Built on this branch beyond the six obligations:
* the LLVM term's counterpart of obligation 3 (`Replay.checkLLVM_ssaPassCorrespondence`), stated
  with the shared conclusion `SSAPassEndpoints`;
* the production profile in both checked terms (above).

Items 1 and 2 are built in round 3; every other item is estimated at more than this branch's
~1k-line limit or depends on another item first.

#### Equation ownership and manifest

The equation-owner lines of the Contracts and Pipeline definitions move back into their
definers. `Concrete.SealedEquations.Interfaces.{Contracts,Pipeline}` are deleted, and their
five importers drop the import. `import_fidelity_reseal.tsv` stays empty. Step 7 moves the
Formation and Carriers owner lines into their definers as well and deletes
`Concrete.SealedEquations.Interfaces.{Formation,Carriers}`. `ConcreteSpec/Spec/Transition.lean` owns the equations of its
definitions.
`scripts/checks/lib/stage_interfaces.sha256` was re-pinned once, by `59c95b341`, the only commit
of this reseal that changes it, after the seal (step 9 below). Before it, `stage_interfaces.sh`
reported ten pinned files whose digests differed from the manifest, all edited by earlier reseal
steps: `Concrete/Backend/Observation.lean`,
`Concrete/Backend/Runtime.lean`, `Concrete/Contracts.lean`, `Concrete/Interfaces/Behavior.lean`,
`Concrete/Interfaces/Carriers.lean`, `Concrete/Interfaces/Contracts.lean`,
`Concrete/Interfaces/Formation.lean`, `Concrete/Interfaces/Pipeline.lean`,
`ConcreteSpec/Spec/SliceGrammar.lean` and `ConcreteSpec/StageInterface.lean`.

#### Before the seal (step 9)

Step 9 has four parts, in this order. All four are done. Part 1 is settled: the current arm
stays, and the spike built only a partial validator prototype (below). The seal, the re-pin
(`59c95b341`) and the golden followed, in that order.

1. **The Core → MIR A/B spike.** This is item 5 of the
   [before-slice-1 gates](../decisions.md#decided-2026-12-06-before-slice1). Both spike arms use
   the corrected owner-correspondence proposition. The replay budget is fixed before the run.
   The arms are compared by dependency-closure Lean lines and kernel time, measured separately.
   The validator arm is adopted only if it is smaller and meets that budget. Core → MIR is
   re-decided at slice 2. If the spike changes a pinned file, that edit lands here, before the
   seal.

   *Protocol and replay budget, fixed on 2026-12-10 before either arm was measured:*
   - **Claim.** Both arms prove the sealed `lowerCore` and `lowerUnchecked` contracts of
     `registry`: from `Admitted.Valid` (or `CoreInput.UncheckedWF`), a successful run gives
     `MIR.HandoffWF` and `LowersCore` (or `LowersUnchecked`), and the refusal predicate is
     `False`. Owner mutability is read through `RetainsOwner` (`retainedOwners`), the corrected
     owner-correspondence proposition. Neither arm changes the contract.
   - **Dependency-closure Lean lines.** For each arm, the constants reachable from its two stage
     theorems (`lowerCore_sound` and `lowerUnchecked_sound` for the current arm) through types and
     values. The count is the source lines of the declaration ranges of those constants that live
     in `Concrete.*` or `ConcreteSpec.*` modules.
   - **Kernel time and peak memory.** `leanchecker` replays each arm's own modules on top of their
     imports, with `LEAN_NUM_THREADS=4`, three runs, median wall time and maximum RSS. This is
     measured apart from elaboration.
   - **Replay budget.** It applies to work the kernel repeats for each program. A validator arm
     replays its checker's acceptance (`Eq.refl true` against `check … = true`) on the producer's
     output. That is measured at n and 8n Core rows in three pairs. It meets the budget when the
     median 8n/n kernel-time ratio is at most 10.5× (the [R-0550](../../ROADMAP.md#r-0550)
     reference the SSA certificate spike used), the kernel spends at most 3 ms per Core row at 8n,
     and each measuring process stays under 4 GiB and 120 s. The current arm's theorem quantifies
     over every program, so it replays nothing per program.
   - **Adoption.** The validator arm is adopted only if its closure is smaller than the current
     arm's and it meets the budget. Otherwise, or if neither is clearly better, the current arm
     stays.

   *Result (2026-12-10): the current arm stays. The spike did not build a second arm.*
   - **Deviation from the decision.** The [2026-12-06
     agreement](../decisions.md#decided-2026-12-06-before-slice1) asks for two spike arms. Only
     the current arm is complete. `scripts/proofs/core_mir_ab.lean` is a partial prototype of a
     validator arm, not a second arm:
     - Its checker `checkLowering` covers two things. One is instruction correspondence:
       `walk_sound` gives the current proof's `InstMatchesRow` for every instruction of the single
       block, at distinct sites. The other is that no MIR root retains a mutable Core binder:
       `retainsMutableOwner_false` derives that from Core's ownership table alone.
     - It does not cover exact owner resolution, the well-formedness of the MIR handoff
       (`MIR.HandoffWF`), or refinement (`LowersCore`, `LowersUnchecked`). No stage theorem is
       proved from it, and it has no completeness proof. It accepts wrong modules. Its walk
       lets a row lower to no instruction, so it accepts a block with no instructions at all.
       The 49th review found that it accepts the registered unchecked Slice 0 lowering of
       `overflowCore` both before and after that lowering's instruction body is erased.
   - **Why the current arm stays.** The decision rests on a structural argument and on the fact
     that no validator arm was adopted. It does not rest on the prototype's measurements.
     - The sealed refusal predicate is `False`, so a complete validator arm must also prove
       that the producer's output passes its check for every valid input.
     - That completeness proof, chained with the arm's soundness proof, is already a direct proof
       of the same contract, and it is no longer than the arm. So no complete validator arm for
       this contract is smaller than the best direct proof, and it cannot meet the adoption rule.
     - An arm that may refuse admitted programs proves a weaker contract (its stage would lose
       `Stage.TotalSuccess`), so it is outside this A/B. Changing the contract would need its own
       decision.
   - **Measurements, and what they show.** They come from `scripts/proofs/core_mir_ab.lean`.
     The machine was an AMD Ryzen 9 9950X3D running Lean 4.35.0. It was shared with other jobs
     (load average 20–30), so the timings are noisy.
     - *Current arm.* The closure of `lowerCore_sound` and `lowerUnchecked_sound` is 27,993 lines
       in 74 repository modules. Of these, 5,046 are in `Concrete.Core.LowerMIR`, the arm's own
       module; the count is the same at `5c5aa174c` and here. At `5c5aa174c`, `leanchecker`
       replayed `Concrete.Core.LowerMIR` in 2.04, 1.48 and 1.91 s (median
       1.91 s), and `Concrete.Core.OwnerCorrespondence` in 0.66, 0.78 and 0.62 s (median 0.66 s).
       The maximum RSS is 0.88 GiB. Both times include loading the imports. The arm's theorems
       quantify over every program, so it replays nothing per program.
     - *Prototype closure.* The prototype's checker and its two soundness lemmas add 259 lines
       outside the current arm's closure. The union of the two closures is 28,174 lines in 75
       modules, with each declaration range counted once (the script's third report). At
       `5c5aa174c` the prototype restated the current proof's `instMatchesRow_shift` as an
       11-line duplicate. It added 270 lines then and the union was 28,185; the record there
       summed them to 28,263 instead, which counted shared ranges twice. The prototype now
       reuses `instMatchesRow_shift`. The union is the current arm plus a
       prototype that covers two of the contract's parts. It is not the closure of a complete
       validator arm, which was not built or measured.
     - *Prototype timing.* This is not the protocol's replay measurement, and it says nothing
       about the replay budget:
       - It runs on generated Slice 1 addition chains (`x0 = 1`, then `x(i) = x(i-1) + 1`)
         through `lowerProgram`, with no evidence entries, not on the registered Slice 0 corpus.
       - It evaluates the producer inside the kernel, not a stored module.
       - The baseline it subtracts forces only the length of the function list. The origin
         probe forces only the length of the origin list, while the walk compares origins whose
         definition walks sibling prefixes that grow with the row. So the difference does not
         isolate the checker's replay cost.
       - In the run on the tree of the commit that records this (load average about 10), the
         difference at 8 and 64 rows was 24.6/358.2, 21.2/325.4 and 22.4/314.5 ms. At 128 rows
         it was 1,246 ms. The cause of the superlinear growth was not diagnosed.
       - At `5c5aa174c`, `leanchecker` replayed the prototype file's declarations in 1.00, 1.11
         and 0.98 s, at 1.50 GiB. That was not rerun after the duplicate lemma was removed.
   - **Pinned files.** The spike changes none. The arm stays at `.directProof`, and Core → MIR
     is re-decided at slice 2.
2. **The seal.** The 22 pinned files of `scripts/checks/lib/stage_interfaces.sha256` are final
   when no further edit to them is planned. Ten differ from the manifest today, all edited by
   earlier reseal steps (listed above, under "Equation ownership and manifest"). The SSA-pass
   payload adds no sealed edit, and the obligations for 7d.4 above name no pinned file. The
   no-libc entry design (`docs/proposals/no-libc-entry.md`, on `wip/image-checker-m1` at
   `7ac22d917`, where it is implemented as recommended) touches no sealed file. Its two alternatives would touch sealed files, and the
   proposal recommends neither. Renaming the runtime's libc calls would edit
   `Concrete/Backend/Runtime.lean`, `Concrete/Backend/LLVMIR.lean` and
   `Concrete/Interfaces/Contracts.lean`. Retrying on `-EINTR` would edit `Runtime.lean` and
   `Contracts.lean` (the same `Concrete/Interfaces/Contracts.lean`). If the owner adopts either
   before the seal, it lands here.
   The seal is not final until the axiom growth that part 4 records in the trusted-base golden
   (below) is traced to the step that introduced it and disposed of: accepted, or removed. The
   five theorems are in unpinned modules (`Concrete/Admission.lean`, `Concrete/MIR.lean`,
   `Concrete/Memory.lean`), but the growth may enter through a pinned dependency. If removing it
   needs a pinned file edited, that edit lands here, before the seal is final.

   *Sealed (2026-12-10) at `39458c843`.* No further edit to a pinned file is planned. Part 1
   changes none, and the no-libc alternatives are not adopted. On that commit, `lake build` (392
   jobs), `axioms.sh --update` (no golden changed), `axioms.sh` (29 passed), `trust_ban.sh` (129
   passed), `import_fidelity.sh` and `stage_end_to_end_audit.lean` all passed. Before the re-pin,
   `stage_interfaces.sh` failed on exactly the ten files listed under "Equation ownership and
   manifest".

   *Axiom trace (2026-12-10).* The last seal is `aed55377d`, the most recent commit that changed
   the manifest. At that seal the golden recorded `propext, Quot.sound` for `admit_checked`,
   `admit_never_traps`, `lower_correct` and `lower_admitted_correct`, and `propext` for
   `check_evidence`. Each axiom was traced by walking the constants each theorem's type and value
   use. The trace lists every repository declaration that uses a constant from outside the
   repository which carries the axiom. No pinned file is involved, and no pinned file was edited.
   - **`Classical.choice` (removed).** It reached the four theorems through two private proofs
     in `ConcreteSpec/Spec/Slice1Context.lean`, both added by `fd6a03fdd` ("Meter balanced key
     splits by their operand widths"):
     - `IndexedContext.split_fits` ran `omega` on a conjunction, and that proof uses
       `Classical.propDecidable`.
     - `IndexedContext.bits_split` simplified with `Nat.and_two_pow_sub_one_eq_mod`, whose proof
       uses `Classical.choice`.
     - The path from the theorems is `admit_checked` → `Admission.checkWith_eq` →
       `checkProgramIndexed_eq` → `IndexedContext.checkCoreBodyWith_eq` → `checkStmt_agrees` →
       `Represents.bind` → `lookup_bind` → `key_inj` → `decode_key` → `key_eq_bits` →
       `bitsWork_result` → `split_fits`. The shortest paths from the other three theorems pass
       through `admit_checked`.
     - Now `split_fits` runs one `omega` per conjunct. `bits_split` rewrites with a new
       induction lemma, `testBit_two_pow_sub_one_of_lt`. None of the four theorems uses
       `Classical.choice` anymore, and no repository declaration in their closure takes it from
       outside.
   - **`Quot.sound` in `check_evidence` (accepted).** It enters through the checker's
     definition, not a proof about it:
     - `check_evidence` → `Admission.checkWith` → `AdmissionView.checkIndexedWithWork` (from
       `95afbd65e`, "Run Core admission through the metered checker") → `checkLocatedWork`.
     - `checkLocatedWork` stores two proofs in the declaration index it builds:
       `checkedDeclIndex_represents` (from `20475b190`) and `convertedDecls_emptyLinear`. Both
       use `List.mem_map`, which is proved with `funext`.
     - Seven repository declarations take `Quot.sound` from outside: those two, plus
       `WorkM.reverseInto_cost`, `NameTrie.bits_inj` (twice) and `NameTrie.byteBits_inj` (twice),
       through `omega` and `Nat.eq_of_testBit_eq`.
     - It is accepted because it is a standard axiom. The [2026-11-28
       ruling](../decisions.md#decided-2026-11-28-proof-tactics) asks proofs to use only `propext` and
       `Quot.sound`. The other four headline theorems already carried `Quot.sound` at the last
       seal.
3. **The single re-pin (done, `59c95b341`).** `scripts/checks/lib/stage_interfaces.sha256` is
   regenerated once, after the seal, when `lake build`, `axioms.sh`, the trust ban (`scripts/proofs/trust_ban.sh`),
   `import_fidelity` and `stage_end_to_end_audit` pass on the sealed files, as the reseal
   procedure's "Re-pin last" rule requires. `stage_interfaces.sh` then passes. `import_fidelity_reseal.tsv` stays empty.
   The re-pin adds no no-libc row while the recommended design stands. No pinned file changes
   after it. `stage_interfaces.sh --update` changed exactly the ten digests listed above, and
   `stage_interfaces.sh` then passed (22 pinned files and its mutation controls).
4. **The trusted-base golden.** `scripts/checks/compiler/slice0_trusted_base.sh` failed on this
   branch at `2fb6197f0` in three parts. When each failure was introduced was not established,
   because the check was not rerun at earlier commits. Two of the three are fixed on 2026-12-10:
   - The golden listed five headline theorems with fewer axioms than they had. Part 2's trace
     removed `Classical.choice`. One line still differs: `Concrete.Admission.check_evidence` now
     has `propext, Quot.sound`, the accepted growth.
   - `scripts/checks/compiler/stage_coverage.lean` and
     `scripts/checks/compiler/premise_catalog.lean` did not elaborate. They typed `buildSSA` and the
     SSA pass list without the work beside the carrier (`SSA … × Nat`, step 8). Both are now
     ported to the metered SSA point.
     - `buildSSAWithWork` is the registered producer, and the memory-to-SSA contract reads the
       carrier as `ssa.1`.
     - The coverage check states SSA pass certification with its work bound
       (`meteredCertified`). A new control refuses certification without that bound.
     - The port went in with part 1, ahead of this part's place in the order. It touches no
       pinned file, so the re-pin is unaffected.
   - The premise-reference scan and its controls failed only because the catalog failed. They
     pass now.
   The golden is a generated file and is not pinned. It was regenerated after the re-pin with
   `slice0_trusted_base.sh update`. Its diff is one line of `tests/golden/slice0_trusted_base.txt`:
   `theorem Concrete.Admission.check_evidence axioms: propext` became `… axioms: propext,
   Quot.sound`, the accepted set. Before the update the check failed on that line alone. After
   it, `slice0_trusted_base.sh` passed. The reseal procedure's "Re-pin last" rule names the checks the re-pin follows, and
   the trusted-base check is not one of them. This part changes neither a pinned file nor the
   manifest, so the re-pinned manifest still matches the tree after it.

## Writer ownership

Use separate implementation modules so parallel proof and implementation work can proceed against the frozen signatures. These paths reserve ownership, including their eventual in-place removals. Existing cross-cutting gates and root imports are integrated by (a) after the implementation branches are ready.

| Fix | Owned implementation paths and removals |
| --- | --- |
| (e) | `Concrete/IntegratedCore.lean`, `Concrete/Core.lean`, `Concrete/Elab.lean`, `Concrete/SourceCoreRefinement.lean`, `Concrete/SourceExecution.lean`, `Concrete/SourcePreparationProof.lean`, `ConcreteSpec/Spec/Slice0{SourceSemantics,SmallStep,Diagnostics,Observation}.lean`, `ConcreteSpec/IntegratedCore.lean`, `ConcreteSpec/Spec/Slice0.lean`, `ConcreteSpec/Spec/Slice1Syntax.lean`, `ConcreteSpec/Spec/Slice1Semantics.lean`, `ConcreteSpec/Spec/Scalar.lean`, `ConcreteSpec/Proofs/Slice0.lean`, `ConcreteSpec/Proofs/Slice1.lean`, `ConcreteSpec/Proofs/Scalar.lean`, `scripts/checks/compiler/f31_census.sh` |
| (d) | `Concrete/Origins.lean`, `ConcreteSpec/Spec/Ident.lean`, `ConcreteSpec/Proofs/Ident.lean` |
| (c) | `ConcreteSpec/Admission.lean`, `Concrete/Admission.lean`, `Concrete/LowerAdmitted.lean`, `ConcreteSpec/Spec/Slice1Checker.lean`, `ConcreteSpec/Spec/Slice1Ownership.lean`, `ConcreteSpec/Proofs/Checker.lean` |
| (b) | `Concrete/CFG.lean`, `Concrete/MIR.lean`, `Concrete/Memory.lean`, `Concrete/SSA.lean`, `ConcreteSpec/Layout.lean`, `ConcreteSpec/Spec/Memory.lean`, `ConcreteSpec/Spec/Hybrid.lean`, `ConcreteSpec/Proofs/Memory.lean`, `ConcreteSpec/Proofs/Hybrid.lean` |
| (a) | `Concrete/BIR.lean`, `Concrete/BIR/`, `Concrete/Stages.lean`, `Concrete/Contracts.lean`, `Concrete/Theorem.lean`, `Concrete/Certificate.lean`, `Concrete/Premises.lean`, `Main.lean`, `Concrete/Backend/` except `Observation.lean` and `Runtime.lean`, root imports, proof inventories and cross-stage checks and fixtures |
| (f) | `Concrete/Lex.lean`, `Concrete/Parse.lean`, `Concrete/LL1.lean`, `ConcreteSpec/Spec/LL1.lean`, `ConcreteSpec/Spec/Surface0.lean`, `ConcreteSpec/Surface1.lean`, `ConcreteSpec/Proofs/Surface0.lean`, `ConcreteSpec/Proofs/Surface1.lean`, `ConcreteSpec/Proofs/LL1.lean` |

Fix (a)'s production cutover owns the update to the provisional trusted-base
registry and the removal of test-local model scaffolding after its remaining
controls exercise the registered contracts directly.

No end-to-end correctness claim is made for the compiler before fix (a)
proves that the production pass bundle satisfies the registered validation
premise and applies the registered end-to-end theorems to that bundle. The
cutover requires kernel-checked proofs using only standard axioms, recorded
in the axiom inventory, for both checked and unchecked chains. Validation
covers each stage's full input domain, including intermediate inputs that the
current source grammar cannot produce.

- **(f) and (e), parser and elaborator.** For each registered slice, a
  successful parse must supply a tree in the fixed elaboration domain.
  The grammar and parser must establish this domain, and production
  elaboration must respect it and retain project-bound locations. The
  counterexamples were a non-tree start value, a malformed surface tree
  and an out-of-bounds leaf span on an otherwise decodable return.
- **(a), unchecked typing.** The registered typing handoff is validated. It
  refuses out-of-range literals and ownership or freshness violations, passes
  eligible Core unchanged, and accepts arithmetic that traps at runtime.
- **(b), lowering and SSA.** The Core and Memory producers establish their
  registered handoffs. The reference SSA builder preserves the designated
  entry and project-bound origins and excludes invalid terminators.
  For Slice 0, `ssaRenaming_refines` takes `Memory.HandoffWF` and a
  successful SSA producer result. Its behavior refinement applies when the
  source Memory program is `ProgramSafe`. Whole-root loan exclusion remains
  a proof obligation when later slices add loans.
  [Renaming proof](../../Concrete/Memory/SSARenamingSim/Program.lean)
- **(a), BIR formation and LCB emission.** Accept well-formed SSA within
  the frame-slot budget, including a one-block self-loop with zero frame
  slots, and preserve its entry graph. Establish unique BIR function IDs,
  the presence of the designated entry, valid trap slots and
  project-bound trap-site origins. The LCB emitter must establish the
  registered encoding and job-validation obligations for that domain.
  Refusals must satisfy the precise resource, profile, linking or encoded
  job-validation predicates of their respective stages.

The permanent compiler gate checks `Pipeline.Corresponds` for `return 42`
on both registered LCB routes and observes exit 42 with empty stderr in
the fixed LCB semantics. The checked route uses the spec checker and
refuses `return 256` for `u8`. Boundary controls cover the zero-slot
self-loop, the first oversized trap table and malformed syntax. A planted
lowering refusal produces no artifact, and an elaborator that changes the
literal to `43` fails validation.

The 78-production grammar/verifier selector replacement, authoritative CST decoders, `Formation.lean` contracts, and the driver parser cutover (`Concrete/Parse.lean`, `Concrete/Stages.lean`, `Concrete/Refusal.lean`, `Concrete/Premises.lean`) landed in this single interface freeze against the 22-file pinned boundary. Because each post-freeze stage validator is proved universally over its frozen input invariant, subsequent production stage implementations and provisional removals proceed independently against the sealed manifest without reopening the interface round.

ISS-0113 tracks D5 controls on the fixed slice
instances for checked and unchecked Core lowering, Memory lowering, SSA, BIR
and LCB. Each edge needs a reachable program and a rejected substitution at the
registered boundary.


ISS-0114 tracks indexed type-family
inspection in the semantic-parameter audit. ISS-0115 tracks aligning
intermediate slice domains with production backend coverage before cutover.
