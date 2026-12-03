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

The root check compares their exact SHA-256 digests with the [recorded manifest](../../scripts/checks/lib/stage_interfaces.sha256). Changing a frozen declaration takes a new interface round. Proof modules under `ConcreteSpec/Proofs/` close proof-irrelevant obligations without altering the frozen executable surface, and the frozen interface layer carries zero provisional `Concrete/BIR.lean` imports. The data modules can be imported by both a pass and its caller without importing the pass implementation.

## Source → Tokens

Fix (f) owns the lossless scanner. `Source` carries the admitted project, entry-file ID and active slice. `TokenStream` retains typed decoded tokens, including string bytes, byte literals and label names, plus each exact spelling and the bytes and spans of leading and EOF trivia. The spec reconstructs ordered, contiguous pieces from the retained bytes and checks their file and coordinates. `Lexes` compares the result with the whole entry file and establishes the parser-view invariant. It applies the proved lossless lexical reference to the reconstructed bytes and compares each decoded token and trivia boundary. Malformed input and resource limits have separate typed refusals. Migrate `Lex.lex` and its correctness proof to the retained stream and prove agreement on its parser view.

## Tokens → AST

The registry selects the grammar, verification inputs, parser, language and elaborator from the slice through the closed six-selector family (`sliceGrammar`, `sliceVerifier`, `sliceProposal`, `sliceParser`, `sliceLanguage`, `elaborate`). The 78-production shared early grammar (`EarlyProposal`, `SliceGrammar`, `TableVerifier`, `VerifyMachine`, `StageGrammarCore`, `StageGrammar`) replaces the bootstrap table with a fixed word-machine verifier and kernel proofs of acceptance and exact row identity. The AST is indexed by the start symbol, and first-order actions construct the shared syntax tree from retained token payloads and coordinates. The verifier runs a closed word machine over proposal memory and certifies the exact dense prediction table used by the parser, with word-operation and memory budgets bounded by a fixed multiplier of grammar positions times the exact number of lookahead columns. The boundary validates file IDs, ranges and exact starting coordinates in one pass over project bytes and tokens (`ParserView.validateCoordinates` / `invalidLocation`), refusing coordinate-invalid streams with `.invalidStream` before grammar execution.

The parser executes the frozen cursor machine with indexed lookups and first-order typed constructor actions, counting visits and action constructors on the same execution that returns the result and anchoring EOF diagnostics at `eofFileSpan`. A stage proof establishes completion within the linear token budget, including on refusal. `ParseCursor` tracks the whole-stream least admitting slice (`required`) separately from the write-once `firstUnsupportedHit` span and cause: malformed syntax, unexpected end and trailing tokens fail under `Parsed@1` ahead of slice eligibility, while a syntactically complete stream outside the active slice fails at `firstUnsupportedHit` under `AdmittedProduction@3` or `DecimalLiteral@1` (first violation in source order within the parser stage) while reporting the least slice admitting the full stream. Authoritative single-pass CST decoders (`decodeSurface0` / `Elab.surfaceProgram` and `decodeSurface1`) decode the start-symbol tree directly into located surface syntax, including `Surface0.Program.closeBrace`, retiring handwritten tables and secondary refusal parsers. Both compiler driver routes (`Concrete/Stages.lean` `compile` and `unchecked`) parse strictly through `Lex.lexStream` → `sliceParser slice0` → `Elab.surfaceProgram` (`Concrete/Parse.lean`), with `Parse.driver_registry_parse_parity` and `Parse.parseStream_derives` proving exact driver-to-registry agreement (including rule revision alignment in `Concrete/Refusal.lean`) and `Surface0.Derives` soundness. The registered output and elaborator input share `Parsed.ElaborationDomain`, and every successful handoff satisfies `AdmissionInput.Ready` in the issuing project.

## AST → Core → admitted Core

### ISS-0118, interface revision round 5

For Slice 0, the registered elaborator decodes the grammar tree directly into the project and located surface program carried by `AdmissionInput.pending`, including `Surface0.Program.closeBrace` for empty-body and fallthrough locations. The contract requires that exact program. An unresolved name and an unsupported entry name cross this boundary with their source coordinates. Refusal precedence is strictly [stage order, first violation in source order within a stage](../decisions.md#decided-2026-11-28-refusal-precedence): lexer (`Lexed@2`), then stream coordinate validation, then parser (`Parsed@1`, then earliest `AdmittedProduction@3` or `DecimalLiteral@1` on a complete parse), then left-to-right surface preparation (`prepareSurface0`, checking entry name and each reachable binding/return statement in source order without cross-phase Core lookahead), then Core static checking (`CoreInput.checkStatic`). In `return 42; let Option: u8 = 1;` surface preparation reports the unreachable statement at `let`. In `return ; @ }` lexing wins at `@` under `Lexed@2`; in `return missing }` parsing wins at `}` under `Parsed@1`; in `let Option {} = 1; return 0;` parsing classifies the complete stream under `AdmittedProduction@3`. `Concrete/Refusal.lean` transports every typed `ParseRefusal` into the driver's refusal vocabulary while preserving the exact registered rule revision (`Parsed@1`, `AdmittedProduction@3`, `DecimalLiteral@1`) and primary `FileSpan`.

`SurfacePreparation.prepareSurface0` resolves local names to fresh IDs and preserves locations during A-normalization. Both routes need a supported entry, a straight-line body with a final return, named destinations, resolvable reads and operands representable in Slice 0 Core. Both routes enforce source binder availability, uniqueness and the expected-type literal rule before elaboration erases the spelling. Preparation and the registered `Slice0Rules.UnreservedLocal` rule (revision 2) share the ballot’s `Surface0.UnreservedLocalName` predicate for the entry point, builtin types and intrinsics.

Every successful preparation of pending Slice 0 source produces an in-fragment Core payload in either mode. The eligibility proof uses this preparation theorem. For pending source, readiness requires well-formed prepared Core on success and project-bound diagnostic spans on refusal. Callers supplying Core directly must provide well-formed, in-fragment Core. The surface allocator proves that each binder it issues differs from every variable below its current counter.

Both modes refuse `let main: u8 = 42; return main;` under `UnreservedLocal@2` at the binder. The registered Core refusal derives its rule from its checker reason, slice and terminator. The unchecked eligibility edge must return the exact `RefusalCause` computed by preparation. The diagnostic matches a candidate rule precisely when its name and revision equal the citation carried by that cause. The driver, its handoff and the independent frontend judgment all retain the static source obligations. For Core supplied directly, the registry checks freshness of the actual Core identifiers.

Registered admission carries a proof indexed by the registry’s slice. An input from a different slice receives the expected and actual slice in a mismatch diagnostic. The registered unchecked typing entry runs the spec checker with runtime arithmetic checks. Its validation theorem proves that it returns the identical input with the full unchecked invariant or cites the static rule that failed. [Registered typing entry](../../Concrete/Interfaces/Pipeline.lean)

The Core payload stores the canonical located syntax of an early straight-line fragment or a general integrated machine program. From the first constructor, `AdmissionView.program` supplies the shared checker syntax and `AdmissionView.execution` builds the executable body, declarations and origins. This avoids a reverse translation that would lose declaration spans. Slice 0 erases locations and calls the spec’s existing `Slice0.toCore` conversion. The view retains the span of each addition operand, the operator, each binder, the returned value and the full return statement. Synthetic machine destinations lie above every source variable in destinations, RHS reads and the terminator, including reads of unbound variables in refused programs. `Represents` requires equality to the exact payload. `decode_iff` and `AdmissionView.unique` establish that decoding succeeds exactly for this relation and that one input determines every position and diagnostic span. The fragment covers Slices 0 and 1. General machine payloads in these slices receive `.outsideFragment`; Slice 2 and later receive `.unsupportedSlice` until their CFG admission judgment is supplied. A later slice can judge the integrated program directly.

Fix (d) supplies the location and provenance rules. Semantic identities are spec `Var`, `PlaceId` and declaration IDs. An `Origin` contains a run-local operation ID, file-scoped lexical span and persistent evidence key. C9 assigns source bindings their names and counts unnamed A-normal temporaries among their eligible siblings using the spec’s per-parent key traversal. A file span resolves against exact bytes in the admitted project and agrees with the spec span judgment. A backend table index is a separate type, allocated only at BIR formation. R-0709 is represented by the project admission invariant.

Fix (c)'s `Admission.checkInput` runs the shared traversal on the decoded input. The dependent batch certifies acceptance and independent typing. A Core refusal requires non-acceptance, the exact typed result of that traversal and its canonical rendering. An out-of-range Slice 0 literal uses `LiteralTyped` at the offending operand, including either side of an addition. An unused or live linear local has the terminator as primary and its declaration as a related span. Structural decoding, missing-location and evidence-encoding failures have explicit execution outcomes. Only justified language diagnostics satisfy the registered refusal contract on its domain.

The batch encoder validates an ordered subset of issued discharges, including the empty subset, and maps each statement to its operation, stable key and ordered safety operands. `Admission.DischargeTransfer` is the remaining (c)/(e) proof that the issued straight-line safety fact holds at every matching reachable integrated machine state. At cutover (c) must prove that all well-formed fragment inputs render and encode, consume discharges once at Core → MIR, and retire the pre-cutover compiler token path. The straight-line execution correspondence for both current slices is proved below. Fix (e) owns the integrated instance for later fragments. Fix (a) must validate and select the actual checked and unchecked production pass bundles for each backend. The registered literal-return control already runs `Admission.checkInput` on the checked route.

## Admitted Core → MIR

Fix (c) owns evidence validation and consumption and the empty-evidence entry. Fix (b) owns the typed MIR instruction semantics. Fix (d) owns operation origin transport. `MIR` carries typed places, copy/move reads and explicit lifetime and control transfers. `LowersCore` ties removed checks to exact validated discharges and checks every emitted occurrence against the source condition inventory, indexed operator or exact callee, and ordered typed operand identities. Core calls and primitives take atomic typed reads that cannot trap on operand evaluation. A checked argument computation runs in its own Core operation before the call, with its own origin and result local. MIR checks its discharge at that operation and the call reads the result local. A residual condition is part of the same MIR instruction as the operation it guards and traps at its origin on failure. CFG edges enter blocks, so they cannot enter an instruction after its checks. Each supplied discharge matches exactly one emitted occurrence. An unconditional abort cannot supply a discharge condition.

`CoreInput.UncheckedWF` requires project and machine well-formedness, independent value typing, and the spec’s ownership judgment on the represented program, starting from an empty context. Both routes use the same statement and terminator rules. Q9.1 requires fresh binders (`Fresh`, `PatFresh`). OWN-1 checks the read mode, liveness and context update (`UseAtom`, `Uses`). OWN-2 checks discharge at return (`Discharged`). OWN-5 requires each binding to be used and permits a wildcard only for a Copy type (`StmtOkWith.letWild`). Destructuring retains its pattern obligations, and an explicit abort uses `AbortReady`. Checked acceptance adds the arithmetic evidence obligation and validates the supplied discharges. On the unchecked route only arithmetic safety moves to runtime. `LowersUnchecked` requires the shared invariant and an empty discharge list, so every arithmetic check remains attached to its operation. [Spec judgments](../../ConcreteSpec/Spec/Slice1Ownership.lean) · [Core boundary](../../ConcreteSpec/StageInterface.lean) · [Lowering contract](../../Concrete/Interfaces/Contracts.lean)

`unchecked_programSafe` proves that every reachable configuration of an eligible input can step or has a defined hosted result. `unchecked_agreement` also proves that execution from the Core entry has exactly one observable result and that it agrees with the straight-line evaluator at fuel equal to the statement count plus one. A return supplies the same exit byte, arithmetic overflow traps at the executing operation’s source site, and explicit abort retains its site. The proof covers every eligible input in Slices 0 and 1. Its corollary `lowered_observations` gives MIR safety and preservation of every observable MIR result from `LowersUnchecked` alone. The controls reject the reviewed ownership and freshness violations for every candidate MIR, observe exit 7 from the MIR entry, and observe the residual overflow of `255 + 1` at its source operator. [Execution agreement](../../Concrete/IntegratedCore/Agreement.lean) · [Boundary controls](../../Concrete/IntegratedCore/Controls.lean)

Both lowering routes preserve origins and compare the fixed Core and MIR executions on the exact input and emitted graph. Retained owners keep their fresh Core binding number as their MIR root number within the defining function. Both lowering contracts match each declared root’s mutability to its Core descriptor and require a source binding for every mutable root. Synthetic MIR roots use fresh numbers and are immutable. Block control boundaries carry origins for returns and other operations that emit no instruction. The boundary metadata cannot satisfy a required MIR check or replace a trap terminator. Replace the linear `MIR.Program` and its token-bearing operators.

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
and call checks and evaluate them before performing the instruction. For a safe MIR input, the simulation
relates reachable activations, including suspended callers, to virtual values or live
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
`LowersMemory` matches ordinary terminal results and their traces, reflects divergence,
and requires progress on a safe MIR input.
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

Fix (b) supplies the addressable/virtual partition and Fix (a) registers the validated SSA lowering. `SSA` has typed value IDs and parallel block arguments. Addressable places and layout remain explicit. SSA promotion records the eliminated virtual binding origins at control boundaries. `BuildsSSA` requires preservation of origins, layouts and observations against the
exact Memory and SSA semantics. A linear projected load consumes that field in the shared interpreter for SSA and BIR. A destructure reads a whole materialized or promoted root, copying Copy aggregates
and moving linear aggregates. It simultaneously defines the typed field registers and requires
each active linear field to have a distinct binding. Split the SSA construction
currently inside `SSA.lower` from its BIR output. The registered MIR, Memory and SSA handoffs require an entry in the function table and project-bound origins. Memory table validity excludes invalid terminators.

MIR, Memory, SSA and BIR carry mutable root declarations. The shared
interpreter uses them, or the existing owner slot's checked descriptor when
an identity already has a slot. The interpreter projects its selected field
into the owner slot used for permission while retaining the original root
for loan exclusion. Copy reads, consuming reads, writes and lifetime ends
use the corresponding `Own` decisions. Storage initialization and field
liveness distinguish a fully moved destination from a partially moved destination
with surviving fields. Replacing a live remainder requires mutable owner access
and proof that its remaining fields can be discarded. The SSA and BIR
views also allow Copy replacement in their own synthetic register slots so
loop iterations can define a register again.

**Freeze revision IR1.** Memory retains MIR’s mutable roots. SSA promotion filters each function’s mutable roots to materialized storage, preserving row and root order, and BIR copies that table. The shared handoff checks every operation against the register opcode signature using logical addresses, including in unreachable blocks, and requires materialized roots to have the layout prescribed by the language. Memory and register formation also share `TablesFormed`. It validates every parameter and result type in the signature table, requires a signature for every defined function, and requires a defined owner for every layout row. A signature-only declaration is legal, and an empty layout row on a defined function is legal. This admits promoted mutable scalars and rejects malformed operations and missing physical slots before SSA construction.

MIR’s storage-erased `logicalView` satisfies `Memory.ViewWF` for execution. MIR also
establishes `Materializable` and proves `Memory.PromotionWF` on `promotionView`, which
classifies roots exactly as lowering does. The Memory handoff requires both `ViewWF` and
`PromotionWF`. SSA and BIR require `ViewWF` on their decoded Memory views. A projected
field read inside a residual addition exercises the distinction. Erasing storage leaves
the virtual field read without a register image. Classifying the root as materialized
lets the reference builder load that field and pass its value to the overflow guard.
[Handoff definitions](../../Concrete/Interfaces/Pipeline.lean) · [Field-read control](../../ConcreteChecks/StageInterfaces/Memory/FieldRead.lean)

Promotion requires instruction formation, distinct whole-root virtual parameter
destinations, definite binding in every stored block, and agreement between typed place
uses and the storage table. The Core prefix invariant tracks binding types and moves
through the ending on both production routes. Memory specialization starts at the entry
and each disconnected source component, follows liveness along edges, and preserves
block coverage, origins in both directions, and the binding certificate.
[Core prefix proof](../../Concrete/Core/LowerMIR.lean) · [Memory validation](../../Concrete/Memory/Validate.lean)

For every registered slice, profile, and Memory input satisfying the handoff,
`buildSSA_structural` proves that the executable reference builder returns an SSA
program with `SSA.WF`, every structural clause of `BuildsSSA`, and the exact
`materializedMutableLocals` table. `buildSSA_structurallySatisfiable` exposes the
existence result. The builder uses typed incoming bindings as block arguments and
carries live virtual values across residual-add continuations. The contract accounts
for each emitted checked addition in its source function, including when two operations
share an origin. [Structural theorems](../../Concrete/Memory/ReferenceSSAValidation.lean)

The SSA-lowering clauses of the Memory → SSA contract are sealed as interim:
`OperandLoads`, `AddOccurrences`, `EdgeBodyLowers`, `EdgeCaptures`,
`SSAGraph.InstsLowerTrace`, `SSAGraph.EdgeCoverage`, `SSAGraph.EntryPrologue`, the
`SSAGraph.LowersFrom` lemmas, `BuildsSSAStructure`, `BuildsSSAWith`, `SSA.viewTerm` and
the SSA register-formation and register-view lemmas. They were reviewed for soundness
only: no producer obligation is false, vacuous or weakened. Their shape is not ratified
and stays open for the reconciliation with the reference lowering (L1) and the
replacement of the sealed SSA type (L8).

The regular builder gives every function a fresh call-entry block. Its parameters have
the Memory entry signature. It initializes the materialized parameters and forwards
the virtual parameters in declaration order to the mapped entry head. All Memory
edges targeting the entry jump to that head through their own edge blocks. The
entry head follows the same instruction and environment rules as any other head.
[Entry prologue and graph correspondence](../../Concrete/Interfaces/Contracts.lean)

Under `TermLowers`, a branch predecessor evaluates only its test. Each source successor,
including an unconditional jump or an arm with no preparation, enters its own fresh
SSA edge block. Every predecessor root used by the edge block must occupy a capture slot. Each capture
must be read by the edge or bound at the destination.
It travels once, through the argument and local parameter at the same index. The regular
builder computes incoming demands when it plans the blocks. The edge block evaluates
its operands in order, performs the destination parameter stores, then jumps to the
mapped Memory block. `LowersFrom`
counts incoming edge occurrences across all stored blocks, including both arms of a
branch with a common destination. Each fresh block has one arrival, counting the call as the prologue’s arrival.
Predecessorless Memory blocks retain their original binding rule. Edge instructions
are covered by the same origin checks as the rest of the graph. Programs with an empty
origin inventory use the existing instruction-free construction, whose terminators
evaluate only the selected transfer.
[Lowering contract](../../Concrete/Interfaces/Contracts.lean) · [Origin proof](../../Concrete/Memory/ReferenceSSAOrigins.lean)

Two executable controls branch past a load from a materialized slot whose lifetime
has never begun. One also executes a guarded residual addition on the taken arm.
For both inputs, the Memory program and the actual reference output return 42,
and Lean proves target safety and full behavioral refinement. ISS-0120 remains
open for general behavioral refinement and the production cutover coordinated by fix (a).
[Conditional-edge controls](../../ConcreteChecks/StageInterfaces/Memory/ConditionalEdges.lean)

A second control calls a helper that loops back to its materialized, mutable entry
parameter. The actual reference output enters its prologue once, stores 7 on every
back edge, and diverges silently. The control proves target safety and full behavioral
refinement for every reachable allocation choice. An ordinary edge that encounters its
destination parameter dead on its first visit and live on a later one still obstructs
general behavioral refinement. The sealed `EdgeBodyLowers` requires `ParamStores`, which
fixes the same instruction sequence for both visits, and the `buildSSA` registration
admits no refusal. For a function with a residual addition and a dead-then-live
destination parameter, `Stage.Validated` for `buildSSA` is therefore unprovable, though
not unsound. Slice-language operations take no addresses and their only materialized
roots have empty types of size zero, so no slice program reaches this case. The limit
closes at landing step 2 with the grouped `ParamOutcome` transfer and a dead-then-live control.
[Edge contract](../../Concrete/Interfaces/Contracts.lean) · [buildSSA registration](../../Concrete/Interfaces/Pipeline.lean)
A terminating variant tests overflow of `p + 255`, re-enters with 0, and returns
to main. Lean checks complete source and target executions returning 42.
[Entry re-entry control](../../ConcreteChecks/StageInterfaces/Memory/EntryReentry.lean) · [Terminating variant](../../ConcreteChecks/StageInterfaces/Memory/EntryReentryTerminating.lean)

## SSA → BIR

Fix (a) owns the validated handoff and profile slot check. BIR formation preserves the decoded entry graph and refines the linked execution from that entry. Both stages run the same interpreter on their decoded graphs. Unreachable helper bodies can differ. Fix (d) owns the trap table and its origin proof. `BIR` indexes traps through `TrapIndex`; `BuildsBIR` requires valid lookup, origin preservation, behavior refinement against the graph’s execution rules and the resolved profile's BIR slot ceiling. The count is the largest function's number of BIR definitions, including block parameters,
destructure bindings and call destinations. The shared SSA/BIR interpreter reserves
register storage above the physical place IDs declared or named by lifetime instructions in each
function, preserving the
identity passed to spec address operations. An unresolved trap slot has neither a
successor nor a terminal result, including inside a callee. The resolved platform supplies the ISA, byte order and spec memory layout for either backend. Dominance-scoped validation can strengthen the invariant on the same graph before slice 3. Retire SSA's positional site creation and BIR's duplicate diagnostic identity and scalar vocabulary at cutover.

The handoff preserves the exact project used to resolve source locations and
produce runtime diagnostics, including sites in unreachable blocks. [Concrete/Interfaces/Formation.lean](../../Concrete/Interfaces/Formation.lean) pins the decidable `RegisterFormation` contract for SSA and BIR register CFGs, the deterministic stored-order backend feature scanner `firstUnsupported`, and the `AccountsFor` intra-IR occurrence-accounting relation, while [Concrete/Interfaces/Carriers.lean](../../Concrete/Interfaces/Carriers.lean) pins `runtimeSite` for runtime diagnostic projection. Both backend entries require a duplicate-free BIR function table, a present entry function, project-bound trap sites and well-formed tables in the decoded Memory view.

## BIR → LLVM

Fix (a) registers the exact emitter and the named LLVM premise. `LLVMInput` carries a target triple, data layout, structured LLVM items and the exact trap table. `LLVMMetadataMatches` checks the target fields and trap table. The trusted-base entry
`P_print` covers the meaning of the exact emitted LLVM module. The renderer serializes the checked header and the structured body into the actual toolchain bytes. The legacy printer inventory and inverse claim retire in the A11 cutover. Full-image stack, toolchain and launch requirements stay in the theorem's native artifact boundary.

## BIR → LCB

Fix (a) registers the guarded adapter and profile preparation. `LCBInput`
carries the hosted body, auxiliary jobs keyed by BIR function identity, runtime
bytes and the exact trap table. The verified handoff validates the emitted
jobs, checks symbol uniqueness, and runs the entry job in the pinned LCB
semantics. A job-admission refusal identifies a validation error on the exact candidate produced by the emitter. The candidate must still satisfy the encoding contract. The runtime projection uses the emitted diagnostic table to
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

On well-formed Memory handoffs, the registry's `buildSSA` contract permits only the
internal error `StageFailure.validationFailed`. The error identifies the failed rule
and a validation site covering the whole candidate, a function, or a position within
a function. For every handoff in this domain, `buildSSA_structural` proves that the
reference producer returns an SSA candidate satisfying the structural contract.

The pre-BIR frame budget is measured on SSA register definitions, and emitter
refusals must match the backend profile or the LCB linking guard.

When the driver adopts the registry in R-0743 step 6, `StageFailure.toRefusal` must establish
`(toRefusal f).exitCode = f.outcome.exitCode`.

The planned `StateWF` is an invariant of the physical Memory step. MIR's logical view is outside its scope.

`Pipeline.endToEnd` takes the validated pipeline and its trusted obligations as separate hypotheses.
The guarded `registeredLCBEndToEnd` theorem takes only validation, readiness and a successful run.
`Stage.Sound` includes the named behavior-preservation obligations on the
exact successful invocations, separately from structural checks and refusals.
The trusted base for the frozen interfaces contains the following obligations.

| Premise | Scope |
| --- | --- |
| `P_print` | Behaviors of the exact rendered LLVM module bytes under the fixed opaque `llvmBehaviors` interpretation refine the originating BIR program. |

The revised D5 asks for a reachable whole-program witness and a rejected
wrong-compiler mutant on each verified edge. Existing edge proofs count toward
that requirement. Trusted edges are exempt. Any control on the LLVM behavior
claim is necessarily conditional on `P_print` and the opaque `llvmBehaviors`
interpretation. Native-image and launch assumptions remain at the production
theorem boundary.

## Writer ownership

Use separate implementation modules so parallel proof and implementation work can proceed against the frozen signatures. These paths reserve ownership, including their eventual in-place retirements. Existing cross-cutting gates and root imports are integrated by (a) after the implementation branches are ready.

| Fix | Owned implementation paths and retirements |
| --- | --- |
| (e) | `Concrete/IntegratedCore.lean`, `Concrete/Core.lean`, `Concrete/Elab.lean`, `ConcreteSpec/IntegratedCore.lean`, `ConcreteSpec/Spec/Slice0.lean`, `ConcreteSpec/Spec/Slice1Syntax.lean`, `ConcreteSpec/Spec/Slice1Semantics.lean`, `ConcreteSpec/Spec/Scalar.lean`, `ConcreteSpec/Proofs/Slice0.lean`, `ConcreteSpec/Proofs/Slice1.lean`, `ConcreteSpec/Proofs/Scalar.lean`, `scripts/checks/compiler/f31_census.sh` |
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
  The remaining SSA obligation is behavioral refinement on safe inputs,
  including whole-root loan exclusion for owner writes and for owner
  copies under a mutable loan.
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

The 78-production grammar/verifier selector replacement, authoritative CST decoders, `Formation.lean` contracts, and the driver parser cutover (`Concrete/Parse.lean`, `Concrete/Stages.lean`, `Concrete/Refusal.lean`, `Concrete/Premises.lean`) landed in this single interface freeze against the 22-file pinned boundary. Because each post-freeze stage validator is proved universally over its frozen input invariant, subsequent production stage implementations and provisional retirements proceed independently against the sealed manifest without reopening the interface round.

ISS-0113 tracks D5 controls on the fixed slice
instances for checked and unchecked Core lowering, Memory lowering, SSA, BIR
and LCB. Each edge needs a reachable program and a rejected substitution at the
registered boundary.


ISS-0114 tracks indexed type-family
inspection in the semantic-parameter audit. ISS-0115 tracks aligning
intermediate slice domains with production backend coverage before cutover.
