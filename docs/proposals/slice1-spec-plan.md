# Slice 1 spec plan (B1): inventory, gaps and build order

Status: working plan for the B1 spec increment. It is not a decision record. Spec-side work only:
the slice 1 compiler work waits for R-0744's checker-first design reviews and the gates in
[the before-slice-1 agreement](../decisions.md#decided-2026-12-06-before-slice1).

Base: `main` at `b5f9e9fc`. Line numbers refer to that revision unless a row says otherwise.

Sources read: ROADMAP slice table row 1 (`ROADMAP.md:360`), phase row B1 (`ROADMAP.md:286`) and
every R-id it lists, R-0603 (`ROADMAP.md:670`), R-0425 (`ROADMAP.md:706`), R-0499
(`ROADMAP.md:708`); decisions
[decided-2026-11-25-slice1-delegated](../decisions.md#decided-2026-11-25-slice1-delegated),
[decided-2026-12-06-before-slice1](../decisions.md#decided-2026-12-06-before-slice1),
[converged-2026-12-06-pin-design](../decisions.md#converged-2026-12-06-pin-design) and its
[stack-budget amendment](../decisions.md#amendment-2026-12-06-stack-budget).

Legend: **exists** = a Lean definition or theorem on main; **partial** = present but short of the
row's done-when; **missing** = no artifact; **decision** = needs an owner or Claude/Codex/agy
agreement before work, so it is not work this plan can do.

## 1. The approved linear component (row Q8.2, slice table row 1)

The grammar delta is the approved one; no spelling below is changed or questioned.

| Obligation | Status | Where |
|---|---|---|
| Slice 1 grammar productions (struct decls, `move NAME`, destructuring `let`, `NAME ( ) ;`, `let _: TYPE`) | exists | `ConcreteSpec/Spec/Surface0.lean:427-470` (shared grammar), `docs/grammar/slices-0-11.grammar:24-47`; derivation judgment `ConcreteSpec/Surface1.lean:114-160` (`TypeDerives`, `LetTailDerives`, `BodyDerives`, `DeclsDerive`, `Derives`) |
| Grammar completeness/uniqueness for slice 1 | exists | `ConcreteSpec/Proofs/SliceGrammar.lean:2573` (`surface1_derives_complete`), `:3273` (`surface1_derives_unique`), `:3246` (`surface1_derives_spansIn`) |
| Surface AST with written spans | exists | `ConcreteSpec/Surface1.lean:27` (`Expr`), `:43` (`Statement`), `:64` (`SourceProgram`) |
| Empty non-`Copy` struct and its literal | exists | Core: `ConcreteSpec/Spec/Slice1Syntax.lean:109` (`StructDecl`), `:122` (`Ty.isCopy`); surface: `Surface1.Expr.construct`; representation: `ConcreteSpec/Proofs/Surface1.lean:95` (`empty_struct_representation`) |
| Explicit `move t` reads; one read form per type | exists | `ConcreteSpec/Spec/Slice1Ownership.lean:44` (`UseAtom`), `:36-39` (`Entry.read`, `ctxMark`) |
| Use-after-move refusal: Core judgment | exists | `UseAtom` has no rule for a dead binding; refusal relation `ConcreteSpec/Spec/Slice1Refusal.lean:105` (`ReadRefused`), `:216` (`CoreRefused`) |
| Use-after-move refusal: code, rule and location | partial | Kind `Admission.Reason.movedBinding` (`ConcreteSpec/Admission/Types.lean:22`); rule `OwnershipRule.ReadAllowed@1` cited by the sealed `StageInterface.CoreContext.rule` (`ConcreteSpec/StageInterface.lean:261`); location asserted only by the driver script (`scripts/checks/compiler/slice1_driver.lean:725`, `checkCoreRefusal`, with a planted wrong location). The reference driver locates only overflow and moved-binding Core refusals (`Concrete/Driver/Reference.lean:32-42`): see finding F3 |
| Struct-destructuring `let` (consumes its scrutinee) | exists | Core `Stmt.letStruct` (`Slice1Syntax.lean:166`), pattern judgments `Slice1Ownership.lean:158-183`; fresh destructure witness `ConcreteSpec/Proofs/Surface1.lean:510-513` |
| One checked operation (`+` with evidence) | exists | `Slice1Ownership.lean:146` (`admitted`), `:234-241` (`ArithmeticPolicy`); policy split `ConcreteSpec/Proofs/Checker.lean:879`, `:972` |
| Return | exists | `Slice1Syntax.lean:172` (`Terminator`), `Slice1Ownership.lean:216` (`Discharged`) |
| `abort();` as the runtime trap example | exists | `Slice1Ownership.lean:221` (`AbortReady`); `ConcreteSpec/Proofs/Surface1.lean:456` (`consumed_abort_observed`: bytes → admitted → trap at site 2 → process result 134 with the trap line) |
| Refused `200 + 56` control | exists | `ConcreteSpec/Proofs/Surface1.lean:520-523` (`overflowInput`, `overflow`); fixture `tests/slice1/overflow.con`; rule citation is the coarse `ProgramPermitted@1`: see finding F2 |
| Elaboration as the erasure of registered preparation | exists | `ConcreteSpec/Surface1Elaboration.lean:35` (`elaborateChecked`), `:51` (`Admitted`); exact sites `ConcreteSpec/Proofs/Surface1Preparation.lean:325`; refusal order `:679`, `:692` |

## 2. Judgments, totality, correspondence and soundness (R-0499, R-0507, R-0514)

| Obligation | Status | Where |
|---|---|---|
| Independent declarative Core judgments | exists | `Checked` (`Slice1Ownership.lean:263`), `BodyOkWith` (`:225`), `StmtOkWith` (`:200`), `DeclsOk` (`:257`) |
| Executable checker ↔ judgment (acceptance) | exists | `ConcreteSpec/Proofs/Checker.lean:487` (`check_iff`), `:461` (`checkProgramWith_iff`) |
| Checker refusal ↔ declarative first refusal | exists | `ConcreteSpec/Proofs/CoreRefusal.lean:1030` (`checkProgramWith_error_iff_refused`) |
| Evaluator totality, fuel, determinism | exists | `ConcreteSpec/Proofs/Slice1.lean:23` (`runBody_mono`), `:101` (`exec_total`), `:96` (`exec_deterministic`); fuel exhaustion distinct (`:42`, `:87`) |
| Type and ownership soundness (R-0507) | exists | `Slice1.lean:718` (`checked_never_stuck`), `:722` (`checked_no_use_after_move`), `:755` (`checked_no_implicit_traps`), `:838` (`checked_finishes`) |
| Independent source semantics and source ↔ Core agreement | exists | `ConcreteSpec/Spec/Slice1SourceSemantics.lean:113` (`Slice1Source.run`); `ConcreteSpec/Proofs/Surface1Execution.lean:1593` (`execution_agrees`), `:1626` (`checked_execution_agrees`) |
| Admitted bytes behave (R-0588 at the source boundary) | exists | `ConcreteSpec/Proofs/Surface1.lean:41` (`admitted_behaviour`) |
| Positive correspondence controls | exists | `ConcreteSpec/Spec/Examples.lean:87-300` (Core programs with `check` and `run`), `ConcreteSpecEvidence/Slice1Source.lean:68-90` |
| Rule-breaking mutation controls (R-0499 done-when) | **missing** → built in this round | `ConcreteSpecEvidence/Slice1Mutations.lean` (commit 3 below) |

## 3. Project manifest: pin, `[policy]`, `[assumptions]` (R-0603, R-0589, R-0576)

| Obligation | Status | Where |
|---|---|---|
| Language-rules version value and canonical text | exists | `ConcreteSpec/Spec/ProjectPolicy.lean:14-48` (`LanguageRulesVersion`, `ofCanonical?`) |
| Selection: standalone uses the sole version; project requires an exact pin | exists | `ProjectPolicy.lean:61` (`LanguagePinAccepted@1`), `:81` (`selectLanguage`), `:89` (`selectLanguage_correct`) |
| Pin gate before schema; missing/unsupported refused | exists (spec pieces), composition in the compiler | `ConcreteSpec/Spec/Manifest.lean:868` (`pin?`), `:910` (`schemaOf?`); composition `Concrete/Driver/Project.lean:48` (`decodeManifest`), `:112` (`resolve`); driver controls `scripts/checks/compiler/slice1_driver.lean:378-415` |
| Declarative whole-manifest judgment with correspondence to `decodeManifest` | missing | Plan step 5. Today the spec states each layer, and the composition exists only as compiler code with `resolve_*` lemmas (`Concrete/Driver/Project.lean:122-206`) |
| Bounded TOML 1.0.0 recognizer | exists | `Manifest.lean:663` (`parse`), rules `:718-721` |
| Version 0.1 schema (`[budgets] ssa-work-ticks`) | exists | `Manifest.lean:892` (`schemaV0_1`), `:796` (`SchemaItemKnown@3`) |
| `[policy] max-stack-bytes` (stack-budget amendment) | missing on main | slice 0 closure work (7d), not B1; `reservedTables` still lists `policy` (`Manifest.lean:779`) |
| Per-table schema revisions | contradicts decision → removed in this round | `ProjectPolicy.lean:230-287` (`VersionedTable`, `TableVersionsAccepted@1`) conflicts with converged pin design item 2 ("no second file-level version or per-table versions"); retired in commit 2 below |
| Typed policy clauses and the predictable policy over facts | exists (typed boundary only) | `ProjectPolicy.lean:122` (`Clause`), `:163` (`checkClause`), `:182` (`ClauseAccepted@1`), `:225` (`predictable`) |
| `[policy]` keys for the predictable policy in `Concrete.toml` | **decision** | Q1, Q3 below |
| `[assumptions]` table schema | **decision** | Q2, Q3 below |
| Assumption diff | exists (set comparison) | `ProjectPolicy.lean:295` (`assumptionDiff`), `:300` |
| `spec_version` header | exists (value) | `ConcreteSpec/Spec/Ident.lean:1911` (`specVersion`) |

## 4. Conformance examples (R-0425, R-0701, R-0698, R-0573)

| Obligation | Status | Where |
|---|---|---|
| Source fixtures for slice 1 | exists | `tests/slice1/*.con` (21 files) |
| Expected outcomes (exit / trap / refusal with rule and location) | partial | private `cases` in `scripts/checks/compiler/slice1_driver.lean:689-699`; refusals assert kind, rule and primary location and refuse a planted wrong location; accepted examples name no rule |
| Runner through the Lean semantics | partial | the same driver runs `Slice1Source.run`, the Core checker and `run` on the producer's parse (`slice1_driver.lean:735-760`). It is an interpreter test, not a kernel proof |
| Byte-level kernel-checked examples | exists for 4 programs | `ConcreteSpec/Proofs/Surface1.lean:437-480` (hand-derived lexing and parsing; see F5) |
| Each example names its rule; one versioned suite consumed by both runners | missing | Plan step 6 |
| Slice 1 rule coverage claim (R-0701) | **missing** → built in this round | `ConcreteSpec/Spec/Rules.lean:128` (`rulesForSlice` returns `none` for slice 1); commit 4 below |
| Manifest conformance examples (pin missing/unsupported/0.2-with-table/0.1-with-table) | partial | driver controls only (`slice1_driver.lean:378-415`); plan step 6 |
| Adversarial interaction workloads (R-0573) | missing | plan step 7 |

## 5. Rows of the B1 list that are not spec work

R-0503, R-0504, R-0497, R-0501, R-0514, R-0521, R-0552, R-0579, R-0580, R-0582 and R-0528 are
compiler, validator, certificate or backend rows. Their slice 1 increments follow R-0744's design
reviews and the reseal (before-slice-1 agreement items 1-5). R-0586 (I/O driver infrastructure)
has its reference launcher in `Concrete/Driver/Reference.lean:44-57`. R-0599 (replayed
counterexamples) is due at B1 and has no artifact; it needs the R-0593 refusal payload first and is
scheduled after step 6. R-0118, R-0700 and R-0698 are tooling rows that consume this plan's suite.

## 6. Findings (for the coordinator)

- **F1 (decision followed, code corrected).** `ProjectPolicy.lean:230-287` gives `[policy]` and
  `[assumptions]` their own schema revisions (`TableVersionsAccepted@1`). The converged pin design
  item 2 says each supported version selects its whole schema "with no second file-level version or
  per-table versions". Commit 2 retires the rule (`retiredRuleIds`) and removes the definitions.
- **F2 (sealed; reseal).** For slice 1, overflow and literal-range refusals cite the whole-program
  rule `ProgramPermitted@1` (`StageInterface.lean:261`, `CoreContext.rule`, `.returning`/`.aborting`
  arms), while slice 0 cites `AdditionFits` and `LiteralTyped`. A finer slice 1 rule identity needs a
  sealed change and belongs to the combined reseal.
- **F3 (compiler; reseal item 5).** `Reference.slice1OperationRefusal` locates only
  `additionOverflowUnproven` and `movedBinding`. Live-linear-at-return, unused-before-abort,
  linear wildcard, copy-of-linear and move-of-copy refusals have no reference location. Item 5 of
  the before-slice-1 agreement ("slice-indexed preparation and admission with parser-derived,
  project-checked diagnostic locations") covers this.
- **F4.** `OwnershipRule.FreshBinder` and `FreshPattern` cannot be broken from slice 1 source,
  because preparation assigns fresh identities. Their refused examples stay at Core level
  (`ConcreteSpecEvidence/Rules.lean:719`, `:724`). No source-level mutation is possible.
- **F5 (standing rule 1).** The byte-level witnesses in `ConcreteSpec/Proofs/Surface1.lean:261-480`
  build lexing and parsing derivations by hand. The producer route (`Concrete.Lex` soundness and
  `sliceParser_ok_derives_iff`) should supply them; plan step 6 moves them.

## 7. Owner or agreement questions (answered 2026-12-11)

- **Q1. Predictable policy keys.** The stack amendment admits later `[policy]` keys "only when their
  slice lands, after their schema is approved". The explicit-clauses decision lists snake_case
  examples (`no_alloc`, `no_blocking`, `no_ffi`), the converged design requires kebab-case keys
  without aliases, and the amendment's example uses `no-alloc`. The spellings, the value type
  (boolean versus a list of accepted premises) and how a key expresses accepted trusted assumptions
  (the predictable-policy decision requires that) need approval.
- **Q2. `[assumptions]` at slice 1.** R-0589 admits each declaration "at the milestone where the
  selected manifest schema admits" it. Slice 1 has no heap, foreign function or trusted surface to
  declare. Either keep `[assumptions]` reserved through slice 1, or approve its first keys.
- **Q3. Schema growth under `0.1`.** R-0603 says later slices' schemas and versioning stay owner
  questions. Adding `[policy]` keys changes what pin `0.1` selects. Either the 0.x series may grow
  the `0.1` schema before the freeze, or slice 1 needs a new supported version.
- **Q4. Suite format.** R-0425's suite is "versioned and published at 0.1". The file format of
  that published suite (Lean data versus a text table such as `tests/manifest.tsv`) is not decided.
  Plan step 6 keeps it as Lean data until it is.

## 8. Build order

Commits 1-4 are this round. Each builds on its own.

1. This plan.
2. Retire per-table schema revisions (F1). Spec plus evidence; no compiler change.
3. R-0499 rule-breaking mutation controls for slice 1: one positive program, and for each slice 1
   rule a one-edit mutant. The registered preparation elaborates both, the checker refuses the
   mutant with exactly the targeted refusal, the declarative `CoreRefused` holds for the same refusal,
   and the mutant's execution reaches the fault the rule exists to prevent where one exists.
4. Slice 1 rule coverage (R-0701): `rulesForSlice ⟨1⟩`, cumulative over slice 0, checked by the
   existing exporter (`scripts/spec/rules.lean`), with a control that slice 0's list does not cover
   slice 1.
5. Declarative manifest judgment (`ManifestAccepted`/`ManifestRefused` over bytes) and its
   correspondence with `decodeManifest`, with the decided controls (0.2 plus a reserved table is
   `MANIFEST-PIN`; 0.1 plus the same table is `MANIFEST-KEY`). It lives in the spec, and the
   correspondence lives in `ConcreteChecks` because `decodeManifest` is compiler code.
6. One versioned slice 1 conformance suite as Lean data: each example names its rules, source path
   and outcome (exit code, trap kind and location, or refusal kind, rule@revision and location),
   including manifest examples. The driver consumes it instead of its private `cases`. Producer
   derivations replace the hand-built byte witnesses (F5).
7. R-0573 interaction workloads (move chains through destructuring across abort, overflow after
   consumption) and R-0599 after R-0593's payload exists.
8. After Q1-Q3 are answered: the `[policy]` and `[assumptions]` schema for the selected version,
   wired into `schemaOf?`, with refusal and replay controls.

## 9. Size

Slice 1's estimate is +15-30k lines in total (`ROADMAP.md:407`). The existing slice 1 spec on main
(the `Slice1*` spec files, `Surface1*` and their proofs, `Proofs/Slice1.lean`,
`Proofs/CoreRefusal.lean`, `Spec/Examples.lean` and `ConcreteSpecEvidence/Slice1Source.lean`) is
8,288 lines, not counting the slice 1 parts of `Proofs/Checker.lean`, the sealed preparation in
`StageInterface.lean` and the driver script. This round's net addition is reported in the round
report. Steps 5-7 are estimated at 1.5-3k lines.
