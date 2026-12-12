# Slice 1 spec plan (B1): inventory, gaps and build order

Status: working plan for the B1 spec increment. It is not a decision record. Spec-side work only:
the slice 1 compiler work waits for R-0744's checker-first design reviews and the gates in
[the before-slice-1 agreement](../decisions.md#decided-2026-12-06-before-slice1).

Base: `main` at `b5f9e9fc`, merged with `main` at `1ccd0d32` in round 9. Line numbers refer to the
branch head after that merge, except `ProjectPolicy.lean:230-287`, which cites code at `b5f9e9fc`
that the branch removed. Rows marked *this branch* cite work added or changed on the branch.

Sources read: ROADMAP slice table row 1 (`ROADMAP.md:363`), phase row B1 (`ROADMAP.md:289`) and
every R-id it lists, R-0603 (`ROADMAP.md:673`), R-0425 (`ROADMAP.md:709`), R-0499
(`ROADMAP.md:711`); decisions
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
| Slice 1 grammar productions (struct decls, `move NAME`, destructuring `let`, `NAME ( ) ;`, `let _: TYPE`) | exists | `ConcreteSpec/Spec/Surface0.lean:427-472` (shared grammar), `docs/grammar/slices-0-11.grammar:24-49`; derivation judgment `ConcreteSpec/Surface1.lean:114-160` (`TypeDerives`, `LetTailDerives`, `BodyDerives`, `DeclsDerive`, `Derives`) |
| Grammar completeness/uniqueness for slice 1 | exists | `ConcreteSpec/Proofs/SliceGrammar.lean:2573` (`surface1_derives_complete`), `:3273` (`surface1_derives_unique`), `:3246` (`surface1_derives_spansIn`) |
| Surface AST with written spans | exists | `ConcreteSpec/Surface1.lean:27` (`Expr`), `:43` (`Statement`), `:64` (`SourceProgram`) |
| Empty non-`Copy` struct and its literal | exists | Core: `ConcreteSpec/Spec/Slice1Syntax.lean:109` (`StructDecl`), `:122` (`Ty.isCopy`); surface: `Surface1.Expr.construct`; representation: `ConcreteSpec/Proofs/Surface1.lean:95` (`empty_struct_representation`) |
| Explicit `move t` reads; one read form per type | exists | `ConcreteSpec/Spec/Slice1Ownership.lean:44` (`UseAtom`), `:36-39` (`Entry.read`, `ctxMark`) |
| Use-after-move refusal: Core judgment | exists | `UseAtom` has no rule for a dead binding; refusal relation `ConcreteSpec/Spec/Slice1Refusal.lean:105` (`ReadRefused`), `:216` (`CoreRefused`) |
| Use-after-move refusal: code, rule and location | exists | Kind `Admission.Reason.movedBinding` (`ConcreteSpec/Admission/Types.lean:22`); rule `OwnershipRule.ReadAllowed@1` cited by the sealed `StageInterface.CoreContext.rule` (`ConcreteSpec/StageInterface.lean:261`). The location comes from the registered producer: `AdmissionView.render` renders a Core refusal at its typed selectors (`StageInterface.lean:2305`, `render_eq_some_iff` `:2345`), which `FirstApplicableRefusal` (`:5492`) uses as its location relation, and the ConcreteChecks Slice1Preparation controls check it from bytes. *This branch:* `Conformance.owed` computes it and `owed_sound` proves it is `FirstApplicableRefusal`. The suite case `use-after-move` pins the primary span, and the kernel checks it from the bytes (`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`). The compiler's narrower reference locator is finding F3 |
| Struct-destructuring `let` (consumes its scrutinee) | exists | Core `Stmt.letStruct` (`Slice1Syntax.lean:166`), pattern judgments `Slice1Ownership.lean:158-183`; fresh destructure witness `ConcreteSpec/Proofs/Surface1.lean:197` |
| One checked operation (`+` with evidence) | exists | `Slice1Ownership.lean:146` (`admitted`), `:234-241` (`ArithmeticPolicy`); policy split `ConcreteSpec/Proofs/Checker.lean:879`, `:972` |
| Return | exists | `Slice1Syntax.lean:172` (`Terminator`), `Slice1Ownership.lean:216` (`Discharged`) |
| `abort();` as the runtime trap example | exists | `Slice1Ownership.lean:221` (`AbortReady`); `ConcreteChecks/StageInterfaces/Frontend/Slice1Fixtures.lean:62` (`consume_abort_observed`: the suite case's bytes through the registered front end → admitted → trap at site 2 → process result 134 with the trap line) |
| Refused `200 + 56` control | exists | `ConcreteSpec/Proofs/Surface1.lean:204-207` (`overflowInput`, `overflow`); suite case `overflow` (*this branch*; it was `tests/slice1/overflow.con`); rule citation is the coarse `ProgramPermitted@1`: see finding F2 |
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
| Admitted bytes return or abort at their written call, given enough fuel | exists | `ConcreteSpec/Proofs/Surface1.lean:41` (`admitted_behaviour`). This is not R-0588's fact preservation; see section 5 |
| Positive correspondence controls | exists | `ConcreteSpec/Spec/Examples.lean:87-300` (Core programs with `check` and `run`), `ConcreteSpecEvidence/Slice1Source.lean:69-84`, and on the producer route `ConcreteChecks/StageInterfaces/Frontend/Slice1Fixtures.lean:112` (`fixtures_agree`) |
| Rule-breaking mutation controls (R-0499 done-when) | exists (*this branch*) | Seven source mutants and four manifest mutants in `ConcreteSpec/Conformance/Slice1.lean`, each a one-line edit of an admitted base (`suite_wellFormed`). One kernel control per source pair in `ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean`: the producer route reads the bytes, the base holds, the mutant holds refused, waiving exactly the guard occurrence and failed condition the mutant's first refusal reports (for a read: statement, operand slot, binding and `ReadAllowed` condition) admits its producer Core program (`Slice1Waiver.isolated`, through the instrumented checker `checkBodyW`, equal to the Core checker when nothing is waived by `checkBodyW_none`), and the source semantics reaches the prevented fault or the base's kind of terminal. `moved_copy_not_isolated` checks that a copy of a moved linear local stays refused as a copy of a linear local with its moved read waived. `source_mutants_first_refusal` gives each mutant's `FirstApplicableRefusal`. The manifest mutants are kernel-checked in `ConcreteChecks/Conformance/Slice1ManifestMutations.lean`: waiving exactly the guard occurrence each refusal reports gives a manifest the decoder accepts (`manifest_mutants_isolated`, through the instrumented decoder `ManifestWaiver.decodeW`, which `decodeW_none` proves equal, when nothing is waived, to `decodeWith` with its refusals tagged `Stop.refused`). Four refusals have no isolating one-line edit in slice 1 and are plain refused cases (F8): `live-at-return` (`live_at_return_not_isolated`), `unknown-destructure`, `missing-pin` and `noncanonical-pin` (`missing_pin_not_isolated`, `noncanonical_pin_not_isolated`) |

## 3. Project manifest: pin, `[policy]`, `[assumptions]` (R-0603, R-0589, R-0576)

| Obligation | Status | Where |
|---|---|---|
| Language-rules version value and canonical text | exists | `ConcreteSpec/Spec/ProjectPolicy.lean:14-49` (`LanguageRulesVersion`, `ofCanonical?`) |
| Selection: standalone uses the sole version; project requires an exact pin | exists | `ProjectPolicy.lean:62` (`LanguagePinAccepted@1`), `:82` (`selectLanguage`), `:90` (`selectLanguage_correct`) |
| Pin gate before schema; missing/unsupported refused | exists (spec pieces and the spec composition `decodeWith`), the compiler's composition separately | `ConcreteSpec/Spec/Manifest.lean:1069` (`pin?`), `:1142` (`schemaOf?`), `:1173` (`decodeWith`); compiler composition `Concrete/Driver/Project.lean:48` (`decodeManifest`), `:115` (`resolve`); driver controls `scripts/checks/compiler/slice1_driver.lean:383-427` |
| Declarative whole-manifest judgment with correspondence to `decodeManifest` | missing | Plan step 5. Today the spec states each layer, and the composition exists only as compiler code with `resolve_*` lemmas (`Concrete/Driver/Project.lean:125-209`) |
| Bounded TOML 1.0.0 recognizer | exists | `Manifest.lean:683` (`parse`), rules `:740-743` |
| Version 0.1 schema (`[budgets] ssa-work-ticks`, staged `[policy]`) | exists | `Manifest.lean:1100` (`schemaV0_1At`, one traversal for every stage), `:1135` (`schemaV0_1`, the compiler's stage), `:1138` (`schemaV0_1Slice1`), `:934` (`SchemaItemKnown@4`, which takes the stage's admitted keys); `:770` states that 0.1 is unfrozen until A2c (Q3) |
| `[policy] max-stack-bytes` (stack-budget amendment) | exists, selected by the compiler (slice 0 closure from main; on this branch it is the stage `schemaV0_1 = schemaV0_1At [.maxStackBytes]`) | `Manifest.lean:1021` (`MaxStackBytesAccepted@1`, 1 through 2^63-1), `maxStackBytesPath`, `Settings.maxStackBytes`; the driver exercises the compiler's stage. Checking the budget against the final linked binary is slice 0 closure work (7d) and obligation W3 |
| Per-table schema revisions | contradicted the decision; removed (`a5940c5f`) | `ProjectPolicy.lean:230-287` (`VersionedTable`, `TableVersionsAccepted@1`) conflicts with converged pin design item 2 ("no second file-level version or per-table versions"); retired in commit 2 below |
| Typed policy clauses and the predictable policy over facts | exists (typed boundary only) | `ProjectPolicy.lean:123` (`Clause`), `:164` (`checkClause`), `:183` (`ClauseAccepted@1`), `:226` (`predictable`) |
| `[policy]` keys for the predictable policy in `Concrete.toml` | exists in the spec (*this branch*), not selected by the compiler | Q1/Q3 ruled 2026-12-11. `Manifest.lean:838`: `PolicyKey` (kebab-case, one spelling, `spelling_ofSpelling?`), `schemaV0_1Slice1`, `decodeWith`; rules `SchemaItemKnown@4`, `PolicyClauseValueAccepted@1` (`:1003`). The driver checks the decoded clauses and budget in every table and integer form and the refused shapes (`checkPolicyDecoder`, `slice1_driver.lean:766`). The compiler still selects `schemaV0_1` (obligations W1-W2, finding F6) |
| `[assumptions]` table schema | reserved through slice 1 (Q2 ruling) | `reservedTables` (`Manifest.lean:909`); suite case `assumptions-reserved` |
| Assumption diff | exists (set comparison) | `ProjectPolicy.lean:235` (`assumptionDiff`), `:240` |
| `spec_version` header | exists (value) | `ConcreteSpec/Spec/Ident.lean:1914` (`specVersion`), 0.2 on *this branch* (Q3: each schema change bumps it) |

## 4. Conformance examples (R-0425, R-0701, R-0698, R-0573)

| Obligation | Status | Where |
|---|---|---|
| Source fixtures for slice 1 | exists (*this branch*) | The 21 former `tests/slice1/*.con` files and 17 new cases are now the exact bytes of `ConcreteSpec/Conformance/Slice1.lean` (38 cases) |
| Expected outcomes (exit / trap / refusal with rule and location) | exists (*this branch*) | `Conformance.Expectation`: exit status, abort at its call, or refusal with registered rule@revision, kind, primary span and labelled related spans; an accepted manifest's expected decoded policy (`Case.policy`: clauses and stack budget). `Suite.exercised` derives each case's rules |
| Runner through the Lean semantics | exists (*this branch*) | `Case.holds` (manifest decoder with the expected policy, then `owed`/`Slice1Source.run`). It runs on every case in `slice1_driver.lean`, which also checks that planted wrong spans, kinds, clauses and budgets do not hold; the kernel checks it on every source mutation pair. Its parse argument in the kernel controls is the registered front end, which `frontEnd_sound` (`ConcreteChecks/StageInterfaces/Frontend/Slice1FrontEnd.lean:53`) ties to `Surface0.Lexes` and `Surface1.Derives` |
| Byte-level kernel-checked examples | exists (*this branch*) | All through the producer route: the four former hand-derived witnesses are now suite cases (`move-chain`, `consume-abort`, `unused-before-abort`, `ordinary-134`) in `ConcreteChecks/StageInterfaces/Frontend/Slice1Fixtures.lean`, plus the 7 mutation pairs and 2 refused cases of `Slice1Mutations.lean` (F5 closed) |
| Each example names its rule; one versioned suite | exists (*this branch*) for the Lean runner | `tests/slice1/conformance.jsonl` (Q4 format, `ConcreteChecks/Conformance/Export.lean`), written by `scripts/spec/conformance.lean`. The driver refuses a stale copy. The compiler's runner (R-0698) is not yet a consumer |
| Slice 1 rule coverage claim (R-0701) | exists (*this branch*) | Registry: `rulesForSlice ⟨1⟩` = slice 0 ++ `Core.slice1Rules`, pinned to literal ids in `rule_registry.lean`. Suite: `slice1Required` is derived from `Core.slice1Rules` minus `slice1Unexercisable` (F4, F7), plus `SchemaItemKnown@4`, which judges the `[policy]` table and is registered with the manifest rules. The driver requires executed refusals to cover it. Controls: removing `linear-wildcard` must report exactly `WildcardPermitted@1`, and removing the refusals citing `SchemaItemKnown@4` must report exactly it (`coverage_requires_schemaItem`) |
| Manifest conformance examples (pin missing/unsupported/0.2-with-table/0.1-with-table) | exists (*this branch*) | Suite cases `pinned`, `missing-pin`, `noncanonical-pin`, `assumptions-reserved`, `unsupported-pin-with-policy`, `stack-budget`, `policy-alias`, `policy-clause-not-boolean`, `stack-budget-zero`; the driver controls remain (`slice1_driver.lean:383-427`) |
| Adversarial interaction workloads (R-0573) | missing | plan step 7 |

## 5. The remaining B1 rows

**Spec rows with a slice 1 disposition.**

| Row | Applies to slice 1 as | Status | Evidence or gap |
|---|---|---|---|
| R-0492 (scope-resolved identities; alias, symbol, binding and forgery controls) | Binding identity only: slice 1 has one function, no imports, aliases or symbols, and no persistent evidence identities | partial | Core identities are numeric (`ConcreteSpec/Proofs/LocalIdentity.lean:20`, `:32`). Scope refusals: `unknownLocal`, `duplicateBinder` and `reservedBinder`, rendered by `prepareSurface1` and ordered by `Proofs/Surface1Preparation.lean:679`, `:692`. Missing: a theorem that `prepareSurface1` gives every binder and pattern binder a fresh identity. Slice 0 has one (`BindingsWellScoped`, `StageInterface.lean:4348`, used at `:4610`), and slice 1 has none. Obligation F4 |
| R-0493 (typed arithmetic and casts from one semantics, with arithmetic-site facts) | `u8` `+` only, as slice 0; no casts; the new site kind is `abort();` | exists for the fragment | One semantics with two policies (`Slice1Ownership.lean:234-241`). Admitted programs have no implicit traps (`Proofs/Slice1.lean:755`). Trap sites sit at their written slots (`Proofs/Surface1Preparation.lean:325`, `prepareSurface1_trapSites`). *This branch:* the overflow mutant is refused statically and admitted under the runtime policy, where it traps at its operator. The arithmetic-site facts of the facts report are R-0575's and do not yet exist for slice 1 |
| R-0479 (refusals never become facts; refusals survive through results, text, JSON and exit codes; checked fix suggestions) | Refusal survival for every slice 1 refusal. Slice 1 offers no fix suggestions | partial | Survival from bytes to a located refusal: `Conformance.owed_sound` (*this branch*), and from refusal to text and exit code: `Concrete/Refusal.lean:190` (`Refusal.exitCode`), `:208` (`message`), `:259` (`render`). JSON diagnostics are R-0593's, not slice 1's. The gate (a planted rejected suggestion is suppressed) has nothing to act on until a suggestion exists |
| R-0588 (fact and capability preservation across indirect calls, specialization and packages) | Slice 1 has none of these boundaries: one function, no indirect calls, no generics, one package | blocked | There is nothing to preserve across, and the facts themselves (R-0575) are not derived for slice 1. The B1 obligation reduces to "the facts query reports slice 1's facts", which waits for R-0575's slice 1 increment. `admitted_behaviour` is not evidence for this row (section 2) |

**Rows that are not spec work.** R-0503, R-0504, R-0497, R-0501, R-0514, R-0521, R-0552, R-0579,
R-0580, R-0582 and R-0528 are compiler, validator, certificate or backend rows. Their slice 1
increments follow R-0744's design reviews and the reseal (before-slice-1 agreement items 1-5).
R-0586 (I/O driver infrastructure) has its reference launcher in
`Concrete/Driver/Reference.lean:44-57`. R-0599 (replayed counterexamples) is due at B1 and has no
artifact. It needs the R-0593 refusal payload first and is scheduled after step 7. R-0118, R-0700
and R-0698 are tooling rows that consume this plan's suite.

## 6. Findings (for the coordinator)

- **F1 (decision followed, code corrected).** `ProjectPolicy.lean:230-287` gave `[policy]` and
  `[assumptions]` their own schema revisions (`TableVersionsAccepted@1`). The converged pin design
  item 2 says each supported version selects its whole schema "with no second file-level version or
  per-table versions". `a5940c5f` retires the rule (`retiredRuleIds`) and removes the definitions.
- **F2 (sealed; reseal).** For slice 1, overflow and literal-range refusals cite the whole-program
  rule `ProgramPermitted@1` (`StageInterface.lean:261`, `CoreContext.rule`, `.returning`/`.aborting`
  arms), while slice 0 cites `AdditionFits` and `LiteralTyped`. A finer slice 1 rule identity needs a
  sealed change and belongs to the combined reseal.
- **F3 (compiler; reseal item 5).** The spec already locates every slice 1 refusal. `AdmissionView.render`
  renders each Core refusal at its typed selectors. `FirstApplicableRefusal` (`StageInterface.lean:5492`)
  is the location relation, and the registered slice 1 admission entry refuses with exactly such a
  refusal (`Concrete/IntegratedCore.lean:190`, `admissionEntry_one_error_iff`). The ConcreteChecks
  Slice1Preparation controls check the primary spans from bytes
  (`ConcreteChecks/StageInterfaces/Frontend/Slice1Preparation.lean:244`, `:451`). The gap is in the compiler's
  reference driver alone: `Reference.slice1OperationRefusal` (`Concrete/Driver/Reference.lean:32-42`)
  locates only `additionOverflowUnproven` and `movedBinding`, so the compiler cannot yet report the
  other slice 1 refusals at their location. Item 5 of the before-slice-1 agreement covers this.
- **F4 (obligation).** `OwnershipRule.FreshBinder` and `FreshPattern` cannot be broken from slice 1
  source, because preparation assigns fresh identities. The suite exempts them
  (`Conformance.slice1Unexercisable`), and their refused examples stay at Core level
  (`ConcreteSpecEvidence/Rules.lean:719`, `:724`). The exemption rests on a property that is not yet
  proved: owe a theorem that every binder `prepareSurface1` introduces is fresh against those before
  it (the slice 1 counterpart of `BindingsWellScoped`). It also discharges R-0492's binding part.
- **F5 (standing rule 1; closed).** The byte-level witnesses formerly in
  `ConcreteSpec/Proofs/Surface1.lean` built lexing and parsing derivations by hand. They are now
  suite cases checked through the registered front end (`Slice1Fixtures.lean`), whose derivations
  come from `frontEnd_sound` (`Lex.Bridge.lexStream_lexes`, `Parse.lexed_slice1_decodes`,
  `Lex.lex_correct`), proved for every text.
- **F6 (staging).** `Manifest.schemaOf?` is compiler-visible: the compiler imports it. Selecting
  slice 1's stage there would make the compiler accept policy clauses it does not yet enforce. The
  stack-budget amendment stages policy keys by slice, so `SchemaItemKnown@4` takes the stage's
  admitted keys and one traversal (`schemaV0_1At`) serves every stage: the compiler selects
  `schemaV0_1` (slice 0's closure, merged from main: `max-stack-bytes` alone) and the suite decodes with
  `schemaV0_1Slice1`. Obligations W1-W3 close this.
- **F8 (isolation limits).** Four slice 1 refusals cannot be isolated by a one-line edit. A linear
  local live at `return` is always unused too, because slice 1's structs are empty and linear and
  every read of one is a consuming `move`; the kernel checks that waiving the consumption clause on
  `live-at-return` leaves the use clause failing on the same binding. An undeclared struct fails at
  every reference, and every slice 1 struct name is read at least twice (constructor, then
  destructure or annotation); renaming one reference instead makes the types disagree. Both are
  plain refused cases. A manifest without an acceptable pin (`missing-pin`, `noncanonical-pin`)
  has no schema to be read with, because the pin selects the whole schema. On these fixtures the
  kernel checks that a waived pin gate selects no version (`ManifestWaiver.Stop.unselected`, given
  only when the waiver names a pin refusal, `decodeW_unselected`) and that a waived pin value rule
  leaves a pinless document the gate refuses; mutation controls remove each waiver and fail
  exactly its controls. `move-of-copy` moved to the base `copy-return`: under `return move x + 22;`
  the waived move leaves the operand without a known value, so the addition's evidence fails too.
- **F7 (exemption).** `ClauseAccepted@1` is in `Core.slice1Rules`, because the predictable policy is
  part of slice 1's schema. No suite case can exercise it yet, because a clause is judged against
  R-0575's per-function facts, which slice 1 does not derive. Its registry examples remain at the
  facts level. The suite exempts it with that reason.

## 7. Owner or agreement questions (answered 2026-12-11)

The coordinator's rulings are recorded in
[decided-2026-12-11-slice1-manifest-and-suite](../decisions.md#decided-2026-12-11-slice1-manifest-and-suite);
the owner may revisit them.

- **Q1. Predictable policy keys.** Kebab-case, one spelling and no aliases, boolean clauses and
  bounded integers. The schema has only the keys the slice 1 predictable policy enforces. The
  snake_case names in the explicit-clauses decision (`no_alloc`, `no_blocking`, `no_ffi`) are
  examples of facts fields, not TOML spellings. The decision records left spellings to schema
  review, which this ruling settles. No key accepts trusted assumptions, because slice 1 has none
  to accept.
- **Q2. `[assumptions]` at slice 1.** It stays reserved.
- **Q3. Schema growth under `0.1`.** The unfrozen 0.1 schema grows. Each change bumps its rule's
  revision and `spec_version` (now 0.2). The 0.1 schema is unfrozen until A2c and immutable after.
- **Q4. Suite format.** The typed Lean data is authoritative. The published form is deterministic,
  versioned JSONL: a header (suite schema, `spec_version`, language-rules version), then one case
  per line (id, rules, exact fixture bytes including an optional `Concrete.toml`, and a tagged
  expectation with a primary span and labelled related spans). It is staleness-gated and consumed
  by the Lean semantics runner.

## 8. Build order

Steps 1-4 were round 1, and round 2 corrected them and did steps 6 and 8 (spec side). Round 3
isolated the mutants (F8), staged `[policy]` under `SchemaItemKnown@4` with one traversal (F6),
checked the decoded policy and moved the F5 witnesses to the producer route. Round 4 narrowed the
read waiver to one operand slot and failed condition, kernel-checked the manifest mutants' isolation
(demoting the two pin mutants, F8), required `SchemaItemKnown@4` in suite coverage and hardened the
JSONL reader. Round 5 made a waived pin gate stop unselected, added the wrong-slot read control and
harness mutants removing each waiver, and refused duplicate case ids and out-of-range spans in the
reader. Round 6 made the pin controls fail when their fixture is missing, counted only refutations
in the waiver harness, and moved every `Suite.wellFormed` conjunct and `Suite.exercised` into the
reader, each with its own control. Round 7 counted a waiver-harness kill only on a checked proof
of the targeted controls' negations, made `Suite.wellFormed` itself the reader's gate
(`checkSuite`, `decode_ok`) and added a direct control for `decodeCase`'s rule registration.
Round 8 replaced the waiver harness's text rewriting with a Lean judge that decides each kill from
the elaborated environment (`scripts/checks/compiler/waiver_kill.lean`). Round 9 merged `main` at
`1ccd0d32` and `99421d0c`, elaborated each negation in isolation and compared every untargeted
declaration with the judge's record of the unmutated control file. Round 10 judged each control and
its negation against one elaboration of its statement, made before both; compared the record
command by command rather than by name prefix, a target's statement included; and moved the
evidence record format to `5` (the merge's boolean value and clause-value refusal change the
manifest codecs). Round 11 compared every declaration the control file writes, a targeted
theorem's `where` declarations included, telling a written declaration from a generated one by its
declaration range rather than its name, owned every command by what it writes, and keyed the
harness's records by a digest of their file, published without replacing another. Status is given
against this branch.

1. This plan. Done.
2. Retire per-table schema revisions (F1). Done (`a5940c5f`, with the driver correction `06720c50`).
3. R-0499 rule-breaking mutation controls. Done in round 2 as suite mutants with producer-route
   kernel controls. The round-1 hand-built `ConcreteSpecEvidence/Slice1Mutations.lean` is removed.
4. Slice 1 rule coverage (R-0701). Done: registry segment `Core.slice1Rules` with literal pins, and
   suite coverage derived from it with a removal control.
5. Declarative manifest judgment (`ManifestAccepted`/`ManifestRefused` over bytes) and its
   correspondence with `decodeManifest`, with the decided controls (0.2 plus a reserved table is
   `MANIFEST-PIN`; 0.1 plus the same table is `MANIFEST-KEY`). It lives in the spec, and the
   correspondence lives in `ConcreteChecks` because `decodeManifest` is compiler code. Open.
6. The versioned slice 1 conformance suite. Done: Lean data, JSONL export, staleness gate and the
   Lean semantics runner. The F5 witnesses are on the producer route. Open: R-0698's compiler runner
   as a second consumer.
7. R-0573 interaction workloads (move chains through destructuring across abort, overflow after
   consumption), the F4 freshness theorem, and R-0599 after R-0593's payload exists. Open.
8. The `[policy]` schema under 0.1 (Q1-Q3). Done in the spec and staged (F6). Open obligations, for
   when policy enforcement lands:
   - **W1.** Select slice 1's stage (`schemaV0_1Slice1`) in `Manifest.schemaOf?` (the slice 0
     closure stage, `schemaV0_1 = schemaV0_1At [.maxStackBytes]`, is selected since the merge of
     main), consume `Settings.clauses` in `Driver.decodeManifest`'s callers, and prove
     `Driver.decodeManifest` agrees with `Manifest.decodeWith` on the selected schema.
   - **W2.** Judge each required clause against R-0575's slice 1 facts (`ClauseAccepted@1`), then
     drop the F7 exemption and add suite cases with a satisfied and a violated clause.
   - **W3.** Check `max-stack-bytes` against the final linked binary's static bound (stack-budget
     amendment item 3) and refuse an over-budget or unknown bound.

## 9. Size

Slice 1's estimate is +15-30k lines in total (`ROADMAP.md:410`). The existing slice 1 spec on main
(the `Slice1*` spec files, `Surface1*` and their proofs, `Proofs/Slice1.lean`,
`Proofs/CoreRefusal.lean`, `Spec/Examples.lean` and `ConcreteSpecEvidence/Slice1Source.lean`) is
8,288 lines, not counting the slice 1 parts of `Proofs/Checker.lean`, the sealed preparation in
`StageInterface.lean` and the driver script. This round's net addition is reported in the round
report. Steps 5-7 are estimated at 1.5-3k lines.
