# Slice 0 source rule review

Revision **6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d**, the one both independent reviewers read. The tables compare the specification with the owner's decisions. They were written at `66284acab` and brought up to this revision after those reviews. Both reviewers' verdict is REJECT; [their findings](#independent-reviews-at-6fd5ff4c) and what has changed since are listed below.

[The fixture inventory](slice0-fixtures.json) states the expected result of every `.con` file under [tests/slice0](../../tests/slice0), on the checked and the unchecked route. Fixture paths here and there are relative to that directory.

- `returns` gives the mathematical value and the hosted exit status.
- `traps` gives the exit status, the kind of the first failing operation, the operator's place and the number its diagnostic prints after `site`.
- `refuses` gives the stage, the registered rule with its revision, the place and, for a form of a later slice, the `required` slice: the first whose grammar derives the whole program.
- A place is a half-open zero-based byte range with the one-based line and byte column of its first byte.
- `unit`, on every encoding and lexical refusal, is the first byte of what the source fails to complete: the token, comment, UTF-8 sequence or character.
- `later` names text of a program refused as malformed that is decided for a later slice, with that slice.
- `pending` names each question of [`pending_rulings`](#questions-for-the-owner) that the row depends on. Such a row records today's behavior. Each question says in its `applies` which rows depend on it: a cited rule, a refusal after the first byte of its `unit`, a `later` form, or a trap's site number and number of `+`. The check requires exactly those markers.
- `uncited_rules` gives the reason for each registered slice-0 rule that no row cites.

- `scanner` and `lcb` are resource limits of the compiler, on top of the source result, which they do not change. `review/digits_over_limit.con` has the result `LiteralTyped@1`, and the scanner stops before it at digit 1,025. `lcb_value_limit.con` returns 42, and the LCB backend stops at a different limit on each route.

`unit` and `later` are written by hand, and the check does not derive them. It requires a `unit` on exactly the encoding and lexical refusals, no later than the refusal's place, and a `later` form that is text of a program refused as malformed. A wrong `unit` within those bounds, or a `later` form left out together with its marker, is not reported ([ISS-0199](../../ISSUES.tsv)).

For the inventory check, a ruling is data. Remove the question and its markers from the inventory, and where the ruling changes a result, change its rows and the same result in the [test manifest](../../tests/manifest.tsv). No comparison or control of the check is written for one answer. A ruling that changes a result also needs the specification or the compiler changed, as its option says; the check then compares them with the new rows. Outside the inventory check, two files also record questions as undecided and must be edited by hand after a ruling, one that confirms today's behavior included:

- [IndependentSpec/Compare.lean](../../ConcreteChecks/IndependentSpec/Compare.lean), for `unused-local` (its finding F1), `later-form` (F2), `lexical-offset` (F3) and `suffix` (F6).
- [Driver/Refusals.lean](../../Concrete/Driver/Refusals.lean), for `unused-local`, `lexical-offset`, `entry-name`, `duplicate-binder`, `suffix` and `literal-location` (its list of locations the decided record does not fix, and for the first two `OpenLocations` and `reportedLocations`).

**How the expectations were worked out.** For each refusal the reviewer took the stage and the rule from the decision record, named the piece of source text the decision cites (the first unexpected token, the statement after `return`, the closing brace on fallthrough, the first scalar that cannot continue the unit being read), and computed the byte range, line and column from the position of that text in the file. The `required` slices come from the [slice schedule](../../ROADMAP.md#vertical-slices) and the dated grammar. Values and trapping operators come from evaluating the program by hand, left to right. No entry was copied from a run. The first comparison with the specification found no difference. The numbers in `lcb` are the exception: the decisions do not fix them, and they record what the backend reports.

**What checks the inventory.**

| Check | What it compares | Where |
|---|---|---|
| `scripts/checks/lib/Slice0ReviewInventory.lean` | The inventory with the files, the registered rules and the [test manifest](../../tests/manifest.tsv) | Root checks |
| `slice0_exhaustive.lean inventory`, first half | Every row on both routes with the specification run on the file's exact bytes, with a planted error for every field the comparison reports, a trap's kind and the run's stderr included | Slice 0 exhaustive (x86-64, 14 tokens) |
| `slice0_exhaustive.lean inventory`, second half | Every row on both routes with `concrete build` or the unchecked builder, and with both native images | The same job, after the first half |

The specification's lexical rules are relations with no evaluator in `ConcreteSpec`. The check reads tokens with the compiler's scanner, and only as far as `Exhaustive.lexical_correct` goes: accepted tokens are the ones `Surface0.Lexes` derives, and a refused file has no derivation. The refusal's place is the scanner's stop, `Concrete.Lex.LexicalStop`, which is stated in the compiler and not in `ConcreteSpec`. The compiler does not print a refusal's `required` slice, so only the specification is compared with that field. It prints the stage as the opening of the line, which separates an encoding from a lexical refusal although both cite `Lexed@2`; the builders are held to that opening, the rule and the place (`Exhaustive.opensAs`, `ConcreteChecks/Exhaustive/Print.lean`).

A negative control can be a refusal or an admitted source whose observation discriminates between two competing interpretations. A valid neighbor and a malformed or unsupported input can both fail a later checker rule when the row tests an earlier stage.

## Rule-to-example map and decision checklist

### Source bytes and token grammar

| Spec rule to check | Positive source | Negative source | Decision comparison |
|---|---|---|---|
| `Utf8.Decodes`, `SourceOk`, `SourceFailure` require UTF-8 and reject raw NUL and U+FEFF anywhere | `review/utf8_comment.con` | `review/bad_utf8.con`, `review/embedded_nul.con`, `review/embedded_bom.con` | Matches [Q4.2 / item 30](../decisions.md#recovered-59-30) and the explicit whole-file rule in [refusal precedence](../decisions.md#decided-2026-11-28-refusal-precedence). |
| `Whitespace`, `Trivia`, `LineComment`, `CommentBody` accept space, tab, LF, CR, CRLF, line comments ending at newline or EOF | `review/utf8_comment.con`, `review/bare_cr_comment.con`, `answer.con` | `review/unicode_space.con`, `review/block_comment.con`, `review/shebang.con` | Matches [item 30](../decisions.md#recovered-59-30), [refusal precedence](../decisions.md#decided-2026-11-28-refusal-precedence) and the [line-ending default](../decisions.md#mechanical-defaults-and-owner-veto-list). The block-comment input reaches parsing as punctuation. |
| `CommentRaw` excludes controls, bidi controls and Unicode line/paragraph separators, with the tab exception | `review/utf8_comment.con` | `review/raw_control_comment.con`, `review/raw_bidi_comment.con`, `review/unicode_line_separator.con` | Matches the lexer rule recorded by [refusal precedence](../decisions.md#decided-2026-11-28-refusal-precedence) and the linked raw-scalar authorities in `ForbiddenRaw` in [Surface0](../../ConcreteSpec/Spec/Surface0.lean). |
| `IdentStart`, `IdentContinue`, `Identifier` and exact case in lookup | `review/ascii_name.con`, `review/used_local.con` | `review/nonascii_name.con`, `review/wrong_case.con` | Matches [item 31](../decisions.md#recovered-59-31). Unicode remains valid inside the positive comment fixture. |
| Fixed words, identifier maximality, and longest punctuation match | `answer.con`, `bindings.con`, `review/ascii_name.con` | `review/arrow_split.con`, `reserved.con`, `reserved_move.con`, `reserved_struct.con`, `contextual_multiply.con` | Matches the [November 25 grammar](../decisions.md#decided-2026-11-25-freeze-and-grammar) and the [token ballot](../decisions.md#decided-2026-11-27-token-ballot). Splitting the arrow leaves a standalone `>`, which has no punctuation token and fails lexing. |
| `DigitsAccepted`, `IntegerLiteral` and `SuffixAccepted` consume the maximal integer candidate, exclude multi-digit decimal leading zero, and recognize lowercase radix digits and known suffixes | `zero.con`, `review/literal_max.con`, `unsupported.con`, `suffix.con` | `review/leading_zero.con`, `review/bad_hex_digit.con`, `review/bad_suffix.con`, `review/digit_separator.con` | Matches the [Slice 0 surface decision](../decisions.md#decided-slice0-surface-2026-11-06), [OD138](../decisions.md#od138) and the [token ballot](../decisions.md#decided-2026-11-27-token-ballot). Separators are dated to Slice 2. Radices and recognized suffixes proceed to their respective later judgments. |
| `WithinLimit` applies an inclusive digit budget in the production scanner | `review/digits_at_limit.con` | `review/digits_over_limit.con` | [The scanner](../../Concrete/Lex.lean) (`integerDigitLimit`) admits 1,024 decimal digits and stops at digit 1,025. Both inputs pass declarative lexing and fail `LiteralTyped` because the literal exceeds `u8`. The production driver reaches that Core refusal at the limit and reports an incomplete outcome, exit 2, one digit over. The limit is the compiler's, and no decision sets it. |
| Shared lexer recognizes string and byte escapes and quote-led labels | `review/string_token.con`, `review/byte_token.con`, `review/label_token.con` | `review/bad_string_escape.con`, `review/bad_byte_escape.con`, `review/bad_label.con` | Matches the baseline [escape lists](../decisions.md#recovered-59-33) and quote-led rules of [Surface0](../../ConcreteSpec/Spec/Surface0.lean). The positive examples reach recognition. Strings and bytes then fail Slice 0 eligibility. The label has no return-expression production. |

### Recognition, eligibility, and admission

| Spec rule to check | Positive source | Negative source | Decision comparison |
|---|---|---|---|
| `Derives.main` and complete recognition require the entry header, braces and EOF | `answer.con` | `review/entry_parameter.con`, `review/trailing_token.con`, `review/physical_eof.con` | Matches the [approved grammar](../decisions.md#decided-2026-11-25-freeze-and-grammar) and the [EOF rule](../decisions.md#decided-2026-11-28-refusal-precedence). Physical EOF follows the final non-ASCII trivia bytes. |
| `BodyDerives.bind`, `ret`, and `nil` recognize typed bindings and explicit semicolons, including the empty production | `review/used_local.con`, `answer.con`, `empty_body.con` | `unannotated.con`, `syntax_error.con` | Matches the [approved grammar](../decisions.md#decided-2026-11-25-freeze-and-grammar). The empty body passes recognition and fails `Returns`. |
| `ExprDerives`, `TailDerives` and `AtomDerives` recognize integer, local, grouping and plus forms | `zero.con`, `review/used_local.con`, `grouped_answer.con`, `bindings.con` | `review/unbalanced_group.con`, `multiply.con` | Matches the [approved grammar](../decisions.md#decided-2026-11-25-freeze-and-grammar). Multiplication passes wider recognition and fails Slice 0 eligibility. |
| `AdmittedProduction` requires a complete wider parse to issue a later-slice refusal. This includes typed named bindings, eligible immutable forms, and the sole admitted result type | `answer.con`, `review/used_local.con`; `conditional.con` passes wider recognition | `mutable.con`, `multiply.con`, `review/wildcard.con`, `review/entry_result.con`; `malformed_if.con` fails wider recognition | Matches the [refusal order](../decisions.md#decided-2026-11-28-refusal-precedence), the [entry result decision](../decisions.md#decided-2026-11-02-main) and [result production dates](../decisions.md#decided-2026-11-27-result-position). The wildcard is first supported in Slice 1 and therefore fails eligibility before `NamedBinding` can run. |
| `DecimalLiteral` limits Slice 0 to decimal atoms after complete recognition | `answer.con` | `unsupported.con`, `review/binary_literal.con`, `review/octal_literal.con`; `radix_missing_semi.con` fails earlier | Matches the [Slice 0 surface](../decisions.md#decided-slice0-surface-2026-11-06) and the [refusal order](../decisions.md#decided-2026-11-28-refusal-precedence). |
| `EntryName` is exactly `main` | `answer.con` | `review/entry_name.con` | Matches the [approved checker rules](../decisions.md#decided-2026-11-25-freeze-and-grammar). |
| `Returns` requires a return and `ReachableBody` refuses written statements after it | `answer.con`, `review/used_local.con` | `empty_body.con`, `fallthrough.con`, `after_return.con` | Matches [STMT-9 / STMT-14](../decisions.md#decided-2026-11-23-slice0-and-roadmap-answers) and the [refusal order](../decisions.md#decided-2026-11-28-refusal-precedence). |
| `ExpectedTypeLiteral` excludes suffixes in the fixed `u8` context | `grouped_answer.con` | `suffix.con` | [OD138](../decisions.md#od138) and the [literal decision](../decisions.md#decided-2026-11-08-language-literals) decide that the program is refused. The stage, the rule, the `required` slice and the place are not decided: question [`suffix`](#question-suffix). |
| `LocalBound` uses only prior bindings, including on a let RHS | `review/used_local.con`, `bindings.con` | `review/self_reference.con`, `review/wrong_case.con` | Matches the local-read contract in [Slice 0 proof infrastructure](../decisions.md#decided-project-proof-infrastructure). |
| `FreshLocal` excludes shadowing an earlier local | `bindings.con` | `review/duplicate_local.con` | Matches [OD67](../decisions.md#od67). The duplicate RHS reads the previous binding, so the first binding would have been used. |
| `UnreservedLocal` excludes main, builtin types and decided intrinsics | `legal_binder_trap.con`, `removed_builtin_names.con`, `local_vec_pop.con` | `review/shadow_main.con`, `reserved_binder_trap.con`, `intrinsic_shadow.con`, `shadow_byte_at.con`, and the other `shadow_*.con` intrinsics | Matches the [token ballot](../decisions.md#decided-2026-11-27-token-ballot), [OD153](../decisions.md#od153) and the [legacy-name ruling](../decisions.md#decided-2026-11-23-slice0-and-roadmap-answers). |
| `NamedBinding` requires a name | `review/used_local.con` | `review/wildcard.con` | Matches [OD62](../decisions.md#od62) and the [token ballot](../decisions.md#decided-2026-11-27-token-ballot). A source negative cannot reach the redundant surface check under the approved grammar. |
| `LiteralTyped` and `LocalsUsed` enforce representability and use of each bound Copy local. `Admitted` delegates to Core checking | `review/literal_max.con`, `review/used_local.con`, `bindings.con` | `review/literal_too_large.con`, `review/unused_local.con` | Matches [OD62](../decisions.md#od62) and the [explicit Slice 0 controls](../decisions.md#decided-project-proof-infrastructure). The two negative fixtures fail on both routes. |

### Arithmetic, evaluation, observation, and refusal

| Spec rule to check | Positive source | Negative or discriminating source | Decision comparison |
|---|---|---|---|
| `AdditionFits` and `Slice0Source.add` use representable `u8` operands, exact sum through 255 and overflow after 255. Static checking refuses proven overflow. Runtime checking retains it | `boundary.con` | `overflow.con` | Matches [Q6.1 / Q6.2](../decisions.md#decided-2026-11-05-core), the [no-hidden-traps decision](../decisions.md#decided-project-no-hidden-traps) and the explicit [checked/unchecked example](../decisions.md#decided-2026-11-28-refusal-precedence). |
| `TailDerives.more` folds left and `AtomDerives.group` controls grouping. Evaluate child additions before their parent | `review/left_associative.con` | `review/right_grouped.con` | Both trap. Left association traps on the first written plus without grouping. Explicit right grouping first evaluates `1 + 0` successfully and then traps at the outer plus, whose site is 2. Compare [grammar](../decisions.md#decided-2026-11-25-freeze-and-grammar) and [trap-site requirement](../decisions.md#decided-project-runtime-2026-11-06). See F2 for the ordinal convention. |
| `evalExpr` and `next` evaluate left operand before right and propagate the first fault | `review/both_operands_trap.con` | `review/right_operand_traps.con` | With both sides trapping, the left inner plus wins. Reducing just the left literal allows the right inner plus to win. Compare [first failure](../decisions.md#decided-2026-11-28-refusal-precedence) and the [trap-site requirement](../decisions.md#decided-project-runtime-2026-11-06). |
| `evalBody` and `next` evaluate earlier RHSs, extend the environment on success, and stop at return or fault | `two_site_second_trap.con`, `bindings.con` | `two_site_first_trap.con`, `after_return.con` | Changing one literal moves the trap from the later return to the earlier binding. Static rejection of a statement after return matches [STMT-14](../decisions.md#decided-2026-11-23-slice0-and-roadmap-answers). |
| `Slice0Source.terminal` and `observe` preserve return versus trap, even when the status bytes coincide | `review/exit_134.con`, `zero.con`, `boundary.con` | `overflow.con`, `review/literal_too_large.con` | Matches [Q7.10 and Q8.5](../decisions.md#decided-2026-11-05-core) and the [trap-line decision](../decisions.md#decided-project-runtime-2026-11-06). There is no overflow observation for the refused literal. A value outside `0..255` has no observation (F3). |
| `SourceText.positionAt` and `Slice0Source.resolveSite` preserve the operator location across CR, CRLF and tabs | `review/trap_byte_column.con`, `two_site_first_trap.con` | `two_site_second_trap.con`, `trap.con` | Matches [byte columns](../decisions.md#foundation-q10). The multiline controls distinguish line resets and shifted operator locations. The UTF-8 EOF control covers byte counting after non-ASCII trivia because admitted operators cannot follow a non-ASCII comment on its line. |
| `evalExprWith` and `evalBodyWith` carry site indices through atomic bindings, nested additions and temporary operand slots | `legal_binder_trap.con`, `review/right_grouped.con` | `overflow.con`, `review/left_associative.con`, `trap.con` | Matches the [trap-line shape](../decisions.md#decided-project-runtime-2026-11-06) and the simple site-0 [precedence example](../decisions.md#decided-2026-11-28-refusal-precedence). See F2 for the general index contract. |
| Refusal stack `Lexed → Parsed → AdmittedProduction/DecimalLiteral → SurfacePreparation → Core` reports the earliest failing stage | `unsupported.con`, `review/wrong_case.con`, `review/literal_too_large.con` | `review/encoding_before_lex.con`, `review/lex_before_parse.con`, `radix_missing_semi.con`, `review/parse_before_scope.con`, `review/surface_before_core.con` | Matches the [stage order](../decisions.md#decided-2026-11-28-refusal-precedence). Each earlier-stage control presents a later violation. In `review/eligibility_order.con`, the radix remains the first witness even though the later conditional raises the least admitting grammar slice from 2 to 3. |
| Surface refusals precede execution, and Core static refusal can differ from unchecked admission only where the route discharges arithmetic | `legal_binder_trap.con`, `overflow.con` | `reserved_binder_trap.con`, `review/literal_too_large.con`, `review/unused_local.con` | Matches the [shared frontend and route-specific checking contract](../decisions.md#decided-2026-11-28-refusal-precedence). A reserved binder stops before the arithmetic in its return. |

## Obligations beyond a source-file pair

| Obligation | Verification at integration |
|---|---|
| `Predictive`, `ParserCanStep` and producer coordinates | [Slice0Rules](../../ConcreteSpec/Spec/Slice0Rules.lean) quantifies over grammar, transitions or token streams. Use `answer.con` through the checked table for the valid route. A malformed program such as `syntax_error.con` must reach ordinary grammar refusal. A bad table, missing transition, or invalid producer coordinates require producer-level controls. See [refusal precedence](../decisions.md#decided-2026-11-28-refusal-precedence). |
| Core, source and launcher agreement | Compare the same admitted source through `Slice0Syntax`, `Slice0`, `Slice1Checker` and `Slice1Semantics` Slice 0 paths, `Slice0SourceSemantics`, `Slice0SmallStep`, and the [StageInterface](../../ConcreteSpec/StageInterface.lean). The source run ends in a range-checked `SourceOutcome` (`Slice0Source.terminal`), and source and Core share one observation and one trap line ([Transition](../../ConcreteSpec/Spec/Transition.lean): `projectObservation`, `renderTrapLine`). Both producer routes should preserve the value or first source trap. Under checked admission, verify no overflow observation is reachable. Use `exit_134` versus `overflow` as the trap/exit control. |
| Project policy | Compare [Manifest](../../ConcreteSpec/Spec/Manifest.lean) and [ProjectPolicy](../../ConcreteSpec/Spec/ProjectPolicy.lean) with the [manifest pin decision](../decisions.md#decided-2026-12-06-language-rules-pin) and the [stack-budget amendment](../decisions.md#amendment-2026-12-06-stack-budget) (`MaxStackBytesAccepted@1`, `SchemaItemKnown@4`; F1). Run equivalent absent/default or accepted manifest forms, malformed TOML, missing and unsupported pin, and unknown key controls with the same `answer.con`. These need project inputs in addition to source bytes. |
| Layout | [Slice0Layout](../../ConcreteSpec/Spec/Slice0Layout.lean) defines one profile, `linuxX8664Profile`. The compiler's [three targets](../../Concrete/Interfaces/Carriers.lean) all map to that 64-bit little-endian memory layout (`Profile.memoryTarget`), so there is no separate layout to review for aarch64. |
| Release policy | Slice 0 closes on one checked target, aarch64-linux; x86_64-linux and then aarch64-macos follow alongside slice 1. A checked Linux image is static, links no libc and starts at Concrete's own `_start` ([2026-12-10](../decisions.md#decided-2026-12-10-libc-target)). Static musl stays for development builds and later hosted profiles. The trap claim is conditional on a [launch premise](../decisions.md#decided-2026-12-10-stderr-ready-premise). An image's stack demand is the window its checker proves ([2026-12-11](../decisions.md#decided-2026-12-11-image-stack-demand)). Claims about LLVM images are conditional, and the image is not independently checked until slice 1; its stack bound stays in slice 0 ([2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)). Closure also needs the [ten conditions of 2026-12-09](../decisions.md#decided-2026-12-09-top-bar) as later amended and the [six additions of 2026-12-07](../decisions.md#closure-2026-12-07-spec-testing). This review does not say that they are met: for one, the [exhaustive run](../decisions.md#decided-2026-12-16-exhaustive-bound) is measured at 19 tokens on both Linux targets, but not on the exact closure candidate. Installation is through Nix only. |

## Findings

| Finding | State | Evidence |
|---|---|---|
| F1: the schema lacked the approved stack-budget key | Resolved | [Manifest](../../ConcreteSpec/Spec/Manifest.lean): `schemaV0_1` admits `policy.max-stack-bytes`; `maxStackBytes?` accepts an integer from 1 through 9223372036854775807; the spellings beside it, such as `max_stack_bytes`, are refused by an example there; the value reaches `Settings.maxStackBytes`. [Registry](../../Concrete/Driver/Registry.lean): `imageStackBytesOf` supplies 8 MiB when the key is absent. |
| F2 / [ISS-0151](../../ISSUES.tsv): the number after `site` has no decided meaning | Open; the owner is asked | The [trap-line decision](../decisions.md#decided-project-runtime-2026-11-06) exposes `site <id>` and gives one example, site 0 for the only addition of a program. [Slice0Diagnostics](../../ConcreteSpec/Spec/Slice0Diagnostics.lean) counts binding slots and some atomic left operands, so the number differs from the textual order of the additions. The code is consistent: the transition stamps the slot, and the specification, both builders and the inventory agree. Every row with another number, or with more than one addition, is pending [`site-number`](#question-site-number). |
| F3: source observation could truncate an out-of-range return | Resolved | [Slice0Observation](../../ConcreteSpec/Spec/Slice0Observation.lean): `terminal` gives a value an outcome only in `0..255`; `terminal_ok_none` and the examples after it show that -1 and 256 have no observation. |

## Questions for the owner

No decision answers these eight questions. Slice 0 closes with today's error messages ([owner, 2026-12-17](../decisions.md#decided-2026-12-17-current-messages)), so the questions about refused programs do not hold it up; the coordinator plans to settle every question before slice 2. Each can be answered on its own. "Today" is what the specification, the compiler and the inventory do now; in the inventory check, confirming it removes the question and its markers and changes nothing else. The statements to edit outside that check are named [above](#slice-0-source-rule-review). None is recommended here.

<a id="question-site-number"></a>
### `site-number`: what does the number after `site` count?

A trap prints `concrete: trap: overflow at main.con:LINE:COLUMN (site N)`. The line and column already identify the `+`. The only decided number is 0, for the single addition of a program without bindings. In `return 255 + (1 + 0);` the first `+` overflows.

| Option | `N` for that `+` | `let number: u8 = 255; return number + 1;` | What it changes |
|---|---|---|---|
| A, today: positions in the compiler's internal order, where a binding without an addition and some plain left operands also take a number | 2 | 1 | Nothing |
| B: additions counted in the order they run, from 0 | 1 | 0 | The specification's numbering, the proof that the compiled program keeps it, both backends' trap lines |
| C: `+` signs counted in the order they are written, from 0 | 0 | 0 | As B |
| D: a number with no stated meaning; only the line and column are promised | 2 | 1 | The decision and the specification's comments; tests still compare the number the compiler prints |

This is F2 and ISS-0151. Eight rows depend on it. The reviewers expect B and C to need a reseal.

<a id="question-later-form"></a>
### `later-form`: which programs does slice 0 call "not supported in this slice"?

A program that uses something decided for a later slice is refused either as unsupported, naming the slice that has it, or as malformed, like a typing mistake. The [surface decision](../decisions.md#decided-slice0-surface-2026-11-06) says the two are never confused. The [refusal order](../decisions.md#decided-2026-11-28-refusal-precedence) calls a program malformed when no slice derives it, and does not say whether "any slice" means the forms slice 0's parser already knows or every decided form. There are two kinds of later form: spellings (`4_2`, `'\x41'`, `"\u{41}"`, `&`, `<`, `==`, `~`) and productions, which combine them (a parameter list, `1 == 1`, `-1`, a second function).

| Option | `return 4_2;` | `return 1 == 1;` | `fn main(x: u8) -> u8` | What it changes |
|---|---|---|---|---|
| A, today: only the forms in the parser's early catalog (for example `if`, `let mut`, `20 * 2`, `0x2a`) are unsupported; every other later spelling or production is malformed | malformed, lexer | malformed, parser | malformed, parser | Nothing; the decision should then say that "any slice" means this catalog, and until when |
| B: every decided spelling is read, and productions stay those of the catalog | unsupported, slice 2 | malformed, parser | malformed, parser | The specification's token rules and vocabulary (a reseal), the scanner and its proofs, the rows with a later spelling |
| C: every decided spelling and every decided production | unsupported, slice 2 | unsupported, slice 3 | unsupported, slice 5 | As B, and the shared grammar and its parser table. The later slices' productions are a draft today, so they would first need approval for recognition |

Under B and C, `- >` in `review/arrow_split.con` becomes a parser refusal at the `-`, because `>` is then a token. Three rows depend on it: `review/digit_separator.con`, `review/arrow_split.con` and `review/entry_parameter.con`.

<a id="question-suffix"></a>
### `suffix`: how is `return 42u8;` refused?

It is decided that the suffix is refused, because the place already has a type. It is not decided which stage refuses it, under which rule, with which `required` slice and at which characters. The stage matters when a program has two errors, because the earlier stage is the one reported.

| Option | Stage and rule | `required` | Place | What it changes |
|---|---|---|---|---|
| A, today: a typing error | Surface checks, `ExpectedTypeLiteral@1` | none | `42u8` | Nothing |
| B: a typing error, at the suffix | As A | none | `u8` | The specification's surface preparation (a reseal), the compiler, one row |
| C: a form of slice 2, like `0x2a` | Recognition, `DecimalLiteral@1` | 2 | `42u8` | The specification's grammar requirement for integer tokens (a reseal), the parser, one row |

Under C the suffix is reported before an unknown name or a missing `return`, and it raises the `required` slice of a program that is already unsupported: `abort(); return 1u8;` needs slice 1 today and would need slice 2. The [independent semantics](../../ConcreteChecks/IndependentSpec/Compare.lean) gives C, and the specification gives A (its finding F6). One row depends on it: `suffix.con`.

<a id="question-lexical-offset"></a>
### `lexical-offset`: where is a token that goes wrong part-way?

In `return 0x2A;` the number starts at the `0` and stops being one at the `A`. The decision says that reading stops there, and does not say which of the two places the message gives.

| Option | `0x2A` | An invalid byte inside a UTF-8 sequence | A forbidden character in a comment | What it changes |
|---|---|---|---|---|
| A, today: where it goes wrong | the `A` | the invalid byte | the character | Nothing |
| B: the first byte of the token or UTF-8 sequence | the `0` | the first byte of the sequence | the character | The scanner and the theorem about where it stops; seven rows |
| C: as B, and a comment at its `//` | the `0` | the first byte of the sequence | the `//` | As B; ten rows |

The independent semantics gives B (its finding F3). Ten rows depend on it. No row has an invalid byte inside a longer sequence.

<a id="question-unused-local"></a>
### `unused-local`: where is a variable that is never read reported, and when?

In `let x: u8 = 42; return 42;` the variable `x` is never read. That is known only at the `return`, and the mistake is at `x`. The time matters when a later statement is also wrong, as in `let x: u8 = 1; let y: u8 = 256; return y;`.

| Option | Place | Reported for the second program | What it changes |
|---|---|---|---|
| A, today: at the `return`, after every statement is checked | `return 42;` | `256` does not fit | Nothing |
| B: at the variable, after every statement is checked | `x` | `256` does not fit | The specification's refusal location (a reseal); the order in which the Core checker looks for unused variables, so that the first one is cited; one row |
| C: at the variable, before later statements are checked | `x` | `x` is never read | As B, and the order of the Core checks |

The independent semantics gives C (its finding F1). [The 2026-12-11 audit notes](../decisions.md#proposal-2026-12-11-audit-reseal) describe the work for B. One row depends on it: `review/unused_local.con`.

<a id="question-entry-name"></a>
### `entry-name`: where is a program whose function is not `main` reported?

For `fn other() -> u8 { return 42; }`:

| Option | Place | What it changes |
|---|---|---|
| A, today | `other` | Nothing |
| B | The whole function | The specification's surface preparation (a reseal), the compiler, one row |

One row depends on it: `review/entry_name.con`.

<a id="question-duplicate-binder"></a>
### `duplicate-binder`: where is a second variable of the same name reported?

For `let x: u8 = 20; let x: u8 = x + 22; return x;`:

| Option | Place | What it changes |
|---|---|---|
| A, today | The second `x`, after its `let` | Nothing |
| B | The whole second `let` statement | The specification's surface preparation (a reseal), the compiler, one row |
| C | The first `x` | As B |

One row depends on it: `review/duplicate_local.con`.

<a id="question-literal-location"></a>
### `literal-location`: where is a number that is too large for its type reported?

For `let x: u8 = 256;` and `return 256;`:

| Option | Place | What it changes |
|---|---|---|
| A, today | `256` | Nothing |
| B | The statement that holds it: the whole `let`, or the whole `return` | The specification's refusal location (a reseal), the compiler, three rows |

Three rows depend on it, all of them a `return`: `review/literal_too_large.con`, `review/digits_at_limit.con` and `review/digits_over_limit.con`.

## Independent reviews at 6fd5ff4c

| Reviewer | Reviewed revision | Verdict |
|---|---|---|
| Claude, independent reviewer | `6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d` | REJECT |
| Codex, independent reviewer | `6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d` | REJECT |
| agy | none | No review |

Every finding of the two reviews, blocking and not, and its state on the branch that follows them. The same reviewers then read that branch at `674b7031cb257faef3a74881039f78ed3377e389`, its check and this record and not the whole specification again, and both answered REJECT; the states below include the changes made for that round. Only a new review can change a verdict.

| Finding | Claude | Codex | State, and where the rest of the work lives |
|---|---|---|---|
| The specification was not run on the inventory | B1 | B2 | Addressed: the `inventory` check above |
| The inventory could not establish the exact first refusal | | B3 | Addressed: every row has its located refusal on each route |
| Forms decided for later slices are refused as malformed; what "any slice" covers | B3 | B1, N2 | Open: [`later-form`](#question-later-form). The literals themselves are slice 2 work, [R-0722](../../ROADMAP.md#r-0722) |
| The site number has no authority | B2 | N1 | Open: [`site-number`](#question-site-number), ISS-0151 |
| Undecided places: unused local, lexical unit, entry name, second binder, literal | N7 | N2 | Open: one question each above |
| Stage, rule and place of a suffixed literal | N7 | N2 | Open: [`suffix`](#question-suffix) |
| The map named removed definitions, old revisions and old findings | N1 | N4 | Addressed in the tables above |
| The release row predated the December decisions | N2 | N4 | Addressed in the release row |
| The layout row claimed every target | N3 | | Addressed in the layout row |
| ISS-0150 and ISS-0152 were open although met | N4 | | Addressed: both closed in [ISSUES.tsv](../../ISSUES.tsv) |
| The header of `Expect.lean` described removed code | N5 | N4 | Addressed |
| The grammar approval lists `0x2A` as "not supported" | N6 | | No change needed: [item 2 of the same decision](../decisions.md#decided-2026-11-25-freeze-and-grammar) corrects that example, so `0x2A` is a lexical error and `0x2a` is not supported. `review/bad_hex_digit.con` and `unsupported.con` hold the two |
| Numeric limits no decision sets: 1,024 digits, 64 KiB and depth 16 for the manifest | N7 | N3 | Recorded: they are limits of the implementation, not language rules. No ruling is asked |
| The generated corpus of `diff_fuzz` does not reach the specification's interpreter | N8 | | Addressed in process, 2026-12-19: the [corpus gate](../../scripts/checks/compiler/diff_fuzz/README.md#the-comparison-with-the-specification) judges every generated case on both backends, on both routes except the four boundary chains (checked route only), against `Exhaustive.specification` on the same bytes; an LCB limit stop passes only where a size of the emitted body is above the validator's limit on a program the specification gives a return or a trap, with the line of the first such size in the validator's order (`Backend.LCBLimits.validateJob_first`), and the inputs that stop are pinned. The [frontend fuzz campaign](../../scripts/checks/compiler/frontend_fuzz.lean) evaluates the programs it accepts through the specification's source semantics (`specObservation`). What is left: the installed-CLI campaign listed in the [generator's README](../../scripts/checks/compiler/diff_fuzz/README.md#integration-dependencies), and R-0698 (the specification as oracle) in [ROADMAP](../../ROADMAP.md). The closure condition [differential random testing](../decisions.md#closure-2026-12-07-differential) is not recorded as met |

Final sign-off belongs to one integrated closure revision, reviewed as a whole.
