# Slice 0 source rule review

Revision **6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d**, the one both independent reviewers read. The tables compare the specification with the owner's decisions. They were written at `66284acab` and brought up to this revision after those reviews. Both reviewers' verdict is REJECT; [their findings](#independent-reviews-at-6fd5ff4c) and what has changed since are listed below.

[The fixture inventory](slice0-fixtures.json) states the expected result of every `.con` file under [tests/slice0](../../tests/slice0), on the checked and the unchecked route. Fixture paths here and there are relative to that directory.

- `returns` gives the mathematical value and the hosted exit status.
- `traps` gives the exit status, the kind of the first failing operation, the operator's place and the number its diagnostic prints after `site`.
- `refuses` gives the stage, the registered rule with its revision, the place and, for a form of a later slice, the `required` slice: the first whose grammar derives the whole program.
- A place is a half-open zero-based byte range with the one-based line and byte column of its first byte.
- `pending` names each question of [`pending_rulings`](#pending-rulings) that the row depends on. Such a row records today's behavior. A ruling changes the row's data and no code of the check.
- `scanner` and `lcb` are resource limits of the compiler, on top of the source result, which they do not change. `review/digits_over_limit.con` has the result `LiteralTyped@1`, and the scanner stops before it at digit 1,025. `lcb_value_limit.con` returns 42, and the LCB backend stops at a different limit on each route.

**How the expectations were worked out.** For each refusal the reviewer took the stage and the rule from the decision record, named the piece of source text the decision cites (the first unexpected token, the statement after `return`, the closing brace on fallthrough, the first scalar that cannot continue the unit being read), and computed the byte range, line and column from the position of that text in the file. The `required` slices come from the [slice schedule](../../ROADMAP.md#vertical-slices) and the dated grammar. Values and trapping operators come from evaluating the program by hand, left to right. No entry was copied from a run. The first comparison with the specification found no difference. The numbers in `lcb` are the exception: the decisions do not fix them, and they record what the backend reports.

**What checks the inventory.**

| Check | What it compares | Where |
|---|---|---|
| `scripts/checks/lib/Slice0ReviewInventory.lean` | The inventory with the files, the registered rules and the [test manifest](../../tests/manifest.tsv) | Root checks |
| `slice0_exhaustive.lean inventory`, first half | Every row on both routes with the specification run on the file's exact bytes, with one planted error for each field | Slice 0 exhaustive (x86-64, 14 tokens) |
| `slice0_exhaustive.lean inventory`, second half | Every row on both routes with `concrete build` or the unchecked builder, and with both native images | The same job, after the first half |

The specification's lexical rules are relations with no evaluator in `ConcreteSpec`. The check reads tokens with the compiler's scanner, and only as far as `Exhaustive.lexical_correct` goes: accepted tokens are the ones `Surface0.Lexes` derives, and a refused file has no derivation. The refusal's place is the scanner's stop, `Concrete.Lex.LexicalStop`, which is stated in the compiler and not in `ConcreteSpec`. The compiler does not print a refusal's `required` slice, so only the specification is compared with that field.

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
| `ExpectedTypeLiteral` excludes suffixes in the fixed `u8` context | `grouped_answer.con` | `suffix.con` | Matches [OD138](../decisions.md#od138). |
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
| Release policy | Slice 0 closes on one checked target, aarch64-linux; x86_64-linux and then aarch64-macos follow alongside slice 1. A checked Linux image is static, links no libc and starts at Concrete's own `_start` ([2026-12-10](../decisions.md#decided-2026-12-10-libc-target)). Static musl stays for development builds and later hosted profiles. The trap claim rests on the launch premise [`P_stderr_exit`](../decisions.md#decided-2026-12-10-stderr-ready-premise). An image's stack demand is the window its checker proves ([2026-12-11](../decisions.md#decided-2026-12-11-image-stack-demand)). Claims about LLVM images are conditional, and the image is not independently checked until slice 1; its stack bound stays in slice 0 ([2026-12-16](../decisions.md#decided-2026-12-16-llvm-images-slice1)). Slice 0 meets the [ten conditions of 2026-12-09](../decisions.md#decided-2026-12-09-top-bar) as later amended. Installation is through Nix only. |

## Findings

| Finding | State | Evidence |
|---|---|---|
| F1: the schema lacked the approved stack-budget key | Resolved | [Manifest](../../ConcreteSpec/Spec/Manifest.lean): `schemaV0_1` admits `policy.max-stack-bytes`; `maxStackBytes?` accepts an integer from 1 through 9223372036854775807; the spellings beside it, such as `max_stack_bytes`, are refused by an example there; the value reaches `Settings.maxStackBytes`. [Registry](../../Concrete/Driver/Registry.lean): `imageStackBytesOf` supplies 8 MiB when the key is absent. |
| F2 / [ISS-0151](../../ISSUES.tsv): the number after `site` has no decided meaning | Open; the owner is asked | The [trap-line decision](../decisions.md#decided-project-runtime-2026-11-06) exposes `site <id>` and gives one example, site 0 for the only addition of a program. [Slice0Diagnostics](../../ConcreteSpec/Spec/Slice0Diagnostics.lean) counts binding slots and some atomic left operands, so the number differs from the textual order of the additions. The code is consistent: the transition stamps the slot, and the specification, both builders and the inventory agree. Every row with another number, or with more than one addition, is pending `site-number`. |
| F3: source observation could truncate an out-of-range return | Resolved | [Slice0Observation](../../ConcreteSpec/Spec/Slice0Observation.lean): `terminal` gives a value an outcome only in `0..255`; `terminal_ok_none` and the examples after it show that -1 and 256 have no observation. |

## Pending rulings

The inventory names these questions; the decisions do not answer them.

| Name | Question | Recorded today |
|---|---|---|
| `site-number` | What does `site <id>` number (F2)? | The diagnostic slot |
| `later-form` | Must slice 0 already report a decided later-slice spelling as not supported in this slice? | The scanner or the parser refuses it |
| `unused-local` | Is the location of `LocalsUsed` the `return` or the unused binder? | The `return` |
| `lexical-offset` | Is the location of a refusal inside a lexical unit the place where the unit stops being one, or its first byte? | Where it stops |
| `entry-name` | Is the location of `EntryName` the function's name or the whole function? | The name |
| `duplicate-binder` | Is the location of `FreshLocal` the second binder, its whole binding or the first binder? | The second binder |
| `suffix` | Is the location of `ExpectedTypeLiteral` the suffixed literal or its suffix? | The literal |
| `literal-location` | Is the location of `LiteralTyped` the literal or the binding whose type it does not fit? | The literal |

## Independent reviews at 6fd5ff4c

| Reviewer | Reviewed revision | Verdict |
|---|---|---|
| Claude, independent reviewer | `6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d` | REJECT |
| Codex, independent reviewer | `6fd5ff4c35a84ec915ec37c1cd62efd72d3c586d` | REJECT |
| agy | none | No review |

The two reviews' blocking findings, and the state of each on the branch that follows them. Only a new review can change a verdict.

| Finding | Claude | Codex | State |
|---|---|---|---|
| The specification was not run on the inventory | B1 | B2 | Addressed: the `inventory` check above |
| The inventory could not establish the exact first refusal | | B3 | Addressed: every row has its located refusal on each route |
| Spellings decided for later slices need a ruling on how slice 0 reports them | B3 | B1 | Open: `later-form` |
| The site number has no authority | B2 | N1 | Open: `site-number`, ISS-0151 |

The digit limit and the manifest's numeric limits are limits of the implementation that no decision sets. Final sign-off belongs to one integrated closure revision, reviewed as a whole.
