### Slice 0 refusals at the driver entry

`Concrete.Driver.Refusals` states refusal soundness and completeness at the registered driver
entry used by `run_refines`, on both routes and at every profile.

The specification's verdict `Forbids` is stated over specification relations:

* the lexical relation `Surface0.Lexes`;
* the shared recognition grammar and the slice-0 grammar `Surface0.Derives`;
* the `Slice0Rules` judgments;
* surface preparation's translation;
* the declarative Core typing judgment.

The registered lexer, the frozen decoder and the Core checker do not appear in it.

`refusal_sound` classifies every refusal of the production run. A source outside the slice-0
domain (its entry file is missing or it selects another slice) is classified as outside the
domain. For a source in the domain:

* every lexical refusal other than the digit limit, and every parser, surface and Core-checker
  refusal, is forbidden by the specification under exactly the reported rule;
* a digit-limit refusal carries the measured digit run that `WithinLimit@1` refuses; the literal
  is valid through its first digit past the limit, and the reported span is that digit's;
* a backend refusal reports no source cause, and is classified as a resource limit, backend
  policy or a validator refusal by the failure's form.

`forbids_unique` shows the specification forbids a source under at most one rule per route,
following the refusal-precedence decision. The two routes can forbid the same source under
different rules: `let x: u8 = 200 + 56;` with an unused `x` is forbidden under `AdditionFits@1` on
the checked route and under `LocalsUsed@1` on the unchecked route. `refusal_complete` shows that
every forbidden source is refused under exactly its rule, unless the run stops first at the
scanner's digit limit, a resource limit that can preempt any rule.

Supporting proofs:

* `Concrete.Lex.lexLossless_complete` proves the scanner complete for the lexical relation up to
  the digit limit, and `Concrete.Lex.lexes_unique` proves the token list unique.
* `Concrete.Lex.lexLossless_digitLimit` proves every digit-limit refusal measured at its
  reported span.
* `Concrete.Frontend.SurfaceRefusals` proves surface preparation sound and complete against the
  `Slice0Rules` judgments. The rule it reports is the rule of the first violation in source
  order (`FirstViolation`); the occurrence and its span are not fixed.
* `Concrete.Driver.Refusals.not_parseForbids_of_parsed` proves that the parser stage forbids
  under no rule a source whose token stream from the registered lexer the registered slice-0
  parser accepts.
* `Concrete.Driver.Refusals.unsupported_refusal_primary` proves that for `AdmittedProduction@3`
  and `DecimalLiteral@1` the reported primary span is the span of the derivation's first
  out-of-slice event.
* `Concrete.Frontend.CoreRefusals` proves the Core checker sound and complete against
  `CoreFirst`. `CoreFirst` is the first statement without a `StmtOkWith` derivation (under
  `LiteralTyped@1` or `AdditionFits@1`), then the return (under `LiteralTyped@1` or
  `LocalsUsed@1`).

The primary span of lexical, `Parsed@1`, surface and Core refusals, and the manifest refusals,
are open. When a source has several literals past the digit limit, the measurement may hold at
each of them; that the scanner reports the first is not stated.

Kernel controls in `ConcreteChecks/StageInterfaces/RefusalSpec.lean` cover:

* each reachable rule, with a refused program and an accepted near-miss;
* precedence, on programs with two violations;
* the digit limit's measurement at the reported span, a span it excludes, and two malformed
  tokens no digit-limit verdict covers (a radix prefix with no digits, and a zero run one digit
  past the limit);
* a missing entry file;
* a backend resource refusal, and a negative test of the backend classes' restriction to failures
  without a source cause.

The slice-0 grammar has no wildcard binding, so the parser refuses one under
`AdmittedProduction@3` before `NamedBinding@1` could be reported.
