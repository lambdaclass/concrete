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

`refusal_sound` classifies every refusal of the production run. Lexical, parser, surface and
Core-checker refusals are forbidden by the specification under exactly the reported rule. A
digit-limit refusal carries the measured digit run that `WithinLimit@1` refuses. A backend
refusal reports no source cause.

`forbids_unique` shows the specification forbids a source under at most one rule, following the
refusal-precedence decision. `refusal_complete` shows that every forbidden source is refused
under exactly its rule, unless the run stops first at the scanner's digit limit, a resource
limit that can preempt any rule.

Supporting proofs:

* `Concrete.Lex.lexLossless_complete` proves the scanner complete for the lexical relation up to
  the digit limit, and `Concrete.Lex.lexes_unique` proves the token list unique.
* `Concrete.Lex.lexLossless_digitLimit` proves every digit-limit refusal measured.
* `Concrete.Frontend.SurfaceRefusals` proves surface preparation sound and complete against the
  `Slice0Rules` judgments. It reports exactly the first violation in source order
  (`FirstViolation`).
* `Concrete.Frontend.CoreRefusals` proves the Core checker sound and complete against
  `CoreFirst`. `CoreFirst` is the first statement without a `StmtOkWith` derivation (under
  `LiteralTyped@1` or `AdditionFits@1`), then the return (under `LiteralTyped@1` or
  `LocalsUsed@1`).

The primary span, the classification within backend refusals, and the manifest refusals are
open.

Kernel controls in `ConcreteChecks/StageInterfaces/RefusalSpec.lean` cover:

* each reachable rule, with a refused program and an accepted near-miss;
* precedence, on programs with two violations;
* the digit limit's measurement, and a malformed token no digit-limit verdict covers;
* a missing entry file;
* a backend resource refusal.

The slice-0 grammar has no wildcard binding, so the parser refuses one under
`AdmittedProduction@3` before `NamedBinding@1` could be reported.
