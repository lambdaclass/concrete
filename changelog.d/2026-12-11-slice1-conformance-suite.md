### Slice 1: the conformance suite and its rule-breaking mutants (R-0425, R-0499, R-0701)

Slice 1's examples are now one typed Lean suite (`ConcreteSpec/Conformance/Slice1.lean`, format in
`ConcreteSpec/Conformance.lean`, docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite,
Q4). It has 37 cases. Each case has the exact bytes of `main.con` and, optionally, of `Concrete.toml`,
and a tagged expectation: an exit status, an abort at its written call, or a refusal with its rule
and revision, kind, primary span and labelled related spans. `Case.holds` judges a case with the
Lean semantics. The manifest goes through the slice 1 0.1 decoder. A source's refusal is the one the
registered producer (`prepareSurface1`, the Core checker and `AdmissionView.render`) gives at
its typed selectors, which `owed_sound` proves to be `FirstApplicableRefusal`. Line and column are
recomputed from the bytes. `tests/slice1/conformance.jsonl` is the deterministic JSONL export (header with
suite schema, spec version and language-rules version, one case per line).
`scripts/spec/conformance.lean` writes it, and `slice1_driver.lean` refuses a stale copy. The
runner reads the export, requires each case to hold through the registered front end with a
planted wrong span or kind not holding, and keeps the reference driver's execution, order and move
controls. The 21 files of `tests/slice1/` moved into the suite. `use-after-move` now returns 2 and
`unknown-destructure` returns 1, so each mutant is a one-line edit of its base.

Mutants name an admitted base and differ from it in one line (`Suite.mutationWellFormed`, by
`decide`). Each is chosen so that waiving its target obligation leaves the program admitted.
`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean` has one kernel-checked control per
source mutant. Each reads the case's bytes through the certified lexer, the registered parser and
the elaborator. The base must hold and the mutant must hold refused. The source semantics then
reaches the fault the rule prevents, or the base's kind of terminal for a static discipline. The
overflow mutant must also be admitted under the runtime arithmetic policy.
`source_mutants_first_refusal` gives each source mutant's `FirstApplicableRefusal` citing its rule.
An unused local before `abort();` is refused at the `abort` call, not at a return. The new mutants
are `unused-at-return` (an unused `Copy` local at `return`) and manifest mutants for the pin and
`[policy]` rules. Rule coverage is derived from the live registry segment `Core.slice1Rules`.
`FreshBinder`, `FreshPattern` and `ClauseAccepted` are exempt for the reasons given in
`slice1Unexercisable`. The driver fails if an executed refusal leaves a required rule unexercised.
A control removes `linear-wildcard` and requires exactly `WildcardPermitted@1` to be reported.
