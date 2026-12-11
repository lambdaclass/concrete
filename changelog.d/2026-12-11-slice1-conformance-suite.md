### Slice 1: the conformance suite and its rule-breaking mutants (R-0425, R-0499, R-0701)

Slice 1's examples are now one typed Lean suite (`ConcreteSpec/Conformance/Slice1.lean`, format in
`ConcreteSpec/Conformance.lean`, docs/decisions.md#decided-2026-12-11-slice1-manifest-and-suite,
Q4). It has 38 cases. Each case has the exact bytes of `main.con` and, optionally, of `Concrete.toml`,
and a tagged expectation: an exit status, an abort at its written call, or a refusal with its rule
and revision, kind, primary span and labelled related spans. `Case.holds` judges a case with the
Lean semantics. The manifest goes through the slice 1 0.1 decoder. A source's refusal is the one the
registered producer (`prepareSurface1`, the Core checker and `AdmissionView.render`) gives at
its typed selectors, which `owed_sound` proves to be `FirstApplicableRefusal`. Line and column are
recomputed from the bytes. An accepted manifest's case also states the policy it decodes to
(`Case.policy`: the required clauses and the stack budget), which must match exactly; a refused
manifest's case states none. `tests/slice1/conformance.jsonl` is the deterministic JSONL export
(header with suite schema 2, spec version and language-rules version, one case per line). Its
reader refuses a suite schema, specification version or language-rules version it does not read,
a line that is not the canonical compressed record (duplicate or unsorted keys, whitespace), an
unregistered rule, a span that stops before it starts, an unknown, repeated or out-of-order policy
clause and a stack budget outside 1 through 2^63-1, with a negative control for each.
`scripts/spec/conformance.lean` writes it, and `slice1_driver.lean` refuses a stale copy. The
runner reads the export, requires each case to hold through the registered front end with a
planted wrong span or kind not holding, and keeps the reference driver's execution, order and move
controls. The 21 files of `tests/slice1/` moved into the suite; the four byte-level witnesses of
`ConcreteSpec/Proofs/Surface1.lean` are now suite cases checked through the registered front end
(`Slice1Fixtures.lean`, from `frontEnd_sound`). `use-after-move` now returns 2, so it is a one-line
edit of its base `consume`.

Mutants name an admitted base and differ from it in one line (`Suite.mutationWellFormed`, by
`decide`). Each is chosen so that waiving exactly the guard occurrence and failed condition its
refusal reports leaves the program or manifest admitted.
`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean` has one kernel-checked control per
source mutant. Each reads the case's bytes through the certified lexer, the registered parser and
the elaborator. The base must hold and the mutant must hold refused. The source semantics then
reaches the fault the rule prevents, or the base's kind of terminal for a static discipline. Each
mutant's producer Core program must be isolated: waiving the reported guard occurrence in an
instrumented copy of the Core checker (`Slice1Waiver.checkBodyW`, equal to the checker when
nothing is waived by `checkBodyW_none`) admits it. A read waiver names the statement, operand
slot, binding and `ReadAllowed` condition, so a copy of a moved linear local stays refused
(`moved_copy_not_isolated`). The four manifest mutants are checked the same way against an
instrumented decoder (`ConcreteChecks/Conformance/Slice1ManifestMutations.lean`,
`ManifestWaiver.decodeW_none`). `live-at-return`, `unknown-destructure`, `missing-pin` and
`noncanonical-pin` have no base, because no one-line edit fails their obligation alone; the
kernel checks this for all but `unknown-destructure`, which is argued in the suite's header.
`source_mutants_first_refusal` gives each source mutant's `FirstApplicableRefusal` citing its rule.
An unused local before `abort();` is refused at the `abort` call, not at a return. The new mutants
are `unused-at-return` (an unused `Copy` local at `return`), `move-of-copy` on the new base
`copy-return`, and manifest mutants for the `[policy]` rules. Rule coverage is derived from the
live registry segment `Core.slice1Rules`, plus `SchemaItemKnown@4`, which judges `[policy]`.
`FreshBinder`, `FreshPattern` and `ClauseAccepted` are exempt for the reasons given in
`slice1Unexercisable`. The driver fails if an executed refusal leaves a required rule unexercised.
A control removes `linear-wildcard` and requires exactly `WildcardPermitted@1` to be reported, and
`coverage_requires_schemaItem` removes the refusals citing `SchemaItemKnown@4` and requires exactly
it.
