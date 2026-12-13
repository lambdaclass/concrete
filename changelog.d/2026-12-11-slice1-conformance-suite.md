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
unregistered rule (a listed one controlled on the case reader alone), a span that stops before
it starts (controlled on the span reader alone), an
unknown, repeated or out-of-order policy clause, a stack budget outside 1 through 2^63-1, a case
id listed twice, a mutant whose base is not in the suite or is more than one line away, a policy
on a case without a manifest, a span outside its fixture's bytes or in a manifest the case does
not have, and a record whose rules are not the rules its case exercises (`Suite.exercised`, so a
rule listed twice), with a negative control for each. Its last step, `checkSuite`, evaluates
`Suite.wellFormed` itself, which now includes the span bounds (`Case.spanWithin`), and on failure
names the first condition the suite fails (`illFormed`); `decode_ok` proves that what `decode`
returns forms a `Suite.wellFormed` suite whose records list the rules their cases exercise.
`scripts/spec/conformance.lean` writes it, and `slice1_driver.lean` refuses a stale copy. The
runner reads the export, requires each case to hold through the registered front end with a
planted wrong span or kind not holding, and keeps the reference driver's execution, order and move
controls. The 21 files of `tests/slice1/` moved into the suite; the four byte-level witnesses of
`ConcreteSpec/Proofs/Surface1.lean` are now suite cases checked through the registered front end
(`Slice1Fixtures.lean`, from `frontEnd_sound`). `use-after-move` now writes `return 2;` after the
second `move t`, so its text is a one-line edit of its base `consume`; the source semantics stops
at the moved read (`.stuck .movedRead`) and never reaches that return.

Mutants name an admitted base and differ from it in one line (`Suite.mutationWellFormed`, by
`decide`). Each is chosen so that waiving exactly the guard occurrence and failed condition its
refusal reports leaves the program or manifest admitted, which the kernel checks per fixture.
`ConcreteChecks/StageInterfaces/Frontend/Slice1Mutations.lean` has one kernel-checked control per
source mutant. Each reads the case's bytes through the certified lexer, the registered parser and
the elaborator. The base must hold and the mutant must hold refused. The source semantics then
reaches the fault the rule prevents, or the base's kind of terminal for a static discipline. Each
mutant's producer Core program must be isolated: waiving the reported guard occurrence in an
instrumented copy of the Core checker (`Slice1Waiver.checkBodyW`, equal to the checker when
nothing is waived by `checkBodyW_none`) admits it. A read waiver names the statement, operand
slot, binding and `ReadAllowed` condition, so a copy of a moved linear local stays refused
(`moved_copy_not_isolated`), and a waiver naming the next operand slot lifts nothing on the three
read mutants (`read_waiver_compares_slot`). The four manifest mutants are checked the same way
against an instrumented decoder (`ConcreteChecks/Conformance/Slice1ManifestMutations.lean`),
which `ManifestWaiver.decodeW_none` proves is the decoder, its refusals tagged `Stop.refused`, when
nothing is waived. The pin controls read their fixture from the suite by id and have no result to
match when the id names no case, a case without a manifest, or an accepted manifest
(`waivedOnce_requires_fixture`). A waived pin gate selects no version, so that decoder stops at
`ManifestWaiver.Stop.unselected`, which it gives only when the waiver names a pin refusal
(`decodeW_unselected`). `live-at-return`, `unknown-destructure`, `missing-pin` and
`noncanonical-pin` have no base. For three of them the kernel checks, on that fixture only, that waiving the reported guard does not admit it: on
`live-at-return` the use clause still fails on the same binding; on `missing-pin` (and the plain
refusal `unsupported-pin-with-policy`) the waived gate stops unselected; on `noncanonical-pin` the
waived value rule leaves a pinless document that the gate refuses. Why no one-line edit isolates
these obligations in slice 1, including `unknown-destructure`, is argued in the suite's header and
not proved. The mutation harness (`refusal_mutation_controls.py`, `waiver_cases`) removes only the
pin-gate waiver, only the pin value waiver or only the read waiver's slot comparison, or renames
the `missing-pin` control's case key to one no case has. Each kill is judged from the elaborated
environment, not from source text (`scripts/checks/compiler/waiver_kill.lean`): the judge
elaborates the control file command by command and, right after each targeted theorem, which
Lean's parser must read as `theorem NAME : P = true := BODY` with no binders, elaborates in the
same scope the same `BODY` as a proof of `P = false`, in isolation: from the command state
the targeted command started in, discarded afterwards, so neither the negation nor anything its
elaboration added is visible to any other command. The statement is elaborated once, from that
same start state before the command and the negation, and both judgements compare against it. A mutant refutes exactly the controls that
target it only when each targeted theorem fails as written (an error, or a theorem absent or
depending on `sorryAx`), its statement elaborates to `@Eq Bool P true` with `P` closed and is the declared theorem's type, its
negation is a theorem whose type is exactly `@Eq Bool P false` for that `P` and whose axioms are
among `propext`, `Classical.choice` and `Quot.sound`, no other command reports an error,
every other declaration, a targeted theorem's `where` declarations included, has only those axioms, and the file matches, command by command, the
judge's record of the unmutated control file against the unmutated workspace: every declaration
but a targeted theorem and the constants Lean generates for a targeted command, a targeted
theorem's `where` declaration included, has the kind, universe parameters, type and (theorems
aside) value it has there and, when the file wrote it, is added by a command with the same owner
(the theorem the command declares, else the least name it wrote). A command wrote a constant when
Lean gave it a declaration range, whatever its name; what Lean generates (an equation lemma, a
matcher, its splitter) has none. Every such declaration of the record is still in the file
whatever its name, except a constant Lean generated under a name it reserves (an equation lemma),
which it adds when some proof first asks for it and which no constant the file has can then use, and each target's statement is the record's unless the probe names it
`--restated`; a statement's auxiliary constants are compared through their own helpers too. A failing diagnostic alone is never a kill. Two
negative controls are not counted: a proposition Lean proves by induction whose `decide +kernel`
gives the kernel's application mismatch, and a true conclusion, with `:=` and `by` on separate
lines, whose proof's `have` reads the mutated definition (the round-7 review's layout); that
file's unmutated twin is accepted; and a refuted target followed by an untargeted proof ordinary
Lean rejects (the round-8 review's reproducer, whose `exact?` found the negation before it was
isolated). Each is required to fail for exactly its listed reasons. Two record controls change or
remove an untargeted declaration of the manifest controls without an error; the record comparison
alone refuses each. Against the record of their own unmutated file, the round-9 review's two
reproducers are refused for exactly their reasons: a statement whose elaboration reads whether the
negation exists, proved as `false = false`, and an untargeted theorem `target.unrelated`, declared
by its own command, deleted. Keeping that theorem is accepted, and the same file without
`--restated` is refused for its changed statement. The round-10 review's reproducer, an untargeted
theorem `target._unrelated` replaced by a `where` declaration of the target with another type, is
refused for both its changed type and its changed command; so are a changed `where` declaration of
a target and a definition moved into a `mutual` block, and a kept `where` declaration is
accepted. The round-11 review's reproducer, a target's `where` declaration of the same type proved
by `sorry` (with `warningAsError` off in that file, so only the axiom audit sees it), is refused
for its `sorryAx`: the audit exempts the targeted theorems alone, not the rest of their commands. The harness names each record by a digest of its file and publishes it by linking a
complete temporary file into place, never over another; a control runs two keys' lookups at once
and checks each keeps its own file. The judge reads `-D` options as `lean` does: an
unregistered option, a value of the wrong type and an option given twice are refused, and so is a
`weak.` option, which `lean` would drop.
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
