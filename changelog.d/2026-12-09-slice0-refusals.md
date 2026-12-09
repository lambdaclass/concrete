### Slice 0 refusals at the driver entry

`Concrete.Driver.Refusals` states refusal soundness and completeness at the registered driver
entry used by `run_refines`, on both routes and at every profile. The specification's verdict
`Forbids` is stated over the lexical relation `Surface0.Lexes`, the shared recognition grammar
and the slice-0 grammar `Surface0.Derives`; the registered lexer and the frozen decoder do not
appear in it. `refusal_sound` classifies every refusal of the production run; lexical, parser and
surface-preparation refusals are forbidden by the specification under exactly the reported rule.
`forbids_unique` shows the specification forbids a source under at most one rule, following the
refusal-precedence decision. `refusal_complete` shows that every source forbidden under a lexical,
parser or surface rule is refused under exactly that rule, unless the run stops first at the
scanner's digit limit, a resource limit that can preempt any rule.
`Concrete.Lex.lexLossless_complete` proves the scanner complete for the lexical relation up to the
digit limit, and `Concrete.Lex.lexes_unique` proves the token list unique.
`Concrete.Frontend.SurfaceRefusals` proves surface preparation sound and complete against the
`Slice0Rules` judgments and reports exactly the first violation in source order
(`FirstViolation`). Core-checker refusals are carried with the checker's verdict; their
specification link, the classification of backend refusals and the manifest refusals are open.
Kernel controls in `ConcreteChecks/StageInterfaces/RefusalSpec.lean` pair each reachable rule with
a refused program and an accepted near-miss, and check precedence on programs with two surface
violations. The slice-0 grammar has no wildcard binding, so the parser refuses one under
`AdmittedProduction@3` before `NamedBinding@1` could be reported.
