### Slice 0 refusals at the driver entry

`Concrete.Driver.Refusals` states refusal soundness and completeness at the registered driver
entry used by `run_refines`, on both routes and at every profile. `refusal_sound` classifies every
refusal of the production run; parser and surface-preparation refusals are forbidden by the
specification under exactly the reported rule. `refusal_complete` shows that every source forbidden
under a parser rule or a surface rule is refused, under exactly its rule at the parser stage and
under its first violation in source order at surface preparation.
`Concrete.Frontend.SurfaceRefusals` proves surface preparation sound and complete against the
`Slice0Rules` judgments. Lexical and Core-checker refusals are carried with their stage's verdict;
their specification link, the classification of backend refusals and the manifest refusals are
open. The scanner's digit limit is classified as a resource limit. Kernel controls in
`ConcreteChecks/StageInterfaces/RefusalSpec.lean` pair each reachable rule with a refused program
and an accepted near-miss. The slice-0 grammar has no wildcard binding, so the parser refuses one
under `AdmittedProduction@3` before `NamedBinding@1` could be reported.
