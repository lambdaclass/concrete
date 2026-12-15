### Slice 0 trust report: a generated summary and appendix (R-0763, part 1)

The trust report has two generated parts, both produced by
`scripts/checks/compiler/trust_report.lean` from `ConcreteChecks/TrustReport.lean`, the Lean
registry and the premise catalog, and never written by hand:

- `docs/slice0/TRUST_REPORT.txt`, the summary: at most 60 lines of at most 100 columns. It states the
  end theorem with its Lean name, docstring, hypotheses and its own axioms; the image step with its handoff,
  premises and launch and run conditions; the trusted base in one list (the Lean kernel and which
  libraries each independent checker re-checks, the premise counts by trust class and the catalog
  premises open between the end theorem and a running LCB image, among them P_isa and
  P_process_fidelity (ISA and OS model fidelity), toolchains and the Nix seed, checkers not run);
  what is tested only; what is not covered; and the open audit findings by id. Its first line names the appendix.
- `docs/slice0/TRUST_REPORT_APPENDIX.txt`, the appendix: every claim with its docstring, hypotheses,
  the conditions inside its conclusion, the proposition fields of its arguments, its axioms and its
  full statement, pretty-printed from the elaborated type with the statement-layer definitions
  unfolded; every catalog premise with its statement verbatim, what it locates and the docstrings
  of those declarations and of the structure fields they read; the exact CI step and script lines
  of each independent re-check; the tests in full, with the R-0758 definitions printed.

Each claim, premise, printed definition and reported `#guard` carries a fingerprint over every
declaration its statement reaches, found by the module that declares it: every module outside
Lean's own toolchain, so private declarations, instances and the vendored and pinned libraries a
statement reaches are included, function bodies too, except the bodies of the compiler under proof
(`Concrete.Driver.production`, `Concrete.Driver.run`). A premise's fingerprint also covers the
whole docstrings of what it locates. Each re-check's CI job carries a fingerprint of the job as
read from the workflow. A change to any of these makes the files stale until they are regenerated
in the same change.

`scripts/checks/compiler/trust_report_gate.lean` runs the check (`ConcreteChecks.TrustReport.main`,
read-only) in the `Proof axioms` job, on the run's shared Lean build. It fails
when either committed file differs from the generated one, a catalog premise is missing from the
appendix, the summary exceeds its budget, a claimed theorem has no docstring or does not prove its
registered statement, a premise locates an unknown declaration, the workflow does not read as YAML
(`ConcreteChecks/Yaml.lean` reads a stated subset and refuses the rest, duplicate keys included), a
re-check's job has a key beyond the stated ones, another condition or runner, or not exactly one
step equal to the stated step as a mapping, the workflow's triggers differ, the reported `#guard`
is not a live command of its file (parsed with Lean's parser and elaborated in the file's scope, so
a commented-out guard or one after `#exit` fails), a script line a re-check runs is not a whole,
uncommented line, a named CI job, path or anchored text is absent, or `flake.lock` has a duplicate
key. Each check has a control that runs the whole gate. Regenerate with
`lake lean scripts/checks/compiler/trust_report.lean`.
