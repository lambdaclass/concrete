### Slice 0 trust report: a generated summary and appendix (R-0763, part 1)

The trust report has two generated parts, both produced by
`scripts/checks/compiler/trust_report.lean` from `ConcreteChecks/TrustReport.lean`, the Lean
registry and the premise catalog, and never written by hand:

- `docs/slice0/TRUST_REPORT.txt`, the summary: at most 60 lines of at most 100 columns. It states the
  end theorem with its Lean name, docstring and hypotheses; the image step with its handoff,
  premises and launch and run conditions; the trusted base in one list (the Lean kernel and which
  libraries each independent checker re-checks, the premise counts by trust class, toolchains and
  the Nix seed, OS model fidelity, checkers not run); what is tested only; what is not covered;
  and the open audit findings by id. Its first line names the appendix.
- `docs/slice0/TRUST_REPORT_APPENDIX.txt`, the appendix: every claim with its docstring, hypotheses,
  the conditions inside its conclusion, the proposition fields of its arguments, its axioms and its
  full statement, pretty-printed from the elaborated type with the statement-layer definitions
  unfolded; every catalog premise with its statement verbatim, what it locates and the docstrings
  of those declarations and of the structure fields they read; the exact CI step and script lines
  of each independent re-check; the tests in full, with the R-0758 definitions printed.

Each claim, premise and printed definition carries a fingerprint over every declaration its
statement reaches in the project's namespaces, function bodies included, except the bodies of the
compiler under proof (`Concrete.Driver.production`, `Concrete.Driver.run`). A change to any of those
declarations makes both files stale until they are regenerated in the same change.

Gate 9's theorem-chain gate runs the check (`ConcreteChecks.TrustReport.main`, read-only). It fails
when either committed file differs from the generated one, a catalog premise is missing from the
appendix, the summary exceeds its budget, a claimed theorem has no docstring or does not prove its
registered statement, a premise locates an unknown declaration, a re-check's workflow job does not
run its stated step exactly under its stated condition and runner, a named CI job, path or anchored
text is absent, or `flake.lock` has a duplicate key. Each check has a control that runs the whole
gate. Regenerate with `lake lean scripts/checks/compiler/trust_report.lean`.
