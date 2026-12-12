import ConcreteChecks.TrustReport

/-!
# The trust-report gate (ROADMAP R-0763)

Checks that the committed summary `docs/slice0/TRUST_REPORT.txt` and appendix
`docs/slice0/TRUST_REPORT_APPENDIX.txt` equal what `ConcreteChecks.TrustReport.render` generates, then
runs the gate's controls (`ConcreteChecks.TrustReport.main`, which never writes). CI runs it in the
`Proof axioms` job on the Lean build job's build of the run, which already contains
`ConcreteChecks.TrustReport` and everything it imports:

    lake lean scripts/checks/compiler/trust_report_gate.lean -- -DwarningAsError=true -DautoImplicit=false

The theorem-chain gate (`scripts/checks/compiler/theorem_chain.lean`, gate 9) does not import the
report: elaborating `ConcreteChecks.IndependentSpec.Agreement`, which the report reads, peaks at about
11.6 GB, beyond the 7 GB macOS runner of gate 9. Regenerate the files with
`scripts/checks/compiler/trust_report.lean`.
-/

#eval ConcreteChecks.TrustReport.main
