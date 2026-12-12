import ConcreteChecks.TrustReport

/-!
# Regenerate the trust report (ROADMAP R-0763)

Writes the summary `docs/slice0/TRUST_REPORT.txt` and the appendix
`docs/slice0/TRUST_REPORT_APPENDIX.txt` from `ConcreteChecks.TrustReport.render`, then checks them and
runs the gate's controls exactly as CI does (`ConcreteChecks.TrustReport.main`, which
`scripts/checks/compiler/trust_report_gate.lean` runs and which never writes). Run from the repository
root inside `nix develop` and review the diff:

    lake lean scripts/checks/compiler/trust_report.lean -- -DwarningAsError=true -DautoImplicit=false
-/

#eval ConcreteChecks.TrustReport.regenerate
