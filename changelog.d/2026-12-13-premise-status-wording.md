### Premise status: one wording for the receipt, `concrete facts`, the table and the trust report

`runtime-premises.txt` (the receipt a native build writes) and `concrete facts` printed every
premise as `retired-by: …`, so continuing premises such as `P_isa` read as retired. Each premise
line (`Concrete.Premises.Premise.line`) now prints its catalog status through
`Concrete.Premises.Premise.disposition`, which the trust report's appendix also uses: a continuing
premise's `retiredBy` text alone (`Continuing …`), otherwise `retired by` and what retires it.
The stage-interface trusted-base table's column is renamed from `Retired by` to `Status`. Its cells
use the same wording. The trusted-base golden and the table are regenerated.

`scripts/checks/compiler/premise_catalog.lean` checks the receipt and the trusted-base lines
against `Premise.continuing`. Two controls each fail for exactly one premise: the receipt with
`P_isa` in the earlier `retired-by:` wording, and the receipt with `P_loader` missing its
`retired by`.
