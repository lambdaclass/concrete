### Premise status: every rendering of the catalog prints `assumed`

`runtime-premises.txt` (the receipt a native build writes), `concrete facts`, the stage-interface
trusted-base table and the trust report's appendix printed a status for each premise that no gate
checks: `retired-by: …` from the catalog's free-text `retiredBy` field (so `P_loader` read as
retired by R-0754 on a receipt where it is open), and on image-validated receipts `not needed for
the checked final-image claim`. The field is removed from `Concrete.Premises.Premise`, and each
rendering now prints `Concrete.Premises.assumed` with the catalog statement. The table's column is
renamed from `Retired by` to `Status`; its image-receipt column keeps only the two wordings a gate
checks, `open on image-validated receipts` (the receipt inventory) and `discharged for proved-stack
receipts by …` (the discharge theorem), and prints `—` for the premises the image-validated receipt
omits. The roadmap pointers the field held (such as R-0754 for `P_loader`) leave the catalog with it;
ROADMAP.md is unchanged.

`scripts/checks/compiler/premise_catalog.lean` checks the receipt and `concrete facts`: each premise
line says `assumed`, and no `premise …` line, with the catalog statements and the checked discharge claims
removed, contains a stem of `Concrete.Premises.uncheckedStatusWords` (retire, discharg, not needed,
continuing). Three controls each fail for exactly one line: `P_loader` worded `retired by R-0754`,
`P_loader` with a `not needed` image wording, and the `P_source_core` discharge naming an unchecked
theorem. The trust report gate (check 2) refuses an appendix entry not worded `assumed` and a committed
page whose text, with the catalog statements and the docstrings of what they locate removed (Lean
text quoted verbatim), contains one of those stems. Its controls reword `P_rt` as `open`, add
`(retired by R-0621)` to `P_rt`, and add `(not needed by the image claim)` to `P_isa`; each fails
for exactly that check.
