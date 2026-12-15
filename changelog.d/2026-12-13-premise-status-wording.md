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

`scripts/checks/compiler/premise_catalog.lean` computes, for each catalog premise, the one
image-receipt status it expects from the receipt inventories it checks
(`Concrete.Certificate.ImageClaim.openPremises` for the conditional-stack and proved-stack claims on
every lowering path): open on both, `open on image-validated receipts`; open only on
conditional-stack receipts, `discharged for proved-stack receipts by` the registered theorem, which
it checks to establish the premise's proposition from the replay; on neither, no status. It then
compares every line of the receipt, of `concrete facts` and of the stage-interface table, by
equality, with the line it builds in its own text: `assumed` and that status for a premise, the
checked theorem for a stage discharge, the checked theorems and open premises for the composed
theorem, and the catalog's prose verbatim. The earlier check removed the approved discharge phrase
as a substring anywhere, so a `P_loader` line ending `discharged for proved-stack receipts by
Concrete.Certificate.ImageClaim.checkedStackAdequate` (a theorem about `P_image_stack`) passed; it
and its list of status words (`uncheckedStatusWords`) are removed. Controls, each failing for exactly
the line it changes: that `P_loader` line, rendered by `Premise.line` and `Premise.tableRow` under a
catalog classifying `P_loader` that way, on the receipt, `concrete facts` and the table; `P_loader`
worded `retired by R-0754`; `P_loader` with a `not needed` image wording; the `P_source_core`
discharge naming an unchecked theorem; the composed theorem rendered without `P_loader` open; and its
line with `discharges the decoded-process image premises` added to its image text.

The composed theorem's image text no longer says the image-validated claim discharges the
decoded-process image premises: it says that `Concrete.NativeImage.Arm64Claim.decodedPremises` proves
the conclusions of the fields `decoder`, `decodedExecution` and `decodedLiveness` of
`ImagePremises` from such a claim, and it refers to the premise lines' image-receipt statuses instead
of listing the open premises itself.

The trust report gate (check 2) compares the generated appendix's premise section, line for line,
with its own text (each entry: id, trust class, fingerprint, `assumed`, then the catalog statement,
locations and docstrings verbatim), and requires the generated summary's item on the catalog (counts
and the premises the composed theorem keeps open); check 1 makes the committed pages equal the
generated ones. Its controls reword `P_rt` as `open`, add `(retired by R-0621)` to `P_rt`, add
`(not needed by the image claim)` to `P_isa`, add a line `closed by R-0754` to `P_loader`'s entry,
and call the summary's open premises `gone`; each fails for exactly that check.
