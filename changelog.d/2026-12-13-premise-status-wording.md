### Premise status: a typed status per receipt kind, checked against the registered theorems

A premise's status was prose: the catalog's `retiredBy` text, read as continuing when it began with
`Continuing `, as retired otherwise. Roadmap ownership therefore printed as retirement: the native
receipt `runtime-premises.txt` said `P_loader` was retired by R-0754 on the same line that called it
open on image-validated receipts, while every image-validated claim keeps it open
(`Concrete.Certificate.ImageClaim.openPremises`).

`Concrete.Premises.Premise` now has a typed status per receipt kind (`ReceiptKind`: driver-attested,
conditional-stack and proved-stack image-validated): `Premise.status` is `open`, `discharged` by a
theorem, `notNeeded` by a theorem, or `retired` by a roadmap row (the typed field `retired`). It is
computed from the catalog's `retired` field and, on image-validated kinds, from the claim's
`ImagePremiseUse`, the classification `ImageClaim.openPremises` selects from. The roadmap rows that
track work on a premise are the separate field `tracking`, printed as `tracked by …`, never as a
status. No catalog premise is retired today; every one is open on driver-attested receipts.

Every rendering prints the one status: the receipt and `concrete facts` (`Premise.line`, through
`Premise.disposition`; the `[image receipt: …]` suffix is gone), the stage-interface table
(`Status` and the new `Tracked by` column, replacing `Image-validated receipt`) and the trust
report appendix.

`scripts/checks/compiler/premise_catalog.lean` checks the status against the premise lists of the
registered theorems: a premise is other than open on a kind only if no registered theorem of the
kind takes it (on driver-attested receipts the receipt's open premises, the composed theorem's
`openBeyond` and every registered chain's `premises`; on image-validated receipts the claim's open
premises). A theorem a status names must be a theorem whose hypotheses mention no declaration the
premise locates. A retirement names exactly one roadmap row (`R-` and four digits) per kind. The
receipt and trusted-base lines must print exactly `Premise.disposition`, and the trust report gate
compares each appendix entry with it exactly. Controls: `P_loader` retired by R-0754 on
conditional-stack receipts fails, and so does `P_isa` retired on every kind. `P_linker` retired on
proved-stack receipts passes, because no registered theorem of that kind takes it. A retirement by
a row with prose fails. `P_lcb_native` marked not needed by
`Concrete.Slice0EndToEnd.registered_lcb_image`, which takes its premise bundle, fails. The receipt,
or the appendix, with `P_loader` worded retired fails. The trusted-base golden, the table and the
trust report are regenerated.
