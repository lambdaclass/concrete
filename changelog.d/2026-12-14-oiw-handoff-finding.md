### O-IW at the image: the handoff does not bound the image

R-0754 milestone 3, part A, round 1. The plan's first milestone-3 statement asks for a call site, the
table link and the body simulation for the image of every build whose handoff consumes a registered
LCB output. That statement is false: the handoff constrains the image only through the opaque
linker's attestation. `Concrete.NativeImage.Arm64Claim.handoffs_relink` proves that a handoff still
holds with any image linked in its place. `siteObligation_vacuous` proves that the statement holds
only for an output no handoff consumes, since the image with no bytes has no call site
(`callSite_empty`). `ConcreteChecks.NativeImage.ImageReceipt.answer_siteObligation_refuted` instances
this at the handoff of every accepted trace of the `answer` build. The
[plan](docs/proposals/final-image-decoder-plan.md#part-a-round-1-2026-12-14-the-first-statement-is-false-over-the-handoff)
moves O-IW at the image to the checked route, read from the image's bytes, and lists the steps that
remain. No premise status changes.
