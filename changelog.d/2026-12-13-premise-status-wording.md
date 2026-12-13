### Premise status: a typed status per receipt kind, derived from the receipt contracts

A premise's status was prose: the catalog's `retiredBy` text, read as continuing when it began with
`Continuing `, as retired otherwise. Roadmap ownership therefore printed as retirement: the native
receipt `runtime-premises.txt` said `P_loader` was retired by R-0754 on the same line that called it
open on image-validated receipts.

`Concrete.Premises.Premise` now has a typed status per receipt kind (`ReceiptKind`: driver-attested,
conditional-stack and proved-stack image-validated): `Premise.status` is `open`, `discharged` by a
theorem, `notNeeded`, or `retired` by a roadmap row. It is computed from the catalog's `retired` and
`notNeeded` fields and, for an image premise on image-validated kinds, from its `ImagePremiseUse`,
the classification `ImageClaim.openPremises` selects from. The roadmap rows that track work on a
premise are the separate field `tracking`, printed as `tracked by …`, never as a status. No catalog
premise is retired today. Every rendering prints the one status: the receipt and `concrete facts`
(`Premise.line`, through `Premise.disposition`), the stage-interface table (`Status` and
`Tracked by`) and the trust report appendix.

The status is derived from what the theorems use, never chosen. Each premise names the Lean
propositions that state it (`Premise.propositions`, each a located declaration that is a
proposition: a definition whose value is one, or a proof field of a structure; for example
`P_replay_identity` is `Evidence.Replay.IdentityOf`, `P_loader` is `ImagePremises.loader`). A
premise no Lean proposition states (`P_isa`, `P_isa_aarch64`, `P_process_fidelity`,
`P_build_orchestration`, `P_digest_binding` and the Lean toolchain premises) is open on every kind.
Each receipt kind has a contract: what a valid receipt of the kind certifies
(`Premises.ReceiptKind.Contract`, `Concrete/Evidence/ReceiptContracts.lean`), a conjunction of full
statements whose proof (`ReceiptKind.contract`) gives one theorem per conjunct. A driver-attested
receipt certifies what the three replay checks give (`Evidence.Replay.sound`, `soundLLVM`,
`soundRefusal`), the chains' roots, driver and byte theorems, the composed theorem's image step,
both backends' traced links, and the publication transaction's contract
(`Native.publicationIO_contract`); a conditional-stack image-validated receipt certifies the
source-to-image correspondence its validated checks give
(`Certificate.ValidatedReceiptChecks.sourceImageObservations`), and a proved-stack one also the
stack adequacy its replay establishes (`Certificate.ImageClaim.checkedStackAdequate`).
`scripts/checks/compiler/premise_catalog.lean` reads the theorems from the contract's proof term
and checks each theorem's full type is its conjunct (`isDefEq`); pins each image-validated contract
against an independent clause-by-clause restatement; checks every theorem of the registries the
production path consults (`Driver.chains`, `Premises.composed`, `Native.tracedLinks`) is a
driver-attested conjunct under the statement its registry gives it; takes the hypotheses of each
conjunct (its binder types at every positive position, through the definitions its conclusion
unfolds to, so the readiness conditions and replay identity inside a conclusion count), walks their
cone with the trust report's fingerprint walk (`ConcreteChecks.TrustReport.walk`, now shared by the
fingerprint), and derives per kind: discharged by the theorem of the conjunct that concludes one of
the premise's propositions without taking one; otherwise open if one occurs in a conjunct's
hypotheses (a proof field occurs with its structure); otherwise not needed, or retired by a row
with an entry in `ROADMAP.md`. The catalog's status must equal it. The propositions are pinned to
the gate's own restatement, every premise the composed theorem leaves open beyond its conclusion
(`ComposedTheorem.openBeyond`, the trust report summary's list) must be taken by the
driver-attested contract, and each receipt inventory (`ImageBinding.openPremises`,
`ImageClaim.openPremises`) must be exactly the image premises open on its kind. Free-form theorem
names for "not needed" are gone; a discharge must name the theorem the derivation finds.

The derivation changes three statuses: `P_loader` and `P_replay_identity` are not needed on
image-validated receipts, whose contract is stated over the reference's process and an arbitrary
replay context, and `P_output_directory_exclusive`, which only the publication contract takes, is
open on driver-attested receipts and not needed on image-validated ones.
`P_loader` therefore leaves the image-validated open premises and `runtime-premises.txt`.

Controls: `P_replay_identity` retired on driver-attested receipts, `P_loader` retired there, and
`P_isa` retired on each kind fail, as do `P_linker` and `P_image_stack` discharged by `Nat.zero_le`,
`P_linker` discharged by the stack theorem, `P_image_stack` marked not needed on proved-stack
receipts and `P_lcb_native` marked not needed on driver-attested receipts, each for exactly that
premise and kind. `P_linker` and `P_loader` retired on image-validated receipts pass. Retirements by
`R-0754 (aarch64-linux)` and by `R-0000` fail. Without the replay soundness conjuncts,
`P_replay_identity`'s open status on driver-attested receipts fails; without the publication
conjunct, `P_output_directory_exclusive`'s open status there and the open-beyond check fail; without
the traced LCB image, or with the image step under the source-to-LCB statement, the registry check
fails; a kernel-checked theorem of the image-validated contract without its run-ready observation
clause is refused as the proof of the conditional-stack conjunct, and that weakened contract is not
the gate's restatement; `P_linker` without propositions
loses its not-needed statuses; `TargetReference.machine` and `Nat.zero_le` are refused as
propositions, and `P_replay_identity` without `IdentityOf` is refused. The receipt with `P_isa`
worded retired, or in another trust class, fails. The runtime-receipt substitution controls of
`tests.sh` and the dual-route harness substitute the receipt's first premise ID, whichever it is
(they named `P_loader`). The trusted-base golden, the table and the trust report are regenerated.
