### Premise status: free prose names a premise only by a typed reference and states no status

The status lines were compared by equality with the gates' own text, but the free prose that both
the renderers and the gates print verbatim (the catalog's statements, the composed theorem's scope
and image text, the build-route, image-obligation and stack-budget lines, the chains' proved links,
and the trust report's hand-written tables) could still say "the checked claim discharges P_loader"
or "P_loader retired by R-0754": equality with the same text checks nothing.

`Concrete/PremiseCatalog.lean` now types that prose. `Concrete.Premises.Key` names every catalog
premise (an `ExternalPremise`, or one of the six other premises); `Concrete.Premises.all` is
`keys.map Key.premise`. `Concrete.Premises.Prose` is a list of parts: free text, a premise reference
by key, or a Lean declaration. `Prose.Part.render` is the one function that prints a part, and a
premise reference renders as the premise's id and nothing else. Premise statements, the composed
theorem's scope and image text (`ComposedTheorem.openBeyond` is now a list of keys),
`llvmCoverage`, `lcbCoverage`, `buildRoute`, `imageObligation`, `stackBudgetStatus`,
`Concrete.Chain.ProvedLink.composes`, `Driver.ChainEntry.premises` and `Driver.printPremise`, and the
trust report's `Trusted`, `Test`, `Gap` and `Finding` texts are typed this way.

`Prose.refusals` refuses free text that contains a literal premise id (`P_` followed by a letter or
digit, at the start of an identifier or a dotted-name component), a catalog id, or a stem of
`Concrete.Premises.statusWords` (retire, discharg, not needed, no longer needed, continuing, closed by,
superseded, obsolete, resolved, eliminated, covered by), case-insensitively. Both gates use that one
list and that one function:

- `scripts/checks/compiler/premise_catalog.lean` scans the catalog prose at the source and resolves
  every declaration it names. Its source controls change the catalog itself and render it through
  `ComposedTheorem.line` and `Premise.line`. They append `the checked claim discharges P_loader` to
  the composed theorem's image text, the same with a premise id and no status word (rule A only),
  and with a status word and no premise id (rule B only). They also restore the round-9
  `discharges the decoded-process image premises` and `P_stack_provision`'s round-10 ending, and
  name an unknown declaration. The controls that change only a rendered line are labelled so.
- `ConcreteChecks.TrustReport.gate` check 8 scans the report's data (`Report.prose`: the
  catalog prose and every hand-written table). It scans each generated page for status words
  outside the premise section (which check 2 compares line for line) and outside the Lean it
  quotes. It also requires that the quoted docstrings the rules refuse are exactly
  `quotedDocstringExemptions` (22 declarations). Its controls: `notCovered`'s R-0754 row gaining
  `; P_loader retired by R-0754`, a premise id alone, or a status word alone; a catalog statement
  gaining `(retired by R-0621)`; a renderer writing `P_loader retired by R-0754.` outside the premise
  section; an unlisted docstring gaining a status word; an exemption the rules do not need.

Wording the rules refuse is rewritten. `P_stack_provision` now states that
`Concrete.Certificate.ImageClaim.checkedStackAdequate` concludes
`Concrete.ImageTheorem.ImageStackAdequate`, the proposition of `P_image_stack`, from a checked
proved-stack claim. `P_link_inputs` and `P_linker` say "driver-selected" for "driver-resolved".
`P_output_directory_exclusive` names the entries "that destination resolution finds". The trust
report's section F is headed "NEITHER PROVED NOR TESTED". Its fingerprint note says "with its YAML
aliases replaced by what they name". The R-0746 row names `P_isa_aarch64` by key.
