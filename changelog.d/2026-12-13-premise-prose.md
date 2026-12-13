### Premise prose: only gate-computed lines mention a premise

The status lines were compared by equality with the gates' own text, but the free prose that both
the renderers and the gates print verbatim (the catalog's statements, the composed theorem's scope
and image text, the build-route, image-obligation and stack-budget lines, the chains' proved links,
and the trust report's hand-written tables) could still say "the checked claim discharges P_loader"
or "P_loader is proved by" a theorem that does not prove it: equality with the same text checks
nothing, and a typed premise reference checked only the premise's identity, not the claim made
about it.

A premise is now mentioned only on lines whose whole text a gate computes from checked data: each
premise's line in the build receipt and `concrete facts` and its row in the stage-interface table
(`assumed` and the image-receipt status the premise catalog gate computes), the stage discharge
lines, the composed theorem's open premises, the chain lines' route premises (checked by the
theorem-chain gate; the premise catalog gate now computes each chain line itself), the trust
report's premise section and its summary item on the catalog.

`Concrete/PremiseCatalog.lean`: `Concrete.Premises.Key` names every catalog premise and
`Concrete.Premises.all` is `keys.map Key.premise`. `Concrete.Premises.Prose` is a list of parts,
free text or a Lean declaration; it has no premise part. `Prose.refusals declared` is the one source
boundary both gates apply: it refuses a literal premise id (`P_` followed by a letter or digit, at
the start of an identifier or a dotted-name component) or a catalog id anywhere in what the prose
renders as, declaration names included; a stem of `Concrete.Premises.statusWords` (retire, discharg,
not needed, no longer needed, continuing, closed by, superseded, obsolete, resolved, eliminated,
covered by) after `statusNormal` (invisible characters dropped, runs of ASCII and Unicode spaces
collapsed to one space, ASCII letters lowercased); and a declaration part the environment lacks.
`cellRefusals` refuses a `|`, a line feed, a carriage return or a code fence in text the
stage-interface table prints in a cell (premise statements and locations).

Prose that named a premise now states what the named Lean declarations state:
`P_stack_provision`'s statement says that `Concrete.Certificate.ImageClaim.checkedStackAdequate`
concludes `Concrete.ImageTheorem.ImageStackAdequate` from a checked proved-stack claim, not
`Concrete.NativeImage.LinuxEntry.StackProvision`; the LLVM module premises name
`Concrete.Premises.RegistryLLVMPremises` and `Concrete.Backend.ValidateEmit.LLVMPrintContract`;
`P_process_fidelity` and `P_isa_aarch64` name `TargetReference.machine` and `ImagePremises.loader`;
the stack-budget line names `ImageStackAdequate`; the composed theorem's scope names the Lean
kernel, compiler and runtime in words, and its image text says no theorem relates the accepted
trace to the build's actual invocations. The chains' proved links no longer list premises. The trust
report's R-0746 row names `Concrete.NativeImage.Arm64Fidelity.inSubset`, and its summary's kernel
line no longer prints the kernel premise's id. Other wording the rules refuse is rewritten:
`P_link_inputs` and `P_linker` say "driver-selected" for "driver-resolved";
`P_output_directory_exclusive` names the entries "that destination resolution finds"; the trust
report's section F is headed "NEITHER PROVED NOR TESTED"; its fingerprint note says "with its YAML
aliases replaced by what they name".

- `scripts/checks/compiler/premise_catalog.lean` applies `Prose.refusals` to the catalog prose and
  `cellRefusals` to every premise's statement and locations. Its source controls change the catalog
  and render it through `ComposedTheorem.line`, `Premise.line` and `Premise.tableRow`: the round-10
  and round-11 Codex sentences (`the checked claim discharges P_loader`, `P_loader is proved by`
  the stack theorem), a premise id alone, a status word alone, the round-9 wording, a declaration
  part whose name is a premise id, an unknown declaration, `not  needed` with two spaces, `NOT
  NEEDED` with a no-break space, `discharges` with a zero-width space, `P_stack_provision`'s
  round-10 ending, and ` | proved | —` appended to `P_lcb_native`'s statement. A status control
  adds a premise to a chain line's proved link.
- `ConcreteChecks.TrustReport.gate` check 8 applies `Prose.refusals` to the report's data
  (`Report.prose`), and scans each generated page for premise ids and status words outside the
  lines check 2 computes and outside the Lean it quotes. It also requires that the quoted docstrings
  the rules refuse are exactly `quotedDocstringExemptions`. Its controls: `notCovered`'s R-0754 row
  gaining `; P_loader retired by R-0754`, a premise id alone, Codex's round-11 attribution, Codex's
  round-11 `.decl` named `P_loader`, an unknown declaration, or `not  needed` with two spaces; a
  catalog statement gaining `(retired by R-0621)`; a renderer writing `P_loader retired by R-0754.`
  outside the computed lines or naming the kernel's premise on the summary's kernel line; an unlisted
  docstring gaining a status word; an exemption the rules do not need.

Not covered: prose that describes a premise in words without its id, and status claims in words
outside `statusWords`.
