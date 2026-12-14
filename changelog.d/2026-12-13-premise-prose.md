### Premise prose: only gate-computed lines mention a premise

The status lines were compared by equality with the gates' own text, but the free prose that both
the renderers and the gates print verbatim (the catalog's statements, the composed theorem's scope
and image text, the build-route, image-obligation and stack-budget lines, the chains' proved links,
and the trust report's hand-written tables) could still say "the checked claim discharges P_loader"
or "P_loader is proved by" a theorem that does not prove it: equality with the same text checks
nothing, and a typed premise reference checked only the premise's identity, not the claim made
about it.

In the prose the gates print and on the pages they scan (the trust report's two pages,
`docs/compiler/STAGE_INTERFACES.md`, `docs/slice0/README.md`, `Concrete/README.md` and
`docs/slice0/isa-conformance.md`), a premise is now mentioned only on lines whose whole text a gate
computes from checked data: each
premise's line in the build receipt and `concrete facts` and its row in the stage-interface table
(`assumed` and the image-receipt status the premise catalog gate computes), the stage discharge
lines, the composed theorem's open premises, the chain lines' route premises (checked by the
theorem-chain gate; the premise catalog gate now computes each chain line itself), the trust
report's premise section and its summary item on the catalog, and the generated trusted-base
table of `docs/compiler/STAGE_INTERFACES.md`.

`Concrete/PremiseCatalog.lean`: `Concrete.Premises.Key` names every catalog premise and
`Concrete.Premises.all` is `keys.map Key.premise`. `Concrete.Premises.Prose` is a list of parts,
free text or a Lean declaration; it has no premise part. `Prose.refusals declared` is the one source
boundary both gates apply: through `textRefusals` it refuses a literal premise id (an identifier
that, after its leading `_`s, is `P_` followed by a letter or digit; a dotted name's components are
identifiers of their own) or a catalog id inside an identifier, in what the prose renders as,
declaration names included; a phrase of `Concrete.Premises.statusWords` (retire, discharg, not
needed, no longer needed, continuing, closed by, superseded, obsolete, resolved, eliminated, covered
by), its words consecutive and its last word a stem; and a declaration part the environment lacks.
Both scans read text through one function, `scanTexts`, which yields the text with its inline HTML
tags removed and then each removed tag's own text, so attribute values are read on their own. A
tag is removed only when it is well formed and named in `inlineTagNames` (a, b, i, u, s, em, strong,
code, span, sup, sub, small, mark, kbd, del, ins, br): a `<`, an optional `/`, the name in any case,
whitespace, `/` or `>`, then characters other than `<` and `>` up to a `>`, where a quoted attribute
value after `=` may hold `<` and `>`. A `<br>` reads as a space, any other tag as nothing; every
other `<` (`a < b`, `->`, `<discharged>`, `<bold>`, an HTML comment) is text. In each text,
character references are decoded once (`decodeReferences`: `&nbsp;`, `&amp;`, `&lt;`, `&gt;`,
`&quot;`, HTML's names for the format characters and for `_` listed at `namedCharacters`, and
decimal and hexadecimal numeric references), then Unicode format characters (general category Cf,
Unicode 15.1, `formatChar`) and the Markdown markers `*`, `~`, backtick and backslash are dropped.
The status scan splits each text into words (`scanWords`: maximal runs of ASCII letters and digits,
split before an uppercase letter that follows a lowercase letter or a digit, ASCII case folded), so
every other character, a space of any kind, punctuation, `_`, a link's brackets and target
included, separates words and never splits a phrase. The id scan reads maximal runs of ASCII
letters, digits and `_` (`scanIdentifiers`), case folded.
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
trace to the build's actual invocations. The chains' proved links no longer list premises, and
each reads `proved A -> B under the hypotheses of` its theorems, not `by` them. The trust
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
- The premise catalog gate also scans every line of those four hand-written pages
  (`handWrittenFailures`), with no heading, fence or comment logic: the only lines it skips are
  those equal to a row of the trusted-base table the gate computes (`expectedRow`, which
  `scripts/checks/compiler/slice0_trusted_base.sh` compares with the page's table), so a copied
  table header exempts nothing. A phrase broken across lines is refused too (the page read as one
  text). The status-word scan does not read a qualified name of a declaration the environment
  holds (`withoutDeclarationNames`: a run of identifier characters holding a `.`, such as the
  sealed `Concrete.Interfaces.OwnersResolved` or `ConcreteSpec.Admission.DischargeTransfer`); the
  premise-id scan reads every line whole. Its controls insert `` `P_loader` is no longer needed:
  R-0754 retired it. `` after the trusted-base heading, after a heading inside an HTML comment, and
  after a four-backtick fence holding a three-backtick one (Codex's round-13 probes), each
  expecting exactly its four refusals on its line; a README table with the generated header and a
  row retiring `P_loader` (Codex's round-13 probe); the generated `P_loader` row with its
  image-receipt cell worded retired; the loader sentence broken across two lines; a qualified
  name that names no declaration, a declaration's short name, and the qualified name of a
  premise's declaration, each refused; and a declaration's qualified name, accepted. Its markup
  controls each insert one sentence under the README's assumptions: the loader phrase with its
  last word in `**`, `__`, backticks, `<b>`, `<b >` or `<span class="x">`; after a comparison `<`
  in a code span or in prose before a tag, or before emphasis and an arrow (the round-16 probes);
  with `<span title="x > y">`, a link `[needed](x.md)` or `&nbsp;` (each refused for "no longer
  needed"); `discharged` in a code span, bare and in angle brackets (refused); `P_loader` written
  `**P_loader**`, `_P_loader_`, `P\_loader`, `**P_**loader` or `P&#95;loader` (refused for both
  ids); and a sentence of comparisons, arrows and `<bold>`, accepted. The prose
  these pages held that the scan refuses now says what the named theorems prove, describes a
  premise in words, and points to the generated table for ids and statuses; the term "discharge"
  for arithmetic evidence reads "evidence entry", and `concrete facts` is described as printing the
  premise id and the theorem's name, not the proposition.
- `ConcreteChecks.TrustReport.gate` check 8 applies `Prose.refusals` to the report's data
  (`Report.prose`) and `textRefusals` to every docstring the report quotes, as Lean returns it: no
  docstring is exempt (the round-12 name-keyed exemption list is gone). It scans each generated page
  for premise ids and status words outside what the gate computes at the exact place it puts it
  (`withoutComputed`): the appendix's premise section, each claim entry of section A where the page
  holds exactly the gate's `expectedClaimEntry` at that position (those print Lean's own names and
  types, such as `Concrete.Premises.P_registered_print`), and the summary's catalog item at the
  line where it belongs (`premiseItemAt`, the second item after the trusted-base header, where
  check 2 now also requires it); a quoted text copied anywhere else, on either page, is scanned.
  The docstring scan reads each docstring complete (`Snapshot.quotedDocstrings`), not the first
  paragraph the pages print; the `Publication.Contracts` docstring it then refused says "the
  destination's parent directory". The 22 docstrings the scan refused now state what their
  declarations state without a premise id or status word (the premise is described in words, for
  example "the catalog's output-directory exclusivity premise"). Its controls: `notCovered`'s
  R-0754 row gaining `; P_loader retired by R-0754`, a premise id alone, Codex's round-11
  attribution, the same with a zero-width space after the underscore of `P_loader` (round 12),
  Codex's round-11 `.decl` named `P_loader`, an unknown declaration, or `not  needed` with two
  spaces; a catalog statement gaining `(retired by R-0621)`; a renderer writing `P_loader retired by
  R-0754.` outside the computed lines or naming the kernel's premise on the summary's kernel line; a
  quoted docstring gaining a status word; Codex's round-12 attribution appended to the docstring of
  `ImageStackAdequate`, and the same as a second paragraph (Codex's round-13 probe); an LLVM claim's
  hypotheses line copied into section H or put in place of the first claim's hypotheses line; the
  summary's catalog item copied to the end of the appendix (Codex's round-13 probe), or moved
  before the kernel item; a renderer writing `The loader premise is <discharged>.` or `If a < b,
  the loader premise is no longer <b>needed</b>.` outside the computed lines, each refused; and one
  writing a sentence of comparisons and arrows there, accepted.

Not covered (accepted residuals, coordinator ruling 2026-12-13, tracked as a follow-up): a premise
described in words without its id, homoglyphs of an id or a status word beyond what `scanTexts`
reads, and status claims in words outside `statusWords`. Also not read as their rendering (round
17): a status word inside a longer lowercase word (`undischarged`; `nowDischarged` splits into
words and is caught), a non-ASCII letter (it separates words), a named character reference not in
`namedCharacters` (read as written), and an HTML tag outside `inlineTagNames` or not well formed
(read as text, so such a tag between two words of a phrase splits it). Also not covered (round 14, reported to the
coordinator): Markdown pages other than the four scanned ones and Lean comments; a declaration
whose qualified name holds a status word is read as a name, not scanned for status words.
